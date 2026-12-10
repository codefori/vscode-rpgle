/**
 * Support for linting/formatting sources that are not `**FREE`, but contain free-form code
 * (either inside `/FREE` ... `/END-FREE` blocks or, since 7.1 TR7, directly in columns 8-80).
 *
 * The idea is to build a "free-only view" of the source: every character that is not free-form
 * code is replaced with a blank, while line lengths and line breaks are kept. Because offsets and
 * line numbers are identical to the original source, the free-form linter can run on the view
 * unchanged and its results (offsets, lines, edits) map 1:1 back to the original document.
 *
 * Column rules follow the ILE RPG compiler (and `Parser`):
 * - column 6 or 7 is `*`: comment
 * - column 7 is `/`: compiler directive (or a `//` comment)
 * - column 6 is blank: free-form code in columns 8-80
 * - anything else: a fixed-format specification
 * - columns 81+ are always a comment
 */

/** Zero-based index of column 7, where a compiler directive's `/` must be in a non `**FREE` source. */
export const MIXED_DIRECTIVE_COLUMN = 6;

/** Zero-based index of column 8, the first column free-form code can use in a non `**FREE` source. */
export const MIXED_FREE_START = 7;

/** Zero-based index after column 80, the last column free-form code can use in a non `**FREE` source. */
export const MIXED_FREE_END = 80;

/**
 * How a fixed-format line changes the block nesting. The linter keeps one stack of open blocks
 * for both formats, so a block can be opened in one format and closed in the other.
 * - `open`: opens a block of `levels` indentation levels (C-spec `IF`/`DO`/`SELECT`/`BEGSR`..., P-spec begin)
 * - `close`: closes the innermost open block (C-spec `ENDxx`/`END`, P-spec end). `levels` is only used
 *   when no block is open, e.g. because it was opened in a `/COPY` member.
 * - `case`: a `CASxx` line. A group of them opens a block without indentation, closed by `ENDCS`/`END`.
 */
export type FixedBlockEvent =
	{ type: `open`, levels: number, procedure?: boolean } |
	{ type: `close`, levels: number, procedure?: boolean } |
	{ type: `case` };

/** Zero-based columns `start` (included) to `end` (excluded) of a line. */
export interface KeptRange { start: number, end: number }

export interface MixedSourceView {
	/** The source with everything that is not free-form code blanked out. Same length and line breaks as the original. */
	content: string;
	/** The original lines, without line endings. Split on `\r\n`, `\r` and `\n`, like an LSP document. */
	lines: string[];
	/** The lines of `content`, without line endings. */
	maskedLines: string[];
	/** For each line, the columns kept from the original (`undefined` when the whole line is blanked). */
	keptRanges: (KeptRange | undefined)[];
	/** The offset where each line starts. */
	lineStarts: number[];
	/** Lines holding a compiler directive (`/` in column 7). These must keep the `/` in column 7. */
	directiveLines: Set<number>;
	/** Block nesting changes caused by fixed-format lines, by line number. */
	fixedBlockEvents: Map<number, FixedBlockEvent>;
}

export function isFullyFreeSource(content: string): boolean {
	return content.substring(0, 6).toUpperCase() === `**FREE`;
}

const COMPARE = `(?:EQ|NE|GT|LT|GE|LE)`;
const OPENS_ONE = new RegExp(`^(?:IF${COMPARE}?|DO|DO[UW]${COMPARE}?|FOR|MONITOR|BEGSR)$`);
const CLOSES_ONE = /^(?:ENDIF|ENDDO|ENDFOR|ENDMON|ENDSR|END)$/;
const CASE_OPCODE = new RegExp(`^CAS${COMPARE}?$`);

/** Mirrors the free-form linter: `SELECT` opens two levels (`WHEN`/`OTHER` sit one level in) and `ENDSL` closes both. */
export const SELECT_LEVELS = 2;

function blank(length: number) {
	return ``.padEnd(length);
}

/**
 * Whether a character is most likely stored as double-byte (DBCS) in an IBM i source member:
 * East Asian wide and full-width characters. This is a heuristic: the editor only has Unicode text,
 * the real storage depends on the member's CCSID.
 */
function isDoubleByte(codePoint: number) {
	return (codePoint >= 0x1100 && codePoint <= 0x115F) // Hangul Jamo
		|| (codePoint >= 0x2E80 && codePoint <= 0xA4CF) // CJK, Kana, ideographic space and symbols
		|| (codePoint >= 0xAC00 && codePoint <= 0xD7A3) // Hangul syllables
		|| (codePoint >= 0xF900 && codePoint <= 0xFAFF) // CJK compatibility ideographs
		|| (codePoint >= 0xFE30 && codePoint <= 0xFE4F) // CJK compatibility forms
		|| (codePoint >= 0xFF00 && codePoint <= 0xFF60) // Full-width forms
		|| (codePoint >= 0xFFE0 && codePoint <= 0xFFE6)
		|| codePoint >= 0x20000; // CJK extensions
}

/**
 * Walks `text` counting the columns (bytes) it takes on IBM i: 1 per single-byte character, 2 per
 * double-byte character, plus a shift-out and a shift-in byte around each run of double-byte characters.
 * Returns the UTF-16 length of the longest prefix that fits in `maxColumns` columns, and the columns it takes.
 */
function measureHostColumns(text: string, maxColumns = Number.MAX_SAFE_INTEGER) {
	let columns = 0;
	let inDoubleByte = false;
	let index = 0;

	while (index < text.length) {
		const codePoint = text.codePointAt(index)!;
		const units = codePoint > 0xFFFF ? 2 : 1;
		const doubleByte = isDoubleByte(codePoint);

		let next = columns;
		if (doubleByte && !inDoubleByte) next += 1; // shift-out
		if (!doubleByte && inDoubleByte) next += 1; // shift-in
		next += doubleByte ? 2 : 1;

		// A double-byte run that stops here still needs its shift-in
		if (next + (doubleByte ? 1 : 0) > maxColumns) break;

		columns = next;
		inDoubleByte = doubleByte;
		index += units;
	}

	return { length: index, columns: columns + (inDoubleByte ? 1 : 0) };
}

/** The UTF-16 index where column `column + 1` starts on IBM i, e.g. where the comment area after column 80 starts. */
function getHostColumnIndex(line: string, column: number) {
	return measureHostColumns(line, column).length;
}

/** The part of a line kept in the free-only view: from `start` up to column 80. */
function getKeptRange(line: string, start: number): KeptRange | undefined {
	if (line.length <= start) return undefined;
	return { start, end: Math.min(line.length, getHostColumnIndex(line, MIXED_FREE_END)) };
}

function getFixedOpcode(line: string) {
	return line.substring(25, 35).trim().toUpperCase().replace(/\(.*$/, ``);
}

/**
 * The begin/end mark of a P-spec (`B` or `E` in column 24), or `undefined`.
 * A long procedure name is written over columns 7-80 and ends with `...`: that line has no mark,
 * even when the name happens to have a `B` or `E` in column 24.
 */
function getProcedureMark(line: string): `B` | `E` | undefined {
	// Only columns 7-80: the comment area after column 80 can end with anything
	if (line.substring(6, getHostColumnIndex(line, MIXED_FREE_END)).trimEnd().endsWith(`...`)) return undefined;
	// The name is in columns 7-21: columns 22-23 must be blank
	if (line.substring(21, 23).trim() !== ``) return undefined;

	const mark = line.substring(23, 24).toUpperCase();
	return mark === `B` || mark === `E` ? mark : undefined;
}

function getFixedBlockEvent(line: string, spec: string): FixedBlockEvent | undefined {
	if (spec === `C`) {
		const opcode = getFixedOpcode(line);

		if (OPENS_ONE.test(opcode)) return { type: `open`, levels: 1 };
		if (opcode === `SELECT`) return { type: `open`, levels: SELECT_LEVELS };
		if (CASE_OPCODE.test(opcode)) return { type: `case` };
		// ENDCS closes the CASxx group, which has no indentation
		if (opcode === `ENDCS`) return { type: `close`, levels: 0 };
		if (CLOSES_ONE.test(opcode)) return { type: `close`, levels: 1 };
		if (opcode === `ENDSL`) return { type: `close`, levels: SELECT_LEVELS };
	} else if (spec === `P`) {
		const mark = getProcedureMark(line);
		if (mark === `B`) return { type: `open`, levels: 1, procedure: true };
		if (mark === `E`) return { type: `close`, levels: 1, procedure: true };
	}

	return undefined;
}

export function maskMixedSource(content: string): MixedSourceView {
	// Keep each line's own terminator: a file can mix `\r\n`, `\n` and `\r`, like an LSP document.
	const parts = content.split(/(\r\n|\r|\n)/);
	const lines: string[] = [];
	const terminators: string[] = [];
	for (let i = 0; i < parts.length; i += 2) {
		lines.push(parts[i]);
		terminators.push(parts[i + 1] || ``);
	}

	const masked: string[] = [];
	const keptRanges: (KeptRange | undefined)[] = [];
	const directiveLines = new Set<number>();
	const fixedBlockEvents = new Map<number, FixedBlockEvent>();

	/** Blanks the whole line. */
	const drop = (line: string) => {
		masked.push(blank(line.length));
		keptRanges.push(undefined);
	};

	/** Keeps the characters from `start` up to column 80 and blanks everything else on the line. */
	const keep = (line: string, start: number) => {
		const kept = getKeptRange(line, start);
		masked.push(kept ? blank(kept.start) + line.substring(kept.start, kept.end) + blank(line.length - kept.end) : blank(line.length));
		keptRanges.push(kept);
	};

	let inFixedExec = false;
	/** After compile-time data starts, nothing is free-form code. */
	let ignoreRest = false;

	lines.forEach((line, lineNumber) => {
		if (ignoreRest) {
			drop(line);
			return;
		}

		if (line.startsWith(`**`) && line[2] !== `*`) {
			// `**FREE` anywhere but the first line is ignored, anything else starts compile-time data
			if (!line.toUpperCase().startsWith(`**FREE`)) {
				ignoreRest = true;
			}
			drop(line);
			return;
		}

		if (line.length <= 6) {
			drop(line);
			return;
		}

		const spec = line[5].toUpperCase();
		const column7 = line[6];

		if (spec === `*` || column7 === `*`) {
			drop(line);
			return;
		}

		if (column7 === `/`) {
			const directive = line.substring(6).trim().toUpperCase();

			if (directive.startsWith(`//`)) {
				// A free-form comment line
				keep(line, 6);
				return;
			}

			// Fixed-format embedded SQL (`C/EXEC SQL` ... `C+` ... `C/END-EXEC`) is not free-form code
			if (/^\/EXEC\s+SQL\b/.test(directive)) {
				inFixedExec = true;
				drop(line);
				return;
			}

			if (/^\/END-EXEC\b/.test(directive)) {
				inFixedExec = false;
				drop(line);
				return;
			}

			// `/FREE` and `/END-FREE` only exist in fixed-format sources: the free-form tokeniser doesn't
			// know them (it would merge `/FREE` with the next statement) and they mean nothing to the linter
			if (/^\/(?:END-)?FREE\b/.test(directive)) {
				drop(line);
				return;
			}

			directiveLines.add(lineNumber);
			keep(line, 6);
			return;
		}

		if (inFixedExec && column7 === `+`) {
			drop(line);
			return;
		}

		if (spec === ` `) {
			keep(line, MIXED_FREE_START);
			return;
		}

		// A fixed-format specification
		const event = getFixedBlockEvent(line, spec);
		if (event) fixedBlockEvents.set(lineNumber, event);

		drop(line);
	});

	const lineStarts: number[] = [];
	let offset = 0;
	lines.forEach((line, i) => {
		lineStarts.push(offset);
		offset += line.length + terminators[i].length;
	});

	return {
		content: masked.map((line, i) => line + terminators[i]).join(``),
		lines,
		maskedLines: masked,
		keptRanges,
		lineStarts,
		directiveLines,
		fixedBlockEvents,
	};
}

/**
 * Whether a range of the original source touches text that the free-only view blanked out:
 * a lint result there points at fixed-format code (or a comment), so it must not be reported or fixed.
 * - A range with text touches blanked text when the view's text differs from the original there.
 * - An empty range (an insertion point) has no text to compare: it must be inside the kept part of its
 *   line, otherwise it could be between two blanks of a fixed-format line.
 */
export function touchesMaskedText(view: MixedSourceView, original: string, range: { start: number, end: number }): boolean {
	if (range.start !== range.end) {
		return original.substring(range.start, range.end) !== view.content.substring(range.start, range.end);
	}

	// The last line starting at or before the offset
	let low = 0;
	let high = view.lineStarts.length - 1;
	while (low < high) {
		const middle = Math.ceil((low + high) / 2);
		if (view.lineStarts[middle] <= range.start) low = middle;
		else high = middle - 1;
	}

	const kept = view.keptRanges[low];
	const column = range.start - view.lineStarts[low];
	return !kept || column < kept.start || column > kept.end;
}

/**
 * Why an indentation change cannot be applied to a line of a non `**FREE` source without breaking it,
 * or `undefined` when it is safe. `delta` is the number of columns the code moves (negative moves left).
 * The edit replaces the blanks between `start` and `currentIndent`, so the original line must have the
 * same (blank) text there as the free-only view.
 */
export function getUnsafeIndentReason(line: string, maskedLine: string, currentIndent: number, delta: number): string | undefined {
	// e.g. `C// comment`: moving the comment would leave a fixed-format spec with a blank column 7
	if (line.length > 5 && line[5] !== ` `) {
		return `column 6 is not blank`;
	}

	// e.g. code starting in column 7: the view doesn't have that character, the line does
	const fromColumn7 = Math.min(MIXED_DIRECTIVE_COLUMN, currentIndent);
	if (line.substring(fromColumn7, currentIndent) !== maskedLine.substring(fromColumn7, currentIndent)) {
		return `column 7 is not blank`;
	}

	// Columns are counted as on IBM i, where double-byte text takes more columns than characters
	const commentStart = getHostColumnIndex(line, MIXED_FREE_END);
	if (line.substring(commentStart).trim() !== ``) {
		// Columns 81+ are a comment: moving the line would turn code into comment or the reverse
		return `the line has a comment after column 80`;
	}

	const codeEnd = measureHostColumns(line.substring(0, commentStart).trimEnd()).columns;
	if (codeEnd + delta > MIXED_FREE_END) {
		return `the code would go past column 80`;
	}

	return undefined;
}
