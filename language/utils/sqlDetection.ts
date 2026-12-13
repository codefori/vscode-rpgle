/**
 * Utility functions for detecting SQL embedded blocks in RPGLE code
 */

/** State of the SQL scan at a given point of the source. */
interface SqlScanState {
	inSql: boolean;
	sqlMode: 'free' | 'fixed' | undefined;
	// Keep SQL string state for free-form EXEC SQL blocks so semicolons inside
	// SQL literals do not terminate the block.
	inSqlString: boolean;
	sqlStringChar: string;
}

// Fixed-format SQL accepts C/ in column 6 (often with sequence numbers in
// columns 1-5), but we also allow leading-whitespace-only variants.
const fixedExecRegex = /^(?:.{5}[cC]\/\s*exec\s+sql\b|\s*[cC]\/\s*exec\s+sql\b)/i;
const fixedEndExecRegex = /^(?:.{5}[cC]\/\s*end-?exec\b|\s*[cC]\/\s*end-?exec\b)/i;
const freeExecRegex = /^\s*exec\s+sql\b/i;

const newSqlScanState = (): SqlScanState => ({ inSql: false, sqlMode: undefined, inSqlString: false, sqlStringChar: '' });

const leaveSql = (state: SqlScanState) => {
	state.inSql = false;
	state.sqlMode = undefined;
	state.inSqlString = false;
	state.sqlStringChar = '';
};

/**
 * Updates `state` with the content of one line (or the part of it before the checked position).
 * @param text The full text content
 * @param lineStart Offset of the line in `text`
 * @param lineToProcess The line content to scan, without the line terminator
 */
function scanSqlLine(text: string, state: SqlScanState, lineStart: number, lineToProcess: string) {
	const updateStringState = (scan: { inString: boolean; stringChar: string }) => {
		state.inSqlString = scan.inString;
		state.sqlStringChar = scan.stringChar;
	};

	if (!state.inSql) {
		const fixedExecMatch = lineToProcess.match(fixedExecRegex);
		if (fixedExecMatch) {
			const startIndex = lineStart + (fixedExecMatch.index ?? 0);
			if (!isInCommentOrString(text, startIndex)) {
				state.inSql = true;
				state.sqlMode = 'fixed';
			}
		} else {
			const freeExecMatch = lineToProcess.match(freeExecRegex);
			if (freeExecMatch) {
				const startIndex = lineStart + (freeExecMatch.index ?? 0);
				if (!isInCommentOrString(text, startIndex)) {
					state.inSql = true;
					state.sqlMode = 'free';

					const afterExec = lineToProcess.substring((freeExecMatch.index || 0) + freeExecMatch[0].length);
					if (scanForSqlTerminator(afterExec, updateStringState, state.inSqlString, state.sqlStringChar)) {
						leaveSql(state);
					}
				}
			}
		}
	} else if (state.sqlMode === 'fixed') {
		const fixedEndMatch = lineToProcess.match(fixedEndExecRegex);
		if (fixedEndMatch) {
			const endIndex = lineStart + (fixedEndMatch.index ?? 0);
			if (!isInCommentOrString(text, endIndex)) {
				leaveSql(state);
			}
		}
	} else if (state.sqlMode === 'free') {
		if (scanForSqlTerminator(lineToProcess, updateStringState, state.inSqlString, state.sqlStringChar)) {
			leaveSql(state);
		}
	}
}

/** Returns the end offset (exclusive, before `\n`) of the line starting at `lineStart`. */
function lineEndAt(text: string, lineStart: number) {
	const lineEnd = text.indexOf('\n', lineStart);
	return lineEnd === -1 ? text.length : lineEnd;
}

/**
 * Check if a position is inside an embedded SQL block
 * @param text The full text content
 * @param offset The position to check
 * @returns true if the position is inside a SQL block
 */
export function isInSqlBlock(text: string, offset: number): boolean {
	// Normalize offset so partial-line checks are safe.
	const safeOffset = Math.max(0, Math.min(offset, text.length));

	// Track whether we are currently inside an SQL block while scanning
	// from the start of the source up to the target offset.
	const state = newSqlScanState();

	let lineStart = 0;
	while (lineStart <= safeOffset) {
		const lineEnd = lineEndAt(text, lineStart);

		const fullLine = text.substring(lineStart, lineEnd).replace(/\r$/, '');
		const isTargetLine = safeOffset <= lineEnd;
		const targetColumn = Math.max(0, safeOffset - lineStart);
		const lineToProcess = isTargetLine ? fullLine.substring(0, targetColumn) : fullLine;

		scanSqlLine(text, state, lineStart, lineToProcess);

		if (isTargetLine || lineEnd === text.length) {
			break;
		}

		lineStart = lineEnd + 1;
	}

	return state.inSql;
}

/**
 * Creates a checker equivalent to `isInSqlBlock(text, offset)` for many offsets of the same text.
 * The text is scanned once, so each check only scans the line of the offset,
 * instead of the whole text up to the offset.
 * @param text The full text content
 * @returns A function telling whether an offset of `text` is inside a SQL block
 */
export function createSqlBlockChecker(text: string): (offset: number) => boolean {
	// Offset of each line and the scan state at its start
	const lineStarts: number[] = [];
	const lineStates: SqlScanState[] = [];

	const state = newSqlScanState();
	let lineStart = 0;
	while (true) {
		const lineEnd = lineEndAt(text, lineStart);
		lineStarts.push(lineStart);
		lineStates.push({ ...state });

		scanSqlLine(text, state, lineStart, text.substring(lineStart, lineEnd).replace(/\r$/, ''));

		if (lineEnd === text.length) {
			break;
		}

		lineStart = lineEnd + 1;
	}

	return (offset: number) => {
		const safeOffset = Math.max(0, Math.min(offset, text.length));

		// Last line starting at or before the offset
		let low = 0;
		let high = lineStarts.length - 1;
		while (low < high) {
			const middle = Math.ceil((low + high) / 2);
			if (lineStarts[middle] <= safeOffset) {
				low = middle;
			} else {
				high = middle - 1;
			}
		}

		const start = lineStarts[low];
		const fullLine = text.substring(start, lineEndAt(text, start)).replace(/\r$/, '');
		const lineState = { ...lineStates[low] };
		scanSqlLine(text, lineState, start, fullLine.substring(0, safeOffset - start));

		return lineState.inSql;
	};
}

function scanForSqlTerminator(
	source: string,
	updateState: (state: { inString: boolean; stringChar: string }) => void,
	initialInString = false,
	initialStringChar = ''
): boolean {
	let inString = initialInString;
	let stringChar = initialStringChar;

	for (let i = 0; i < source.length; i++) {
		const char = source[i];

		if ((char === "'" || char === '"') && !inString) {
			inString = true;
			stringChar = char;
		} else if (char === stringChar && inString) {
			// SQL escaped quotes are doubled.
			if (i + 1 < source.length && source[i + 1] === stringChar) {
				i++;
			} else {
				inString = false;
				stringChar = '';
			}
		}

		if (char === ';' && !inString) {
			updateState({ inString, stringChar });
			return true;
		}
	}

	updateState({ inString, stringChar });
	return false;
}

/**
 * Scan a single source line tracking string/comment state, stopping before any
 * content that follows a `//` comment opener (when not inside a string).
 * Returns the string state at the end of the scan.
 * Handles RPG `''` escaped quotes (two consecutive single quotes inside a string).
 */
function scanLineStringState(line: string, initialInString: boolean): boolean {
	let inString = initialInString;
	for (let i = 0; i < line.length; i++) {
		const ch = line[i];
		if (!inString) {
			if (ch === '/' && i + 1 < line.length && line[i + 1] === '/') {
				break; // rest of line is a comment — stop
			}
			if (ch === "'") {
				inString = true;
			}
		} else {
			if (ch === "'") {
				// '' is an escaped quote inside the string — skip both characters
				if (i + 1 < line.length && line[i + 1] === "'") {
					i++;
				} else {
					inString = false;
				}
			}
		}
	}
	return inString;
}

/**
 * Return the string state that is carried into `lineStart` from prior
 * continuation lines.  A string can only carry over when the preceding
 * physical line ends with `+` (RPG free-form string continuation).
 */
function getPriorLineStringState(text: string, lineStart: number): boolean {
	if (lineStart <= 0) return false;

	// Find the previous physical line (skip the newline character before lineStart)
	let prevEnd = lineStart - 1;
	if (prevEnd > 0 && text[prevEnd - 1] === '\r') prevEnd--; // handle \r\n
	let prevStart = prevEnd;
	while (prevStart > 0 && text[prevStart - 1] !== '\n') {
		prevStart--;
	}

	const prevLine = text.substring(prevStart, prevEnd);
	// Continuation requires the last non-whitespace character to be '+'
	if (!prevLine.trimEnd().endsWith('+')) return false;

	// Recursively get the state carried into the previous line, then scan it
	const stateBeforePrev = getPriorLineStringState(text, prevStart);
	return scanLineStringState(prevLine, stateBeforePrev);
}

/**
 * Check if a position is inside a comment or string.
 * Handles RPG free-form line continuation: a string that opens on a line ending
 * with `+` carries over into the next physical line, so keywords on continuation
 * lines are correctly detected as being inside the string.
 * Also correctly handles `//` that appears inside a string (e.g. 'http://...').
 * @param text The full text content
 * @param offset The position to check
 * @returns true if the position is inside a comment or string
 */
export function isInCommentOrString(text: string, offset: number): boolean {
	// Find the start of the current physical line
	let lineStart = offset;
	while (lineStart > 0 && text[lineStart - 1] !== '\n' && text[lineStart - 1] !== '\r') {
		lineStart--;
	}

	// Carry over string state from prior continuation lines
	let inString = getPriorLineStringState(text, lineStart);

	// Scan from line start to the target offset
	const lineBeforeOffset = text.substring(lineStart, offset);
	for (let i = 0; i < lineBeforeOffset.length; i++) {
		const ch = lineBeforeOffset[i];
		if (!inString) {
			if (ch === '/' && i + 1 < lineBeforeOffset.length && lineBeforeOffset[i + 1] === '/') {
				return true; // position is after a line comment opener
			}
			if (ch === "'") {
				inString = true;
			}
		} else {
			if (ch === "'") {
				if (i + 1 < lineBeforeOffset.length && lineBeforeOffset[i + 1] === "'") {
					i++; // skip escaped quote pair
				} else {
					inString = false;
				}
			}
		}
	}

	return inString;
}