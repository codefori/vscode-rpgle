import setupParser from "../parserSetup";
import Linter, { getIndentEdits } from "../../language/ile/linter";
import { maskMixedSource, MIXED_FREE_START, getUnsafeIndentReason, touchesMaskedText } from "../../language/ile/mixedSource";
import { test, expect } from "vitest";
import { assertCache } from "../utils";
import { Rules } from "../../language/ile/parserTypes";

const parser = setupParser();
const uri = `source.rpgle`;

/** A free-form line: columns 1-7 blank, code starting in column 8 plus `indent`. */
const free = (indent: number, code: string) => ``.padEnd(MIXED_FREE_START + indent) + code;
/** A compiler directive with `/` in column 7. */
const directive = (code: string) => ``.padEnd(6) + code;
/** A fixed-format C spec. */
const cSpec = (factor1: string, opcode: string, factor2 = ``) => `     C     ` + factor1.padEnd(14) + opcode.padEnd(10) + factor2;
/** A fixed-format P spec begin (`B`) or end (`E`). */
const pSpec = (name: string, beginOrEnd: `B` | `E`) => `     P` + name.padEnd(17) + beginOrEnd;

/**
 * Runs the formatter's indentation fixes on a mixed source, like Format Document does:
 * lines are split on any line ending (as in an LSP document) and each line keeps its own terminator.
 */
function formatIndentation(content: string, indent = 2, rules: Rules = {}) {
	const { indentErrors, indentBase } = Linter.getErrors({ uri, content, mixedSource: true }, { ...rules, indent });
	const parts = content.split(/(\r\n|\r|\n)/);
	for (const edit of getIndentEdits(indentErrors, indentBase)) {
		const line = parts[edit.line * 2];
		parts[edit.line * 2] = line.substring(0, edit.start) + edit.newText + line.substring(edit.end);
	}
	return { formatted: parts.join(``), indentErrors };
}

test('mask keeps offsets and blanks everything that is not free-form', () => {
	const lines = [
		`     H DFTACTGRP(*NO)`,
		`     D x               S             10A`,
		`      * a fixed comment`,
		directive(`/FREE`),
		`00100  dsply x;`,
		directive(`/END-FREE`),
		cSpec(``, `EVAL`, `X = 'B'`),
		free(0, `return;`.padEnd(73) + `end comment`),
		directive(`/COPY QRPGLESRC,MYCOPY`),
	];
	const content = lines.join(`\n`);

	const view = maskMixedSource(content);
	const masked = view.content.split(`\n`);

	expect(view.content.length).toBe(content.length);
	expect(masked.length).toBe(lines.length);
	masked.forEach((line, i) => expect(line.length).toBe(lines[i].length));

	expect(masked[0].trim()).toBe(``);
	expect(masked[1].trim()).toBe(``);
	expect(masked[2].trim()).toBe(``);
	// /FREE and /END-FREE mean nothing to the free-form linter
	expect(masked[3].trim()).toBe(``);
	// The sequence number in columns 1-5 is gone, the code stays in its column
	expect(masked[4]).toBe(`       dsply x;`);
	expect(masked[5].trim()).toBe(``);
	expect(masked[6].trim()).toBe(``);
	// Columns 81+ are a comment
	expect(masked[7].trim()).toBe(`return;`);
	// Other directives are kept, with `/` in column 7
	expect(masked[8]).toBe(`      /COPY QRPGLESRC,MYCOPY`);

	expect([...view.directiveLines]).toEqual([8]);
});

test('mask tracks fixed-format nesting', () => {
	const lines = [
		pSpec(`myProc`, `B`),
		cSpec(`X`, `IFEQ`, `'A'`),
		cSpec(``, `SELECT`),
		cSpec(``, `ENDSL`),
		cSpec(``, `DOW`, `X = 'A'`),
		cSpec(``, `END`),
		cSpec(`X`, `CASEQ`, `'A'`),
		cSpec(``, `ENDCS`),
		cSpec(``, `ENDIF`),
		pSpec(`myProc`, `E`),
	];

	const view = maskMixedSource(lines.join(`\n`));

	expect([...view.fixedBlockEvents.entries()]).toEqual([
		[0, { type: `open`, levels: 1, procedure: true }],
		[1, { type: `open`, levels: 1 }],
		[2, { type: `open`, levels: 2 }],
		[3, { type: `close`, levels: 2 }],
		[4, { type: `open`, levels: 1 }],
		[5, { type: `close`, levels: 1 }],
		[6, { type: `case` }],
		[7, { type: `close`, levels: 0 }],
		[8, { type: `close`, levels: 1 }],
		[9, { type: `close`, levels: 1, procedure: true }],
	]);
});

test('mixed source is not linted as free-form unless asked', () => {
	const lines = [
		`     D x               S             10A`,
		directive(`/FREE`),
		free(4, `dsply x;`),
		directive(`/END-FREE`),
	].join(`\n`);

	// Without mixedSource, the D spec is read as free-form code
	const { indentBase } = Linter.getErrors({ uri, content: lines }, { indent: 2 });
	expect(indentBase).toBe(0);

	const mixed = Linter.getErrors({ uri, content: lines, mixedSource: true }, { indent: 2 });
	expect(mixed.indentBase).toBe(MIXED_FREE_START);
	expect(mixed.indentErrors).toEqual([
		{ line: 2, currentIndent: MIXED_FREE_START + 4, expectedIndent: MIXED_FREE_START },
	]);
});

test('free-form blocks are indented from column 8, directives are left alone', () => {
	const lines = [
		`     H DFTACTGRP(*NO)`,
		`     D x               S             10A`,
		directive(`/FREE`),
		free(2, `if x = 'A';`),
		free(0, `dsply x;`),
		free(3, `endif;`),
		directive(`/END-FREE`),
		cSpec(``, `EVAL`, `X = 'B'`),
		directive(`/FREE`),
		free(0, `if x = 'C';`),
		directive(`/COPY QRPGLESRC,MYCOPY`),
		free(0, `endif;`),
		directive(`/END-FREE`),
	].join(`\n`);

	const { indentErrors } = Linter.getErrors({ uri, content: lines, mixedSource: true }, { indent: 2 });

	expect(indentErrors).toEqual([
		{ line: 3, currentIndent: 9, expectedIndent: 7 },
		{ line: 4, currentIndent: 7, expectedIndent: 9 },
		{ line: 5, currentIndent: 10, expectedIndent: 7 },
	]);
});

test('free-form code nested in fixed-format blocks', () => {
	const lines = [
		pSpec(`myProc`, `B`),
		cSpec(`X`, `IFEQ`, `'A'`),
		directive(`/FREE`),
		free(4, `dsply x;`),
		free(0, `if x = 'B';`),
		free(6, `x = 'C';`),
		free(4, `endif;`),
		directive(`/END-FREE`),
		cSpec(``, `ENDIF`),
		directive(`/FREE`),
		free(2, `return;`),
		directive(`/END-FREE`),
		pSpec(`myProc`, `E`),
		directive(`/FREE`),
		free(2, `*inlr = *on;`),
		directive(`/END-FREE`),
	].join(`\n`);

	const { indentErrors } = Linter.getErrors({ uri, content: lines, mixedSource: true }, { indent: 2 });

	expect(indentErrors).toEqual([
		// Inside P...B and IFEQ: two levels in (column 8 + 4)
		{ line: 4, currentIndent: 7, expectedIndent: 11 },
		// After P...E: back to column 8
		{ line: 14, currentIndent: 9, expectedIndent: 7 },
	]);
});

test('free-form code without /FREE (7.1 TR7+)', () => {
	const lines = [
		`     D x               S             10A`,
		free(0, `if x = 'A';`),
		free(0, `dsply x;`),
		free(0, `endif;`),
	].join(`\n`);

	const { indentErrors } = Linter.getErrors({ uri, content: lines, mixedSource: true }, { indent: 2 });

	expect(indentErrors).toEqual([
		{ line: 2, currentIndent: 7, expectedIndent: 9 },
	]);
});

test('indentation that would go past column 80 is reported but not fixable', () => {
	// Ends in column 80: valid as is, but not once moved right by 2
	const longStatement = `x = '${`A`.repeat(66)}';`;
	expect(MIXED_FREE_START + longStatement.length).toBe(80);

	const lines = [
		`     D x               S             10A`,
		free(0, `if x = 'A';`),
		free(0, longStatement),
		free(0, `dsply x;`.padEnd(73) + `end comment`),
		free(0, `endif;`),
	].join(`\n`);

	const { indentErrors } = Linter.getErrors({ uri, content: lines, mixedSource: true }, { indent: 2 });

	expect(indentErrors.length).toBe(2);
	expect(indentErrors[0].line).toBe(2);
	expect(indentErrors[0].unfixableReason).toBe(`the code would go past column 80`);
	expect(indentErrors[1].line).toBe(3);
	expect(indentErrors[1].unfixableReason).toBe(`the line has a comment after column 80`);
});

test('fixed /EXEC SQL is ignored', () => {
	const lines = [
		`     D x               S             10A`,
		`     C/EXEC SQL`,
		`     C+ SELECT 1 INTO :x FROM SYSIBM.SYSDUMMY1`,
		`     C/END-EXEC`,
		free(0, `dsply x;`),
	].join(`\n`);

	const { indentErrors, errors } = Linter.getErrors({ uri, content: lines, mixedSource: true }, { indent: 2, NoSELECTAll: true });

	expect(indentErrors).toEqual([]);
	expect(errors).toEqual([]);
});

test('rules use the fixed-format definitions and original offsets', async () => {
	const lines = [
		`     D MyVar           S             10A`,
		directive(`/FREE`),
		free(0, `myvar = 'A';`),
		directive(`/END-FREE`),
		// Fixed-format code is never reported or changed, even with the wrong case
		cSpec(``, `EVAL`, `myvar = 'B'`),
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines, mixedSource: true }, { IncorrectVariableCase: true }, cache);

	expect(errors.length).toBe(1);
	expect(errors[0].type).toBe(`IncorrectVariableCase`);
	expect(errors[0].newValue).toBe(`MyVar`);
	expect(lines.substring(errors[0].offset.start, errors[0].offset.end)).toBe(`myvar`);
});

// Formatter edits. Each test below reproduces a bug found by review.

test('free code on the first line is not moved (and formatting twice changes nothing)', () => {
	const content = [
		free(0, `ctl-opt dftactgrp(*no);`),
		free(0, `dsply 'x';`),
	].join(`\n`);

	const once = formatIndentation(content);
	expect(once.indentErrors).toEqual([]);
	expect(once.formatted).toBe(content);
	expect(formatIndentation(once.formatted).formatted).toBe(content);

	// A wrong indent on the first line is still fixed, from column 8
	const indented = [free(3, `ctl-opt dftactgrp(*no);`), free(0, `dsply 'x';`)].join(`\n`);
	expect(formatIndentation(indented).formatted).toBe(content);
});

test('code starting in column 7 is never split', () => {
	const content = [
		free(0, `if x = 'A';`),
		`      dsply x;`,
		free(0, `endif;`),
	].join(`\n`);

	const { formatted, indentErrors } = formatIndentation(content);

	expect(indentErrors.length).toBe(1);
	expect(indentErrors[0].line).toBe(1);
	expect(indentErrors[0].unfixableReason).toBe(`column 7 is not blank`);
	expect(formatted).toBe(content);
});

test('CRLF and LF line endings keep every edit on its own line', () => {
	const fixed = cSpec(``, `EVAL`, `X = 'C'`);
	// CRLF file with one LF line ending
	const content = [
		`     D x               S             10A\r\n`,
		free(0, `if x = 'A';`) + `\r\n`,
		free(0, `dsply x;`) + `\n`,
		fixed + `\r\n`,
		free(0, `dsply x;`) + `\r\n`,
		free(0, `endif;`),
	].join(``);

	const view = maskMixedSource(content);
	expect(view.content.length).toBe(content.length);
	expect(view.lines.length).toBe(6);
	expect(view.maskedLines.length).toBe(6);

	const { formatted, indentErrors } = formatIndentation(content);

	expect(indentErrors.map(error => [error.line, error.expectedIndent])).toEqual([[2, 9], [4, 9]]);
	expect(formatted).toBe([
		`     D x               S             10A\r\n`,
		free(0, `if x = 'A';`) + `\r\n`,
		free(2, `dsply x;`) + `\n`,
		fixed + `\r\n`,
		free(2, `dsply x;`) + `\r\n`,
		free(0, `endif;`),
	].join(``));
});

test('a long P-spec name is not a procedure begin', () => {
	// The B of "ByKey" is in column 24, where P-specs have their begin/end mark
	const longName = `     PgetCustomerRecordByKey...`;
	expect(longName[23]).toBe(`B`);

	const content = [
		longName,
		pSpec(``, `B`),
		directive(`/FREE`),
		free(2, `dsply x;`),
		directive(`/END-FREE`),
		pSpec(``, `E`),
		directive(`/FREE`),
		free(0, `*inlr = *on;`),
		directive(`/END-FREE`),
	].join(`\n`);

	expect(maskMixedSource(content).fixedBlockEvents.has(0)).toBe(false);
	expect(formatIndentation(content).indentErrors).toEqual([]);
});

test('on-exit in a fixed-format procedure is closed by its P-spec end', () => {
	const content = [
		pSpec(`p1`, `B`),
		directive(`/FREE`),
		free(2, `dsply x;`),
		free(2, `on-exit;`),
		free(4, `dsply y;`),
		directive(`/END-FREE`),
		pSpec(`p1`, `E`),
		pSpec(`p2`, `B`),
		directive(`/FREE`),
		free(2, `dsply x;`),
		directive(`/END-FREE`),
		pSpec(`p2`, `E`),
		directive(`/FREE`),
		free(0, `*inlr = *on;`),
		directive(`/END-FREE`),
	].join(`\n`);

	expect(formatIndentation(content).indentErrors).toEqual([]);
});

test('a fixed-format block closed by free-form code', () => {
	const content = [
		cSpec(`X`, `IFEQ`, `'A'`),
		cSpec(``, `DO`),
		cSpec(``, `SELECT`),
		directive(`/FREE`),
		// Closes the fixed SELECT: back inside the DO
		free(4, `endsl;`),
		directive(`/END-FREE`),
		// Closes the DO, not the SELECT: back inside the IF
		cSpec(``, `END`),
		directive(`/FREE`),
		free(2, `dsply x;`),
		directive(`/END-FREE`),
		cSpec(``, `ENDIF`),
		directive(`/FREE`),
		free(0, `*inlr = *on;`),
		directive(`/END-FREE`),
	].join(`\n`);

	expect(formatIndentation(content).indentErrors).toEqual([]);
});

test('free-form blocks closed by fixed-format code', () => {
	const content = [
		directive(`/FREE`),
		free(0, `select;`),
		free(2, `when x = 'A';`),
		free(4, `dsply x;`),
		directive(`/END-FREE`),
		cSpec(``, `ENDSL`),
		directive(`/FREE`),
		free(0, `dcl-proc p;`),
		free(2, `dsply x;`),
		directive(`/END-FREE`),
		pSpec(`p`, `E`),
		directive(`/FREE`),
		free(0, `*inlr = *on;`),
		directive(`/END-FREE`),
	].join(`\n`);

	expect(formatIndentation(content).indentErrors).toEqual([]);
});

test('double-byte text counts the columns it takes on IBM i', () => {
	// 10 Japanese characters: 10 in the editor, 1 + 20 + 1 = 22 columns on IBM i (shift-out, 2 bytes each, shift-in)
	const japanese = `日本語のテキストです`;
	const statement = `x = '${japanese}' + '${`A`.repeat(39)}';`;
	const line = free(0, statement);
	// 68 characters in the editor, exactly 80 columns on IBM i: valid as is, but not once moved right
	expect(line.length).toBe(68);

	expect(getUnsafeIndentReason(line, line, MIXED_FREE_START, -2)).toBeUndefined();
	expect(getUnsafeIndentReason(line, line, MIXED_FREE_START, 2)).toBe(`the code would go past column 80`);
	expect(getUnsafeIndentReason(free(0, `x = '${japanese}';`), free(0, `x = '${japanese}';`), MIXED_FREE_START, 2)).toBeUndefined();

	// The comment area starts after column 80 on IBM i: here after 68 characters
	const withComment = free(0, `dsply '${japanese}';`.padEnd(61)) + `comment`;
	const masked = maskMixedSource(withComment).maskedLines[0];
	expect(masked.trimEnd()).toBe(free(0, `dsply '${japanese}';`));
	expect(getUnsafeIndentReason(withComment, masked, MIXED_FREE_START, -2)).toBe(`the line has a comment after column 80`);

	// Single-byte text is unchanged: column 80 is character 80
	const ascii = free(0, `x = '${`A`.repeat(66)}';`);
	expect(ascii.length).toBe(80);
	expect(getUnsafeIndentReason(ascii, ascii, MIXED_FREE_START, -2)).toBeUndefined();
	expect(getUnsafeIndentReason(ascii, ascii, MIXED_FREE_START, 2)).toBe(`the code would go past column 80`);
});

test('an insertion point inside blanked text is recognised', () => {
	const original = `     C                   EVAL      X = 1\r\n       dsply x;\n     D y               S             10A`;
	const view = maskMixedSource(original);

	// Inside the fixed C-spec: between two blanks, and on the opcode
	expect(original.substring(29, 31)).toBe(`  `);
	expect(touchesMaskedText(view, original, { start: 30, end: 30 })).toBe(true);
	expect(touchesMaskedText(view, original, { start: 25, end: 29 })).toBe(true);
	// In the free-form line: at its start, inside it and at its end
	const dsply = original.indexOf(`dsply`);
	expect(touchesMaskedText(view, original, { start: dsply, end: dsply })).toBe(false);
	expect(touchesMaskedText(view, original, { start: dsply, end: dsply + 5 })).toBe(false);
	expect(touchesMaskedText(view, original, { start: dsply + 8, end: dsply + 8 })).toBe(false);
	// Columns 1-7 of the free-form line, and the D-spec on the last line
	expect(touchesMaskedText(view, original, { start: dsply - 3, end: dsply - 3 })).toBe(true);
	expect(touchesMaskedText(view, original, { start: original.length - 3, end: original.length - 3 })).toBe(true);
});

test('a statement on several lines at the top of the source opens its block', () => {
	const lines = [
		free(0, `dcl-pr getX char(10)`),
		free(9, `extproc('GETX');`),
		free(2, `id int(10) const;`),
		free(0, `end-pr;`),
		free(0, `if a = 1 and`),
		free(3, `b = 2;`),
		free(2, `dsply x;`),
		free(0, `endif;`),
	];
	const content = lines.join(`\n`);
	const { formatted, indentErrors } = formatIndentation(content);
	expect(indentErrors).toEqual([]);
	expect(formatted).toBe(content);

	// It is still checked: a wrong indent on the first line is fixed
	const shifted = [free(1, `if a = 1 and`), free(3, `b = 2;`), free(2, `dsply x;`), free(0, `endif;`)];
	expect(formatIndentation(shifted.join(`\n`)).formatted).toBe([free(0, `if a = 1 and`), ...shifted.slice(1)].join(`\n`));
});

test('a comment with something in column 6 is never moved', () => {
	const lines = [
		directive(`/FREE`),
		free(0, `if a = 1;`),
		`     C// comment`,
		free(2, `dsply x;`),
		free(0, `endif;`),
		directive(`/END-FREE`),
	];
	const content = lines.join(`\n`);
	// Comments are only checked with PrettyComments
	const { formatted, indentErrors } = formatIndentation(content, 2, { PrettyComments: true });
	expect(formatted).toBe(content);
	expect(indentErrors.map(error => [error.line, error.unfixableReason])).toEqual([[2, `column 6 is not blank`]]);
});

test('a comment after column 80 ending with ... does not hide a procedure begin', () => {
	const begin = pSpec(`p1`, `B`).padEnd(80) + `see below...`;
	expect(maskMixedSource(begin).fixedBlockEvents.get(0)).toEqual({ type: `open`, levels: 1, procedure: true });
	// A long name, ending with ... in columns 7-80, still isn't one
	expect(maskMixedSource(`     PgetCustomerB...`).fixedBlockEvents.get(0)).toBeUndefined();

	const content = [
		begin,
		directive(`/FREE`),
		free(2, `dsply x;`),
		directive(`/END-FREE`),
		pSpec(`p1`, `E`),
	].join(`\n`);
	const { formatted, indentErrors } = formatIndentation(content);
	expect(indentErrors).toEqual([]);
	expect(formatted).toBe(content);
});
