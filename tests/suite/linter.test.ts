
import * as path from "path";
import setupParser from "../parserSetup";
import Linter from "../../language/ile/linter";
import { test, expect } from "vitest";
import { tokenise } from "../../language/ile/tokens";
import { assertCache, assertFound, assertScope } from "../utils";

const parser = setupParser();
const uri = `source.rpgle`;
const includeUri = `source.rpgleinc`;
const memberIncludeUri = `/LIB/SRC/MEMBER.RPGLEINC?readonly`;

function getMissingSemicolonErrors(lines: string) {
	return Linter.getErrors({ uri, content: lines }, {
		MissingSemicolon: true,
	}).errors.filter(error => error.type === `MissingSemicolon`);
}

function endOfLineOffset(lines: string, line: string) {
	return lines.indexOf(line) + line.length - 1;
}

test("linter_missing_semicolon_before_declaration", () => {
	const lines = [
		`**FREE`,
		`Dcl-ds ds1 Qualified Inz;`,
		`  subfield1 Char(10);`,
		`End-ds`,
		`Dcl-ds ds2 Qualified Inz;`,
		`  subfield1 Char(10);`,
		`End-ds;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].type).toBe(`MissingSemicolon`);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `End-ds`));
});

test("linter_missing_semicolon_ignores_local_declarations", () => {
	const lines = [
		`**FREE`,
		`Begsr DemoSubroutine;`,
		`  Dcl-s mode Char(1);`,
		`  Dcl-s subroutineMessage Varchar(50);`,
		`Endsr;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(0);
});

test("linter_missing_semicolon_after_procedure_declaration", () => {
	const lines = [
		`**FREE`,
		`Dcl-Proc CalculateDiscount`,
		`  Dcl-Pi CalculateDiscount Packed(7:2);`,
		`    cost Packed(7:2) Value;`,
		`  End-Pi;`,
		`End-Proc;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	const missingSemicolonErrors = errors.filter(error => error.type === `MissingSemicolon`);
	expect(missingSemicolonErrors).toHaveLength(1);
	expect(missingSemicolonErrors[0].offset.start).toBe(endOfLineOffset(lines, `Dcl-Proc CalculateDiscount`));
});

test("linter_missing_semicolon_before_elseif", () => {
	const lines = [
		`**FREE`,
		`If mode = 'A';`,
		`  subroutineMessage = 'Mode A'`,
		`Elseif mode = 'B';`,
		`  subroutineMessage = 'Mode B';`,
		`Endif;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].type).toBe(`MissingSemicolon`);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `  subroutineMessage = 'Mode A'`));
});

test("linter_missing_semicolon_reports_each_block_boundary", () => {
	const lines = [
		`**FREE`,
		`Else;`,
		`  subroutineMessage = 'Other mode'`,
		`Endif`,
		`Select;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(2);
	expect(errors.map(error => error.offset.start)).toEqual([
		endOfLineOffset(lines, `  subroutineMessage = 'Other mode'`),
		endOfLineOffset(lines, `Endif`),
	]);
});

test("linter_missing_semicolon_after_endsl", () => {
	const lines = [
		`**FREE`,
		`Endsl`,
		`ShowMessage('Other case');`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `Endsl`));
});

test("linter_missing_semicolon_before_exec_sql", () => {
	const lines = [
		`**FREE`,
		`Ctl-Opt DftActGrp(*No)`,
		`Exec SQL`,
		`  Set Option Commit = *None`,
		`Dcl-Pr GetCurrentUser Varchar(50);`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(2);
	expect(errors.map(error => error.offset.start)).toEqual([
		endOfLineOffset(lines, `Ctl-Opt DftActGrp(*No)`),
		endOfLineOffset(lines, `  Set Option Commit = *None`),
	]);
});

test("linter_missing_semicolon_ignores_valid_multiline_sql", () => {
	const lines = [
		`**FREE`,
		`Ctl-Opt DftActGrp(*No) ActGrp(*New) Option(*SrcStmt:*NoDebugIo);`,
		``,
		`Exec SQL`,
		`  Set Option Commit = *None,`,
		`             Closqlcsr = *EndMod,`,
		`             Datfmt = *Iso;`,
		``,
		`Dcl-Pr GetCurrentUser Varchar(50);`,
		`End-Pr;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_consecutive_sql_blocks", () => {
	const lines = [
		`**FREE`,
		`Exec SQL`,
		`  Values Current Timestamp`,
		`    Into :result;`,
		``,
		`Exec SQL`,
		`  Select * From table Into :dsprueba;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_between_prototypes", () => {
	const lines = [
		`**FREE`,
		`Dcl-Pr GetServerTimestamp Timestamp`,
		`End-Pr`,
		`Dcl-Pr FormatMessage Varchar(200);`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	// `Dcl-Pr ... End-Pr;` is a single valid statement: only the `;` after `End-Pr` is missing
	expect(errors).toHaveLength(1);
	expect(errors.map(error => error.offset.start)).toEqual([
		endOfLineOffset(lines, `End-Pr`),
	]);
});

test("linter_missing_semicolon_in_prototype_parameters", () => {
	const lines = [
		`**FREE`,
		`Dcl-Pr AddAmounts Packed(9:2)`,
		`  leftValue Packed(9:2) Const`,
		`  rightValue Packed(9:2) Const;`,
		`End-Pr;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(2);
	expect(errors.map(error => error.offset.start)).toEqual([
		endOfLineOffset(lines, `Dcl-Pr AddAmounts Packed(9:2)`),
		endOfLineOffset(lines, `  leftValue Packed(9:2) Const`),
	]);
});

test("linter_missing_semicolon_between_procedure_calls", () => {
	const lines = [
		`**FREE`,
		`ShowMessage(FormatMessage('FOR' : %Char(SumRange(5))))`,
		`ShowMessage(FormatMessage('MONITOR' : SafeDivide(10 : 0)));`,
		`Exsr DemoSubroutine;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `ShowMessage(FormatMessage('FOR' : %Char(SumRange(5))))`));
});

test("linter_missing_semicolon_ignores_concatenation_continuation", () => {
	const lines = [
		`**FREE`,
		`message = 'Hola ' +`,
		`  'Mundo';`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_assignment_continuation", () => {
	const lines = [
		`**FREE`,
		`currentTs =`,
		`  GetServerTimestamp();`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_binary_and_call_continuations", () => {
	const lines = [
		`**FREE`,
		`message = 'Hola ' + 'Mundo';`,
		`result = a -`,
		`  b;`,
		`myProc(parm1 :`,
		`  parm2);`,
		`myProc(parm1`,
		`  :parm2);`,
		`message = 'Hola'`,
		`  + ' Mundo';`,
		`result = a`,
		`  -`,
		`  b;`,
		`myProc(parm1`,
		`  :parm2`,
		`  :parm3);`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_leading_plus_continuation", () => {
	const lines = [
		`**FREE`,
		`message = 'Hola'`,
		`  + ' Mundo';`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_leading_minus_continuation", () => {
	const lines = [
		`**FREE`,
		`result = a`,
		`  -`,
		`  b;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_three_parameter_call_continuation", () => {
	const lines = [
		`**FREE`,
		`myProc(parm1`,
		`  :parm2`,
		`  :parm3);`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_leading_arithmetic_and_comparison_operators", () => {
	const lines = [
		`**FREE`,
		`result = a`,
		`  * b`,
		`  * c;`,
		`result = a`,
		`  / b`,
		`  / c;`,
		`If amount`,
		`  >= minimum;`,
		`Endif;`,
		`If status`,
		`  <> 'X';`,
		`Endif;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_nested_call_continuation", () => {
	const lines = [
		`**FREE`,
		`myProc(`,
		`  FormatMessage(`,
		`    title`,
		`    : value`,
		`    : value2`,
		`    : value3`,
		`  )`,
		`);`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_compound_assignment_continuation", () => {
	const lines = [
		`**FREE`,
		`count +=`,
		`  1;`,
		`count -=`,
		`  1;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_comment_markers_in_strings", () => {
	const lines = [
		`**FREE`,
		`url = 'https://example.com';`,
		`Dsply url;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_reports_unterminated_final_statement", () => {
	const lines = [
		`**FREE`,
		`Dcl-s value Char(10)`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `Dcl-s value Char(10)`));
});

test("linter_missing_semicolon_reports_incomplete_final_expression", () => {
	const lines = [
		`**FREE`,
		`result = a +`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `result = a +`));
});

test("linter_missing_semicolon_reports_incomplete_final_expression_with_comment", () => {
	const lines = [
		`**FREE`,
		`result = a + // unfinished`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `result = a +`));
});

test("linter_missing_semicolon_only_checks_free_format_sources", () => {
	const lines = [
		`Dcl-s value Char(10)`,
		`result = a +`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_compiler_directives_and_content_after_eof", () => {
	const lines = [
		`**FREE`,
		`/Copy definitions`,
		`/If Defined(TEST)`,
		`/Endif`,
		`/Eject`,
		`/Space 2`,
		`/Restore`,
		`/Overload`,
		`/EOF`,
		`result = incomplete`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_reports_incomplete_continuations_before_assignments", () => {
	const lines = [
		`**FREE`,
		`result = a +`,
		`other = 1;`,
		`If a = b And`,
		`other = 1;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors.map(error => error.offset.start)).toEqual([
		endOfLineOffset(lines, `result = a +`),
		endOfLineOffset(lines, `If a = b And`),
	]);
});

test("linter_missing_semicolon_reports_incomplete_continuations_before_opcodes", () => {
	const lines = [
		`**FREE`,
		`result = a +`,
		`Dsply result;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `result = a +`));
});

test("linter_missing_semicolon_reports_unterminated_calls_before_rpg_statements", () => {
	const lines = [
		`**FREE`,
		`Callp Process(a,`,
		`  b`,
		`If condition;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `  b`));
});

test("linter_missing_semicolon_reports_unterminated_sql_before_assignment", () => {
	const lines = [
		`**FREE`,
		`Exec SQL`,
		`  Select *`,
		`  From table`,
		`currentUser = GetCurrentUser();`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `  From table`));
});

test("linter_missing_semicolon_reports_unterminated_indented_sql_before_rpg", () => {
	const lines = [
		`**FREE`,
		`Dcl-Proc TestSql;`,
		`  Exec SQL`,
		`    Select name`,
		`      From sample_table`,
		`  value = GetValue();`,
		`End-Proc;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `      From sample_table`));
});

test("linter_missing_semicolon_ignores_sql_for_read_only", () => {
	const lines = [
		`**FREE`,
		`Exec SQL`,
		`  Select name`,
		`    From sample_table`,
		`    For Read Only;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_sql_case_clauses", () => {
	const lines = [
		`**FREE`,
		`Exec SQL`,
		`  Select Case`,
		`    When status = 'A' Then 'Active'`,
		`    Else 'Inactive'`,
		`  End`,
		`  From sample_table;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_ignores_semicolons_in_sql_comments", () => {
	const lines = [
		`**FREE`,
		`Exec SQL`,
		`  Select name`,
		`    From sample_table -- ;`,
		`Dsply 'SQL completed';`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `    From sample_table`));
});

test("linter_missing_semicolon_reports_unterminated_sql_before_opcode", () => {
	const lines = [
		`**FREE`,
		`Exec SQL`,
		`  Select name`,
		`    From sample_table`,
		`Dsply 'SQL completed';`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `    From sample_table`));
});

test("linter_missing_semicolon_reports_ellipsis_before_new_statement", () => {
	const lines = [
		`**FREE`,
		`result = a ...`,
		`Callp Process();`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors).toHaveLength(1);
	expect(errors[0].offset.start).toBe(endOfLineOffset(lines, `result = a ...`));
});

test("linter_missing_semicolon_ignores_multiline_conditions", () => {
	const lines = [
		`**FREE`,
		`If message And`,
		`  message Or`,
		`  message;`,
		`Endif;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_indent_multi_1", async () => {
	const lines = [
		`**FREE`,
		`Begsr shouldBeGood;`,
		`  If a`,
		`  and b`,
		`      or c;`,
		`    clear x;`,
		`  Endif;`,
		`  If a // comment`,
		`  and b // comment`,
		`      or c; // comment`,
		`    clear x;`,
		`  Elseif x`,
		`  and y`,
		`      or z;`,
		`    Dou not x`,
		`    and not y`,
		`    and not z;`,
		`      clear z;`,
		`    Enddo;`,
		`  Endif;`,
		`Endsr;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(0);
});

test("linter_indent_multi_2", async () => {
	const lines = [
		`**FREE`,
		`Begsr shouldError;`,
		`  If a`,
		` and b`,
		`      or c;`,
		`     clear x;`,
		`  Endif;`,
		`Endsr;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(1);
	expect(indentErrors[0].line).toBe(5);
	expect(indentErrors[0].currentIndent).toBe(5);
	expect(indentErrors[0].expectedIndent).toBe(4);
});

test("linter_invalid_statement", async () => {
	const lines = [
		`**FREE`,
		`Dcl-s abcd char(5); Dsply 'This is bad but shouldn't error';`,
		`Begsr shouldError;`,
		`Endsr;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(0);
});

test("linter1_indent", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`// My variable`,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`  // Inside if`,
		`MyVariable2 = 'Hello world';`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(1);
	expect(indentErrors[0].line).toBe(11);
	expect(indentErrors[0].currentIndent).toBe(0);
	expect(indentErrors[0].expectedIndent).toBe(2);
});

/**
  * Testing spaces before the EOL
  */
test("linter1_1_indent", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`// Prototype`,
		`Dcl-Pr printf Int(10) ExtProc('printf');`,
		`  format Pointer Value Options(*String); `, //This space at the end was causing an indent error on the next line
		`END-PR;`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`  // Inside if`,
		`  MyVariable2 = 'Hello world';`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(0);
});

test("linter2_indent", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`  // Inside if`,
		`MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      // First when`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`      // Second when`,
		`        MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(2);

	expect(indentErrors[0].line).toBe(10);
	expect(indentErrors[0].currentIndent).toBe(0);
	expect(indentErrors[0].expectedIndent).toBe(2);

	expect(indentErrors[1].line).toBe(17);
	expect(indentErrors[1].currentIndent).toBe(8);
	expect(indentErrors[1].expectedIndent).toBe(6);
});

test('linter2_indent_other', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`  // Inside if`,
		`MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      // First when`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`      // Second when`,
		`        MyVariable2 = 'YOYOYO';`,
		`    Other;`,
		`      // Second when`,
		`      MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).to.equal(2);
	expect(indentErrors[0].line).to.equal(10);
	expect(indentErrors[0].currentIndent).to.equal(0);
	expect(indentErrors[0].expectedIndent).to.equal(2);
	expect(indentErrors[1].line).to.equal(17);
	expect(indentErrors[1].currentIndent).to.equal(8);
	expect(indentErrors[1].expectedIndent).to.equal(6);
});

test('linter3_indent', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`        MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		``,
		`  MyVariable2 = 'YOYOYO';`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).to.equal(3);
	expect(indentErrors[0].line).to.equal(9);
	expect(indentErrors[0].currentIndent).to.equal(0);
	expect(indentErrors[0].expectedIndent).to.equal(2);
	expect(indentErrors[1].line).to.equal(14);
	expect(indentErrors[1].currentIndent).to.equal(8);
	expect(indentErrors[1].expectedIndent).to.equal(6);
	expect(indentErrors[2].line).to.equal(18);
	expect(indentErrors[2].currentIndent).to.equal(2);
	expect(indentErrors[2].expectedIndent).to.equal(0);
});

test('linter4', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = '';`,
		``,
		`If myVariable2 = '';`,
		`  MyVariable2 = 'Hello world';`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequireBlankSpecial: true
	}, cache);

	expect(errors.length).to.equal(2);
	expect(errors[0].type).to.equal('RequireBlankSpecial');
	expect(errors[0].offset.start).to.equal(76);
	expect(errors[0].offset.end).to.equal(78);
	expect(errors[0].newValue).to.equal('*BLANK');
	expect(errors[1].type).to.equal('RequireBlankSpecial');
	expect(errors[1].offset.start).to.equal(98);
	expect(errors[1].offset.end).to.equal(100);
	expect(errors[1].newValue).to.equal('*BLANK');
});

test('linter5', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = '';`,
		``,
		`If MyVariable2 = '';`,
		`  If *on = *on;`,
		`    Myvariable2 = 'Hello world';`,
		`  Endif;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).to.equal(2);
	expect(errors[0].type).to.equal('IncorrectVariableCase');
	expect(errors[0].offset.start).to.equal(62);
	expect(errors[0].offset.end).to.equal(73);
	expect(errors[0].newValue).to.equal('MyVariable2');
	expect(errors[1].type).to.equal('IncorrectVariableCase');
	expect(errors[1].offset.start).to.equal(122);
	expect(errors[1].offset.end).to.equal(133);
	expect(errors[1].newValue).to.equal('MyVariable2');
});

test('linter6', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`        MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		StringLiteralDupe: true
	}, cache);

	expect(errors.length).to.equal(2);
	expect(errors[0].type).to.equal('StringLiteralDupe');
	expect(errors[0].offset.start).to.equal(239);
	expect(errors[0].offset.end).to.equal(247);
	expect(errors[1].type).to.equal('StringLiteralDupe');
	expect(errors[1].offset.start).to.equal(271);
	expect(errors[1].offset.end).to.equal(279);
});

test.each([`LF`, `CRLF`])(`StringLiteralDupe skips empty assignments in a loop (%s)`, async lineEnding => {
	const lines = [
		`**FREE`,
		`ctl-opt main(example);`,
		`dcl-proc example;`,
		`  dcl-s a char(10);`,
		`  dcl-s b char(10);`,
		`  dcl-s c uns(10);`,
		`  for c = 1 to 100;`,
		`    a = '';`,
		`    b = '';`,
		`    a = 'sample';`,
		`    b = 'sample';`,
		`  endfor;`,
		`end-proc;`
	].join(lineEnding === `CRLF` ? `\r\n` : `\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, { StringLiteralDupe: true }, cache);

	expect(errors.map(({ type, offset }) => [type, offset.line])).toEqual([
		[`StringLiteralDupe`, 9],
		[`StringLiteralDupe`, 10]
	]);

	const { errors: blankErrors } = Linter.getErrors({ uri, content: lines }, {
		StringLiteralDupe: true,
		RequireBlankSpecial: true
	}, cache);

	expect(blankErrors.filter(error => error.type === `RequireBlankSpecial`).map(error => error.offset.line)).toEqual([7, 8]);
});

test.each([`' '`, `''''`])(`StringLiteralDupe still reports duplicates of %s`, literal => {
	const lines = [
		`**FREE`,
		`dcl-s a char(10);`,
		`dcl-s b char(10);`,
		`a = ${literal};`,
		`b = ${literal};`
	].join(`\n`);
	const { errors } = Linter.getErrors({ uri, content: lines }, { StringLiteralDupe: true });
	const duplicateLines = errors.filter(error => error.type === `StringLiteralDupe`).map(error => error.offset.line);

	expect([...new Set(duplicateLines)]).toEqual([3, 4]);
});

test('linter6_lf', async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-S Myotherthing char(10);`,
		``,
		`dsply 'hello friends'`,
		`      + 'hello friends' + ''`,
		`    + myotherthing;`,
		`    `
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		StringLiteralDupe: true,
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).to.equal(3);

	expect(errors).toContainEqual({
		offset: { start: 95, end: 107 },
		type: 'IncorrectVariableCase',
		newValue: 'Myotherthing'
	});

	expect(errors).toContainEqual({
		offset: { start: 44, end: 59, line: 4 },
		type: 'StringLiteralDupe',
		newValue: undefined
	});

	expect(errors).toContainEqual({
		offset: { start: 68, end: 83, line: 5 },
		type: 'StringLiteralDupe',
		newValue: undefined
	});
});

test('linter6_crlf', async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-S Myotherthing char(10);`,
		``,
		`dsply 'hello friends'`,
		`      + 'hello friends' + ''`,
		`    + myotherthing;`,
		`    `
	].join(`\r\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		StringLiteralDupe: true,
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).to.equal(3);

	expect(errors).toContainEqual({
		offset: { start: 101, end: 113 },
		type: 'IncorrectVariableCase',
		newValue: 'Myotherthing'
	});

	expect(errors).toContainEqual({
		offset: { start: 48, end: 63, line: 4 },
		type: 'StringLiteralDupe',
		newValue: undefined
	});

	expect(errors).toContainEqual({
		offset: { start: 73, end: 88, line: 5 },
		type: 'StringLiteralDupe',
		newValue: undefined
	});
});

test('linter7_casing1', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`        MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: 'if', expected: 'If' },
			{ operation: 'endif', expected: 'Endif' },
			{ operation: 'select', expected: 'SELECT' },
		]
	}, cache);

	expect(errors.length).to.equal(1);

	expect(errors[0]).toMatchObject({
		offset: { start: 141, end: 147 },
		type: 'SpecificCasing',
		newValue: 'SELECT'
	});
});

test("linter7_casing2", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`        MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: `ctl-opt`, expected: `Ctl-OPT` },
		]
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		offset: { start: 8, end: 15 },
		type: `SpecificCasing`,
		newValue: `Ctl-OPT`
	});
});

test("linter7_casing3", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`        MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: `dcl-s`, expected: `DCL-S` },
		]
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		offset: { start: 33, end: 38 },
		type: `SpecificCasing`,
		newValue: `DCL-S`
	});
});

test("linter7_casing4", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-S MyVariable1 Varchar(20);`,
		`Dcl-S MyVariable2 Char(20);`,
		``,
		`myVariable2 = 'Hello world';`,
		``,
		`If myVariable1 = *blank;`,
		`  MyVariable1 = %Trim(myVariable2);`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: `%trim`, expected: `%trim` },
		]
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		offset: { start: 164, end: 169 },
		type: `SpecificCasing`,
		newValue: `%trim`
	});
});

test("linter7_casing5", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-S MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`        MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: `dcl-s`, expected: `Dcl-S` },
			{ operation: `ctl-opt`, expected: `Ctl-Opt` },
		]
	}, cache);

	expect(errors.length).toBe(0);
});

test("linter7_casing6", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-S MyVariable1 Varchar(20);`,
		`Dcl-S MyVariable2 Char(20);`,
		``,
		`myVariable2 = 'Hello world';`,
		``,
		`If myVariable1 = *blank;`,
		`  MyVariable1 = %Trim(myVariable2);`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: `*declare`, expected: `*upper` },
		]
	}, cache);

	expect(errors.length).toBe(3);
	expect(errors[0].newValue).toBe(`CTL-OPT`);
	expect(errors[1].newValue).toBe(`DCL-S`);
	expect(errors[2].newValue).toBe(`DCL-S`);
});

test("linter7_casing7", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-S MyVariable1 Varchar(20);`,
		`Dcl-S MyVariable2 Char(20);`,
		``,
		`myVariable2 = 'Hello world';`,
		``,
		`If myVariable1 = *blank;`,
		`  MyVariable1 = %Trim(myVariable2);`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: `ctl-opt`, expected: `Ctl-Opt` },
			{ operation: `*declare`, expected: `*upper` },
		]
	}, cache);

	expect(errors.length).toBe(2);
	expect(errors[0].newValue).toBe(`DCL-S`);
	expect(errors[1].newValue).toBe(`DCL-S`);
});

test("linter7_casing8", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-S MyVariable1 Varchar(20);`,
		`Dcl-S MyVariable2 Char(20);`,
		``,
		`myVariable2 = 'Hello world';`,
		``,
		`If myVariable1 = *blank;`,
		`  MyVariable1 = %Trim(myVariable2);`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: `ctl-opt`, expected: `Ctl-Opt` },
			{ operation: `*declare`, expected: `*LOWER` },
		]
	}, cache);

	expect(errors.length).toBe(2);
	expect(errors[0].newValue).toBe(`dcl-s`);
	expect(errors[1].newValue).toBe(`dcl-s`);
});

test("linter7_casing9", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-S MyVariable1 Varchar(20);`,
		`Dcl-S MyVariable2 Char(20);`,
		``,
		`myVariable2 = 'Hello world';`,
		``,
		`If myVariable1 = *blank;`,
		`  MyVariable1 = %Trim(myVariable2);`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SpecificCasing: [
			{ operation: `*bif`, expected: `*lower` },
		]
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0].newValue).toBe(`%trim`);
});

test('linter7_casing10', async () => {
	const lines = [
		`**free`,
		``,
		`dcl-s sFirstName char(10);`,
		`dcl-s sEmpNo char(6);`,
		``,
		`Exec Sql`,
		`  // Break The Parser`,
		`  Select`,
		`    empno`,
		`  Into`,
		`    :sEmpNo`,
		`  From`,
		`    sample.employee`,
		`  Where`,
		`    firstnme = :SFIRSTNAME;`,
		``,
		`return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).to.equal(1);
	expect(errors[0].offset.start).to.equal(178);
	expect(errors[0].offset.end).to.equal(188);
	expect(errors[0].newValue).to.equal('sFirstName');
});

test('linter7_casing11', async () => {
	const lines = [
		`**free`,
		``,
		`dcl-s sFirstName char(10);`,
		`dcl-s sEmpNo char(6);`,
		``,
		`Exec Sql`,
		`  // Break The Parser`,
		`  Select`,
		`    sempno`,
		`  Into`,
		`    :sempno`,
		`  From`,
		`    sample.employee`,
		`  Where`,
		`    firstnme = :SFIRSTNAME;`,
		``,
		`return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).to.equal(2);

	expect(errors).toContainEqual({
		offset: { start: 121, end: 127 },
		type: 'IncorrectVariableCase',
		newValue: 'sEmpNo'
	});

	expect(errors).toContainEqual({
		offset: { start: 179, end: 189 },
		type: 'IncorrectVariableCase',
		newValue: 'sFirstName'
	});
});

test('linter7_casing12', async () => {
	const lines = [
		`**free`,
		``,
		`dcl-s NULL pointer inz(*NULL);`,
		`dcl-s amount1 packed(7:2);`,
		`dcl-s amount2 packed(7:2);`,
		`dcl-s amount3 packed(7:2);`,
		`dcl-s amount4 packed(7:2);`,
		`dcl-s amount5 packed(7:2);`,
		``,
		`// Watch null move left`,
		`Exec Sql`,
		`  select`,
		`    max(case when bonus < 900 then bonus else null end),`,
		``,
		`    max(case when bonus < 800 then bonus else null end),`,
		``,
		`    max(case when bonus < 700 then bonus else null end),`,
		``,
		`    max(case when bonus < 600 then bonus else null end),`,
		``,
		`    max(case when bonus < 500 then bonus else null end)`,
		`  into`,
		`    :amount1,:amount2,:amount3,:amount4,:amount5`,
		`  from`,
		`    sample.employee;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).to.equal(0);
});

test('linter8', async () => {
	const lines = [
		`**FREE`,
		`ctl-opt debug nomain option(*nodebugio: *srcstmt) ;`,
		`dcl-proc BASE36ADD export ;`,
		`  dcl-pi BASE36ADD varchar(50);`,
		`    PI_Value varchar(50) const; // Input value`,
		`  end-pi BASE36ADD;`,
		`  dcl-s a char(1);`,
		`  if a ='/';`,
		`    a=' ';`,
		`    a= BASE36ADD;`,
		`  endif;`,
		`  return a;`,
		`end-proc BASE36ADD;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequiresParameter: true
	}, cache);

	expect(errors.length).to.equal(1);
	expect(errors[0]).toMatchObject({
		offset: { start: 236, end: 245 },
		type: 'RequiresParameter'
	});
});

test('linter_Do_Not_Require_Parameters_For_Control_Options', async () => {
	const lines = [
		`**FREE`,
		`ctl-opt main(main) ;`,
		`dcl-proc main ;`,
		`  return ;`,
		`end-proc main ;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequiresParameter: true
	}, cache);

	expect(errors.length).to.equal(0);
});

test('linter_Do_Not_Require_Parameters_For_Compile_Directives', async () => {
	const lines = [
		`**FREE`,
		`/if defined(MYPROCEDURE);`,
		`/eof;`,
		`/endif;`,
		`/define ;`,
		`dcl-pr MYPROCEDURE;`,
		`end-pr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequiresParameter: true
	}, cache);

	expect(errors.length).to.equal(0);
});

test('linter9', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`Dcl-Proc theProcedure;`,
		`  Dcl-Pi *N;`,
		`    newValue Char(20);`,
		`  End-Pi;`,
		`  Dcl-S localVar Char(20);`,
		`  localvar = newValue;`,
		`  Myvariable2 = localvar;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(cache.variables.length).to.equal(1);
	expect(cache.constants.length).to.equal(1);
	expect(cache.procedures.length).to.equal(1);
	expect(cache.procedures[0].subItems.length).to.equal(1);

	expect(errors.length).to.equal(3);

	expect(errors).toContainEqual({
		offset: { start: 194, end: 202 },
		type: 'IncorrectVariableCase',
		newValue: 'localVar'
	});

	expect(errors).toContainEqual({
		offset: { start: 217, end: 228 },
		type: 'IncorrectVariableCase',
		newValue: 'MyVariable2'
	});

	expect(errors).toContainEqual({
		offset: { start: 231, end: 239 },
		type: 'IncorrectVariableCase',
		newValue: 'localVar'
	});
});

test('linter10', async () => {
	const lines = [
		`**FREE`,
		`ctl-opt debug option(*nodebugio: *srcstmt);`,
		`dcl-ds mything DIM(8) PERRCD(3) CTDATA;`,
		`end-ds;`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`MyVariable2 = 'Hello world';`,
		`Endif;`,
		`Return;`,
		``,
		`**CTDATA ARC`,
		`Toronto        12:15:00Winnipeg       13:23:00Calgary        15:44:00`,
		`Sydney         17:24:30Edmonton       21:33:00Saskatoon      08:40:00`,
		`Regina         12:33:00Vancouver      13:20:00`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoCTDATA: true
	}, cache);

	expect(errors.length).to.equal(2);

	expect(errors[0]).toMatchObject({
		type: 'NoCTDATA',
		offset: { start: 51, end: 89 }
	});

	expect(errors[1]).toMatchObject({
		offset: { start: 222, end: 230 },
		type: 'NoCTDATA'
	});
});

test('linter11', async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-c HELLO 'hello friends';`,
		`Dcl-S Myotherthing char(10);`,
		``,
		`dsply 'hello friends'`,
		`      + 'hello friends' + ''`,
		`    + 'oioi';`,
		`    `
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		StringLiteralDupe: true
	}, cache);

	expect(errors.length).to.equal(2);

	expect(errors[0]).toMatchObject({
		offset: { start: 73, end: 88 },
		type: 'StringLiteralDupe',
		newValue: 'HELLO'
	});

	expect(errors[1]).toMatchObject({
		offset: { start: 97, end: 112 },
		type: 'StringLiteralDupe',
		newValue: 'HELLO'
	});
});

test('linter12', async () => {
	const lines = [
		`**free`,
		`If 2 = 2;`,
		`  localvar = 'Hello' + `,
		`    'World';`,
		`Else;`,
		`  buyralg_setbu_aprordr(buyralg_getbu_aprordr + `,
		`    arrayapr(wkind));  // 10-26-2016`,
		`Endif;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).to.equal(0);
});

test('linter13', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`// my constant`,
		`// second line`,
		`Dcl-C theConstant 'Hello world';`,
		`  // comment with bad indent`,
		``,
		`Dcl-Proc theProcedure;`,
		`  Dcl-Pi *N;`,
		`    newValue Char(20);`,
		`  End-Pi;`,
		`// comment with wrong indent`,
		`  Dcl-S localVar Char(20);`,
		`  localvar = newValue;`,
		`  // but valid indent`,
		`  // with another line`,
		`      // too many spaces`,
		`  Myvariable2 = localvar;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).to.equal(0);
});

test('linter13_commentIndent', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`// my constant`,
		`// second line`,
		`Dcl-C theConstant 'Hello world';`,
		`  // comment with bad indent`,
		``,
		`Dcl-Proc theProcedure;`,
		`  Dcl-Pi *N;`,
		`    newValue Char(20);`,
		`  End-Pi;`,
		`// comment with wrong indent`,
		`  Dcl-S localVar Char(20);`,
		`  localvar = newValue;`,
		`  // but valid indent`,
		`  // with another line`,
		`      // too many spaces`,
		`  Myvariable2 = localvar;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		PrettyComments: true,
		indent: 2
	}, cache);

	expect(indentErrors.length).to.equal(3);

	expect(indentErrors[0]).toMatchObject({
		currentIndent: 2,
		expectedIndent: 0,
		line: 9
	});

	expect(indentErrors[1]).toMatchObject({
		currentIndent: 0,
		expectedIndent: 2,
		line: 15
	});

	expect(indentErrors[2]).toMatchObject({
		currentIndent: 6,
		expectedIndent: 2,
		line: 20
	});
});

test('linter14', async () => {
	const lines = [
		`**free`,
		`If 2 = 2;`,
		`  localvar = 'Hello' + `,
		`    'World';`,
		`Else;`,
		`  buyralg_setbu_aprordr(buyralg_getbu_aprordr + `,
		`    arrayapr(wkind));  // 10-26-2016`,
		`Endif;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).to.equal(0);
});

test('linter15', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`//`,
		`//Append a single quote. This procedure exists to make other code more readable.`,
		`//`,
		``,
		`// my variable`,
		`Dcl-S MyVariable2 Char(20);`,
		``,
		`MyVariable2 = 'Hello world';`,
		``,
		`If 2 = 2;`,
		`  //Change thw value of my variable`,
		`  MyVariable2 = 'Hello friends';`,
		`  //`,
		`Endif;`,
		``,
		`Dsply MyVariable2;`,
		``,
		`     // Append a single quote. This procedure exists to make other code more readable.`,
		``,
		`return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		PrettyComments: true
	}, cache);

	expect(errors.length).to.equal(2);

	expect(errors[0]).toMatchObject({
		offset: { start: 36, end: 38 },
		type: 'PrettyComments',
		newValue: '// '
	});

	expect(errors[1]).toMatchObject({
		offset: { start: 207, end: 209 },
		type: 'PrettyComments',
		newValue: '// '
	});
});

/**
 * Subroutine check test
 */
test('linter16', async () => {
	const lines = [
		`**FREE`,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Exsr theSubroutine;`,
		`Dsply MyVariable2;`,
		``,
		`Begsr theSubroutine;`,
		`  MyVariable2 = 'Hello world';`,
		`Endsr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoGlobalSubroutines: true
	}, cache);

	expect(errors.length).to.equal(3);
	expect(errors[0]).toMatchObject({
		type: `NoGlobalSubroutines`,
		offset: { start: 36, end: 54 }
	});
	expect(errors[1]).toMatchObject({
		offset: { start: 76, end: 81 },
		type: `NoGlobalSubroutines`
	});
	expect(errors[2]).toMatchObject({
		offset: { start: 128, end: 133 },
		type: `NoGlobalSubroutines`
	});
});

test('linter16_with_leavesr', async () => {
	const lines = [
		`**FREE`,
		`Dcl-s SomeNum int(5);`,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`SomeNum = 5;`,
		`Exsr theSubroutine;`,
		`Dsply MyVariable2;`,
		``,
		`Begsr theSubroutine;`,
		`  If (SomeNum = 5);`,
		`    Leavesr;`,
		`  Endif;`,
		`  MyVariable2 = 'Hello world';`,
		`Endsr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoGlobalSubroutines: true
	}, cache);

	expect(errors.length).to.equal(4);
	expect(errors[0]).toMatchObject({
		type: `NoGlobalSubroutines`,
		offset: { start: 71, end: 89 }
	});
	expect(errors[1]).toMatchObject({
		offset: { start: 111, end: 116 },
		type: `NoGlobalSubroutines`
	});
	expect(errors[2]).toMatchObject({
		type: `NoGlobalSubroutines`,
		offset: { start: 156, end: 163 }
	});
	expect(errors[3]).toMatchObject({
		offset: { start: 205, end: 210 },
		type: `NoGlobalSubroutines`
	});
});

/**
 * Subroutine in procedure check test
 */
test('linter17', async () => {
	const lines = [
		`**FREE`,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`theProcedure();`,
		`Dsply MyVariable2;`,
		``,
		`Dcl-Proc theProcedure;`,
		`  Exsr theSubroutine;`,
		`  Begsr theSubroutine;`,
		`    MyVariable2 = 'Hello world';`,
		`  Endsr;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoLocalSubroutines: true
	}, cache);

	expect(errors.length).to.equal(1);
	expect(errors[0]).toMatchObject({
		type: `NoLocalSubroutines`, offset: { start: 119, end: 138 }
	});
});

test('linter18', async () => {
	const lines = [
		`**FREE`,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`theProcedure();`,
		`Dsply MyVariable2;`,
		``,
		`Dcl-Proc theProcedure;`,
		`  Dcl-S mylocal char(20);`,
		`  MyVariable2 = 'Hello world';`,
		`  mylocal = Myvariable2;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoGlobalsInProcedures: true
	}, cache);

	expect(errors.length).to.equal(2);
	expect(errors[0]).toMatchObject({
		offset: { start: 123, end: 134 },
		type: `NoGlobalsInProcedures`
	});
	expect(errors[1]).toMatchObject({
		offset: { start: 164, end: 175 },
		type: `NoGlobalsInProcedures`
	});
});

test('linter19', async () => {
	const lines = [
		`**free`,
		``,
		`dcl-s localVarYes Char(1);`,
		`Dcl-s localVarForProc Int(20);`,
		`dcl-s localVarNo Ind;`,
		``,
		`dcl-ds structYes;`,
		`    subfa varchar(12);`,
		`End-ds;`,
		``,
		`dcl-ds structNo;`,
		`    subfb packed(12);`,
		`End-ds;`,
		``,
		`Dcl-ds structYesAlso;`,
		`    subfc char(20);`,
		`End-Ds;`,
		``,
		`dcl-ds qualStructYes Qualified;`,
		`    qualsubA zoned(5);`,
		`end-ds;`,
		``,
		`dcl-ds qualStructNo Qualified;`,
		`    qualsubA zoned(5);`,
		`end-ds;`,
		``,
		`localVarYes = 'Y';`,
		`procYes();`,
		``,
		`subfa = 'Yes!';`,
		`structYesAlso = 'Really yes';`,
		``,
		`qualStructYes.qualsubA = 5;`,
		``,
		`return;`,
		``,
		`Dcl-Proc procYes;`,
		`    dcl-s reallyLocalYes bindec(9);`,
		`    dcl-s reallyLocalNo Char(1);`,
		``,
		`    dcl-ds localStructYes;`,
		`        subfd char(12);`,
		`    end-ds;`,
		``,
		`    dcl-ds localStructAlsoYes;`,
		`        subfe char(12);`,
		`    end-ds;`,
		``,
		`    dcl-ds localStructNo;`,
		`        subfg char(12);`,
		`    end-ds;`,
		``,
		`    dcl-ds localQualStructYes Qualified;`,
		`        qualsubA zoned(5);`,
		`    end-ds;`,
		``,
		`    dcl-ds localQualStructNo Qualified;`,
		`        qualsubA zoned(5);`,
		`    end-ds;`,
		``,
		`    reallyLocalYes = 1;`,
		`    localStructYes = 'Helloworld';`,
		`    subfe = 'Otherworld';`,
		`    localQualStructYes.qualsubA = 55;`,
		``,
		`    localVarForProc = 12398;`,
		`End-Proc;`,
		``,
		`Dcl-Proc procNo;`,
		`    localVarForProc = 1190348;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).to.equal(11);
	expect(errors[0]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 66, end: 86 }
	});
	expect(errors[1]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 1089, end: 1104 }
	});
	expect(errors[2]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 160, end: 176 }
	});
	expect(errors[3]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 139, end: 154 }
	});
	expect(errors[4]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 337, end: 354 }
	});
	expect(errors[5]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 302, end: 331 }
	});
	expect(errors[6]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 539, end: 566 }
	});
	expect(errors[7]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 735, end: 749 }
	});
	expect(errors[8]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 705, end: 725 }
	});
	expect(errors[9]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 893, end: 910 }
	});
	expect(errors[10]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 849, end: 883 }
	});
});

test('linter20', async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-s MyVariable2 Char(20);  `,
		``,
		`EXEC SQL`,
		`    FETCH NEXT FROM empCur       `,
		`    INTO :myvariable2;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).to.equal(1);
	expect(errors[0].type).to.equal(`IncorrectVariableCase`);
	expect(errors[0].offset.start).to.equal(92);
	expect(errors[0].offset.end).to.equal(103);
	expect(errors[0].newValue).to.equal(`MyVariable2`);
});

test('linter21', async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);  `,
		``,
		`Yesproc(MyVariable2);`,
		`AlsoYesProc();`,
		`Return;`,
		``,
		`Dcl-Proc Yesproc;`,
		`  Dcl-Pi *N;`,
		`    parmA Char(20);`,
		`  End-Pi;`,
		``,
		`  parmA = 'Goodbye world';`,
		`End-Proc;`,
		``,
		`Dcl-Proc AlsoYesProc;`,
		`  Dcl-Pi *n Int(10);`,
		`    parmB Int(10);`,
		`  End-pi;`,
		``,
		`  return 2 * 2;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).to.equal(1);
	expect(errors[0]).toMatchObject({
		type: `NoUnreferenced`, offset: { start: 257, end: 270 }
	});
});

test('linter22', async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-Pr TheProcedure;`,
		`  parmA CHAR(20);`,
		`End-Pr`,
		``,
		`Dcl-S theVar CHAR(20);`,
		``,
		`Dcl-Proc theProcedure;`,
		`  Dcl-Pi *N;`,
		`    newValue Char(20);`,
		`  End-Pi;`,
		`  theVar = newValue;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		PrototypeCheck: true
	}, cache);

	expect(errors.length).to.equal(1);
	expect(errors[0]).toMatchObject({
		type: `PrototypeCheck`, offset: { start: 8, end: 27 }
	});
});

test('linter22_b', async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-Pr TheProcedure EXTPROC;`,
		`  parmA CHAR(20);`,
		`End-Pr`,
		``,
		`Dcl-S theVar CHAR(20);`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		PrototypeCheck: true
	}, cache);

	expect(errors.length).to.equal(0);
});

test('linter22_c', async () => {
	const lines = [
		`**FREE`,
		`dcl-pr firstProc extproc;`,
		`end-pr;`,
		`dcl-pr secondProc extproc;`,
		`end-pr;`,
		`dcl-pr overloadProc overload(firstProc: secondProc);`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, {
		ignoreCache: true,
		withIncludes: true
	}));

	const { errors } = Linter.getErrors(
		{ uri, content: lines },
		{ PrototypeCheck: true },
		cache
	);

	expect(errors).toHaveLength(0);
});

// Tests a few variants of an overload prototype while also making sure we are not suppressing actual error messages.
test.each([
	`dcl-pr overloadProc overload(firstProc: secondProc);`,
	`dcl-pr overloadProc Overload (firstProc: secondProc);`,
	`dcl-pr overloadProc\n  overload\n  (firstProc: secondProc);`,
	`dcl-pr externalProc extproc end-pr;`,
])('linter22_d: %s', async (prototype) => {
	const lines = [
		`**FREE`,
		`dcl-s globalValue int(10);`,
		`dcl-pr firstProc extproc;`,
		`end-pr;`,
		`dcl-pr secondProc extproc;`,
		`end-pr;`,
		prototype,
		`dcl-proc caller;`,
		`  firstProc;`,
		`  globalValue = 1;`,
		`end-proc;`,
		`end-pr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		PrototypeCheck: true,
		RequiresParameter: true,
		NoGlobalsInProcedures: true
	}, cache);

	expect(errors.map(error => ({
		type: error.type,
		text: lines.substring(error.offset.start, error.offset.end)
	}))).toEqual([
		{ type: `RequiresParameter`, text: `firstProc` },
		{ type: `NoGlobalsInProcedures`, text: `globalValue` },
		{ type: `UnexpectedEnd`, text: `end-pr` }
	]);
});

// Tests whether the check for "OVERLOAD" is too sensitive.
test.each([
	`dcl-pr localProc;\nend-pr;`,
	`dcl-pr localProc end-pr;`,
	`dcl-pr overload;\nend-pr;`,
	`dcl-pr localProc likeds(overload);\nend-pr;`,
])('linter22_e: %s', async (prototype) => {
	const lines = [
		`**FREE`,
		`dcl-ds overload qualified;`,
		`  value int(10);`,
		`end-ds;`,
		prototype,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, { PrototypeCheck: true }, cache);

	expect(errors).toHaveLength(1);
	expect(errors[0].type).toBe(`PrototypeCheck`);
	expect(lines.substring(errors[0].offset.start, errors[0].offset.end)).toBe(prototype.split(`;`)[0]);
});

test("linter23", async () => {
	const lines = [
		`**free`,
		``,
		`Dcl-Proc SQL_ToUpper Export;`,
		`  Dcl-Pi *n char(256);`,
		`    stringIn char(20);`,
		`  end-Pi;`,
		``,
		`  EXEC SQL SET :stringIn = UPPER(:stringIn);`,
		`End-Proc;`,
		``,
		`Dcl-Proc SQL_ToLower Export;`,
		`  Dcl-Pi *n char(256);`,
		`    stringIn char(20);`,
		`  end-Pi;`,
		``,
		`  EXEC SQL SET :stringIn = LOWER(:stringIn);`,
		`End-Proc;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("linter24", async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-Pi AUTH;`,
		`  pUserID   Char(10);`,
		`  pPassword Char(32);`,
		`  Result    Char(1);`,
		`End-Pi;`,
		``,
		`Dcl-PR GetProfile  ExtPgm('QSYGETPH');`,
		`  UserID         Char(10)   const;`,
		`  Password       Char(32767) const options(*varsize);`,
		`  Handle         Char(12);`,
		`  ErrorCode      Char(256)  Options(*Varsize : *NoPass);`,
		`  PswLength      Int(10)    const Options(*NoPass);`,
		`  CCSIDCode      Int(10)    const Options(*NoPass);`,
		`End-PR;`,
		``,
		`Dcl-Pr CloseProfile ExtPgm('QSYRLSPH');`,
		`  Handle         Char(12);`,
		`End-Pr;`,
		``,
		`Dcl-S ResultHandle Char(12);`,
		``,
		`Dcl-S errorOut Char(256);`,
		`Dcl-S pwLength Int(3);`,
		``,
		`pwLength = %Len(%Trim(pPassword));`,
		``,
		`//pPassword = %Trim(pPassword);`,
		`ResultHandle = '';`,
		`Result = *Off;`,
		``,
		`GetProfile(pUserID:pPassword:ResultHandle:errorOut:pwLength:37);`,
		``,
		`//Indicates is incorrect`,
		`If ResultHandle <> x'000000000000000000000000';`,
		`  Result = *On;`,
		`  //We don't want to keep handles open`,
		`  `,
		`  CloseProfile(ResultHandle);`,
		`Endif;`,
		``,
		`*InLR = *On;`,
		`Return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoExternalTo: [
			`QSYGETPH`
		]
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		type: `NoExternalTo`, offset: { start: 95, end: 132 }
	});

	expect(lines.substring(errors[0].offset.start, errors[0].offset.end)).toBe(`Dcl-PR GetProfile  ExtPgm('QSYGETPH')`);
});

test("linter25", async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-Pi AUTH;`,
		`  pUserID   Char(10);`,
		`  pPassword Char(32);`,
		`  Result    Char(1);`,
		`End-Pi;`,
		``,
		`DoProfileStuff();`,
		``,
		`*InLR = *On;`,
		`Return;`,
		``,
		`Dcl-Proc DoProfileStuff;`,
		`  Dcl-PR GetProfile  ExtPgm('QSYGETPH');`,
		`    UserID         Char(10)   const;`,
		`    Password       Char(32767) const options(*varsize);`,
		`    Handle         Char(12);`,
		`    ErrorCode      Char(256)  Options(*Varsize : *NoPass);`,
		`    PswLength      Int(10)    const Options(*NoPass);`,
		`    CCSIDCode      Int(10)    const Options(*NoPass);`,
		`  End-PR;`,
		`  `,
		`  Dcl-Pr CloseProfile ExtPgm('QSYRLSPH');`,
		`    Handle         Char(12);`,
		`  End-Pr;`,
		`  `,
		`  Dcl-S ResultHandle Char(12);`,
		`  `,
		`  Dcl-S errorOut Char(256);`,
		`  Dcl-S pwLength Int(3);`,
		`  `,
		`  pwLength = %Len(%Trim(pPassword));`,
		`  `,
		`  //pPassword = %Trim(pPassword);`,
		`  ResultHandle = '';`,
		`  Result = *Off;`,
		`  `,
		`  GetProfile(pUserID:pPassword:ResultHandle:errorOut:pwLength:37);`,
		`  `,
		`  //Indicates is incorrect`,
		`  If ResultHandle <> x'000000000000000000000000';`,
		`    Result = *On;`,
		`    //We don't want to keep handles open`,
		`    `,
		`    CloseProfile(ResultHandle);`,
		`  Endif;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoExternalTo: [
			`QSYGETPH`,
			`QSYRLSPH`
		]
	}, cache);

	expect(errors.length).toBe(2);

	expect(errors[0]).toMatchObject({
		type: `NoExternalTo`, offset: { start: 163, end: 200 }
	});

	expect(lines.substring(errors[0].offset.start, errors[0].offset.end)).toBe(`Dcl-PR GetProfile  ExtPgm('QSYGETPH')`);

	expect(errors[1]).toMatchObject({
		type: `NoExternalTo`, offset: { start: 506, end: 544 }
	});

	expect(lines.substring(errors[1].offset.start, errors[1].offset.end)).toBe(`Dcl-Pr CloseProfile ExtPgm('QSYRLSPH')`);
});

test("linter26", async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-Pr CloseProfile ExtPgm('QSYRLSPH');`,
		`  Handle         Char(12);`,
		`End-Pr;`,
		``,
		`Dcl-S ResultHandle Char(12);`,
		``,
		`CloseProfile(ResultHandle);`,
		``,
		`*InLR = *On;`,
		`Return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("linter27", async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-s MyVariable2 Char(20);  `,
		``,
		`EXEC SQL`,
		`    FETCH NEXT FROM empCur       `,
		`    INTO :myvariable2;`,
		`EXEC SQL`,
		`    EXECUTE IMMEDIATE :myvariable2;`,
		``,
		`return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoExecuteImmediate: true
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		type: `NoExecuteImmediate`, offset: { start: 105, end: 148 }
	});
});

test("linter28", async () => {
	const lines = [
		`**free`,
		`Dcl-Pr APGM extpgm(myvarNotused);`,
		`End-Pr;`,
		`Dcl-Pr OTHERPGM extproc(*cwiden:myvarNotused);`,
		`End-Pr;`,
		`Dcl-Pr OTHERPGM extpgm('realString');`,
		`End-Pr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoExtProgramVariable: true
	}, cache);

	expect(errors.length).toBe(2);

	expect(errors[0]).toMatchObject({
		offset: { start: 26, end: 38 }, type: `NoExtProgramVariable`
	});

	expect(errors[1]).toMatchObject({
		offset: { start: 81, end: 93 }, type: `NoExtProgramVariable`
	});
});

test("linter29", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DftActGrp(*No);`,
		``,
		`/copy './rpgle/copy1.rpgle'`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`CallP theExtProcedure(myVariable);`,
		``,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncludeMustBeRelative: true
	}, cache);

	expect(cache.includes.length).toBe(1);
	expect(cache.includes[0].line).toBe(4);

	expect(cache.variables.length).toBe(1);
	expect(cache.constants.length).toBe(1);
	expect(cache.procedures.length).toBe(1);
	expect(cache.procedures[0].subItems.length).toBe(1);

	const baseNameInclude = path.basename(cache.procedures[0].position.path);
	expect(baseNameInclude).toBe("copy1.rpgle");
	expect(cache.procedures[0].position.range.line).toBe(2);

	expect(errors.length).toBe(0);
});

test("linter30", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DftActGrp(*No);`,
		``,
		`/copy copy1`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`CallP theExtProcedure(myVariable);`,
		``,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncludeMustBeRelative: true
	}, cache);

	expect(errors.length).toBe(1);

	expect(errors[0]).toMatchObject({
		offset: { start: 39, end: 49 },
		type: `IncludeMustBeRelative`,
		newValue: undefined
	});
});

test("linter31_a", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DftActGrp(*No);`,
		``,
		`/copy rpgle,copy1`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`CallP theExtProcedure(myVariable);`,
		``,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncludeMustBeRelative: true
	}, cache);

	expect(cache.includes.length).toBe(1);
	expect(cache.includes[0].line).toBe(4);

	expect(errors.length).toBe(0);
});

test("linter31_b", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DftActGrp(*No);`,
		``,
		`/copy rpgle,copy1`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`CallP theExtProcedure(myVariable);`,
		``,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({
		uri,
		content: lines,
		availableIncludes: [`rpgle/copy1.rpgle`]
	}, {
		IncludeMustBeRelative: true,
	}, cache);

	expect(cache.includes.length).toBe(1);
	expect(cache.includes[0].line).toBe(4);

	expect(errors.length).toBe(1);

	expect(errors[0]).toMatchObject({
		offset: { start: 39, end: 50 },
		type: `IncludeMustBeRelative`,
		newValue: `'rpgle/copy1.rpgle'`
	});
});

test("linter32", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DftActGrp(*No);`,
		``,
		`/copy 'rpgle/copy1.rpgle'`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`CallP theExtProcedure(myVariable);`,
		``,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncludeMustBeRelative: true
	}, cache);

	expect(cache.includes.length).toBe(1);
	expect(cache.includes[0].line).toBe(4);

	expect(errors.length).toBe(0);
});

test("linter32_b", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DftActGrp(*No);`,
		``,
		`/copy 'copy1.rpgle'`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`CallP theExtProcedure(myVariable);`,
		``,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({
		uri,
		content: lines,
		availableIncludes: [`rpgle/copy1.rpgle`]
	}, {
		IncludeMustBeRelative: true
	}, cache);

	expect(cache.includes.length).toBe(1);
	expect(cache.includes[0].line).toBe(4);

	expect(errors.length).toBe(1);

	expect(errors[0]).toMatchObject({
		offset: { start: 39, end: 52 },
		type: `IncludeMustBeRelative`,
		newValue: `'rpgle/copy1.rpgle'`
	});
});

test("linter33", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DftActGrp(*No);`,
		``,
		`/copy '/rpgle/copy1.rpgle'`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`CallP theExtProcedure(myVariable);`,
		``,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncludeMustBeRelative: true
	}, cache);

	expect(cache.includes.length).toBe(1);
	expect(cache.includes[0].line).toBe(4);

	expect(errors.length).toBe(1);

	expect(errors[0]).toMatchObject({
		offset: { start: 39, end: 59 }, type: `IncludeMustBeRelative`
	});
});

test("linter34", async () => {
	const lines = [
		`**free`,
		`Dcl-s DeptNum Char(3);`,
		``,
		`DeptNum = 'ABC';`,
		``,
		`ClearSubfile();`,
		``,
		`EXEC SQL DECLARE empCurA CURSOR FOR`,
		`    SELECT EMPNO, FIRSTNME, LASTNAME, JOB`,
		`    FROM Employee`,
		`    WHERE WORKDEPT = Deptnum;`,
		``,
		`EXEC SQL DECLARE empCurB CURSOR FOR`,
		`    SELECT EMPNO, FIRSTNME, LASTNAME, JOB`,
		``,
		`    FROM Employee`,
		`    WHERE WORKDEPT = :deptNum;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SQLHostVarCheck: true
	}, cache);

	expect(errors.length).toBe(1);

	expect(errors[0]).toMatchObject({
		offset: { start: 183, end: 190 },
		type: `SQLHostVarCheck`,
		newValue: `:Deptnum`
	});
});

test("linter35", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`// My variable`,
		`Dcl-s MyVariable2 Char(20);`,
		`Dcl-s abcd ind;`,
		``,
		`myVariable2 = *blank;`,
		``,
		`// a comment`,
		`if (abcd = *off);`,
		`  // Inside if`,
		`  MyVariable2 = 'Hello world';`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		ForceOptionalParens: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("linter36", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`// My variable`,
		`Dcl-s MyVariable2 Char(20);`,
		`Dcl-s abcd ind;`,
		``,
		`myVariable2 = *blank;           // Why comment here`,
		``,
		`// a comment                    // Why comment here`,
		`if (abcd = *off);               // Why comment here`,
		`  // Inside if`,
		`  MyVariable2 = 'Hello world';  // Why comment here`,
		`Endif;                          // Why comment here`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		ForceOptionalParens: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("linter37", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DftActGrp(*No);`,
		``,
		`/copy 'rpgle/copy1.rpgle'`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`Dcl-C theConstant 'Hello world';`,
		``,
		`CallP theExtProcedure(myVariable);`,
		`CallP(e) theExtProcedure(myVariable);`,
		``,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		UselessOperationCheck: true
	}, cache);

	expect(cache.includes.length).toBe(1);
	expect(cache.includes[0].line).toBe(4);

	expect(errors.length).toBe(1);

	expect(errors[0]).toMatchObject({
		offset: { start: 123, end: 129 },
		type: `UselessOperationCheck`
	});
});

test("linter39", async () => {
	const lines = [
		`**FREE`,
		`ctl-opt debug nomain option(*nodebugio: *srcstmt) ;`,
		`dcl-proc BASE36ADD export ;`,
		`  dcl-pi BASE36ADD varchar(50);`,
		`    PI_Value varchar(50) const; // Input value`,
		`  end-pi BASE36ADD;`,
		`  dcl-s a char(1);`,
		`  if a ='/';`,
		`    a=' ';`,
		`    a= BASE36ADD;`,
		`  endif;`,
		`  return a;`,
		`end-proc BASE36ADD;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequiresProcedureDescription: true
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		type: `RequiresProcedureDescription`,
		offset: { start: 59, end: 84 }
	});
});

test("linter40", async () => {
	const lines = [
		`**FREE`,
		`ctl-opt debug nomain option(*nodebugio: *srcstmt) ;`,
		`///`,
		`// BASE36ADD`,
		`// Does a thing!`,
		`///`,
		`dcl-proc BASE36ADD export ;`,
		`  dcl-pi BASE36ADD varchar(50);`,
		`    PI_Value varchar(50) const; // Input value`,
		`  end-pi BASE36ADD;`,
		`  dcl-s a char(1);`,
		`  if a ='/';`,
		`    a=' ';`,
		`    a= BASE36ADD;`,
		`  endif;`,
		`  return a;`,
		`end-proc BASE36ADD;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequiresProcedureDescription: true
	}, cache);

	expect(errors.length).toEqual(0);
});

test("linter41", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dsply 'aaa';`,
		`DSPLY '';`,
		`Dsply 'aaa';`,
		``,
		`EXEC SQL`,
		`   Select nullif('aaa', '') from sysibm/sysdummy1;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequireBlankSpecial: true,
		StringLiteralDupe: true
	}, cache);

	expect(errors.length).toEqual(3);

	expect(errors[0]).toMatchObject({
		offset: { start: 52, end: 54 },
		type: `RequireBlankSpecial`,
		newValue: `*BLANK`
	});

	expect(errors[1]).toMatchObject({
		offset: { start: 39, end: 44 },
		type: `StringLiteralDupe`,
		newValue: undefined
	});

	expect(errors[2]).toMatchObject({
		offset: { start: 62, end: 67 },
		type: `StringLiteralDupe`,
		newValue: undefined
	});
});

test("linter42", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`  // Inside if`,
		`  MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      // First when`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`      // Second when`,
		`      MyVariable2 = 'YOYOYO';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequireOtherBlock: true
	}, cache);

	expect(errors.length).toEqual(1);
	expect(errors[0]).toMatchObject({
		type: `RequireOtherBlock`, offset: { start: 339, end: 344 }
	});
});

test("linter43", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`  // Inside if`,
		`  MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      // First when`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`      // Second when`,
		`      MyVariable2 = 'YOYOYO';`,
		`    other;`,
		`      // Other block`,
		`      MyVariable2 = 'other';`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequireOtherBlock: true
	}, cache);

	expect(errors.length).toEqual(0);
});

test("linter44", async () => {
	const lines = [
		`**FREE`,
		``,
		`Ctl-Opt DFTACTGRP(*No);`,
		``,
		`Dcl-s MyVariable2 Char(20);`,
		``,
		`myVariable2 = *blank;`,
		``,
		`If myVariable2 = *blank;`,
		`  // Inside if`,
		`  MyVariable2 = 'Hello world';`,
		`  Select;`,
		`    When myVariable2 = *blank;`,
		`      // First when`,
		`      MyVariable2 = 'Still blank?';`,
		`    When myVariable2 = 'YOYOYO';`,
		`      // Second when`,
		`      MyVariable2 = 'YOYOYO';`,
		`      Select;`,
		`        When myVariable2 = *blank;`,
		`          // First when`,
		`          MyVariable2 = 'Still blank?';`,
		`        When myVariable2 = 'YOYOYO';`,
		`          // Second when`,
		`          MyVariable2 = 'YOYOYO';`,
		`      Endsl;`,
		`  Endsl;`,
		`Endif;`,
		`Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequireOtherBlock: true
	}, cache);

	expect(errors.length).toBe(2);
	expect(errors[0]).toMatchObject({
		type: `RequireOtherBlock`, offset: { start: 552, end: 557 }
	});
	expect(errors[1]).toMatchObject({
		type: `RequireOtherBlock`, offset: { start: 561, end: 566 }
	});
});

test("issue_170", async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-Ds Myds;`,
		`  MyDsField Char(1);`,
		`End-Ds;`,
		``,
		`dcl-s Date8 packed(8);`,
		`dcl-s Msgpgm char(10);`,
		``,
		`Stn = Stn;`,
		`Bat = Bat;`,
		`Wedat = Wedat;`,
		``,
		`MyDsField = 'A';`,
		``,
		`*INLR = *ON;`,
		`Return;`,
		``,
		`//----------------------------------------------------------------`,
		`//Initialization routine`,
		`//----------------------------------------------------------------`,
		`Begsr *INZSR;`,
		`  Date8 = *DATE;`,
		`  Msgpgm = Pgmnam;`,
		`Endsr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("issue_170a", async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-Ds SBM_DS;`,
		`  Move1  Char(128)  Inz('WSBMJOB JOB(CRTBATC*) REPLACE(xxx) -`,
		`  CMD(CALL PRP04A PARM(''SSS''  ''DDDDDDDD'')) -`,
		`  MSGQ(*NONE)')`,
		`  ;`,
		`End-Ds;`,
		``,
		`return;`,
	].join(`\n`);


	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(cache.structs.length).toBe(1);

	const SBM_DS = assertFound(cache.find(`SBM_DS`), `SBM_DS`);
	expect(SBM_DS.name).toBe(`SBM_DS`);
	expect(SBM_DS.subItems.length).toBe(1);
	expect(SBM_DS.position.range.line).toBe(2);
	expect(SBM_DS.references.length).toBe(1);

	const Move1 = SBM_DS.subItems[0];
	expect(Move1.name).toBe(`Move1`);
	expect(Object.keys(Move1.keyword).length).toBe(2);
	expect(Move1.position.range.line).toBe(3);
	expect(Move1.references.length).toBe(1);

	expect(errors.length).toBe(2);
});

test("linter40_keywordrefs", async () => {
	const lines = [
		`**free`,
		`Dcl-C  RANDOMLEN    286;`,
		`Dcl-s  somevar      Int(10) inz(randomLen);`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	const RANDOMLEN = assertFound(cache.find(`RANDOMLEN`), `RANDOMLEN`);

	expect(RANDOMLEN.references.length).toBe(2);
	expect(RANDOMLEN.references[1]).toMatchObject({
		offset: { start: 64, end: 73, line: 2 },
		uri: uri,
	});

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		offset: { start: 64, end: 73 },
		type: `IncorrectVariableCase`,
		newValue: `RANDOMLEN`
	});
});

test("linter_casing_on_error_not_a_variable", async () => {
	const lines = [
		`**free`,
		`dcl-c  ERROR  -1;`,
		`monitor;`,
		`  callSomething();`,
		`on-error;`,
		`  result = ERROR;`,
		`endmon;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("issue_175", async () => {
	const lines = [
		`**FREE`,
		``,
		`Dcl-S Field Char(1);`,
		``,
		`Field = SubProc('A');`,
		``,
		`*INLR = *ON;`,
		`Return;`,
		``,
		`  ///`,
		`  // SubProc`,
		`  // Description of SubProc()`,
		`  // Description can be multiline`,
		`  // @param Parm_A`,
		`  // @return Return_1`,
		`  ///`,
		`Dcl-Proc SubProc;`,
		`  Dcl-Pi *N Like( ReturnValue );`,
		`    PP_PARM1 Char(1);`,
		`  End-Pi;`,
		`  Dcl-S ReturnValue Char(1);`,
		`  // Your code goes here`,
		`  ReturnValue = PP_PARM1;`,
		`  ReturnValue= 'Q';`,
		`  Return ReturnValue;`,
		`  Begsr *PSSR;`,
		`    *INLR = *ON;`,
		`    Return;`,
		`  Endsr;`,
		`End-Proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("issue180", async () => {
	const lines = [
		`**free`,
		`Begsr Checkemp;`,
		``,
		`  In91 = *OFF;`,
		`  In92 = *OFF;`,
		``,
		`  S0Issues = Rs.Wiiss_Seq;`,
		`  If S0Issues = 1;`,
		`    S0Err = Rs.Wiissmsg;`,
		`    If S0Err = *BLANKS;`,
		`      Clear S0Issues;`,
		`    Endif;`,
		`    If Rs.Wirvsts = 'Y';`,
		`      %SUBST( S0Err :( %SIZE( S0Err ) -2) :3) = '(R)';`,
		`    Endif;`,
		`  Elseif S0Issues > 1;`,
		`    S0Err = 'Multiple Issues exist (' +%CHAR( S0Issues ) +')';`,
		`  Else;`,
		`    S0Err = ' ';`,
		`  Endif;`,
		`  S0Isssvty = Rs.Wiisssvty;`,
		`  // Mark as error for all issue that need correction`,
		`  If S0Isssvty >= 31;`,
		`    In92 = *ON;`,
		`    Emperrs = *ON;`,
		`  Endif;`,
		``,
		`Endsr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));

	Linter.getErrors({ uri, content: lines }, {
	}, cache);
});

test("issue_234_a", async () => {
	const lines = [
		`**free`,
		`DCL-DS MagicDS QUALIFIED;`,
		`    Char      CHAR(5000) POS(1);`,
		`END-DS;`,
		``,
		`DCL-S Pos         INT(5);`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).toBe(0);
});


test("issue_234_b", async () => {
	const lines = [
		`**free`,
		`ctl-opt debug  option(*nodebugio: *srcstmt) dftactgrp(*no) actgrp(*caller)`,
		`main(Main);`,
		`dcl-proc Main;`,
		`    dsply %CHAR(CalcDiscount(10000));`,
		`    dsply %char(CalcDiscount(1000));`,
		`    x = %TIMESTAMP(y);`,
		`    y = %TimeStamp(x);`,
		`    return;`,
		`end-proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("issue_238", async () => {
	const lines = [
		`**FREE`,
		`/Copy Qcpysrc,Hspecle`,
		`// Prototypes`,
		`/Copy Qcpysrc,Copybook1`,
		`/Copy Qcpysrc,Copybook2`,
		`/Copy Qcpysrc,Copybook3`,
		`/Copy Qcpysrc,Copybook4`,
		`/Copy Qcpysrc,Copybook5`,
		`Dcl-S MyParm1 Char(1) Const;`,
		`Dcl-S MyParm2 Char(1) Const;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors, errors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(0);
});

test("issue_240", async () => {
	const lines = [
		`**FREE`,
		``,
		`///`,
		`// -> ~~~~ <- This is where the error is reported`,
		`// Comment line 2`,
		`// Comment line 3`,
		`// Comment line 4`,
		`// Comment line 5`,
		`// Comment line 6`,
		`// Comment line 7`,
		`// Comment line 8`,
		`// Comment line 9`,
		`// Comment line 10`,
		`// Comment line 11`,
		`// Comment line 12`,
		`// Comment line 13`,
		`// Comment line 14`,
		`// Comment line 15`,
		`// Comment line 16`,
		`///`,
		``,
		`dcl-pr QCMDEXC  extpgm('QCMDEXC');`,
		`  cmd            char(32702)  options(*VARSIZE) const;`,
		`  cmdLen         packed(15:5) const;`,
		`  igc            char(3)      options(*NOPASS) const;`,
		`end-pr;`,
		``,
		`*inLR = *ON;`,
		`return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		"NoExternalTo": [`QCMD`, `QP2TERM`, `QSH`, `SYSTEM`, `QCMDEXC`]
	}, cache);

	expect(errors.length).toBe(1);

	expect(errors[0]).toMatchObject({
		type: `NoExternalTo`,
		offset: {
			start: 344,
			end: 377,
		}
	});

	expect(lines.substring(errors[0].offset.start, errors[0].offset.end)).toBe(`dcl-pr QCMDEXC  extpgm('QCMDEXC')`);
});

test("issue_239", async () => {
	const lines = [
		`**FREE`,
		`ctl-opt dftactgrp(*NO);`,
		``,
		`// If RequiresParameter is enabled, the following line will be flagged with "Procedure calls require brackets.".`,
		`dcl-s myValue like(getSomeValue);`,
		``,
		`// !! The following is not valid syntax and will not compile:`,
		`// !! dcl-s myValue like(getSomeValue()); // Invalid syntax; will not compile`,
		``,
		`myValue = getSomeValue();`,
		`*inLR = *ON;`,
		`return;`,
		``,
		`dcl-proc getSomeValue;`,
		`  dcl-pi *N varchar(10);`,
		`  end-pi;`,
		`  return %char(%date(): *ISO);`,
		`end-proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequiresParameter: true
	}, cache);

	expect(errors.length).toBe(0);
});

test("issue_251", async () => {
	const lines = [
		`**free`,
		`ctl-opt debug  option(*nodebugio: *srcstmt) dftactgrp(*no) actgrp(*caller)`,
		`main(Main);`,
		`dcl-s STDDSC  packed(5:2) inz(9.0); //from Item Master External  DS`,
		`dcl-c THE_DEFAULT_DISCOUNT 9;`,
		`dcl-proc Main;`,
		`    dsply %char(CalcDiscount(1000));`,
		`    return;`,
		`end-proc;`,
		`dcl-proc CalcDiscount ;`,
		`    dcl-pi CalcDiscount packed(7:2);`,
		`        iCost packed(7:2) value;`,
		`    end-pi;`,
		`    // @rpglint-skip`,
		`    STDDSC = The_Default_Discount;`,
		`    if (wkChar = *blanks);`,
		`    endif;`,
		`    if iCost >= 10000;`,
		`        wkDisc = (iCost*BigDisc)/100;`,
		`    Else;`,
		`        wkDisc = (iCost*STDDSC)/100;  // << Error here <<`,
		`    endif;`,
		`    Return wkDisc;`,
		`end-proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		ForceOptionalParens: true
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0].type).toBe(`ForceOptionalParens`);
	expect(lines.substring(errors[0].offset.start, errors[0].offset.end)).toBe(`iCost >= 10000`);
});

test.each([
  { name: `simple`, declaration: [`dcl-ds myStruct qualified;`, `  time ind;`, `end-ds;`] },
  { name: `nested`, declaration: [`dcl-ds myStruct qualified;`, `  dcl-ds nested;`, `    time ind;`, `  end-ds;`, `end-ds;`] },
])(`issue_477_requires_parameter ignores $name subfield declarations`, async ({ declaration }) => {
  const lines = [
    `**FREE`,
    `dcl-pr time ind extproc('time');`,
    `end-pr;`,
    ...declaration,
    `*inlr = *on;`,
  ].join(`\n`);

  const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  const { errors } = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache);

  expect(errors).toHaveLength(0);
});

test(`issue_477_requires_parameter_ignores_qualified_subfield_references`, async () => {
  const lines = [
    `**FREE`,
    `dcl-pr time ind extproc('time');`,
    `end-pr;`,
    `dcl-ds myStruct qualified;`,
    `  dcl-subf time ind;`,
    `end-ds;`,
    `dcl-s found ind;`,
    `myStruct.time = *on;`,
    `found = myStruct.time;`,
    `*inlr = *on;`,
  ].join(`\n`);

  const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  const { errors } = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache);

  expect(errors).toHaveLength(0);
});

test(`issue_477_requires_parameter_ignores_embedded_sql`, async () => {
  const lines = [
    `**FREE`,
    `dcl-pr open int(10) extproc('open');`,
    `end-pr;`,
    `exec sql declare csrTest cursor for select * from sysibm.sysdummy1;`,
    `exec sql`,
    `  OPEN csrTest;`,
    `exec sql close csrTest;`,
    `*inlr = *on;`,
  ].join(`\n`);

  const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  const { errors } = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache);

  expect(errors).toHaveLength(0);
});

test(`issue_477_requires_parameter_still_checks_calls_after_declarations_and_sql`, async () => {
  const lines = [
    `**FREE`,
    `dcl-pr time ind extproc('time');`,
    `end-pr;`,
    `dcl-pr open int(10) extproc('open');`,
    `end-pr;`,
    `dcl-ds myStruct qualified;`,
    `  dcl-subf time ind;`,
    `end-ds;`,
    `dcl-s result int(10);`,
    `myStruct.time = time;`,
    `myStruct.time = time();`,
    `exec sql values 1 into :result;`,
    `result = open;`,
    `result = open();`,
    `*inlr = *on;`,
  ].join(`\n`);

  const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  const { errors } = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache);

  expect(errors).toHaveLength(2);
  expect(errors).toMatchObject([
    { type: `RequiresParameter`, offset: { start: lines.indexOf(`time;`), end: lines.indexOf(`time;`) + 4 } },
    { type: `RequiresParameter`, offset: { start: lines.indexOf(`open;`), end: lines.indexOf(`open;`) + 4 } },
  ]);
});

test.each([
  { directive: `@rpglint-skip`, boundary: `start` },
  { directive: `@rpglint-skip`, boundary: `end` },
  { directive: `@rpglint-skip-rules`, boundary: `start` },
  { directive: `@rpglint-skip-rules`, boundary: `end` },
])(`issue_477_requires_parameter tracks struct $boundary with $directive`, async ({ directive, boundary }) => {
  const lines = [
    `**FREE`,
    `dcl-pr time ind extproc('time');`,
    `end-pr;`,
    ...(boundary === `start` ? [`// ${directive}`] : []),
    `dcl-ds myStruct qualified;`,
    `  time ind;`,
    ...(boundary === `end` ? [`// ${directive}`] : []),
    `end-ds;`,
    `myStruct.time = time;`,
    `*inlr = *on;`,
  ].join(`\n`);

  const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  const { errors } = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache);
  const callOffset = lines.lastIndexOf(`time;`);

  expect(errors).toHaveLength(1);
  expect(errors[0]).toMatchObject({
    type: `RequiresParameter`,
    offset: { start: callOffset, end: callOffset + 4 },
  });
});

test.each([false, true])(`issue_477_requires_parameter after conditional DS (defined=%s)`, async (defined) => {
  const lines = [
    `**free`,
    ...(defined ? [`/define A`] : []),
    `dcl-pr time ind extproc('time');`,
    `end-pr;`,
    `/if defined(A)`,
    `dcl-ds myStruct qualified;`,
    `/else`,
    `dcl-ds myStruct qualified template;`,
    `/endif`,
    `  a ind;`,
    `end-ds;`,
    `dcl-s x ind;`,
    `x = time;`,
  ].join(`\n`);

  const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  const { errors } = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache);
  const callOffset = lines.lastIndexOf(`time;`);

  expect(errors).toHaveLength(1);
  expect(errors).toMatchObject([
    { type: `RequiresParameter`, offset: { start: callOffset, end: callOffset + 4 } },
  ]);
});

test.each([
  { name: `local nested DS`, declaration: [`dcl-ds data qualified;`, `dcl-ds nested;`, `time ind;`, `end-ds;`, `end-ds;`], local: true },
  { name: `global enum`, declaration: [`dcl-enum values qualified;`, `time;`, `end-enum;`], local: false },
  { name: `local enum`, declaration: [`dcl-enum values qualified;`, `time;`, `end-enum;`], local: true },
  { name: `unfinished DS`, declaration: [`dcl-ds data qualified;`, `a ind;`], local: false },
  { name: `inline DS`, declaration: [`dcl-ds data qualified;`, `time ind;`, `end-ds;`, `dcl-ds other likeds(data);`], local: false },
  { name: `multiline field`, declaration: [`dcl-ds data qualified;`, `time`, `  ind;`, `end-ds;`], local: false },
])(`issue_477_requires_parameter preserves calls after $name`, async ({ declaration, local }) => {
  const lines = [
    `**free`,
    `dcl-pr time ind extproc('time');`,
    `end-pr;`,
    ...(local ? [`dcl-proc example;`] : []),
    `dcl-s result ind;`,
    ...declaration,
    `result = time;`,
    ...(local ? [`end-proc;`] : []),
  ].join(`\n`);

  const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  // The unfinished DS is also reported as MissingEndDS; this test only covers RequiresParameter.
  const errors = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache).errors
    .filter(error => error.type === `RequiresParameter`);
  const callOffset = lines.lastIndexOf(`time;`);

  expect(errors).toHaveLength(1);
  expect(errors).toMatchObject([
    { type: `RequiresParameter`, offset: { start: callOffset, end: callOffset + 4 } },
  ]);
});

test.each([
  {
    name: `complete included DS with overlapping line numbers`,
    declaration: [`/copy fields`],
    include: [`**free`, `dcl-ds copied qualified;`, ...Array(3).fill(`// padding`), `time ind;`, `end-ds;`],
  },
  {
    name: `DS closed on an earlier line in a copy member`,
    declaration: [`dcl-ds data qualified;`, `time ind;`, `/copy fields`],
    include: [`**free`, `end-ds;`],
  },
  {
    name: `DS closed on a later line in a copy member`,
    declaration: [`dcl-ds data qualified;`, `time ind;`, `/copy fields`],
    include: [`**free`, ...Array(12).fill(`// padding`), `end-ds;`],
  },
  {
    name: `DS opened in a copy member`,
    declaration: [`/copy fields`, `time ind;`, `end-ds;`],
    include: [`**free`, `dcl-ds data qualified;`],
  },
])(`issue_477_requires_parameter respects source files for $name`, async ({ declaration, include }) => {
  const includeParser = setupParser();
  includeParser.setIncludeFileFetch(async () => ({ found: true, uri: includeUri, content: include.join(`\n`) }));
  const lines = [
    `**free`,
    `dcl-pr time ind extproc('time');`,
    `end-pr;`,
    `dcl-s result ind;`,
    ...declaration,
    `result = time;`,
  ].join(`\n`);

  const cache = assertCache(await includeParser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  const { errors } = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache);
  const callOffset = lines.lastIndexOf(`time;`);

  expect(errors).toHaveLength(1);
  expect(errors).toMatchObject([
    { type: `RequiresParameter`, offset: { start: callOffset, end: callOffset + 4 } },
  ]);
});

test(`issue_477_requires_parameter checks calls inside qualified array indexes`, async () => {
  const lines = [
    `**free`,
    `dcl-pr time ind extproc('time');`,
    `end-pr;`,
    `dcl-pr nextIndex int(10) extproc('nextIndex');`,
    `end-pr;`,
    `dcl-ds data qualified;`,
    `time ind dim(5);`,
    `end-ds;`,
    `dcl-s result ind;`,
    `result = data.time(nextIndex());`,
    `result = data.time(nextIndex);`,
  ].join(`\n`);

  const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
  const { errors } = Linter.getErrors({ uri, content: lines }, { RequiresParameter: true }, cache);
  const callOffset = lines.lastIndexOf(`nextIndex`);

  expect(errors).toHaveLength(1);
  expect(errors).toMatchObject([
    { type: `RequiresParameter`, offset: { start: callOffset, end: callOffset + 9 } },
  ]);
});

test('paddr_issue_250', async () => {
	const lines = [
		`**FREE`,
		`ctl-opt dftactgrp(*NO);`,
		`dcl-s callback  pointer(*PROC);`,
		`callback = %paddr('SOMEOTHERFUNCTION');`,
		``,
		`.///`,
		`// The following line will incorrectly be flagged in error.`,
		`///`,
		`callback = %paddr(someFunction);`,
		``,
		``,
		`*inLR = *ON;`,
		`return;`,
		`dcl-proc someFunction;`,
		`  dcl-pi *N int(10);`,
		`    value1                    char(10) const;`,
		`    value2                    char(10) const;`,
		`  end-pi;`,
		`  if value1 < value2;`,
		`    return -1;`,
		`  endif;`,
		`  if value1 > value2;`,
		`    return 1;`,
		`  endif;`,
		`  return 0;`,
		`end-proc;`,
		`dcl-proc someOtherFunction;`,
		`  dcl-pi *N int(10);`,
		`    value1                    int(10) const;`,
		`    value2                    int(10) const;`,
		`  end-pi;`,
		`  if value1 < value2;`,
		`    return -1;`,
		`  endif;`,
		`  if value1 > value2;`,
		`    return 1;`,
		`  endif;`,
		`  return 0;`,
		`end-proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequiresParameter: true
	}, cache);

	expect(errors.length).toBe(0);
});

test('new_select_1', async () => {
	const lines = [
		`**free`,
		`SELECT a.b(i).c(j);`,
		`WHEN-IS 0;`,
		`   // Handle a.b(i).c(j) = 0`,
		`WHEN-IN %RANGE(5 : 20);`,
		`   // Handle a.b(i).c(j) between 5 and 100`,
		`WHEN-IN %LIST(2 : 3 : N : M + 1);`,
		`   // Handle a.b(i).c(j) = 5, 10, N, or (M + 1)`,
		`WHEN-IS N + 1;`,
		`   // Handle a.b(i).c(j) = N + 1`,
		`OTHER;`,
		`   // Handle any other values for a.b(i).c(j)`,
		`ENDSL;`,
	].join(`\r\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(5);

	// Expect all expected indent to be 2
	expect(indentErrors.some(e => e.expectedIndent !== 2)).toBe(false);
});

test('new_select_2', async () => {
	const lines = [
		`**free`,
		`SELECT a.b(i).c(j);`,
		`  WHEN-IS 0;`,
		`   // Handle a.b(i).c(j) = 0`,
		`  WHEN-IN %RANGE(5 : 20);`,
		`   // Handle a.b(i).c(j) between 5 and 100`,
		`  WHEN-IN %LIST(2 : 3 : N : M + 1);`,
		`   // Handle a.b(i).c(j) = 5, 10, N, or (M + 1)`,
		`  WHEN-IS N + 1;`,
		`   // Handle a.b(i).c(j) = N + 1`,
		`  OTHER;`,
		`   // Handle any other values for a.b(i).c(j)`,
		`ENDSL;`,
	].join(`\r\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(0);
});

test('on_excp_1', async () => {
	const lines = [
		`**free`,
		`DCL-F badfile DISK(10) USROPN;`,
		`DCL-S status PACKED(5);`,
		``,
		`MONITOR;`,
		`  OPEN badfile;`,
		`ON-EXCP 'CPF4101';`,
		`  status = %status();`,
		`  DSPLY ('Message CPF4101, status ' + %char(status)); //  1 `,
		`ON-EXCP 'RNX1217';`,
		`  DSPLY 'Message RNX1217';`,
		`ON-ERROR 1217;`,
		`  DSPLY 'Status 1217';`,
		`ENDMON;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(0);
});

test('on_excp_2', async () => {
	const lines = [
		`**FREE`,
		`monitor; `,
		`on-error *all; `,
		`dsply 'on error'; `,
		`on-excp CPF0000;`,
		`endmon;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(1);
	expect(indentErrors[0]).toMatchObject({
		line: 3,
		expectedIndent: 2,
		currentIndent: 0
	});
});

test('sqlRunner1_1', async () => {
	const lines = [
		`**free`,
		`EXEC SQL`,
		`  DECLARE CUSCUR CURSOR FOR`,
		`    SELECT CUSNO FROM CUSTOMER;`,
		``,
		`EXEC SQL`,
		`  OPEN CUSCUR;`,
		``,
		`EXEC SQL`,
		`  FETCH NEXT FROM CUSCUR INTO :cust.CUSNO;`,
		``,
		`EXEC SQL`,
		`  CLOSE CUSCUR;`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SQLRunner: true
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		type: 'SQLRunner',
		offset: { start: 7, end: 74 },
		newValue: 'EXEC SQL\n  DECLARE CUSCUR CURSOR FOR\n    SELECT CUSNO FROM CUSTOMER'
	});
});

test('sqlRunner1_b', async () => {
	const lines = [
		`**free`,
		`EXEC SQL DECLARE CUSCUR CURSOR FOR`,
		`    SELECT CUSNO FROM CUSTOMER;`,
		``,
		`EXEC SQL`,
		`  OPEN CUSCUR;`,
		``,
		`EXEC SQL`,
		`  FETCH NEXT FROM CUSCUR INTO :cust.CUSNO;`,
		``,
		`EXEC SQL`,
		`  CLOSE CUSCUR;`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SQLRunner: true
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		type: 'SQLRunner',
		offset: { start: 7, end: 72 },
		newValue: 'EXEC SQL DECLARE CUSCUR CURSOR FOR\n    SELECT CUSNO FROM CUSTOMER'
	});
});

test('sqlRunner_dml', async () => {
	const lines = [
		`**free`,
		`EXEC SQL`,
		`  INSERT INTO CUSTOMER (CUSNO) VALUES (:cust.CUSNO);`,
		``,
		`EXEC SQL`,
		`  DELETE FROM CUSTOMER WHERE CUSNO = :cust.CUSNO;`,
		``,
		`EXEC SQL`,
		`  CALL MYPROC(:cust.CUSNO);`,
		``,
		`EXEC SQL`,
		`  CREATE TABLE QTEMP.WRK AS (SELECT * FROM CUSTOMER) WITH DATA;`,
		``,
		`EXEC SQL`,
		`  DROP TABLE QTEMP.WRK;`,
		``,
		`EXEC SQL`,
		`  OPEN CUSCUR;`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SQLRunner: true
	}, cache);

	expect(errors.length).toBe(5);
	expect(errors.every(e => e.type === 'SQLRunner')).toBe(true);
});

test(`snd-msg casing #309`, async () => {
	const lines = [
		`**FREE`,
		`Dcl-S Msg Varchar(64);`,
		`Msg = 'My message to the joblog';`,
		`SND-MSG *INFO %MSG( 'MSG9997' : 'WFIMSGF' :Msg ) %TARGET( *SELF );`,
		`*INLR = *ON;`,
		`Return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true
	}, cache);

	expect(errors.length).toBe(0);
});

test(`define and undefine directives #310`, async () => {
	const lines = [
		`**free`,
		`/define #stuff`,
		`// do exciting things here`,
		`/undefine #stuff`,
		`dcl-ds gPSDS psds qualified;`,
		`  pgmName *proc;`,
		`end-ds;`,
		`*inlr = *on;`,
		`return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(0);
});

test('linter with non-free copybook', async () => {
	const lines = [
		`**Free`,
		`Ctl-Opt Main(Engage_Usage_Report);`,
		`Ctl-Opt Debug Option(*SrcStmt);`,
		`Ctl-Opt ActGrp(*Caller);`,
		`Ctl-opt Bnddir('PCRPROCS');`,
		`Ctl-opt ExtBinInt(*Yes);`,
		` `,
		`/copy './rpgle/fixed1.rpgleinc'`,
		` `,
		`Dcl-Proc Engage_Usage_Report;`,
		` `,
		`  Dcl-Pi Engage_Usage_Report;`,
		`    p_mode Char(3) Options(*NoPass);`,
		`  End-Pi;`,
		``,
		`  dcl-s abnormal_exit ind;`,
		` `,
		`  If %parms() > 0 and %Addr(p_mode) <> *Null;`,
		` `,
		`  Else;`,
		` `,
		`  Endif;`,
		` `,
		`  Clean_Up();`,
		` `,
		`  On-Exit abnormal_exit;`,
		``,
		`End-Proc Engage_Usage_Report;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));

	expect(cache.includes.length).toBe(1);

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).toBe(0);
});

test('constant replace picking up wrong variable #330', async () => {
	const lines = [
		`**Free`,
		`Ctl-Opt Main(Proc_Name);`,
		`Ctl-Opt Debug Option(*SrcStmt:*NoDebugIO);`,
		`Ctl-Opt ActGrp(*Caller);`,
		`Ctl-opt ExtBinInt(*Yes); `,
		``,
		`Dcl-Proc Proc_1; `,
		``,
		`  Dcl-Pi Proc_1 Char(20);`,
		``,
		`  End-Pi;`,
		`  `,
		`  Dcl-s altError Char(20);`,
		``,
		`  Dcl-c basicError 'Invalid credentials';`,
		``,
		`  altError = 'Invalid credentials';`,
		``,
		`  Return basicError;`,
		``,
		`On-Exit;`,
		`End-Proc Proc_1;`,
		``,
		`Dcl-Proc Proc_2;`,
		``,
		`  Dcl-Pi Proc_2 Char(20);`,
		``,
		`  End-Pi;`,
		``,
		`  Return 'Invalid credentials';`,
		``,
		`On-Exit;`,
		`End-Proc Proc_2;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		StringLiteralDupe: true
	}, cache);

	expect(errors.length).toBe(2);

	expect(errors[0]).toMatchObject({
		offset: { start: 270, end: 291 },
		type: 'StringLiteralDupe',
		newValue: 'basicError'
	});

	expect(errors[1]).toMatchObject({
		offset: { start: 408, end: 429 },
		type: 'StringLiteralDupe',
		newValue: undefined
	});
});

test('Linter running on rpgleinc', async () => {
	const lines = [
		`**free`,
		`Dcl-S CustomerName_t varchar(40) template;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(includeUri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri: includeUri, content: lines }, {
		IncorrectVariableCase: true,
		NoUnreferenced: true,
		SpecificCasing: [{ operation: "dcl-s", expected: `DCL-S` }]
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		offset: { start: 7, end: 12 },
		type: 'SpecificCasing',
		newValue: 'DCL-S'
	});
});

test('Linter running on member rpgleinc', async () => {
	const lines = [
		`**free`,
		`Dcl-S CustomerName_t varchar(40) template;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(memberIncludeUri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri: memberIncludeUri, content: lines }, {
		IncorrectVariableCase: true,
		NoUnreferenced: true,
		SpecificCasing: [{ operation: "dcl-s", expected: `DCL-S` }]
	}, cache);

	expect(errors.length).toBe(1);
	expect(errors[0]).toMatchObject({
		offset: { start: 7, end: 12 },
		type: 'SpecificCasing',
		newValue: 'DCL-S'
	});
});

test('issue_353_indent_1', async () => {
	const lines = [
		`**free`,
		`dcl-ds HEDINF                     based(p1@);`,
		`  HRLEN                 Int(10:0);                            // Record length`,
		`  HCRRN                 Int(10:0);                            // Cursor's RRN`,
		`  HCPOS                 Int(10:0);                            // Cursor's column`,
		`  HCCSID                Int(10:0);                            // CCSID of source`,
		`  HRECI                 Int(10:0);                            // Nbr of input rcds`,
		`end-ds;`,
		`dcl-s p2@          Pointer;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: false }));

	const hedinf = assertFound(cache.find(`HEDINF`), `HEDINF`);
	expect(hedinf).toBeDefined();
	expect(hedinf.subItems.length).toBe(5);
	const p2at = assertFound(cache.find(`p2@`), `p2@`);
	expect(p2at).toBeDefined();

	const { indentErrors, errors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(errors.length).toBe(0);
	expect(indentErrors.length).toBe(0);
});

test('issue_353_indent_2', async () => {
	const lines = [
		`**free`,
		`dcl-ds HEDINF                     based(p1@);`,
		`  HRLEN                 Int(10:0);                            // Record length`,
		`   HCRRN                 Int(10:0);                            // Cursor's RRN`,
		`  HCPOS                 Int(10:0);                            // Cursor's column`,
		`  HCCSID                Int(10:0);                            // CCSID of source`,
		`  HRECI                 Int(10:0);                            // Nbr of input rcds`,
		`end-ds;`,
		`dcl-s p2@          Pointer;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: false }));

	const hedinf = assertFound(cache.find(`HEDINF`), `HEDINF`);
	expect(hedinf).toBeDefined();
	expect(hedinf.subItems.length).toBe(5);
	const p2at = assertFound(cache.find(`p2@`), `p2@`);
	expect(p2at).toBeDefined();

	const { indentErrors, errors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(1);
	expect(indentErrors[0]).toMatchObject({
		line: 3,
		expectedIndent: 2,
		currentIndent: 3
	});
});

test('issue_353_indent_3', async () => {
	const lines = [
		`**free`,
		`begsr displayHelp;`,
		`  // Do something with this program's`,
		`  //  name and library ... assume the program is running`,
		`  //  from the same library as contains the source.`,
		`  fileName = 'QRPGLESRC';`,
		`  library = pgSts.lib;`,
		`endsr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: false }));
	const { indentErrors, errors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(errors.length).toBe(0);
	expect(indentErrors.length).toBe(0);
});

test('issue_353_indent_4', async () => {
	const lines = [
		`**FREE`,
		`dcl-c @QUOTE                   '''';`,
		``,
		`dcl-c @SOMETHING_IN_BETWEEN 'whatever';`,
		``,
		`dcl-c @SEUCOMMENT_FREE  '//&& ';`,
		`// ********************************************************************`,
		``,
		`dcl-ds copybookinfo_t           qualified template inz;`,
		`  qualObj;`,
		`  file                  Char(10)    overlay(qualObj: 1);`,
		`  lib                   Char(10)    overlay(qualObj: *NEXT);`,
		`  mbr                   Char(10);`,
		`  found                 Ind         inz(*OFF);`,
		`end-ds;`,
		`// ********************************************************************`,
	].join(`\r\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: false }));

	const atQuote = assertFound(cache.find(`@QUOTE`), `@QUOTE`);
	expect(atQuote).toBeDefined();
	expect(atQuote).toBeDefined();
	expect(atQuote.keyword[`CONST`]).toBe(`''''`);

	const atSomethingInBetween = assertFound(cache.find(`@SOMETHING_IN_BETWEEN`), `@SOMETHING_IN_BETWEEN`);
	expect(atSomethingInBetween).toBeDefined();
	expect(atSomethingInBetween.keyword[`CONST`]).toBe(`'whatever'`);

	const atSeuCommentFree = assertFound(cache.find(`@SEUCOMMENT_FREE`), `@SEUCOMMENT_FREE`);
	expect(atSeuCommentFree).toBeDefined();
	expect(atSeuCommentFree.keyword[`CONST`]).toBe(`'//&& '`);

	const copybookinfo_t = assertFound(cache.find(`copybookinfo_t`), `copybookinfo_t`);
	expect(copybookinfo_t).toBeDefined();
	expect(copybookinfo_t.subItems.length).toBe(5);
	expect(copybookinfo_t.keyword[`QUALIFIED`]).toBe(true);
	expect(copybookinfo_t.keyword[`TEMPLATE`]).toBe(true);
	expect(copybookinfo_t.keyword[`INZ`]).toBe(true);

	const { indentErrors, errors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(errors.length).toBe(0);
	expect(indentErrors.length).toBe(0);
});

test(`issue_353_indent_5`, async () => {
	const lines = [
		`**FREE`,
		`*in01 = 'yy' in %list('zz': ' ''');`,
		`*inLR = *ON;`,
		`return;`,
		`dcl-proc test;`,
		`  // If the line ends with a known end-of line character, then`,
		`  //  assume it is free format.  Make sure to strip any free-format`,
		`  //  comment first.  The stripping is not precise and will cause`,
		`  //  a free form line that has a '//' literal to not be detected.`,
		`  eol = ';';`,
		`end-proc;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: false }));

	const { indentErrors, errors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(errors.length).toBe(0);
	expect(indentErrors.length).toBe(0);
});

test(`issue_353_indent_6`, async () => {
	const lines = [
		`**FREE`,
		`*in01 = 'yy' in %list('zz': ' ''');`,
		`*inLR = *ON;`,
		`return;`,
		``,
		`dcl-proc test;`,
		`  if specType = 'C' and not likelyComment;`,
		`    if not (%subst(srcDta: 7: 2) in`,
		`        %list('  ': 'L0': 'L1': 'L2': 'L3': 'L4': 'L5'`,
		`        : 'L6': 'L7': 'L8': 'L9': 'LR': 'SR': 'AN': 'OR'));`,
		`      return *ON;`,
		`    endif;`,
		`  endif;`,
		``,
		`  // If the line ends with a known end-of line character, then`,
		`  //  assume it is free format.  Make sure to strip any free-format`,
		`  //  comment first.  The stripping is not precise and will cause`,
		`  //  a free form line that has a '//' literal to not be detected.`,
		`  eol = ';';`,
		`  posStr = %scan('//': srcDta);`,
		`  if posStr > 1;`,
		`    evalr eol = %trim(%subst(srcDta: 1: posStr - 1));`,
		`  endif;`,
		`  if (eol in %list(';': ':': '+': '-': '/': '*': '=': '_'));`,
		`    return *ON;`,
		`  endif;`,
		``,
		`  // Despite our best guesses, we cannot confirm this to be a`,
		`  //  free format line, so indicate that it is _not_ free format.`,
		`  return *OFF;`,
		`end-proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: false }));

	const { indentErrors, errors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2
	}, cache);

	expect(indentErrors.length).toBe(0);
});

test('issue_358_no_reference', async () => {
	const lines = [
		`**Free`,
		``,
		`Ctl-Opt Main(Lint_Test);`,
		`Ctl-Opt ActGrp(*Caller);`,
		``,
		`Dcl-s errorCPF Char(7) Import('_EXCP_MSGID');`,
		``,
		`Dcl-Proc Lint_Test;`,
		``,
		`  Dcl-Pi Lint_Test;`,
		``,
		`  End-Pi;`,
		``,
		`  Dcl-s error_msg like(t_error_msg);`,
		``,
		`  exsr set_error_msg;`,
		``,
		`  Monitor;`,
		``,
		`  On-Error;`,
		`    common_dblog(pgm_sts.thisPgm:'Initialize':%Trim(errorCPF) + ' - Error occurred.');`,
		`  EndMon;`,
		``,
		`  Return;`,
		``,
		`  Begsr set_error_msg;`,
		``,
		`    error_msg = 'Error message';`,
		``,
		`  Endsr;`,
		``,
		`  On-Exit;`,
		``,
		`End-Proc Lint_Test;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, collectReferences: true }));

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).toBe(0);
});

test('issue_358_no_reference_2', async () => {
	// This test case is built from rpgle-repl: REPL_VARS.SQLRPGLE

	const lines = [
		`**free`,
		`dcl-proc copyDataStructureDefinitions export;`,
		`  dcl-pi *n;`,
		`    variable likeds(t_variable) const;`,
		`  end-pi;`,
		``,
		`  dcl-s copyDataStructure like(t_variable.name);`,
		``,
		`  copyDataStructure = toUpperCase(variable.definition);`,
		`  copyDataStructure = %scanrpl('LIKEDS':'':copyDataStructure);`,
		`  copyDataStructure = %scanrpl('(':'':copyDataStructure);`,
		`  copyDataStructure = %scanrpl(')':'':copyDataStructure);`,
		`  copyDataStructure = %trim(toUpperCase(copyDataStructure));`,
		``,
		`  // see if it exists in the current scope`,
		`  exec sql`,
		`    INSERT INTO replvars`,
		`      (variable_name, variable_type, is_qualified, array_size,`,
		`       definition, variable_scope, is_template,`,
		`       defined)`,
		`    SELECT :variable.name, 'datastruct',`,
		`           /* DS's declared LIKEDS are qualified for free */`,
		`           'Y', NULLIF(:variable.arraySize, 0),`,
		`           NULLIF(:variable.definition, ''), :variable.scope,`,
		`           :variable.template, COALESCE(defined, 'N')`,
		`      FROM replvars`,
		`     WHERE session_id = (QSYS2.JOB_NAME)`,
		`           AND UPPER(variable_name) = UPPER(:copyDataStructure)`,
		`           AND variable_scope = :variable.scope;`,
		``,
		``,
		``,
		`end-proc;`,
		``,
		`dcl-proc fetchStoredVariable export;`,
		`  dcl-pi *n likeds(t_variable);`,
		`    variableName like(t_variable.name) const;`,
		`    scope like(t_variable.scope) const;`,
		`  end-pi;`,
		``,
		`  dcl-ds variable likeds(t_variable);`,
		``,
		`  variable.id = 0;`,
		`  variable.name = variableName;`,
		`  variable.arraySize = 0;`,
		`  variable.parentName = *blanks;`,
		`  variable.parentArraySize = 0;`,
		``,
		`  if %scan('*IN': toUpperCase(%trim(variableName))) = 1;`,
		`    variable.type = '*indicator';`,
		`    return variable;`,
		`  endif;`,
		``,
		`  // check the exact name first`,
		`  exec sql`,
		`    SELECT variable_name,`,
		`            CAST(variable_type AS CHAR(10)),`,
		`            COALESCE(array_size, 0),`,
		`            COALESCE(parent_data_structure, ''),`,
		``,
		`            0,`,
		`            variable_scope,`,
		`            COALESCE(definition, ''),`,
		`            isTemplate,`,
		`            defined,`,
		`            variable_id,`,
		`            is_used`,
		`       INTO :variable`,
		`       FROM replvars`,
		`      WHERE session_id = (QSYS2.JOB_NAME)`,
		`           AND UPPER(variable_name) = UPPER(:variableName)`,
		`           AND variable_scope = :scope`,
		`           AND parent_data_structure IS NULL`,
		`      ORDER BY parent_data_structure`,
		`      LIMIT 1;`,
		``,
		`  if sqlstt = '00000';`,
		`    return variable;`,
		`  endif;`,
		`end-process;`,
	].join(`\r\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, collectReferences: true }));

	const procA = assertFound(cache.find(`copyDataStructureDefinitions`), `copyDataStructureDefinitions`);

	const procAScope = assertScope(procA.scope, `copyDataStructureDefinitions`);
	for (const vari of procAScope.variables) {
		for (const ref of vari.references) {
			expect(vari.name.toUpperCase()).toBe(lines.substring(ref.offset.start, ref.offset.end).toUpperCase());
		}
	}

	const procB = assertFound(cache.find(`fetchStoredVariable`), `fetchStoredVariable`);

	const procBScope = assertScope(procB.scope, `fetchStoredVariable`);
	for (const parm of procBScope.parameters) {
		for (const ref of parm.references) {
			expect(parm.name.toUpperCase()).toBe(lines.substring(ref.offset.start, ref.offset.end).toUpperCase());
		}
	}
});

test('issue_361_bracket_usage', async () => {
	const lines = [
		`**FREE`,
		`/copy stat`,
		``,
		`EXEC SQL`,
		`  DECLARE UserInput CURSOR FOR`,
		`    SELECT field FROM file`,
		`    WHERE  field = :code`,
		`    ORDER BY field ASC;`,
		``,
		`EXEC SQL`,
		`  OPEN UserInput;`,
		``,
		`EXEC SQL`,
		`  FETCH NEXT FROM UserInput INTO :MyRpgVar`,
		`   For Read Only With NC;`,
		``,
		`Dow SQLSTATE = '00000';`,
		`  EXEC SQL`,
		`    FETCH NEXT FROM UserInput INTO :MyRpgVar;`,
		`ENDDO;`,
		``,
		`EXEC SQL`,
		`  CLOSE UserInput;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, collectReferences: true, withIncludes: true }));

	expect(cache.includes.length).toBe(1);

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		RequiresParameter: true
	});

	expect(errors.length).toBe(0);
});

test('no names cannot be referenced', async () => {
	const lines = [
		`**FREE`,
		`//...`,
		`// Valid commands and the corresponding object type`,
		`DCL-DS CommandsDS;`,
		`  *n CHAR(10) INZ('CRTCMD');`,
		`  *n CHAR(10) INZ('CRTBNDCL');`,
		`  *n CHAR(10) INZ('CRTCLMOD');`,
		`  *n CHAR(10) INZ('CRTDSPF');`,
		`  *n CHAR(10) INZ('CRTPRTF');`,
		`  *n CHAR(10) INZ('CRTLF');`,
		`  *n CHAR(10) INZ('CRTPF');`,
		`  *n CHAR(10) INZ('CRTMNU');`,
		`  *n CHAR(10) INZ('CRTPNLGRP');`,
		`  *n CHAR(10) INZ('CRTQMQRY');`,
		`  *n CHAR(10) INZ('CRTSRVPGM');`,
		`  *n CHAR(10) INZ('CRTWSCST');`,
		`  *n CHAR(10) INZ('CRTRPGPGM');`,
		`  *n CHAR(10) INZ('CRTSQLRPG');`,
		`  Commands CHAR(10) DIM(14) POS(1);`,
		`END-DS;`,
		``,
		`DCL-DS ObjTypesDS;`,
		`  *n CHAR(10) INZ('CMD');`,
		`  *n CHAR(10) INZ('PGM');`,
		`  *n CHAR(10) INZ('MODULE');`,
		`  *n CHAR(10) INZ('FILE');`,
		`  *n CHAR(10) INZ('FILE');`,
		`  *n CHAR(10) INZ('FILE');`,
		`  *n CHAR(10) INZ('FILE');`,
		`  *n CHAR(10) INZ('MENU');`,
		`  *n CHAR(10) INZ('PNLGRP');`,
		`  *n CHAR(10) INZ('QMQRY');`,
		`  *n CHAR(10) INZ('SRVPGM');`,
		`  *n CHAR(10) INZ('WSCST');`,
		`  *n CHAR(10) INZ('PGM');`,
		`  *n CHAR(10) INZ('PGM');`,
		`  ObjTypes CHAR(10) DIM(14) POS(1);`,
		`END-DS;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true
	}, cache);

	expect(errors.length).toBe(4);

	const unusedNames = [`Commands`, `CommandsDS`, `ObjTypes`, `ObjTypesDS`];

	for (let i = 0; i < errors.length; i++) {
		expect(errors[i].type).toBe(`NoUnreferenced`);
		expect(lines.substring(errors[i].offset.start, errors[i].offset.end).includes(unusedNames[i])).toBeTruthy();
	}
});

test('NoSELECTAll across multiple lines', () => {
	const lines = [
		`**free`,
		`dcl-s i int(10);`,
		`dcl-s j int(10);`,
		`dcl-s k int(10);`,
		``,
		`exec sql`,
		`  select`,
		`  *`,
		`  into`,
		`  :aDS`,
		`  from`,
		`  myfile`,
		`  fetch first row only;`,
	].join(`\n`);

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoSELECTAll: true
	});

	expect(errors.length).toBe(1);
	expect(errors[0].type).toBe(`NoSELECTAll`);
});

test('allow special global subroutines', async () => {
	const lines = [
		`**free`,
		`// *PSSR can be global or local; should require entry in appropriate "Allowed...Subroutines" to suppress.`,
		`begsr *PSSR;`,
		`  comment = '*PSSR subroutines can be created in global scope.';`,
		`endsr;`,
		``,
		`// *INZSR is only allowed in global; however, an entry should be required in "AllowedGlobalSubroutines" to suppress.`,
		`begsr *INZSR;`,
		`  comment = '*INZSR subroutines can be created only in global scope.';`,
		`endsr;`,
		``,
		`// Because the routine is in "AllowedGlobalSubroutines", no error should be flagged.`,
		`begsr allowedInGlobal;`,
		`  comment = 'Subroutine "allowedInGlobal" is allowed in global scope.';`,
		`endsr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoGlobalSubroutines: true
	}, cache);

	expect(errors.length).toBe(2);
});

test('inline end-ds closes dcl-ds in the same statement', async () => {
	const lines = [
		`**free`,
		``,
		`dcl-ds foo extname('SOMEFILE')`,
		`  prefix(b4) end-ds;`,
		``,
		`return;`
	].join(`\n`);

	const { indentErrors } = Linter.getErrors({ uri, content: lines }, {
		indent: 2,
	});

	expect(indentErrors).toHaveLength(0);
});

test('missing end-ds: merged with the next declaration', () => {
	const lines = [
		`**free`,
		`dcl-ds foo extname('SOMEFILE')`,
		`  prefix(b4)`,
		`dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
		`return;`
	].join(`\n`);

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SQLRunner: true,
	});

	expect(errors).toMatchObject([
		{ type: `MissingEndDS`, offset: { start: 7, end: 13 } }
	]);
});

test('missing end-ds: merged statement with blank line (negative indent)', () => {
	const lines = [
		`**free`,
		``,
		`dcl-ds foo extname('SOMEFILE')`,
		`   prefix(b4) `,
		``,
		`dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
		``,
		`return;`
	].join(`\n`);

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SQLRunner: true,
	});

	expect(errors).toMatchObject([
		{ type: `MissingEndDS`, offset: { start: 8, end: 14 } }
	]);
});

test('missing end-ds: merged statement respects @rpglint-skip and needs a rule enabled', () => {
	const merged = [
		`dcl-ds foo extname('SOMEFILE')`,
		`   prefix(b4) `,
		``,
		`dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
		``,
		`return;`
	];

	const skipped = Linter.getErrors({ uri, content: [`**free`, ``, `// @rpglint-skip`, ...merged].join(`\n`) }, {
		SQLRunner: true,
	});
	expect(skipped.errors).toHaveLength(0);

	const noRules = Linter.getErrors({ uri, content: [`**free`, ``, ...merged].join(`\n`) }, {});
	expect(noRules.errors).toHaveLength(0);
});

test('missing end-ds: merged statement is not reported when MissingSemicolon is enabled', () => {
	const lines = [
		`**free`,
		`dcl-ds foo extname('SOMEFILE')`,
		`  prefix(b4)`,
		`dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
		`return;`
	].join(`\n`);

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		MissingSemicolon: true,
	});

	// `prefix(b4)` continues the declaration: only the `;` after it is missing
	expect(errors).toMatchObject([
		{ type: `MissingSemicolon`, offset: { start: endOfLineOffset(lines, `  prefix(b4)`) } }
	]);
});

test('missing end-pr, end-pi and end-enum: merged with the next declaration', () => {
	const pr = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-pr bar extpgm('BAR')`,
			`dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
			`return;`
		].join(`\n`)
	}, { SQLRunner: true });
	expect(pr.errors).toMatchObject([{ type: `MissingEndPR`, offset: { start: 7, end: 13 } }]);

	const pi = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-proc p;`,
			`  dcl-pi *n`,
			`  dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
			`end-proc;`
		].join(`\n`)
	}, { SQLRunner: true });
	expect(pi.errors).toMatchObject([{ type: `MissingEndPI`, offset: { start: 21, end: 27 } }]);

	const enumeration = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-enum colors`,
			`dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
			`return;`
		].join(`\n`)
	}, { SQLRunner: true });
	expect(enumeration.errors).toMatchObject([{ type: `MissingEndENUM`, offset: { start: 7, end: 15 } }]);
});

test('missing end-ds: semicolon present, block still open at end of source', () => {
	const eof = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-ds foo extname('SOMEFILE')`,
			`  prefix(b4);`,
			`dcl-s x int(10);`,
		].join(`\n`)
	}, { SQLRunner: true });
	expect(eof.errors).toMatchObject([{ type: `MissingEndDS`, offset: { start: 7, end: 13 } }]);

	// The inner DS is closed, the outer one is not
	const nested = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-ds foo extname('SOMEFILE');`,
			`dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
			`return;`
		].join(`\n`)
	}, { SQLRunner: true });
	expect(nested.errors).toMatchObject([{ type: `MissingEndDS`, offset: { start: 7, end: 13 } }]);
});

test('missing end-xx: block still open at dcl-proc / end-proc', () => {
	const beforeProc = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-ds foo qualified;`,
			`  a char(1);`,
			`dcl-proc p;`,
			`end-proc;`
		].join(`\n`)
	}, { SQLRunner: true });
	expect(beforeProc.errors).toMatchObject([{ type: `MissingEndDS`, offset: { start: 7, end: 13 } }]);

	const atEndProc = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-proc p;`,
			`  dcl-ds foo qualified;`,
			`    a char(1);`,
			`end-proc;`,
			`dcl-proc q;`,
			`end-proc;`
		].join(`\n`)
	}, { SQLRunner: true });
	expect(atEndProc.errors).toMatchObject([{ type: `MissingEndDS`, offset: { start: 21, end: 27 } }]);

	const pi = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-proc p;`,
			`  dcl-pi *n;`,
			`    p1 int(10);`,
			`end-proc;`
		].join(`\n`)
	}, { SQLRunner: true });
	expect(pi.errors).toMatchObject([{ type: `MissingEndPI`, offset: { start: 21, end: 27 } }]);
});

test('missing end-xx: not reported when a /copy or /include may close the block', () => {
	// The END-DS is in the copy member, which is not part of the linted file
	const ds = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-ds foo qualified;`,
			`  a char(1);`,
			`/copy qrpglesrc,foo_end`,
			`dcl-s x int(10);`,
		].join(`\n`)
	}, { SQLRunner: true });
	expect(ds.errors).toHaveLength(0);

	const pr = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-pr a extpgm('A');`,
			`/include qrpglesrc,a_parms`,
			`dcl-proc p;`,
			`end-proc;`,
		].join(`\n`)
	}, { SQLRunner: true });
	expect(pr.errors).toHaveLength(0);

	// A block opened after the /copy is still checked
	const after = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-ds foo qualified;`,
			`/copy qrpglesrc,foo_end`,
			`dcl-ds bar qualified;`,
			`  b char(1);`,
		].join(`\n`)
	}, { SQLRunner: true });
	expect(after.errors).toMatchObject([{ type: `MissingEndDS`, offset: { start: 53, end: 59 } }]);
});

test('missing end-pr and end-enum: semicolon present', () => {
	const pr = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-pr a extpgm('A');`,
			`  p1 int(10);`,
			`dcl-pr b extpgm('B');`,
			`end-pr;`
		].join(`\n`)
	}, { SQLRunner: true });
	expect(pr.errors).toMatchObject([{ type: `MissingEndPR`, offset: { start: 7, end: 13 } }]);

	const enumeration = Linter.getErrors({
		uri, content: [
			`**free`,
			`dcl-enum colors;`,
			`  red 1;`,
		].join(`\n`)
	}, { SQLRunner: true });
	expect(enumeration.errors).toMatchObject([{ type: `MissingEndENUM`, offset: { start: 7, end: 15 } }]);
});

test('missing end-xx: not reported for valid declarations', () => {
	const lines = [
		`**free`,
		`dcl-ds a extname('A') end-ds;`,
		`dcl-ds b extname('B')`,
		`  end-ds;`,
		`dcl-ds c qualified;`,
		`  x char(1);`,
		`end-ds;`,
		`dcl-ds d likeds(c);`,
		`dcl-ds e qualified;`,
		`  dcl-ds f;`,
		`    y char(1);`,
		`  end-ds;`,
		`end-ds;`,
		`dcl-pr g extpgm('G') end-pr;`,
		`dcl-pr h overload(g);`,
		`dcl-enum i;`,
		`  z 1;`,
		`end-enum;`,
		`dcl-proc p;`,
		`  dcl-pi *n end-pi;`,
		`end-proc;`
	].join(`\n`);

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SQLRunner: true,
	});

	expect(errors).toHaveLength(0);
});

test('missing end-xx: not reported for blocks opened inside /if', () => {
	const lines = [
		`**free`,
		`/if defined(V1)`,
		`dcl-pr a extproc('A');`,
		`/else`,
		`dcl-pr a extproc('B');`,
		`/endif`,
		`  p1 int(10);`,
		`end-pr;`,
		`/if defined(V1)`,
		`dcl-ds d qualified;`,
		`/else`,
		`dcl-ds d qualified template;`,
		`/endif`,
		`  a char(1);`,
		`end-ds;`
	].join(`\n`);

	const { errors } = Linter.getErrors({ uri, content: lines }, {
		SQLRunner: true,
	});

	expect(errors).toHaveLength(0);
});

test("DS template references", async () => {
	const lines = [
		`**free`,
		``,
		`Dcl-Ds dept ExtName('department') Qualified template end-ds;`,
		``,
		`Dcl-DS dsExample qualified inz;`,
		`  Field1 like(dept.DEPTNO) inz;`,
		`  Field2 like(dept.DEPTNAME) inz;`,
		`END-DS`,
		``,
		`return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { withIncludes: true, ignoreCache: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		NoUnreferenced: true,
	}, cache);

	const dept = assertFound(cache.find(`dept`), `dept`);
	const deptno = assertFound(dept.subItems.find(s => s.name === `DEPTNO`), `DEPTNO`);
	const deptname = assertFound(dept.subItems.find(s => s.name === `DEPTNAME`), `DEPTNAME`);

	expect(deptno.references.length).toBe(1);
	expect(deptname.references.length).toBe(1);

	expect(errors.length).toBe(3);

	for (const err of errors) {
		expect(lines.substring(err.offset.start, err.offset.end)).toContain(`inz`);
	}

});

test('embedded sql with variable references (#209)', async () => {
	const lines = [
		`**free`,
		`Ctl-Opt DftActGrp(*no)ActGrp(*StgMdl)`,
		`StgMdl(*SNGLVL)`,
		`Thread(*Concurrent)`,
		`Option(*NoUnRef :*SrcStmt :*NoDebugIo)`,
		`DatFmt(*Iso) TimFmt(*Iso)`,
		`Debug(*Constants)`,
		`Expropts(*AlwBlankNum)`,
		`AlwNull(*UsrCtl)`,
		`DftName(TESTFORM)`,
		`Text('Test for format document');`,
		`// ____________________________________________________________________________`,
		``,
		`Dcl-s Ostpc Char(10);`,
		``,
		`Exec Sql`,
		`  Set Option Datfmt = *Iso, Timfmt = *Iso, Closqlcsr = *EndMod, Commit = *none;`,
		``,
		`Ostpc = 'TEST';`,
		``,
		`Exec Sql`,
		`  update testupdate`,
		`  set ostpc = :OStPc`,
		`  where ococl = '20470' and otito = 'FCT';`,
		``,
		`Return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true,
		SQLHostVarCheck: true
	}, cache);

	expect(errors.length).toBe(2);

	const hostError = errors[0];
	expect(hostError.type).toBe(`SQLHostVarCheck`);
	expect(lines.substring(hostError.offset.start, hostError.offset.end)).toContain(`ostpc`);
	expect(hostError.newValue).toBe(`:ostpc`);

	const caseError = errors[1];
	expect(caseError.type).toBe(`IncorrectVariableCase`);
	expect(lines.substring(caseError.offset.start, caseError.offset.end)).toContain(`OStPc`);
	expect(caseError.newValue).toBe(`Ostpc`);
});

test('crash report #388', async () => {
	const lines = [
		`**free`,
		``,
		`ctl-opt dftactgrp(*no);`,
		``,
		`/INCLUDE 'qrpgleref/constants.rpgleinc'`,
		``,
		`dcl-s mytext char(50);`,
		``,
		`Dcl-PR printf Int(10) extproc('printf');`,
		`  input Pointer value options(*string);`,
		`End-PR;`,
		``,
		`mytext = 'Hello to all you people';`,
		`printf(mytext);`,
		``,
		`// ========================================`,
		`// some desc here`,
		`// ========================================`,
		`begsr somesrtitle; `,
		`  // some other comment `,
		`  chain a b ;`,
		`  `,
		`   if(%found(b);`,
		`     // do something `,
		`     // error occurs near here in the logs`,
		`   elseif; `,
		`     // do something `,
		`   endif; `,
		`endsr; `,
		``,
		`dsply mytext;`,
		``,
		`return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		"ForceOptionalParens": true,
	}, cache);

	expect(errors.length).toBe(0);
});

test('subfield casing #402', async () => {
	const lines = [
		`**free`,
		``,
		`ctl-opt text('RPGLE Linter Example 02');`,
		`ctl-opt dftactgrp(*no) actgrp(*new);`,
		`ctl-opt main(LINTER02);`,
		``,
		`dcl-ds CUSTOMER_t qualified template inz;`,
		`  CODE          char(10) inz('');`,
		`  NAME          varchar(40) inz('');`,
		`  CREDIT_LIMIT  packed(11:2) inz(0);`,
		`end-ds;`,
		``,
		`dcl-proc LINTER02;`,
		``,
		`  dcl-ds customer likeds(CUSTOMER_t) inz(*likeds);`,
		``,
		`  customer = new_customer('ABC123':'Richard Moulton');`,
		``,
		`  return;`,
		`end-proc;`,
		``,
		`dcl-proc new_customer;`,
		`  dcl-pi *n likeds(CUSTOMER_t);`,
		`    code char(10) const;`,
		`    name varchar(40) const;`,
		`  end-pi;`,
		``,
		`  dcl-ds customer likeds(CUSTOMER_t) inz(*likeds);`,
		``,
		`  customer.CODE = %upper(code);`,
		`  customer.NAmE = name;`,
		`  customer.CREDIT_LIMIT = 1000;`,
		``,
		`  return customer;`,
		`end-proc;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));
	const { errors } = Linter.getErrors({ uri, content: lines }, {
		IncorrectVariableCase: true,
	}, cache);

	expect(errors.length).toBe(1);

	expect(errors[0].type).toBe(`IncorrectVariableCase`);
	expect(lines.substring(errors[0].offset.start, errors[0].offset.end)).toContain(`NAmE`);
	expect(errors[0].newValue).toBe(`NAME`);
});
test('missing end-ds: END-DS skipped with @rpglint-skip still closes the block', () => {
	for (const skip of [`// @rpglint-skip`, `// @rpglint-skip-rules`]) {
		const { errors } = Linter.getErrors({
			uri, content: [
				`**free`,
				`dcl-ds foo qualified;`,
				`  a char(1);`,
				skip,
				`end-ds;`,
			].join(`\n`)
		}, { SQLRunner: true });

		expect(errors).toHaveLength(0);
	}
});

test('missing end-ds: merged LIKEDS/LIKEREC/OVERLOAD declarations need no END-xx', () => {
	for (const declaration of [`dcl-ds foo likeds(bar)`, `dcl-ds foo likerec(fmt : *ALL)`, `dcl-pr foo overload(fooA : fooB)`]) {
		const { errors } = Linter.getErrors({
			uri, content: [
				`**free`,
				declaration,
				`dcl-ds foo2 extname('SOMEFILE2') end-ds;`,
				`return;`
			].join(`\n`)
		}, { SQLRunner: true });

		expect(errors).toHaveLength(0);
	}
});

test("linter_missing_semicolon_ignores_multiline_declarations", () => {
	const lines = [
		`**FREE`,
		`ctl-opt dftactgrp(*no)`,
		`  actgrp(*new);`,
		`dcl-f myfile usage(*input)`,
		`  keyed;`,
		`dcl-s text`,
		`  char(10)`,
		`  inz('a');`,
		`dcl-ds copy qualified`,
		`  likeds(text);`,
		`dcl-ds ext extname('SOMEFILE') qualified`,
		`end-ds;`,
		`dcl-ds prog qualified`,
		`  template;`,
		`  date char(8)`,
		`    inz('20260101');`,
		`end-ds;`,
		`dcl-pr proc extproc('PROC')`,
		`end-pr;`,
		`return;`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});

test("linter_missing_semicolon_reports_declaration_followed_by_subfield", () => {
	const lines = [
		`**FREE`,
		`dcl-ds header qualified`,
		`  a char(1);`,
		`end-ds;`,
		`dcl-ds subfields qualified;`,
		`  date char(8)`,
		`  time char(6);`,
		`end-ds;`,
	].join(`\n`);

	const errors = getMissingSemicolonErrors(lines);

	expect(errors.map(error => error.offset.start)).toEqual([
		endOfLineOffset(lines, `dcl-ds header qualified`),
		endOfLineOffset(lines, `  date char(8)`),
	]);
});

test("linter_missing_semicolon_ignores_named_compile_time_data", () => {
	const lines = [
		`**FREE`,
		`dcl-s arr char(10) dim(2) ctdata;`,
		`return;`,
		`**CTDATA arr`,
		`first`,
		`second`,
	].join(`\n`);

	expect(getMissingSemicolonErrors(lines)).toHaveLength(0);
});
