import { describe, it, expect } from 'vitest';
import { isInSqlBlock, isInCommentOrString, createSqlBlockChecker } from '../../language/utils/sqlDetection';

describe('sqlDetection', () => {
	describe('isInSqlBlock', () => {
		it('should detect position on EXEC SQL line', () => {
			const code = `exec sql select * from table;`;
			const offset = 10; // Inside "select"
			expect(isInSqlBlock(code, offset)).to.be.true;
		});

		it('should detect position in multi-line SQL block', () => {
			const code = `exec sql
	select *
	from table
	where id = 1;`;
			const offset = code.indexOf('from'); // Inside SQL block
			expect(isInSqlBlock(code, offset)).to.be.true;
		});

		it('should not detect position after SQL block ends', () => {
			const code = `exec sql
	select * from table;

if x > 0;
	y = 1;
endif;`;
			const offset = code.indexOf('if x'); // After SQL block
			expect(isInSqlBlock(code, offset)).to.be.false;
		});

		it('should handle SQL block without semicolon yet', () => {
			const code = `exec sql
	select *
	from table`;
			const offset = code.indexOf('from');
			expect(isInSqlBlock(code, offset)).to.be.true;
		});

		it('should not detect position before SQL block', () => {
			const code = `if x > 0;
	exec sql select * from table;
endif;`;
			const offset = code.indexOf('if'); // Before SQL block
			expect(isInSqlBlock(code, offset)).to.be.false;
		});

		it('should handle multiple SQL blocks', () => {
			const code = `exec sql select * from table1;
if x > 0;
	exec sql select * from table2;
endif;`;
			const offset1 = code.indexOf('table1');
			const offset2 = code.indexOf('if x');
			const offset3 = code.indexOf('table2');

			expect(isInSqlBlock(code, offset1)).to.be.true;
			expect(isInSqlBlock(code, offset2)).to.be.false;
			expect(isInSqlBlock(code, offset3)).to.be.true;
		});

		it('should handle EXEC SQL with whitespace', () => {
			const code = `  exec   sql
		select * from table;`;
			const offset = code.indexOf('select');
			expect(isInSqlBlock(code, offset)).to.be.true;
		});

		it('should be case insensitive', () => {
			const code = `EXEC SQL SELECT * FROM TABLE;`;
			const offset = code.indexOf('SELECT');
			expect(isInSqlBlock(code, offset)).to.be.true;
		});

		it('should detect position in fixed-format C/EXEC SQL block', () => {
			const code = `     C/EXEC SQL
		 C+ Set Option COMMIT = *NONE
		 C/END-EXEC
		 C                   IF        FLAG <> ''
		 C                   ENDIF`;
			const sqlOffset = code.indexOf('Option');
			expect(isInSqlBlock(code, sqlOffset)).to.be.true;
		});

		it('should not detect position after fixed-format C/END-EXEC', () => {
			const code = `     C/EXEC SQL
		 C+ Set Option COMMIT = *NONE
		 C/END-EXEC
		 C                   IF        FLAG <> ''
		 C                   ENDIF`;
			const ifOffset = code.indexOf('IF        FLAG');
			expect(isInSqlBlock(code, ifOffset)).to.be.false;
		});

		it('should not keep fixed SQL mode active for following fixed-form code', () => {
			const code = `     C/EXEC SQL
		 C+ Set Option COMMIT = *NONE
		 C/END-EXEC

		 CSR   ELAB          BEGSR
		 C                   IF        IDARIF <> ''
		 C                   ENDIF
		 C                   ENDSR`;

			const begsrOffset = code.indexOf('BEGSR');
			const endifOffset = code.indexOf('ENDIF');

			expect(isInSqlBlock(code, begsrOffset)).to.be.false;
			expect(isInSqlBlock(code, endifOffset)).to.be.false;
		});

		it('should detect fixed-format SQL with column-6 C markers and sequence prefixes', () => {
			const code = `00001C/EXEC SQL
00002C+ Set Option COMMIT = *NONE
00003C/END-EXEC
00004C                   IF        FLAG <> ''
00005C                   ENDIF`;

			const sqlOffset = code.indexOf('Option');
			const ifOffset = code.indexOf('IF        FLAG');

			expect(isInSqlBlock(code, sqlOffset)).to.be.true;
			expect(isInSqlBlock(code, ifOffset)).to.be.false;
		});
	});

	describe('isInCommentOrString', () => {
		it('should detect position in line comment', () => {
			const code = `if x > 0; // this is a comment`;
			const offset = code.indexOf('comment');
			expect(isInCommentOrString(code, offset)).to.be.true;
		});

		it('should not detect position before comment', () => {
			const code = `if x > 0; // comment`;
			const offset = code.indexOf('if');
			expect(isInCommentOrString(code, offset)).to.be.false;
		});

		it('should detect position inside single-quoted string', () => {
			const code = `msg = 'hello world';`;
			const offset = code.indexOf('world');
			expect(isInCommentOrString(code, offset)).to.be.true;
		});

		it('should not detect position outside string', () => {
			const code = `msg = 'hello';`;
			const offset = code.indexOf('msg');
			expect(isInCommentOrString(code, offset)).to.be.false;
		});

		it('should handle multiple strings on same line', () => {
			const code = `msg = 'hello' + 'world';`;
			const offset1 = code.indexOf('hello');
			const offset2 = code.indexOf('+');
			const offset3 = code.indexOf('world');

			expect(isInCommentOrString(code, offset1)).to.be.true;
			expect(isInCommentOrString(code, offset2)).to.be.false;
			expect(isInCommentOrString(code, offset3)).to.be.true;
		});

		it('should handle string with escaped quotes', () => {
			const code = `msg = 'it''s working';`;
			const offset = code.indexOf('working');
			expect(isInCommentOrString(code, offset)).to.be.true;
		});

		it('should handle comment after string', () => {
			const code = `msg = 'hello'; // comment`;
			const offset1 = code.indexOf('hello');
			const offset2 = code.indexOf('comment');

			expect(isInCommentOrString(code, offset1)).to.be.true;
			expect(isInCommentOrString(code, offset2)).to.be.true;
		});

		it('should not detect in empty line', () => {
			const code = `if x > 0;

endif;`;
			const offset = code.indexOf('\n\n') + 1;
			expect(isInCommentOrString(code, offset)).to.be.false;
		});

		it('should handle line starting with comment', () => {
			const code = `// full line comment
if x > 0;`;
			const offset = code.indexOf('full');
			expect(isInCommentOrString(code, offset)).to.be.true;
		});

		it('should handle unclosed string at end of line', () => {
			const code = `msg = 'unclosed`;
			const offset = code.indexOf('unclosed');
			expect(isInCommentOrString(code, offset)).to.be.true;
		});

		it('should detect keyword on continuation line inside string literal', () => {
			// The string opens on the first line (ends with + inside the string).
			// 'if' on the second line is still inside the string.
			const code = `msg = 'Let me +\n                  know if you are ready to proceed.';`;
			const offset = code.indexOf('know if') + 'know '.length;
			expect(isInCommentOrString(code, offset)).to.be.true;
		});

		it('should detect keyword on third continuation line', () => {
			const code = `msg = 'part1 +\n       part2 +\n       endif rest';`;
			const offset = code.lastIndexOf('endif');
			expect(isInCommentOrString(code, offset)).to.be.true;
		});

		it('should not misidentify keyword after separate string on continuation line', () => {
			// The first line closes its string before the +, so the second line starts fresh.
			// 'if' on the second line is inside its own new string literal.
			const code = `msg = 'Let me ' +\n                  'know if you are ready to proceed.';`;
			const offset = code.indexOf('know if') + 'know '.length;
			expect(isInCommentOrString(code, offset)).to.be.true;
		});

		it('should not flag code after a string containing //', () => {
			// // inside a completed string should not be treated as a line comment
			const code = `msg = 'http://example.com'; if (x > 0);`;
			const offset = code.indexOf(' if ') + 1;
			expect(isInCommentOrString(code, offset)).to.be.false;
		});
	});

	describe('integration tests', () => {
		it('should correctly identify SQL SELECT vs RPGLE SELECT', () => {
			const code = `exec sql
	select * from table;

select;
	when x = 1;
		y = 1;
endsl;`;

			const sqlSelectOffset = code.indexOf('select *');
			const rpgleSelectOffset = code.indexOf('select;');

			expect(isInSqlBlock(code, sqlSelectOffset)).to.be.true;
			expect(isInSqlBlock(code, rpgleSelectOffset)).to.be.false;
		});

		it('should handle commented SQL blocks', () => {
			const code = `// exec sql select * from table;
if x > 0;
	y = 1;
endif;`;

			const commentedSqlOffset = code.indexOf('select');
			const ifOffset = code.indexOf('if x');

			expect(isInCommentOrString(code, commentedSqlOffset)).to.be.true;
			expect(isInCommentOrString(code, ifOffset)).to.be.false;
		});

		it('should handle SQL in string literal', () => {
			const code = `msg = 'exec sql select * from table';`;
			const offset = code.indexOf('select');

			expect(isInCommentOrString(code, offset)).to.be.true;
			expect(isInSqlBlock(code, offset)).to.be.false;
		});
	});

	describe('createSqlBlockChecker', () => {
		const sources: { [name: string]: string } = {
			free: [
				`**free`,
				`dcl-s x int(10);`,
				`exec sql declare c1 cursor for select * from t for read only;`,
				`exec sql select count(*) into :x from t`,
				`  where a = ';' and b = 'it''s';`,
				`for x = 1 to 10; // exec sql select;`,
				`  dsply 'exec sql select';`,
				`endfor;`,
				`exec sql`,
				`  update t set a = 1;`,
				``,
			].join(`\r\n`),
			fixed: [
				`     C/EXEC SQL`,
				`     C+ DECLARE CUSTCUR CURSOR FOR`,
				`     C+   SELECT * FROM QIWS.QCUSTCDT FOR UPDATE`,
				`     C/END-EXEC`,
				`     C                   EVAL      X = 1`,
				`00100C/EXEC SQL SELECT 1 INTO :X FROM SYSIBM.SYSDUMMY1`,
				`00200C/END-EXEC`,
				`      /free`,
				`        exec sql select 1 into :x from sysibm.sysdummy1;`,
				`        x = 'string +`,
				`        exec sql still a string';`,
				`      /end-free`,
			].join(`\n`),
			unterminated: `**free\nexec sql select * from t\nwhere 1 = 1`,
			empty: ``,
		};

		for (const [name, text] of Object.entries(sources)) {
			it(`gives the same result as isInSqlBlock for every offset (${name})`, () => {
				const isInSql = createSqlBlockChecker(text);
				for (let offset = -1; offset <= text.length + 1; offset++) {
					expect(isInSql(offset), `offset ${offset}`).to.equal(isInSqlBlock(text, offset));
				}
			});
		}
	});
});