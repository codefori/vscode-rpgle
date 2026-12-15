import { describe, expect, test } from 'vitest';
import { getFoldingRanges } from '../../extension/server/src/providers/foldingRange';

function folds(lines: string[]) {
	const content = lines.join(`\n`);
	const document = {
		getText: () => content,
		positionAt: (offset: number) => {
			const before = content.substring(0, offset).split(`\n`);
			return { line: before.length - 1, character: before[before.length - 1].length };
		},
	};
	return getFoldingRanges(document).map(range => [range.startLine, range.endLine]);
}

describe('foldingRange', () => {
	test('dcl-proc with exec sql declare cursor for is foldable (#629)', () => {
		const ranges = folds([
			`**free`,
			`dcl-proc demo;`,
			`  dcl-s wKey char(10);`,
			``,
			`  exec sql`,
			`    declare c1 cursor for`,
			`      select A, B`,
			`      from MYTABLE`,
			`      where C = 'X'`,
			`        and D = :wKey;`,
			``,
			`  exec sql open c1;`,
			`  exec sql close c1;`,
			`end-proc;`,
		]);

		expect(ranges).toEqual([[1, 12]]);
	});

	test('SQL keywords do not open or close RPG blocks', () => {
		const ranges = folds([
			`**free`,
			`dcl-proc demo;`,
			`  if wKey <> '';`,
			`    exec sql declare c2 cursor for select A from T for update;`,
			`    exec sql`,
			`      select case when A = 1 then 'X' else 'Y' end`,
			`        into :wKey from T`,
			`        for read only;`,
			`  endif;`,
			`end-proc;`,
		]);

		expect(ranges).toContainEqual([1, 8]);
		expect(ranges).toContainEqual([2, 7]);
		expect(ranges).toHaveLength(2);
	});

	test('compiler directives do not open or close RPG blocks', () => {
		const ranges = folds([
			`**free`,
			`dcl-proc demo;`,
			`  if wKey <> '';`,
			`/if defined(DEBUG)`,
			`    dsply wKey;`,
			`/endif`,
			`/end-free`,
			`/free`,
			`  endif;`,
			`end-proc;`,
		]);

		expect(ranges).toContainEqual([1, 8]);
		expect(ranges).toContainEqual([2, 7]);
		expect(ranges).toHaveLength(2);
	});

	test('RPG for loop after an exec sql statement is still folded', () => {
		const ranges = folds([
			`**free`,
			`dcl-proc demo;`,
			`  exec sql declare c3 cursor for select A from T;`,
			`  for i = 1 to 10;`,
			`    dsply i;`,
			`  endfor;`,
			`end-proc;`,
		]);

		expect(ranges).toContainEqual([1, 5]);
		expect(ranges).toContainEqual([3, 4]);
		expect(ranges).toHaveLength(2);
	});
});
