import { describe, expect, test } from "vitest";
import setupParser from "../parserSetup";

const parser = setupParser();
const uri = `source.rpgle`;

const numbers = (from: number, to: number) =>
	Array.from({ length: to - from + 1 }, (_, i) => (from + i).toString().padStart(2, `0`));
const family = (prefix: string, suffixes: string) => suffixes.split(``).map(suffix => `${prefix}${suffix}`);

/**
 * Every indicator that can be written as *INxx.
 * Per the ILE RPG Reference, that is any RPG IV indicator except 1P and MR.
 */
const FAMILIES: [string, string[]][] = [
	[`general 01-99`, numbers(1, 99)],
	[`overflow OA-OG, OV`, family(`O`, `ABCDEFGV`)],
	[`external U1-U8`, family(`U`, `12345678`)],
	[`control level L1-L9`, family(`L`, `123456789`)],
	[`halt H1-H9`, family(`H`, `123456789`)],
	[`function key KA-KN, KP-KY`, family(`K`, `ABCDEFGHIJKLMNPQRSTUVWXY`)],
	[`last record LR`, [`LR`]],
	[`return RT`, [`RT`]],
];

/** Builds a fixed-format line from [column, text] pairs. Columns start at 1. */
const spec = (...parts: [number, string][]) =>
	parts.reduce((line, [column, text]) => line.padEnd(column - 1).substring(0, column - 1) + text, ``);

const parse = async (lines: string[]) => {
	const cache = await parser.getDocs(uri, lines.join(`\n`), { ignoreCache: true, withIncludes: true, collectReferences: true });
	expect(cache).toBeDefined();
	return cache!;
};

/** The 1-based lines that reference an indicator, without duplicates. */
const linesOf = async (lines: string[], indicator: string) => {
	const text = lines.join(`\n`);
	const found = (await parse(lines)).indicators.find(i => i.name === `IN${indicator}`);
	const at = (found?.references || []).map(ref => text.substring(0, ref.offset.start).split(`\n`).length);
	return [...new Set(at)];
};

/** The names that do not have exactly one reference on each of their two lines. */
const notTracked = async (names: string[], lines: string[], firstLine: number) => {
	const text = lines.join(`\n`);
	const indicators = (await parse(lines)).indicators;

	return names.filter((name, index) => {
		const found = indicators.find(i => i.name === `IN${name}`);
		const at = (found?.references || []).map(ref => text.substring(0, ref.offset.start).split(`\n`).length);
		const expected = [firstLine + index * 2, firstLine + index * 2 + 1];
		return at.join() !== expected.join();
	});
};

describe(`indicator names`, () => {
	test.each(FAMILIES)(`%s in free format`, async (_family, names) => {
		const lines = [`**free`, ...names.flatMap(name => [`*in${name.toLowerCase()} = *on;`, `*IN${name} = *OFF;`])];
		expect(await notTracked(names, lines, 2)).toEqual([]);
	});

	test.each(FAMILIES)(`%s in fixed format`, async (_family, names) => {
		const lines = names.flatMap(name => [
			spec([6, `C`], [26, `EVAL`], [36, `*IN${name} = *ON`]),
			spec([6, `C`], [26, `MOVE`], [36, `*OFF`], [50, `*IN${name}`]),
		]);
		expect(await notTracked(names, lines, 1)).toEqual([]);
	});

	test(`*IN00 is not an indicator`, async () => {
		const cache = await parse([`**free`, `return;`]);
		expect(cache.indicators.map(i => i.name)).not.toContain(`IN00`);
	});

	test(`each indicator is listed once`, async () => {
		const names = (await parse([`**free`, `return;`])).indicators.map(i => i.name);
		expect(names.filter((name, index) => names.indexOf(name) !== index)).toEqual([]);
	});
});

describe(`indicator usage`, () => {
	const calc: [number, string][] = [[26, `EVAL`], [36, `x = 1`]];

	test(`free-format expression`, async () => {
		const lines = [`**free`, `if *inof or not *inu1;`, `endif;`];
		expect(await linesOf(lines, `OF`)).toEqual([2]);
		expect(await linesOf(lines, `U1`)).toEqual([2]);
	});

	test.each([
		[`41`, ` 41`],
		[`42`, `N42`],
		[`OG`, ` OG`],
		[`U2`, ` U2`],
	])(`conditioning indicator %s (columns 9-11: "%s")`, async (indicator, columns) => {
		expect(await linesOf([spec([6, `C`], [9, columns], ...calc)], indicator)).toEqual([1]);
	});

	test(`resulting indicators (columns 71-76)`, async () => {
		const lines = [spec([6, `C`], [26, `SETON`], [71, `44OALR`])];
		expect(await linesOf(lines, `44`)).toEqual([1]);
		expect(await linesOf(lines, `OA`)).toEqual([1]);
		expect(await linesOf(lines, `LR`)).toEqual([1]);
	});

	// Known gaps: the parser does not record these yet.
	test.todo(`conditioning indicators are recorded once, not twice`);
	test.todo(`control level (columns 7-8): L2, LR`);
	test.todo(`OFLIND(*INOF) on an F-spec`);
	test.todo(`output spec conditioning: OF, 1P, N49`);
	test.todo(`array element: *IN(48) and *IN,61`);
	test.todo(`MOVEA to a range: *IN(60)`);
});
