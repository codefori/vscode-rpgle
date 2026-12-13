import { expect, test } from 'vitest';
import Parser from '../../language/ile/parser';
import tables from '../tables';
import { dspffdToRecordFormats } from '../../extension/server/src/data';
import { assertCache } from '../utils';

const lines = [
  `     FEMPLOYEE  IF   E           K DISK`,
  `     FDEPARTMENTIF   E           K DISK`,
].join(`\n`);

/** A parser whose table fetch is slow, so that two parses overlap, and counts the fetches. */
function slowParser() {
  const fetched: string[] = [];
  const parser = new Parser();
  parser.setTableFetch(async (table: string, aliases = false) => {
    fetched.push(table);
    await new Promise(resolve => setTimeout(resolve, 20));
    return dspffdToRecordFormats(tables[table as keyof typeof tables] || [], aliases);
  });
  return { parser, fetched };
}

// #600: a table being fetched by one parse was returned without fields to the other one
test(`concurrent parses share the tables being fetched`, async () => {
  const { parser, fetched } = slowParser();

  const [first, second] = (await Promise.all([
    parser.getDocs(`first.rpgle`, lines, { ignoreCache: true }),
    parser.getDocs(`second.rpgle`, lines, { ignoreCache: true }),
  ])).map(assertCache);

  for (const cache of [first, second]) {
    expect(cache.files.map(file => file.name)).toEqual([`EMPLOYEE`, `DEPARTMENT`]);
    for (const file of cache.files) {
      expect(file.subItems.length).toBeGreaterThan(0);
      expect(file.subItems[0].subItems.length).toBeGreaterThan(0);
    }
  }

  // Each table is fetched once
  expect(fetched).toEqual([`EMPLOYEE`, `DEPARTMENT`]);
});

test(`a failed table fetch is cached without fields`, async () => {
  const fetched: string[] = [];
  const parser = new Parser();
  parser.setTableFetch(async (table: string) => {
    fetched.push(table);
    throw new Error(`not found`);
  });

  const first = assertCache(await parser.getDocs(`first.rpgle`, lines, { ignoreCache: true }));
  const second = assertCache(await parser.getDocs(`second.rpgle`, lines, { ignoreCache: true }));

  expect(first.files.every(file => file.subItems.length === 0)).toBe(true);
  expect(second.files.every(file => file.subItems.length === 0)).toBe(true);
  expect(fetched).toEqual([`EMPLOYEE`, `DEPARTMENT`]);
});
