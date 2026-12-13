import { expect, test } from 'vitest';
import setupParser from '../parserSetup';
import Cache from '../../language/models/cache';
import { describeType } from '../../language/models/typeDescription';
import { getParameterType, getTypeDetails } from '../../extension/server/src/providers/hover';
import { assertCache, assertFound } from '../utils';

const parser = setupParser();
const uri = `source.rpgle`;

async function parse(lines: string[]) {
  return assertCache(await parser.getDocs(uri, lines.join(`\n`), { withIncludes: true, ignoreCache: true }));
}

function describe(cache: Cache, name: string, scope: Cache = cache) {
  const def = assertFound(scope.find(name), name);
  return describeType(def, lookup => scope.find(lookup) || cache.find(lookup), cache.files);
}

const names = (defs: { name: string }[]) => defs.map(def => def.name);

test(`typeDescription: follows LIKE chains and length adjustments`, async () => {
  const cache = await parse([
    `**free`,
    `dcl-s base char(10);`,
    `dcl-s longer like(base : +5);`,
    `dcl-s copy like(longer);`,
    `dcl-s amount packed(7:2);`,
    `dcl-s bigger like(amount: +2);`,
    `dcl-s plain int(10);`,
  ]);

  const copy = describe(cache, `copy`);
  expect(copy.type).toBe(`char(15)`);
  expect(names(copy.via)).toEqual([`longer`, `base`]);

  expect(describe(cache, `bigger`).type).toBe(`packed(9:2)`);

  // Without LIKE there is nothing to follow
  const plain = describe(cache, `plain`);
  expect(plain.type).toBe(`int(10)`);
  expect(plain.via).toEqual([]);
});

test(`typeDescription: fixed-format LIKE`, async () => {
  const cache = await parse([
    `     D fixP            S              7P 2`,
    `     D fixLike         S                   LIKE(fixP:+1)`,
  ]);

  expect(describe(cache, `fixLike`).type).toBe(`packed(8:2)`);
});

test(`typeDescription: LIKE of subfields, procedures and structures`, async () => {
  const cache = await parse([
    `**free`,
    `dcl-ds info qualified;`,
    `  code varchar(30);`,
    `end-ds;`,
    `dcl-pr getName varchar(50) extproc('GETNAME');`,
    `end-pr;`,
    `dcl-s fromSubfield like(info.code);`,
    `dcl-s fromProcedure like(getName);`,
    `dcl-s fromStructure like(info);`,
  ]);

  expect(describe(cache, `fromSubfield`).type).toBe(`varchar(30)`);
  expect(describe(cache, `fromProcedure`).type).toBe(`varchar(50)`);

  // LIKE of a structure is a character field: no data type to show, but the structure is followed
  const fromStructure = describe(cache, `fromStructure`);
  expect(fromStructure.type).toBeUndefined();
  expect(names(fromStructure.via)).toEqual([`info`]);
});

test(`typeDescription: circular LIKE stops`, async () => {
  const cache = await parse([
    `**free`,
    `dcl-s a like(b);`,
    `dcl-s b like(a);`,
  ]);

  expect(describe(cache, `a`).type).toBeUndefined();
});

test(`typeDescription: LIKEDS structure and local scopes`, async () => {
  const cache = await parse([
    `**free`,
    `dcl-ds person_t qualified template;`,
    `  name char(20);`,
    `end-ds;`,
    `dcl-s global char(5);`,
    `dcl-proc example;`,
    `  dcl-s local like(global);`,
    `  dcl-ds me likeds(person_t);`,
    `end-proc;`,
  ]);

  const scope = assertFound(cache.find(`example`), `example`).scope!;
  expect(describe(cache, `local`, scope).type).toBe(`char(5)`);
  expect(describe(cache, `me`, scope).structure?.name).toBe(`person_t`);
});

test(`typeDescription: fields and LIKEREC of files`, async () => {
  const cache = await parse([
    `**free`,
    `dcl-f employee disk usage(*input);`,
    `dcl-s dept like(workdept);`,
    `dcl-ds rec likerec(employee : *all);`,
  ]);

  const field = describe(cache, `empno`);
  expect(field.type).toBe(`char(6)`);
  expect(field.file?.name).toBe(`employee`);
  expect(field.recordFormat?.name).toBe(`EMPLOYEE`);

  const dept = describe(cache, `dept`);
  expect(dept.type).toBeDefined();
  expect(names(dept.via)).toEqual([`WORKDEPT`]);
  expect(dept.file?.name).toBe(`employee`);

  const rec = describe(cache, `rec`);
  expect(rec.file?.name).toBe(`employee`);
  expect(rec.recordFormat?.name).toBe(`EMPLOYEE`);
});

test(`hover: type details for LIKE, LIKEDS, LIKEREC and file fields`, async () => {
  const cache = await parse([
    `**free`,
    `dcl-f employee disk usage(*input);`,
    `dcl-ds person_t qualified template;`,
    `  name char(20);`,
    `  age int(10);`,
    `end-ds;`,
    `dcl-s base char(10);`,
    `dcl-s copy like(base: +1);`,
    `dcl-ds me likeds(person_t);`,
    `dcl-ds rec likerec(employee);`,
    `dcl-pr setName extproc('SETNAME');`,
    `  value like(base) const;`,
    `end-pr;`,
  ]);

  const details = (name: string) => getTypeDetails(cache, assertFound(cache.find(name), name), uri);

  expect(details(`base`)).toEqual([]);
  expect(details(`copy`)).toEqual([`*Type:* \`char(11)\` (from \`base\`)`]);
  expect(details(`me`)).toEqual([`*Based on:* \`person_t\` (2 subfields)`]);
  expect(details(`rec`)).toEqual([`*File:* \`employee\`, record format \`EMPLOYEE\``]);
  expect(details(`empno`)).toEqual([`*File:* \`employee\`, record format \`EMPLOYEE\``]);

  const setName = assertFound(cache.find(`setName`), `setName`);
  expect(getParameterType(cache, setName.subItems[0], uri)).toBe(`like(base) const → char(10)`);
});
