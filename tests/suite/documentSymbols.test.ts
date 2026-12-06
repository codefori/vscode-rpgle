import { expect, test } from 'vitest';
import Parser from '../../language/ile/parser';
import { getDocumentSymbols } from '../../extension/server/src/providers/documentSymbols';
import { assertCache } from '../utils';

type DocumentSymbol = ReturnType<typeof getDocumentSymbols>[number];

// LSP SymbolKind values (vscode-languageserver is only installed for the server)
const SymbolKind = { Property: 7, Struct: 23, Event: 24, Operator: 25 };

const uri = `source.rpgle`;

const includes: Record<string, string[]> = {
  templates: [
    `**free`,
    `dcl-ds error_t qualified template;`,
    `  bytesProv int(10);`,
    `  bytesAvail int(10);`,
    `end-ds;`,
  ],
};

async function outline(lines: string[]): Promise<DocumentSymbol[]> {
  const parser = new Parser();
  parser.setIncludeFileFetch(async (_base, name) => ({
    found: includes[name] !== undefined,
    uri: `${name}.rpgleinc`,
    content: includes[name]?.join(`\n`),
  }));

  const content = lines.join(`\n`);
  const cache = assertCache(await parser.getDocs(uri, content, { withIncludes: true }));
  const document = {
    uri,
    getText: () => content,
    offsetAt: ({ line, character }: { line: number, character: number }) =>
      lines.slice(0, line).reduce((offset, text) => offset + text.length + 1, 0) + character,
  };
  return getDocumentSymbols(document, cache);
}

function find(symbols: DocumentSymbol[] | undefined, name: string): DocumentSymbol {
  const symbol = symbols?.find(s => s.name.toUpperCase() === name.toUpperCase());
  expect(symbol, `symbol ${name}`).toBeDefined();
  return symbol!;
}

const childNames = (symbol: DocumentSymbol) => symbol.children?.map(child => child.name.toUpperCase());

test(`outline: LIKEDS parameter of a local template is expandable`, async () => {
  const symbols = await outline([
    `**free`,
    `dcl-ds person_t qualified template;`,
    `  name char(20);`,
    `  age int(10);`,
    `end-ds;`,
    `dcl-proc greet;`,
    `  dcl-pi *n;`,
    `    who likeds(person_t);`,
    `    times int(10) const;`,
    `  end-pi;`,
    `end-proc;`,
  ]);

  const greet = find(symbols, `greet`);
  const who = find(greet.children, `who`);
  expect(who.kind).toBe(SymbolKind.Struct);
  expect(childNames(who)).toEqual([`NAME`, `AGE`]);

  const times = find(greet.children, `times`);
  expect(times.kind).toBe(SymbolKind.Property);
  expect(times.children).toBeUndefined();
});

test(`outline: LIKEDS parameter of a copybook template anchors subfields to the parameter`, async () => {
  const symbols = await outline([
    `**free`,
    `/copy templates`,
    `dcl-proc check;`,
    `  dcl-pi *n;`,
    `    apiError likeds(error_t);`,
    `  end-pi;`,
    `end-proc;`,
  ]);

  const apiError = find(find(symbols, `check`).children, `apiError`);
  expect(apiError.kind).toBe(SymbolKind.Struct);
  expect(childNames(apiError)).toEqual([`BYTESPROV`, `BYTESAVAIL`]);
  for (const child of apiError.children!) {
    expect(child.range.start.line).toBe(4);
    expect(child.range.end.line).toBe(4);
  }
});

test(`outline: local LIKEDS structure of a copybook template shows its subfields`, async () => {
  const symbols = await outline([
    `**free`,
    `/copy templates`,
    `dcl-ds ec likeds(error_t);`,
  ]);

  const ec = find(symbols, `ec`);
  expect(ec.kind).toBe(SymbolKind.Struct);
  expect(childNames(ec)).toEqual([`BYTESPROV`, `BYTESAVAIL`]);
  expect(ec.children!.every(child => child.range.start.line === 2)).toBe(true);
});

test(`outline: prototype parameters are listed and LIKEDS ones are expandable`, async () => {
  const symbols = await outline([
    `**free`,
    `/copy templates`,
    `dcl-pr QUSRJOBI extpgm('QUSRJOBI');`,
    `  rcvVar char(1) options(*varsize);`,
    `  rcvLen int(10) const;`,
    `  apiError likeds(error_t);`,
    `end-pr;`,
  ]);

  const prototype = find(symbols, `QUSRJOBI`);
  expect(prototype.children?.map(child => child.name.toUpperCase())).toEqual([`RCVVAR`, `RCVLEN`, `APIERROR`]);
  expect(find(prototype.children, `rcvLen`).kind).toBe(SymbolKind.Property);

  const apiError = find(prototype.children, `apiError`);
  expect(apiError.kind).toBe(SymbolKind.Struct);
  expect(childNames(apiError)).toEqual([`BYTESPROV`, `BYTESAVAIL`]);
});

test(`parser: SQL cursors are collected with their scope`, async () => {
  const lines = [
    `**free`,
    `exec sql declare c1 cursor for select * from qsys2.systables;`,
    `exec sql declare scrollable insensitive scroll cursor with hold for`,
    `  select * from sysibm.sysdummy1;`,
    `exec sql declare global temporary table session.temp as (select * from sysibm.sysdummy1) with data;`,
    `exec sql declare dynamicCursor cursor for stmt;`,
    `exec sql open c1;`,
    `dcl-proc inside;`,
    `  exec sql declare local cursor for select * from sysibm.sysdummy1;`,
    `end-proc;`,
  ];

  const cache = assertCache(await new Parser().getDocs(uri, lines.join(`\n`), { ignoreCache: true }));

  expect(cache.cursors.map(cursor => cursor.name)).toEqual([`c1`, `scrollable`, `dynamicCursor`]);
  expect(cache.cursors[1].range).toEqual({ start: 2, end: 3 });
  expect(cache.cursors[1].position.range.line).toBe(2);

  const inside = cache.procedures.find(proc => proc.name === `inside`)!;
  expect(inside.scope!.cursors.map(cursor => cursor.name)).toEqual([`local`]);

  // Cursors are not RPG symbols
  expect(cache.find(`c1`)).toBeUndefined();
});

test(`parser: SQL cursors in fixed-format EXEC SQL`, async () => {
  const lines = [
    `     C/EXEC SQL`,
    `     C+ DECLARE CUSTCUR CURSOR FOR`,
    `     C+   SELECT * FROM QIWS.QCUSTCDT`,
    `     C/END-EXEC`,
  ];

  const cache = assertCache(await new Parser().getDocs(uri, lines.join(`\n`), { ignoreCache: true }));

  expect(cache.cursors.map(cursor => cursor.name)).toEqual([`CUSTCUR`]);
  expect(cache.cursors[0].position.range.line).toBe(1);
});

test(`outline: SQL cursors are listed in their scope`, async () => {
  const symbols = await outline([
    `**free`,
    `exec sql declare c1 cursor for`,
    `  select * from sysibm.sysdummy1;`,
    `dcl-proc inside;`,
    `  exec sql declare local cursor for select * from sysibm.sysdummy1;`,
    `end-proc;`,
  ]);

  const c1 = find(symbols, `c1`);
  expect(c1.kind).toBe(SymbolKind.Operator);
  expect(c1.detail).toBe(`cursor`);
  expect(c1.range.start.line).toBe(1);
  expect(c1.range.end.line).toBe(2);

  const inside = find(symbols, `inside`);
  expect(find(inside.children, `local`).kind).toBe(SymbolKind.Operator);
  // The FOR of the cursor declaration is SQL, not an RPG FOR loop
  expect(inside.children!.map(child => child.name)).toEqual([`local`]);
  expect(symbols.some(symbol => symbol.name === `local`)).toBe(false);
});

test(`outline: subroutines list the subroutines they call (free format)`, async () => {
  const symbols = await outline([
    `**free`,
    `exsr Proceso;`,
    `*inlr = *on;`,
    `begsr Proceso;`,
    `  exsr LeerDatos;`,
    `  if *in99;`,
    `    exsr Validar; // comentario`,
    `  endif;`,
    `  // exsr Comentada;`,
    `  dsply 'exsr EnTexto;';`,
    `  exsr Grabar;`,
    `endsr;`,
    `begsr LeerDatos;`,
    `endsr;`,
    `begsr Validar;`,
    `endsr;`,
    `begsr Grabar;`,
    `endsr;`,
    `dcl-proc inside;`,
    `  exsr local;`,
    `  begsr local;`,
    `    exsr helper;`,
    `  endsr;`,
    `  begsr helper;`,
    `  endsr;`,
    `end-proc;`,
  ]);

  const proceso = find(symbols, `Proceso`);
  expect(proceso.children?.map(child => child.name)).toEqual([`EXSR LeerDatos`, `EXSR Validar`, `EXSR Grabar`]);
  expect(proceso.children!.every(child => child.kind === SymbolKind.Event)).toBe(true);
  expect(proceso.children![1].range.start.line).toBe(6);

  // Subroutines without calls have no children
  expect(find(symbols, `LeerDatos`).children).toBeUndefined();

  const local = find(find(symbols, `inside`).children, `local`);
  expect(local.children?.map(child => child.name)).toEqual([`EXSR helper`]);
});

test(`outline: subroutines list the subroutines they call (fixed format)`, async () => {
  const symbols = await outline([
    `     C                   EXSR      MAIN`,
    `     C                   EVAL      *INLR = *ON`,
    `     C     MAIN          BEGSR`,
    `     C                   EXSR      INIT`,
    `     C*                  EXSR      COMMENTED`,
    `     C     CODE          CASEQ     'A'           ADDREC`,
    `     C                   CAS                     OTHER`,
    `     C                   ENDCS`,
    `      /free`,
    `        exsr FREECALL;`,
    `      /end-free`,
    `     C                   ENDSR`,
    `     C     INIT          BEGSR`,
    `     C                   ENDSR`,
  ]);

  expect(find(symbols, `MAIN`).children?.map(child => child.name)).toEqual([
    `EXSR INIT`,
    `CASEQ ADDREC`,
    `CAS OTHER`,
    `EXSR FREECALL`,
  ]);
});

test(`outline: LIKE definitions show the data type they resolve to`, async () => {
  const symbols = await outline([
    `**free`,
    `dcl-s base char(10);`,
    `dcl-s longer like(base : +2);`,
    `dcl-ds info qualified;`,
    `  code like(base);`,
    `end-ds;`,
    `dcl-proc example;`,
    `  dcl-pi *n;`,
    `    parm like(longer) const;`,
    `  end-pi;`,
    `  dcl-s local like(info.code);`,
    `end-proc;`,
  ]);

  expect(find(symbols, `base`).detail).toBe(`char(10)`);
  expect(find(symbols, `longer`).detail).toBe(`like(base:+2) → char(12)`);
  expect(find(find(symbols, `info`).children, `code`).detail).toBe(`like(base) → char(10)`);

  const example = find(symbols, `example`);
  expect(find(example.children, `parm`).detail).toBe(`like(longer) const → char(12)`);
  expect(find(example.children, `local`).detail).toBe(`like(info.code) → char(10)`);
});
