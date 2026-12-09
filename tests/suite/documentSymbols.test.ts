import { expect, test } from 'vitest';
import Parser from '../../language/ile/parser';
import { getDocumentSymbols, DocumentSymbolOptions } from '../../extension/server/src/providers/documentSymbols';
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

async function outline(lines: string[], options?: DocumentSymbolOptions): Promise<DocumentSymbol[]> {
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
  return getDocumentSymbols(document, cache, options);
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

test(`outline: procedures list ELSEIF and ELSE blocks`, async () => {
  const symbols = await outline([
    `**free`,
    `dcl-proc example;`,
    `  dcl-s num int(10);`,
    `  dcl-s elsewhere int(10);`,
    `  if num = 1;`,
    `    elsewhere = 1;`,
    `  elseif num = 2;`,
    `    dsply 'else';`,
    `  else;`,
    `    exec sql select case when 1 = 1 then 1 else 2 end into :num from sysibm.sysdummy1;`,
    `  endif;`,
    `/if defined(TEST)`,
    `/elseif defined(PROD)`,
    `/else`,
    `/endif`,
    `end-proc;`,
  ]);

  const blocks = find(symbols, `example`).children!
    .filter(child => /^\/?(IF|ELSEIF|ELSE)\b/.test(child.name))
    .map(child => `${child.range.start.line}: ${child.name}`);

  expect(blocks).toEqual([
    `4: IF num = 1`,
    `6: ELSEIF num = 2`,
    `8: ELSE`,
    `11: /IF defined(TEST)`,
    `12: /ELSEIF defined(PROD)`,
    `13: /ELSE`,
  ]);
});

test(`outline: main body lists its code blocks, not those of procedures and subroutines`, async () => {
  const symbols = await outline([
    `**free`,
    `dcl-s num int(10);`,
    `if num = 0; // if in a comment`,
    `  exsr Sub;`,
    `else;`,
    `  dsply 'if in a string';`,
    `endif;`,
    `// dow commented`,
    `begsr Sub;`,
    `  if num = 1;`,
    `  endif;`,
    `endsr;`,
    `dcl-proc example;`,
    `  for num = 1 to 10;`,
    `  endfor;`,
    `end-proc;`,
    `dow num < 5;`,
    `enddo;`,
  ], { codeBlocks: `always` });

  const blocks = symbols
    .filter(symbol => /^(IF|ELSE|DOW|FOR)\b/.test(symbol.name))
    .map(symbol => `${symbol.range.start.line}: ${symbol.name}`);

  expect(blocks).toEqual([`2: IF num = 0`, `4: ELSE`, `16: DOW num < 5`]);
  expect(find(find(symbols, `example`).children, `FOR num = 1 to 10`)).toBeDefined();
});

test(`outline: main body code blocks in fixed format`, async () => {
  // Columns 1-5 and 81+ are comments: pad the code to column 80 before adding one
  const withComment = (code: string, comment: string) => code.padEnd(80) + comment;

  const symbols = await outline([
    `     C     A             IFEQ      B`,
    `     C*    A             IFEQ      C`,
    withComment(`ELSE C                   EVAL      A = B`, `if A is B`),
    `     C                   ELSE`,
    `     C                   ENDIF`,
    `     C                   SELECT`,
    `     C     A             WHENEQ    'X'`,
    `     C                   OTHER`,
    `     C                   ENDSL`,
    `      /free`,
    withComment(`DOW         a = b;`, `else do this; exsr NOTCALLED;`),
    `      /end-free`,
  ], { codeBlocks: `always` });

  expect(symbols.map(symbol => `${symbol.range.start.line}: ${symbol.name}`)).toEqual([`0: IFEQ B`, `3: ELSE`, `5: SELECT`, `6: WHENEQ 'X'`, `7: OTHER`]);
});

test(`outline: fixed-format comment columns do not hold subroutine calls`, async () => {
  const symbols = await outline([
    `     C     MAIN          BEGSR`,
    `      /free`,
    `        a = b;`.padEnd(80) + `exsr COMMENTED;`,
    `        exsr CALLED;`,
    `      /end-free`,
    `     C                   ENDSR`,
    `     C     CALLED        BEGSR`,
    `     C                   ENDSR`,
  ]);

  expect(find(symbols, `MAIN`).children?.map(child => child.name)).toEqual([`EXSR CALLED`]);
});

const codeBlockSource = [
  `**free`,
  `dcl-s num int(10);`,
  `if num = 0;`,
  `elseif num = 1;`,
  `else;`,
  `endif;`,
  `dcl-proc example;`,
  `  if num = 0;`,
  `  elseif num = 1;`,
  `  else;`,
  `  endif;`,
  `  for num = 1 to 10;`,
  `  endfor;`,
  `  dow num < 5;`,
  `  enddo;`,
  `  dou num > 5;`,
  `  enddo;`,
  `  select;`,
  `    when num = 1;`,
  `      num = other;`,
  `    other;`,
  `  endsl;`,
  `  select num;`,
  `    when-is 1;`,
  `    when-in %list(2 : 3);`,
  `  endsl;`,
  `  exec sql set :num = case when :num = 1 then 2 else 3 end;`,
  `  monitor;`,
  `  on-excp 'CPF1234' : 'CPF5678';`,
  `  on-error 1211 : *file;`,
  `  on-error;`,
  `  endmon;`,
  `on-exit isAbnormal;`,
  `end-proc;`,
];

const procedureBlocks = [`IF num = 0`, `ELSEIF num = 1`, `ELSE`, `FOR num = 1 to 10`, `DOW num < 5`, `DOU num > 5`, `SELECT`, `WHEN num = 1`, `OTHER`,
  `SELECT num`, `WHEN-IS 1`, `WHEN-IN %list(2 : 3)`,
  `MONITOR`, `ON-EXCP 'CPF1234' : 'CPF5678'`, `ON-ERROR 1211 : *file`, `ON-ERROR`, `ON-EXIT isAbnormal`,
];

test(`outline: code blocks are off`, async () => {
  const symbols = await outline(codeBlockSource, { codeBlocks: `off` });

  expect(symbols.map(symbol => symbol.name)).toEqual([`example`, `num`]);
  expect(find(symbols, `example`).children).toEqual([]);
});

test(`outline: code blocks of subprocedures only (default)`, async () => {
  const symbols = await outline(codeBlockSource);

  expect(symbols.map(symbol => symbol.name)).toEqual([`example`, `num`]);
  expect(find(symbols, `example`).children!.map(child => child.name)).toEqual(procedureBlocks);
});

test(`outline: code blocks of subprocedures and main body`, async () => {
  const symbols = await outline(codeBlockSource, { codeBlocks: `always` });

  expect(symbols.map(symbol => symbol.name)).toEqual([`example`, `num`, `IF num = 0`, `ELSEIF num = 1`, `ELSE`]);
  expect(find(symbols, `example`).children!.map(child => child.name)).toEqual(procedureBlocks);
});
