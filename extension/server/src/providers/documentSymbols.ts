import { DocumentSymbol, DocumentSymbolParams, Range, SymbolKind } from 'vscode-languageserver';
import { TextDocument } from 'vscode-languageserver-textdocument';
import { documents, prettyKeywords, getParser, waitForParse } from '.';
import Cache from '../../../../language/models/cache';
import Declaration from '../../../../language/models/declaration';
import { createSqlBlockChecker } from '../../../../language/utils/sqlDetection';
import { describeType } from '../../../../language/models/typeDescription';

/**
 * Which code blocks (IF, DOW, ...) the Outline lists: none, those of subprocedures,
 * or those of subprocedures and of the main body.
 */
export type OutlineCodeBlocks = `off` | `procedures` | `always`;

const DEFAULT_CODE_BLOCKS: OutlineCodeBlocks = `procedures`;

/** The `vscode-rpgle.outlineCodeBlocks` setting */
let outlineCodeBlocks: OutlineCodeBlocks = DEFAULT_CODE_BLOCKS;

export function setOutlineCodeBlocks(value: unknown) {
	outlineCodeBlocks = value === `off` || value === `procedures` || value === `always` ? value : DEFAULT_CODE_BLOCKS;
}

export default async function documentSymbolProvider(handler: DocumentSymbolParams): Promise<DocumentSymbol[]> {
	const document = documents.get(handler.textDocument.uri);
	if (!document) return [];

	// The Outline is not asked again when the parse of an edit completes, so wait for it
	// rather than answering with the symbols of the previous content.
	await waitForParse(document.uri);

	const parser = getParser(document.uri);
	const doc = await parser.getDocs(document.uri, document.getText());
	return doc ? getDocumentSymbols(document, doc, { codeBlocks: outlineCodeBlocks }) : [];
}

export interface DocumentSymbolOptions {
	/** Which code blocks to list. Defaults to `procedures`. */
	codeBlocks?: OutlineCodeBlocks;
}

/**
 * Builds the Outline symbols of `document` from its parsed `doc`.
 */
export function getDocumentSymbols(document: Pick<TextDocument, `uri` | `getText` | `offsetAt`>, doc: Cache, options: DocumentSymbolOptions = {}): DocumentSymbol[] {
	const codeBlocks = options.codeBlocks ?? DEFAULT_CODE_BLOCKS;
	const currentPath = document.uri;

	const validRange = (def: Declaration) => {
		return def.range.start !== null && def.range.start >= 0 && def.range.end !== null;
	}

	/**
	 * The keywords of a definition, with the data type it resolves to when defined with LIKE
	 * (e.g. `like(amount_t) → packed(9:2)`). LIKE names are resolved in `scope`, then globally.
	 */
	const detailOf = (def: Declaration, scope: Cache): string => {
		const keywords = prettyKeywords(def.keyword);
		if (!def.keyword[`LIKE`]) return keywords;

		const description = describeType(def, name => scope.find(name) || (scope !== doc ? doc.find(name) : undefined));
		return description.via.length > 0 && description.type ? `${keywords} → ${description.type}` : keywords;
	};

	/**
	 * Creates the symbol of a structure (or a field/parameter) with its subfields as children.
	 * Subfields declared in another file (e.g. from a LIKEDS template in a copybook)
	 * have no line in this document, so they are anchored to `anchorLine`, the line of the
	 * declaration that brought them in.
	 */
	const expandStruct = (def: Declaration, scope: Cache, anchorLine?: number): DocumentSymbol => {
		const external = anchorLine !== undefined && def.position.path !== currentPath;
		const start = external ? anchorLine : (def.range.start || def.position.range.line);
		const end = external ? anchorLine : (def.range.end || def.position.range.line);
		const children = def.subItems ? def.subItems.filter(subitem => subitem.position) : [];

		const parent = DocumentSymbol.create(
			def.name,
			detailOf(def, scope),
			children.length > 0 ? SymbolKind.Struct : SymbolKind.Property,
			Range.create(start, 0, end, 0),
			Range.create(start, 0, start, 0),
		);

		if (children.length > 0) {
			parent.children = children.map(subitem => expandStruct(subitem, scope, start));
		}

		return parent;
	}

	const text = document.getText();
	const textLines = text.split('\n');
	const fullyFree = /^\*\*free/i.test(textLines[0] || ``);

	// Scans the text once, and only when needed, to tell whether a position is inside an SQL block
	let sqlBlockChecker: ((offset: number) => boolean) | undefined;
	const isInSql = (line: number, character: number) => {
		if (!sqlBlockChecker) {
			sqlBlockChecker = createSqlBlockChecker(text);
		}
		return sqlBlockChecker(document.offsetAt({ line, character }));
	};

	/**
	 * The code area of a line. Outside `**free` sources, columns 1-5 (sequence/change marks) and
	 * 81+ (comments) are not code: they are dropped, keeping the positions of the other columns.
	 */
	const codeOf = (line: string): string => {
		return fullyFree ? line : ` `.repeat(Math.min(line.length, 5)) + line.substring(5, 80);
	};

	// Helper functions for detecting code blocks
	const isCommentLine = (line: string): boolean => {
		const trimmed = line.trim();
		return trimmed.startsWith('//') || trimmed.startsWith('*');
	};

	const isInString = (line: string, position: number): boolean => {
		let inString = false;
		for (let i = 0; i < position; i++) {
			if (line[i] === "'") {
				inString = !inString;
			}
		}
		return inString;
	};

	/** Whether `position` follows a `//` comment that is not inside a string */
	const isInLineComment = (line: string, position: number): boolean => {
		let commentAt = line.indexOf(`//`);
		while (commentAt >= 0 && commentAt < position && isInString(line, commentAt)) {
			commentAt = line.indexOf(`//`, commentAt + 2);
		}
		return commentAt >= 0 && commentAt < position;
	};

	const getCodeBlockSymbols = (startLine: number, endLine: number): DocumentSymbol[] => {
		const blockSymbols: DocumentSymbol[] = [];
		const blockPatterns = [
			// Directives first, so /IF, /ELSEIF and /ELSE are not taken for the IF, ELSEIF and ELSE opcodes
			{ pattern: /\/(if)\b/gi, kind: SymbolKind.Null },
			{ pattern: /\/(elseif)\b/gi, kind: SymbolKind.Null },
			{ pattern: /\/(else)\b/gi, kind: SymbolKind.Null },
			{ pattern: /\b(elseif)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(else)\b/gi, kind: SymbolKind.Null },
			// ON-ERROR with its optional status codes, ON-EXCP with its message IDs, ON-EXIT with its optional indicator
			{ pattern: /\b(on-error|on-excp|on-exit)\b\s*(.*?)\s*(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(when-is|when-in)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(when|wheneq|whenne|whengt|whenlt|whenge|whenle)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
			// OTHER is a valid variable name: only the whole statement (free) or the opcode (fixed) is the block
			{ pattern: /(?<=^\s*|^.{5}[cC]\s+)(other)\s*(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(if|ifeq|ifne|ifgt|iflt|ifge|ifle)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(dow|doweq|downe|dowgt|dowlt|dowge|dowle)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(dou|doueq|doune|dougt|doult|douge|doule)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(do)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(for|for-each)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
			// SELECT with its optional operand (SELECT x; WHEN-IS ...)
			{ pattern: /\b(select)\b\s*(.*?)\s*(?:;|$)/gi, kind: SymbolKind.Null },
			{ pattern: /\b(monitor)\b/gi, kind: SymbolKind.Null },
			{ pattern: /\b(casxx|caseq|casne|casgt|caslt|casge|casle)\s+(.+?)(?:;|$)/gi, kind: SymbolKind.Null },
		];

		for (let lineNum = startLine; lineNum <= endLine && lineNum < textLines.length; lineNum++) {
			const line = codeOf(textLines[lineNum]);

			if (isCommentLine(line)) continue;
			if (!fullyFree && line.length > 6 && [`*`, `+`].includes(line[6])) {
				// Fixed-format comment or SQL continuation
				continue;
			}

			for (const { pattern, kind } of blockPatterns) {
				pattern.lastIndex = 0;
				const match = pattern.exec(line);

				if (match) {
					if (isInString(line, match.index) || isInLineComment(line, match.index)) continue;

					const keyword = match[1].toLowerCase();
					// Check if this is a directive (starts with /)
					const isDirective = match[0].startsWith('/');

					// Skip SELECT, FOR (e.g. DECLARE ... CURSOR FOR, FOR UPDATE), WHEN and ELSE (CASE WHEN ... ELSE) if they are inside an SQL block
					if ([`select`, `for`, `when`, `else`, `elseif`].includes(keyword) && !isDirective && isInSql(lineNum, match.index)) {
						continue;
					}

					const name = match[2] || '';

					// Build display name
					let displayName = isDirective ? `/${keyword.toUpperCase()}` : keyword.toUpperCase();

					if (name) {
						displayName += ` ${name}`;
					} else if (isDirective) {
						// For directives, extract condition from the full line
						const matchEnd = match.index + match[0].length;
						const restOfLine = line.substring(matchEnd).trim();
						if (restOfLine) {
							displayName += ` ${restOfLine}`;
						}
					} else if (match[0].length > keyword.length) {
						const condition = match[0].substring(keyword.length).trim();
						if (condition && condition !== ';') {
							displayName += ` ${condition.replace(/;$/, '')}`;
						}
					}

					blockSymbols.push(DocumentSymbol.create(
						displayName,
						undefined,
						kind,
						Range.create(lineNum, 0, lineNum, line.length),
						Range.create(lineNum, 0, lineNum, line.length)
					));

					break;
				}
			}
		}

		return blockSymbols;
	};

	/**
	 * Returns the subroutine calls (EXSR, and CASxx in fixed format) between `startLine` and `endLine`.
	 */
	const getSubroutineCallSymbols = (startLine: number, endLine: number): DocumentSymbol[] => {
		const calls: DocumentSymbol[] = [];

		for (let lineNum = startLine; lineNum <= endLine && lineNum < textLines.length; lineNum++) {
			const line = codeOf(textLines[lineNum]);
			const found: { opcode: string, target: string }[] = [];

			if (!fullyFree && line.length > 6 && [`*`, `/`, `+`].includes(line[6])) {
				// Fixed-format comment, directive or SQL continuation
				continue;
			}

			if (!fullyFree && /^.{5}[cC]/.test(line)) {
				// Fixed-format C spec: opcode in 26-35, factor 2 in 36-49, result field in 50-63
				const opcode = line.substring(25, 35).trim().toUpperCase().replace(/\(.*\)$/, ``);
				if (opcode === `EXSR`) {
					found.push({ opcode, target: line.substring(35, 49).trim() });
				} else if (/^CAS(EQ|NE|GT|LT|GE|LE)?$/.test(opcode)) {
					found.push({ opcode, target: line.substring(49, 63).trim() });
				}
			} else {
				const exsr = /(?:^|[\s;])(exsr)\s+([\w#$@]+)\s*;/gi;
				let match: RegExpExecArray | null;
				while ((match = exsr.exec(line)) !== null) {
					const opcodeAt = match.index + match[0].indexOf(match[1]);
					const commentAt = line.indexOf(`//`);
					if ((commentAt >= 0 && commentAt < opcodeAt) || isInString(line, opcodeAt)) break;

					found.push({ opcode: `EXSR`, target: match[2] });
				}
			}

			found
				.filter(call => call.target.length > 0)
				.forEach(call => calls.push(DocumentSymbol.create(
					`${call.opcode} ${call.target}`,
					undefined,
					SymbolKind.Event,
					Range.create(lineNum, 0, lineNum, line.length),
					Range.create(lineNum, 0, lineNum, line.length)
				)));
		}

		return calls;
	};

	/**
	 * @param {Cache} scope
	 * @returns {vscode.DocumentSymbol[]}
	 */
	const getScopeVars = (scope: Cache) => {
		const currentScopeDefs: DocumentSymbol[] = [];

		scope.procedures
			.filter(proc => proc.position && proc.position.path === currentPath && validRange(proc))
			.forEach(proc => {
				const procDef = DocumentSymbol.create(
					proc.name,
					prettyKeywords(proc.keyword),
					proc.prototype ? SymbolKind.Interface : SymbolKind.Function,
					Range.create(proc.range.start!, 0, proc.range.end!, 0),
					Range.create(proc.range.start!, 0, proc.range.start!, 0),
				);

				// Parameters of procedures and prototypes.
				// Those defined with LIKEDS/LIKEREC can be expanded like any other structure.
				procDef.children = proc.subItems
					.filter(subitem => subitem.position && subitem.position.path === currentPath)
					.map(subitem => expandStruct(subitem, proc.scope || doc, proc.range.start!));

				if (proc.scope) {
					procDef.children.push(...getScopeVars(proc.scope));

					// Add code block symbols (IF, DOW, FOR, etc.) as children
					if (codeBlocks !== `off`) {
						procDef.children.push(...getCodeBlockSymbols(proc.range.start!, proc.range.end!));
					}
				}

				currentScopeDefs.push(procDef);
			});

		currentScopeDefs.push(
			...scope.subroutines
				.filter(sub => sub.position && sub.position.path === currentPath && validRange(sub))
				.map(def => {
					const subroutine = DocumentSymbol.create(
						def.name,
						prettyKeywords(def.keyword),
						SymbolKind.Function,
						Range.create(def.range.start!, 0, def.range.end!, 0),
						Range.create(def.range.start!, 0, def.range.end!, 0),
					);

					// The subroutines called by this subroutine
					const calls = getSubroutineCallSymbols(def.range.start!, def.range.end!);
					if (calls.length > 0) {
						subroutine.children = calls;
					}

					return subroutine;
				}),

			...scope.variables
				.filter(variable => variable.position && variable.position.path === currentPath)
				.map(def => DocumentSymbol.create(
					def.name,
					detailOf(def, scope),
					SymbolKind.Variable,
					Range.create(def.range.start!, 0, def.range.end!, 0),
					Range.create(def.range.start!, 0, def.range.end!, 0)
				)),

			// SQL cursors (EXEC SQL DECLARE ... CURSOR)
			...scope.cursors
				.filter(cursor => cursor.position && cursor.position.path === currentPath && validRange(cursor))
				.map(def => DocumentSymbol.create(
					def.name,
					`cursor`,
					SymbolKind.Operator,
					Range.create(def.range.start!, 0, def.range.end!, 0),
					Range.create(def.position.range.line, 0, def.position.range.line, 0)
				))
		);

		scope.constants
			.filter(constant => constant.position && constant.position.path === currentPath)
			.forEach(def => {
				const isEnum = def.subItems && def.subItems.length > 0;
				const constantDef = DocumentSymbol.create(
					def.name,
					prettyKeywords(def.keyword),
					isEnum ? SymbolKind.Enum : SymbolKind.Constant,
					Range.create(def.range.start!, 0, def.range.end!, 0),
					Range.create(def.range.start!, 0, def.range.end!, 0)
				);

				if (isEnum) {
					constantDef.children = def.subItems
						.filter(subitem => subitem.position && subitem.position.path === currentPath)
						.map(subitem => DocumentSymbol.create(
							subitem.name,
							prettyKeywords(subitem.keyword),
							SymbolKind.EnumMember,
							Range.create(subitem.range.start!, 0, subitem.range.start!, 0),
							Range.create(subitem.range.end!, 0, subitem.range.end!, 0)
						));
				}

				currentScopeDefs.push(constantDef);
			})

		scope.files
			.filter(struct => struct.position && struct.position.path === currentPath)
			.forEach(file => {
				const start = file.range.start || file.position.range.line;
				const end = file.range.end || file.position.range.line;
				const fileDef = DocumentSymbol.create(
					file.name,
					prettyKeywords(file.keyword),
					SymbolKind.File,
					Range.create(start, 0, end, 0),
					Range.create(start, 0, end, 0)
				);

				fileDef.children = [];

				file.subItems
					.filter(recordFormat => recordFormat.position && recordFormat.position.path === currentPath)
					.forEach(recordFormat => {
						const recordFormatDef = DocumentSymbol.create(
							recordFormat.name,
							prettyKeywords(recordFormat.keyword),
							SymbolKind.Struct,
							Range.create(recordFormat.position.range.line, 0, recordFormat.position.range.line, 0),
							Range.create(recordFormat.position.range.line, 0, recordFormat.position.range.line, 0)
						);

						recordFormatDef.children = recordFormat.subItems
							.filter(subitem => subitem.position && subitem.position.path === currentPath)
							.map(subitem => DocumentSymbol.create(
								subitem.name,
								prettyKeywords(subitem.keyword),
								SymbolKind.Property,
								Range.create(subitem.position.range.line, 0, subitem.position.range.line, 0),
								Range.create(subitem.position.range.line, 0, subitem.position.range.line, 0)
							));

						if (fileDef.children) {
							fileDef.children.push(recordFormatDef);
						}
					});

				currentScopeDefs.push(fileDef);
			});

		scope.structs
			.filter(struct => struct.position && struct.position.path === currentPath && validRange(struct))
			.forEach(struct => {
				currentScopeDefs.push(expandStruct(struct, scope));
			});

		scope.inputs
			.filter(input => input.position && input.position.path === currentPath && validRange(input))
			.forEach(input => {
				// VS Code has no "record format" kind: Struct matches F-spec record formats.
				const inputDetail = input.keyword.type === `external` ? `external format`
					: input.keyword.type === `program` ? `program described`
					: prettyKeywords(input.keyword);
				const inputSymbol = DocumentSymbol.create(
					input.name,
					inputDetail,
					SymbolKind.Struct,
					Range.create(input.range.start!, 0, input.range.end!, 0),
					Range.create(input.range.start!, 0, input.range.end!, 0)
				);

				inputSymbol.children = input.subItems
					.filter(subitem => subitem.position && subitem.position.path === currentPath && validRange(subitem))
					.map(subitem => DocumentSymbol.create(
						subitem.name,
						prettyKeywords(subitem.keyword),
						SymbolKind.Property,
						Range.create(subitem.range.start!, 0, subitem.range.end!, 0),
						Range.create(subitem.range.start!, 0, subitem.range.end!, 0)
					));

				currentScopeDefs.push(inputSymbol);
			});

		return currentScopeDefs;
	};

	/**
	 * Returns the code blocks of the main body: the lines outside procedures and subroutines,
	 * which list their own content.
	 */
	const getMainBodyBlockSymbols = (): DocumentSymbol[] => {
		const owned = [...doc.procedures, ...doc.subroutines]
			.filter(def => def.position && def.position.path === currentPath && validRange(def))
			.map(def => ({ start: def.range.start!, end: def.range.end! }))
			.sort((a, b) => a.start - b.start);

		const blocks: DocumentSymbol[] = [];
		let line = 0;
		for (const range of owned) {
			if (range.start > line) {
				blocks.push(...getCodeBlockSymbols(line, range.start - 1));
			}
			line = Math.max(line, range.end + 1);
		}
		blocks.push(...getCodeBlockSymbols(line, textLines.length - 1));

		return blocks;
	};

	return codeBlocks === `always` ? [...getScopeVars(doc), ...getMainBodyBlockSymbols()] : getScopeVars(doc);
}
