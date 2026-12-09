
import {
	TextDocuments,
	Position,
	Range,
	_Connection
} from 'vscode-languageserver/node';

import {
	TextDocument
} from 'vscode-languageserver-textdocument';
import Parser from '../../../../language/ile/parser';
import { OpmParser } from '../../../../language/opm/parser';
import Declaration from '../../../../language/models/declaration';
import { ParserFactory, IParser } from '../../../../language/parserFactory';

type Keywords = { [key: string]: string | boolean };

// Create a simple text document manager.
export const documents: TextDocuments<TextDocument> = new TextDocuments(TextDocument);

export function findFile(fileString: string, scheme = ``) {
	return documents.keys().find(fileUri => fileUri.includes(fileString) && fileUri.startsWith(`${scheme}:`));
}

// Parser instances reused across requests so logging and caches show the real flow.
export const parser = new Parser();
export const opmParser = new OpmParser();

/**
 * Get appropriate parser based on file extension
 * @param uri File URI
 * @returns Parser instance (OPM or ILE)
 */
export function getParser(uri: string): IParser {
	return ParserFactory.isOpmFile(uri) ? opmParser : parser;
}

/** Requests waiting for the pending parse of a document, by URI. A URI is listed while a parse of it is pending. */
const pendingParses: { [uri: string]: (() => void)[] | undefined } = {};

/** Marks the document as changed: its parsed cache is out of date until {@link markParseDone}. */
export function markParsePending(uri: string) {
	if (!pendingParses[uri]) {
		pendingParses[uri] = [];
	}
}

/** Marks the parsed cache of the document as up to date and releases the requests waiting for it. */
export function markParseDone(uri: string) {
	const waiting = pendingParses[uri];
	delete pendingParses[uri];
	waiting?.forEach(release => release());
}

/**
 * Resolves once the parsed cache of the document matches its latest content,
 * or after `timeout` milliseconds, whichever comes first.
 */
export function waitForParse(uri: string, timeout = 30000): Promise<void> {
	const waiting = pendingParses[uri];
	if (!waiting) return Promise.resolve();

	return new Promise(resolve => {
		const timer = setTimeout(resolve, timeout);
		waiting.push(() => {
			clearTimeout(timer);
			resolve();
		});
	});
}

const wordMatch = /[\w\#\$@]/;

export function getWordRangeAtPosition(document: TextDocument, position: Position): string | undefined {
	const lines = document.getText().split(`\n`); // Safe to assume \n because \r is then at end of lines
	const line = Math.min(lines.length - 1, Math.max(0, position.line));
	const lineText = lines[line];
	const character = Math.min(lineText.length - 1, Math.max(0, position.character));

	let startChar = character;
	while (startChar > 0 && wordMatch.test(lineText.charAt(startChar - 1))) {
		startChar -= 1;
	}

	let endChar = character;
	while (endChar < lineText.length && wordMatch.test(lineText.charAt(endChar + 1))) {
		endChar += 1;
	}

	if (startChar === endChar)
		return undefined;
	else
		return document.getText(Range.create(line, Math.max(0, startChar), line, endChar + 1)).replace(/(\r\n|\n|\r)/gm, "");
}

const filteredKeywords = ['QUALIFIED', 'EXPORT']; // TODO: Any other filtered keywords?

export function prettyKeywords(keywords: Keywords, filter: boolean = false): string {
	return Object.keys(keywords).map(key => {
		if ((!filter || !filteredKeywords.includes(key)) && keywords[key]) {
			if (typeof keywords[key] === `boolean`) {
				return key.toLowerCase();
			}

			return `${key.toLowerCase()}(${keywords[key]})`;
		} else {
			return undefined;
		}
	}).filter(k => k).join(` `);
}

export function getReturnValue(symbol: Declaration): string {
	let returnValue = `void`

	let returnKeywords: Keywords = {
		...symbol.keyword,
	};
	delete returnKeywords[`EXTPROC`];

	if (Object.keys(returnKeywords).length > 0) returnValue = prettyKeywords(returnKeywords);
	return returnValue;
}