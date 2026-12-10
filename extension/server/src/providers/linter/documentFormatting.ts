
import { DocumentFormattingParams, ProgressToken, Range, TextEdit, WorkDoneProgress } from 'vscode-languageserver';
import { calculateOffset, getActions, getLintOptions } from '.';
import { documents, parser } from '..';
import Linter, { getIndentEdits } from '../../../../../language/ile/linter';
import { isFullyFreeSource } from '../../../../../language/ile/mixedSource';
import { ParserFactory } from '../../../../../language/parserFactory';

/** An edit that keeps every character after it in the same column (same length, on one line). */
function keepsColumns(edit: TextEdit) {
	return edit.range.start.line === edit.range.end.line
		&& edit.newText.length === edit.range.end.character - edit.range.start.character
		&& !edit.newText.includes(`\n`);
}

export default async function documentFormattingProvider(params: DocumentFormattingParams): Promise<TextEdit[] | undefined> {
	const uri = params.textDocument.uri;
	const document = documents.get(uri);

	if (document) {
		const isFree = isFullyFreeSource(document.getText(Range.create(0, 0, 0, 6)));
		// Other ILE sources may mix fixed and free format: only their free-form code is formatted.
		// OPM sources (RPG III) have no free-form code and use different fixed-format columns.
		const isMixed = !isFree && !ParserFactory.isOpmFile(uri);

		if (isFree || isMixed) {
			let options = (await getLintOptions(document.uri));
			let docs = await parser.getDocs(document.uri);

			// If no lint config is provided, then set a default for indent
			if (Object.keys(options).length === 0) {
				options.indent = params.options.tabSize;
			}

			if (docs) {
				// Need to fetch the docs again incase comments were added
				// as part of RequiresProcedureDescription
				docs = await parser.getDocs(document.uri, document.getText(), {
					ignoreCache: true,
					withIncludes: true
				});

				// Next up, let's fix all the other things!
				const { errors } = Linter.getErrors({
					uri: document.uri,
					content: document.getText(),
					mixedSource: isMixed
				}, options, docs);


				const actions = getActions(
					document,
					errors.filter(error => error.type !== `RequiresProcedureDescription`)
				);

				let linesChanged: number[] = [];
				let skippedChanges: number = 0;

				let fixes: TextEdit[] = [];

				actions
					.filter(action => action.edit)
					.forEach(action => {
						if (action.edit && action.edit.changes) {
							const uris = action.edit.changes;
							const suggestedEdits = uris[document.uri];

							// In a mixed source, an edit that changes the length of a line could move code
							// past column 80 (or move fixed-format columns), so only column-preserving edits are applied.
							if (isMixed && !suggestedEdits.every(keepsColumns)) {
								skippedChanges += 1;
								return;
							}

							const editedLineBefore = suggestedEdits[0] ? linesChanged.includes(suggestedEdits[0].range.start.line) : false;
							if (!editedLineBefore) {
								suggestedEdits.forEach(edit => {
									const changedLine = edit.range.start.line;
									fixes.push(edit);

									if (!linesChanged.includes(changedLine)) {
										linesChanged.push(changedLine);
									}
								});
							} else {
								skippedChanges += 1;
							}
						}
					});


				// First we do all the indentation fixes.
				const { indentErrors, indentBase } = Linter.getErrors({
					uri: document.uri,
					content: document.getText(),
					mixedSource: isMixed
				}, options, docs);

				const indentFixes = getIndentEdits(indentErrors, indentBase)
					.map(edit => TextEdit.replace(Range.create(edit.line, edit.start, edit.line, edit.end), edit.newText));

				return [...fixes, ...indentFixes];
			}
		}
	}
	return [];
}
