/* --------------------------------------------------------------------------------------------
 * Copyright (c) Microsoft Corporation. All rights reserved.
 * Licensed under the MIT License. See License.txt in the project root for license information.
 * ------------------------------------------------------------------------------------------ */

import * as path from 'path';
import { workspace, ExtensionContext } from 'vscode';
import { CodeForIBMi } from '@halcyontech/vscode-ibmi-types';

import * as Linter from "./linter";
import * as columnAssist from "./language/columnAssist";
import { registerBracketMatcher, registerJumpToMatchingBlock } from "./language/bracketMatcher";
import { registerCommentStatementCommand, registerUncommentStatementCommand, registerToggleCommentCommand } from './commentStmt';

import {
	LanguageClient,
	LanguageClientOptions,
	ServerOptions,
	TransportKind
} from 'vscode-languageclient/node';

import { projectFilesGlob } from './configuration';
import { clearTableCache, buildRequestHandlers, markFieldListStartupDone } from './requests';
import { getServerImplementationProvider, getServerSymbolProvider } from './language/serverReferences';
import { checkAndWait, loadBase } from './base';
import { registerCommands } from './commands';
import { setLanguageSettings } from './language/config';
import { fieldListChecker } from '../../../language/components/field_list';
import { initRpgleOutput, logError, logInfo } from '../../../language/components/logger';
import { closeRpgleSqlJob, openRpgleSqlJob } from '../../../language/components/dedicatedSqlJob';

let client: LanguageClient;
let fieldListRegistered = false;

/**
 * FIELD_LIST is only registered (and so installed) when the UDTF provider is selected.
 */
async function ensureFieldListComponent(context: ExtensionContext, base: CodeForIBMi) {
	if (workspace.getConfiguration('vscode-rpgle').get<string>('fieldMetadataProvider', 'CL') !== 'UDTF') {
		return;
	}

	if (!fieldListRegistered) {
		logInfo(`[vscode-rpgle] Registering FIELD_LIST component checker`);
		base.componentRegistry.registerComponent(context, fieldListChecker);
		fieldListRegistered = true;
	}

	// Components registered while connected are not started until the next connection.
	const connection = base.instance?.getConnection();
	if (connection) {
		try {
			await connection.getComponentManager().startupComponent(fieldListChecker);
		} catch (error) {
			logError(`[vscode-rpgle] FIELD_LIST component startup failed`, error);
		}
	}
}

export function activate(context: ExtensionContext) {
	initRpgleOutput(context);

	// The server is implemented in node
	const serverModule = context.asAbsolutePath(
		path.join('out', 'server.js')
	);
	// The debug options for the server
	// --inspect=6009: runs the server in Node's Inspector mode so VS Code can attach to the server for debugging
	const debugOptions = { execArgv: ['--nolazy', '--inspect=8789'] };

	// If the extension is launched in debug mode then the debug server options are used
	// Otherwise the run options are used
	const serverOptions: ServerOptions = {
		run: { module: serverModule, transport: TransportKind.ipc },
		debug: {
			module: serverModule,
			transport: TransportKind.ipc,
			options: debugOptions
		}
	};

	// Options to control the language client
	const clientOptions: LanguageClientOptions = {
		// Register the server for both ILE and OPM RPG documents.
		documentSelector: [
			{ language: 'rpgle' },
			{ language: 'rpg' },
		],
		synchronize: {
			fileEvents: [
				workspace.createFileSystemWatcher('**/iproj.json'),
				workspace.createFileSystemWatcher('**/rpglint.json'),
				workspace.createFileSystemWatcher(projectFilesGlob),
			],
			configurationSection: 'vscode-rpgle'
		}
	};

	// Create the language client and start the client.
	client = new LanguageClient(
		'lsp-rpgle-client',
		'RPGLE language client',
		serverOptions,
		clientOptions
	);

	client.onReady().then(async () => {
		buildRequestHandlers(client);

		const instance = await checkAndWait();
		const base = loadBase();

		if (base) {
			try {
				await ensureFieldListComponent(context, base);
			} finally {
				markFieldListStartupDone();
			}

			context.subscriptions.push(
				workspace.onDidChangeConfiguration(event => {
					if (event.affectsConfiguration('vscode-rpgle.fieldMetadataProvider')) {
						ensureFieldListComponent(context, base);
					}
				})
			);
		} else {
			markFieldListStartupDone();
			logInfo(`[vscode-rpgle] Code for IBM i unavailable, FIELD_LIST not registered`);
		}

		// We need to clear table caches when the connection changes
		if (instance && base) {
			// When the connection is established
			instance.subscribe(context, "connected", "vscode-rpgle", () => {
				openRpgleSqlJob(instance.getConnection());
				clearTableCache(client);
			});

			instance.subscribe(context, "disconnected", "vscode-rpgle", () => {
				closeRpgleSqlJob();
			});

			// Code for IBM i may have connected before this extension subscribed.
			if (instance.getConnection()) {
				openRpgleSqlJob(instance.getConnection());
			}

			// When the library list changes
			context.subscriptions.push(
				base.onCodeForIBMiConfigurationChange("connectionSettings", async () => {
					await clearTableCache(client);
				}),
			);
		}
	});

	// Start the client. This will also launch the server
	client.start();

	Linter.initialise(context);
	columnAssist.registerColumnAssist(context);
	registerBracketMatcher(context);
	registerJumpToMatchingBlock(context);
	registerCommentStatementCommand(context);
	registerUncommentStatementCommand(context);
	registerToggleCommentCommand(context);

	registerCommands(context, client);

	context.subscriptions.push(getServerSymbolProvider());
	context.subscriptions.push(getServerImplementationProvider());
	context.subscriptions.push(setLanguageSettings());
	// context.subscriptions.push(...initBuilder(client));
}

export async function deactivate(): Promise<void> {
	await closeRpgleSqlJob();

	if (client) {
		await client.stop();
	}
}
