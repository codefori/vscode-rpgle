import path = require('path');
import { Uri, workspace } from 'vscode';
import { LanguageClient } from 'vscode-languageclient/node';
import { getInstance } from './base';
import { fieldListChecker } from '../../../language/components/field_list';
import { IBMiMember } from '@halcyontech/vscode-ibmi-types';
import type IBMi from '@halcyontech/vscode-ibmi-types/api/IBMi';
import { queryFieldList, convertFieldListToDspffdFormat } from '../../../language/components/fieldListQuery';
import { logError, logInfo, logWarn } from '../../../language/components/logger';
import { shouldUseCachedTableMetadata, TableCacheEntry } from '../../../language/utils/tableCache';
import { pruneOldest } from '../../../language/utils/pruneOldest';

const TABLE_CACHE_TTL = 30 * 60 * 1000;
const TABLE_CACHE_LIMIT = 250;

const tableObjectCache = new Map<string, TableCacheEntry>();
const tableObjectInFlight = new Map<string, Promise<any[]>>();
let tableCacheGeneration = 0;

let resolveFieldListStartup: () => void = () => { };
const fieldListStartup = new Promise<void>(resolve => { resolveFieldListStartup = resolve; });

/** UDTF lookups wait on this so they don't fall back to DSPFFD while FIELD_LIST is still being checked or installed. */
export function markFieldListStartupDone() {
	resolveFieldListStartup();
}

function parseTableName(table: string): { schema: string; file: string } {
	const parts = table.trim().toUpperCase().split(`/`).filter(Boolean);
	return {
		schema: parts.length >= 2 ? parts[parts.length - 2] : `*LIBL`,
		file: parts[parts.length - 1] || ``,
	};
}

function formatCLMessages(messages: { id?: string; text?: string }[] | undefined): string {
	return (messages || []).map(message => `${message.id}: ${message.text}`).join(`; `) || `no messages`;
}

/**
 * runCL(..., true) and runSQL run in Code for IBM i's SQL job, which keeps its own
 * library list. runCommand({ environment: 'ile' }) prepends this same CHGLIBL, but
 * runCL/runSQL don't, so *LIBL lookups would miss the user's libraries.
 */
async function applyLibraryListToSqlJob(connection: IBMi) {
	const config = connection.getConfig();
	const currentLibrary = /^\*CURLIB$/i.test(config.currentLibrary || ``) ? `` : (config.currentLibrary || ``);
	const libraryList = [...new Set(config.libraryList || [])];

	const result = await connection.runCL(
		`QSYS/CHGLIBL CURLIB(${currentLibrary || `*CRTDFT`}) LIBL(${libraryList.length ? libraryList.join(` `) : `*NONE`})`,
		true
	);

	if (!result.success) {
		logWarn(`[vscode-rpgle] CHGLIBL failed in the SQL job, *LIBL lookups may miss libraries: ${formatCLMessages(result.data)}`);
	}
}

function getTableCacheKey(table: string): string {
	const { schema, file } = parseTableName(table);
	return `${schema}/${file}`;
}

function pruneTableCache() {
	pruneOldest(tableObjectCache, TABLE_CACHE_LIMIT);
}

function clearLocalTableObjectCache() {
	tableCacheGeneration++;
	tableObjectCache.clear();
	tableObjectInFlight.clear();
}

function logTableMetadataLifecycle(
	cacheKey: string,
	phase: 'start' | 'complete' | 'join' | 'error',
	options: {
		table?: string,
		provider?: string,
		startedAt?: number,
		completedAt?: number,
		rows?: number,
		source?: 'UDTF' | 'DSPFFD',
		error?: unknown,
	} = {}
) {
	const startedAt = options.startedAt ?? Date.now();
	const completedAt = options.completedAt ?? startedAt;
	const durationMs = Math.max(0, completedAt - startedAt);
	const common = [
		`cacheKey=${cacheKey}`,
		options.table ? `table=${options.table}` : undefined,
		options.provider ? `provider=${options.provider}` : undefined,
	].filter(Boolean).join(' ');

	if (phase === 'join') {
		logInfo(`[vscode-rpgle] table metadata fetch queued: ${common}`);
		return;
	}

	if (phase === 'start') {
		logInfo(`[vscode-rpgle] table metadata fetch started: ${common}`);
		return;
	}

	if (phase === 'error') {
		const errorText = options.error === undefined ? '' : ` error=${String(options.error)}`;
		logError(`[vscode-rpgle] table metadata fetch failed: ${common} durationMs=${durationMs}${errorText}`.trim(), options.error);
		return;
	}

	logInfo(`[vscode-rpgle] table metadata fetch completed: ${common} durationMs=${durationMs} rows=${options.rows ?? 0} source=${options.source ?? 'UDTF'}`);
}

export function buildRequestHandlers(client: LanguageClient) {
	/**
	 * Validates a URI.
	 * 1. Attemps to open a valid full path
	 * 2. If running in a workspace, will search for the file by basename
	 */
	client.onRequest("getUri", async (stringUri: string): Promise<string | undefined> => {
		const uri = Uri.parse(stringUri);
		let doc;
		try {
			doc = await workspace.openTextDocument(uri);
		} catch (e: any) {
			doc = undefined;
		}

		if (doc) {
			return doc.uri.toString();
		} else
			if (uri.scheme === `file`) {
				const basename = path.basename(uri.path);
				const [possibleFile] = await workspace.findFiles(`**/${basename}`, `**/.git`, 1);
				if (possibleFile) {
					return possibleFile.toString();
				}
			}

		return;
	});

	/**
	 * Returns the working directory from Code for IBM i.
	 */
	client.onRequest("getWorkingDirectory", async (): Promise<string | undefined> => {
		const instance = getInstance();
		if (instance) {
			const connection = instance.getConnection();
			const config = connection?.getConfig();
			if (config) {
				return config.homeDirectory;
			}
		}
	})

	/**
	 * Gets the text content for a provided Uri
	 */
	client.onRequest("getFile", async (stringUri: string): Promise<string | undefined> => {
		// Always assumes URI is valid. Use getUri first
		const uri = Uri.parse(stringUri);
		try {
			const doc = await workspace.openTextDocument(uri);

			if (doc) {
				return doc.getText();
			}
		} catch (e) { }

		return;
	});

	/**
	 * Resolves member paths
	 */
	client.onRequest("memberResolve", async (parms: string[]): Promise<IBMiMember | undefined> => {
		let memberName = parms[0], sourceFile = parms[1];

		const instance = getInstance();
		const connection = instance?.getConnection();

		if (connection) {
			const config = connection.getConfig();
			const content = connection.getContent();

			if (config && content) {
				const files = [config?.currentLibrary, ...config?.libraryList!]
					.filter(l => l !== undefined)
					.map(l => ({ name: sourceFile, library: l! }));

				try {
					const member = await content?.memberResolve(memberName, files);

					return member;
				} catch (e) {
					console.log(e);
					return undefined;
				}
			}
		}
	});

	client.onRequest("streamfileResolve", async (parms: any[]): Promise<string | undefined> => {
		const bases: string[] = parms[0];
		const includePaths: string[] = parms[1];

		const instance = getInstance();
		const connection = instance?.getConnection();

		if (connection) {
			const content = connection.getContent();
			const config = connection.getConfig()!;

			if (instance && content && config) {
				if (includePaths.length === 0) {
					includePaths.push(config.homeDirectory);
				}

				const resolvedPath = await content?.streamfileResolve(bases, includePaths);

				return resolvedPath;
			}
		}
	});

	/**
	 * Gets the column information for a provided file
	 */
	client.onRequest(`getObject`, async (table: string) => {
		const cacheKey = getTableCacheKey(table);
		const now = Date.now();

		const cached = tableObjectCache.get(cacheKey);
		if (cached && shouldUseCachedTableMetadata(cached, now, TABLE_CACHE_TTL)) {
			// Refresh LRU order.
			tableObjectCache.delete(cacheKey);
			tableObjectCache.set(cacheKey, cached);
			logInfo(`[vscode-rpgle] Using cached table metadata for ${cacheKey}. source=${cached.source} rows=${cached.data.length}.`);
			return cached.data;
		}

		const activeFetch = tableObjectInFlight.get(cacheKey);
		if (activeFetch) {
			logTableMetadataLifecycle(cacheKey, 'join', { table, provider: workspace.getConfiguration('vscode-rpgle').get<string>('fieldMetadataProvider', 'CL') });
			return activeFetch;
		}

		const cacheGeneration = tableCacheGeneration;

		const fetchPromise = (async () => {
			const startedAt = Date.now();
			const instance = getInstance();

			if (instance) {
				const connection = instance.getConnection();
				if (connection) {
					const parts = parseTableName(table);

					const rpgleConfig = workspace.getConfiguration('vscode-rpgle');
					const fieldDefMethod = rpgleConfig.get<string>('fieldMetadataProvider', 'CL');
					logTableMetadataLifecycle(cacheKey, 'start', { table, provider: fieldDefMethod, startedAt });

					const fetchViaDspffd = async () => {
						const dateStr = Date.now().toString().substr(-6);
						const randomFile = `R${parts.file.substring(0, 3)}${dateStr}`.substring(0, 10);
						const fullPath = `QTEMP/${randomFile}`;

						const outfileRes = await connection.runCL(
							`QSYS/DSPFFD FILE(${parts.schema}/${parts.file}) OUTPUT(*OUTFILE) OUTFILE(${fullPath})`,
							true
						);

						if (!outfileRes.success) {
							logWarn(`[vscode-rpgle] DSPFFD failed for ${cacheKey}: ${formatCLMessages(outfileRes.data)}`);
							return undefined;
						}

						// getTable() is missing from newer Code for IBM i builds, so read the outfile with SQL.
						try {
							return await connection.runSQL(`select * from QTEMP.${randomFile}`) as any[];
						} finally {
							await connection.runCL(`QSYS/DLTF FILE(${fullPath})`, true);
						}
					};

					try {
						// Both providers resolve *LIBL in the SQL job, which runCL/runSQL don't give the user's library list.
						if (parts.schema === `*LIBL`) {
							await applyLibraryListToSqlJob(connection);
						}

						let data: any[] | undefined;
						let source: 'UDTF' | 'DSPFFD' = 'DSPFFD';

						if (fieldDefMethod === 'UDTF') {
							try {
								await fieldListStartup;
								const installed = await connection.getComponentManager().get(fieldListChecker.id);
								if (!installed) {
									const state = connection.getComponentManager().getComponentStates().find(s => s.id.name === fieldListChecker.id)?.state.status ?? 'not registered';
									throw new Error(`FIELD_LIST is not installed (component state: ${state}).`);
								}

								const library = connection.getConfig().tempLibrary?.trim().toUpperCase();
								if (!library) throw new Error('No temporary library configured.');

								const fieldListRows = await queryFieldList(connection, parts.schema, parts.file, '*ALL', library);
								data = convertFieldListToDspffdFormat(fieldListRows);
								source = 'UDTF';
								if (data.length === 0) {
									logInfo(`[vscode-rpgle] FIELD_LIST returned 0 rows for ${cacheKey} (not found or not in the library list).`);
								}
							} catch (error) {
								logWarn(`FIELD_LIST failed for ${cacheKey}, using DSPFFD instead: ${error}`);
							}
						}

						if (!data) {
							data = await fetchViaDspffd();
						}

						if (data) {
							if (cacheGeneration === tableCacheGeneration && data.length > 0) {
								tableObjectCache.set(cacheKey, {
									fetchedAt: Date.now(),
									source,
									data
								});
								pruneTableCache();
							}
							logTableMetadataLifecycle(cacheKey, 'complete', { table, provider: source, startedAt, completedAt: Date.now(), rows: data.length, source });
							return data;
						}
					} catch (error) {
						logTableMetadataLifecycle(cacheKey, 'error', { table, provider: fieldDefMethod, startedAt, completedAt: Date.now(), error });
					}
				}
			}

			return [];
		})();

		tableObjectInFlight.set(cacheKey, fetchPromise);
		try {
			return await fetchPromise;
		} finally {
			if (tableObjectInFlight.get(cacheKey) === fetchPromise) {
				tableObjectInFlight.delete(cacheKey);
			}
		}
	});
}

export async function clearTableCache(client: LanguageClient): Promise<void> {
	// Parse/reparse cycles do not trigger this. File metadata refresh is intentionally
	// on startup or explicit user action only, not on every document edit.
	clearLocalTableObjectCache();
	await client.sendRequest(`clearTableCache`);
}

export function getCache(client: LanguageClient, uri: Uri): Promise<any> {
	return client.sendRequest(`getCache`, uri.toString());
}