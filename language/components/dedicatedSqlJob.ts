/**
 * dedicatedSqlJob.ts — A Mapepire SQL job owned by vscode-rpgle.
 *
 * Dependency lookups (DSPFFD, FIELD_LIST, binder exports) used to run in Code for IBM i's
 * own SQL job. That meant changing the core job's library list with CHGLIBL, creating QTEMP
 * outfiles in it and queueing behind whatever the core was running. This job is started
 * lazily through the core's Mapepire component and is used only by this extension.
 *
 * One {@link RpgleSqlJob} exists per connection: it is opened when Code for IBM i connects
 * and closed when it disconnects.
 */

import type IBMi from '@halcyontech/vscode-ibmi-types/api/IBMi';
import type { Mapepire } from '@halcyontech/vscode-ibmi-types/api/components/mapepire';
import type { BindingValue, CLCommandResult, CLMessage, SQLJob } from '@ibm/mapepire-js';
import { logInfo, logWarn } from './logger';

const MAPEPIRE_ID = `mapepire`;
const APPLICATION = `vscode-rpgle`;
/** Java's Integer.MAX_VALUE, the most rows Mapepire can fetch at once. */
const MAX_ROWS = 2147483647;

/** A system name as an SQL delimited identifier: keeps $, # and @ intact. */
function sqlName(name: string): string {
	return `"${name.toUpperCase()}"`;
}

export function formatCLMessages(messages: CLMessage[] | undefined): string {
	return (messages || []).map(message => `${message.id}: ${message.text}`).join(`; `) || `no messages`;
}

/** An IBM i connection together with vscode-rpgle's own SQL job on it. */
export class RpgleSqlJob {
	private job: SQLJob | undefined;
	/** Resolves to the job, or keeps the start failure so lookups don't retry it every time. */
	private jobPromise: Promise<SQLJob> | undefined;
	private closed = false;
	private appliedLibraryList: string | undefined;
	/** SRCDTA CCSID by LIBRARY/FILE. */
	private readonly sourceCcsids = new Map<string, Promise<number>>();
	private aliasCount = 0;

	constructor(readonly connection: IBMi) { }

	/** Returns the dedicated job, starting it if needed. Rejects when it can't be started. */
	async getJob(): Promise<SQLJob> {
		if (this.closed) {
			throw new Error(`the vscode-rpgle SQL job is closed`);
		}

		if (this.job?.getStatus() === `ended`) {
			logWarn(`[vscode-rpgle] Dedicated SQL job has ended, starting a new one.`);
			this.job = undefined;
			this.jobPromise = undefined;
			this.appliedLibraryList = undefined;
		}

		this.jobPromise ??= this.start();
		return this.jobPromise;
	}

	private async start(): Promise<SQLJob> {
		const startedAt = Date.now();
		try {
			const mapepire = await this.connection.getComponent<Mapepire>(MAPEPIRE_ID);
			if (!mapepire) {
				throw new Error(`the Mapepire component is not available`);
			}

			const job = await mapepire.newJob(this.connection, { application: APPLICATION });

			if (this.closed) {
				// Disconnected while the job was starting.
				await job.close().catch(() => { });
				throw new Error(`the vscode-rpgle SQL job is closed`);
			}

			this.job = job;
			logInfo(`[vscode-rpgle] Dedicated SQL job ${job.id || `(unknown id)`} started in ${Date.now() - startedAt} ms.`);
			return job;
		} catch (error) {
			logWarn(`[vscode-rpgle] Dedicated SQL job could not be started: ${error}`);
			throw error;
		}
	}

	async runSQL(statement: string, parameters?: BindingValue[]): Promise<any[]> {
		const job = await this.getJob();
		const query = job.query<any>(statement, { parameters });
		try {
			const result = await query.execute(MAX_ROWS);
			return result.has_results ? result.data : [];
		} finally {
			query.close().catch(() => { });
		}
	}

	async runCL(command: string): Promise<CLCommandResult> {
		const job = await this.getJob();
		return job.clcommand(command);
	}

	/** Gives the job the connection's library list, when it changed, so *LIBL lookups find the user's libraries. */
	async applyLibraryList(): Promise<void> {
		const config = this.connection.getConfig();
		const currentLibrary = /^\*CURLIB$/i.test(config.currentLibrary || ``) ? `` : (config.currentLibrary || ``);
		const libraryList = [...new Set(config.libraryList || [])];
		const key = `${currentLibrary}|${libraryList.join(`,`)}`;

		const job = await this.getJob();
		if (this.appliedLibraryList === key) {
			return;
		}

		const result = await job.clcommand(
			`QSYS/CHGLIBL CURLIB(${currentLibrary || `*CRTDFT`}) LIBL(${libraryList.length ? libraryList.join(` `) : `*NONE`})`
		);

		if (!result.success) {
			logWarn(`[vscode-rpgle] CHGLIBL failed in the SQL job, *LIBL lookups may miss libraries: ${formatCLMessages(result.data)}`);
		} else if (this.job === job) {
			this.appliedLibraryList = key;
		}
	}

	/**
	 * Reads a source member in this job, one row per line. Code for IBM i would copy it to a
	 * stream file and download it, keeping its own job busy for every /COPY being resolved.
	 */
	async getMemberContent(library: string, file: string, member: string): Promise<string> {
		const fileCcsid = await this.getSourceCcsid(library, file);
		// Like CPYTOSTMF DBFCCSID(...) in Code for IBM i: the configured source file CCSID wins,
		// and untagged (65535) data is read as the job CCSID.
		const dataCcsid = Number(this.connection.getConfig().sourceFileCCSID) || (fileCcsid === 65535 ? this.connection.getCcsids().runtimeCcsid : 0);
		const line = dataCcsid ? `cast(cast(SRCDTA as varchar(32740) for bit data) as varchar(32740) ccsid ${dataCcsid})` : `SRCDTA`;

		const alias = `QTEMP.VSCODE_RPGLE_MBR${++this.aliasCount}`;
		await this.runSQL(`create or replace alias ${alias} for ${sqlName(library)}.${sqlName(file)} (${sqlName(member)})`);
		try {
			const rows = await this.runSQL(`select rtrim(${line}) as LINE from ${alias} as A order by rrn(A)`);
			return rows.map(row => row.LINE).join(`\n`);
		} finally {
			this.runSQL(`drop alias ${alias}`).catch(() => { });
		}
	}

	private getSourceCcsid(library: string, file: string): Promise<number> {
		const key = `${library}/${file}`.toUpperCase();
		let ccsid = this.sourceCcsids.get(key);
		if (!ccsid) {
			ccsid = this.runSQL(
				`select CCSID from QSYS2.SYSCOLUMNS where SYSTEM_TABLE_SCHEMA = ? and SYSTEM_TABLE_NAME = ? and SYSTEM_COLUMN_NAME = 'SRCDTA'`,
				[library.toUpperCase(), file.toUpperCase()]
			).then(([row]) => {
				if (!row) {
					throw new Error(`${key} is not a source file`);
				}
				return Number(row.CCSID);
			});
			ccsid.catch(() => this.sourceCcsids.delete(key));
			this.sourceCcsids.set(key, ccsid);
		}
		return ccsid;
	}

	/** The IBM i job name of the dedicated job, for logging. Doesn't start a job. */
	getJobId(): string | undefined {
		return this.job?.id;
	}

	/** Ends the job. The instance can't be used afterwards. */
	async close(): Promise<void> {
		this.closed = true;
		const job = this.job;
		this.job = undefined;

		if (job && job.getStatus() !== `ended`) {
			try {
				await job.close();
			} catch (error) {
				logWarn(`[vscode-rpgle] Failed to close the dedicated SQL job: ${error}`);
			}
		}
	}
}

let current: RpgleSqlJob | undefined;

/** The connection and SQL job to run lookups with, undefined when not connected. */
export function getRpgleSqlJob(): RpgleSqlJob | undefined {
	return current;
}

/** Called when Code for IBM i connects: binds a new SQL job to the connection. */
export async function openRpgleSqlJob(connection: IBMi): Promise<RpgleSqlJob> {
	const previous = current;
	current = new RpgleSqlJob(connection);
	await previous?.close();
	return current;
}

/** Called when Code for IBM i disconnects, or the extension deactivates. */
export async function closeRpgleSqlJob(): Promise<void> {
	const sqlJob = current;
	current = undefined;
	await sqlJob?.close();
}
