/**
 * dedicatedSqlJob.ts — A Mapepire SQL job owned by vscode-rpgle.
 *
 * Dependency lookups (DSPFFD, FIELD_LIST, binder exports) used to run in Code for IBM i's
 * own SQL job. That meant changing the core job's library list with CHGLIBL, creating QTEMP
 * outfiles in it and queueing behind whatever the core was running. This job is started
 * lazily through the core's Mapepire component and is used only by this extension.
 *
 * When the job can't be started (no Mapepire component, no Java, an older Code for IBM i...)
 * every call falls back to the core's runSQL/runCL, so lookups keep working as before.
 */

import type IBMi from '@halcyontech/vscode-ibmi-types/api/IBMi';
import { logInfo, logWarn } from './logger';

/** What a SQL lookup needs: Code for IBM i's connection satisfies it too. */
export interface SqlRunner {
	runSQL(statement: string): Promise<any[]>;
}

export interface CLMessage {
	id?: string;
	text?: string;
}

export interface CLRunResult {
	success: boolean;
	data: CLMessage[];
}

/** The subset of mapepire-js' SQLJob used here (mapepire-js isn't a dependency of this extension). */
export interface MapepireJob {
	/** IBM i job name (number/user/name), known once connected. */
	id?: string;
	query<T>(sql: string): {
		execute(rowsToFetch?: number): Promise<{ success: boolean; has_results: boolean; data: T[] }>;
		close(): unknown;
	};
	clcommand(command: string): Promise<{ success: boolean; data: any[] }>;
	getStatus(): string;
	close(): Promise<void>;
}

/** runCL exists in Code for IBM i, but not in the vscode-ibmi-types version this extension builds against. */
type ConnectionWithCL = IBMi & {
	runCL(command: string, throughSQL?: boolean): Promise<{ success: boolean; data?: any[] }>;
};

interface MapepireComponent {
	newJob(connection: IBMi, options?: { application?: string }): Promise<MapepireJob>;
}

const MAPEPIRE_ID = `mapepire`;
const APPLICATION = `vscode-rpgle`;
const MAX_ROWS = 99999;

function libraryListSignature(connection: IBMi): { currentLibrary: string; libraryList: string[]; key: string } {
	const config = connection.getConfig();
	const currentLibrary = /^\*CURLIB$/i.test(config.currentLibrary || ``) ? `` : (config.currentLibrary || ``);
	const libraryList = [...new Set(config.libraryList || [])];
	return { currentLibrary, libraryList, key: `${currentLibrary}|${libraryList.join(`,`)}` };
}

/** Mapepire < 2.5 returns raw joblog rows for CL commands, newer servers return id/text. */
function toCLMessages(data: any[] | undefined): CLMessage[] {
	return (data || []).map(message => ({
		id: message.id ?? message.MESSAGE_ID,
		text: message.text ?? message.MESSAGE_TEXT,
	}));
}

export function formatCLMessages(messages: CLMessage[] | undefined): string {
	return (messages || []).map(message => `${message.id}: ${message.text}`).join(`; `) || `no messages`;
}

export class DedicatedSqlJob {
	private job: MapepireJob | undefined;
	private jobConnection: IBMi | undefined;
	private starting: Promise<MapepireJob | undefined> | undefined;
	/** Connection the job could not be started for: don't retry on every lookup. */
	private unavailableFor: IBMi | undefined;
	private appliedLibraryList: string | undefined;
	private generation = 0;

	/**
	 * Returns the dedicated job for this connection, starting it if needed.
	 * Undefined means the caller should use the core's SQL job.
	 */
	async getJob(connection: IBMi): Promise<MapepireJob | undefined> {
		if (this.jobConnection && this.jobConnection !== connection) {
			await this.reset();
		}

		if (this.job && this.job.getStatus() !== `ended`) {
			return this.job;
		}

		if (this.job) {
			logWarn(`[vscode-rpgle] Dedicated SQL job has ended, starting a new one.`);
			this.job = undefined;
			this.appliedLibraryList = undefined;
		}

		if (this.unavailableFor === connection) {
			return undefined;
		}

		if (!this.starting) {
			this.jobConnection = connection;
			this.starting = this.start(connection, this.generation).finally(() => {
				this.starting = undefined;
			});
		}

		return this.starting;
	}

	private async start(connection: IBMi, generation: number): Promise<MapepireJob | undefined> {
		const startedAt = Date.now();
		try {
			const mapepire = await connection.getComponent<any>(MAPEPIRE_ID) as MapepireComponent | undefined;
			if (!mapepire || typeof mapepire.newJob !== `function`) {
				throw new Error(`the Mapepire component is not available`);
			}

			const job = await mapepire.newJob(connection, { application: APPLICATION });

			if (generation !== this.generation) {
				// reset() ran while the job was starting (reconnect or deactivation).
				await job.close().catch(() => { });
				return undefined;
			}

			this.job = job;
			logInfo(`[vscode-rpgle] Dedicated SQL job ${job.id || `(unknown id)`} started in ${Date.now() - startedAt} ms.`);
			return job;
		} catch (error) {
			if (generation === this.generation) {
				this.unavailableFor = connection;
			}
			logWarn(`[vscode-rpgle] Dedicated SQL job unavailable, using the Code for IBM i SQL job instead: ${error}`);
			return undefined;
		}
	}

	async runSQL(connection: IBMi, statement: string): Promise<any[]> {
		const job = await this.getJob(connection);
		if (!job) {
			return connection.runSQL(statement);
		}

		const query = job.query<any>(statement);
		try {
			const result = await query.execute(MAX_ROWS);
			return result.has_results ? result.data : [];
		} finally {
			Promise.resolve(query.close()).catch(() => { });
		}
	}

	async runCL(connection: IBMi, command: string): Promise<CLRunResult> {
		const job = await this.getJob(connection);
		if (!job) {
			const result = await (connection as ConnectionWithCL).runCL(command, true);
			return { success: result.success, data: toCLMessages(result.data) };
		}

		const result = await job.clcommand(command);
		return { success: result.success, data: toCLMessages(result.data) };
	}

	/**
	 * Gives the job the connection's library list so *LIBL lookups find the user's libraries.
	 * The dedicated job only needs a CHGLIBL when the list changes; the core job is shared,
	 * so in the fallback the list is applied every time.
	 */
	async applyLibraryList(connection: IBMi): Promise<void> {
		const { currentLibrary, libraryList, key } = libraryListSignature(connection);
		const job = await this.getJob(connection);

		if (job && this.appliedLibraryList === key) {
			return;
		}

		const result = await this.runCL(
			connection,
			`QSYS/CHGLIBL CURLIB(${currentLibrary || `*CRTDFT`}) LIBL(${libraryList.length ? libraryList.join(` `) : `*NONE`})`
		);

		if (!result.success) {
			logWarn(`[vscode-rpgle] CHGLIBL failed in the SQL job, *LIBL lookups may miss libraries: ${formatCLMessages(result.data)}`);
			return;
		}

		if (job && this.job === job) {
			this.appliedLibraryList = key;
		}
	}

	/**
	 * Describes the job lookups run in for this connection, for logging: `rpgle:<job>` for the
	 * dedicated job, `core:<job>` for the Code for IBM i fallback. Doesn't start a job.
	 */
	describeJob(connection: IBMi): string {
		if (this.job && this.jobConnection === connection && this.job.getStatus() !== `ended`) {
			return `rpgle:${this.job.id || `unknown`}`;
		}

		if (this.starting && this.jobConnection === connection) {
			return `rpgle:starting`;
		}

		return `core:${connection.getSqlJobId?.() || `unknown`}`;
	}

	/** Binds the job to a connection, for helpers that take a {@link SqlRunner}. */
	runnerFor(connection: IBMi): SqlRunner {
		return { runSQL: statement => this.runSQL(connection, statement) };
	}

	/** Closes the job. The next lookup starts a new one. */
	async reset(): Promise<void> {
		this.generation++;
		const job = this.job;

		this.job = undefined;
		this.jobConnection = undefined;
		this.starting = undefined;
		this.unavailableFor = undefined;
		this.appliedLibraryList = undefined;

		if (job && job.getStatus() !== `ended`) {
			try {
				await job.close();
			} catch (error) {
				logWarn(`[vscode-rpgle] Failed to close the dedicated SQL job: ${error}`);
			}
		}
	}
}

export const rpgleSqlJob = new DedicatedSqlJob();
