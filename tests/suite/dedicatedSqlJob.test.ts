import { describe, expect, test, vi } from 'vitest';

vi.mock('vscode', () => ({}));

import { closeRpgleSqlJob, getRpgleSqlJob, openRpgleSqlJob, RpgleSqlJob } from '../../language/components/dedicatedSqlJob';

function mockJob(options: { clSuccess?: boolean; clData?: any[]; rows?: (sql: string, parameters?: any[]) => any[] | undefined } = {}) {
	let status = `ready`;
	const job = {
		id: `123456/QUSER/QZDASOINIT`,
		queries: [] as string[],
		parameters: [] as (any[] | undefined)[],
		commands: [] as string[],
		rowsToFetch: [] as (number | undefined)[],
		closed: 0,
		query: (sql: string, queryOptions?: { parameters?: any[] }) => {
			job.queries.push(sql);
			job.parameters.push(queryOptions?.parameters);
			return {
				execute: async (rows?: number) => {
					job.rowsToFetch.push(rows);
					const data = options.rows ? options.rows(sql, queryOptions?.parameters) : [{ SQL: sql }];
					return { success: true, has_results: data !== undefined, data: data ?? [] };
				},
				close: async () => undefined,
			};
		},
		clcommand: async (command: string) => {
			job.commands.push(command);
			return { success: options.clSuccess ?? true, data: options.clData ?? [] };
		},
		getStatus: () => status,
		close: async () => { job.closed++; status = `ended`; },
		end: () => { status = `ended`; },
	};
	return job;
}

function mockConnection(options: { jobs?: ReturnType<typeof mockJob>[]; newJobError?: Error; noMapepire?: boolean; libraryList?: string[] } = {}) {
	const jobs = options.jobs ?? [mockJob()];
	const config = { currentLibrary: `MYCUR`, libraryList: options.libraryList ?? [`LIB1`, `LIB2`], sourceFileCCSID: `*FILE` };
	const connection = {
		config,
		newJobCalls: 0,
		coreSql: [] as string[],
		coreCl: [] as string[],
		getConfig: () => config,
		getCcsids: () => ({ qccsid: 65535, runtimeCcsid: 280 }),
		getComponent: async (id: string): Promise<any> => {
			if (id !== `mapepire` || options.noMapepire) return undefined;
			return {
				newJob: async (_connection: unknown, jobOptions: { application?: string }) => {
					connection.newJobCalls++;
					expect(jobOptions.application).toBe(`vscode-rpgle`);
					if (options.newJobError) throw options.newJobError;
					return jobs.shift();
				}
			};
		},
		runSQL: async (sql: string) => { connection.coreSql.push(sql); return [{ CORE: sql }]; },
		runCL: async (command: string, throughSQL: boolean) => {
			expect(throughSQL).toBe(true);
			connection.coreCl.push(command);
			return { success: true, data: [] };
		},
	};
	return connection;
}

function sqlJobFor(connection: ReturnType<typeof mockConnection>) {
	return new RpgleSqlJob(connection as any);
}

describe('dedicated SQL job', () => {
	test('runs SQL and CL in its own job, not in the core one', async () => {
		const job = mockJob({ clData: [{ id: `CPF0000`, text: `ok` }] });
		const connection = mockConnection({ jobs: [job] });
		const sqlJob = sqlJobFor(connection);

		const rows = await sqlJob.runSQL(`select 1 from sysibm.sysdummy1`);
		const cl = await sqlJob.runCL(`QSYS/DSPFFD FILE(A/B)`);

		expect(rows).toEqual([{ SQL: `select 1 from sysibm.sysdummy1` }]);
		expect(cl).toEqual({ success: true, data: [{ id: `CPF0000`, text: `ok` }] });
		expect(job.queries).toEqual([`select 1 from sysibm.sysdummy1`]);
		expect(job.rowsToFetch).toEqual([2147483647]);
		expect(job.commands).toEqual([`QSYS/DSPFFD FILE(A/B)`]);
		expect(connection.coreSql).toEqual([]);
		expect(connection.coreCl).toEqual([]);
	});

	test('starts the job once for concurrent callers', async () => {
		const connection = mockConnection();
		const sqlJob = sqlJobFor(connection);

		await Promise.all([
			sqlJob.runSQL(`select 1`),
			sqlJob.runSQL(`select 2`),
			sqlJob.runCL(`QSYS/CHKOBJ QSYS *LIB`),
		]);

		expect(connection.newJobCalls).toBe(1);
	});

	test('fails when Mapepire can\'t start a job, without retrying each time', async () => {
		const connection = mockConnection({ newJobError: new Error(`No Java`) });
		const sqlJob = sqlJobFor(connection);

		await expect(sqlJob.runSQL(`select 1`)).rejects.toThrow(`No Java`);
		await expect(sqlJob.runCL(`QSYS/DLTF FILE(QTEMP/X)`)).rejects.toThrow(`No Java`);

		expect(connection.newJobCalls).toBe(1);
		expect(connection.coreSql).toEqual([]);
		expect(connection.coreCl).toEqual([]);
	});

	test('fails when the Mapepire component is not registered', async () => {
		const sqlJob = sqlJobFor(mockConnection({ noMapepire: true }));

		await expect(sqlJob.runSQL(`select 1`)).rejects.toThrow(`Mapepire component is not available`);
	});

	test('applies the library list only when it changes', async () => {
		const job = mockJob();
		const connection = mockConnection({ jobs: [job] });
		const sqlJob = sqlJobFor(connection);

		await sqlJob.applyLibraryList();
		await sqlJob.applyLibraryList();
		connection.config.libraryList = [`LIB3`];
		await sqlJob.applyLibraryList();

		expect(job.commands).toEqual([
			`QSYS/CHGLIBL CURLIB(MYCUR) LIBL(LIB1 LIB2)`,
			`QSYS/CHGLIBL CURLIB(MYCUR) LIBL(LIB3)`,
		]);
	});

	test('retries the library list when CHGLIBL fails', async () => {
		const job = mockJob({ clSuccess: false });
		const sqlJob = sqlJobFor(mockConnection({ jobs: [job] }));

		await sqlJob.applyLibraryList();
		await sqlJob.applyLibraryList();

		expect(job.commands).toHaveLength(2);
	});

	test('starts a new job, with the library list, when the previous one has ended', async () => {
		const first = mockJob();
		const second = mockJob();
		const connection = mockConnection({ jobs: [first, second] });
		const sqlJob = sqlJobFor(connection);

		await sqlJob.applyLibraryList();
		first.end();
		await sqlJob.applyLibraryList();

		expect(connection.newJobCalls).toBe(2);
		expect(second.commands).toEqual([`QSYS/CHGLIBL CURLIB(MYCUR) LIBL(LIB1 LIB2)`]);
	});

	test('close ends the job and later calls fail', async () => {
		const job = mockJob();
		const connection = mockConnection({ jobs: [job] });
		const sqlJob = sqlJobFor(connection);

		await sqlJob.runSQL(`select 1`);
		await sqlJob.close();

		await expect(sqlJob.runSQL(`select 2`)).rejects.toThrow(`closed`);
		expect(job.closed).toBe(1);
		expect(connection.newJobCalls).toBe(1);
		expect(connection.coreSql).toEqual([]);
	});

	test('a job that finishes starting after close is closed, not used', async () => {
		const job = mockJob();
		let release: () => void = () => { };
		const gate = new Promise<void>(resolve => { release = resolve; });
		const connection = mockConnection({ jobs: [job] });
		const getComponent = connection.getComponent;
		connection.getComponent = async (id: string) => {
			const component = await getComponent(id);
			return {
				newJob: async (...args: [unknown, { application?: string }]) => {
					await gate;
					return component.newJob(...args);
				}
			};
		};
		const sqlJob = sqlJobFor(connection);

		const pending = sqlJob.getJob();
		await sqlJob.close();
		release();

		await expect(pending).rejects.toThrow(`closed`);
		expect(job.closed).toBe(1);
	});

	test('exposes the job id for logging once started', async () => {
		const sqlJob = sqlJobFor(mockConnection());

		expect(sqlJob.getJobId()).toBeUndefined();
		await sqlJob.runSQL(`select 1`);
		expect(sqlJob.getJobId()).toBe(`123456/QUSER/QZDASOINIT`);
	});
});

describe('reading members', () => {
	/** A job holding source files in CCSID `ccsid`, every member with the lines in `lines`. */
	function memberJob(ccsid: number | undefined, lines: string[] = [`     H`, `     D X   S   10A`]) {
		return mockJob({
			rows: sql => {
				if (sql.includes(`QSYS2.SYSCOLUMNS`)) return ccsid === undefined ? [] : [{ CCSID: ccsid }];
				if (sql.startsWith(`select rtrim`)) return lines.map(LINE => ({ LINE }));
				return undefined;
			}
		});
	}

	test('reads the member through an alias, in arrival order, and drops the alias', async () => {
		const job = memberJob(37);
		const connection = mockConnection({ jobs: [job] });
		const sqlJob = sqlJobFor(connection);

		const content = await sqlJob.getMemberContent(`mylib`, `QRPGLESRC`, `copy#1`);
		await new Promise(resolve => setTimeout(resolve));

		expect(content).toBe(`     H\n     D X   S   10A`);
		expect(job.parameters[0]).toEqual([`MYLIB`, `QRPGLESRC`]);
		expect(job.queries.slice(1)).toEqual([
			`create or replace alias QTEMP.VSCODE_RPGLE_MBR1 for "MYLIB"."QRPGLESRC" ("COPY#1")`,
			`select rtrim(SRCDTA) as LINE from QTEMP.VSCODE_RPGLE_MBR1 as A order by rrn(A)`,
			`drop alias QTEMP.VSCODE_RPGLE_MBR1`,
		]);
		expect(connection.coreSql).toEqual([]);
		expect(connection.coreCl).toEqual([]);
	});

	test('looks up the source file CCSID once per file and uses a new alias per member', async () => {
		const job = memberJob(37);
		const sqlJob = sqlJobFor(mockConnection({ jobs: [job] }));

		await Promise.all([
			sqlJob.getMemberContent(`MYLIB`, `QRPGLESRC`, `A`),
			sqlJob.getMemberContent(`MYLIB`, `QRPGLESRC`, `B`),
		]);

		expect(job.queries.filter(sql => sql.includes(`QSYS2.SYSCOLUMNS`))).toHaveLength(1);
		expect(job.queries.filter(sql => sql.startsWith(`create`))).toEqual([
			`create or replace alias QTEMP.VSCODE_RPGLE_MBR1 for "MYLIB"."QRPGLESRC" ("A")`,
			`create or replace alias QTEMP.VSCODE_RPGLE_MBR2 for "MYLIB"."QRPGLESRC" ("B")`,
		]);
	});

	test('reads untagged (65535) source as the job CCSID', async () => {
		const job = memberJob(65535);
		const sqlJob = sqlJobFor(mockConnection({ jobs: [job] }));

		await sqlJob.getMemberContent(`MYLIB`, `QRPGLESRC`, `A`);

		expect(job.queries).toContain(`select rtrim(cast(cast(SRCDTA as varchar(32740) for bit data) as varchar(32740) ccsid 280)) as LINE from QTEMP.VSCODE_RPGLE_MBR1 as A order by rrn(A)`);
	});

	test('reads source as the configured source file CCSID', async () => {
		const job = memberJob(37);
		const connection = mockConnection({ jobs: [job] });
		connection.config.sourceFileCCSID = `1144`;
		const sqlJob = sqlJobFor(connection);

		await sqlJob.getMemberContent(`MYLIB`, `QRPGLESRC`, `A`);

		expect(job.queries.some(sql => sql.includes(`varchar(32740) ccsid 1144`))).toBe(true);
	});

	test('fails for a file that is not a source file, and checks it again next time', async () => {
		const job = memberJob(undefined);
		const sqlJob = sqlJobFor(mockConnection({ jobs: [job] }));

		await expect(sqlJob.getMemberContent(`MYLIB`, `NOTSRC`, `A`)).rejects.toThrow(`MYLIB/NOTSRC is not a source file`);
		await expect(sqlJob.getMemberContent(`MYLIB`, `NOTSRC`, `A`)).rejects.toThrow();

		expect(job.queries.filter(sql => sql.includes(`QSYS2.SYSCOLUMNS`))).toHaveLength(2);
		expect(job.queries.some(sql => sql.startsWith(`create`))).toBe(false);
	});
});

describe('SQL job lifecycle', () => {
	test('connecting opens an instance bound to the connection, disconnecting closes it', async () => {
		const job = mockJob();
		const connection = mockConnection({ jobs: [job] });

		const sqlJob = await openRpgleSqlJob(connection as any);
		expect(getRpgleSqlJob()).toBe(sqlJob);
		expect(sqlJob.connection).toBe(connection);

		await sqlJob.runSQL(`select 1`);
		await closeRpgleSqlJob();

		expect(getRpgleSqlJob()).toBeUndefined();
		expect(job.closed).toBe(1);
	});

	test('a new connection replaces and closes the previous instance', async () => {
		const first = mockJob();
		const second = mockJob();
		const otherConnection = mockConnection({ jobs: [second] });

		const previous = await openRpgleSqlJob(mockConnection({ jobs: [first] }) as any);
		await previous.runSQL(`select 1`);
		const next = await openRpgleSqlJob(otherConnection as any);
		await next.runSQL(`select 2`);

		expect(first.closed).toBe(1);
		expect(second.queries).toEqual([`select 2`]);
		expect(getRpgleSqlJob()).toBe(next);

		await closeRpgleSqlJob();
	});
});
