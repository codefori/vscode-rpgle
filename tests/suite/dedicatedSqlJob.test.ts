import { describe, expect, test, vi } from 'vitest';

vi.mock('vscode', () => ({}));

import { DedicatedSqlJob, MapepireJob } from '../../language/components/dedicatedSqlJob';

function mockJob(options: { clSuccess?: boolean; clData?: any[] } = {}) {
	let status = `ready`;
	const job = {
		id: `123456/QUSER/QZDASOINIT`,
		queries: [] as string[],
		commands: [] as string[],
		closed: 0,
		query: (sql: string) => {
			job.queries.push(sql);
			return {
				execute: async () => ({ success: true, has_results: true, data: [{ SQL: sql }] }),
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
	const config = { currentLibrary: `MYCUR`, libraryList: options.libraryList ?? [`LIB1`, `LIB2`] };
	const connection = {
		config,
		newJobCalls: 0,
		coreSql: [] as string[],
		coreCl: [] as string[],
		getConfig: () => config,
		getComponent: async (id: string) => {
			if (id !== `mapepire` || options.noMapepire) return undefined;
			return {
				newJob: async (_connection: unknown, jobOptions: { application?: string }) => {
					connection.newJobCalls++;
					expect(jobOptions.application).toBe(`vscode-rpgle`);
					if (options.newJobError) throw options.newJobError;
					return jobs.shift() as unknown as MapepireJob;
				}
			};
		},
		getSqlJobId: () => `654321/QUSER/QZDASOINIT`,
		runSQL: async (sql: string) => { connection.coreSql.push(sql); return [{ CORE: sql }]; },
		runCL: async (command: string, throughSQL: boolean) => {
			expect(throughSQL).toBe(true);
			connection.coreCl.push(command);
			return { success: true, data: [] };
		},
	};
	return connection;
}

describe('dedicated SQL job', () => {
	test('runs SQL and CL in its own job, not in the core one', async () => {
		const job = mockJob({ clData: [{ id: `CPF0000`, text: `ok` }] });
		const connection = mockConnection({ jobs: [job] });
		const sqlJob = new DedicatedSqlJob();

		const rows = await sqlJob.runSQL(connection as any, `select 1 from sysibm.sysdummy1`);
		const cl = await sqlJob.runCL(connection as any, `QSYS/DSPFFD FILE(A/B)`);

		expect(rows).toEqual([{ SQL: `select 1 from sysibm.sysdummy1` }]);
		expect(cl).toEqual({ success: true, data: [{ id: `CPF0000`, text: `ok` }] });
		expect(job.queries).toEqual([`select 1 from sysibm.sysdummy1`]);
		expect(job.commands).toEqual([`QSYS/DSPFFD FILE(A/B)`]);
		expect(connection.coreSql).toEqual([]);
		expect(connection.coreCl).toEqual([]);
	});

	test('starts the job once for concurrent callers', async () => {
		const connection = mockConnection();
		const sqlJob = new DedicatedSqlJob();

		await Promise.all([
			sqlJob.runSQL(connection as any, `select 1`),
			sqlJob.runSQL(connection as any, `select 2`),
			sqlJob.runCL(connection as any, `QSYS/CHKOBJ QSYS *LIB`),
		]);

		expect(connection.newJobCalls).toBe(1);
	});

	test('maps joblog rows from Mapepire servers older than 2.5', async () => {
		const job = mockJob({ clSuccess: false, clData: [{ MESSAGE_ID: `CPF9812`, MESSAGE_TEXT: `File not found` }] });
		const sqlJob = new DedicatedSqlJob();

		const result = await sqlJob.runCL(mockConnection({ jobs: [job] }) as any, `QSYS/DSPFFD FILE(A/B)`);

		expect(result).toEqual({ success: false, data: [{ id: `CPF9812`, text: `File not found` }] });
	});

	test('falls back to the core job when Mapepire is not available, without retrying each time', async () => {
		const connection = mockConnection({ newJobError: new Error(`No Java`) });
		const sqlJob = new DedicatedSqlJob();

		expect(await sqlJob.runSQL(connection as any, `select 1`)).toEqual([{ CORE: `select 1` }]);
		await sqlJob.runCL(connection as any, `QSYS/DLTF FILE(QTEMP/X)`);
		await sqlJob.runSQL(connection as any, `select 2`);

		expect(connection.newJobCalls).toBe(1);
		expect(connection.coreSql).toEqual([`select 1`, `select 2`]);
		expect(connection.coreCl).toEqual([`QSYS/DLTF FILE(QTEMP/X)`]);
	});

	test('falls back to the core job when the component is not registered', async () => {
		const connection = mockConnection({ noMapepire: true });
		const sqlJob = new DedicatedSqlJob();

		expect(await sqlJob.runSQL(connection as any, `select 1`)).toEqual([{ CORE: `select 1` }]);
	});

	test('applies the library list only when it changes', async () => {
		const job = mockJob();
		const connection = mockConnection({ jobs: [job] });
		const sqlJob = new DedicatedSqlJob();

		await sqlJob.applyLibraryList(connection as any);
		await sqlJob.applyLibraryList(connection as any);
		connection.config.libraryList = [`LIB3`];
		await sqlJob.applyLibraryList(connection as any);

		expect(job.commands).toEqual([
			`QSYS/CHGLIBL CURLIB(MYCUR) LIBL(LIB1 LIB2)`,
			`QSYS/CHGLIBL CURLIB(MYCUR) LIBL(LIB3)`,
		]);
	});

	test('applies the library list every time in the shared core job', async () => {
		const connection = mockConnection({ noMapepire: true });
		const sqlJob = new DedicatedSqlJob();

		await sqlJob.applyLibraryList(connection as any);
		await sqlJob.applyLibraryList(connection as any);

		expect(connection.coreCl).toHaveLength(2);
	});

	test('retries the library list when CHGLIBL fails', async () => {
		const job = mockJob({ clSuccess: false });
		const sqlJob = new DedicatedSqlJob();
		const connection = mockConnection({ jobs: [job] });

		await sqlJob.applyLibraryList(connection as any);
		await sqlJob.applyLibraryList(connection as any);

		expect(job.commands).toHaveLength(2);
	});

	test('starts a new job, with the library list, when the previous one has ended', async () => {
		const first = mockJob();
		const second = mockJob();
		const connection = mockConnection({ jobs: [first, second] });
		const sqlJob = new DedicatedSqlJob();

		await sqlJob.applyLibraryList(connection as any);
		first.end();
		await sqlJob.applyLibraryList(connection as any);

		expect(connection.newJobCalls).toBe(2);
		expect(second.commands).toEqual([`QSYS/CHGLIBL CURLIB(MYCUR) LIBL(LIB1 LIB2)`]);
	});

	test('reset closes the job and a new connection gets a new one', async () => {
		const first = mockJob();
		const second = mockJob();
		const sqlJob = new DedicatedSqlJob();
		const connection = mockConnection({ jobs: [first] });
		const otherConnection = mockConnection({ jobs: [second] });

		await sqlJob.runSQL(connection as any, `select 1`);
		await sqlJob.reset();
		expect(first.closed).toBe(1);

		await sqlJob.runSQL(otherConnection as any, `select 2`);
		expect(second.queries).toEqual([`select 2`]);
	});

	test('a job that finishes starting after reset is closed, not used', async () => {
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
					return component!.newJob(...args);
				}
			};
		};
		const sqlJob = new DedicatedSqlJob();

		const pending = sqlJob.getJob(connection as any);
		await sqlJob.reset();
		release();

		expect(await pending).toBeUndefined();
		expect(job.closed).toBe(1);
	});

	test('describes the job in use for logging', async () => {
		const job = mockJob();
		const connection = mockConnection({ jobs: [job] });
		const sqlJob = new DedicatedSqlJob();

		expect(sqlJob.describeJob(connection as any)).toBe(`core:654321/QUSER/QZDASOINIT`);
		await sqlJob.runSQL(connection as any, `select 1`);
		expect(sqlJob.describeJob(connection as any)).toBe(`rpgle:123456/QUSER/QZDASOINIT`);
		job.end();
		expect(sqlJob.describeJob(connection as any)).toBe(`core:654321/QUSER/QZDASOINIT`);
	});

	test('describes the core job when the dedicated one is unavailable', async () => {
		const connection = mockConnection({ noMapepire: true });
		const sqlJob = new DedicatedSqlJob();

		await sqlJob.runSQL(connection as any, `select 1`);
		expect(sqlJob.describeJob(connection as any)).toBe(`core:654321/QUSER/QZDASOINIT`);
	});
});
