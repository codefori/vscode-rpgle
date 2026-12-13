import { describe, expect, test, vi } from 'vitest';

vi.mock('vscode', () => ({}));

import { FieldListChecker, fieldListChecker } from '../../language/components/field_list/fieldListChecker';

function mockConnection(options: { programText?: string; routine?: string; longComment?: string } = {}) {
    return {
        getConfig: () => ({ tempLibrary: 'QTEMP' }),
        getContent: () => ({ getSQLRoutineSignature: async () => options.routine ?? '' }),
        runSQL: async (sql: string) => {
            if (sql.includes('OBJECT_STATISTICS')) {
                return options.programText === undefined ? [] : [{ OBJTEXT: options.programText }];
            }
            return [{ LONG_COMMENT: options.longComment }];
        }
    } as any;
}

const CURRENT = `${FieldListChecker.VERSION} - current`;
const OLDER = `${FieldListChecker.VERSION - 1} - older`;

describe('FIELD_LIST component contract', () => {
    test('exposes a component identity with a verifiable signature', () => {
        const id = fieldListChecker.getIdentification();

        expect(id).toMatchObject({
            name: 'field-list-udtf',
            version: FieldListChecker.VERSION,
            signature: FieldListChecker.SIGNATURE
        });
        expect(FieldListChecker.SIGNATURE).toBe('FIELD_LIST:3');
    });

    test('embeds RPGLE source so no C/C++ compiler is required', () => {
        const src = fieldListChecker.getSourceSrc();

        expect(src).toContain('**free');
        expect(src).toContain(`dcl-pi main extpgm('FIELD_LIST')`);
    });

    test('SQL DDL declares LANGUAGE RPGLE and a matching external name', () => {
        const sql = fieldListChecker.getSQLSrc('ILEDITOR', 2);

        expect(sql).toContain('LANGUAGE RPGLE');
        expect(sql).toContain(`EXTERNAL NAME 'ILEDITOR/FIELD_LIST'`);
        expect(sql).not.toContain('C++');
    });

    test('reports Installed with the component signature when everything matches', async () => {
        const state = await fieldListChecker.getRemoteState(mockConnection({
            programText: CURRENT,
            routine: 'QTEMP/FIELD_LIST',
            longComment: CURRENT
        }));

        expect(state.status).toBe('Installed');
        expect(state.remoteSignature).toBe(FieldListChecker.SIGNATURE);
    });

    test('reports NeedsUpdate when the remote function version is older', async () => {
        const older = await fieldListChecker.getRemoteState(mockConnection({
            programText: CURRENT,
            routine: 'QTEMP/FIELD_LIST',
            longComment: OLDER
        }));
        expect(older.status).toBe('NeedsUpdate');
    });

    test('reports NeedsUpdate when the remote program version is older', async () => {
        const older = await fieldListChecker.getRemoteState(mockConnection({
            programText: OLDER,
            routine: 'QTEMP/FIELD_LIST',
            longComment: CURRENT
        }));
        expect(older.status).toBe('NeedsUpdate');
    });

    test('reports NotInstalled when the routine is missing', async () => {
        const missing = await fieldListChecker.getRemoteState(mockConnection({ programText: CURRENT }));
        expect(missing.status).toBe('NotInstalled');
    });

    test('reports NotInstalled when the program is missing but the function exists', async () => {
        const missing = await fieldListChecker.getRemoteState(mockConnection({
            routine: 'QTEMP/FIELD_LIST',
            longComment: CURRENT
        }));
        expect(missing.status).toBe('NotInstalled');
    });

    test('reports NeedsUpdate when FIELD_LIST points to a different program', async () => {
        const mismatched = await fieldListChecker.getRemoteState(mockConnection({
            programText: CURRENT,
            routine: 'QTEMP/OTHER'
        }));

        expect(mismatched.status).toBe('NeedsUpdate');
        expect(mismatched.remoteSignature).toBe('QTEMP/OTHER');
    });
});
