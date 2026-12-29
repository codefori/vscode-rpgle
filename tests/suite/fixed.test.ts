
import * as path from "path";
import setupParser from "../parserSetup";
import { test, expect } from "vitest";
import { assertCache, assertFound, assertScope } from "../utils";

const parser = setupParser();
const uri = `source.rpgle`;

test('fixed1', async () => {
	const lines = [
		``,
		`     FINVMST    IF   E           K DISK`,
		`   `,
		`     D wkCorp          S             10    inz('100')`,
		`     D wkInvoice       S             15`,
		`   `,
		`     C                   eval      wkInvoice = 'I035552120'`,
		`   `,
		`     C                   eval      *inlr = *on`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.files.length).to.equal(1);
	expect(cache.variables.length).to.equal(2);

	const wkCorp = cache.variables[0];
	expect(wkCorp.name).to.equal('wkCorp');
	expect(wkCorp.position.range.line).to.equal(3);
	expect(wkCorp.keyword[`CHAR`]).to.equal('10');
	expect(wkCorp.keyword[`INZ`]).to.equal(`'100'`);

	const wkInvoice = cache.variables[1];
	expect(wkInvoice.name).to.equal('wkInvoice');
	expect(wkInvoice.position.range.line).to.equal(4);
	expect(wkInvoice.keyword[`CHAR`]).to.equal('15');
});

test('fixed2', async () => {
	const lines = [
		``,
		`      *`,
		`      *  Field Definitions.`,
		`      *`,
		`     d Count           s              4  0`,
		`     d Format          s              8`,
		`     d GenLen          s              8`,
		`     d InLibrary       s             10`,
		`     d InType          s             10`,
		`     d ObjectLib       s             20`,
		`     d SpaceVal        s              1    inz(*BLANKS)`,
		`     d SpaceAuth       s             10    inz('*CHANGE')`,
		`     d SpaceText       s             50    inz(*BLANKS)`,
		`     d SpaceRepl       s             10    inz('*YES')`,
		`     d SpaceAttr       s             10    inz(*BLANKS)`,
		`     d UserSpaceOut    s             20`,
		`     d Worktype        s             10    inz('*OUTQ')`,
		``,
		`     `,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.variables.length).to.equal(13);

	const CHARFields = cache.variables.filter(v => v.keyword[`CHAR`] !== undefined);
	expect(CHARFields.length).to.equal(12);

	const countVar = assertFound(cache.variables.find(v => v.name === `Count`), `Count`);
	expect(countVar.keyword[`PACKED`]).to.equal(`4:0`);
});

test('fixed3', async () => {
	const lines = [
		`     d Worktype        s             10    INZ('*OUTQ')`,
		``,
		`      *`,
		`     d                 DS`,
		`     d  StartPosit             1      4B 0`,
		`     d  StartLen               5      8B 0`,
		`     d  SpaceLen               9     12B 0`,
		`     d  ReceiveLen            13     16B 0`,
		`     d  MessageKey            17     20B 0`,
		`     d  MsgDtaLen             21     24B 0`,
		`     d  MsgQueNbr             25     28B 0`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.variables.length).to.equal(1);
	expect(cache.structs.length).to.equal(1);

	const Worktype = cache.variables[0];
	expect(Worktype.name).to.equal('Worktype');
	expect(Worktype.position.range.line).to.equal(0);
	expect(Worktype.keyword[`CHAR`]).to.equal('10');
	expect(Worktype.keyword[`INZ`]).to.equal(`'*OUTQ'`);

	const DS = cache.structs[0];
	expect(DS.name).to.equal('*N');
	expect(DS.position.range.line).to.equal(3);
	expect(DS.subItems.length).to.equal(7);
});

test('fixed4', async () => {
	const lines = [
		``,
		`     d InType          s             10`,
		``,
		`      *`,
		`      * Date structure for retriving userspace info`,
		`      *`,
		`     d InputDs         DS`,
		`     d  UserSpace              1     20`,
		`     d  SpaceName              1     10`,
		`     d  SpaceLib              11     20`,
		`     d  InpFileLib            29     48`,
		`     d  InpFFilNam            29     38`,
		`     d  InpFFilLib            39     48`,
		`     d  InpRcdFmt             49     58`,
		`     d Worktype        s             10    inz('*OUTQ')`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.variables.length).to.equal(2);
	expect(cache.structs.length).to.equal(1);

	const InType = assertFound(cache.find(`InType`), `InType`);
	expect(InType.name).to.equal(`InType`);
	expect(InType.position.range.line).to.equal(1);

	const Worktype = cache.variables[1];
	expect(Worktype.name).to.equal(`Worktype`);
	expect(Worktype.position.range.line).to.equal(14);

	const InputDs = cache.structs[0];
	expect(InputDs.name).to.equal(`InputDs`);
	expect(InputDs.position.range.line).to.equal(6);
	expect(InputDs.subItems.length).to.equal(7);
});

test('fixed5', async () => {
	const lines = [
		``,
		`      *`,
		`      *  Field Definitions.`,
		`      *`,
		`     d UserSpaceOut    s             20`,
		`     d Worktype        s             10    inz('*OUTQ')`,
		``,
		`      *`,
		`     d                 DS`,
		`     d  StartPosit             1      4B 0`,
		`     d  StartLen               5      8B 0`,
		`     d  SpaceLen               9     12B 0`,
		`     d  ReceiveLen            13     16B 0`,
		`     d  MessageKey            17     20B 0`,
		`     d  MsgDtaLen             21     24B 0`,
		`     d  MsgQueNbr             25     28B 0`,
		``,
		`      *-- Retrieve object description:  -------------------------------`,
		`     d RtvObjD         Pr                  ExtPgm( 'QUSROBJD' )`,
		`     d  RoRcvVar                  32767a         Options( *VarSize )`,
		`     d  RoRcvVarLen                  10i 0 Const`,
		`     d  RoFmtNam                      8a   Const`,
		`     d  RoObjNamQ                    20a   Const`,
		`     d  RoObjTyp                     10a   Const`,
		`     d  RoError                   32767a         Options( *VarSize )`,
		``,
		`      *`,
		`      * Date structure for retriving userspace info`,
		`      *`,
		`     d InputDs         DS`,
		`     d  UserSpace              1     20`,
		`     d  SpaceName              1     10`,
		`     d  SpaceLib              11     20`,
		`     d  InpFileLib            29     48`,
		`     d  InpFFilNam            29     38`,
		`     d  InpFFilLib            39     48`,
		`     d  InpRcdFmt             49     58`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.variables.length).to.equal(2);
	expect(cache.structs.length).to.equal(2);
	expect(cache.procedures.length).to.equal(1);

	const RtvObjD = cache.procedures[0];
	expect(RtvObjD.name).to.equal(`RtvObjD`);
	expect(RtvObjD.position.range.line).to.equal(18);
	expect(RtvObjD.keyword[`EXTPGM`]).to.equal(`'QUSROBJD'`);
	expect(RtvObjD.subItems.length).to.equal(6);
});

test('fixed6', async () => {
	const lines = [
		``,
		`0.00 DDATE0            S               D                                             130124`,
		`2.00 DDATE1            S               D                                             130129`,
		`0.00 DDATE2            S               D   DATFMT(*JIS)                              130129`,
		`4.00 DDATE3            S               D   INZ(D'2001-01-12')                        130129`,
		`5.00 DDATE3_CHAR       S             10                                              130129`,
		`0.00 D len             S              5I 0                                           130130`,
		`6.00 DTIME0            S               T   INZ(T'10.12.15')                          130129`,
		`0.00 DTIME0_CHAR       S              8                                              130129`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.variables.length).to.equal(8);

	const lenVar = assertFound(cache.find(`len`), `len`);
	expect(lenVar.name).to.equal(`len`);
	expect(lenVar.position.range.line).to.equal(6);
	expect(lenVar.keyword[`INT`]).to.equal(`5`);

	const date2Var = assertFound(cache.find(`DATE2`), `DATE2`);
	expect(date2Var.name).to.equal(`DATE2`);
	expect(date2Var.position.range.line).to.equal(3);
	expect(date2Var.keyword[`DATE`]).to.equal(true);
	expect(date2Var.keyword[`DATFMT`]).to.equal(`*JIS`);

	const time0Var = assertFound(cache.find(`TIME0`), `TIME0`);
	expect(time0Var.name).to.equal(`TIME0`);
	expect(time0Var.position.range.line).to.equal(7);
	expect(time0Var.keyword[`TIME`]).to.equal(true);
	expect(time0Var.keyword[`INZ`]).to.equal(`T'10.12.15'`);
});

test('fixed7', async () => {
	const lines = [
		``,
		`       // -----------------------`,
		``,
		`     P Obj_Next        B                   Export`,
		`     D Obj_Next        PI                  LikeDS(ObjectDs)`,
		``,
		`      /Free`,
		`          $UserSpace( Userspace : StartPosit : StartLen : ObjectDs);`,
		`          StartPosit += SizeEntry;`,
		``,
		`          Return ObjectDs;`,
		`      /End-Free`,
		``,
		`     P                 E`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.procedures.length).to.equal(1);

	const Obj_Next = assertFound(cache.find(`Obj_Next`), `Obj_Next`);
	expect(Obj_Next.name).to.equal(`Obj_Next`);
	expect(Obj_Next.position.range.line).to.equal(3);
	expect(Obj_Next.keyword[`EXPORT`]).to.equal(true);
	expect(Obj_Next.keyword[`LIKEDS`]).to.equal(`ObjectDs`);
	expect(Obj_Next.subItems.length).to.equal(0);
});

test('fixed8', async () => {
	const lines = [
		``,
		`      **========================================================================`,
		`      ** $QUSCRTUS - API to create user space`,
		`      **========================================================================`,
		`     c     $QUSCRTUS     begsr`,
		`      **`,
		`      ** Delete old space`,
		`      **`,
		`             system('DLTOBJ OBJ(QTEMP/MEMBERS) OBJTYPE(*USRSPC)');`,
		`      **`,
		`      ** Create a user space named ListMember in QTEMP.`,
		`      **`,
		`     c                   Eval      BytesPrv = 116`,
		`     c                   Eval      SpaceName = 'MEMBERS'`,
		`     c                   Eval      SpaceLib = 'QTEMP'`,
		`      **`,
		`      ** Create the user space`,
		`      **`,
		`     c                   call(e)   'QUSCRTUS'`,
		`     c                   parm      UserSpace     UserSpaceOut`,
		`     c                   parm                    SpaceAttr`,
		`     c                   parm      4096          SpaceLen`,
		`     c                   parm                    SpaceVal`,
		`     c                   parm                    SpaceAuth`,
		`     c                   parm                    SpaceText`,
		`     c                   parm                    SpaceRepl`,
		`     c                   parm                    ErrorDs`,
		`      **`,
		`     c                   endsr`,
		``,
		`      **========================================================================`,
		`      ** $QUSLMBR  - API List all members in a file`,
		`      **========================================================================`,
		`     c     $QUSLMBR      begsr`,
		`      **`,
		`     c                   eval      nBufLen = %size(MbrD0100)`,
		`      **`,
		`     c                   call(e)   'QUSLMBR'`,
		`     c                   parm                    UserSpaceOut`,
		`     c                   parm                    Format`,
		`     c                   parm                    FileLib`,
		`     c                   parm                    AllMembers`,
		`     c                   parm                    bOvr`,
		`     c                   parm                    ErrorDs`,
		`      *`,
		`     c                   endsr`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.subroutines.length).to.equal(2);
	expect(cache.subroutines[0].name).to.equal(`$QUSCRTUS`);
	expect(cache.subroutines[1].name).to.equal(`$QUSLMBR`);
});

test('fixed9', async () => {
	const lines = [
		``,
		`       // -----------------------`,
		`      /copy './rpgle/copy1.rpgle'`,
		`       // -----------------------`,
		``,
		`     P Obj_Next        B                   Export`,
		`     D Obj_Next        PI                  LikeDS(ObjectDs)`,
		``,
		`      /Free`,
		`          $UserSpace( Userspace : StartPosit : StartLen : ObjectDs);`,
		`          StartPosit += SizeEntry;`,
		``,
		`          Return ObjectDs;`,
		`      /End-Free`,
		``,
		`     P                 E`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.includes.length).to.equal(1);
	expect(cache.procedures.length).to.equal(2);

	const Obj_Next = assertFound(cache.find(`Obj_Next`), `Obj_Next`);
	expect(Obj_Next.name).to.equal(`Obj_Next`);
	expect(Obj_Next.position.range.line).to.equal(5);
	expect(Obj_Next.keyword[`EXPORT`]).to.equal(true);
	expect(Obj_Next.keyword[`LIKEDS`]).to.equal(`ObjectDs`);
	expect(Obj_Next.subItems.length).to.equal(0);

	const theExtProcedure = assertFound(cache.find(`theExtProcedure`), `theExtProcedure`);
	expect(theExtProcedure.name).to.equal(`theExtProcedure`);
	expect(theExtProcedure.position.range.line).to.equal(2);
	expect(theExtProcedure.keyword[`EXTPROC`]).to.equal(true);
	expect(theExtProcedure.subItems.length).to.equal(1);
});

test('fixed9_2', async () => {
	const lines = [
		``,
		`       // -----------------------`,
		`     d/copy './rpgle/copy1.rpgle'`,
		`     */copy './rpgle/copy2.rpgle'`,
		`       // -----------------------`,
		`     P Obj_Next        B                   Export`,
		`     D Obj_Next        PI                  LikeDS(ObjectDs)`,
		``,
		`      /Free`,
		`          $UserSpace( Userspace : StartPosit : StartLen : ObjectDs);`,
		`          StartPosit += SizeEntry;`,
		``,
		`          Return ObjectDs;`,
		`      /End-Free`,
		``,
		`     P                 E`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.includes.length).to.equal(1);
	expect(cache.procedures.length).to.equal(2);

	const Obj_Next = assertFound(cache.find(`Obj_Next`), `Obj_Next`);
	expect(Obj_Next.name).to.equal(`Obj_Next`);
	expect(Obj_Next.position.range.line).to.equal(5);
	expect(Obj_Next.keyword[`EXPORT`]).to.equal(true);
	expect(Obj_Next.keyword[`LIKEDS`]).to.equal(`ObjectDs`);
	expect(Obj_Next.subItems.length).to.equal(0);

	const theExtProcedure = assertFound(cache.find(`theExtProcedure`), `theExtProcedure`);
	expect(theExtProcedure.name).to.equal(`theExtProcedure`);
	expect(theExtProcedure.position.range.line).to.equal(2);
	expect(theExtProcedure.keyword[`EXTPROC`]).to.equal(true);
	expect(theExtProcedure.subItems.length).to.equal(1);
});

test('fixed9_3', async () => {
	const lines = [
		``,
		`         Ctl-Opt DftActGrp(*No);`,
		`      /copy eof4                                  Call plist update program ESF`,
		`      *COPY EQCPYLESRC,PLUPT_SB                   Call plist update program ESF`,
		``,
		`         Dcl-s MyVariable2 Char(20);`,
		``,
		`         Dcl-C theConstant 'Hello world';`,
		``,
		`         dsply theConstant;`,
		``,
		`         Return;`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { withIncludes: true, ignoreCache: true }));

	expect(cache.includes.length).to.equal(1);
	expect(cache.variables.length).to.equal(1, `Expect length of 1`);
	expect(cache.constants.length).to.equal(1, `Expect length of 1`);
	expect(cache.procedures.length).to.equal(1, `Expect length of 1`);

	const uppercase = assertFound(cache.find(`UPPERCASE`), `UPPERCASE`);

	const baseNameInclude = path.basename(uppercase.position.path);
	expect(baseNameInclude).to.equal(`eof4.rpgle`);
});

test('fixed10', async () => {
	const lines = [
		`     d  data           ds                  inz`,
		`     d   arid                         6`,
		`     d   ardesc                      50`,
		`     d   artifa                       3`,
		`     d   arsalePr                     7  2`,
		`     d act             c                   'act'`,
		`     D rrn02           s              7  2`,
		``,
		`         return;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const dataDs = assertFound(cache.find(`data`), `data`);
	expect(dataDs.name).to.equal(`data`);
	expect(dataDs.subItems.length).to.equal(4);

	expect(dataDs.range.start).to.equal(0);
	expect(dataDs.range.end).to.equal(4);

	const rrn02 = assertFound(cache.find(`rrn02`), `rrn02`);
	expect(rrn02.name).to.equal(`rrn02`);
	expect(rrn02.keyword[`PACKED`]).to.equal(`7:2`);

	const arsalePr = dataDs.subItems[3];
	expect(arsalePr.name).to.equal(`arsalePr`);
	expect(arsalePr.keyword[`ZONED`]).to.equal(`7:2`);
});

test('fixedfree1', async () => {
	const lines = [
		`      *  Field Definitions.`,
		`      * ~~~~~~~~~~~~~~~~~~~~~~~~`,
		`     D ObjNam          s             10a`,
		`     D ObjLib          s             10a`,
		`     D ObjTyp          s             10a`,
		``,
		`     P Obj_List        B                   Export`,
		`     D Obj_List        PI`,
		`     D    pLibrary                   10A   Const`,
		`     D    pObject                    10A   Const`,
		`     D    pType                      10A   Const`,
		`     D Result          s              5i 0`,
		``,
		`      /Free`,
		``,
		`          exsr $QUSCRTUS;`,
		`          ObjectLib =  pObject + pLibrary;`,
		`          WorkType = pType;`,
		``,
		`          Format = 'OBJL0200';`,
		`          $ListObjects( Userspace : Format : ObjectLib : WorkType);`,
		`          //`,
		`          // Retrive header entry and process the user space`,
		`          //`,
		`          StartPosit = 125;`,
		`          StartLen   = 16;`,
		`          $UserSpace( Userspace : StartPosit : StartLen : GENDS);`,
		``,
		`          StartPosit = OffsetHdr + 1;`,
		`          StartLen = %size(ObjectDS);`,
		``,
		`          Return;`,
		``,
		`          //--------------------------------------------------------`,
		`          // $QUSCRTUS - create userspace`,
		`          //--------------------------------------------------------`,
		`          begsr $QUSCRTUS;`,
		``,
		`             system('DLTOBJ OBJ(QTEMP/LISTOUTQS) OBJTYPE(*USRSPC)');`,
		``,
		`             BytesPrv = 116;`,
		`             Spacename = 'LISTOUTQS';`,
		`             SpaceLib = 'QTEMP';`,
		``,
		`             // Create the user space`,
		`             $CreateSpace( Userspace : SpaceAttr : 4096 :`,
		`                           SpaceVal : SpaceAuth : SpaceText : SpaceRepl:`,
		`                           ErrorDs);`,
		`          endsr;`,
		`      /End-Free`,
		`     P                 E`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.variables.length).to.equal(3);
	expect(cache.variables.find(i => !i.keyword[`CHAR`])).to.be.undefined;

	expect(cache.subroutines.length).to.equal(0);

	expect(cache.procedures.length).to.equal(1);

	const Obj_List = assertFound(cache.find(`Obj_List`), `Obj_List`);
	expect(Obj_List.name).to.equal(`Obj_List`);
	expect(Obj_List.range.start).to.equal(6);
	expect(Obj_List.range.end).to.equal(50);
	expect(Obj_List.position.range.line).to.equal(6);
	expect(Obj_List.keyword[`EXPORT`]).to.equal(true);
	expect(Obj_List.subItems.length).to.equal(3);

	expect(Obj_List.subItems.find(i => !i.keyword[`CHAR`])).to.be.undefined;
	expect(Obj_List.subItems.find(i => !i.keyword[`CONST`])).to.be.undefined;

	const scope = assertScope(Obj_List.scope, `Obj_List`);
	expect(scope.subroutines.length).to.equal(1);
	expect(scope.variables.length).to.equal(1);
});

test('fixed11', async () => {
	const lines = [
		`     D F4DATE          PR`,
		`     D                                1`,
		`     D                               15`,
		`     D                                6    OPTIONS(*NOPASS)`,
		`     D                                1    OPTIONS(*NOPASS)`,
		`      `,
		`     D F4DATEDS        DS                  QUALIFIED`,
		`     D  IOF                           1A`,
		`     D  DATE15A                      15A`,
		`     D  FORMAT                        6A`,
		`     D  VIEW                          1A`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const F4DATE = assertFound(cache.find(`F4DATE`), `F4DATE`);
	expect(F4DATE.subItems.length).to.equal(4);
	expect(F4DATE.range.start).to.equal(0);
	expect(F4DATE.range.end).to.equal(4);

	const parm1 = F4DATE.subItems[0];
	expect(parm1.keyword[`CHAR`]).to.equal(`1`);

	const parm2 = F4DATE.subItems[1];
	expect(parm2.keyword[`CHAR`]).to.equal(`15`);

	const parm3 = F4DATE.subItems[2];
	expect(parm3.keyword[`CHAR`]).to.equal(`6`);
	expect(parm3.keyword[`OPTIONS`]).to.equal(`*NOPASS`);

	const parm4 = F4DATE.subItems[3];
	expect(parm4.keyword[`CHAR`]).to.equal(`1`);
	expect(parm4.keyword[`OPTIONS`]).to.equal(`*NOPASS`);

	const F4DATEDS = assertFound(cache.find(`F4DATEDS`), `F4DATEDS`);
	expect(F4DATEDS.subItems.length).to.equal(4);
	expect(F4DATEDS.range.start).to.equal(6);
	expect(F4DATEDS.range.end).to.equal(10);
});

test('columnFix', async () => {
	const lines = [
		`       Dcl-pr abcd1         Extpgm('ABC049');`,
		`         ParentProductSearch           zoned(11);`,
		`         AllowSelect                   char(1)   Options(*nopass);`,
		`         ReturnItemNumber              zoned(7)  Options(*nopass);`,
		`       end-pr;`,
		`       dcl-pr abcd2    extpgm('ABC039');`,
		`         SelectFlag                  char(1);`,
		`         ReturnProduct               zoned(7);`,
		`         SupplierFilter              zoned(3) options(*nopass);`,
		`         DescriptionFilter           char(20) Options(*nopass);`,
		`       end-pr;`,
		`       dcl-pr abcd3      extpgm('ABC001');`,
		`         ProductZoned                  Zoned(7);`,
		`       end-pr;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.procedures.length).to.equal(3);

	const abcd1 = assertFound(cache.find(`abcd1`), `abcd1`);
	expect(abcd1.range).to.deep.equal({
		start: 0,
		end: 4
	});

	const abcd2 = assertFound(cache.find(`abcd2`), `abcd2`);
	expect(abcd2.range).to.deep.equal({
		start: 5,
		end: 10
	});

	const abcd3 = assertFound(cache.find(`abcd3`), `abcd3`);
	expect(abcd3.range).to.deep.equal({
		start: 11,
		end: 13
	});
});

test('comments1', async () => {
	const lines = [
		`       //=== Prototypes for SRV_MSG routines ========================`,
		`       //============================================================`,
		`     D SndMsgPgmQ      pr                                                       Send Msg to PGM Q`,
		`     D  pMsgQ                        10`,
		`     D  pMsgid                        7`,
		`     D  pMsgFile                     10`,
		`     D  pMsgDta                     512    options(*NOPASS)`,
		`     D                                     Varying`,
		`       //============================================================`,
		`     D ClrMsgPgmQ      pr              N                                        Clear PGM Msg Q`,
		`     D pPgmMsgQ                      10`,
		``,
		`       //============================================================`,
		`     D SndEscMsg       pr                                                       Send ESC Msg`,
		`     D piMsg                        512a   Const Varying`,
		``,
		`       //============================================================`,
		`     D SndInfMsg       pr                                                       Send INF Msg`,
		`     D piMsg                        512a   Const Varying`,
		``,
		`       //============================================================`,
		`     D JobLogMsg       Pr`,
		`     D piMsg                        512a   Value Varying                        Msg to job log`,
		``,
		`       //============================================================`,
		`     D Show            pr                  extpgm('SHOW')                       Show popup msg`,
		`     D piPext                      8192a   Const Varying`,
		`     D piMsgId                        7a   Const options(*NOPASS)`,
		`     d piMsgFile                     21a   Const options(*NOPASS)`,
		``,
		``,
		`       //=== End of Prototypes forSRV_MSG Routines ==================`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.procedures.length).to.equal(6);

	const SndMsgPgmQ = assertFound(cache.find(`SndMsgPgmQ`), `SndMsgPgmQ`);
	expect(SndMsgPgmQ.subItems.length).to.equal(4);
	expect(SndMsgPgmQ.range).to.deep.equal({
		start: 2,
		end: 7
	});

	const ClrMsgPgmQ = assertFound(cache.find(`ClrMsgPgmQ`), `ClrMsgPgmQ`);
	expect(ClrMsgPgmQ.subItems.length).to.equal(1);
	expect(ClrMsgPgmQ.range).to.deep.equal({
		start: 9,
		end: 10
	});

	const SndEscMsg = assertFound(cache.find(`SndEscMsg`), `SndEscMsg`);
	expect(SndEscMsg.subItems.length).to.equal(1);
	expect(SndEscMsg.range).to.deep.equal({
		start: 13,
		end: 14
	});

	const SndInfMsg = assertFound(cache.find(`SndInfMsg`), `SndInfMsg`);
	expect(SndInfMsg.subItems.length).to.equal(1);
	expect(SndInfMsg.range).to.deep.equal({
		start: 17,
		end: 18
	});

	const JobLogMsg = assertFound(cache.find(`JobLogMsg`), `JobLogMsg`);
	expect(JobLogMsg.subItems.length).to.equal(1);
	expect(JobLogMsg.range).to.deep.equal({
		start: 21,
		end: 22
	});

	const Show = assertFound(cache.find(`Show`), `Show`);
	expect(Show.subItems.length).to.equal(3);
	expect(Show.range).to.deep.equal({
		start: 25,
		end: 28
	});
});

test('ranges', async () => {
	const lines = [
		`     D******************************************************************`,
		`     D*Record structure for QUSRJOBI JOBI1000 format`,
		`     D******************************************************************`,
		`     DQUSI1000         DS`,
		`     D*                                             Qwc JOBI1000`,
		`     D QUSBR12                 1      4I 0`,
		`     D*                                             Bytes Return`,
		`     D QUSBA12                 5      8I 0`,
		`     D*                                             Bytes Avail`,
		`     D QUSJN16                 9     18`,
		`     D*                                             Job Name`,
		`     D QUSUN19                19     28`,
		`     D*                                             User Name`,
		`     D QUSJNBR15              29     34`,
		`     D*                                             Job Number`,
		`     D QUSIJID13              35     50`,
		`     D*                                             Int Job ID`,
		`     D QUSJS25                51     60`,
		`     D*                                             Job Status`,
		`     D QUSJT13                61     61`,
		`     D*                                             Job Type`,
		`     D QUSJS26                62     62`,
		`     D*                                             Job Subtype`,
		`     D QUSERVED50             63     64`,
		`     D*                                             Reserved`,
		`     D QUSET01                65     72U 0`,
		`     D*                                             Elapsed Time`,
		`     D QUSTDIOC               73     80U 0`,
		`     D*                                             Total DiskIO Count`,
		`     D QUSADIOC               81     88U 0`,
		`     D*                                             Async DiskIO Count`,
		`     D QUSSDIOC               89     96U 0`,
		`     D*                                             Sync DiskIO Count`,
		`     D QUSIRT                 97    100I 0`,
		`     D*                                             Int Response Time`,
		`     D QUSITC                101    104I 0`,
		`     D*                                             Int Trans Count`,
		`     D QUSCPUUP              105    108I 0`,
		`     D*                                             CPU Used Percent`,
		`     D QUSUUDBP              109    112I 0`,
		`     D*                                             CPU Used DB Percent`,
		`     D QUSCPUUT              113    120U 0`,
		`     D*                                             CPU Used Time`,
		`     D QUSUUDBT              121    128U 0`,
		`     D*                                             CPU Used DB Time`,
		`     D QUSLWT                129    136U 0`,
		`     D*                                             Lock Wait Time`,
		`     D QUSPFC                137    144U 0`,
		`     D*                                             Page Fault Count`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const QUSLWT = assertFound(cache.find(`QUSLWT`), `QUSLWT`);
	expect(QUSLWT.keyword[`UNS`]).to.equal(`20`);

	const QUSUUDBP = assertFound(cache.find(`QUSUUDBP`), `QUSUUDBP`);
	expect(QUSUUDBP.keyword[`INT`]).to.equal(`10`);

	const QUSUN19 = assertFound(cache.find(`QUSUN19`), `QUSUN19`);
	expect(QUSUN19.keyword[`CHAR`]).to.equal(`10`);
});

test('def_ranges', async () => {
	const lines = [
		`      * ********************************************************************/`,
		`      *                                                                    *`,
		`      *  Last Amend No. MIDAS2122          Date 26Jul18    Author ABDN198  *`,
		`      *  Prev Amend No. MIDAS1939          Date 25May18    Author ABDN198  *`,
		`      *  Prev Amend No. MIDAS841           Date 23Jun17    Author ABDN198  *`,
		`      *                                                                    *`,
		`      * ********************************************************************/`,
		`      *                                                                    *`,
		`      *  MIDAS2122  - Added $F4_TYPEMST procedure                          *`,
		`      *  MIDAS1939  - Added $Close_ procedure                              *`,
		`      *  MIDAS841   - Add additional columns                               *`,
		`      *                                                                    *`,
		`      * ********************************************************************/`,
		`     D* -------------------------------------------------------------------`,
		`     D* TYPEMSTPF`,
		`     D* -------------------------------------------------------------------`,
		`     D TYPEMST_T     E Ds                  ExtName(TYPEMSTPF) Qualified Template`,
		`     D`,
		`     D TYPEMST_P       s               *`,
		`     D/IF DEFINED(TYPEMSTPF)`,
		`     D TYPEMST_K     E Ds                  ExtName(TYPEMSTPF: *KEY)`,
		`     D                                     Qualified`,
		`     D TYPEMST_R     E Ds                  ExtName(TYPEMSTPF)`,
		`     D                                     Based(TYPEMST_P)`,
		`     D/ELSEIF DEFINED(TYPEMSTPF_PREFIX)`,
		`     D TYPEMST_K     E Ds                  ExtName(TYPEMSTPF: *KEY)`,
		`     D                                     Prefix('KTM1')`,
		`     D TYPEMST_R     E Ds                  ExtName(TYPEMSTPF)`,
		`     D                                     Based(TYPEMST_P)`,
		`     D                                     Prefix('TM1')`,
		`     D/ELSE`,
		`     D TYPEMST_K     E Ds                  ExtName(TYPEMSTPF: *KEY)`,
		`     D                                     Qualified`,
		`     D TYPEMST_R     E Ds                  ExtName(TYPEMSTPF)`,
		`     D                                     Based(TYPEMST_P)`,
		`     D                                     Qualified`,
		`     D/ENDIF`,
		`     D TYPEMST_Ds    E Ds                  ExtName(TYPEMSTPF)`,
		`     D                                     Qualified`,
		`     D                                     Dim(TYPEMST_Dim)`,
		`     D`,
		`     D TYPEMST_F       Ds                  LikeDs(TYPEMST_T)`,
		`     D* -------------------------------------------------------------------`,
		`     D* Service Program Procedures`,
		`     D* -------------------------------------------------------------------`,
		`     D $Validate_TYPEMST...`,
		`     D                 Pr              n`,
		`     D  $i_Action                     4    Const`,
		`     D  $i_Pointer                     *   Const`,
		`     D`,
		`     D $GetError_TYPEMST...`,
		`     D                 Pr            80a   Varying`,
		`     D  $o_ErrNo                     10i 0 Options(*NoPass: *Omit)`,
		`     D`,
		`     D $GetErrors_TYPEMST...`,
		`     D                 Pr            10i 0`,
		`     D  $o_ErrDs                           likeds($ErrorDs_TYPEMST)`,
		`     D                                     Dim(TYPEMST_Dim)`,
		`     D`,
		`     D* Input Handler`,
		`     D`,
		`     D $SetLL_TYPEMST  Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             Const`,
		`     D                                     likeds(TYPEMST_K)`,
		`     D`,
		`     D $Read_TYPEMST   Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D`,
		`     D $ReadE_TYPEMST  Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             LikeDs(TYPEMST_K)`,
		`     D                                     Const Options(*NoPass)`,
		`     D`,
		`     D $Chain_TYPEMST  Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             LikeDs(TYPEMST_K)`,
		`     D                                     Const Options(*NoPass)`,
		`     D`,
		`     D $CloseI_TYPEMST...`,
		`     D                 Pr`,
		`     D`,
		`     D $Close_TYPEMST...`,
		`     D                 Pr`,
		`     D`,
		`     D $SetGT_TYPEMST  Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             LikeDs(TYPEMST_K)`,
		`     D                                     Const Options(*NoPass)`,
		`     D`,
		`     D $ReadPE_TYPEMST...`,
		`     D                 Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             LikeDs(TYPEMST_K)`,
		`     D                                     Const Options(*NoPass)`,
		`     D`,
		`     D $ReadP_TYPEMST  Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D`,
		`     D $SaveKeys_TYPEMST...`,
		`     D                 Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             LikeDs(TYPEMST_K)`,
		`     D                                     Const Options(*NoPass)`,
		`     D`,
		`     D $Restore_TYPEMST...`,
		`     D                 Pr              n`,
		`     D`,
		`     D* Update Handler`,
		`     D`,
		`     D $CloseU_TYPEMST...`,
		`     D                 Pr`,
		`     D`,
		`     D $Write_TYPEMST  Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             LikeDs(TYPEMST_K)`,
		`     D                                     Const Options(*NoPass)`,
		`     D`,
		`     D $Update_TYPEMST...`,
		`     D                 Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             LikeDs(TYPEMST_K)`,
		`     D                                     Const Options(*NoPass)`,
		`     D`,
		`     D $Delete_TYPEMST...`,
		`     D                 Pr              n`,
		`     D  $i_Pointer                     *   Const`,
		`     D  $i_Key                             LikeDs(TYPEMST_K)`,
		`     D                                     Const Options(*NoPass)`,
		`     D`,
		`     D* SQL Handler`,
		`     D`,
		`     D $SQLRead_TYPEMST...`,
		`     D                 Pr              n`,
		`     D $i_Pointer                      *   Const`,
		`     D $i_Statement                 500a   Const Options(*NoPass: *VarSize)`,
		`     D`,
		`     D $Select_TYPEMST...`,
		`     D                 Pr              n`,
		`     D $o_TYPEMST_Ds                       LikeDs(TYPEMST_R) Dim(TYPEMST_Dim)`,
		`     D $o_TYPEMST_Elem...`,
		`     D                               10i 0`,
		`     D $i_SQLWhere                  200a   Const Options(*NoPass)`,
		`     D $i_SQLOrder                  200a   Const Options(*NoPass)`,
		`     D`,
		`     D $SQLFetch_TYPEMST...`,
		`     D                 Pr              n`,
		`     D $i_Pointer                      *   Const`,
		`     D $i_Procedure                  10a   Const`,
		`     D`,
		`     D $F4_TYPEMST...`,
		`     D                 Pr                  LikeDs(TYPEMST_K)`,
		`     D  $i_Filter                          LikeDs(TYPEMST_F)`,
		`     D                                     Const`,
		`     D  $i_Row                        3s 0 Const Options(*NoPass)`,
		`     D  $i_Col                        3s 0 Const Options(*NoPass)`,
		`     D`,
		`     D $GetFilter_TYPEMST...`,
		`     D                 Pr          5000a   Varying`,
		`     D  $i_Filter                          LikeDs(TYPEMST_F)`,
		`     D                                     Const`,
		`     D* -------------------------------------------------------------------`,
		`     D* Data Structure`,
		`     D* -------------------------------------------------------------------`,
		`     D $ErrorDS_TYPEMST...`,
		`     D                 Ds                  Qualified Dim(TYPEMST_Dim)`,
		`     D  Column                       10a`,
		`     D  Message                      70a`,
		`     D`,
		`     D* -------------------------------------------------------------------`,
		`     D* Constants`,
		`     D* -------------------------------------------------------------------`,
		`     D TYPEMST_FILENAME...`,
		`     D                 c                   'TYPEMSTPF'                          FILENAME`,
		`     D TYPEMST_Dim     c                   100`,
		`     D TYPEMST_IN51    c                   51                                   FILENAME`,
		`     D TYPEMST_IN52    c                   52                                   TYPE`,
		`     D TYPEMST_IN53    c                   53                                   TYPNAME`,
		`     D TYPEMST_IN54    c                   54                                   TYPSNAME`,
		`     D TYPEMST_IN55    c                   55                                   ACTION`,
		`     D TYPEMST_IN56    c                   56                                   PROC1`,
		`     D TYPEMST_IN57    c                   57                                   PROC2`,
		`     D TYPEMST_IN58    c                   58                                   PROC3`,
		`     D`,
		`     /*MIDAS560   ABDN198   */`,
		`     /*MIDAS1939  ABDN198   */`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const TYPEMST_T = assertFound(cache.find(`TYPEMST_T`), `TYPEMST_T`);
	expect(TYPEMST_T.range).to.deep.equal({
		start: 16,
		end: 16
	});

	const TYPEMST_Ds = assertFound(cache.find(`TYPEMST_Ds`), `TYPEMST_Ds`);
	expect(TYPEMST_Ds.range).to.deep.equal({
		start: 37,
		end: 39
	});

	const TYPEMST_F = assertFound(cache.find(`TYPEMST_F`), `TYPEMST_F`);
	expect(TYPEMST_F.range).to.deep.equal({
		start: 41,
		end: 41
	});

	const $ErrorDS_TYPEMST = assertFound(cache.find(`$ErrorDS_TYPEMST`), `$ErrorDS_TYPEMST`);
	expect($ErrorDS_TYPEMST.range).to.deep.equal({
		start: 164,
		end: 167
	});

	const $Validate_TYPEMST = assertFound(cache.find(`$Validate_TYPEMST`), `$Validate_TYPEMST`);
	expect($Validate_TYPEMST.range).to.deep.equal({
		start: 45,
		end: 48
	});
});

test('ctl_opt_fixed', async () => {
	const lines = [
		`     H ALTSEQ(*EXT) CURSYM('$') DATEDIT(*MDY) DATFMT(*MDY/) DEBUG(*YES)`,
		`     H DECEDIT('.') FORMSALIGN(*YES) FTRANS(*SRC) DFTNAME(name)`,
		`     H TIMFMT(*ISO)`,
		`     H COPYRIGHT('(C) Copyright ABC Programming - 1995')`,
		``,
		`     d InType          s             10`,
		``,
		`      *`,
		`      * Date structure for retriving userspace info`,
		`      *`,
		`     d InputDs         DS`,
		`     d  UserSpace              1     20`,
		`     d  SpaceName              1     10`,
		`     d  SpaceLib              11     20`,
		`     d  InpFileLib            29     48`,
		`     d  InpFFilNam            29     38`,
		`     d  InpFFilLib            39     48`,
		`     d  InpRcdFmt             49     58`,
		`     d Worktype        s             10    inz('*OUTQ')`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.variables.length).to.equal(2);
	expect(cache.structs.length).to.equal(1);

	expect(Object.keys(cache.keyword).length).to.equal(11);
	expect(cache.keyword[`FTRANS`]).to.equal(`*SRC`);
	expect(cache.keyword[`DATFMT`]).to.equal(`*MDY/`);
	expect(cache.keyword[`COPYRIGHT`]).to.equal(`'(C) Copyright ABC Programming - 1995'`);
});

test('call_opcode', async () => {
	const lines = [
		`     C     CreateNewBoardBEGSR`,
		`     C                   EVAL      wWinMode = 'T'`,
		`     C                   EVAL      wWinText = *BLANKS`,
		`     C                   EVAL      wWinNumber = 0`,
		`     C                   EVAL      wWinF3 = *OFF`,
		`     C                   CALL      'BBSWINASKR'`,
		`     C                   PARM                    wWinMode`,
		`     C                   PARM                    wWinText`,
		`     C                   PARM                    wWinNumber`,
		`     C                   PARM                    wWinF3`,
		`     C                   IF        wWinF3 = *OFF`,
		`     C                   EVAL      BRDSHT = wWinText`,
		`      * Convert it to Uppercase`,
		`     C     cLo:cUp       XLATE     BRDSHT        BRDSHT`,
		`     C                   EVAL      BRDLNG = BRDSHT`,
		`     C                   EVAL      BRDALV = 99`,
		`     C                   WRITE     RBOARD`,
		`     C                   EXSR      ReLoadSFL`,
		`     C                   ENDIF`,
		`     C                   ENDSR`,
		``
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.subroutines.length).to.equal(1);
	expect(cache.procedures.length).to.equal(1);

	const fixedCall = assertFound(cache.find(`BBSWINASKR`), `BBSWINASKR`);
	expect(fixedCall.name).to.equal(`BBSWINASKR`);
	expect(fixedCall.keyword[`CALL`]).to.equal(true);
});

test('file_keywords', async () => {
	const lines = [
		``,
		`     forder     o    e             disk`,
		`     fdetord    o    e           k disk`,
		`     fTmpdetord uf a e           k disk    EXTDESC('DETORD')`,
		`     f                                     EXTFILE(*EXTDESC)`,
		`     f                                     rename(fdeto:tmprec)`,
		`     ford100d   cf   e             workstn`,
		`     F                                     indds(indds)`,
		`     F                                     sfile(sfl01:rrn01)`,
		`     F                                     Infds(Info)`,
		``,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.files.length).to.equal(4);

	const tmpdetord = assertFound(cache.find(`Tmpdetord`), `Tmpdetord`);
	expect(tmpdetord.keyword[`EXTDESC`]).to.equal(`'DETORD'`);
	expect(tmpdetord.keyword[`EXTFILE`]).to.equal(`*EXTDESC`);
	expect(tmpdetord.keyword[`RENAME`]).to.equal(`fdeto:tmprec`);

	const ord100d = assertFound(cache.find(`ord100d`), `ord100d`);
	expect(ord100d.keyword[`INDDS`]).to.equal(`indds`);
	expect(ord100d.keyword[`SFILE`]).to.equal(`sfl01:rrn01`);
	expect(ord100d.keyword[`INFDS`]).to.equal(`Info`);
});

test('plist_test', async () => {
	const lines = [
		``,
		`     ?*                                                                                       PLPVD`,
		`     ?*  PLPVD  - Calling Plist for prompt/validate module driver                             PLPVD`,
		`     ?*                                                                                       PLPVD`,
		`     ?*  Kaprog - E3A                                                                         PLPVD`,
		`     ?*                                                                                       PLPVD`,
		`     ?*  @PGMID - Program name                                                                PLPVD`,
		`     ?*  @FLN   - Field to prompt/validate on                                                 PLPVD`,
		`     ?*  @SQN   - Sequence number of type of validation/prompt                                PLPVD`,
		`     ?*  @PRMPT - Prompt mode ('Y' or 'N')                                                    PLPVD`,
		`     ?*  CCN    - Communication array                                                         PLPVD`,
		`     ?*  @ERMSG - Error message return field & parms                                          PLPVD`,
		`     ?*  @NUM   - Numeric return field                                                        PLPVD`,
		`     ?*  @CKEY  - Command key used from prompt screen return field                            PLPVD`,
		`     ?*  @PPF   - Prompt performed flag ('Y' or 'N') returned                                 PLPVD`,
		`     ?*  @DSCNTRL      - API Control Fields                                                   PLPVD`,
		`     ?*  @DSSUPER      - API Supervisor Data                                                  PLPVD`,
		`     ?*  @DSINCRM      - API Incremental Mode Control Fields                                  PLPVD`,
		`     ?*  @DSPV         - PV Control Fields                                                    PLPVD`,
		`     ?*  @DLFILTER     - DL Filter Data                                                       PLDLD`,
		`     ?*  @DLLIST       - Array of DL row data                                                 PLDLD`,
		`     ?*  @DLSELECTION  - DL Selected Item                                                     PLDLD`,
		`     ?*                                                                                       PLDLD`,
		`     C     PLPVD         PLIST`,
		`     C                   PARM                    @PGMID           10`,
		`     C                   PARM                    @FLN              6`,
		`     C                   PARM                    @SQN              2 0`,
		`     C                   PARM                    @PRMPT            1`,
		`     C                   PARM                    CCN`,
		`     C     DSEPMS        PARM      DSEPMS        @ERMSG           37`,
		`     C                   PARM                    @NUM             15 0`,
		`     C                   PARM                    @CKEY             2`,
		`     C                   PARM                    @PPF              1`,
		`     C                   PARM                    @DSCNTRL`,
		`     C                   PARM                    @DSSUPER`,
		`     C                   PARM                    @DSINCRM`,
		`     C                   PARM                    @DSPV`,
		`     C                   PARM                    @PVFILTER       256`,
		`     C                   PARM                    @PVLIST        9999`,
		`     C                   PARM                    @PVSELECTION    256`,
		``
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(cache.variables.length).toBe(11);

	const atPGMID = assertFound(cache.find(`@PGMID`), `@PGMID`);
	expect(atPGMID.keyword[`CHAR`]).toBe(`10`);

	const atSON = assertFound(cache.find(`@SQN`), `@SQN`);
	expect(atSON.keyword[`PACKED`]).toBe(`2:0`);

	const atPVSELECTION = assertFound(cache.find(`@PVSELECTION`), `@PVSELECTION`);
	expect(atPVSELECTION.keyword[`CHAR`]).toBe(`256`);
});

test(`range test 2`, async () => {
	const lines = [
		`     D TYPEMST_F       Ds                  LikeDs(TYPEMST_T)`,
		`     D* -------------------------------------------------------------------`,
		`     D* Service Program Procedures`,
		`     D* -------------------------------------------------------------------`,
		`     D $Validate_TYPEMST...`,
		`     D                 Pr              n`,
		`     D  $i_Action                     4    Const`,
		`     D  $i_Pointer                     *   Const`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const TYPEMST_F = assertFound(cache.find(`TYPEMST_F`), `TYPEMST_F`);
	expect(TYPEMST_F.range).to.deep.equal({
		start: 0,
		end: 0
	});
});

test(`test document build up`, async () => {
	const lines = [
		`    H*****************************************************************`,
		`    D*`,
		`    DRESSTR           DS                  INZ`,
		`    D VARNAM                  1     10    INZ('VAR018    ')`,
		`    D PF                     11     11    INZ('F')`,
		`    D ERRMSG                 12     90`,
		`    D EXP                    12     16    INZ('EXP: ')`,
		`    D EXPCOD                 17     21    INZ`,
		`    D RCV                    22     27    INZ(' RCV:')`,
		`    D RECODE                 28     32`,
		`    D TNAME                  92    101    INZ('SQRPGNRUN ')`,
		`    D LIB                   102    111    INZ('SQTEST  ')`,
		`    D FILE                  112    121    INZ('RPGNRSLTS ')`,
		`    D LIBLEN                122    125B 0 INZ(8)`,
		`    D FILLEN                126    129B 0 INZ(10)`,
		`    D*`,
		`    D ACTSQL          S              4  0`,
		`    D CMPCOD          S              4  0`,
		`    D*`,
		`    D DATHV           S             10D   DATFMT(*ISO-) INZ(D'2025-12-10')`,
		`    D CHKDAT          S             10D   DATFMT(*ISO-) INZ(D'2025-12-02')`,
		`    D*`,
		`    C/EXEC SQL`,
		`    C+ WHENEVER SQLERROR CONTINUE`,
		`    C/END-EXEC`,
		`    C*`,
		`    C*****************************************************************`,
		`    C*`,
		`    C*****************************************************************`,
		`    C*`,
		`    C                   MOVEL     'VAR018'      VARNAM`,
		`    C                   Z-ADD     -180          CMPCOD`,
		`    C*`,
	].join(`\n`);

	let document = ``;

	for (let c of lines.split(``)) {
		document += c;
		await parser.getDocs(uri, document, { ignoreCache: true, withIncludes: true, collectReferences: true });
	}
});

test('subroutine with C spec definitions', async () => {
	const lines = [
		`0005 D NY              S              3  0 DIM(12) CTDATA PERRCD(12) ASCEND     NORMAL YEARS`,
		`0006 D LY              S              3  0 DIM(12) CTDATA PERRCD(12) ASCEND     LEAP YEARS`,
		`     C* parameters to program`,
		`     C     *ENTRY        PLIST`,
		`     C                   PARM                    PDATE             6 0          input`,
		`     C                   PARM                    PJDATE            6 0          output`,
		``,
		`0033 C                   MOVE      PDATE         DATE              6 0`,
		`0034 C                   EXSR      SRCJUL`,
		`0035 C                   MOVE      JDATE6        PJDATE           `,
		`0036 C                   MOVE      '1'           *INLR`,
		`0041 C****************************************************************`,
		`0042 C*                                                              *`,
		`0043 C* Routine to calculate a Julian Date from a \`MMDDYY\` date      *`,
		`0044 C*                                                              *`,
		`     C*   JULIAN DATE FORMAT:                                        *`,
		`     C*       POS 1 - century 1 = 1900s, 2 = 2000s                   *`,
		`     C*       POS 2-3 - two digit year                               *`,
		`0045 C*       POS 4-6 - number of days in the current year           *`,
		`0044 C*                                                              *`,
		`0046 C*   Uses compile time arrays 'LY' abd 'NY' for days of the     *`,
		`0047 C*   year before the indexed month for leap years vs normal yrs *`,
		`0048 C*                                                              *`,
		`0049 C* DATE TO BE CALCULATED FROM MUST BE PASSED TO THIS            *`,
		`0050 C*  ROUTINE VIA A 6 BYTE FIELD NAMED 'DATE' WITH FORMAT 'MMDDYR'*`,
		`0051 C*     THIS ROUTINE WILL RETURN A 6 BYTE FIELD NAMED 'JDATE'    *`,
		`0052 C*                                                              *`,
		`0053 C* OTHER FIELDS USED BY THIS ROUTINE ARE.                       *`,
		`0054 C*   - DAY1 - DAYS1 - MODAY - MO1 - YEAR1 - X -                 *`,
		`0055 C*                                                              *`,
		`0056 C* INDICATORS USED BY THIS ROUTINE ARE.                         *`,
		`0057 C*    - 80 -                                                    *`,
		`0058 C*                                                              *`,
		`0059 C     SRCJUL        BEGSR                                                            *`,
		`0060 C                   MOVEL     DATE          MODAY             4 0                    *`,
		`0061 C                   MOVE      DATE          YEAR1             2 0                    *`,
		`0062 C                   MOVEL     MODAY         MO1               2 0                    *`,
		`0063 C                   MOVE      MODAY         DAY1              2 0                    *`,
		`0064 C     YEAR1         DIV       4             X                 2 0                    *`,
		`0065 C                   MVR                     X                        80     LEAP YEAR*`,
		`0066 C   80LY(MO1)       ADD       DAY1          DAYS1             5 0                    *`,
		`0067 C  N80NY(MO1)       ADD       DAY1          DAYS1                                    *`,
		`0068 C                   MOVE      DAYS1         JDATE             5 0                    *`,
		`0069 C                   MOVEL     YEAR1         JDATE                                    *`,
		`     C                   EXSR      SRCEN`,
		`0068 C                   MOVE      DAYS1         JDATE6            6 0                    *`,
		`0069 C                   MOVEL     YEAR3         JDATE6                                   *`,
		`0070 C                   ENDSR                                                            *`,
		`0071 C*                                                              *`,
		`0072 C****************************************************************`,
		`     C*-------------------------------------------------------------------`,
		`GDG  C*--    CALCULATE CENTURY FROM FIELD YEAR1                        ---`,
		`0059 C     SRCen         BEGSR                                                            *`,
		`GDG  C     YEAR1         COMP      40                                   8383              *`,
		`GDG  C   83              MOVE      2             YRCEN             1 0                    *`,
		`GDG  C   83              MOVE      20            YRSTR             2 0                    *`,
		`GDG  C  N83              MOVE      1             YRCEN             1 0                    *`,
		`GDG  C  N83              MOVE      19            YRSTR             2 0                    *`,
		`GDG  C                   MOVE      YEAR1         YEAR3             3 0`,
		`GDG  C                   MOVEL     YRCEN         YEAR3`,
		`GDG  C                   SETOFF                                       83`,
		`GDG  C                   ENDSR                                                            *`,
		`     C****************************************************************`,
		`**  COMPILE TIME ARRAY WITH NORMAL YEAR DATA`,
		`000031059090120151181212243273304334`,
		`**  COMPILE TIME DATA FOR LEAP YEARS`,
		`000031060091121152182213244274305335 `,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, collectReferences: true }));

	expect(cache.subroutines.length).toBe(2);
	expect(cache.variables.length).toBe(16);

	const SRCJUL = assertFound(cache.find(`SRCJUL`), `SRCJUL`);
	expect(SRCJUL).toBeDefined();
	expect(SRCJUL.references.length).toBe(2);
});

test('f spec range', async () => {
	const lines = [
		``,
		`      //---------------------------------------------------------------*`,
		``,
		`     Fdepts     CF   E             WorkStn Sfile(SFLDta:Rrn)`,
		`     F                                     IndDS(WkStnInd)`,
		`     F                                     InfDS(fileinfo)`,
		``,
		`          Dcl-S Exit Ind Inz(*Off);`,
		``,
		`          Dcl-S Rrn          Zoned(4:0) Inz;`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: false }));
	expect(cache.files.length).to.equal(1);

	const depts = assertFound(cache.find(`depts`), `depts`);
	expect(depts).toBeDefined();
	expect(depts.keyword[`SFILE`]).to.equal(`SFLDta:Rrn`);
	expect(depts.keyword[`INDDS`]).to.equal(`WkStnInd`);
	expect(depts.keyword[`INFDS`]).to.equal(`fileinfo`);
	expect(depts.range).to.deep.equal({
		start: 3,
		end: 5
	});
});

test('multiline procedure names', async () => {
	const lines = [
		`      * Procedure (abcTest)`,
		`     Pabc...`,
		`     PTest             B                   Export`,
		`     Ddnasdhhfhbd     PI`,
		`     P                 E`,
		``,
		`      * Procedure (abcxyzTest)`,
		`     Pabc...`,
		`     Pxyz...`,
		`     PTest             B                   Export`,
		`     Ddnasdhhfhbd     PI`,
		`     P                 E`,
		``,
		``,
		`      * Procedure (Test)`,
		`     PTest...          B                   Export`,
		`     Ddnasdhhfhbd     PI`,
		`     P                 E`,
		``,
		``,
		`      * Procedure (Test)`,
		`     PTestA            B                   Export`,
		`     Ddnasdhhfhbd     PI`,
		`     P                 E`,
	];

	const cache = assertCache(await parser.getDocs(uri, lines.join(`\n`), { ignoreCache: true, withIncludes: true }));
	expect(cache.procedures.length).to.equal(4);
	expect(cache.procedures[0].name).to.equal(`abcTest`);
	expect(cache.procedures[2].name).to.equal(`Test`);
	expect(cache.procedures[3].name).to.equal(`TestA`);

	const abcxyzTest = assertFound(cache.find(`abcxyzTest`), `abcxyzTest`);
	expect(abcxyzTest.name).to.equal(`abcxyzTest`);

	const procRange = abcxyzTest.range;
	expect(lines[procRange.start!]).to.equal(`     Pabc...`);
	expect(lines[procRange.end!]).to.equal(`     P                 E`);
});

test('incorrect range on prototypes and procedures (#412)', async () => {
	const lines = [
		``,
		`     H NoMain`,
		`      *****************************************************************`,
		`     FSCOOBYFM  CF   E             WorkStn SFile(OOPPS:SCOOPS)`,
		`     F                                     InfDS(INFDS) USROPN`,
		``,
		`     D Type            S              1S 0`,
		`     D PTitle          S             40`,
		`      ******************************************`,
		`     DSCO000           PR            34`,
		`     D                               40`,
		``,
		`     PSCO000           B                   Export`,
		`     DSCO000           PI            34`,
		`     D PTitle                        40`,
		`      ******************************************`,
		`     D jgvb            S              4  0 Dim(1)`,
		`     D gtdc            S              1    Dim(1)`,
		`     D ditn            S              1    Dim(1)`,
		`     D mgur            S              1    Dim(1)`,
		`     D dfgx            S              4  0 Dim(1)`,
		`     D G               S              1  0 Inz(1)`,
		`      ******************************************`,
		``,
		`        dsply 'this is awesome';`,
		` `,
		`      ******************************************`,
		`     P                 E`,
		`      ******************************************`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { withIncludes: true, ignoreCache: true }));

	const procedures = cache.procedures;
	expect(procedures.length).toBe(2);
	expect(procedures[0].name).toBe('SCO000');
	expect(procedures[0].prototype).toBe(true);

	expect(procedures[1].name).toBe('SCO000');
	expect(procedures[1].prototype).toBe(false);

	const prRange = procedures[0].range;
	const procRange = procedures[1].range;

	expect(prRange.start).to.deep.equal(prRange.end! - 1);
	expect(procRange.start).toBeGreaterThan(prRange.end!);
	expect(procRange.end).toBeGreaterThan(procRange.start!);
});

test('missing subroutines #443', async () => {
	const lines = [
		`     C     PROCRC        BEGSR`,
		`     C*`,
		`     C                   ENDSR`,
		`     C**************************`,
		`     C     ADDSUB        BEGSR`,
		`     C                   MOVE      #4XDSP        XHXDSP                         O/G LINE`,
		`******* USE CLASS CODE FROM OVERRIDDEN CLASS!`,
		`     C     LDACL         IFEQ      'B'`,
		`     C                   ENDIF`,
		`     C*`,
		`     C                   ENDSR`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { withIncludes: true, ignoreCache: true }));

	expect(cache).toBeDefined();

	const subroutines = cache.subroutines;
	expect(subroutines.length).toBe(2);
	expect(subroutines[0].name).toBe('PROCRC');
	expect(subroutines[1].name).toBe('ADDSUB');
});

test(`*LIKE DEFINE with length adjustment`, async () => {
	const lines = [
		`     FEMPLOYEE  IF   E           K DISK`,
		`     D wkName          S             10`,
		`     C                   Z-ADD     0             wkTot             9 2`,
		`     C     *LIKE         DEFINE    SALARY        BIGSAL           +5`,
		`     C     *LIKE         DEFINE    SALARY        SAMESAL`,
		`     C     *LIKE         DEFINE    SALARY        SMALSAL          -2`,
		`     C     *LIKE         DEFINE    wkName        LONGNAME         +3`,
		`     C     *LIKE         DEFINE    wkTot         WKTOT2           +1`,
		`     C     *LIKE         DEFINE    LATERFLD      LATERW           +5`,
		`     C                   Z-ADD     0             LATERFLD         10 4`,
		`     C                   EVAL      BIGSAL = SALARY * 2`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true, collectReferences: true }));

	const salary = assertFound(cache.find(`SALARY`), `SALARY`);
	expect(salary.keyword[`PACKED`]).toBe(`9:2`);

	const bigSal = assertFound(cache.find(`BIGSAL`), `BIGSAL`);
	expect(bigSal.keyword[`CHAR`]).toBeUndefined();
	expect(bigSal.keyword[`PACKED`]).toBe(`14:2`);
	expect(bigSal.references.length).toBe(2);

	const sameSal = assertFound(cache.find(`SAMESAL`), `SAMESAL`);
	expect(sameSal.keyword[`PACKED`]).toBe(`9:2`);

	const smalSal = assertFound(cache.find(`SMALSAL`), `SMALSAL`);
	expect(smalSal.keyword[`PACKED`]).toBe(`7:2`);

	const longName = assertFound(cache.find(`LONGNAME`), `LONGNAME`);
	expect(longName.keyword[`CHAR`]).toBe(`13`);

	const wkTot2 = assertFound(cache.find(`WKTOT2`), `WKTOT2`);
	expect(wkTot2.keyword[`PACKED`]).toBe(`10:2`);

	// Referenced field is defined after the *LIKE DEFINE: resolved at the end of the parse
	const laterW = assertFound(cache.find(`LATERW`), `LATERW`);
	expect(laterW.keyword[`PACKED`]).toBe(`15:4`);
});

test(`*LIKE DEFINE chained through a pending *LIKE DEFINE`, async () => {
	const lines = [
		`     C     *LIKE         DEFINE    LATER         BFLD             +2`,
		`     C                   Z-ADD     0             LATER             5 0`,
		`     C     *LIKE         DEFINE    BFLD          CFLD             +3`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const bFld = assertFound(cache.find(`BFLD`), `BFLD`);
	expect(bFld.keyword[`PACKED`]).toBe(`7:0`);

	// BFLD was still pending when CFLD was declared: CFLD must keep BFLD's +2 as well as its own +3
	const cFld = assertFound(cache.find(`CFLD`), `CFLD`);
	expect(cFld.keyword[`PACKED`]).toBe(`10:0`);
});

test(`*LIKE DEFINE numeric format and varying fields`, async () => {
	const lines = [
		`     H   DFTACTGRP(*NO) ACTGRP(*CALLER) OPTION(*SRCSTMT:*NODEBUGIO)`,
		``,
		`     D zoner           S              3S 2`,
		`     D packer          S              7P 2`,
		`     D varch           S             10A   Varying`,
		`     D char            S             12A`,
		`     D flt             S              8F`,
		`     D`,
		`     C     *LIKE         DEFINE    zoner         NewZone1         +3`,
		`     C     *LIKE         DEFINE    packer        NewPacked1       +7`,
		`     C     *LIKE         DEFINE    zoner         NewZone2`,
		`     C     *LIKE         DEFINE    packer        NewPacked2`,
		`     C     *LIKE         DEFINE    varch         NewVar`,
		`     C     *LIKE         DEFINE    char          NewChar`,
		`     C     *LIKE         DEFINE    flt           NewFlt`,
		`     C                   MOVE      *ON           *INLR`,
		`     C                   return`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	// Standalone numeric fields defined by *LIKE DEFINE are packed
	const newZone1 = assertFound(cache.find(`NewZone1`), `NewZone1`);
	expect(newZone1.keyword).toEqual({ PACKED: `6:2` });

	const newPacked1 = assertFound(cache.find(`NewPacked1`), `NewPacked1`);
	expect(newPacked1.keyword).toEqual({ PACKED: `14:2` });

	const newZone2 = assertFound(cache.find(`NewZone2`), `NewZone2`);
	expect(newZone2.keyword).toEqual({ PACKED: `3:2` });

	const newPacked2 = assertFound(cache.find(`NewPacked2`), `NewPacked2`);
	expect(newPacked2.keyword).toEqual({ PACKED: `7:2` });

	// The length entry of a varying field excludes the 2-byte length prefix
	const varch = assertFound(cache.find(`varch`), `varch`);
	expect(varch.keyword[`VARCHAR`]).toBe(`10`);

	// A varying field cannot be the source of *LIKE DEFINE (RNF7562): no type is given
	const newVar = assertFound(cache.find(`NewVar`), `NewVar`);
	expect(newVar.keyword).toEqual({});

	const newChar = assertFound(cache.find(`NewChar`), `NewChar`);
	expect(newChar.keyword).toEqual({ CHAR: `12` });

	// A float field cannot be the source of *LIKE DEFINE either (RNF7546)
	const flt = assertFound(cache.find(`flt`), `flt`);
	expect(flt.keyword[`FLOAT`]).toBe(`8`);
	const newFlt = assertFound(cache.find(`NewFlt`), `NewFlt`);
	expect(newFlt.keyword).toEqual({});
});

test(`*LIKE DEFINE completes an untyped data structure subfield as zoned`, async () => {
	// Matches the compiler cross-reference: SUBFLD S(8,2), SAMEZ S(7,2), DIFFCH A(10) (RNF0515)
	const lines = [
		`     H DFTACTGRP(*NO) ACTGRP(*CALLER)`,
		`     D packer          S              7P 2`,
		`     D myDs            DS`,
		`     D  subFld`,
		`     D  sameZ                         7S 2`,
		`     D  diffCh                       10A`,
		`     C     *LIKE         DEFINE    packer        subFld           +1`,
		`     C     *LIKE         DEFINE    packer        sameZ`,
		`     C     *LIKE         DEFINE    packer        diffCh`,
		`     C                   SETON                                        LR`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const myDs = assertFound(cache.find(`myDs`), `myDs`);

	// A subfield declared without a type gets it from *LIKE DEFINE, in zoned format
	const subFld = assertFound(myDs.subItems.find(sub => sub.name === `subFld`), `subFld`);
	expect(subFld.keyword).toEqual({ ZONED: `8:2` });

	// A subfield fully defined on the D-spec keeps its format
	const sameZ = assertFound(myDs.subItems.find(sub => sub.name === `sameZ`), `sameZ`);
	expect(sameZ.keyword).toEqual({ ZONED: `7:2` });

	// A conflicting data type is a compile error (RNF0515) that defaults to the previous definition
	const diffCh = assertFound(myDs.subItems.find(sub => sub.name === `diffCh`), `diffCh`);
	expect(diffCh.keyword).toEqual({ CHAR: `10` });
});

test(`*LIKE DEFINE of integer and binary fields`, async () => {
	// Matches the compiler cross-reference: NEWINT P(10,0), NEWUNS P(5,0), NEWBIN P(9,0), NEWINTP P(12,0)
	const lines = [
		`     H DFTACTGRP(*NO) ACTGRP(*CALLER)`,
		`     D intFld          S             10I 0`,
		`     D unsFld          S              5U 0`,
		`     D binFld          S              9B 0`,
		`     C     *LIKE         DEFINE    intFld        NewInt`,
		`     C     *LIKE         DEFINE    unsFld        NewUns`,
		`     C     *LIKE         DEFINE    binFld        NewBin`,
		`     C     *LIKE         DEFINE    intFld        NewIntP          +2`,
		`     C                   SETON                                        LR`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	expect(assertFound(cache.find(`NewInt`), `NewInt`).keyword).toEqual({ PACKED: `10:0` });
	expect(assertFound(cache.find(`NewUns`), `NewUns`).keyword).toEqual({ PACKED: `5:0` });
	expect(assertFound(cache.find(`NewBin`), `NewBin`).keyword).toEqual({ PACKED: `9:0` });
	expect(assertFound(cache.find(`NewIntP`), `NewIntP`).keyword).toEqual({ PACKED: `12:0` });
});

test(`*LIKE DEFINE resolves factor 2 in the subprocedure scope`, async () => {
	const lines = [
		`     H NOMAIN`,
		`     D Base            S              5A`,
		`     P MyProc          B`,
		`     D Base            S             15A`,
		`     C     *LIKE         DEFINE    Base          Copy             +2`,
		`     P                 E`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const myProc = assertFound(cache.find(`MyProc`), `MyProc`);
	const copy = assertFound(myProc.scope?.find(`Copy`), `Copy`);
	expect(copy.keyword).toEqual({ CHAR: `17` });
	expect(cache.find(`Copy`)).toBeUndefined();
});

test(`*LIKE DEFINE follows a global LIKE in the global scope`, async () => {
	const lines = [
		`     H NOMAIN`,
		`     D Base            S              5A`,
		`     D AliasFld        S                   LIKE(Base)`,
		`     P MyProc          B`,
		`     D Base            S             15A`,
		`     C     *LIKE         DEFINE    AliasFld      Copy_P           +2`,
		`     C     *LIKE         DEFINE    LaterFld      Later_P          +2`,
		`     P                 E`,
		`     D LaterFld        S                   LIKE(Base)`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const myProc = assertFound(cache.find(`MyProc`), `MyProc`);
	const copy = assertFound(myProc.scope?.find(`Copy_P`), `Copy_P`);
	expect(copy.keyword).toEqual({ CHAR: `7` });
	const later = assertFound(myProc.scope?.find(`Later_P`), `Later_P`);
	expect(later.keyword).toEqual({ CHAR: `7` });
});

test(`VARYING length in from/to notation excludes the length prefix`, async () => {
	const lines = [
		`     D myDs            DS`,
		`     D  vFrom                  1     12A   Varying`,
		`     D  vLen                         10A   Varying`,
		`     D  cFrom                 13     22A`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	const myDs = assertFound(cache.find(`myDs`), `myDs`);
	// From/to positions include the 2-byte length prefix, a length entry does not
	expect(assertFound(myDs.subItems.find(sub => sub.name === `vFrom`), `vFrom`).keyword[`VARCHAR`]).toBe(`10`);
	expect(assertFound(myDs.subItems.find(sub => sub.name === `vLen`), `vLen`).keyword[`VARCHAR`]).toBe(`10`);
	expect(assertFound(myDs.subItems.find(sub => sub.name === `cFrom`), `cFrom`).keyword[`CHAR`]).toBe(`10`);
});

test(`*LIKE DEFINE of a field already defined with a length adjustment`, async () => {
	const lines = [
		`     H NOMAIN`,
		`     D wkName          S             10`,
		`     C     *LIKE         DEFINE    wkName        Adj1             +3`,
		`     C     *LIKE         DEFINE    Adj1          Adj2             +2`,
		`     C     *LIKE         DEFINE    Adj2          Adj3             -4`,
		`     C                   Z-ADD     0             wkAmt             7 2`,
		`     C     *LIKE         DEFINE    wkAmt         AmtA             +2`,
		`     C     *LIKE         DEFINE    AmtA          AmtB             +1`,
		`     C     *LIKE         DEFINE    AmtB          AmtC`,
		`     P MyProc          B`,
		`     C     *LIKE         DEFINE    Adj1          LocAdj           +1`,
		`     P                 E`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	// Each adjustment applies to the length of the field it references, adjustments included
	expect(assertFound(cache.find(`Adj1`), `Adj1`).keyword).toEqual({ CHAR: `13` });
	expect(assertFound(cache.find(`Adj2`), `Adj2`).keyword).toEqual({ CHAR: `15` });
	expect(assertFound(cache.find(`Adj3`), `Adj3`).keyword).toEqual({ CHAR: `11` });
	expect(assertFound(cache.find(`AmtA`), `AmtA`).keyword).toEqual({ PACKED: `9:2` });
	expect(assertFound(cache.find(`AmtB`), `AmtB`).keyword).toEqual({ PACKED: `10:2` });
	expect(assertFound(cache.find(`AmtC`), `AmtC`).keyword).toEqual({ PACKED: `10:2` });

	// A subprocedure can reference a global field defined with an adjustment
	const myProc = assertFound(cache.find(`MyProc`), `MyProc`);
	expect(assertFound(myProc.scope?.find(`LocAdj`), `LocAdj`).keyword).toEqual({ CHAR: `14` });
});

test(`*LIKE DEFINE of every factor 2 data type`, async () => {
	// Verification program compiled on IBM i (V7R5 cross-reference): RNF7562 for the varying fields,
	// RNF7546 for float, RNF7587 for the object (all **UNDEF**), and no DEFINE diagnostic for the other 14 cases.
	// Numeric results are P(n,d), SRCSTAMP/NEWSTAMP are Z(26) and NEWPROCPTR is *(16) PROCPTR
	const lines = [
		`     H DFTACTGRP(*NO) ACTGRP(*NEW)`,
		`     D* LIKETEST - Compile only. Some DEFINE errors are expected.`,
		`     D* COZTEST/QRPGLESRC(DATATYPES) host test, 2026-12-22.`,
		`     D* RNF7562 on 31, 33, 35. RNF7546 on 41. RNF7587 on 48.`,
		`     D* No DEFINE diagnostic on the other 14 cases.`,
		`     D* Factor 2 sources. Each Src field has one New result below.`,
		`     D SrcChar         S             12A`,
		`     D SrcVarChar      S             12A   VARYING`,
		`     D SrcGraph        S             12G`,
		`     D SrcVarGraph     S             12G   VARYING`,
		`     D SrcUcs2         S             12C`,
		`     D SrcVarUcs2      S             12C   VARYING`,
		`     D SrcPacked       S              9P 2`,
		`     D SrcZoned        S              9S 2`,
		`     D SrcBinDec       S              9B 2`,
		`     D SrcInt          S             10I 0`,
		`     D SrcUns          S             10U 0`,
		`     D SrcFloat        S              8F`,
		`     D SrcInd          S               N`,
		`     D SrcDate         S               D`,
		`     D SrcTime         S               T`,
		`     D SrcStamp        S               Z`,
		`     D SrcPtr          S               *`,
		`     D SrcProcPtr      S               *   PROCPTR`,
		`     D SrcObject       S               O   CLASS(*JAVA:'java.lang.String')`,
		``,
		`     C                   MOVE      *ON           *INLR`,
		``,
		`     C* No length adjustments. Check each result in the listing.`,
		`     C     *LIKE         DEFINE    SrcChar       NewChar`,
		`     C     *LIKE         DEFINE    SrcVarChar    NewVarChar`,
		`     C     *LIKE         DEFINE    SrcGraph      NewGraph`,
		`     C     *LIKE         DEFINE    SrcVarGraph   NewVarGraph`,
		`     C     *LIKE         DEFINE    SrcUcs2       NewUcs2`,
		`     C     *LIKE         DEFINE    SrcVarUcs2    NewVarUcs2`,
		`     C     *LIKE         DEFINE    SrcPacked     NewPacked`,
		`     C     *LIKE         DEFINE    SrcZoned      NewZoned`,
		`     C     *LIKE         DEFINE    SrcBinDec     NewBinDec`,
		`     C     *LIKE         DEFINE    SrcInt        NewInt`,
		`     C     *LIKE         DEFINE    SrcUns        NewUns`,
		`     C     *LIKE         DEFINE    SrcFloat      NewFloat`,
		`     C     *LIKE         DEFINE    SrcInd        NewInd`,
		`     C     *LIKE         DEFINE    SrcDate       NewDate`,
		`     C     *LIKE         DEFINE    SrcTime       NewTime`,
		`     C     *LIKE         DEFINE    SrcStamp      NewStamp`,
		`     C     *LIKE         DEFINE    SrcPtr        NewPtr`,
		`     C     *LIKE         DEFINE    SrcProcPtr    NewProcPtr`,
		`     C     *LIKE         DEFINE    SrcObject     NewObject`,
		`     C                   SETON                                        LR`,
		`     C                   RETURN`
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const newField = (name: string) => assertFound(cache.find(`New${name}`), `New${name}`).keyword;

	expect(newField(`Char`)).toEqual({ CHAR: `12` });
	expect(newField(`Graph`)).toEqual({ GRAPH: `12` });
	expect(newField(`Ucs2`)).toEqual({ UCS2: `12` });
	expect(newField(`Packed`)).toEqual({ PACKED: `9:2` });
	expect(newField(`Zoned`)).toEqual({ PACKED: `9:2` });
	expect(newField(`BinDec`)).toEqual({ PACKED: `9:2` });
	expect(newField(`Int`)).toEqual({ PACKED: `10:0` });
	expect(newField(`Uns`)).toEqual({ PACKED: `10:0` });
	expect(newField(`Ind`)).toEqual({ IND: true });
	expect(newField(`Date`)).toEqual({ DATE: true });
	expect(newField(`Time`)).toEqual({ TIME: true });
	// Without a length entry the timestamp has the default length, Z(26)
	expect(assertFound(cache.find(`SrcStamp`), `SrcStamp`).keyword).toEqual({ TIMESTAMP: true });
	expect(newField(`Stamp`)).toEqual({ TIMESTAMP: true });
	expect(newField(`Ptr`)).toEqual({ POINTER: true });
	expect(newField(`ProcPtr`)).toEqual({ POINTER: true, PROCPTR: true });
	// Same keyword order as the referenced field, so the outline shows the same description
	const srcProcPtr = assertFound(cache.find(`SrcProcPtr`), `SrcProcPtr`).keyword;
	expect(Object.keys(newField(`ProcPtr`))).toEqual(Object.keys(srcProcPtr));

	// Rejected by the compiler: the result field is left without a type
	expect(assertFound(cache.find(`SrcVarUcs2`), `SrcVarUcs2`).keyword[`VARUCS2`]).toBe(`12`);
	for (const name of [`VarChar`, `VarGraph`, `VarUcs2`, `Float`, `Object`]) {
		expect(newField(name)).toEqual({});
	}
});

test(`*LIKE DEFINE inherits date and time formats but not the CCSID`, async () => {
	// Matches the compiler cross-reference (V7R5): NEWDMY D(8*DMY/), NEWMDYSL D(8*MDY/), NEWHMS T(8*HMS:),
	// NEWUSA T(8*USA:), NEWUCSC C(12) CCSID(13488) (module default), NEWCHARC A(12)
	const lines = [
		`     H DFTACTGRP(*NO) ACTGRP(*NEW)`,
		`     D SrcDmy          S               D   DATFMT(*DMY)`,
		`     D SrcMdySl        S               D   DATFMT(*MDY/)`,
		`     D SrcHms          S               T   TIMFMT(*HMS:)`,
		`     D SrcUsa          S               T   TIMFMT(*USA)`,
		`     D SrcUcsC         S             12C   CCSID(1200)`,
		`     D SrcCharC        S             12A   CCSID(37)`,
		`     C     *LIKE         DEFINE    SrcDmy        NewDmy`,
		`     C     *LIKE         DEFINE    SrcMdySl      NewMdySl`,
		`     C     *LIKE         DEFINE    SrcHms        NewHms`,
		`     C     *LIKE         DEFINE    SrcUsa        NewUsa`,
		`     C     *LIKE         DEFINE    SrcUcsC       NewUcsC`,
		`     C     *LIKE         DEFINE    SrcCharC      NewCharC`,
		`     C                   SETON                                        LR`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));
	const keywordOf = (name: string) => assertFound(cache.find(name), name).keyword;

	for (const name of [`Dmy`, `MdySl`, `Hms`, `Usa`]) {
		// Same keywords, in the same order, so the outline describes both fields the same way
		expect(Object.entries(keywordOf(`New${name}`))).toEqual(Object.entries(keywordOf(`Src${name}`)));
	}
	expect(keywordOf(`NewDmy`)).toEqual({ DATFMT: `*DMY`, DATE: true });
	expect(keywordOf(`NewUsa`)).toEqual({ TIMFMT: `*USA`, TIME: true });

	expect(keywordOf(`NewUcsC`)).toEqual({ UCS2: `12` });
	expect(keywordOf(`NewCharC`)).toEqual({ CHAR: `12` });
});


test(`*LIKE DEFINE follows LIKE chains of any length`, async () => {
	const lines = [
		`     D Base            S              5A`,
		`     D A1              S                   LIKE(Base)`,
		...Array.from({ length: 9 }, (_, i) => `     D ${`A${i + 2}`.padEnd(16)}S                   LIKE(A${i + 1})`),
		`     C     *LIKE         DEFINE    A4            New4             +2`,
		`     C     *LIKE         DEFINE    A5            New5             +2`,
		`     C     *LIKE         DEFINE    A10           New10            +2`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	for (const name of [`New4`, `New5`, `New10`]) {
		expect(assertFound(cache.find(name), name).keyword).toEqual({ CHAR: `7` });
	}
});

test(`*LIKE DEFINE stops on circular LIKE references`, async () => {
	const lines = [
		`     D SelfRef         S                   LIKE(SelfRef)`,
		`     D LoopA           S                   LIKE(LoopB)`,
		`     D LoopB           S                   LIKE(LoopA)`,
		`     C     *LIKE         DEFINE    SelfRef       NewSelf          +2`,
		`     C     *LIKE         DEFINE    LoopA         NewLoop`,
	].join(`\n`);

	const cache = assertCache(await parser.getDocs(uri, lines, { ignoreCache: true, withIncludes: true }));

	// No base type to take: the reference is left as is
	expect(assertFound(cache.find(`NewSelf`), `NewSelf`).keyword).toEqual({ LIKE: `SelfRef` });
	expect(assertFound(cache.find(`NewLoop`), `NewLoop`).keyword).toEqual({ LIKE: `LoopA` });
});
