unit Test.BoldPMTransactionGuards;

{ Transaction guards in the SQL persistence mappers.

  PMCreate, PMUpdate and PMDelete write to several tables and must refuse to
  run outside a database transaction, and TBoldSystemSQLMapper.StartTransaction
  must raise when the database still reports no transaction afterwards.
  Without these guards a failure half-way through a save leaves the rows of the
  earlier statements committed - the dangling BOLD_ID corruption.

  Shared between DUnitX and FPCUnit. The guard fixture runs on dmUndoRedo
  (FireDAC under Delphi, Zeos under Free Pascal); the StartTransaction fixture
  uses a hand-written fake database, as Delphi-Mocks needs Delphi's extended
  RTTI. The lost-transaction fixture (#38) runs on dmUndoRedo as well. }

interface

uses
  SysUtils,
  Classes,
  BoldTestFramework,
  BoldBase,
  BoldDBInterfaces,
  BoldSQLDatabaseConfig,
  BoldId,
  BoldFreeStandingValues,
  BoldPMappersSQL,
  BoldPMappersDefault;

type
  TGuardedCall = procedure of object;

  { Calls the object mapper's PM methods directly on the SQLite test database
    with no transaction open. }
  {$IFNDEF FPC}
  [Category('PMapper')]
  {$ENDIF}
  TTestBoldPMTransactionGuards = class(TBoldTestCase)
  strict private
    // What the guarded calls work on; Free Pascal 3.2.2 has no anonymous
    // methods, so the calls are methods and their arguments fields.
    fObjectMapper: TBoldObjectDefaultMapper;
    fObjectIdList: TBoldObjectIdList;
    fTranslationList: TBoldIDTranslationList;
    fValueSpace: TBoldFreeStandingValueSpace;
    function SystemMapper: TBoldSystemSQLMapper;
    function ObjectMapperByName(const aClassName: string): TBoldObjectDefaultMapper;
    procedure EnsureNoTransaction;
    procedure AssertRaisesNotInTransaction(aCall: TGuardedCall; const aOperation: string);
    procedure CallPMCreate;
    procedure CallPMUpdate;
    procedure CallPMDelete;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestPMCreateRequiresTransaction;
    procedure TestPMUpdateRequiresTransaction;
    procedure TestPMDeleteRequiresTransaction;
  end;

  { Exposes the protected transaction methods of the SQL system mapper. }
  TTestableSystemMapper = class(TBoldSystemDefaultMapper)
  public
    procedure StartTransactionForTest;
    procedure CommitForTest;
  end;

  { An IBoldDatabase for the StartTransaction fixture: StartTransaction opens a
    transaction only when StartsTransaction is set, and Commit is counted.
    Every other member returns a default value or does nothing, as the loose
    Delphi-Mocks mock it replaces did. Not reference counted: the test frees
    it after the mapper that holds it. }
  TFakeTransactionDatabase = class(TBoldNonRefCountedObject, IBoldDatabase)
  private
    fSQLDatabaseConfig: TBoldSQLDatabaseConfig;
    fStartsTransaction: Boolean;
    fInTransaction: Boolean;
    fCommitCount: Integer;
    procedure StartTransaction;
    procedure Commit;
    procedure RollBack;
    procedure Open;
    procedure Close;
    procedure Reconnect;
    function GetInTransaction: Boolean;
    function GetIsSQLBased: Boolean;
    procedure AllTableNames(Pattern: String; SystemTables: Boolean; TableNameList: TStrings);
    procedure SetlogInPrompt(NewValue: Boolean);
    function GetLogInPrompt: Boolean;
    procedure SetKeepConnection(NewValue: Boolean);
    function GetKeepConnection: Boolean;
    function GetConnected: Boolean;
    function SupportsDefaultColumnValues: Boolean;
    function GetQuery: IBoldQuery;
    procedure ReleaseQuery(var Query: IBoldQuery);
    function GetExecQuery: IBoldExecQuery;
    procedure ReleaseExecQuery(var Query: IBoldExecQuery);
    function GetTable: IBoldTable;
    procedure ReleaseTable(var Table: IBoldTable);
    function SupportsTableCreation: Boolean;
    procedure ReleaseCachedObjects;
    function TableExists(const TableName: String): Boolean;
    function GetIndexDescriptions(const TableName: String): TBoldIndexDescriptionArray;
    function GetSQLDatabaseConfig: TBoldSQLDatabaseConfig;
    function GetIsExecutingQuery: Boolean;
    procedure CreateDatabase(DropExisting: boolean = true);
    procedure DropDatabase;
    function DatabaseExists: boolean;
    function CreateAnotherDatabaseConnection: IBoldDatabase;
    procedure ReleaseAnotherDatabaseConnection(var ADatabase: IBoldDatabase);
    function GetImplementor: TObject;
  public
    constructor Create(ASQLDatabaseConfig: TBoldSQLDatabaseConfig);
    property StartsTransaction: Boolean read fStartsTransaction write fStartsTransaction;
    property InTransaction: Boolean read fInTransaction;
    property CommitCount: Integer read fCommitCount;
  end;

  { Builds a system mapper over the fake database, so the test decides what
    InTransaction reports after StartTransaction. }
  {$IFNDEF FPC}
  [Category('PMapper')]
  {$ENDIF}
  TTestBoldSystemSQLMapperStartTransaction = class(TBoldTestCase)
  strict private
    fDatabase: TFakeTransactionDatabase;
    fMapper: TTestableSystemMapper;
    function GetFakeDatabase: IBoldDatabase;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestStartTransactionRaisesWhenDatabaseStartedNone;
    procedure TestStartTransactionIsCommittedWhenDatabaseStartedOne;
  end;

  { A transaction lost in the middle of a save (#38): a connection reset makes
    the server roll the transaction back, and the statements after it ran one
    by one in autocommit, so only part of the save reached the database.
    UndoRedoLoseTransaction rolls back on the connection behind Bold's back,
    as the server does; Zeos under Free Pascal, FireDAC under Delphi. }
  {$IFNDEF FPC}
  [Category('PMapper')]
  {$ENDIF}
  TTestBoldLostTransaction = class(TBoldTestCase)
  private
    function SomeClassRowCount: Integer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSaveFailsWhenTheTransactionIsLost;
    procedure TestMapperCommitFailsWhenTheTransactionIsLost;
  end;

implementation

uses
  BoldDefs,
  BoldDefaultId,
  BoldSystem,
  BoldLogHandler,
  BoldTestModel,
  maan_UndoRedoBase;

const
  cnSomeClass = 'SomeClass';

{ TTestBoldPMTransactionGuards }

procedure TTestBoldPMTransactionGuards.SetUp;
begin
  inherited;
  EnsureDM;
  if not dmUndoRedo.BoldSystemHandle1.Active then
    dmUndoRedo.BoldSystemHandle1.Active := True;
  fObjectIdList := TBoldObjectIdList.Create;
  fTranslationList := TBoldIDTranslationList.Create;
  fValueSpace := TBoldFreeStandingValueSpace.Create;
end;

procedure TTestBoldPMTransactionGuards.TearDown;
begin
  FreeAndNil(fValueSpace);
  FreeAndNil(fTranslationList);
  FreeAndNil(fObjectIdList);
  if Assigned(dmUndoRedo) then
  begin
    if dmUndoRedo.BoldSystemHandle1.Active then
    begin
      dmUndoRedo.BoldSystemHandle1.System.Discard;
      dmUndoRedo.BoldSystemHandle1.Active := False;
    end;
    // A PM method that ran without the guard has written to the database
    // outside any transaction - free the datamodule so the next EnsureDM
    // starts from a fresh database.
    FreeAndNil(dmUndoRedo);
  end;
  inherited;
end;

function TTestBoldPMTransactionGuards.SystemMapper: TBoldSystemSQLMapper;
begin
  Result := dmUndoRedo.BoldPersistenceHandleDB1.PersistenceControllerDefault.PersistenceMapper;
end;

function TTestBoldPMTransactionGuards.ObjectMapperByName(const aClassName: string): TBoldObjectDefaultMapper;
var
  TopSortedIndex: Integer;
begin
  TopSortedIndex := dmUndoRedo.BoldSystemHandle1.System.BoldSystemTypeInfo.ClassTypeInfoByExpressionName[aClassName].TopSortedIndex;
  Result := SystemMapper.ObjectPersistenceMappers[TopSortedIndex] as TBoldObjectDefaultMapper;
end;

procedure TTestBoldPMTransactionGuards.EnsureNoTransaction;
begin
  if SystemMapper.Database.InTransaction then
    SystemMapper.Database.RollBack;
  Assert.IsFalse(SystemMapper.Database.InTransaction, 'precondition: no transaction may be open');
end;

procedure TTestBoldPMTransactionGuards.AssertRaisesNotInTransaction(aCall: TGuardedCall; const aOperation: string);
begin
  try
    aCall;
  except
    on E: EBold do
    begin
      Assert.IsTrue(Pos('Not in transaction', E.Message) > 0,
        aOperation + ' raised EBold for another reason: ' + E.Message);
      Exit;
    end;
    on E: Exception do
      Assert.Fail(aOperation + ' raised ' + E.ClassName + ' instead of the transaction guard: ' + E.Message);
  end;
  Assert.Fail(aOperation + ' ran outside a transaction without raising');
end;

procedure TTestBoldPMTransactionGuards.CallPMCreate;
begin
  fObjectMapper.PMCreate(fObjectIdList, fValueSpace, fTranslationList);
end;

procedure TTestBoldPMTransactionGuards.CallPMUpdate;
begin
  fObjectMapper.PMUpdate(fObjectIdList, fValueSpace, nil, fTranslationList);
end;

procedure TTestBoldPMTransactionGuards.CallPMDelete;
begin
  fObjectMapper.PMDelete(fObjectIdList, fValueSpace, nil, fTranslationList);
end;

procedure TTestBoldPMTransactionGuards.TestPMCreateRequiresTransaction;
var
  NewId: TBoldDefaultId;
begin
  fObjectMapper := ObjectMapperByName(cnSomeClass);
  EnsureNoTransaction;
  NewId := TBoldDefaultId.CreateWithClassId(fObjectMapper.TopSortedIndex, True);
  try
    NewId.AsInteger := -99999;
    fObjectIdList.Add(NewId);
    AssertRaisesNotInTransaction(CallPMCreate, 'PMCreate');
  finally
    NewId.Free;
  end;
end;

procedure TTestBoldPMTransactionGuards.TestPMUpdateRequiresTransaction;
var
  Obj: TSomeClass;
begin
  Obj := TSomeClass.Create(dmUndoRedo.BoldSystemHandle1.System);
  dmUndoRedo.BoldSystemHandle1.UpdateDatabase;
  fObjectMapper := ObjectMapperByName(cnSomeClass);
  EnsureNoTransaction;
  fObjectIdList.Add(Obj.BoldObjectLocator.BoldObjectID);
  AssertRaisesNotInTransaction(CallPMUpdate, 'PMUpdate');
end;

procedure TTestBoldPMTransactionGuards.TestPMDeleteRequiresTransaction;
var
  Obj: TSomeClass;
begin
  Obj := TSomeClass.Create(dmUndoRedo.BoldSystemHandle1.System);
  dmUndoRedo.BoldSystemHandle1.UpdateDatabase;
  fObjectMapper := ObjectMapperByName(cnSomeClass);
  EnsureNoTransaction;
  fObjectIdList.Add(Obj.BoldObjectLocator.BoldObjectID);
  AssertRaisesNotInTransaction(CallPMDelete, 'PMDelete');
end;

{ TTestableSystemMapper }

procedure TTestableSystemMapper.StartTransactionForTest;
begin
  StartTransaction(nil);
end;

procedure TTestableSystemMapper.CommitForTest;
begin
  Commit(nil);
end;

{ TFakeTransactionDatabase }

constructor TFakeTransactionDatabase.Create(ASQLDatabaseConfig: TBoldSQLDatabaseConfig);
begin
  inherited Create;
  fSQLDatabaseConfig := ASQLDatabaseConfig;
end;

procedure TFakeTransactionDatabase.StartTransaction;
begin
  if fStartsTransaction then
    fInTransaction := True;
end;

procedure TFakeTransactionDatabase.Commit;
begin
  inc(fCommitCount);
end;

procedure TFakeTransactionDatabase.RollBack;
begin
end;

procedure TFakeTransactionDatabase.Open;
begin
end;

procedure TFakeTransactionDatabase.Close;
begin
end;

procedure TFakeTransactionDatabase.Reconnect;
begin
end;

function TFakeTransactionDatabase.GetInTransaction: Boolean;
begin
  Result := fInTransaction;
end;

function TFakeTransactionDatabase.GetIsSQLBased: Boolean;
begin
  Result := True;
end;

procedure TFakeTransactionDatabase.AllTableNames(Pattern: String; SystemTables: Boolean; TableNameList: TStrings);
begin
end;

procedure TFakeTransactionDatabase.SetlogInPrompt(NewValue: Boolean);
begin
end;

function TFakeTransactionDatabase.GetLogInPrompt: Boolean;
begin
  Result := False;
end;

procedure TFakeTransactionDatabase.SetKeepConnection(NewValue: Boolean);
begin
end;

function TFakeTransactionDatabase.GetKeepConnection: Boolean;
begin
  Result := False;
end;

function TFakeTransactionDatabase.GetConnected: Boolean;
begin
  Result := False;
end;

function TFakeTransactionDatabase.SupportsDefaultColumnValues: Boolean;
begin
  Result := False;
end;

function TFakeTransactionDatabase.GetQuery: IBoldQuery;
begin
  Result := nil;
end;

procedure TFakeTransactionDatabase.ReleaseQuery(var Query: IBoldQuery);
begin
  Query := nil;
end;

function TFakeTransactionDatabase.GetExecQuery: IBoldExecQuery;
begin
  Result := nil;
end;

procedure TFakeTransactionDatabase.ReleaseExecQuery(var Query: IBoldExecQuery);
begin
  Query := nil;
end;

function TFakeTransactionDatabase.GetTable: IBoldTable;
begin
  Result := nil;
end;

procedure TFakeTransactionDatabase.ReleaseTable(var Table: IBoldTable);
begin
  Table := nil;
end;

function TFakeTransactionDatabase.SupportsTableCreation: Boolean;
begin
  Result := False;
end;

procedure TFakeTransactionDatabase.ReleaseCachedObjects;
begin
end;

function TFakeTransactionDatabase.TableExists(const TableName: String): Boolean;
begin
  Result := False;
end;

function TFakeTransactionDatabase.GetIndexDescriptions(const TableName: String): TBoldIndexDescriptionArray;
begin
  Result := nil;
end;

function TFakeTransactionDatabase.GetSQLDatabaseConfig: TBoldSQLDatabaseConfig;
begin
  Result := fSQLDatabaseConfig;
end;

function TFakeTransactionDatabase.GetIsExecutingQuery: Boolean;
begin
  Result := False;
end;

procedure TFakeTransactionDatabase.CreateDatabase(DropExisting: boolean);
begin
end;

procedure TFakeTransactionDatabase.DropDatabase;
begin
end;

function TFakeTransactionDatabase.DatabaseExists: boolean;
begin
  Result := False;
end;

function TFakeTransactionDatabase.CreateAnotherDatabaseConnection: IBoldDatabase;
begin
  Result := nil;
end;

procedure TFakeTransactionDatabase.ReleaseAnotherDatabaseConnection(var ADatabase: IBoldDatabase);
begin
  ADatabase := nil;
end;

function TFakeTransactionDatabase.GetImplementor: TObject;
begin
  Result := Self;
end;

{ TTestBoldSystemSQLMapperStartTransaction }

procedure TTestBoldSystemSQLMapperStartTransaction.SetUp;
var
  Config: TBoldSQLDatabaseConfig;
begin
  inherited;
  EnsureDM;
  Config := dmUndoRedo.BoldPersistenceHandleDB1.DatabaseAdapter.SQLDatabaseConfig;
  fDatabase := TFakeTransactionDatabase.Create(Config);
  fMapper := TTestableSystemMapper.CreateFromMold(dmUndoRedo.BoldModel1.MoldModel,
    dmUndoRedo.BoldModel1.TypeNameDictionary, nil, Config, GetFakeDatabase);
end;

procedure TTestBoldSystemSQLMapperStartTransaction.TearDown;
begin
  FreeAndNil(fMapper);
  FreeAndNil(fDatabase); // after the mapper, which holds it
  inherited;
end;

function TTestBoldSystemSQLMapperStartTransaction.GetFakeDatabase: IBoldDatabase;
begin
  Result := fDatabase;
end;

procedure TTestBoldSystemSQLMapperStartTransaction.TestStartTransactionRaisesWhenDatabaseStartedNone;
begin
  // StartTransaction is accepted but InTransaction stays False, as with an
  // adapter whose StartTransaction silently failed. The mapper must not go on
  // as if it owned a transaction.
  fDatabase.StartsTransaction := False;
  try
    fMapper.StartTransactionForTest;
    Assert.Fail('StartTransaction returned although the database reports no transaction');
  except
    on E: EBold do
      Assert.IsTrue(Pos('Failed to start transaction', E.Message) > 0, 'Unexpected EBold: ' + E.Message);
  end;
end;

procedure TTestBoldSystemSQLMapperStartTransaction.TestStartTransactionIsCommittedWhenDatabaseStartedOne;
begin
  fDatabase.StartsTransaction := True;
  fMapper.StartTransactionForTest;
  Assert.IsTrue(fDatabase.InTransaction, 'precondition: the fake database started a transaction');
  fMapper.CommitForTest;
  Assert.AreEqual(1, fDatabase.CommitCount, 'the mapper must commit the transaction it started');
end;

{ TTestBoldLostTransaction }

type
  // Loses the transaction when the first statement of a save is logged, that
  // is just before the adapter checks its transaction and runs the statement
  TLoseTransactionAtFirstStatement = class(TBoldLogHandler)
  public
    Database: IBoldDatabase;
    Lost: Boolean;
    procedure Log(const s: string; LogType: TBoldLogType = ltInfo); override;
  end;

procedure TLoseTransactionAtFirstStatement.Log(const s: string; LogType: TBoldLogType);
begin
  if not Lost and Database.InTransaction then
  begin
    Lost := True;
    UndoRedoLoseTransaction;
  end;
end;

procedure TTestBoldLostTransaction.SetUp;
begin
  inherited;
  EnsureDM;
  if not dmUndoRedo.BoldSystemHandle1.Active then
    dmUndoRedo.BoldSystemHandle1.Active := True;
end;

procedure TTestBoldLostTransaction.TearDown;
begin
  if Assigned(dmUndoRedo) then
  begin
    if dmUndoRedo.BoldSystemHandle1.Active then
    begin
      dmUndoRedo.BoldSystemHandle1.System.Discard;
      dmUndoRedo.BoldSystemHandle1.Active := False;
    end;
    FreeAndNil(dmUndoRedo);
  end;
  inherited;
end;

// The rows of SomeClass's table: an UPDATE that changes nothing reports the
// rows it matched, the same on every adapter
function TTestBoldLostTransaction.SomeClassRowCount: Integer;
var
  ObjectMapper: TBoldObjectSQLMapper;
begin
  ObjectMapper := dmUndoRedo.BoldPersistenceHandleDB1.PersistenceControllerDefault.PersistenceMapper.
    ObjectPersistenceMappers[dmUndoRedo.BoldSystemHandle1.System.BoldSystemTypeInfo.
    ClassTypeInfoByExpressionName['SomeClass'].TopSortedIndex] as TBoldObjectSQLMapper;
  Result := UndoRedoExecSQL('UPDATE ' + ObjectMapper.MainTable.SQLName + ' SET BOLD_TYPE = BOLD_TYPE');
end;

procedure TTestBoldLostTransaction.TestSaveFailsWhenTheTransactionIsLost;
var
  Sys: TBoldSystem;
  Hook: TLoseTransactionAtFirstStatement;
  SavedHandler: TBoldLogHandler;
  RowsBefore, i: Integer;
  Lost: Boolean;
  Raised: string;
begin
  Sys := dmUndoRedo.BoldSystemHandle1.System;
  RowsBefore := SomeClassRowCount;
  for i := 1 to 3 do
    TSomeClass.Create(Sys).aString := 'Lost' + IntToStr(i);
  Hook := TLoseTransactionAtFirstStatement.Create;
  Hook.Database := dmUndoRedo.BoldPersistenceHandleDB1.DataBaseInterface;
  SavedHandler := BoldSQLLogHandler;
  BoldSQLLogHandler := Hook;
  Raised := '';
  try
    try
      dmUndoRedo.BoldSystemHandle1.UpdateDatabase;
    except
      on E: Exception do
        Raised := E.ClassName + ': ' + E.Message;
    end;
  finally
    BoldSQLLogHandler := SavedHandler;
    Lost := Hook.Lost;
    Hook.Free;
  end;
  Assert.IsTrue(Lost, 'precondition: the save ran a statement inside its transaction');
  Assert.AreEqual(RowsBefore, SomeClassRowCount,
    'no row of the save may reach the database once its transaction is lost; raised: ' + Raised);
  Assert.IsTrue(Pos(BOLD_DATABASE_ERROR_TRANSACTION_LOST, Raised) > 0,
    'the save must fail on the lost transaction, before any statement runs outside it; raised: ' + Raised);
end;

procedure TTestBoldLostTransaction.TestMapperCommitFailsWhenTheTransactionIsLost;
var
  Mapper: TTestableSystemMapper;
  Database: IBoldDatabase;
  Raised: string;
begin
  // The mapper of the save, cast to reach its protected StartTransaction and Commit
  Mapper := TTestableSystemMapper(dmUndoRedo.BoldPersistenceHandleDB1.PersistenceControllerDefault.PersistenceMapper);
  Database := dmUndoRedo.BoldPersistenceHandleDB1.DataBaseInterface;
  Assert.IsFalse(Database.InTransaction, 'precondition: no transaction is open');
  Mapper.StartTransactionForTest;
  Assert.IsTrue(Database.InTransaction, 'precondition: the mapper started a transaction');
  UndoRedoLoseTransaction;
  Raised := '';
  try
    Mapper.CommitForTest;
  except
    on E: Exception do
      Raised := E.Message;
  end;
  // The adapter must take back the transaction it expected without an error
  Database.RollBack;
  Assert.AreEqual(Format(BOLD_DATABASE_ERROR_TRANSACTION_LOST_AT_COMMIT,
    [dmUndoRedo.BoldPersistenceHandleDB1.PersistenceControllerDefault.PersistenceMapper.ClassName]), Raised,
    'committing a transaction that is gone must fail, not do nothing');
end;

initialization
  BoldRegisterTest(TTestBoldPMTransactionGuards);
  BoldRegisterTest(TTestBoldSystemSQLMapperStartTransaction);
  BoldRegisterTest(TTestBoldLostTransaction);

end.
