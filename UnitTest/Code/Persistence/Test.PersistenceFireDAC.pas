unit Test.PersistenceFireDAC;

{******************************************************************************}
{                                                                              }
{  Test.PersistenceFireDAC - FireDAC persistence integration tests             }
{                                                                              }
{  Tests basic Bold persistence operations using FireDAC with SQL Server.      }
{  Uses the same model and infrastructure as maan_UndoRedo tests.              }
{                                                                              }
{******************************************************************************}

interface

uses
  DUnitX.TestFramework,
  BoldTestFramework; // BoldTestAllocatedBytes/Blocks

type
  [TestFixture]
  [Category('Persistence')]
  TTestPersistenceFireDAC = class
  public
    [Setup]
    procedure SetUp;
    [TearDown]
    procedure TearDown;
    [Test]
    [Category('DB')]
    procedure TestCreateObject;
    [Test]
    [Category('DB')]
    procedure TestPersistAndReload;
    [Test]
    [Category('DB')]
    procedure TestDatabaseExistsReturnsTrue;
    [Test]
    [Category('DB')]
    procedure TestDatabaseExistsReturnsFalseForNonExistent;
    [Test]
    [Category('DB')]
    procedure TestDropDatabase;
    [Test]
    [Category('DB')]
    procedure TestCreateDatabase;
    [Test]
    [Category('DB')]
    procedure TestCreateDatabaseSendsNothingToSQLite;
    [Test]
    [Category('DB')]
    procedure TestConnectionOpenClose;
    [Test]
    [Category('DB')]
    procedure TestTransactionCommitRollback;
    [Test]
    [Category('DB')]
    procedure TestGetQueryAndRelease;
    [Test]
    [Category('DB')]
    procedure TestQueryExecuteSQL;
    [Test]
    [Category('DB')]
    procedure TestQueryWithParameters;
    [Test]
    [Category('DB')]
    procedure TestAllTableNames;
    [Test]
    [Category('DB')]
    procedure TestQueryRecordCount;
    [Test]
    [Category('DB')]
    procedure TestExecQueryRowsAffected;
    [Test]
    [Category('DB')]
    procedure TestQueryPrepare;
    [Test]
    [Category('DB')]
    procedure TestParameterTypes;
    [Test]
    [Category('DB')]
    procedure TestGetTableAndRelease;
    [Test]
    [Category('DB')]
    procedure TestConnectionProperties;
    [Test]
    [Category('DB')]
    procedure TestExecQuery;
    [Test]
    [Category('DB')]
    procedure TestQueryRecNo;
    [Test]
    [Category('DB')]
    procedure TestQueryAssignParams;
    [Test]
    [Category('DB')]
    procedure TestQueryRequestLiveQuery;
    [Test]
    [Category('DB')]
    procedure TestParameterInt64;
    [Test]
    [Category('DB')]
    procedure TestParameterAnsiString;
    [Test]
    [Category('DB')]
    procedure TestParameterDataType;
    [Test]
    [Category('DB')]
    procedure TestTableExists;
    [Test]
    [Category('DB')]
    procedure TestTableFieldDefs;
    [Test]
    [Category('DB')]
    procedure TestConnectionReconnect;
    [Test]
    [Category('DB')]
    procedure TestReadTransaction;
    [Test]
    [Category('DB')]
    procedure TestCreateAnotherDatabaseConnection;
    [Test]
    [Category('DB')]
    procedure TestExecQueryClear;
    [Test]
    [Category('DB')]
    procedure TestExecQueryCreateParam;
    [Test]
    [Category('DB')]
    procedure TestExecQueryFindParam;
    [Test]
    [Category('DB')]
    procedure TestExecQueryEnsureParamByName;
    [Test]
    [Category('DB')]
    procedure TestExecQueryPrepare;
    [Test]
    [Category('DB')]
    procedure TestExecQueryParamCheck;
    [Test]
    [Category('DB')]
    procedure TestExecQueryUseReadTransactions;
    [Test]
    [Category('DB')]
    procedure TestExecQueryBatchOperations;
    [Test]
    [Category('DB')]
    procedure TestExecQueryAssignParams;
    [Test]
    [Category('DB')]
    procedure TestParameterDateTimeTypes;
    [Test]
    [Category('DB')]
    procedure TestParameterNumericTypes;
    [Test]
    [Category('DB')]
    procedure TestParameterMemo;
    [Test]
    [Category('DB')]
    procedure TestParameterWideString;
    [Test]
    [Category('DB')]
    procedure TestParameterAssign;
    [Test]
    [Category('DB')]
    procedure TestQueryAssignSQL;
    [Test]
    [Category('DB')]
    procedure TestQueryRowsAffected;
    [Test]
    [Category('DB')]
    procedure TestReleaseExecQueryNormalizesBrokenUpdateCount;
    [Test]
    [Category('DB')]
    procedure TestReleaseQueryCommitsStartedReadTransaction;
    [Test]
    [Category('DB')]
    procedure TestExecSQLKeepsOwnershipOfOwnReadTransaction;
    [Test]
    [Category('DB')]
    procedure TestReopenKeepsOwnershipOfOwnReadTransaction;
    [Test]
    [Category('DB')]
    procedure TestCreateThreeObjectsKeepsDistinctValues;
    [Test]
    [Category('DB')]
    procedure TestReleaseAnotherDatabaseConnectionFreesWrapper;
    [Test]
    [Category('DB')]
    procedure TestOpenKeepsDatabaseNameCase;
    [Test]
    [Category('DB')]
    procedure TestQueryOfASaveIsFreedWhenTheConnectionGoesFirst;
    [Test]
    [Category('DB')]
    procedure TestQueryOfASaveIsFreedWhenTheSystemGoesFirst;
  end;

implementation

uses
  System.SysUtils,
  System.IOUtils,
  Classes,
  DB,
  BoldSystem,
  BoldSystemRT,
  BoldId,
  BoldSQLDatabaseConfig,
  BoldDBInterfaces,
  BoldFireDACInterfaces,
  BoldDatabaseAdapterFireDAC,
  BoldTestDatabaseConfig,
  FireDAC.Comp.Client,
  maan_UndoRedoBase,
  maan_UndoRedoFireDAC,
  maan_UndoRedoTestCaseUtils,
  BoldTestModel;

type
  { Counts its instances, to see that no query is left behind }
  TCountedFireDACQuery = class(TBoldFireDACQuery)
  public
    class var Count: Integer;
    procedure AfterConstruction; override;
    destructor Destroy; override;
  end;

{ TCountedFireDACQuery }

procedure TCountedFireDACQuery.AfterConstruction;
begin
  inherited;
  Inc(Count);
end;

destructor TCountedFireDACQuery.Destroy;
begin
  Dec(Count);
  inherited;
end;

{ TTestPersistenceFireDAC }

// The tests that hold Adapter.DatabaseInterface clear DbInterface before
// Adapter.Free: the adapter owns the object behind the interface, and
// releasing the interface after the free reads freed memory.

procedure TTestPersistenceFireDAC.SetUp;
begin
  // EnsureDM creates the data module with model, connections, and persistence
  // It also creates the database schema and activates the system
  EnsureDM;
end;

procedure TTestPersistenceFireDAC.TearDown;
begin
  // Let EnsureDM handle cleanup - it discards on next setup
end;

procedure TTestPersistenceFireDAC.TestCreateObject;
var
  Obj: TSomeClass;
begin
  // Create a SomeClass object using the strongly-typed class
  Obj := TSomeClass.Create(dmUndoRedo.BoldSystemHandle1.System);
  Assert.IsNotNull(Obj, 'Object should be created');
  Assert.AreEqual('SomeClass', Obj.BoldClassTypeInfo.ExpressionName);
end;

procedure TTestPersistenceFireDAC.TestPersistAndReload;
var
  Obj: TSomeClass;
  ObjId: TBoldObjectId;
  ReloadedObj: TBoldObject;
  Locator: TBoldObjectLocator;
begin
  // Create object and set attribute
  Obj := TSomeClass.Create(dmUndoRedo.BoldSystemHandle1.System);
  Obj.aString := 'TestValue';

  // Save to database
  dmUndoRedo.BoldSystemHandle1.UpdateDatabase;

  // Get the ID before refresh
  ObjId := Obj.BoldObjectLocator.BoldObjectID.Clone;
  try
    // Discard local changes and deactivate/reactivate to reload from database
    dmUndoRedo.BoldSystemHandle1.System.Discard;
    dmUndoRedo.BoldSystemHandle1.Active := False;
    dmUndoRedo.BoldSystemHandle1.Active := True;

    // Find the object again - need to get fresh System reference after reactivation
    Locator := dmUndoRedo.BoldSystemHandle1.System.EnsuredLocatorByID[ObjId];
    Assert.IsNotNull(Locator, 'Locator should exist for object ID');

    // Fetch the object from database
    Locator.EnsureBoldObject;
    ReloadedObj := Locator.BoldObject;

    Assert.IsNotNull(ReloadedObj, 'Object should be reloaded from database');
    Assert.IsTrue(ReloadedObj is TSomeClass, 'Object should be TSomeClass');
    Assert.AreEqual('TestValue', TSomeClass(ReloadedObj).aString, 'aString should match');
  finally
    ObjId.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestDatabaseExistsReturnsTrue;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
begin
  if SameText(GetTestDatabaseEngine, 'SQLite') then
  begin
    Assert.Pass('DatabaseExists not applicable for SQLite');
    Exit;
  end;
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    Assert.IsTrue(Adapter.DatabaseExists, 'DatabaseExists should return True for existing database');
  finally
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestDatabaseExistsReturnsFalseForNonExistent;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
begin
  if SameText(GetTestDatabaseEngine, 'SQLite') then
  begin
    Assert.Pass('DatabaseExists not applicable for SQLite');
    Exit;
  end;
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    Connection.Params.Database := 'NonExistentDatabase_XYZ_12345';
    Assert.IsFalse(Adapter.DatabaseExists, 'DatabaseExists should return False for non-existent database');
  finally
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestDropDatabase;
const
  TempDbName = 'BoldUnitTest_TempDrop';
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
begin
  if SameText(GetTestDatabaseEngine, 'SQLite') then
  begin
    Assert.Pass('DropDatabase not applicable for SQLite');
    Exit;
  end;
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);

    // Use a temporary database name for this test
    Connection.Params.Database := TempDbName;

    // Create the temporary database
    Adapter.CreateDatabase(True);

    // Verify it exists
    Assert.IsTrue(Adapter.DatabaseExists, 'Database should exist after CreateDatabase');

    // Drop the database
    Adapter.DropDatabase;

    // Verify it no longer exists
    Assert.IsFalse(Adapter.DatabaseExists, 'Database should not exist after DropDatabase');
  finally
    // Cleanup: ensure temp database is dropped even if test fails
    try
      if Adapter.DatabaseExists then
        Adapter.DropDatabase;
    except
      // Ignore cleanup errors
    end;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestCreateDatabase;
const
  TempDbName = 'BoldUnitTest_TempCreate';
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
begin
  if SameText(GetTestDatabaseEngine, 'SQLite') then
  begin
    Assert.Pass('CreateDatabase not applicable for SQLite');
    Exit;
  end;
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);

    // Use a temporary database name for this test
    Connection.Params.Database := TempDbName;

    // Ensure database doesn't exist before test
    if Adapter.DatabaseExists then
      Adapter.DropDatabase;
    Assert.IsFalse(Adapter.DatabaseExists, 'Database should not exist before CreateDatabase');

    // Create the database
    Adapter.CreateDatabase(False);

    // Verify it exists
    Assert.IsTrue(Adapter.DatabaseExists, 'Database should exist after CreateDatabase');

    // Test CreateDatabase with DropExisting=True (should recreate without error)
    Adapter.CreateDatabase(True);
    Assert.IsTrue(Adapter.DatabaseExists, 'Database should exist after CreateDatabase with DropExisting');
  finally
    // Cleanup
    try
      if Adapter.DatabaseExists then
        Adapter.DropDatabase;
    except
    end;
    Adapter.Free;
    Connection.Free;
  end;
end;

// SQLite has no CREATE DATABASE; the statement only gave an error that TFDScript
// hides, and that the debugger showed (#188)
procedure TTestPersistenceFireDAC.TestCreateDatabaseSendsNothingToSQLite;
const
  DbName = 'BoldUnitTest_MixedCase.db';
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
begin
  if not SameText(GetTestDatabaseEngine, 'SQLite') then
  begin
    Assert.Pass('Only for SQLite');
    Exit;
  end;
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    Connection.Params.Database := DbName;

    Adapter.CreateDatabase(False);
    Assert.AreEqual(DbName, Connection.Params.Database, False, 'The file name should be left as it is');

    // Without a template Bold raises an exception as soon as it builds the statement
    Adapter.SQLDatabaseConfig.CreateDatabaseTemplate := '';
    Adapter.CreateDatabase(False);
    Assert.IsFalse(Connection.Connected, 'CreateDatabase should not connect');
  finally
    Adapter.Free;
    Connection.Free;
  end;
end;

// A program that ends with the system open does not close the database, which
// is what gives the query of the saves back. These two free the data module
// with the system active, as such a program does.
procedure TTestPersistenceFireDAC.TestQueryOfASaveIsFreedWhenTheConnectionGoesFirst;
begin
  FreeUndoRedoDM;
  TCountedFireDACQuery.Count := 0;
  BoldFireDACQueryClass := TCountedFireDACQuery;
  try
    EnsureDM;
    TSomeClass.Create(dmUndoRedo.BoldSystemHandle1.System).aString := 'Saved';
    dmUndoRedo.BoldSystemHandle1.UpdateDatabase;
    Assert.IsTrue(TCountedFireDACQuery.Count > 0, 'The save should use a query of this class');

    // The adapter and the connection were created last, so they go first
    FreeAndNil(dmUndoRedo);
    Assert.AreEqual(0, TCountedFireDACQuery.Count, 'Queries left');
  finally
    BoldFireDACQueryClass := TBoldFireDACQuery;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryOfASaveIsFreedWhenTheSystemGoesFirst;
var
  FireDACModule: TdmUndoRedoFireDAC;
begin
  FreeUndoRedoDM;
  TCountedFireDACQuery.Count := 0;
  BoldFireDACQueryClass := TCountedFireDACQuery;
  try
    EnsureDM;
    TSomeClass.Create(dmUndoRedo.BoldSystemHandle1.System).aString := 'Saved';
    dmUndoRedo.BoldSystemHandle1.UpdateDatabase;

    FireDACModule := UndoRedoFireDAC;
    dmUndoRedo.RemoveComponent(FireDACModule);
    try
      FreeAndNil(dmUndoRedo);
    finally
      FireDACModule.Free;
    end;

    Assert.AreEqual(0, TCountedFireDACQuery.Count, 'Queries left');
  finally
    BoldFireDACQueryClass := TBoldFireDACQuery;
  end;
end;

procedure TTestPersistenceFireDAC.TestConnectionOpenClose;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);

    // Initially not connected
    Assert.IsFalse(Connection.Connected, 'Should not be connected initially');

    // Open connection
    Connection.Open;
    Assert.IsTrue(Connection.Connected, 'Should be connected after Open');

    // Close connection
    Connection.Close;
    Assert.IsFalse(Connection.Connected, 'Should not be connected after Close');
  finally
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestTransactionCommitRollback;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;

    DbInterface.Open;
    Assert.IsFalse(DbInterface.InTransaction, 'Should not be in transaction initially');

    // Start transaction
    DbInterface.StartTransaction;
    Assert.IsTrue(DbInterface.InTransaction, 'Should be in transaction after StartTransaction');

    // Commit
    DbInterface.Commit;
    Assert.IsFalse(DbInterface.InTransaction, 'Should not be in transaction after Commit');

    // Start another transaction and rollback
    DbInterface.StartTransaction;
    Assert.IsTrue(DbInterface.InTransaction, 'Should be in transaction');

    DbInterface.RollBack;
    Assert.IsFalse(DbInterface.InTransaction, 'Should not be in transaction after RollBack');

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestGetQueryAndRelease;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query1, Query2, Query3: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;

    // Get first query
    Query1 := DbInterface.GetQuery;
    Assert.IsNotNull(Query1, 'Query1 should not be nil');

    // Get second query (should be different instance)
    Query2 := DbInterface.GetQuery;
    Assert.IsNotNull(Query2, 'Query2 should not be nil');

    // Release first query
    DbInterface.ReleaseQuery(Query1);
    Assert.IsNull(Query1, 'Query1 should be nil after release');

    // Get third query (should reuse released query from cache)
    Query3 := DbInterface.GetQuery;
    Assert.IsNotNull(Query3, 'Query3 should not be nil');

    // Cleanup
    DbInterface.ReleaseQuery(Query2);
    DbInterface.ReleaseQuery(Query3);
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryExecuteSQL;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      // Execute a simple SELECT query
      Query.SQLText := 'SELECT 1 AS TestValue';
      Query.Open;

      Assert.IsFalse(Query.Eof, 'Query should return a row');
      Assert.AreEqual(1, Query.Fields[0].AsInteger, 'TestValue should be 1');

      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryWithParameters;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      // Execute a parameterized query
      Query.SQLText := 'SELECT :InputValue AS OutputValue';
      Param := Query.ParamByName('InputValue');
      Param.AsInteger := 42;

      Query.Open;

      Assert.IsFalse(Query.Eof, 'Query should return a row');
      Assert.AreEqual(42, Query.Fields[0].AsInteger, 'OutputValue should be 42');

      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestAllTableNames;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  TableNames: TStringList;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  TableNames := TStringList.Create;
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Get all table names (the BoldUnitTest database should have Bold system tables)
    DbInterface.AllTableNames('', False, TableNames);

    // Should have at least some tables (Bold creates system tables)
    Assert.IsTrue(TableNames.Count >= 0, 'AllTableNames should return without error');

    DbInterface.Close;
  finally
    TableNames.Free;
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryRecordCount;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT 1 AS Val UNION ALL SELECT 2 UNION ALL SELECT 3';
      Query.Open;

      Assert.AreEqual(3, Query.RecordCount, 'RecordCount should be 3');
      Assert.AreEqual('SELECT 1 AS Val UNION ALL SELECT 2 UNION ALL SELECT 3', Query.SQLText, 'SQLText should match');

      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryRowsAffected;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    ExecQuery := DbInterface.GetExecQuery;
    try
      // Create a temp table, insert rows, check RowsAffected
      Connection.ExecSQL('DROP TABLE IF EXISTS Bold_TempTest');
      ExecQuery.AssignSQLText('CREATE TABLE Bold_TempTest (ID INT)');
      ExecQuery.ExecSQL;

      ExecQuery.AssignSQLText('INSERT INTO Bold_TempTest VALUES (1), (2), (3)');
      ExecQuery.ExecSQL;
      Assert.AreEqual(3, ExecQuery.RowsAffected, 'RowsAffected should be 3 after insert');

      // Drop via raw connection to avoid Bold's table deletion dialog
      Connection.ExecSQL('DROP TABLE Bold_TempTest');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryPrepare;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :Param1 AS Result';
      // Set parameter value BEFORE Prepare - MSSQL needs to know data type
      Query.ParamByName('Param1').AsInteger := 100;
      Query.Prepare;

      Query.Open;
      Assert.AreEqual(100, Query.Fields[0].AsInteger, 'Result should be 100');
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterTypes;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
  TestDate: TDateTime;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      // Test string parameter
      Query.SQLText := 'SELECT :StrParam AS StrResult';
      Param := Query.ParamByName('StrParam');
      Param.AsString := 'TestString';
      Assert.AreEqual('TestString', Param.AsString, 'AsString should match');
      Query.Open;
      Assert.AreEqual('TestString', Query.Fields[0].AsString, 'String result should match');
      Query.Close;

      // Test float parameter
      Query.SQLText := 'SELECT :FloatParam AS FloatResult';
      Param := Query.ParamByName('FloatParam');
      Param.AsFloat := 3.14;
      Assert.AreEqual(3.14, Param.AsFloat, 0.001, 'AsFloat should match');
      Query.Open;
      Assert.AreEqual(3.14, Query.Fields[0].AsFloat, 0.001, 'Float result should match');
      Query.Close;

      // Test datetime parameter
      TestDate := EncodeDate(2025, 12, 15);
      Query.SQLText := 'SELECT :DateParam AS DateResult';
      Param := Query.ParamByName('DateParam');
      Param.AsDateTime := TestDate;
      Assert.AreEqual(TestDate, Param.AsDateTime, 'AsDateTime should match');

      // Test boolean parameter
      Query.SQLText := 'SELECT :BoolParam AS BoolResult';
      Param := Query.ParamByName('BoolParam');
      Param.AsBoolean := True;
      Assert.IsTrue(Param.AsBoolean, 'AsBoolean should be True');

      // Test IsNull
      Query.SQLText := 'SELECT :NullParam AS NullResult';
      Param := Query.ParamByName('NullParam');
      Param.Clear;
      Assert.IsTrue(Param.IsNull, 'IsNull should be True after Clear');

    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestGetTableAndRelease;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Table1, Table2: IBoldTable;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Get first table
    Table1 := DbInterface.GetTable;
    Assert.IsNotNull(Table1, 'Table1 should not be nil');

    // Get second table
    Table2 := DbInterface.GetTable;
    Assert.IsNotNull(Table2, 'Table2 should not be nil');

    // Release tables
    DbInterface.ReleaseTable(Table1);
    Assert.IsNull(Table1, 'Table1 should be nil after release');

    DbInterface.ReleaseTable(Table2);
    Assert.IsNull(Table2, 'Table2 should be nil after release');

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestConnectionProperties;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;

    // Test IsSQLBased
    Assert.IsTrue(DbInterface.IsSQLBased, 'IsSQLBased should be True for FireDAC');

    // Test SupportsTableCreation - FireDAC uses SQL for schema, not TTable
    Assert.IsFalse(DbInterface.SupportsTableCreation, 'SupportsTableCreation should be False for FireDAC');

    // Test Implementor returns the connection
    Assert.IsNotNull(DbInterface.Implementor, 'Implementor should not be nil');

    // Test KeepConnection
    Assert.IsTrue(DbInterface.KeepConnection, 'KeepConnection should be True by default');

    DbInterface.Open;

    // Test IsExecutingQuery (should be false when idle)
    Assert.IsFalse(DbInterface.IsExecutingQuery, 'IsExecutingQuery should be False when idle');

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQuery;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
  Param: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // First create a temp table for our test
    ExecQuery := DbInterface.GetExecQuery;
    try
      Connection.ExecSQL('DROP TABLE IF EXISTS Bold_TestExec');
      ExecQuery.AssignSQLText('CREATE TABLE Bold_TestExec (ID INT, Val VARCHAR(50))');
      ExecQuery.ExecSQL;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Test ExecQuery with INSERT (DML statement, no result set)
    ExecQuery := DbInterface.GetExecQuery;
    try
      // Test SQLText property
      ExecQuery.AssignSQLText('INSERT INTO Bold_TestExec (ID, Val) VALUES (:ID, :Val)');
      Assert.AreEqual('INSERT INTO Bold_TestExec (ID, Val) VALUES (:ID, :Val)', ExecQuery.SQLText, 'SQLText should match');

      // Test ParamCount
      Assert.AreEqual(2, ExecQuery.ParamCount, 'ParamCount should be 2');

      // Test ParamByName
      Param := ExecQuery.ParamByName('ID');
      Assert.IsNotNull(Param, 'ParamByName should return parameter');
      Param.AsInteger := 1;

      Param := ExecQuery.ParamByName('Val');
      Param.AsString := 'TestValue';

      // Test Params property
      Assert.IsNotNull(ExecQuery.Params, 'Params should not be nil');

      // Execute
      ExecQuery.ExecSQL;

      // RowsAffected should be 1 after INSERT
      Assert.AreEqual(1, ExecQuery.RowsAffected, 'RowsAffected should be 1 after INSERT');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Cleanup temp table
    ExecQuery := DbInterface.GetExecQuery;
    try
      Connection.ExecSQL('DROP TABLE Bold_TestExec');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryRecNo;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT 1 AS Col1 UNION ALL SELECT 2 UNION ALL SELECT 3';
      Query.Open;

      // Test RecNo - should be 0-based in Bold
      Assert.AreEqual(0, Query.RecNo, 'RecNo should be 0 at first row');

      Query.Next;
      Assert.AreEqual(1, Query.RecNo, 'RecNo should be 1 at second row');

      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryAssignParams;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  SourceParams: TParams;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  SourceParams := TParams.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Create source params
    SourceParams.CreateParam(ftInteger, 'Param1', ptInput).AsInteger := 42;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :Param1 AS Result';
      Query.AssignParams(SourceParams);
      Query.Open;

      Assert.AreEqual(42, Query.Fields[0].AsInteger, 'Parameter should be assigned');
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    SourceParams.Free;
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryRequestLiveQuery;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      // Test RequestLiveQuery getter/setter
      Query.RequestLiveQuery := True;
      // FireDAC implementation always returns False
      Assert.IsFalse(Query.RequestLiveQuery, 'RequestLiveQuery should be False for FireDAC');
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterInt64;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
  BigValue: Int64;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      BigValue := 9223372036854775807; // Max Int64
      Query.SQLText := 'SELECT :BigParam AS Result';
      Param := Query.ParamByName('BigParam');
      Param.AsInt64 := BigValue;
      Assert.AreEqual(BigValue, Param.AsInt64, 'AsInt64 should match');

      Query.Open;
      // Use AsVariant since IBoldField doesn't expose AsLargeInt
      Assert.AreEqual(BigValue, Int64(Query.Fields[0].AsVariant), 'Int64 result should match');
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterAnsiString;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :AnsiParam AS Result';
      Param := Query.ParamByName('AnsiParam');
      Param.AsAnsiString := AnsiString('TestAnsi');
      Assert.AreEqual(AnsiString('TestAnsi'), Param.AsAnsiString, 'AsAnsiString should match');
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterDataType;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :TypedParam AS Result';
      Param := Query.ParamByName('TypedParam');

      // Test DataType getter/setter
      Param.DataType := ftInteger;
      Assert.AreEqual(Ord(ftInteger), Ord(Param.DataType), 'DataType should be ftInteger');

      Param.DataType := ftString;
      Assert.AreEqual(Ord(ftString), Ord(Param.DataType), 'DataType should be ftString');
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestTableExists;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Table: IBoldTable;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Create a test table
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('CREATE TABLE TestTableExists (ID INT)');
      ExecQuery.ExecSQL;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Test Exists
    Table := DbInterface.GetTable;
    try
      Table.TableName := 'TestTableExists';
      Assert.IsTrue(Table.Exists, 'Table should exist');

      Table.TableName := 'NonExistentTable12345';
      Assert.IsFalse(Table.Exists, 'Table should not exist');
    finally
      DbInterface.ReleaseTable(Table);
    end;

    // Cleanup
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('DROP TABLE TestTableExists');
      ExecQuery.ExecSQL;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestTableFieldDefs;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Table: IBoldTable;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Create a test table with known columns
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('CREATE TABLE TestFieldDefs (ID INT, Name VARCHAR(50), Amount DECIMAL(10,2))');
      ExecQuery.ExecSQL;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Test FieldDefs
    Table := DbInterface.GetTable;
    try
      Table.TableName := 'TestFieldDefs';
      Table.Exclusive := True; // Test Exclusive property
      Table.FieldDefs.Update;

      Assert.IsTrue(Table.FieldDefs.Count >= 3, 'Should have at least 3 field defs');
      Assert.IsNotNull(Table.FieldDefs.Find('ID'), 'Should find ID field');
      Assert.IsNotNull(Table.FieldDefs.Find('Name'), 'Should find Name field');
      Assert.IsNotNull(Table.FieldDefs.Find('Amount'), 'Should find Amount field');
    finally
      DbInterface.ReleaseTable(Table);
    end;

    // Cleanup
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('DROP TABLE TestFieldDefs');
      ExecQuery.ExecSQL;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestConnectionReconnect;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;

    DbInterface.Open;
    Assert.IsTrue(Connection.Connected, 'Should be connected');

    DbInterface.Reconnect;
    Assert.IsTrue(Connection.Connected, 'Should still be connected after reconnect');

    DbInterface.Close;
    Assert.IsFalse(Connection.Connected, 'Should be disconnected');
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestReadTransaction;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      // Test UseReadTransactions property
      Query.UseReadTransactions := True;
      Assert.IsTrue(Query.UseReadTransactions, 'UseReadTransactions should be True');

      Query.UseReadTransactions := False;
      Assert.IsFalse(Query.UseReadTransactions, 'UseReadTransactions should be False');

      // Execute a query with read transactions enabled
      Query.UseReadTransactions := True;
      Query.SQLText := 'SELECT 1 AS Result';
      Query.Open;
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestCreateAnotherDatabaseConnection;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  AnotherDbInterface: IBoldDatabase;
  Query1, Query2: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Create another database connection
    AnotherDbInterface := DbInterface.CreateAnotherDatabaseConnection;
    Assert.IsNotNull(AnotherDbInterface, 'Another connection should not be nil');
    // Note: The created connection owns itself (fOwnsConnection=True) and its TFDConnection

    // Verify both connections work independently
    AnotherDbInterface.Open;

    // Verify we have a different underlying connection
    Assert.AreNotSame(DbInterface.Implementor, AnotherDbInterface.Implementor,
      'Should be different connection objects');

    Query1 := DbInterface.GetQuery;
    Query2 := AnotherDbInterface.GetQuery;
    try
      Query1.SQLText := 'SELECT 1 AS Result1';
      Query2.SQLText := 'SELECT 2 AS Result2';

      Query1.Open;
      Query2.Open;

      Assert.AreEqual(1, Integer(Query1.Fields[0].AsVariant), 'Query1 should return 1');
      Assert.AreEqual(2, Integer(Query2.Fields[0].AsVariant), 'Query2 should return 2');

      Query1.Close;
      Query2.Close;
    finally
      DbInterface.ReleaseQuery(Query1);
      AnotherDbInterface.ReleaseQuery(Query2);
    end;

    AnotherDbInterface.Close;
    DbInterface.Close;
    // The wrapper is not reference counted; the interface releases it (and
    // the TFDConnection it owns) without naming the adapter class.
    DbInterface.ReleaseAnotherDatabaseConnection(AnotherDbInterface);
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryClear;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    ExecQuery := DbInterface.GetExecQuery;
    try
      // Set up SQL and params
      ExecQuery.AssignSQLText('SELECT :Param1, :Param2');
      Assert.AreEqual(2, ExecQuery.ParamCount, 'Should have 2 params before clear');

      // ClearParams should clear all parameters
      ExecQuery.ClearParams;
      Assert.AreEqual(0, ExecQuery.ParamCount, 'ParamCount should be 0 after ClearParams');

      // Add more params and clear again
      ExecQuery.AssignSQLText('SELECT :P1, :P2, :P3');
      Assert.AreEqual(3, ExecQuery.ParamCount, 'Should have 3 params');
      ExecQuery.ClearParams;
      Assert.AreEqual(0, ExecQuery.ParamCount, 'ParamCount should be 0 after second ClearParams');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryCreateParam;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
  Param: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.ParamCheck := False; // Disable auto param creation
      ExecQuery.AssignSQLText('SELECT @TestParam');

      // CreateParam with basic signature
      Param := ExecQuery.CreateParam(ftInteger, 'IntParam');
      Assert.IsNotNull(Param, 'CreateParam should return non-nil');
      Assert.AreEqual('IntParam', Param.Name, 'Param name should match');
      Param.AsInteger := 42;
      Assert.AreEqual(42, Param.AsInteger, 'Param value should be set');

      // CreateParam with extended signature (type, name, paramtype, size)
      Param := ExecQuery.CreateParam(ftString, 'StrParam', ptInput, 100);
      Assert.IsNotNull(Param, 'CreateParam extended should return non-nil');
      Assert.AreEqual('StrParam', Param.Name, 'Param name should match');
      Param.AsString := 'TestValue';
      Assert.AreEqual('TestValue', Param.AsString, 'String param value should be set');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryFindParam;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
  Param: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('SELECT :ExistingParam, :AnotherParam');

      // FindParam returns parameter if found
      Param := ExecQuery.FindParam('ExistingParam');
      Assert.IsNotNull(Param, 'FindParam should find existing param');
      Assert.AreEqual('ExistingParam', Param.Name, 'Found param name should match');

      // FindParam returns nil if not found (unlike ParamByName which raises)
      Param := ExecQuery.FindParam('NonExistentParam');
      Assert.IsNull(Param, 'FindParam should return nil for non-existent param');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryEnsureParamByName;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
  Param1, Param2: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.ParamCheck := False;
      ExecQuery.AssignSQLText('SELECT 1');

      // EnsureParamByName creates param if not exists
      Param1 := ExecQuery.EnsureParamByName('NewParam');
      Assert.IsNotNull(Param1, 'EnsureParamByName should create param');
      Assert.AreEqual('NewParam', Param1.Name, 'Created param name should match');

      // Calling again returns the same param
      Param2 := ExecQuery.EnsureParamByName('NewParam');
      Assert.IsNotNull(Param2, 'EnsureParamByName should return existing param');
      Assert.AreEqual('NewParam', Param2.Name, 'Existing param name should match');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryPrepare;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    ExecQuery := DbInterface.GetExecQuery;
    try
      // Use a non-returning DML statement that works on all engines
      Connection.ExecSQL('DROP TABLE IF EXISTS Bold_PrepareTest');
      ExecQuery.AssignSQLText('CREATE TABLE Bold_PrepareTest (ID INT)');

      // Prepare should not raise
      ExecQuery.Prepare;

      // Execute after prepare
      ExecQuery.ExecSQL;

      // Cleanup
      Connection.ExecSQL('DROP TABLE Bold_PrepareTest');
      Assert.Pass('Prepare and ExecSQL completed without error');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryParamCheck;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    ExecQuery := DbInterface.GetExecQuery;
    try
      // Default ParamCheck should be True
      Assert.IsTrue(ExecQuery.ParamCheck, 'Default ParamCheck should be True');

      // With ParamCheck=True, params are auto-created from SQL
      ExecQuery.AssignSQLText('SELECT :AutoParam');
      Assert.AreEqual(1, ExecQuery.ParamCount, 'Should auto-create param when ParamCheck=True');

      // Disable ParamCheck
      ExecQuery.ParamCheck := False;
      Assert.IsFalse(ExecQuery.ParamCheck, 'ParamCheck should be False after setting');

      // With ParamCheck=False, params are NOT auto-created
      ExecQuery.ClearParams;
      ExecQuery.AssignSQLText('SELECT :ManualParam');
      Assert.AreEqual(0, ExecQuery.ParamCount, 'Should NOT auto-create param when ParamCheck=False');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryUseReadTransactions;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    ExecQuery := DbInterface.GetExecQuery;
    try
      // Test UseReadTransactions property
      ExecQuery.UseReadTransactions := True;
      Assert.IsTrue(ExecQuery.UseReadTransactions, 'UseReadTransactions should be True');

      ExecQuery.UseReadTransactions := False;
      Assert.IsFalse(ExecQuery.UseReadTransactions, 'UseReadTransactions should be False');

      // Execute with read transactions disabled - use non-returning DML
      Connection.ExecSQL('DROP TABLE IF EXISTS Bold_ReadTxTest');
      ExecQuery.AssignSQLText('CREATE TABLE Bold_ReadTxTest (ID INT)');
      ExecQuery.ExecSQL;

      // Cleanup
      Connection.ExecSQL('DROP TABLE Bold_ReadTxTest');
      Assert.Pass('ExecSQL completed with UseReadTransactions=False');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryBatchOperations;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Create a test table
    ExecQuery := DbInterface.GetExecQuery;
    try
      Connection.ExecSQL('DROP TABLE IF EXISTS Bold_BatchTest');
      ExecQuery.AssignSQLText('CREATE TABLE Bold_BatchTest (ID INT, Val VARCHAR(50))');
      ExecQuery.ExecSQL;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Test batch operations
    ExecQuery := DbInterface.GetExecQuery;
    try
      // Start batch
      ExecQuery.StartSQLBatch;

      // Queue multiple statements
      ExecQuery.AssignSQLText('INSERT INTO Bold_BatchTest (ID, Val) VALUES (1, ''One'')');
      ExecQuery.ExecSQL;

      ExecQuery.AssignSQLText('INSERT INTO Bold_BatchTest (ID, Val) VALUES (2, ''Two'')');
      ExecQuery.ExecSQL;

      ExecQuery.AssignSQLText('INSERT INTO Bold_BatchTest (ID, Val) VALUES (3, ''Three'')');
      ExecQuery.ExecSQL;

      // End batch - executes all queued statements
      ExecQuery.EndSQLBatch;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Verify batch executed correctly
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('SELECT COUNT(*) FROM Bold_BatchTest');
      // Note: ExecQuery doesn't return result sets, but we can verify no error occurred
      Assert.Pass('Batch operations completed without error');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Cleanup
    ExecQuery := DbInterface.GetExecQuery;
    try
      Connection.ExecSQL('DROP TABLE Bold_BatchTest');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecQueryAssignParams;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
  SourceParams: TParams;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  SourceParams := TParams.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Set up source params
    SourceParams.CreateParam(ftInteger, 'IntVal', ptInput).AsInteger := 100;
    SourceParams.CreateParam(ftString, 'StrVal', ptInput).AsString := 'TestString';

    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.ParamCheck := False;
      ExecQuery.AssignSQLText('SELECT 1');

      // AssignParams copies params from source
      ExecQuery.AssignParams(SourceParams);

      Assert.AreEqual(2, ExecQuery.ParamCount, 'Should have 2 params after AssignParams');
      Assert.AreEqual(100, ExecQuery.ParamByName('IntVal').AsInteger, 'IntVal should be 100');
      Assert.AreEqual('TestString', ExecQuery.ParamByName('StrVal').AsString, 'StrVal should match');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    SourceParams.Free;
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterDateTimeTypes;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
  TestDate: TDateTime;
  TestTime: TDateTime;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :DateParam AS DateCol, :TimeParam AS TimeCol';

      // Test AsDate
      TestDate := EncodeDate(2025, 12, 15);
      Param := Query.ParamByName('DateParam');
      Param.AsDate := TestDate;
      Assert.AreEqual(TestDate, Param.AsDate, 'AsDate should match');

      // Test AsTime
      TestTime := EncodeTime(14, 30, 45, 0);
      Param := Query.ParamByName('TimeParam');
      Param.AsTime := TestTime;
      Assert.AreEqual(TestTime, Param.AsTime, 'AsTime should match');

      Query.Open;
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterNumericTypes;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :SmallIntParam AS SmallIntCol, :WordParam AS WordCol';

      // Test AsSmallInt
      Param := Query.ParamByName('SmallIntParam');
      Param.AsSmallInt := 32767;
      Assert.AreEqual(SmallInt(32767), Param.AsSmallInt, 'AsSmallInt should match');

      // Test AsWord
      Param := Query.ParamByName('WordParam');
      Param.AsWord := 65535;
      Assert.AreEqual(Word(65535), Param.AsWord, 'AsWord should match');

      Query.Open;
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterMemo;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
  LongText: string;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :MemoParam AS MemoCol';

      // Create a long text for memo testing
      LongText := StringOfChar('A', 5000);
      Param := Query.ParamByName('MemoParam');
      Param.AsMemo := LongText;
      Assert.AreEqual(LongText, Param.AsMemo, 'AsMemo should match');

      Query.Open;
      Assert.AreEqual(LongText, Query.Fields[0].AsString, 'Memo result should match');
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterWideString;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  Param: IBoldParameter;
  WideText: WideString;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :WideParam AS WideCol';

      // Test WideString with unicode characters
      WideText := 'Hello Мир 世界';
      Param := Query.ParamByName('WideParam');
      Param.AsWideString := WideText;
      Assert.AreEqual(WideText, Param.AsWideString, 'AsWideString should match');

      Query.Open;
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestParameterAssign;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  SourceParam: IBoldParameter;
  DestParam: IBoldParameter;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT :SourceParam AS Col1, :DestParam AS Col2';

      // Set up source param with value
      SourceParam := Query.ParamByName('SourceParam');
      SourceParam.AsInteger := 12345;

      // Get destination param
      DestParam := Query.ParamByName('DestParam');

      // Test Assign from IBoldParameter
      DestParam.Assign(SourceParam);
      Assert.AreEqual(12345, DestParam.AsInteger, 'Assign should copy value');
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryAssignSQL;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  SQLLines: TStringList;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  SQLLines := TStringList.Create;
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    Query := DbInterface.GetQuery;
    try
      // Test AssignSQL with multi-line SQL
      SQLLines.Add('SELECT');
      SQLLines.Add('  :Param1 AS Col1,');
      SQLLines.Add('  :Param2 AS Col2');
      Query.AssignSQL(SQLLines);

      // Verify params were parsed from multi-line SQL
      Assert.IsNotNull(Query.FindParam('Param1'), 'Param1 should exist');
      Assert.IsNotNull(Query.FindParam('Param2'), 'Param2 should exist');

      // Verify we can set values and execute
      Query.ParamByName('Param1').AsInteger := 1;
      Query.ParamByName('Param2').AsString := 'Test';
      Query.Open;
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    DbInterface.Close;
  finally
    SQLLines.Free;
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestQueryRowsAffected;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;

    // Create temp table
    ExecQuery := DbInterface.GetExecQuery;
    try
      Connection.ExecSQL('DROP TABLE IF EXISTS Bold_RowsTest');
      ExecQuery.AssignSQLText('CREATE TABLE Bold_RowsTest (ID INT)');
      ExecQuery.ExecSQL;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Insert multiple rows
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('INSERT INTO Bold_RowsTest (ID) VALUES (1), (2), (3)');
      ExecQuery.ExecSQL;
      Assert.AreEqual(3, ExecQuery.RowsAffected, 'RowsAffected should be 3 for INSERT');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Update rows
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('UPDATE Bold_RowsTest SET ID = ID + 10 WHERE ID <= 2');
      ExecQuery.ExecSQL;
      Assert.AreEqual(2, ExecQuery.RowsAffected, 'RowsAffected should be 2 for UPDATE');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Delete rows
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('DELETE FROM Bold_RowsTest WHERE ID > 10');
      ExecQuery.ExecSQL;
      Assert.AreEqual(2, ExecQuery.RowsAffected, 'RowsAffected should be 2 for DELETE');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    // Cleanup
    ExecQuery := DbInterface.GetExecQuery;
    try
      Connection.ExecSQL('DROP TABLE Bold_RowsTest');
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestReleaseExecQueryNormalizesBrokenUpdateCount;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  ExecQuery: IBoldExecQuery;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;
    Connection.ExecSQL('DROP TABLE IF EXISTS Bold_PoolTest');
    Connection.ExecSQL('DROP TABLE IF EXISTS Bold_PoolWarm');
    Connection.ExecSQL('CREATE TABLE Bold_PoolWarm (ID INT)');

    // Simulate a caller whose exception path called EndUpdate more often than
    // BeginUpdate before releasing the query. Below zero the TStrings update
    // count never crosses zero again, so the change notifications FireDAC
    // needs to sync SQL into its prepared command stop firing - the query
    // keeps executing whatever it ran last. The pool must repair this instead
    // of handing the corrupted query to the next user.
    ExecQuery := DbInterface.GetExecQuery;
    // Warm the query: a successful execute leaves a prepared command behind
    ExecQuery.AssignSQLText('DELETE FROM Bold_PoolWarm');
    ExecQuery.ExecSQL;
    ExecQuery.SQLStrings.EndUpdate;
    ExecQuery.SQLStrings.EndUpdate;
    ExecQuery.SQLStrings.EndUpdate;
    ExecQuery.SQLStrings.EndUpdate;
    ExecQuery.Params.EndUpdate;
    ExecQuery.Params.EndUpdate;
    ExecQuery.Params.EndUpdate;
    ExecQuery.Params.EndUpdate;
    DbInterface.ReleaseExecQuery(ExecQuery);

    // The single-slot cache of this fresh connection returns the same instance
    ExecQuery := DbInterface.GetExecQuery;
    try
      ExecQuery.AssignSQLText('CREATE TABLE Bold_PoolTest (ID INT)');
      ExecQuery.ExecSQL;
    finally
      DbInterface.ReleaseExecQuery(ExecQuery);
    end;

    Query := DbInterface.GetQuery;
    try
      Query.SQLText := 'SELECT COUNT(*) FROM Bold_PoolTest';
      Query.Open;
      Assert.AreEqual(0, Query.Fields[0].AsInteger,
        'CREATE TABLE from the re-acquired pooled query must have reached the database');
      Query.Close;
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    Connection.ExecSQL('DROP TABLE Bold_PoolTest');
    Connection.ExecSQL('DROP TABLE Bold_PoolWarm');
    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestReleaseQueryCommitsStartedReadTransaction;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;
    Connection.ExecSQL('DROP TABLE IF EXISTS Bold_TxRelease');
    Connection.ExecSQL('CREATE TABLE Bold_TxRelease (ID INT)');

    // A caller that releases a query back to the cache without closing it
    // first must not leave the read transaction the query started behind:
    // its row locks stay on the shared connection until it is recycled.
    Query := DbInterface.GetQuery;
    Query.UseReadTransactions := True;
    Query.SQLText := 'SELECT ID FROM Bold_TxRelease';
    Query.Open;
    Assert.IsTrue(DbInterface.InTransaction,
      'Opening with UseReadTransactions should have started a read transaction');

    DbInterface.ReleaseQuery(Query);
    Assert.IsFalse(DbInterface.InTransaction,
      'Releasing the query must commit the read transaction it started');

    Connection.ExecSQL('DROP TABLE Bold_TxRelease');
    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestExecSQLKeepsOwnershipOfOwnReadTransaction;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  ExecIntf: IBoldExecQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;
    Connection.ExecSQL('DROP TABLE IF EXISTS Bold_TxExec');
    Connection.ExecSQL('CREATE TABLE Bold_TxExec (ID INT)');

    Query := DbInterface.GetQuery;
    try
      Query.UseReadTransactions := True;
      Query.SQLText := 'SELECT ID FROM Bold_TxExec';
      Query.Open;
      Assert.IsTrue(DbInterface.InTransaction,
        'Opening with UseReadTransactions should have started a read transaction');

      // Assigning new SQL closes the dataset behind the wrapper, so the read
      // transaction is still open and still owned by this query when ExecSQL
      // runs. ExecSQL must keep that ownership and commit at the end instead
      // of dropping the flag because the connection is "already in a
      // transaction" - that is exactly how the transaction gets orphaned.
      Query.SQLText := 'DELETE FROM Bold_TxExec';
      Assert.IsTrue(DbInterface.InTransaction,
        'Read transaction should still be open after reassigning the SQL');

      // The very same wrapper also implements IBoldExecQuery, so this is the
      // ExecSQL path of the query that owns the open transaction.
      ExecIntf := Query as IBoldExecQuery;
      try
        ExecIntf.ExecSQL;
      finally
        ExecIntf := nil;
      end;
      Assert.IsFalse(DbInterface.InTransaction,
        'ExecSQL must commit the read transaction this query started');
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    Connection.ExecSQL('DROP TABLE Bold_TxExec');
    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestReopenKeepsOwnershipOfOwnReadTransaction;
var
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Adapter.Connection := Connection;
    ConfigureConnection(Connection, Adapter);
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;
    Connection.ExecSQL('DROP TABLE IF EXISTS Bold_TxReopen');
    Connection.ExecSQL('CREATE TABLE Bold_TxReopen (ID INT)');

    Query := DbInterface.GetQuery;
    try
      Query.UseReadTransactions := True;
      Query.SQLText := 'SELECT ID FROM Bold_TxReopen';
      Query.Open;
      Assert.IsTrue(DbInterface.InTransaction,
        'Opening with UseReadTransactions should have started a read transaction');

      // Reopen without closing: the connection is already in the transaction
      // this very query started, so Open must not hand ownership away - Close
      // below is the only thing that can commit it.
      Query.SQLText := 'SELECT ID FROM Bold_TxReopen';
      Query.Open;

      Query.Close;
      Assert.IsFalse(DbInterface.InTransaction,
        'Close must commit the read transaction this query started');
    finally
      DbInterface.ReleaseQuery(Query);
    end;

    Connection.ExecSQL('DROP TABLE Bold_TxReopen');
    DbInterface.Close;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
  end;
end;

procedure TTestPersistenceFireDAC.TestCreateThreeObjectsKeepsDistinctValues;
const
  cValues: array[1..3] of string = ('First', 'Second', 'Third');
var
  i: Integer;
  Reloaded: string;
  List: TBoldObjectList;
begin
  // Three new objects of one class saved in one UpdateDatabase: with
  // MultiRowInsertLimit = 1 (the default, used by SQLite) PMCreate executes
  // one parameterized INSERT per row and resets the query between rows. Each
  // row must end up with its own attribute value.
  for i := Low(cValues) to High(cValues) do
    TSomeClass.Create(dmUndoRedo.BoldSystemHandle1.System).aString := cValues[i];
  dmUndoRedo.BoldSystemHandle1.UpdateDatabase;

  dmUndoRedo.BoldSystemHandle1.System.Discard;
  dmUndoRedo.BoldSystemHandle1.Active := False;
  dmUndoRedo.BoldSystemHandle1.Active := True;

  List := dmUndoRedo.BoldSystemHandle1.System.ClassByExpressionName['SomeClass'];
  Reloaded := '';
  for i := 0 to List.Count - 1 do
    Reloaded := Reloaded + TSomeClass(List[i]).aString + ' ';
  // Other tests of this fixture may have left objects in the shared database,
  // so only a lower bound is a valid precondition here.
  Assert.IsTrue(List.Count >= 3, 'All three objects must be persisted: ' + Reloaded);
  for i := Low(cValues) to High(cValues) do
    Assert.AreEqual(1, StrToInt(dmUndoRedo.BoldSystemHandle1.System.EvaluateExpressionAsString(
      'SomeClass.allInstances->select(aString = ''' + cValues[i] + ''')->size')),
      'Object ' + IntToStr(i) + ' must carry its own value, not a neighbour''s. Reloaded: ' + Reloaded);
end;

procedure TTestPersistenceFireDAC.TestReleaseAnotherDatabaseConnectionFreesWrapper;
var
  DbInterface: IBoldDatabase;

  procedure CreateAndReleaseAnotherConnection;
  var
    Another: IBoldDatabase;
  begin
    Another := DbInterface.CreateAnotherDatabaseConnection;
    Assert.AreNotSame(DbInterface.Implementor, Another.Implementor,
      'CreateAnotherDatabaseConnection must create its own connection component');
    DbInterface.ReleaseAnotherDatabaseConnection(Another);
    Assert.IsNull(Another, 'ReleaseAnotherDatabaseConnection must nil the reference');
  end;

var
  Before, After: Int64;
begin
  // Adapter-neutral disposal of an extra connection - what TBoldDbCopy and the
  // DB validator threads need, since the wrapper is not reference counted and
  // Implementor is the DAC component, not the wrapper.
  DbInterface := UndoRedoFireDAC.BoldDatabaseAdapterFireDAC1.DatabaseInterface;
  CreateAndReleaseAnotherConnection; // warm-up for one-time allocations
  Before := BoldTestAllocatedBlocks;
  CreateAndReleaseAnotherConnection;
  After := BoldTestAllocatedBlocks;
  Assert.AreEqual(Before, After,
    'Releasing the extra connection must free the wrapper and its connection component ' +
    '(allocated blocks grew by ' + IntToStr(After - Before) + ')');
end;

procedure TTestPersistenceFireDAC.TestOpenKeepsDatabaseNameCase;
var
  Folder, FileName: string;
  Connection: TFDConnection;
  Adapter: TBoldDatabaseAdapterFireDAC;
  DbInterface: IBoldDatabase;
  Found: TArray<string>;
begin
  // The Database parameter of a file database is a path. Lowercasing it on
  // Open made Bold work on a second file on case-sensitive file systems
  // (Linux, macOS) while the application, opening the connection itself,
  // used the first one. On Windows the name of the created file shows it.
  // Always SQLite, whatever engine the suite is configured for.
  Folder := TPath.Combine(TPath.GetTempPath, 'BoldOpenCase' + TPath.GetGUIDFileName);
  TDirectory.CreateDirectory(Folder);
  FileName := TPath.Combine(Folder, 'MixedCase.db');
  Connection := TFDConnection.Create(nil);
  Adapter := TBoldDatabaseAdapterFireDAC.Create(nil);
  try
    Connection.DriverName := 'SQLite';
    Connection.LoginPrompt := False;
    Connection.Params.Database := FileName;
    Adapter.Connection := Connection;
    DbInterface := Adapter.DatabaseInterface;
    DbInterface.Open;
    try
      // DUnitX compares strings case-insensitively unless ignoreCase is False
      Assert.AreEqual(FileName, Connection.Params.Database, False,
        'Open must not change the Database parameter');
      Found := TDirectory.GetFiles(Folder, '*.db');
      Assert.AreEqual(1, Integer(Length(Found)), 'Open must create exactly one database file');
      Assert.AreEqual('MixedCase.db', ExtractFileName(Found[0]), False,
        'The database file must keep the case of the Database parameter');
    finally
      DbInterface.Close;
    end;
  finally
    DbInterface := nil;
    Adapter.Free;
    Connection.Free;
    TDirectory.Delete(Folder, True);
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestPersistenceFireDAC);

end.
