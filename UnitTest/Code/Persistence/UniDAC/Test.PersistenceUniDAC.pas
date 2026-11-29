{$include bold.inc}
unit Test.PersistenceUniDAC;

interface

uses
  DUnitX.TestFramework,
  BoldTestFramework, // BoldTestAllocatedBytes/Blocks
  BoldTestCaseUniDAC;

type
  [TestFixture]
  [Category('Persistence')]
  TTestPersistenceUniDAC = class(TBoldTestCaseUniDAC)
  public
    [Test]
    [Category('Slow')]
    procedure TestCreateObject;
    [Test]
    [Category('Slow')]
    procedure TestPersistAndReload;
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
    procedure TestDestroyFreesCachedQueries;
    [Test]
    [Category('DB')]
    procedure TestFreedTablesFreeTheirTUniTable;
    [Test]
    [Category('DB')]
    procedure TestCreateAnotherDatabaseConnectionOwnsItsConnection;
    [Test]
    procedure TestGetDatabaseErrorKeepsTheOriginalErrorForProvidersWithoutCodeMap;
    // A provider that cannot load its client library was reported as "Unknown Error" (#133)
    [Test]
    procedure TestGetDatabaseErrorReportsAClientLibraryThatCannotBeLoaded;
  end;

implementation

uses
  System.SysUtils,
  DBAccess,
  Uni,
  BoldUniDACInterfaces,
  maan_UndoRedoTestCaseUtils,
  BoldSystem,
  BoldId,
  BoldDefs,
  BoldDBInterfaces;

{ TTestPersistenceUniDAC }

procedure TTestPersistenceUniDAC.TestCreateObject;
var
  Obj: TBoldObject;
begin
  Obj := CreateObject('TestClass');
  Assert.IsNotNull(Obj, 'Object should be created');
  Assert.AreEqual('TestClass', Obj.BoldClassTypeInfo.ExpressionName);
end;

procedure TTestPersistenceUniDAC.TestPersistAndReload;
var
  Obj: TBoldObject;
  ObjId: TBoldObjectId;
  ReloadedObj: TBoldObject;
begin
  // Create object and set attribute
  Obj := CreateObject('TestClass');
  SetAttributeAsString(Obj, 'Name', 'TestValue');

  // Save to database
  UpdateDatabase;

  // Get the ID before refresh
  ObjId := Obj.BoldObjectLocator.BoldObjectID.Clone;
  try
    // Refresh to reload from database
    RefreshSystem;

    // Find the object again and verify
    ReloadedObj := FindObjectById(ObjId);
    Assert.IsNotNull(ReloadedObj, 'Object should be reloaded from database');
    AssertAttributeEquals(ReloadedObj, 'Name', 'TestValue');
  finally
    ObjId.Free;
  end;
end;

procedure TTestPersistenceUniDAC.TestReleaseQueryCommitsStartedReadTransaction;
var
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  DbInterface := UniDACAdapter.DatabaseInterface;
  UniConnection.ExecSQL('DROP TABLE IF EXISTS Bold_TxRelease');
  UniConnection.ExecSQL('CREATE TABLE Bold_TxRelease (ID INT)');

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

  UniConnection.ExecSQL('DROP TABLE Bold_TxRelease');
end;

procedure TTestPersistenceUniDAC.TestExecSQLKeepsOwnershipOfOwnReadTransaction;
var
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
  ExecIntf: IBoldExecQuery;
begin
  DbInterface := UniDACAdapter.DatabaseInterface;
  UniConnection.ExecSQL('DROP TABLE IF EXISTS Bold_TxExec');
  UniConnection.ExecSQL('CREATE TABLE Bold_TxExec (ID INT)');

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

  UniConnection.ExecSQL('DROP TABLE Bold_TxExec');
end;

procedure TTestPersistenceUniDAC.TestReopenKeepsOwnershipOfOwnReadTransaction;
var
  DbInterface: IBoldDatabase;
  Query: IBoldQuery;
begin
  DbInterface := UniDACAdapter.DatabaseInterface;
  UniConnection.ExecSQL('DROP TABLE IF EXISTS Bold_TxReopen');
  UniConnection.ExecSQL('CREATE TABLE Bold_TxReopen (ID INT)');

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

  UniConnection.ExecSQL('DROP TABLE Bold_TxReopen');
end;

procedure TTestPersistenceUniDAC.TestDestroyFreesCachedQueries;

  procedure UseAndDestroyWrapper;
  var
    Wrapper: TBoldUniDACConnection;
    DB: IBoldDatabase;
    Query: IBoldQuery;
    ExecQuery: IBoldExecQuery;
  begin
    // A second wrapper on the fixture's TUniConnection; the wrapper does not
    // own the component, so only the wrapper and its cache go away here.
    Wrapper := TBoldUniDACConnection.Create(UniConnection, UniDACAdapter.SQLDatabaseConfig);
    DB := Wrapper; // the public surface; the wrapper is not reference counted
    try
      Query := DB.GetQuery;
      DB.ReleaseQuery(Query);          // now sits in the wrapper's query cache
      ExecQuery := DB.GetExecQuery;
      DB.ReleaseExecQuery(ExecQuery);  // now sits in the wrapper's exec-query cache
    finally
      DB := nil;
      Wrapper.Free;
    end;
  end;

var
  Before, After: Int64;
begin
  // First pass absorbs one-time allocations of the DAC layer; the second
  // pass must be allocation-neutral: destroying the wrapper has to free the
  // query and exec query it cached, not hand them back to the cache.
  UseAndDestroyWrapper;
  Before := BoldTestAllocatedBlocks;
  UseAndDestroyWrapper;
  After := BoldTestAllocatedBlocks;
  Assert.AreEqual(Before, After,
    'Destroying a TBoldUniDACConnection must free its cached query and exec query ' +
    '(allocated blocks grew by ' + IntToStr(After - Before) + ')');
end;

procedure TTestPersistenceUniDAC.TestFreedTablesFreeTheirTUniTable;

  procedure UseTwoTablesAndDestroyWrapper;
  var
    Wrapper: TBoldUniDACConnection;
    DB: IBoldDatabase;
    Table1, Table2: IBoldTable;
  begin
    // A second wrapper on the fixture's TUniConnection, as in
    // TestDestroyFreesCachedQueries. Both tables are created new: the cache
    // is empty until the first release.
    Wrapper := TBoldUniDACConnection.Create(UniConnection, UniDACAdapter.SQLDatabaseConfig);
    DB := Wrapper; // the public surface; the wrapper is not reference counted
    try
      Table1 := DB.GetTable;
      Table2 := DB.GetTable;
      DB.ReleaseTable(Table1); // now sits in the wrapper's table cache
      DB.ReleaseTable(Table2); // cache occupied: ReleaseTable frees this one
    finally
      DB := nil;
      Wrapper.Free;            // ReleaseCachedObjects frees the cached one
    end;
  end;

var
  Before, After: Int64;
begin
  // GetTable creates the TUniTable without an owner, so the table wrapper is
  // the only thing that can free it - on both paths that free a wrapper.
  UseTwoTablesAndDestroyWrapper; // warm-up for one-time DAC allocations
  Before := BoldTestAllocatedBlocks;
  UseTwoTablesAndDestroyWrapper;
  After := BoldTestAllocatedBlocks;
  Assert.AreEqual(Before, After,
    'Freeing a TBoldUniDACTable must free the TUniTable it wraps ' +
    '(allocated blocks grew by ' + IntToStr(After - Before) + ')');
end;

procedure TTestPersistenceUniDAC.TestCreateAnotherDatabaseConnectionOwnsItsConnection;

  procedure CreateAndFreeAnotherConnection;
  var
    Another: IBoldDatabase;
  begin
    Another := UniDACAdapter.DatabaseInterface.CreateAnotherDatabaseConnection;
    // Implementor is the TUniConnection, so this checks for a new component
    Assert.AreNotSame(UniDACAdapter.DatabaseInterface.Implementor, Another.Implementor,
      'CreateAnotherDatabaseConnection must create its own TUniConnection');
    // The wrapper is not reference counted; the interface releases it without
    // naming the adapter class.
    UniDACAdapter.DatabaseInterface.ReleaseAnotherDatabaseConnection(Another);
  end;

var
  Before, After: Int64;
begin
  // The extra connection's TUniConnection is created by the wrapper, so the
  // wrapper must own it: freeing the wrapper has to free the component too.
  CreateAndFreeAnotherConnection; // warm-up for one-time DAC allocations
  Before := BoldTestAllocatedBlocks;
  CreateAndFreeAnotherConnection;
  After := BoldTestAllocatedBlocks;
  Assert.AreEqual(Before, After,
    'Freeing the wrapper from CreateAnotherDatabaseConnection must free its TUniConnection ' +
    '(allocated blocks grew by ' + IntToStr(After - Before) + ')');
end;

procedure TTestPersistenceUniDAC.TestGetDatabaseErrorKeepsTheOriginalErrorForProvidersWithoutCodeMap;
var
  Conn: TUniConnection;
  Wrapper: TBoldUniDACConnection;
  E: EUniError;
  Err: EBoldDatabaseError;
begin
  { GetDatabaseError translates a UniDAC error into Bold's EBoldDatabaseError. It
    has error-code tables for SQL Server, InterBase and PostgreSQL only; for any
    other provider it must still hand back the original error as a generic
    EBoldDatabaseError, never replace it with an exception of its own - that
    would hide every real database error on that provider. SQLite is such a
    provider (no connection is opened here; only the provider name matters). }
  Conn := TUniConnection.Create(nil);
  try
    Conn.ProviderName := 'SQLite';
    Wrapper := TBoldUniDACConnection.Create(Conn, UniDACAdapter.SQLDatabaseConfig);
    try
      // EUniError wraps the provider's error; ErrorCode 19 is SQLITE_CONSTRAINT
      E := EUniError.Create(EDAError.Create(19, 'UNIQUE constraint failed: SOMECLASS.BOLD_ID'));
      try
        Err := Wrapper.GetDatabaseError(E, 'INSERT INTO SOMECLASS ...');
        try
          Assert.IsNotNull(Err, 'a database error must be produced');
          Assert.IsTrue(Pos('UNIQUE constraint failed', Err.Message) > 0,
            'the original error text must survive the translation: ' + Err.Message);
        finally
          Err.Free;
        end;
      finally
        E.Free;
      end;
    finally
      Wrapper.Free;
    end;
  finally
    Conn.Free;
  end;
end;

procedure TTestPersistenceUniDAC.TestGetDatabaseErrorReportsAClientLibraryThatCannotBeLoaded;
var
  Conn: TUniConnection;
  Wrapper: TBoldUniDACConnection;
  E: Exception;
  Err: EBoldDatabaseError;
begin
  { A provider that cannot load its client library raises a plain Exception with
    an English text, such as InterBase's 'Cannot load client library: ...'. No
    connection is opened here; only the exception matters. }
  Conn := TUniConnection.Create(nil);
  try
    Conn.ProviderName := 'InterBase';
    Wrapper := TBoldUniDACConnection.Create(Conn, UniDACAdapter.SQLDatabaseConfig);
    try
      E := Exception.Create('Cannot load client library: boldmissingclientlibrary.dll');
      try
        Err := Wrapper.GetDatabaseError(E);
        try
          Assert.IsTrue(Err is EBoldDatabaseClientLibraryError, 'mapped to ' + Err.ClassName);
          Assert.IsTrue(Pos(BOLD_DATABASE_CLIENT_LIBRARY_UNIDAC, Err.Message) > 0,
            'names the setting that can give the full path: ' + Err.Message);
          Assert.IsTrue(Pos(E.Message, Err.Message) > 0, 'keeps UniDAC''s text: ' + Err.Message);
        finally
          Err.Free;
        end;
      finally
        E.Free;
      end;
    finally
      Wrapper.Free;
    end;
  finally
    Conn.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestPersistenceUniDAC);

end.
