unit BoldPersistenceScenarios;

{******************************************************************************}
{                                                                              }
{  BoldPersistenceScenarios - adapter-neutral persistence scenarios            }
{                                                                              }
{  The scenarios behind the #88 (PMCreate row reset) and #80 (UseBatchQueries) }
{  regression tests, written once against the code-built test system of        }
{  TBoldTestCasePersistence so that the same bodies run on every adapter the   }
{  build has: TTestPersistenceScenariosFireDAC in the default configuration,   }
{  TTestPersistenceScenariosUniDAC under DebugUniDAC, and                      }
{  TTestPersistenceScenariosZeos under Free Pascal. The fixtures are thin -    }
{  one test per scenario that forwards here.                                   }
{                                                                              }
{******************************************************************************}

interface

uses
  SysUtils,
  BoldTestFramework,
  BoldSystemHandle,
  BoldSystem,
  BoldDBInterfaces,
  BoldSQLDatabaseConfig,
  BoldAbstractDatabaseAdapter,
  BoldLogHandler,
  Test.BoldBatchQueries;

type
  TBoldPersistenceScenarios = class
  private
    FSystemHandle: TBoldSystemHandle;
    FAdapter: TBoldAbstractDatabaseAdapter;
    FCapture: TBatchSQLCapture;
    FSavedHandler: TBoldLogHandler;
    function System: TBoldSystem;
    function Config: TBoldSQLDataBaseConfig;
    function Database: IBoldDatabase;
    function NewTestObject(const AName: string): TBoldObject;
    procedure Save;
    procedure ReloadFromDatabase;
    function SavedObjectCount: Integer;
    function CountWithName(const AName: string): Integer;
    function AllNames: string;
    function PooledExecQueryImplementor: TObject;
    procedure EnableBatchQueries;
    procedure MakeNameColumnUnicode;
    procedure SetLongText(const AParam: IBoldParameter; const AText: string);
  public
    constructor Create(ASystemHandle: TBoldSystemHandle; AAdapter: TBoldAbstractDatabaseAdapter);
    destructor Destroy; override;

    { #88: three new objects of one class saved in one UpdateDatabase, inserted
      row by row, must each keep their own attribute values. }
    procedure ThreeObjectsKeepDistinctValues;
    { #80: with UseBatchQueries the INSERTs of one save go in one round trip
      and every object still carries its own values. }
    procedure BatchedCreateRoundTrips;
    { #80: update, delete and insert in one save with a forced mid-batch flush. }
    procedure BatchedMixedUpdateRoundTrips;
    { #80: the pooled exec query comes back with ParamCheck restored. }
    procedure BatchReleasesQueryWithParamCheckRestored;
    { #80: a failed batch returns its query to the pool and the retry saves. }
    procedure FailedBatchLeavesSystemUsable;
    { #203: a String attribute keeps characters that no Windows code page has together. }
    procedure StringKeepsUnicode;
    { #203: the same for texts on both sides of the 4000 and 8000 limits, in one prepared query. }
    procedure LongStringKeepsUnicode;
    { #203: such a text is found again, as a parameter of a query and as an OCL variable. }
    procedure UnicodeParameterFindsObject;
    { #203: one prepared query gets a new text and then a value copied from a field, whose
      type can differ, as when several objects of a versioned class are saved. }
    procedure CopiedFieldAfterNewText;
  end;

implementation

uses
  TypInfo,
  DB,
  BoldElements,
  BoldPersistenceControllerDefault;

const
  cTestClass = 'TestClass';
  cNameAttribute = 'Name';
  cInvalidBatchPrefix = 'THIS IS NOT SQL;';
  // Chinese, Cyrillic, Greek and a Swedish letter
  cUnicodeText = 'x' + #$4E2D#$6587#$0416#$03A9#$00E5;

{ TBoldPersistenceScenarios }

constructor TBoldPersistenceScenarios.Create(ASystemHandle: TBoldSystemHandle;
  AAdapter: TBoldAbstractDatabaseAdapter);
begin
  inherited Create;
  FSystemHandle := ASystemHandle;
  FAdapter := AAdapter;
  FCapture := TBatchSQLCapture.Create;
  FSavedHandler := BoldSQLLogHandler;
  BoldSQLLogHandler := FCapture;
end;

destructor TBoldPersistenceScenarios.Destroy;
begin
  BoldSQLLogHandler := FSavedHandler;
  FreeAndNil(FCapture);
  inherited;
end;

function TBoldPersistenceScenarios.System: TBoldSystem;
begin
  result := FSystemHandle.System;
end;

function TBoldPersistenceScenarios.Config: TBoldSQLDataBaseConfig;
begin
  // The adapter's config is the instance the database wrapper reads, so
  // changes here reach the batch and insert code. The fixture recreates the
  // adapter for every test, so nothing needs restoring.
  result := FAdapter.SQLDatabaseConfig;
end;

function TBoldPersistenceScenarios.Database: IBoldDatabase;
begin
  result := (System.PersistenceController as TBoldPersistenceControllerDefault)
    .PersistenceMapper.Database;
end;

function TBoldPersistenceScenarios.NewTestObject(const AName: string): TBoldObject;
begin
  result := System.CreateNewObjectByExpressionName(cTestClass);
  result.BoldMemberByExpressionName[cNameAttribute].AsString := AName;
end;

procedure TBoldPersistenceScenarios.Save;
begin
  FSystemHandle.UpdateDatabase;
end;

procedure TBoldPersistenceScenarios.ReloadFromDatabase;
begin
  System.Discard;
  FSystemHandle.Active := False;
  FSystemHandle.Active := True;
end;

function TBoldPersistenceScenarios.SavedObjectCount: Integer;
begin
  ReloadFromDatabase;
  result := System.ClassByExpressionName[cTestClass].Count;
end;

function TBoldPersistenceScenarios.CountWithName(const AName: string): Integer;
var
  List: TBoldObjectList;
  i: Integer;
begin
  result := 0;
  List := System.ClassByExpressionName[cTestClass];
  for i := 0 to List.Count - 1 do
    if List[i].BoldMemberByExpressionName[cNameAttribute].AsString = AName then
      Inc(result);
end;

function TBoldPersistenceScenarios.AllNames: string;
var
  List: TBoldObjectList;
  i: Integer;
begin
  result := '';
  List := System.ClassByExpressionName[cTestClass];
  for i := 0 to List.Count - 1 do
    result := result + List[i].BoldObjectLocator.BoldObjectID.AsString + '=' +
      List[i].BoldMemberByExpressionName[cNameAttribute].AsString + ' ';
end;

function TBoldPersistenceScenarios.PooledExecQueryImplementor: TObject;
var
  Query: IBoldExecQuery;
begin
  Query := Database.GetExecQuery;
  result := Query.Implementor;
  Database.ReleaseExecQuery(Query);
end;

// Batching is refused on an engine it is not verified on (#95), which
// TTestBoldBatchQueries.TestUnverifiedEngineIsRejected covers. Assert.Pass
// raises, so a batch scenario on such an engine ends here.
procedure TBoldPersistenceScenarios.EnableBatchQueries;
begin
  if not Config.BatchQueriesVerified then
    Assert.Pass(Format('UseBatchQueries is not verified on %s (#95)',
      [GetEnumName(TypeInfo(TBoldDatabaseEngine), Ord(Config.Engine))]));
  Config.UseBatchQueries := True;
end;

procedure TBoldPersistenceScenarios.ThreeObjectsKeepDistinctValues;
const
  cValues: array[1..3] of string = ('First', 'Second', 'Third');
var
  i: Integer;
begin
  // Row-by-row inserts are where PMCreate's per-row parameter reset matters
  // (on FireDAC a reset through the detached TParams view gave the third row
  // the second row's values). Server engines insert multi-row by default, so
  // the limit is forced to 1 on every adapter.
  Config.MultiRowInsertLimit := 1;
  for i := Low(cValues) to High(cValues) do
    NewTestObject(cValues[i]);
  Save;

  Assert.AreEqual(3, SavedObjectCount, 'All three objects must be persisted: ' + AllNames);
  for i := Low(cValues) to High(cValues) do
    Assert.AreEqual(1, CountWithName(cValues[i]),
      'Object ' + IntToStr(i) + ' must carry its own value, not a neighbour''s. Reloaded: ' + AllNames);
end;

procedure TBoldPersistenceScenarios.BatchedCreateRoundTrips;
var
  i: Integer;
begin
  EnableBatchQueries;
  for i := 1 to 3 do
    NewTestObject('Batched ' + IntToStr(i));
  FCapture.Clear;

  Save;

  Assert.IsTrue(FCapture.OccurrenceCount('INSERT INTO') >= 3,
    'Saving three new objects must execute at least three INSERTs ' +
    '(scenario precondition - fewer means the spy is not hooked up): ' + FCapture.CapturedText);
  Assert.AreEqual(1, FCapture.StatementCount('INSERT INTO'),
    'With UseBatchQueries all INSERTs of one UpdateDatabase must be sent in ' +
    'a single round trip: ' + FCapture.CapturedText);
  Assert.AreEqual(3, SavedObjectCount, 'All three batched objects must be readable from the database');
  for i := 1 to 3 do
    Assert.AreEqual(1, CountWithName('Batched ' + IntToStr(i)),
      'Each object must carry its own parameter value, not a neighbour''s: ' +
      AllNames + FCapture.CapturedText);
end;

procedure TBoldPersistenceScenarios.BatchedMixedUpdateRoundTrips;
var
  ObjA, ObjB: TBoldObject;
begin
  EnableBatchQueries;
  ObjA := NewTestObject('A');
  ObjB := NewTestObject('B');
  NewTestObject('C');
  Save;

  // One UpdateDatabase carrying an UPDATE, a DELETE and an INSERT. A low
  // parameter ceiling forces the wrapper to flush mid-batch, exercising the
  // ExecuteBatch re-arm path as well as the final flush in EndSQLBatch.
  ObjA.BoldMemberByExpressionName[cNameAttribute].AsString := 'A updated';
  ObjB.Delete;
  NewTestObject('D');
  Config.MaxBatchQueryParams := 6;
  FCapture.Clear;
  Save;

  Assert.IsTrue(FCapture.OccurrenceCount('UPDATE ') > 0, 'UPDATE expected: ' + FCapture.CapturedText);
  Assert.IsTrue(FCapture.OccurrenceCount('DELETE FROM') > 0, 'DELETE expected: ' + FCapture.CapturedText);
  Assert.IsTrue(FCapture.OccurrenceCount('INSERT INTO') > 0, 'INSERT expected: ' + FCapture.CapturedText);

  Assert.AreEqual(3, SavedObjectCount, 'A, C and D must remain after the mixed batched save: ' + AllNames);
  Assert.AreEqual(1, CountWithName('A updated'), 'The batched UPDATE must have been applied: ' + AllNames);
  Assert.AreEqual(0, CountWithName('B'), 'The batched DELETE must have been applied: ' + AllNames);
  Assert.AreEqual(1, CountWithName('D'), 'The batched INSERT must have been applied: ' + AllNames);
end;

procedure TBoldPersistenceScenarios.BatchReleasesQueryWithParamCheckRestored;
var
  Query: IBoldExecQuery;
begin
  EnableBatchQueries;
  NewTestObject('ParamCheck');
  Save;

  // The batch query is checked out of the connection's pool with
  // ParamCheck := false and must come back with ParamCheck := true, since
  // TBoldMemberSQLMapper.ValueToQuery names its parameters differently
  // depending on that flag.
  Query := Database.GetExecQuery;
  try
    Assert.IsTrue(Query.ParamCheck, 'A pooled exec query must have ParamCheck restored after batch use');
  finally
    Database.ReleaseExecQuery(Query);
  end;
end;

procedure TBoldPersistenceScenarios.FailedBatchLeavesSystemUsable;
var
  Pooled: TObject;
  Query: IBoldExecQuery;
begin
  EnableBatchQueries;
  NewTestObject('First');
  Save;
  Pooled := PooledExecQueryImplementor;

  // Make the batch itself fail at execution: the invalid prefix is prepended
  // to the concatenated statement by ExecuteBatch.
  NewTestObject('Second');
  Config.BatchQueryBegin := cInvalidBatchPrefix;
  try
    Assert.WillRaiseAny(Save, 'A batch starting with invalid SQL must fail');
  finally
    Config.BatchQueryBegin := '';
  end;

  // The failed batch must have been torn down completely: the pooled query
  // is back in the pool, and the retry saves without inheriting parameters
  // or SQL from the failed attempt.
  Query := Database.GetExecQuery;
  try
    Assert.AreSame(Pooled, Query.Implementor, 'FailSQLBatch must return the batch query to the pool');
    Assert.IsTrue(Query.ParamCheck, 'and restore ParamCheck');
    Assert.AreEqual(0, Query.ParamCount, 'and leave no parameters behind');
  finally
    Database.ReleaseExecQuery(Query);
  end;

  Save;
  Assert.AreEqual(2, SavedObjectCount, 'The retried save must persist the object the failed batch dropped: ' + AllNames);
end;

// Bold's VARCHAR(255) column for a String cannot hold the values of these
// scenarios on every engine; whether the adapter sends them is the question.
procedure TBoldPersistenceScenarios.MakeNameColumnUnicode;
var
  Query: IBoldExecQuery;
  SQL: string;
begin
  case FAdapter.DatabaseEngine of
    dbeSQLServer:
    begin
      // The column has a default, and SQL Server refuses to alter it until that is gone
      SQL := 'DECLARE @drop NVARCHAR(400); ' +
        'SELECT @drop = ''ALTER TABLE TestClass DROP CONSTRAINT '' + QUOTENAME(d.name) ' +
        'FROM sys.default_constraints d JOIN sys.columns c ' +
        'ON c.object_id = d.parent_object_id AND c.column_id = d.parent_column_id ' +
        'WHERE d.parent_object_id = OBJECT_ID(''TestClass'') AND c.name = ''Name''; ' +
        'EXEC(@drop); ' +
        'ALTER TABLE TestClass ALTER COLUMN Name NVARCHAR(MAX)';
      Config.ColumnTypeForString := 'NVARCHAR(%d)'; // as an application with such columns does
    end;
    dbePostgres: SQL := 'ALTER TABLE TestClass ALTER COLUMN Name TYPE TEXT';
  else
    Exit; // SQLite has no limit on a column
  end;
  Query := Database.GetExecQuery;
  try
    Query.AssignSQLText(SQL);
    Query.ExecSQL;
  finally
    Database.ReleaseExecQuery(Query);
  end;
end;

procedure TBoldPersistenceScenarios.StringKeepsUnicode;
begin
  MakeNameColumnUnicode;
  NewTestObject(cUnicodeText);
  Save;
  Assert.AreEqual(1, SavedObjectCount, 'Saved objects');
  Assert.AreEqual(1, CountWithName(cUnicodeText), 'The saved text: ' + AllNames);
end;

procedure TBoldPersistenceScenarios.SetLongText(const AParam: IBoldParameter; const AText: string);
begin
  // UniDAC cuts a long text on SQL Server unless the type is set (#210)
  if SameText(FAdapter.ClassName, 'TBoldDatabaseAdapterUniDAC') and Config.IsSQLServerEngine then
    AParam.DataType := ftWideMemo;
  AParam.AsString := AText;
end;

// The model limits the attribute to 255 characters, so these go straight to
// the parameter, in one query as when Bold saves many objects.
procedure TBoldPersistenceScenarios.LongStringKeepsUnicode;
const
  cLengths: array[0..6] of Integer = (6, 10000, 6, 4000, 4001, 8001, 6);
var
  ExecQuery: IBoldExecQuery;
  Query: IBoldQuery;
  IdParam, NameParam: IBoldParameter;
  Text, Saved: string;
  i: Integer;
begin
  MakeNameColumnUnicode;
  NewTestObject('short');
  Save;

  ExecQuery := Database.GetExecQuery;
  Query := Database.GetQuery;
  try
    ExecQuery.AssignSQLText('UPDATE TestClass SET Name = :Name WHERE BOLD_ID > :Id');
    for i := Low(cLengths) to High(cLengths) do
    begin
      Text := '';
      while Length(Text) < cLengths[i] do
        Text := Text + cUnicodeText;
      SetLength(Text, cLengths[i]);
      IdParam := ExecQuery.ParamByName('Id');
      IdParam.AsInteger := 0; // set before the text: a change of its type must not lose this value
      NameParam := ExecQuery.ParamByName('Name');
      SetLongText(NameParam, Text);
      ExecQuery.ExecSQL;

      // The CAST: on SQLite the column is declared VARCHAR(255), and the adapters read no more than that
      if FAdapter.DatabaseEngine in [dbeSQLServer, dbePostgres] then
        Query.AssignSQLText('SELECT Name FROM TestClass')
      else
        Query.AssignSQLText('SELECT CAST(Name AS TEXT) AS Name FROM TestClass');
      Query.Open;
      Saved := Query.FieldByName('Name').AsString;
      Query.Close;
      Assert.AreEqual(Length(Text), Length(Saved), 'Length of the saved text');
      Assert.IsTrue(Text = Saved, 'The saved text begins with: ' + Copy(Saved, 1, 20));
    end;
  finally
    Database.ReleaseQuery(Query);
    Database.ReleaseExecQuery(ExecQuery);
  end;
end;

procedure TBoldPersistenceScenarios.UnicodeParameterFindsObject;
var
  Query: IBoldQuery;
  Vars: TBoldExternalVariableList;
  Found: TBoldIndirectElement;
begin
  MakeNameColumnUnicode;
  NewTestObject(cUnicodeText);
  NewTestObject('other');
  Save;
  ReloadFromDatabase;

  Query := Database.GetQuery;
  try
    Query.AssignSQLText('SELECT BOLD_ID FROM TestClass WHERE Name = :Name');
    Query.ParamByName('Name').AsString := cUnicodeText;
    Query.Open;
    Assert.IsFalse(Query.Eof, 'The query finds the object');
    Query.Close;
  finally
    Database.ReleaseQuery(Query);
  end;

  Found := TBoldIndirectElement.Create;
  Vars := TBoldExternalVariableList.CreateWithStringVariable('v', cUnicodeText, System.Evaluator);
  try
    System.EvaluateExpression('TestClass.allInstances->select(name = v)', Found, True, Vars);
    Assert.AreEqual(1, (Found.Value as TBoldObjectList).Count, 'The OCL in the database finds the object');
  finally
    Vars.Free;
    Found.Free;
  end;
end;

// Both lengths: the field is a memo on some engines and a string on others.
procedure TBoldPersistenceScenarios.CopiedFieldAfterNewText;
const
  cLengths: array[0..1] of Integer = (6, 5000);
var
  ExecQuery: IBoldExecQuery;
  Source: IBoldQuery;
  i: Integer;
begin
  MakeNameColumnUnicode;
  NewTestObject(cUnicodeText);
  Save;

  ExecQuery := Database.GetExecQuery;
  Source := Database.GetQuery;
  try
    ExecQuery.AssignSQLText('UPDATE TestClass SET Name = :Name');
    for i := Low(cLengths) to High(cLengths) do
    begin
      Source.AssignSQLText('SELECT Name FROM TestClass');
      Source.Open;
      SetLongText(ExecQuery.ParamByName('Name'), StringOfChar('x', cLengths[i]));
      ExecQuery.ExecSQL;
      ExecQuery.ParamByName('Name').AssignFieldValue(Source.FieldByName('Name'));
      ExecQuery.ExecSQL;
      ExecQuery.ParamByName('Name').AsAnsiString := 'x'; // an AnsiString attribute
      ExecQuery.ExecSQL;
      ExecQuery.ParamByName('Name').AssignFieldValue(Source.FieldByName('Name'));
      ExecQuery.ExecSQL;
      Source.Close;

      Source.Open;
      Assert.AreEqual(cUnicodeText, Source.FieldByName('Name').AsString, 'The copied text');
      Source.Close;
    end;
  finally
    Database.ReleaseQuery(Source);
    Database.ReleaseExecQuery(ExecQuery);
  end;
end;

end.
