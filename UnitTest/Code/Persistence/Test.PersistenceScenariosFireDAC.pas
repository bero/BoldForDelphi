unit Test.PersistenceScenariosFireDAC;

{ The adapter-neutral persistence scenarios (BoldPersistenceScenarios) run on
  the FireDAC adapter. Twin: UniDAC\Test.PersistenceScenariosUniDAC. }

interface

uses
  DUnitX.TestFramework,
  BoldTestCaseFireDAC,
  BoldPersistenceScenarios;

type
  [TestFixture]
  [Category('Persistence')]
  TTestPersistenceScenariosFireDAC = class(TBoldTestCaseFireDAC)
  private
    FScenarios: TBoldPersistenceScenarios;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  public
    [Test]
    [Category('DB')]
    procedure ThreeObjectsKeepDistinctValues;
    [Test]
    [Category('DB')]
    procedure BatchedCreateRoundTrips;
    [Test]
    [Category('DB')]
    procedure BatchedMixedUpdateRoundTrips;
    [Test]
    [Category('DB')]
    procedure BatchReleasesQueryWithParamCheckRestored;
    [Test]
    [Category('DB')]
    procedure FailedBatchLeavesSystemUsable;
    [Test]
    [Category('DB')]
    procedure StringKeepsUnicode;
    [Test]
    [Category('DB')]
    procedure LongStringKeepsUnicode;
    [Test]
    [Category('DB')]
    procedure UnicodeParameterFindsObject;
    [Test]
    [Category('DB')]
    procedure CopiedFieldAfterNewText;
    [Test]
    [Category('DB')]
    procedure StringParameterTypeFollowsTheConfig;
    [Test]
    [Category('DB')]
    procedure SQLiteApplicationQueryIsLeftAlone;
    [Test]
    [Category('DB')]
    procedure SQLiteTextSavedAsAnsiIsStillRead;
  end;

implementation

uses
  System.SysUtils,
  Data.DB,
  FireDAC.Comp.Client,
  BoldDBInterfaces,
  BoldSQLDatabaseConfig,
  BoldSystem;

procedure TTestPersistenceScenariosFireDAC.SetUp;
begin
  inherited;
  FScenarios := TBoldPersistenceScenarios.Create(SystemHandle, DatabaseAdapter);
end;

procedure TTestPersistenceScenariosFireDAC.TearDown;
begin
  FreeAndNil(FScenarios);
  inherited;
end;

procedure TTestPersistenceScenariosFireDAC.ThreeObjectsKeepDistinctValues;
begin
  FScenarios.ThreeObjectsKeepDistinctValues;
end;

procedure TTestPersistenceScenariosFireDAC.BatchedCreateRoundTrips;
begin
  FScenarios.BatchedCreateRoundTrips;
end;

procedure TTestPersistenceScenariosFireDAC.BatchedMixedUpdateRoundTrips;
begin
  FScenarios.BatchedMixedUpdateRoundTrips;
end;

procedure TTestPersistenceScenariosFireDAC.BatchReleasesQueryWithParamCheckRestored;
begin
  FScenarios.BatchReleasesQueryWithParamCheckRestored;
end;

procedure TTestPersistenceScenariosFireDAC.FailedBatchLeavesSystemUsable;
begin
  FScenarios.FailedBatchLeavesSystemUsable;
end;

procedure TTestPersistenceScenariosFireDAC.StringKeepsUnicode;
begin
  FScenarios.StringKeepsUnicode;
end;

procedure TTestPersistenceScenariosFireDAC.LongStringKeepsUnicode;
begin
  FScenarios.LongStringKeepsUnicode;
end;

procedure TTestPersistenceScenariosFireDAC.UnicodeParameterFindsObject;
begin
  FScenarios.UnicodeParameterFindsObject;
end;

procedure TTestPersistenceScenariosFireDAC.CopiedFieldAfterNewText;
begin
  FScenarios.CopiedFieldAfterNewText;
end;

procedure TTestPersistenceScenariosFireDAC.StringParameterTypeFollowsTheConfig;
var
  Config: TBoldSQLDataBaseConfig;
  Query: IBoldExecQuery;

  // A new name for each step: a parameter that is used again keeps its type
  function TypeOfString(const AParam: string): TFieldType;
  begin
    Query.ParamCheck := True;
    Query.AssignSQLText('UPDATE TestClass SET Name = :' + AParam);
    Query.ParamByName(AParam).AsString := 'x';
    Result := Query.ParamByName(AParam).DataType;
  end;

begin
  Config := DatabaseAdapter.SQLDatabaseConfig;
  Query := DatabaseAdapter.DatabaseInterface.GetExecQuery;
  try
    if Config.IsSQLServerEngine then
    begin
      Assert.AreEqual(ftString, TypeOfString('P1'), 'VARCHAR columns of SQL Server');
      Config.ColumnTypeForString := 'NVARCHAR(%d)';
    end;
    Assert.AreEqual(ftWideString, TypeOfString('P2'), 'The default');
    Config.TreatStringFieldAsUnicode := False;
    Assert.AreEqual(ftString, TypeOfString('P3'), 'TreatStringFieldAsUnicode is off');
  finally
    DatabaseAdapter.DatabaseInterface.ReleaseExecQuery(Query);
  end;
end;

// An application may have its own queries, with persistent fields, on Bold's connection.
procedure TTestPersistenceScenariosFireDAC.SQLiteApplicationQueryIsLeftAlone;
var
  Query: TFDQuery;
  Field: TStringField;
begin
  if not SameText(FDConnection.Params.DriverID, 'SQLite') then
  begin
    Assert.Pass('SQLite only');
    Exit;
  end;
  SetAttributeAsString(CreateObject('TestClass'), 'Name', 'abc');
  SystemHandle.UpdateDatabase;
  Assert.AreEqual(1, SystemHandle.System.ClassByExpressionName['TestClass'].Count);
  Query := TFDQuery.Create(nil);
  try
    Query.Connection := FDConnection;
    Query.SQL.Text := 'SELECT Name FROM TestClass WHERE Name = ''abc''';
    Field := TStringField.Create(Query);
    Field.FieldName := 'Name';
    Field.Size := 255;
    Field.DataSet := Query;
    Query.Open;
    Assert.AreEqual('abc', Field.AsString);
  finally
    Query.Free;
  end;
end;

// A database that Bold 27.1.0 wrote
procedure TTestPersistenceScenariosFireDAC.SQLiteTextSavedAsAnsiIsStillRead;
const
  cText = #$00E5#$00E4#$00F6;
var
  Obj: TBoldObject;

  procedure Reopen(AUnicode: Boolean);
  begin
    SystemHandle.Active := False;
    FDConnection.Close;
    DatabaseAdapter.SQLDatabaseConfig.TreatStringFieldAsUnicode := AUnicode;
    DatabaseAdapter.DatabaseInterface.Open;
    SystemHandle.Active := True;
  end;

begin
  if not SameText(FDConnection.Params.DriverID, 'SQLite') then
  begin
    Assert.Pass('SQLite only');
    Exit;
  end;
  Reopen(False);
  Obj := CreateObject('TestClass');
  SetAttributeAsString(Obj, 'Name', cText);
  SystemHandle.UpdateDatabase;
  Reopen(True);
  Assert.AreEqual(1, SystemHandle.System.ClassByExpressionName['TestClass'].Count);
  Obj := SystemHandle.System.ClassByExpressionName['TestClass'][0];
  Assert.AreEqual(cText, GetAttributeAsString(Obj, 'Name'));
end;

initialization
  TDUnitX.RegisterTestFixture(TTestPersistenceScenariosFireDAC);

end.
