unit BoldDbEvolutorScenarios;

{ The database evolutor scenarios, written once against the code-built test
  system of TBoldTestCasePersistence so that the same bodies run on every
  adapter the build has: TTestBoldDbEvolutor on the runner's database (FireDAC
  under Delphi, Zeos under Free Pascal), TTestBoldDbEvolutorUniDAC under
  DebugUniDAC. The fixtures are thin - one test per scenario that forwards
  here.

  The evolutor reads the indexes that exist in the database through the
  engine's IndexInfoTemplate and plans a CREATE INDEX for every model index it
  cannot find there. On a database that was just created from the model it
  must plan none - otherwise an evolve fails on, or duplicates, indexes that
  already exist. }

interface

uses
  BoldSystemHandle,
  BoldDBInterfaces,
  BoldPSDescriptionsSQL,
  BoldAbstractDatabaseAdapter;

type
  TBoldDbEvolutorScenarios = class
  private
    FSystemHandle: TBoldSystemHandle;
    FAdapter: TBoldAbstractDatabaseAdapter;
    function Database: IBoldDatabase;
    procedure ExecSQL(const ASQL: string);
    function ModelTables: TBoldSQLDescriptionList;
    function IndexedColumnsOf(const aTableName, aIndexName: string): string;
  public
    constructor Create(ASystemHandle: TBoldSystemHandle; AAdapter: TBoldAbstractDatabaseAdapter);
    procedure EvolveOfUpToDateDatabasePlansNoIndexes;
    procedure EvolveWithoutBoldTablesSaysSo;
    procedure EvolveWithSomeBoldTablesKeepsTheDatabaseError;
    function EvolveError: string;
    procedure CreateTablesKeepsOtherTables;
    procedure CreateTablesRefusesADatabaseWithTables;
    procedure DropModelTables;
    function MissingModelTables: Integer;
    function ModelTableCount: Integer;
    procedure MappingScriptCanBeRunByHand;
    procedure IndexDescriptionListsCompositeColumnsInIndexOrder;
    procedure IndexDescriptionsFlagThePrimaryKeyUnderItsModelName;
    procedure IndexDescriptionsListAnIndexedPrimaryKeyOnce;
    procedure IndexDescriptionsIgnoreSameNamedTableInOtherSchema;
  end;

implementation

uses
  SysUtils,
  StrUtils,
  Classes,
  BoldTestFramework,
  BoldAbstractPersistenceHandleDB,
  BoldSQLDatabaseConfig,
  BoldPersistenceControllerDefault,
  BoldPMappersDefault,
  BoldDbEvolutor;

const
  cNoSuchIndex = '<no such index>';

{ TBoldDbEvolutorScenarios }

constructor TBoldDbEvolutorScenarios.Create(ASystemHandle: TBoldSystemHandle;
  AAdapter: TBoldAbstractDatabaseAdapter);
begin
  inherited Create;
  FSystemHandle := ASystemHandle;
  FAdapter := AAdapter;
end;

function TBoldDbEvolutorScenarios.Database: IBoldDatabase;
begin
  result := FAdapter.DatabaseInterface;
end;

procedure TBoldDbEvolutorScenarios.ExecSQL(const ASQL: string);
var
  Query: IBoldExecQuery;
begin
  Query := Database.GetExecQuery;
  try
    Query.AssignSQLText(ASQL);
    Query.ExecSQL;
  finally
    Database.ReleaseExecQuery(Query);
  end;
end;

function TBoldDbEvolutorScenarios.ModelTables: TBoldSQLDescriptionList;
begin
  Result := (FSystemHandle.PersistenceHandle as TBoldAbstractPersistenceHandleDB).PersistenceControllerDefault.
    PersistenceMapper.PSSystemDescription.SQLTablesList;
end;

function TBoldDbEvolutorScenarios.ModelTableCount: Integer;
begin
  Result := ModelTables.Count;
end;

function TBoldDbEvolutorScenarios.MissingModelTables: Integer;
var
  i: Integer;
begin
  Result := 0;
  Database.Open;
  for i := 0 to ModelTables.Count - 1 do
    if not Database.TableExists(ModelTables[i].SQLName) then
      Inc(Result);
end;

procedure TBoldDbEvolutorScenarios.DropModelTables;
var
  Tables: TBoldSQLDescriptionList;
  i: Integer;
begin
  Tables := ModelTables;
  for i := 0 to Tables.Count - 1 do
    if Database.TableExists(Tables[i].SQLName) then
      ExecSQL('DROP TABLE ' + Tables[i].SQLName);
end;

// The message of the exception that an evolve raises, '' when it raises none.
function TBoldDbEvolutorScenarios.EvolveError: string;
var
  Evolutor: TBoldDataBaseEvolutor;
begin
  // CalculateScript refuses a persistence handle that a running system uses.
  if FSystemHandle.Active then
    FSystemHandle.System.Discard;
  FSystemHandle.Active := False;

  Result := '';
  Evolutor := TBoldDataBaseEvolutor.Create(FSystemHandle.PersistenceHandle as TBoldAbstractPersistenceHandleDB);
  try
    try
      Evolutor.CalculateScript;
    except
      on E: Exception do
        Result := E.Message;
    end;
  finally
    Evolutor.Free;
  end;
end;

// The first generation of a new application: the database is empty.
procedure TBoldDbEvolutorScenarios.EvolveWithoutBoldTablesSaysSo;
var
  Error: string;
begin
  DropModelTables;
  Error := EvolveError;
  Assert.IsTrue(ContainsText(Error, 'has no Bold tables yet'), 'The message says what is wrong: ' + Error);
end;

// A database with objects in it must not be called empty: whoever creates the
// schema again on that advice loses the objects.
procedure TBoldDbEvolutorScenarios.EvolveWithSomeBoldTablesKeepsTheDatabaseError;
var
  Error: string;
begin
  ExecSQL('DROP TABLE BOLD_MEMBERMAPPING');
  Error := EvolveError;
  Assert.IsTrue(Error <> '', 'An evolve without the member mapping fails');
  Assert.IsFalse(ContainsText(Error, 'has no Bold tables yet'), 'The other tables exist: ' + Error);
end;

// An application may share its database with tables that are not Bold's.
procedure TBoldDbEvolutorScenarios.CreateTablesKeepsOtherTables;
const
  cTable = 'EVOLVE_NOT_BOLD';
var
  Evolutor: TBoldDataBaseEvolutor;
begin
  ExecSQL('DROP TABLE IF EXISTS ' + cTable);
  ExecSQL('CREATE TABLE ' + cTable + ' (ID INTEGER)');
  try
    DropModelTables;
    FSystemHandle.System.Discard;
    FSystemHandle.Active := False;
    Evolutor := TBoldDataBaseEvolutor.Create(FSystemHandle.PersistenceHandle as TBoldAbstractPersistenceHandleDB);
    try
      Evolutor.CreateTables;
    finally
      Evolutor.Free;
    end;
    Assert.AreEqual(0, MissingModelTables, 'Tables of the model that are missing');
    Assert.IsTrue(Database.TableExists(cTable), 'The other table is still there');
  finally
    Database.Open;
    ExecSQL('DROP TABLE IF EXISTS ' + cTable);
  end;
end;

// Creating the schema drops the tables it finds. Another user can have created
// them after CalculateScript found none, while the question was on the screen.
procedure TBoldDbEvolutorScenarios.CreateTablesRefusesADatabaseWithTables;
var
  Evolutor: TBoldDataBaseEvolutor;
  Error: string;
begin
  ExecSQL('CREATE INDEX IX_EVOLVE_MARK ON TestClass (BOLD_TYPE, BOLD_ID)');
  FSystemHandle.System.Discard;
  FSystemHandle.Active := False;
  Error := '';
  Evolutor := TBoldDataBaseEvolutor.Create(FSystemHandle.PersistenceHandle as TBoldAbstractPersistenceHandleDB);
  try
    try
      Evolutor.CreateTables;
    except
      on E: Exception do
        Error := E.Message;
    end;
  finally
    Evolutor.Free;
  end;
  Assert.IsTrue(ContainsText(Error, 'Nothing was created'), 'The error: ' + Error);
  Database.Open;
  Assert.AreEqual('BOLD_TYPE;BOLD_ID', IndexedColumnsOf('TestClass', 'IX_EVOLVE_MARK'), 'The table is the old one');
end;

// The evolutor asks for the indexes of a table by its upper-cased name.
function TBoldDbEvolutorScenarios.IndexedColumnsOf(const aTableName, aIndexName: string): string;
var
  Description: TBoldIndexDescription;
begin
  Result := cNoSuchIndex;
  for Description in Database.GetIndexDescriptions(UpperCase(aTableName)) do
    if SameText(Description.IndexName, aIndexName) then
      Result := UpperCase(Description.IndexedColumns);
end;

procedure TBoldDbEvolutorScenarios.EvolveOfUpToDateDatabasePlansNoIndexes;
var
  Evolutor: TBoldDataBaseEvolutor;
  DbScript, MappingScript: TStringList;
  Line, PlannedIndexes: string;
begin
  // CalculateScript refuses a persistence handle that a running system uses.
  FSystemHandle.System.Discard;
  FSystemHandle.Active := False;

  DbScript := nil;
  MappingScript := nil;
  Evolutor := TBoldDataBaseEvolutor.Create(FSystemHandle.PersistenceHandle as TBoldAbstractPersistenceHandleDB);
  try
    DbScript := TStringList.Create;
    MappingScript := TStringList.Create;
    Evolutor.CalculateScript;
    Evolutor.GenerateScript(DbScript, MappingScript);

    PlannedIndexes := '';
    for Line in DbScript do
      if StartsText('CREATE', Line) and ContainsText(Line, ' INDEX ') then
        PlannedIndexes := PlannedIndexes + sLineBreak + Line;
    Assert.AreEqual('', PlannedIndexes,
      'An evolve of the database just created from the model planned indexes that already exist');
  finally
    MappingScript.Free;
    DbScript.Free;
    Evolutor.Free;
  end;
end;

// The user can run the scripts of the Db Evolution window by hand. With a row
// limit above 1, one INSERT holds many rows, and only its end is terminated.
procedure TBoldDbEvolutorScenarios.MappingScriptCanBeRunByHand;
var
  Evolutor: TBoldDataBaseEvolutor;
  PersistenceHandle: TBoldAbstractPersistenceHandleDB;
  Config: TBoldSQLDataBaseConfig;
  DbScript, MappingScript: TStringList;
  Line, Statement, Terminator: string;
  OldLimit, Inserts: Integer;
begin
  FSystemHandle.System.Discard;
  FSystemHandle.Active := False;
  PersistenceHandle := FSystemHandle.PersistenceHandle as TBoldAbstractPersistenceHandleDB;
  Config := PersistenceHandle.SQLDataBaseConfig;
  OldLimit := Config.MultiRowInsertLimit;
  Terminator := Config.SqlScriptTerminator;

  DbScript := nil;
  MappingScript := nil;
  Evolutor := TBoldDataBaseEvolutor.Create(PersistenceHandle);
  try
    DbScript := TStringList.Create;
    MappingScript := TStringList.Create;
    Config.MultiRowInsertLimit := 1000;
    Evolutor.CalculateScript;
    Evolutor.GenerateScript(DbScript, MappingScript);

    Inserts := 0;
    Database.Open;
    for Line in MappingScript do
    begin
      Statement := Trim(Line);
      if (Statement = '') or (Statement = Config.SqlScriptSeparator) then
        Continue;
      Assert.IsTrue(EndsStr(Terminator, Statement), 'Not terminated: ' + Statement);
      SetLength(Statement, Length(Statement) - Length(Terminator));
      Assert.AreEqual(0, Pos(Terminator, Statement), 'Terminated before its end: ' + Statement);
      if StartsText('INSERT', Statement) then
      begin
        Inc(Inserts);
        ExecSQL(Statement);
      end
      else if StartsText('DELETE', Statement) then
        ExecSQL(Statement);
    end;
    Assert.AreEqual(4, Inserts, 'One INSERT for each of the mapping tables');
  finally
    Config.MultiRowInsertLimit := OldLimit;
    MappingScript.Free;
    DbScript.Free;
    Evolutor.Free;
  end;
  Assert.AreEqual('', EvolveError, 'The mapping that the script wrote can be read');
end;

procedure TBoldDbEvolutorScenarios.IndexDescriptionListsCompositeColumnsInIndexOrder;
begin
  // Reversed against the table's column order, so a result in column order fails.
  ExecSQL('CREATE INDEX IX_EVOLVE_COMPOSITE ON TestClass (BOLD_TYPE, BOLD_ID)');
  Assert.AreEqual('BOLD_TYPE;BOLD_ID', IndexedColumnsOf('TestClass', 'IX_EVOLVE_COMPOSITE'),
    'The columns of a composite index, in index order and separated as the evolutor compares them');
end;

// The evolutor needs the primary key to move data between tables, and the
// structure validator matches indexes by name as well as by columns.
procedure TBoldDbEvolutorScenarios.IndexDescriptionsFlagThePrimaryKeyUnderItsModelName;
var
  ModelPrimary: TBoldSQLIndexDescription;
  Description: TBoldIndexDescription;
  Primary: string;
begin
  ModelPrimary := (FSystemHandle.PersistenceHandle as TBoldAbstractPersistenceHandleDB).PersistenceControllerDefault.
    PersistenceMapper.PSSystemDescription.SQLTablesList.ItemsBySQLName['TESTCLASS'].PrimaryIndex;
  Primary := cNoSuchIndex;
  for Description in Database.GetIndexDescriptions('TESTCLASS') do
    if Description.IsPrimary then
      Primary := UpperCase(Description.IndexName + '(' + Description.IndexedColumns + ')');
  Assert.AreEqual(UpperCase(ModelPrimary.GeneratedName + '(' + ModelPrimary.IndexedFields + ')'), Primary,
    'The primary key of TestClass');
end;

// Unlike an INTEGER key, a BIGINT key is backed by an index on SQLite too; it
// must be reported once, as the primary key.
procedure TBoldDbEvolutorScenarios.IndexDescriptionsListAnIndexedPrimaryKeyOnce;
const
  cTable = 'EVOLVE_BIGINT_KEY';
var
  Description: TBoldIndexDescription;
  Found: string;
begin
  ExecSQL('DROP TABLE IF EXISTS ' + cTable);
  ExecSQL('CREATE TABLE ' + cTable + ' (ID BIGINT NOT NULL, CONSTRAINT PK_' + cTable + ' PRIMARY KEY (ID))');
  try
    Found := '';
    for Description in Database.GetIndexDescriptions(cTable) do
      if SameText(Description.IndexedColumns, 'ID') then
        Found := Found + BoolToStr(Description.IsPrimary, True) + ';';
    Assert.AreEqual('True;', Found, 'The descriptions on column ID, by IsPrimary');
  finally
    ExecSQL('DROP TABLE ' + cTable);
  end;
end;

procedure TBoldDbEvolutorScenarios.IndexDescriptionsIgnoreSameNamedTableInOtherSchema;
const
  cOtherSchema = 'bold_evolve_other';
begin
  // Bold's SQL names tables without a schema, so only the table that the
  // search path resolves to is Bold's. PostgreSQL is the engine whose
  // IndexInfoTemplate reads the catalog of all schemas.
  if FAdapter.DatabaseEngine <> dbePostgres then
  begin
    Assert.Pass('PostgreSQL only');
    Exit;
  end;

  ExecSQL('DROP SCHEMA IF EXISTS ' + cOtherSchema + ' CASCADE');
  ExecSQL('CREATE SCHEMA ' + cOtherSchema);
  try
    ExecSQL('CREATE TABLE ' + cOtherSchema + '.TestClass (BOLD_ID INTEGER, OTHER_COLUMN INTEGER)');
    ExecSQL('CREATE INDEX IX_OTHER_SCHEMA ON ' + cOtherSchema + '.TestClass (OTHER_COLUMN)');

    Assert.AreEqual('BOLD_ID', IndexedColumnsOf('TestClass', 'IX_TestClass_BOLD_ID'),
      'The primary index of Bold''s own TestClass');
    Assert.AreEqual(cNoSuchIndex, IndexedColumnsOf('TestClass', 'IX_OTHER_SCHEMA'),
      'An index of a TestClass in another schema');
  finally
    ExecSQL('DROP SCHEMA ' + cOtherSchema + ' CASCADE');
  end;
end;

end.
