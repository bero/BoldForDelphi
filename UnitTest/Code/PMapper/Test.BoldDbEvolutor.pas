unit Test.BoldDbEvolutor;

{ The database evolutor scenarios (BoldDbEvolutorScenarios) on the runner's
  database (TBoldTestCaseDB): FireDAC and the configured test engine under
  Delphi, Zeos on in-memory SQLite under Free Pascal. Twin:
  ..\Persistence\UniDAC\Test.BoldDbEvolutorUniDAC. }

interface

uses
  BoldTestFramework,
  BoldTestCaseDB,
  BoldDbEvolutorScenarios;

type
  {$IFNDEF FPC}
  [Category('PMapper')]
  {$ENDIF}
  TTestBoldDbEvolutor = class(TBoldTestCaseDB)
  private
    FScenarios: TBoldDbEvolutorScenarios;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestEvolveOfUpToDateDatabasePlansNoIndexes;
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestEvolveWithoutBoldTablesSaysSo;
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestEvolveWithSomeBoldTablesKeepsTheDatabaseError;
    {$IFNDEF FPC}
    [Category('DB')]
    procedure TestEvolveOfDatabaseThatCannotBeOpenedNamesTheFolder;
    {$ENDIF}
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestIndexDescriptionListsCompositeColumnsInIndexOrder;
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestIndexDescriptionsFlagThePrimaryKeyUnderItsModelName;
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestIndexDescriptionsListAnIndexedPrimaryKeyOnce;
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestIndexDescriptionsIgnoreSameNamedTableInOtherSchema;
  end;

implementation

uses
  {$IFNDEF FPC}
  StrUtils,
  FireDAC.Comp.Client,
  {$ENDIF}
  SysUtils;

procedure TTestBoldDbEvolutor.SetUp;
begin
  inherited;
  FScenarios := TBoldDbEvolutorScenarios.Create(SystemHandle, DatabaseAdapter);
end;

procedure TTestBoldDbEvolutor.TearDown;
begin
  FreeAndNil(FScenarios);
  inherited;
end;

procedure TTestBoldDbEvolutor.TestEvolveOfUpToDateDatabasePlansNoIndexes;
begin
  FScenarios.EvolveOfUpToDateDatabasePlansNoIndexes;
end;

procedure TTestBoldDbEvolutor.TestEvolveWithoutBoldTablesSaysSo;
begin
  FScenarios.EvolveWithoutBoldTablesSaysSo;
end;

procedure TTestBoldDbEvolutor.TestEvolveWithSomeBoldTablesKeepsTheDatabaseError;
begin
  FScenarios.EvolveWithSomeBoldTablesKeepsTheDatabaseError;
end;

{$IFNDEF FPC}
// SQLite cannot make a file in a folder that does not exist, as in a folder
// where the user has no write permission: the Delphi IDE's own.
procedure TTestBoldDbEvolutor.TestEvolveOfDatabaseThatCannotBeOpenedNamesTheFolder;
var
  FDConnection: TFDConnection;
  Error: string;
begin
  FDConnection := Connection as TFDConnection;
  if not SameText(FDConnection.Params.DriverID, 'SQLite') then
  begin
    Assert.Pass('SQLite only');
    Exit;
  end;

  SystemHandle.Active := False;
  FDConnection.Close;
  FDConnection.Params.Database := 'no_such_folder\building.db';
  Error := FScenarios.EvolveError;
  Assert.IsTrue(ContainsText(Error, 'unable to open database file'), 'The database error: ' + Error);
  Assert.IsTrue(ContainsText(Error, GetCurrentDir), 'The folder that a file name without a folder is in: ' + Error);
end;
{$ENDIF}

procedure TTestBoldDbEvolutor.TestIndexDescriptionListsCompositeColumnsInIndexOrder;
begin
  FScenarios.IndexDescriptionListsCompositeColumnsInIndexOrder;
end;

procedure TTestBoldDbEvolutor.TestIndexDescriptionsFlagThePrimaryKeyUnderItsModelName;
begin
  FScenarios.IndexDescriptionsFlagThePrimaryKeyUnderItsModelName;
end;

procedure TTestBoldDbEvolutor.TestIndexDescriptionsListAnIndexedPrimaryKeyOnce;
begin
  FScenarios.IndexDescriptionsListAnIndexedPrimaryKeyOnce;
end;

procedure TTestBoldDbEvolutor.TestIndexDescriptionsIgnoreSameNamedTableInOtherSchema;
begin
  FScenarios.IndexDescriptionsIgnoreSameNamedTableInOtherSchema;
end;

initialization
  BoldRegisterTest(TTestBoldDbEvolutor);

end.
