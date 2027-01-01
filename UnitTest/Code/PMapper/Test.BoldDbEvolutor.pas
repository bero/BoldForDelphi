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
    {$IF defined(MSWINDOWS) and not defined(FPC)}
    // Evolves as the user does, and returns what was shown
    function EvolveDB(AAnswer: Boolean): string;
    function EvolveEmptyDatabase(AAnswer: Boolean): string;
    function EvolutorWindows: Integer;
    {$IFEND}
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
    procedure TestCreateTablesKeepsOtherTables;
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestCreateTablesRefusesADatabaseWithTables;
    {$IF defined(MSWINDOWS) and not defined(FPC)}
    [Category('DB')]
    procedure TestEvolveDBOffersToCreateTheTablesYes;
    [Category('DB')]
    procedure TestEvolveDBOffersToCreateTheTablesNo;
    [Category('DB')]
    procedure TestEvolveDBLeavesNoWindowWithoutTables;
    [Category('DB')]
    procedure TestEvolveDBLeavesNoWindowWithoutChanges;
    procedure TestSaveScriptsSavesBothInTheOrderToRunThem;
    {$IFEND}
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestMappingScriptCanBeRunByHand;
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
  {$IF defined(MSWINDOWS) and not defined(FPC)}
  Vcl.Forms,
  System.IOUtils,
  BoldEnvironment,
  BoldAbstractPersistenceHandleDB,
  BoldDbEvolutorForm,
  {$IFEND}
  SysUtils;

{$IF defined(MSWINDOWS) and not defined(FPC)}
type
  // Answers the questions instead of the user
  TAnsweringEnvironment = class(TBoldFreestandingEnvironmentConfiguration)
  public
    Answer: Boolean;
    Shown: string;
    function AskUser(const Text: string): Boolean; overload; override;
    procedure InformUser(const Text: string); overload; override;
  end;

function TAnsweringEnvironment.AskUser(const Text: string): Boolean;
begin
  Shown := Shown + 'ASK ' + Text + ';';
  Result := Answer;
end;

procedure TAnsweringEnvironment.InformUser(const Text: string);
begin
  Shown := Shown + 'INFORM ' + Text + ';';
end;

function TTestBoldDbEvolutor.EvolveEmptyDatabase(AAnswer: Boolean): string;
begin
  FScenarios.DropModelTables;
  Result := EvolveDB(AAnswer);
end;

function TTestBoldDbEvolutor.EvolutorWindows: Integer;
var
  i: Integer;
begin
  Result := 0;
  for i := 0 to Screen.FormCount - 1 do
    if Screen.Forms[i] is TfrmBoldDbEvolutor then
      Inc(Result);
end;

function TTestBoldDbEvolutor.EvolveDB(AAnswer: Boolean): string;
var
  Environment: TAnsweringEnvironment;
  SavedEnvironment: TBoldEnvironmentConfiguration;
begin
  SystemHandle.System.Discard;
  SystemHandle.Active := False;

  SavedEnvironment := BoldInternalCustomConfiguration;
  Environment := TAnsweringEnvironment.Create;
  try
    Environment.Answer := AAnswer;
    BoldInternalCustomConfiguration := Environment;
    TfrmBoldDbEvolutor.EvolveDB(SystemHandle.PersistenceHandle as TBoldAbstractPersistenceHandleDB, True);
    Result := Environment.Shown;
  finally
    BoldInternalCustomConfiguration := SavedEnvironment;
    // Making a configuration makes BoldEffectiveEnvironment look again
    TBoldFreestandingEnvironmentConfiguration.Create.Free;
    Environment.Free;
  end;
end;

procedure TTestBoldDbEvolutor.TestEvolveDBOffersToCreateTheTablesYes;
var
  Shown: string;
begin
  Shown := EvolveEmptyDatabase(True);
  Assert.IsTrue(StartsText('ASK The database has no tables for this model yet', Shown), 'Shown: ' + Shown);
  Assert.IsTrue(EndsText(';INFORM The tables have been created.;', Shown), 'Shown: ' + Shown);
  Assert.AreEqual(0, FScenarios.MissingModelTables, 'Tables of the model that are missing');
end;

procedure TTestBoldDbEvolutor.TestEvolveDBOffersToCreateTheTablesNo;
var
  Shown: string;
begin
  Shown := EvolveEmptyDatabase(False);
  Assert.IsTrue(StartsText('ASK The database has no tables for this model yet', Shown), 'Shown: ' + Shown);
  Assert.IsFalse(ContainsText(Shown, 'INFORM'), 'Nothing more is shown: ' + Shown);
  Assert.AreEqual(FScenarios.ModelTableCount, FScenarios.MissingModelTables, 'No table was created');
end;

// A window that is only about to close becomes the owner of the caller's next
// message box, and takes that along: the user never sees it.
procedure TTestBoldDbEvolutor.TestEvolveDBLeavesNoWindowWithoutTables;
begin
  EvolveEmptyDatabase(False);
  Assert.AreEqual(0, EvolutorWindows, 'Evolutor windows left');
end;

procedure TTestBoldDbEvolutor.TestEvolveDBLeavesNoWindowWithoutChanges;
begin
  Assert.AreEqual('INFORM No update needed!;', EvolveDB(False));
  Assert.AreEqual(0, EvolutorWindows, 'Evolutor windows left');
end;

procedure TTestBoldDbEvolutor.TestSaveScriptsSavesBothInTheOrderToRunThem;
var
  Form: TfrmBoldDbEvolutor;
  FileName: string;
begin
  FileName := TPath.GetTempFileName;
  try
    Form := TfrmBoldDbEvolutor.Create(nil);
    try
      Form.SQLScript.Add('ALTER TABLE A;');
      Form.MappingInfoScript.Add('DELETE FROM B;');
      Form.SaveScripts(FileName);
    finally
      Form.Free;
    end;
    Assert.AreEqual('-- SQL Script|ALTER TABLE A;|-- Mapping Info Script|' +
      '-- Run this part only if everything above succeeded: it tells Bold that the changes are made.|DELETE FROM B;',
      string.Join('|', TFile.ReadAllLines(FileName)));
  finally
    TFile.Delete(FileName);
  end;
end;
{$IFEND}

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
  FDConnection.Params.Database := 'no_such_folder' + PathDelim + 'building.db';
  Error := FScenarios.EvolveError;
  Assert.IsTrue(ContainsText(Error, 'unable to open database file'), 'The database error: ' + Error);
  Assert.IsTrue(ContainsText(Error, GetCurrentDir), 'The folder that a file name without a folder is in: ' + Error);
end;
{$ENDIF}

procedure TTestBoldDbEvolutor.TestCreateTablesKeepsOtherTables;
begin
  FScenarios.CreateTablesKeepsOtherTables;
end;

procedure TTestBoldDbEvolutor.TestCreateTablesRefusesADatabaseWithTables;
begin
  FScenarios.CreateTablesRefusesADatabaseWithTables;
end;

procedure TTestBoldDbEvolutor.TestMappingScriptCanBeRunByHand;
begin
  FScenarios.MappingScriptCanBeRunByHand;
end;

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
