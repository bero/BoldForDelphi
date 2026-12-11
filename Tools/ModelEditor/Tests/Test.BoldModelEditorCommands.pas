{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit Test.BoldModelEditorCommands;

{ Tests of the commands that the model editor's LCL and FMX clients share
  (#144): each command asks the client's dialogs (IModelEditorDialogs, here
  TModelEditorScriptedDialogs, which answer without a window) and does what
  they answer with the data module and the settings. What the data module
  does is tested in Test.BoldModelEditorData. The same source for the Delphi
  (DUnitX) and the Free Pascal (FPCUnit) test programs. }

interface

uses
  BoldTestFramework,
  BoldModelEditorData,
  BoldModelEditorSettings,
  BoldModelEditorCommands;

type
  TTestBoldModelEditorCommands = class(TBoldTestCase)
  private
    FTempFolder: string;
    FData: TdmModelEditor;
    FSettings: TModelEditorSettings;
    FDialogs: TModelEditorScriptedDialogs;
    FCommands: TModelEditorCommands;
    procedure OpenInvoicing;
    procedure SelectClassNamed(const AName: string);
    function HasClass(const AName: string): Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // The dialog of a member is for the selected class, with a caption
    // that names it, and OK adds what it gives
    procedure TestAddMethodAsksInTheSelectedClass;
    procedure TestAddAttributeAsksInTheSelectedClass;
    procedure TestAddAssociationGivesTheRoleName;
    procedure TestEditClassGivesTheDialogsValues;
    procedure TestCancelChangesNothing;
    // A delete asks first, and No keeps the class
    procedure TestDeleteClassAsksFirst;
    // New and Open ask about the changes of the model before
    procedure TestNewKeepsTheChangesOnCancel;
    procedure TestNewDiscardsTheChanges;
    procedure TestOpenOpensTheChosenFileAndClearsTheStatus;
    procedure TestSaveAsSavesTheChosenFile;
    procedure TestGenerateTellsWhere;
    procedure TestChooseTypeNamesLoadsTheForm;
    procedure TestSettingsAreSavedOnOKOnly;
    // A client's start: the favorite model that is not there is told
    procedure TestStartTellsAMissingFavorite;
  end;

implementation

uses
  SysUtils,
  BoldUMLModel,
  ModelEditorTestSupport;

const
  cInvoicing = 'examples/Compound/Invoicing/Model/Invoicing.bld';
  cTypeNamesForm = 'examples/Simple/ObjectSpace/CustomAttributes/MainForm.dfm';

function ClassNamed(AModel: TUMLModel; const AName: string): TUMLClass;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to AModel.Classes.Count - 1 do
    if AModel.Classes[i].Name = AName then
      Exit(AModel.Classes[i] as TUMLClass);
end;

{ TTestBoldModelEditorCommands }

procedure TTestBoldModelEditorCommands.SetUp;
begin
  inherited;
  FTempFolder := NewTempFolder('BoldModelEditorCommands');
  FData := TdmModelEditor.Create(nil);
  FSettings := TModelEditorSettings.Create(IncludeTrailingPathDelimiter(FTempFolder) + 'BoldDraft.ini');
  FDialogs := TModelEditorScriptedDialogs.Create;
  FDialogs.Folder := FTempFolder;
  FCommands := TModelEditorCommands.Create(FData, FSettings, FDialogs);
end;

procedure TTestBoldModelEditorCommands.TearDown;
begin
  // The commands first: they hold the dialogs
  FreeAndNil(FCommands);
  FreeAndNil(FDialogs);
  FreeAndNil(FData);
  FreeAndNil(FSettings);
  DeleteFolder(FTempFolder);
  inherited;
end;

procedure TTestBoldModelEditorCommands.OpenInvoicing;
begin
  FData.Open(RepositoryFile(cInvoicing));
end;

procedure TTestBoldModelEditorCommands.SelectClassNamed(const AName: string);
var
  AClass: TUMLClass;
begin
  AClass := ClassNamed(FData.Document.UMLModel, AName);
  Assert.IsNotNull(AClass, 'the model has a class ' + AName);
  Assert.IsTrue(FData.SelectClass(AClass), 'the class ' + AName + ' is selected');
end;

function TTestBoldModelEditorCommands.HasClass(const AName: string): Boolean;
begin
  Result := Assigned(ClassNamed(FData.Document.UMLModel, AName));
end;

procedure TTestBoldModelEditorCommands.TestAddMethodAsksInTheSelectedClass;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  FDialogs.NewName := 'Remind';
  FCommands.AddMethod;
  Assert.AreEqual('Add method to Invoice', FDialogs.LastCaption, 'the caption');
  Assert.AreEqual('Invoice', FDialogs.LastDialogClass, 'the class of the dialog');
  Assert.IsNotNull(FData.CurrentOperation, 'the new method is selected');
  Assert.AreEqual('Remind', FData.CurrentOperation.name, 'with the name of the dialog');
end;

procedure TTestBoldModelEditorCommands.TestAddAttributeAsksInTheSelectedClass;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  FDialogs.NewName := 'Phone';
  FCommands.AddAttribute;
  Assert.AreEqual('Add attribute to Customer', FDialogs.LastCaption, 'the caption');
  Assert.AreEqual('Customer', FDialogs.LastDialogClass, 'the class of the dialog');
  Assert.IsNotNull(FData.CurrentAttribute, 'the new attribute is selected');
  Assert.AreEqual('Phone', FData.CurrentAttribute.name, 'with the name of the dialog');
end;

procedure TTestBoldModelEditorCommands.TestAddAssociationGivesTheRoleName;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  FDialogs.NewName := 'Contacts';
  FCommands.AddAssociation;
  Assert.AreEqual('Add association to Customer', FDialogs.LastCaption, 'the caption');
  Assert.IsNotNull(FData.CurrentRole, 'the new role is selected');
  Assert.AreEqual('Contacts', FData.CurrentRole.name, 'with the role name of the dialog');
end;

procedure TTestBoldModelEditorCommands.TestEditClassGivesTheDialogsValues;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  FDialogs.NewName := 'Bill';
  FCommands.EditClass;
  Assert.AreEqual('Edit class Invoice', FDialogs.LastCaption, 'the caption names the class');
  Assert.AreEqual('Bill', FData.CurrentClass.name, 'the class has the name of the dialog');
end;

procedure TTestBoldModelEditorCommands.TestCancelChangesNothing;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  FDialogs.DialogOK := False;
  FDialogs.NewName := 'Bill';
  FCommands.EditClass;
  FCommands.AddClass;
  FCommands.AddMethod;
  Assert.AreEqual('Invoice', FData.CurrentClass.name, 'the class keeps its name');
  Assert.IsFalse(HasClass('Bill'), 'no class was added');
  Assert.IsFalse(FData.Modified, 'the model has no change');
end;

procedure TTestBoldModelEditorCommands.TestDeleteClassAsksFirst;
begin
  OpenInvoicing;
  SelectClassNamed('Payment');
  FDialogs.DialogOK := False;
  FCommands.DeleteClass;
  Assert.Contains(FDialogs.LastQuestion, 'Payment', 'the question names the class');
  Assert.IsTrue(HasClass('Payment'), 'No keeps the class');
  FDialogs.DialogOK := True;
  FCommands.DeleteClass;
  Assert.IsFalse(HasClass('Payment'), 'Yes deletes it');
end;

procedure TTestBoldModelEditorCommands.TestNewKeepsTheChangesOnCancel;
begin
  OpenInvoicing;
  FDialogs.NewName := 'Extra';
  FCommands.AddClass;
  FDialogs.SaveAnswer := saCancel;
  FCommands.NewModel;
  Assert.AreEqual(RepositoryFile(cInvoicing), FData.Document.FileName, 'the model stays');
  Assert.IsTrue(HasClass('Extra'), 'with its change');
end;

procedure TTestBoldModelEditorCommands.TestNewDiscardsTheChanges;
begin
  OpenInvoicing;
  FDialogs.NewName := 'Extra';
  FCommands.AddClass;
  FDialogs.SaveAnswer := saDiscard;
  FCommands.NewModel;
  Assert.AreEqual('', FData.Document.FileName, 'a new model');
  Assert.IsFalse(HasClass('Extra'), 'without the change');
  Assert.IsFalse(FData.Modified, 'and no change of its own');
end;

procedure TTestBoldModelEditorCommands.TestOpenOpensTheChosenFileAndClearsTheStatus;
begin
  FSettings.FavoriteModel := IncludeTrailingPathDelimiter(FTempFolder) + 'Missing.bld';
  FSettings.OpenFavoriteAtStart := True;
  FCommands.Start('', '');
  Assert.IsTrue(FCommands.Status <> '', 'the status tells about the missing favorite');
  FDialogs.FileName := RepositoryFile(cInvoicing);
  FCommands.OpenModel;
  Assert.AreEqual(RepositoryFile(cInvoicing), FData.Document.FileName, 'the chosen file is open');
  Assert.AreEqual('', FCommands.Status, 'the status is the model''s again');
end;

procedure TTestBoldModelEditorCommands.TestSaveAsSavesTheChosenFile;
begin
  OpenInvoicing;
  FCommands.SaveModelAs;
  Assert.IsTrue(FileExists(IncludeTrailingPathDelimiter(FTempFolder) + 'Invoicing.bld'),
    'the model is saved where the dialog chose');
end;

procedure TTestBoldModelEditorCommands.TestGenerateTellsWhere;
begin
  OpenInvoicing;
  FCommands.GenerateCode;
  Assert.IsTrue(FileExists(IncludeTrailingPathDelimiter(FTempFolder) + 'InvoicingClasses.pas'),
    'the unit is generated into the chosen folder');
  Assert.Contains(FCommands.Status, FTempFolder, 'the status tells where');
end;

procedure TTestBoldModelEditorCommands.TestChooseTypeNamesLoadsTheForm;
begin
  OpenInvoicing;
  FDialogs.FileName := RepositoryFile(cTypeNamesForm);
  FCommands.ChooseTypeNames;
  Assert.AreEqual('MainForm.dfm', FData.TypeNamesName, 'the chosen form''s type names');
end;

procedure TTestBoldModelEditorCommands.TestSettingsAreSavedOnOKOnly;
var
  Favorite: string;
  Saved: TModelEditorSettings;
begin
  Favorite := IncludeTrailingPathDelimiter(FTempFolder) + 'Favorite.bld';
  FDialogs.NewName := Favorite;
  FDialogs.DialogOK := False;
  FCommands.EditSettings;
  Assert.IsFalse(FileExists(FSettings.FileName), 'Cancel writes nothing');
  FDialogs.DialogOK := True;
  FCommands.EditSettings;
  Saved := TModelEditorSettings.Create(FSettings.FileName);
  try
    Saved.Load;
    Assert.AreEqual(Favorite, Saved.FavoriteModel, 'OK saves the favorite model');
    Assert.IsTrue(Saved.OpenFavoriteAtStart, 'to be opened at start');
  finally
    Saved.Free;
  end;
end;

procedure TTestBoldModelEditorCommands.TestStartTellsAMissingFavorite;
begin
  FSettings.FavoriteModel := IncludeTrailingPathDelimiter(FTempFolder) + 'Missing.bld';
  FSettings.OpenFavoriteAtStart := True;
  Assert.AreEqual('', FCommands.Start('', ''), 'no model to open');
  Assert.Contains(FCommands.Status, 'Missing.bld', 'the status names the favorite');
  Assert.AreEqual(RepositoryFile(cInvoicing), FCommands.Start(RepositoryFile(cInvoicing), ''),
    'the command line''s model is opened at start');
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorCommands);

end.
