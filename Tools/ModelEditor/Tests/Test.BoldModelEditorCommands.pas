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
    procedure TestAddClassGivesTheDialogsNameAndSuperclass;
    procedure TestEditRoleAndMethodGiveTheDialogsName;
    procedure TestCancelChangesNothing;
    // With Show inherited, the dialog of a member of a superclass is for the
    // class that owns it; a new member is for the selected class
    procedure TestTheDialogOfAnInheritedMemberIsForItsOwner;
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
    // What a client enables, and runs, by the command of an action
    procedure TestCanExecuteFollowsTheSelection;
    procedure TestExecuteRunsTheCommand;
    // What a client's labels and status line show
    procedure TestCaptionsNameTheSelectedClass;
    procedure TestFindingsCaptionSumsUpTheCheck;
    procedure TestStatusTextNamesTheModel;
    procedure TestTheSaveQuestionNamesTheModel;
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

{ The feature AName of AClass; nil when it has none }
function FeatureNamed(AClass: TUMLClass; const AName: string): TUMLFeature;
var
  i: Integer;
begin
  for i := 0 to AClass.feature.Count - 1 do
    if AClass.feature[i].name = AName then
      Exit(AClass.feature[i]);
  Result := nil;
end;

{ The role AName that AClass navigates; nil when it has none }
function RoleNamed(AClass: TUMLClass; const AName: string): TUMLAssociationEnd;
var
  i: Integer;
begin
  for i := 0 to AClass.associationEnd.Count - 1 do
    if Assigned(AClass.associationEnd[i].otherEnd) and (AClass.associationEnd[i].otherEnd.name = AName) then
      Exit(AClass.associationEnd[i].otherEnd);
  Result := nil;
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

procedure TTestBoldModelEditorCommands.TestAddClassGivesTheDialogsNameAndSuperclass;
begin
  OpenInvoicing;
  FDialogs.NewName := 'Reminder';
  FDialogs.NewSuperclass := 'Customer';
  FCommands.AddClass;
  Assert.IsNotNull(FData.CurrentClass, 'the new class is selected');
  Assert.AreEqual('Reminder', FData.CurrentClass.name, 'with the name of the dialog');
  Assert.AreEqual('Customer', FData.ClassValues(FData.CurrentClass).Superclass, 'under the superclass of the dialog');
end;

procedure TTestBoldModelEditorCommands.TestEditRoleAndMethodGiveTheDialogsName;
var
  Invoice: TUMLClass;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  Invoice := FData.CurrentClass;
  Assert.IsTrue(FData.SelectRole(RoleNamed(Invoice, 'Payments')), 'the role Payments');
  FDialogs.NewName := 'Settlements';
  FCommands.EditRole;
  Assert.AreEqual('Settlements', FData.CurrentRole.name, 'the role has the name of the dialog');
  Assert.IsTrue(FData.SelectOperation(FeatureNamed(Invoice, 'Post') as TUMLOperation), 'the method Post');
  FDialogs.NewName := 'Book';
  FCommands.EditMethod;
  Assert.AreEqual('Edit method Post', FDialogs.LastCaption, 'the caption names the method');
  Assert.AreEqual('Book', FData.CurrentOperation.name, 'the method has the name of the dialog');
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
  FCommands.AddAssociation;
  Assert.AreEqual('Invoice', FData.CurrentClass.name, 'the class keeps its name');
  Assert.IsFalse(HasClass('Bill'), 'no class was added');
  Assert.IsFalse(FData.Modified, 'the model has no change');
end;

procedure TTestBoldModelEditorCommands.TestTheDialogOfAnInheritedMemberIsForItsOwner;
var
  Customer: TUMLClass;
begin
  OpenInvoicing;
  Customer := ClassNamed(FData.Document.UMLModel, 'Customer');
  SelectClassNamed('Company');
  FData.ShowInherited := True;
  Assert.IsTrue(FData.SelectAttribute(FeatureNamed(Customer, 'Email') as TUMLAttribute), 'the inherited attribute Email');
  FDialogs.NewName := 'EmailAddress';
  FCommands.EditAttribute;
  Assert.AreEqual('Customer', FDialogs.LastDialogClass, 'its dialog is for Customer');
  Assert.IsNotNull(FeatureNamed(Customer, 'EmailAddress'), 'it is renamed in Customer');
  FDialogs.NewName := '';
  FDialogs.DialogOK := False;
  Assert.IsTrue(FData.SelectRole(RoleNamed(Customer, 'Invoices')), 'the inherited role Invoices');
  FCommands.EditRole;
  Assert.AreEqual('Customer', FDialogs.LastDialogClass, 'its dialog is for Customer, which navigates it');
  Assert.IsTrue(FData.SelectOperation(FeatureNamed(Customer, 'NewInvoice') as TUMLOperation),
    'the inherited method NewInvoice');
  FCommands.EditMethod;
  Assert.AreEqual('Customer', FDialogs.LastDialogClass, 'its dialog is for Customer, which declares it');
  FCommands.AddAttribute;
  Assert.AreEqual('Company', FDialogs.LastDialogClass, 'a new attribute is for the selected class');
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

procedure TTestBoldModelEditorCommands.TestCanExecuteFollowsTheSelection;
var
  Command: TModelEditorCommand;
begin
  OpenInvoicing;
  SelectClassNamed('InvoicingRoot');
  Assert.IsFalse(FCommands.CanExecute(mcDeleteClass), 'the root class is not deleted');
  Assert.IsTrue(FCommands.CanExecute(mcEditClass), 'it is edited');
  SelectClassNamed('Customer');
  Assert.IsTrue(FCommands.CanExecute(mcDeleteClass), 'another class is deleted');
  // Each command that depends on the selection asks the data module
  Assert.AreEqual(FData.CanEditClass, FCommands.CanExecute(mcEditClass), 'Edit class');
  Assert.AreEqual(FData.CanDeleteClass, FCommands.CanExecute(mcDeleteClass), 'Delete class');
  Assert.AreEqual(FData.CanAddAttribute, FCommands.CanExecute(mcAddAttribute), 'Add attribute');
  Assert.AreEqual(FData.CanEditAttribute, FCommands.CanExecute(mcEditAttribute), 'Edit attribute');
  Assert.AreEqual(FData.CanDeleteAttribute, FCommands.CanExecute(mcDeleteAttribute), 'Delete attribute');
  Assert.AreEqual(FData.CanAddAssociation, FCommands.CanExecute(mcAddAssociation), 'Add association');
  Assert.AreEqual(FData.CanEditRole, FCommands.CanExecute(mcEditRole), 'Edit role');
  Assert.AreEqual(FData.CanDeleteAssociation, FCommands.CanExecute(mcDeleteAssociation), 'Delete association');
  Assert.AreEqual(FData.CanAddMethod, FCommands.CanExecute(mcAddMethod), 'Add method');
  Assert.AreEqual(FData.CanEditMethod, FCommands.CanExecute(mcEditMethod), 'Edit method');
  Assert.AreEqual(FData.CanDeleteMethod, FCommands.CanExecute(mcDeleteMethod), 'Delete method');
  for Command in [mcNewModel, mcOpenModel, mcSaveModel, mcSaveModelAs, mcGenerateCode,
    mcChooseTypeNames, mcEditSettings, mcAddClass, mcValidate] do
    Assert.IsTrue(FCommands.CanExecute(Command), 'always enabled: ' + IntToStr(Ord(Command)));
end;

procedure TTestBoldModelEditorCommands.TestExecuteRunsTheCommand;
begin
  OpenInvoicing;
  FDialogs.NewName := 'Extra';
  FCommands.Execute(mcAddClass);
  Assert.IsTrue(HasClass('Extra'), 'mcAddClass adds a class');
  FCommands.Execute(mcDeleteClass);
  Assert.IsFalse(HasClass('Extra'), 'mcDeleteClass deletes the selected one');
  FCommands.Execute(mcValidate);
  Assert.AreNotEqual('', FData.ValidationSummary, 'mcValidate checks the model');
end;

procedure TTestBoldModelEditorCommands.TestCaptionsNameTheSelectedClass;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Assert.AreEqual('Attributes of Customer', FCommands.AttributesCaption, 'the attributes of the class');
  Assert.AreEqual('Links of Customer', FCommands.RolesCaption, 'its roles');
  Assert.AreEqual('Methods of Customer', FCommands.MethodsCaption, 'its methods');
end;

procedure TTestBoldModelEditorCommands.TestFindingsCaptionSumsUpTheCheck;
begin
  OpenInvoicing;
  Assert.AreEqual('Consistency check', FCommands.FindingsCaption, 'before a check');
  FCommands.Validate;
  Assert.AreEqual(FData.ValidationSummary, FCommands.FindingsCaption, 'the summary of the check');
end;

procedure TTestBoldModelEditorCommands.TestStatusTextNamesTheModel;
begin
  OpenInvoicing;
  Assert.AreEqual(RepositoryFile(cInvoicing) + '  ' +
    Format('%d classes', [FData.Document.UMLModel.Classes.Count]) + '  ' +
    'type names: ' + FData.TypeNamesName, FCommands.StatusText, 'the file, its classes and the type names');
  FCommands.GenerateCode;
  Assert.AreEqual(FCommands.Status, FCommands.StatusText, 'what a command tells comes first');
end;

procedure TTestBoldModelEditorCommands.TestTheSaveQuestionNamesTheModel;
begin
  OpenInvoicing;
  FDialogs.NewName := 'Extra';
  FCommands.AddClass;
  FDialogs.SaveAnswer := saCancel;
  FCommands.NewModel;
  Assert.AreEqual('Save the changes of ' + FData.DocumentName + '?', FDialogs.LastQuestion, 'the question');
  Assert.Contains(FDialogs.LastQuestion, 'Invoicing.bld', 'names the model');
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorCommands);

end.
