{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit BoldModelEditorCommands;

{ The commands of BoldDraft, the standalone model editor (#128), written once
  for its LCL and its FMX client (#144). A client's action for a command
  calls the command of TModelEditorCommands, which does what it does with the
  data module (BoldModelEditorData) and the settings
  (BoldModelEditorSettings) and asks the client for each dialog through
  IModelEditorDialogs. Each client's main form implements that interface with
  its own controls; TModelEditorScriptedDialogs answers without a window, for
  the clients' self-tests and the tests of the commands
  (Tests/Test.BoldModelEditorCommands.pas). The unit imports no VCL, LCL or
  FMX unit.

  A client maps each of its actions to a TModelEditorCommand: CanExecute
  says whether the action is enabled, Execute runs it. What its labels and
  status line show comes from here too (AttributesCaption ... StatusText).

  The data module asks its own questions, before a model with changes is
  dropped, before a delete and for the file of Save as; the commands give it
  the dialogs' answers (OnAskSave, OnConfirmDelete, OnChooseSaveFile). }

interface

uses
  Classes,
  BoldUMLModel,
  BoldModelEditorData,
  BoldModelEditorSettings;

type
  { The dialogs a client shows for the commands. A function gives True for
    OK (or Yes), with what the user chose in its var or out parameter, and
    False for Cancel. }
  IModelEditorDialogs = interface
    ['{1E848F8E-8A4B-46EE-8DAE-1BD602AB9F7F}']
    { Save, discard or cancel: the answer to AQuestion ("Save the changes of
      <model>?") before a model with changes is dropped
      (TdmModelEditor.CloseModel) }
    function AskSave(const AQuestion: string): TModelEditorSaveAnswer;
    { Yes or No to the question the data module asks before it deletes a
      class, an attribute, an association or a method }
    function ConfirmDelete(const AQuestion: string): Boolean;
    { The model file to save to; AFileName is the model's file so far, empty
      for a new model }
    function ChooseSaveFile(var AFileName: string): Boolean;
    { The model file to open, starting in the folder AInitialDir when it is
      not empty }
    function ChooseModelFile(const AInitialDir: string; out AFileName: string): Boolean;
    { The form (.dfm, .lfm, .fmx) whose type names code generation uses,
      starting in the folder AInitialDir }
    function ChooseTypeNamesFile(const AInitialDir: string; out AFileName: string): Boolean;
    { The folder to generate the business classes into; AFolder starts as
      the folder of the model }
    function ChooseCodeFolder(var AFolder: string): Boolean;
    { The settings dialog on ASettings, which it changes on OK; AModelFile is
      the open model's file, which it offers as the favorite model }
    function EditSettings(ASettings: TModelEditorSettings; const AModelFile: string): Boolean;
    { The class dialog; it offers the superclasses ASuperclassNames
      (TdmModelEditor.GetSuperclassNames) }
    function EditClass(const ACaption: string; ASuperclassNames: TStrings;
      var AValues: TModelEditorClassValues): Boolean;
    { The attribute, the association and the method dialog, for a member of
      the class AClassName: the selected class for a new one, the class it
      belongs to (TdmModelEditor.OwnerName) for an inherited one. They offer
      the attribute types ATypeNames (TdmModelEditor.GetTypeNames), the other
      classes AClassNames (GetClassNames), the parameter and return types
      ATypeNames (GetMethodTypeNames) and the method kinds AKinds
      (GetMethodKinds). }
    function EditAttribute(const ACaption, AClassName: string; ATypeNames: TStrings;
      var AValues: TModelEditorAttributeValues): Boolean;
    function EditAssociation(const ACaption, AClassName: string; AClassNames: TStrings;
      var AValues: TModelEditorAssociationValues): Boolean;
    function EditMethod(const ACaption, AClassName: string; ATypeNames, AKinds: TStrings;
      var AValues: TModelEditorMethodValues): Boolean;
  end;

  { The commands of the clients' menus and buttons; File > Exit is the
    client's own }
  TModelEditorCommand = (mcNewModel, mcOpenModel, mcSaveModel, mcSaveModelAs,
    mcGenerateCode, mcChooseTypeNames, mcEditSettings, mcAddClass, mcEditClass,
    mcDeleteClass, mcAddAttribute, mcEditAttribute, mcDeleteAttribute,
    mcAddAssociation, mcEditRole, mcDeleteAssociation, mcAddMethod,
    mcEditMethod, mcDeleteMethod, mcValidate);

const
  { The action of each command in both clients' main forms, by its name: a
    client finds its actions by these names, and its self-test checks that
    every command has one }
  cModelEditorCommandActions: array[TModelEditorCommand] of string = ('actNew', 'actOpen', 'actSave',
    'actSaveAs', 'actGenerate', 'actTypeNames', 'actSettings', 'actAddClass', 'actEditClass',
    'actDeleteClass', 'actAddAttribute', 'actEditAttribute', 'actDeleteAttribute',
    'actAddAssociation', 'actEditRole', 'actDeleteAssociation', 'actAddMethod',
    'actEditMethod', 'actDeleteMethod', 'actValidate');

type
  { The commands of the clients' menus and buttons, by the names of their
    actions. A command that CanExecute disables is not to be called then;
    Edit... does nothing then. }
  TModelEditorCommands = class
  private
    FData: TdmModelEditor;
    FSettings: TModelEditorSettings;
    FDialogs: IModelEditorDialogs;
    FStatus: string;
    function DoAskSave(const ADocumentName: string): TModelEditorSaveAnswer;
    function DoConfirmDelete(const AQuestion: string): Boolean;
    function DoChooseSaveFile(var AFileName: string): Boolean;
    function ClassDialog(const ACaption: string; AClass: TUMLClass;
      var AValues: TModelEditorClassValues): Boolean;
    function AttributeDialog(const ACaption, AClassName: string;
      var AValues: TModelEditorAttributeValues): Boolean;
    function AssociationDialog(const ACaption, AClassName: string;
      var AValues: TModelEditorAssociationValues): Boolean;
    function MethodDialog(const ACaption, AClassName: string;
      var AValues: TModelEditorMethodValues): Boolean;
    function MemberCaption(const AOf, ANone: string): string;
  public
    { The commands on AData and ASettings, which the client owns, with the
      dialogs ADialogs. Sets the data module's OnAskSave, OnConfirmDelete
      and OnChooseSaveFile. }
    constructor Create(AData: TdmModelEditor; ASettings: TModelEditorSettings;
      const ADialogs: IModelEditorDialogs);
    { What a client does when it starts: loads the type names of the form
      ATypeNamesFile when it is not empty, and returns the model to open at
      start (TModelEditorSettings.ModelAtStart), which the client opens once
      its event loop runs (TdmModelEditor.OpenAtStart). A favorite model that
      is not there is told in Status. }
    function Start(const ACommandLineModel, ATypeNamesFile: string): string;
    procedure NewModel;
    procedure OpenModel;
    procedure SaveModel;
    procedure SaveModelAs;
    procedure GenerateCode;
    { File > Type names: the form whose type names code generation uses }
    procedure ChooseTypeNames;
    { File > Settings: the settings are saved after OK }
    procedure EditSettings;
    procedure AddClass;
    procedure EditClass;
    procedure DeleteClass;
    procedure AddAttribute;
    procedure EditAttribute;
    procedure DeleteAttribute;
    procedure AddAssociation;
    { Edits the association of the selected role }
    procedure EditRole;
    procedure DeleteAssociation;
    procedure AddMethod;
    procedure EditMethod;
    procedure DeleteMethod;
    procedure Validate;
    { Whether a client enables ACommand: what is selected allows it
      (TdmModelEditor.CanEditClass ...); the File menu's commands, Add class
      and Validate always }
    function CanExecute(ACommand: TModelEditorCommand): Boolean;
    { Runs ACommand: NewModel for mcNewModel ... }
    procedure Execute(ACommand: TModelEditorCommand);
    { The headings of the member grids: 'Attributes of Customer', 'Links of
      Customer', 'Methods of Customer' for the selected class; 'Attributes',
      'Links', 'Methods' when none is selected }
    function AttributesCaption: string;
    function RolesCaption: string;
    function MethodsCaption: string;
    { The heading of the findings: the summary of the last check
      (TdmModelEditor.ValidationSummary), 'Consistency check' before one }
    function FindingsCaption: string;
    { The status line: Status when it is not empty, else the model's file,
      its number of classes and whose type names it uses; empty while no
      model is open }
    function StatusText: string;
    { The settings the commands use; the self-tests give them another file }
    property Settings: TModelEditorSettings read FSettings write FSettings;
    { What a client's status line shows instead of the model's file when it
      is not empty: where Generate wrote, a favorite model Start did not
      find. New, Open and a new type names form clear it. }
    property Status: string read FStatus;
  end;

  { Dialogs without a window, for the clients' self-tests and the tests of
    the commands. Each dialog answers OK or Cancel (DialogOK) and notes what
    it was asked. Not reference counted: its owner frees it, after the
    commands it was given to. }
  TModelEditorScriptedDialogs = class(TInterfacedPersistent, IModelEditorDialogs)
  private
    FDialogOK: Boolean;
    FSaveAnswer: TModelEditorSaveAnswer;
    FNewName: string;
    FNewSuperclass: string;
    FOcl: string;
    FFolder: string;
    FFileName: string;
    FLastCaption: string;
    FLastDialogClass: string;
    FLastQuestion: string;
    FLastOclClass: string;
  public
    constructor Create;
    { IModelEditorDialogs }
    function AskSave(const AQuestion: string): TModelEditorSaveAnswer;
    function ConfirmDelete(const AQuestion: string): Boolean;
    function ChooseSaveFile(var AFileName: string): Boolean;
    function ChooseModelFile(const AInitialDir: string; out AFileName: string): Boolean;
    function ChooseTypeNamesFile(const AInitialDir: string; out AFileName: string): Boolean;
    function ChooseCodeFolder(var AFolder: string): Boolean;
    function EditSettings(ASettings: TModelEditorSettings; const AModelFile: string): Boolean;
    function EditClass(const ACaption: string; ASuperclassNames: TStrings;
      var AValues: TModelEditorClassValues): Boolean;
    function EditAttribute(const ACaption, AClassName: string; ATypeNames: TStrings;
      var AValues: TModelEditorAttributeValues): Boolean;
    function EditAssociation(const ACaption, AClassName: string; AClassNames: TStrings;
      var AValues: TModelEditorAssociationValues): Boolean;
    function EditMethod(const ACaption, AClassName: string; ATypeNames, AKinds: TStrings;
      var AValues: TModelEditorMethodValues): Boolean;
    { Bold's OCL editor, for a dialog's OnEditOcl (TModelEditorEditOclEvent):
      notes the class AClassName, gives Ocl when it is not empty }
    function EditOcl(const AClassName: string; var AExpression: string): Boolean;
    { OK (True, the default) or Cancel, for every dialog but AskSave; Yes or
      No for ConfirmDelete }
    property DialogOK: Boolean read FDialogOK write FDialogOK;
    { What AskSave answers; saCancel by default }
    property SaveAnswer: TModelEditorSaveAnswer read FSaveAnswer write FSaveAnswer;
    { When not empty: the name the class, the attribute and the method dialog
      give, and the role name the association dialog gives (Other.RoleName).
      Also the favorite model the settings dialog gives on OK, empty or not,
      to be opened at start. }
    property NewName: string read FNewName write FNewName;
    { When not empty: the superclass the class dialog gives }
    property NewSuperclass: string read FNewSuperclass write FNewSuperclass;
    { When not empty: the expression the OCL editor gives }
    property Ocl: string read FOcl write FOcl;
    { Where Save as saves (with the model's file name) and Generate
      generates; both answer OK }
    property Folder: string read FFolder write FFolder;
    { The file the open dialogs give; Cancel when empty }
    property FileName: string read FFileName write FFileName;
    { The caption of the last class, attribute, association or method
      dialog }
    property LastCaption: string read FLastCaption write FLastCaption;
    { The class the last attribute, association or method dialog was for }
    property LastDialogClass: string read FLastDialogClass write FLastDialogClass;
    { The last question: before a delete, or about unsaved changes }
    property LastQuestion: string read FLastQuestion write FLastQuestion;
    { The class the OCL editor was last asked in }
    property LastOclClass: string read FLastOclClass write FLastOclClass;
  end;

resourcestring
  sModelEditorAddClass = 'Add class';
  sModelEditorEditClass = 'Edit class %s';
  sModelEditorAddAttribute = 'Add attribute to %s';
  sModelEditorEditAttribute = 'Edit attribute %s';
  sModelEditorAddAssociation = 'Add association to %s';
  sModelEditorEditAssociation = 'Edit association %s';
  sModelEditorAddMethod = 'Add method to %s';
  sModelEditorEditMethod = 'Edit method %s';
  sModelEditorGenerated = 'Business classes generated into %s';
  sModelEditorFavoriteMissing = 'The favorite model %s is not there';
  sModelEditorSaveChanges = 'Save the changes of %s?';
  sModelEditorAttributesOf = 'Attributes of %s';
  sModelEditorAttributes = 'Attributes';
  sModelEditorRolesOf = 'Links of %s';
  sModelEditorRoles = 'Links';
  sModelEditorMethodsOf = 'Methods of %s';
  sModelEditorMethods = 'Methods';
  sModelEditorConsistencyCheck = 'Consistency check';
  sModelEditorClassCount = '%d classes';
  sModelEditorTypeNamesFrom = 'type names: %s';
  { The filters of the clients' file dialogs: a model, and a form whose type
    names code generation uses }
  sModelEditorModelFilter = 'Bold models (*.bld)|*.bld|All files|*';
  sModelEditorFormFilter = 'Forms (*.dfm;*.lfm;*.fmx)|*.dfm;*.lfm;*.fmx|All files|*';

implementation

uses
  SysUtils;

{ TModelEditorCommands }

constructor TModelEditorCommands.Create(AData: TdmModelEditor; ASettings: TModelEditorSettings;
  const ADialogs: IModelEditorDialogs);
begin
  inherited Create;
  FData := AData;
  FSettings := ASettings;
  FDialogs := ADialogs;
  FData.OnAskSave := DoAskSave;
  FData.OnConfirmDelete := DoConfirmDelete;
  FData.OnChooseSaveFile := DoChooseSaveFile;
end;

function TModelEditorCommands.DoAskSave(const ADocumentName: string): TModelEditorSaveAnswer;
begin
  Result := FDialogs.AskSave(Format(sModelEditorSaveChanges, [ADocumentName]));
end;

function TModelEditorCommands.DoConfirmDelete(const AQuestion: string): Boolean;
begin
  Result := FDialogs.ConfirmDelete(AQuestion);
end;

function TModelEditorCommands.DoChooseSaveFile(var AFileName: string): Boolean;
begin
  Result := FDialogs.ChooseSaveFile(AFileName);
end;

function TModelEditorCommands.Start(const ACommandLineModel, ATypeNamesFile: string): string;
var
  MissingFavorite: string;
begin
  if ATypeNamesFile <> '' then
    FData.LoadTypeNames(ATypeNamesFile);
  Result := FSettings.ModelAtStart(ACommandLineModel, MissingFavorite);
  if MissingFavorite <> '' then
    FStatus := Format(sModelEditorFavoriteMissing, [MissingFavorite]);
end;

procedure TModelEditorCommands.NewModel;
begin
  if FData.CloseModel then
  begin
    FData.NewModel;
    FStatus := '';
  end;
end;

procedure TModelEditorCommands.OpenModel;
var
  Folder, FileName: string;
begin
  if not FData.CloseModel then
    Exit;
  Folder := '';
  if FData.Document.FileName <> '' then
    Folder := ExtractFilePath(FData.Document.FileName);
  if FDialogs.ChooseModelFile(Folder, FileName) then
  begin
    FData.Open(FileName);
    FStatus := '';
  end;
end;

procedure TModelEditorCommands.SaveModel;
begin
  FData.SaveModel;
end;

procedure TModelEditorCommands.SaveModelAs;
begin
  FData.SaveModelAs;
end;

procedure TModelEditorCommands.GenerateCode;
var
  Folder: string;
begin
  Folder := FData.DefaultCodeFolder;
  if not FDialogs.ChooseCodeFolder(Folder) then
    Exit;
  FData.GenerateCode(Folder);
  FStatus := Format(sModelEditorGenerated, [Folder]);
end;

procedure TModelEditorCommands.ChooseTypeNames;
var
  Folder, FileName: string;
begin
  if FData.Document.TypeNamesFile <> '' then
    Folder := ExtractFilePath(FData.Document.TypeNamesFile)
  else
    Folder := FData.DefaultCodeFolder;
  if FDialogs.ChooseTypeNamesFile(Folder, FileName) then
  begin
    FData.LoadTypeNames(FileName);
    FStatus := '';
  end;
end;

procedure TModelEditorCommands.EditSettings;
begin
  if FDialogs.EditSettings(FSettings, FData.Document.FileName) then
    FSettings.Save;
end;

function TModelEditorCommands.ClassDialog(const ACaption: string; AClass: TUMLClass;
  var AValues: TModelEditorClassValues): Boolean;
var
  SuperclassNames: TStringList;
begin
  SuperclassNames := TStringList.Create;
  try
    // AClass is nil for a new class
    FData.GetSuperclassNames(AClass, SuperclassNames);
    Result := FDialogs.EditClass(ACaption, SuperclassNames, AValues);
  finally
    SuperclassNames.Free;
  end;
end;

function TModelEditorCommands.AttributeDialog(const ACaption, AClassName: string;
  var AValues: TModelEditorAttributeValues): Boolean;
var
  TypeNames: TStringList;
begin
  TypeNames := TStringList.Create;
  try
    FData.GetTypeNames(TypeNames);
    Result := FDialogs.EditAttribute(ACaption, AClassName, TypeNames, AValues);
  finally
    TypeNames.Free;
  end;
end;

function TModelEditorCommands.AssociationDialog(const ACaption, AClassName: string;
  var AValues: TModelEditorAssociationValues): Boolean;
var
  ClassNames: TStringList;
begin
  ClassNames := TStringList.Create;
  try
    FData.GetClassNames(ClassNames);
    Result := FDialogs.EditAssociation(ACaption, AClassName, ClassNames, AValues);
  finally
    ClassNames.Free;
  end;
end;

function TModelEditorCommands.MethodDialog(const ACaption, AClassName: string;
  var AValues: TModelEditorMethodValues): Boolean;
var
  TypeNames, Kinds: TStringList;
begin
  TypeNames := TStringList.Create;
  Kinds := TStringList.Create;
  try
    FData.GetMethodTypeNames(TypeNames);
    FData.GetMethodKinds(Kinds);
    Result := FDialogs.EditMethod(ACaption, AClassName, TypeNames, Kinds, AValues);
  finally
    Kinds.Free;
    TypeNames.Free;
  end;
end;

procedure TModelEditorCommands.AddClass;
var
  Values: TModelEditorClassValues;
begin
  Values := FData.NewClassValues;
  if ClassDialog(sModelEditorAddClass, nil, Values) then
    FData.AddClass(Values);
end;

procedure TModelEditorCommands.EditClass;
var
  Values: TModelEditorClassValues;
begin
  if not FData.CanEditClass then
    Exit;
  Values := FData.ClassValues(FData.CurrentClass);
  if ClassDialog(Format(sModelEditorEditClass, [Values.Name]), FData.CurrentClass, Values) then
    FData.ApplyClassValues(FData.CurrentClass, Values);
end;

procedure TModelEditorCommands.DeleteClass;
begin
  FData.DeleteClass;
end;

procedure TModelEditorCommands.AddAttribute;
var
  Values: TModelEditorAttributeValues;
begin
  Values := FData.NewAttributeValues;
  if AttributeDialog(Format(sModelEditorAddAttribute, [FData.CurrentClass.name]),
    FData.CurrentClass.name, Values) then
    FData.AddAttribute(Values);
end;

procedure TModelEditorCommands.EditAttribute;
var
  Values: TModelEditorAttributeValues;
begin
  if not FData.CanEditAttribute then
    Exit;
  Values := FData.AttributeValues(FData.CurrentAttribute);
  if AttributeDialog(Format(sModelEditorEditAttribute, [Values.Name]),
    FData.OwnerName(FData.CurrentAttribute), Values) then
    FData.ApplyAttributeValues(FData.CurrentAttribute, Values);
end;

procedure TModelEditorCommands.DeleteAttribute;
begin
  FData.DeleteAttribute;
end;

procedure TModelEditorCommands.AddAssociation;
var
  Values: TModelEditorAssociationValues;
begin
  Values := FData.NewAssociationValues;
  if AssociationDialog(Format(sModelEditorAddAssociation, [FData.CurrentClass.name]),
    FData.CurrentClass.name, Values) then
    FData.AddAssociation(Values);
end;

procedure TModelEditorCommands.EditRole;
var
  Values: TModelEditorAssociationValues;
begin
  if not FData.CanEditRole then
    Exit;
  Values := FData.AssociationValues(FData.CurrentRole);
  if AssociationDialog(Format(sModelEditorEditAssociation, [Values.Name]),
    FData.OwnerName(FData.CurrentRole), Values) then
    FData.ApplyAssociationValues(FData.CurrentRole, Values);
end;

procedure TModelEditorCommands.DeleteAssociation;
begin
  FData.DeleteAssociation;
end;

procedure TModelEditorCommands.AddMethod;
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.NewMethodValues;
  if MethodDialog(Format(sModelEditorAddMethod, [FData.CurrentClass.name]),
    FData.CurrentClass.name, Values) then
    FData.AddMethod(Values);
end;

procedure TModelEditorCommands.EditMethod;
var
  Values: TModelEditorMethodValues;
begin
  if not FData.CanEditMethod then
    Exit;
  Values := FData.MethodValues(FData.CurrentOperation);
  if MethodDialog(Format(sModelEditorEditMethod, [Values.Name]),
    FData.OwnerName(FData.CurrentOperation), Values) then
    FData.ApplyMethodValues(FData.CurrentOperation, Values);
end;

procedure TModelEditorCommands.DeleteMethod;
begin
  FData.DeleteMethod;
end;

procedure TModelEditorCommands.Validate;
begin
  FData.Validate;
end;

function TModelEditorCommands.CanExecute(ACommand: TModelEditorCommand): Boolean;
begin
  case ACommand of
    mcEditClass: Result := FData.CanEditClass;
    mcDeleteClass: Result := FData.CanDeleteClass;
    mcAddAttribute: Result := FData.CanAddAttribute;
    mcEditAttribute: Result := FData.CanEditAttribute;
    mcDeleteAttribute: Result := FData.CanDeleteAttribute;
    mcAddAssociation: Result := FData.CanAddAssociation;
    mcEditRole: Result := FData.CanEditRole;
    mcDeleteAssociation: Result := FData.CanDeleteAssociation;
    mcAddMethod: Result := FData.CanAddMethod;
    mcEditMethod: Result := FData.CanEditMethod;
    mcDeleteMethod: Result := FData.CanDeleteMethod;
  else
    Result := True;
  end;
end;

procedure TModelEditorCommands.Execute(ACommand: TModelEditorCommand);
begin
  case ACommand of
    mcNewModel: NewModel;
    mcOpenModel: OpenModel;
    mcSaveModel: SaveModel;
    mcSaveModelAs: SaveModelAs;
    mcGenerateCode: GenerateCode;
    mcChooseTypeNames: ChooseTypeNames;
    mcEditSettings: EditSettings;
    mcAddClass: AddClass;
    mcEditClass: EditClass;
    mcDeleteClass: DeleteClass;
    mcAddAttribute: AddAttribute;
    mcEditAttribute: EditAttribute;
    mcDeleteAttribute: DeleteAttribute;
    mcAddAssociation: AddAssociation;
    mcEditRole: EditRole;
    mcDeleteAssociation: DeleteAssociation;
    mcAddMethod: AddMethod;
    mcEditMethod: EditMethod;
    mcDeleteMethod: DeleteMethod;
    mcValidate: Validate;
  end;
end;

function TModelEditorCommands.MemberCaption(const AOf, ANone: string): string;
begin
  if FData.CurrentClass <> nil then
    Result := Format(AOf, [FData.CurrentClass.name])
  else
    Result := ANone;
end;

function TModelEditorCommands.AttributesCaption: string;
begin
  Result := MemberCaption(sModelEditorAttributesOf, sModelEditorAttributes);
end;

function TModelEditorCommands.RolesCaption: string;
begin
  Result := MemberCaption(sModelEditorRolesOf, sModelEditorRoles);
end;

function TModelEditorCommands.MethodsCaption: string;
begin
  Result := MemberCaption(sModelEditorMethodsOf, sModelEditorMethods);
end;

function TModelEditorCommands.FindingsCaption: string;
begin
  Result := FData.ValidationSummary;
  if Result = '' then
    Result := sModelEditorConsistencyCheck;
end;

function TModelEditorCommands.StatusText: string;
begin
  if FStatus <> '' then
    Result := FStatus
  else if FData.bdsClasses.Active then
    Result := FData.Document.FileName + '  ' +
      Format(sModelEditorClassCount, [FData.bdsClasses.RecordCount]) + '  ' +
      Format(sModelEditorTypeNamesFrom, [FData.TypeNamesName])
  else
    Result := '';
end;

{ TModelEditorScriptedDialogs }

constructor TModelEditorScriptedDialogs.Create;
begin
  inherited Create;
  FDialogOK := True;
  FSaveAnswer := saCancel;
end;

function TModelEditorScriptedDialogs.AskSave(const AQuestion: string): TModelEditorSaveAnswer;
begin
  FLastQuestion := AQuestion;
  Result := FSaveAnswer;
end;

function TModelEditorScriptedDialogs.ConfirmDelete(const AQuestion: string): Boolean;
begin
  FLastQuestion := AQuestion;
  Result := FDialogOK;
end;

function TModelEditorScriptedDialogs.ChooseSaveFile(var AFileName: string): Boolean;
begin
  AFileName := IncludeTrailingPathDelimiter(FFolder) + ExtractFileName(AFileName);
  Result := True;
end;

function TModelEditorScriptedDialogs.ChooseModelFile(const AInitialDir: string; out AFileName: string): Boolean;
begin
  AFileName := FFileName;
  Result := FDialogOK and (FFileName <> '');
end;

function TModelEditorScriptedDialogs.ChooseTypeNamesFile(const AInitialDir: string; out AFileName: string): Boolean;
begin
  AFileName := FFileName;
  Result := FDialogOK and (FFileName <> '');
end;

function TModelEditorScriptedDialogs.ChooseCodeFolder(var AFolder: string): Boolean;
begin
  AFolder := FFolder;
  Result := True;
end;

function TModelEditorScriptedDialogs.EditSettings(ASettings: TModelEditorSettings; const AModelFile: string): Boolean;
begin
  if FDialogOK then
  begin
    ASettings.FavoriteModel := FNewName;
    ASettings.OpenFavoriteAtStart := True;
  end;
  Result := FDialogOK;
end;

function TModelEditorScriptedDialogs.EditClass(const ACaption: string; ASuperclassNames: TStrings;
  var AValues: TModelEditorClassValues): Boolean;
begin
  FLastCaption := ACaption;
  if FNewName <> '' then
    AValues.Name := FNewName;
  if FNewSuperclass <> '' then
    AValues.Superclass := FNewSuperclass;
  Result := FDialogOK;
end;

function TModelEditorScriptedDialogs.EditAttribute(const ACaption, AClassName: string; ATypeNames: TStrings;
  var AValues: TModelEditorAttributeValues): Boolean;
begin
  FLastCaption := ACaption;
  FLastDialogClass := AClassName;
  if FNewName <> '' then
    AValues.Name := FNewName;
  Result := FDialogOK;
end;

function TModelEditorScriptedDialogs.EditAssociation(const ACaption, AClassName: string; AClassNames: TStrings;
  var AValues: TModelEditorAssociationValues): Boolean;
begin
  FLastCaption := ACaption;
  FLastDialogClass := AClassName;
  if FNewName <> '' then
    AValues.Other.RoleName := FNewName;
  Result := FDialogOK;
end;

function TModelEditorScriptedDialogs.EditMethod(const ACaption, AClassName: string; ATypeNames, AKinds: TStrings;
  var AValues: TModelEditorMethodValues): Boolean;
begin
  FLastCaption := ACaption;
  FLastDialogClass := AClassName;
  if FNewName <> '' then
    AValues.Name := FNewName;
  Result := FDialogOK;
end;

function TModelEditorScriptedDialogs.EditOcl(const AClassName: string; var AExpression: string): Boolean;
begin
  FLastOclClass := AClassName;
  if FOcl <> '' then
    AExpression := FOcl;
  Result := FDialogOK;
end;

end.
