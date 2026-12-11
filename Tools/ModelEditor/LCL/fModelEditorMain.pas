{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit fModelEditorMain;

{ The LCL client of the standalone model editor (#128): the classes of a
  model in one grid, the attributes and the roles (associations) of the
  selected class side by side below it, and the findings of the consistency
  check at the bottom; a double click on a finding selects what it is about.

  What it shows and does is in the data module the LCL and the FMX client
  share (../Core/BoldModelEditorData.pas): the model document, the Bold
  handles, the two TBoldDataSets the grids show, the commands, and the
  question about unsaved changes. The form adds what is the LCL's: the
  grids (a TDBGrid on a TDataSource on each dataset), an action per command
  with its menu item and button, and the dialogs. File > Settings edits the
  settings the clients share (../Core/BoldModelEditorSettings.pas, kept in
  BoldDraft.ini next to the program) in fModelEditorSettings: a favorite
  model, opened at start when it is to be and the command line names no
  model. The model to open at start is opened once the event loop runs
  (OpenStartModel), so that an error in it goes to the global exception
  handler with the window up and BoldDraft goes on without it. The grids show and
  select; a class, an attribute, an association or a method is added and
  changed in its dialog (fModelEditorClass, fModelEditorAttribute,
  fModelEditorAssociation, fModelEditorMethod), opened by Add, Edit or a
  double click, and deleted by its command.

  BoldEnvironmentLCL, named in the uses clause below, drains Bold's display
  queue from the LCL's idle handling, so the grids follow a change of the
  model with no code here. }

interface

uses
  SysUtils,
  Classes,
  Forms,
  Controls,
  Graphics,
  StdCtrls,
  ExtCtrls,
  ComCtrls,
  Menus,
  ActnList,
  Dialogs,
  DB,
  Grids,
  DBGrids,
  BoldUMLModel,
  BoldModelEditorData,
  BoldModelEditorSettings;

type
  TfrmModelEditorMain = class(TForm)
    mnuMain: TMainMenu;
    mnuFile: TMenuItem;
    mniNew: TMenuItem;
    mniOpen: TMenuItem;
    mniSave: TMenuItem;
    mniSaveAs: TMenuItem;
    mniFileSep1: TMenuItem;
    mniGenerate: TMenuItem;
    mniTypeNames: TMenuItem;
    mniFileSep2: TMenuItem;
    mniSettings: TMenuItem;
    mniFileSep3: TMenuItem;
    mniExit: TMenuItem;
    mnuModel: TMenuItem;
    mniAddClass: TMenuItem;
    mniEditClass: TMenuItem;
    mniDeleteClass: TMenuItem;
    mniModelSep1: TMenuItem;
    mniAddAttribute: TMenuItem;
    mniEditAttribute: TMenuItem;
    mniDeleteAttribute: TMenuItem;
    mniModelSep3: TMenuItem;
    mniAddAssociation: TMenuItem;
    mniEditRole: TMenuItem;
    mniDeleteAssociation: TMenuItem;
    mniModelSep4: TMenuItem;
    mniAddMethod: TMenuItem;
    mniEditMethod: TMenuItem;
    mniDeleteMethod: TMenuItem;
    mniModelSep2: TMenuItem;
    mniValidate: TMenuItem;
    alActions: TActionList;
    actNew: TAction;
    actOpen: TAction;
    actSave: TAction;
    actSaveAs: TAction;
    actGenerate: TAction;
    actTypeNames: TAction;
    actSettings: TAction;
    actExit: TAction;
    actAddClass: TAction;
    actEditClass: TAction;
    actDeleteClass: TAction;
    actAddAttribute: TAction;
    actEditAttribute: TAction;
    actDeleteAttribute: TAction;
    actAddAssociation: TAction;
    actEditRole: TAction;
    actDeleteAssociation: TAction;
    actAddMethod: TAction;
    actEditMethod: TAction;
    actDeleteMethod: TAction;
    actValidate: TAction;
    pnlToolbar: TPanel;
    btnOpen: TButton;
    pnlClasses: TPanel;
    pnlClassBar: TPanel;
    lblClasses: TLabel;
    btnAddClass: TButton;
    btnEditClass: TButton;
    btnDeleteClass: TButton;
    chkShowInherited: TCheckBox;
    grdClasses: TDBGrid;
    splGrids: TSplitter;
    pcMembers: TPageControl;
    tsAttributes: TTabSheet;
    pnlAttributes: TPanel;
    pnlAttributeBar: TPanel;
    lblAttributes: TLabel;
    btnAddAttribute: TButton;
    btnEditAttribute: TButton;
    btnDeleteAttribute: TButton;
    grdAttributes: TDBGrid;
    tsLinks: TTabSheet;
    pnlRoles: TPanel;
    pnlRoleBar: TPanel;
    lblRoles: TLabel;
    btnAddAssociation: TButton;
    btnEditRole: TButton;
    btnDeleteAssociation: TButton;
    grdRoles: TDBGrid;
    tsMethods: TTabSheet;
    pnlMethods: TPanel;
    pnlMethodBar: TPanel;
    lblMethods: TLabel;
    btnAddMethod: TButton;
    btnEditMethod: TButton;
    btnDeleteMethod: TButton;
    grdMethods: TDBGrid;
    splFindings: TSplitter;
    pnlFindings: TPanel;
    pnlFindingBar: TPanel;
    btnValidate: TButton;
    lblFindings: TLabel;
    grdFindings: TDBGrid;
    sbStatus: TStatusBar;
    dsClasses: TDataSource;
    dsAttributes: TDataSource;
    dsRoles: TDataSource;
    dsMethods: TDataSource;
    dsFindings: TDataSource;
    dlgOpen: TOpenDialog;
    dlgSave: TSaveDialog;
    dlgCodeFolder: TSelectDirectoryDialog;
    dlgTypeNames: TOpenDialog;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure actNewExecute(Sender: TObject);
    procedure actOpenExecute(Sender: TObject);
    procedure actSaveExecute(Sender: TObject);
    procedure actSaveAsExecute(Sender: TObject);
    procedure actGenerateExecute(Sender: TObject);
    procedure actTypeNamesExecute(Sender: TObject);
    procedure actSettingsExecute(Sender: TObject);
    procedure actExitExecute(Sender: TObject);
    procedure actAddClassExecute(Sender: TObject);
    procedure actEditClassExecute(Sender: TObject);
    procedure actDeleteClassExecute(Sender: TObject);
    procedure actAddAttributeExecute(Sender: TObject);
    procedure actEditAttributeExecute(Sender: TObject);
    procedure actDeleteAttributeExecute(Sender: TObject);
    procedure grdClassesDblClick(Sender: TObject);
    procedure grdAttributesDblClick(Sender: TObject);
    procedure actAddAssociationExecute(Sender: TObject);
    procedure actEditRoleExecute(Sender: TObject);
    procedure actDeleteAssociationExecute(Sender: TObject);
    procedure grdRolesDblClick(Sender: TObject);
    procedure actAddMethodExecute(Sender: TObject);
    procedure actEditMethodExecute(Sender: TObject);
    procedure actDeleteMethodExecute(Sender: TObject);
    procedure grdMethodsDblClick(Sender: TObject);
    procedure actValidateExecute(Sender: TObject);
    procedure grdFindingsDblClick(Sender: TObject);
    procedure alActionsUpdate(AAction: TBasicAction; var Handled: Boolean);
    procedure chkShowInheritedChange(Sender: TObject);
    procedure GridPrepareCanvas(Sender: TObject; DataCol: Integer; Column: TColumn;
      AState: TGridDrawState);
  private
    FData: TdmModelEditor;
    // BoldDraft.ini next to the program; the self-test's are its own
    FSettings: TModelEditorSettings;
    // The model FormCreate found to open at start, for OpenStartModel
    FStartModel: string;
    FSelfTest: Boolean;
    // Where the self-test saves and generates, instead of asking
    FSelfTestFolder: string;
    FStatus: string;
    // The self-test's own exception in the event loop (#130)
    FExceptionExpected: Boolean;
    FExpectedExceptionSeen: Boolean;
    FExpectedExceptionMessage: string;
    // What the self-test's dialogs answer: OK or Cancel, and a name and a
    // superclass that replace those in the dialog when they are not empty
    FSelfTestDialogOK: Boolean;
    FSelfTestName: string;
    FSelfTestSuperclass: string;
    // The question a delete asked the self-test last
    FSelfTestQuestion: string;
    // What the self-test's OCL editor answers, when not empty, and the class
    // it was last asked in
    FSelfTestOcl: string;
    FSelfTestOclClass: string;
    // The class the self-test's last attribute, association or method dialog
    // was for
    FSelfTestDialogClass: string;
    function EditClass(const ACaption: string; AClass: TUMLClass; var AValues: TModelEditorClassValues): Boolean;
    { The settings dialog: True with the changed settings in FSettings after
      OK }
    function EditSettings: Boolean;
    { The attribute, the association and the method dialog, for a member of
      the class AClassName: the selected class for a new one, the class it
      belongs to (TdmModelEditor.OwnerName) for an inherited one }
    function EditAttribute(const ACaption, AClassName: string; var AValues: TModelEditorAttributeValues): Boolean;
    function EditAssociation(const ACaption, AClassName: string; var AValues: TModelEditorAssociationValues): Boolean;
    function EditMethod(const ACaption, AClassName: string; var AValues: TModelEditorMethodValues): Boolean;
    { The dialogs' OnEditOcl: Bold's OCL editor in the class AClassName }
    function EditOcl(const AClassName: string; var AExpression: string): Boolean;
    function AskSave(const ADocumentName: string): TModelEditorSaveAnswer;
    { The data module's OnConfirmDelete: Yes or No to its question before a
      class, an attribute, an association or a method is deleted }
    function ConfirmDelete(const AQuestion: string): Boolean;
    function ChooseSaveFile(var AFileName: string): Boolean;
    procedure AppIdle(Sender: TObject; var Done: Boolean);
    { Opens FStartModel, queued by FormCreate (Application.QueueAsyncCall):
      the LCL's event loop gives an exception from it to the global handler,
      which logs it with its call stack and shows it, and BoldDraft goes on
      with no model }
    procedure OpenStartModel(AData: PtrInt);
    procedure ShowState;
    { Shows the tab of what a finding is about: Attributes, Links or Methods }
    procedure ShowTabFor(AKind: TModelEditorElementKind);
    procedure Settle;
    procedure SelfTestException(Sender: TObject; E: Exception);
  public
    { Opens the model named on the command line, checks what the grids and
      the commands do, as the lpr's --selftest describes, and returns the
      number of failed checks, or 100 after an exception }
    function RunSelfTest: Integer;
  end;

var
  frmModelEditorMain: TfrmModelEditorMain;

{ True when the command line has --selftest, -selftest or /selftest }
function IsSelfTestRun: Boolean;

{ Starts BoldDraftLCL.selftest.txt next to the program; the self-test
  writes its steps there as it goes, so a run that stops shows where }
procedure StartSelfTestLog;
procedure SelfTestTrace(const S: string);

implementation

{$R *.lfm}

uses
  BoldEnvironmentLCL, // registers Bold's LCL environment
  BoldLogInterfaces,
  BoldLogSinks,
  BoldExceptionTrace,
  BoldExceptionLog,
  BoldUMLTypes,
  BoldOclExpressionDialogLCL,
  fModelEditorClass,
  fModelEditorAttribute,
  fModelEditorAssociation,
  fModelEditorMethod,
  fModelEditorSettings;

resourcestring
  sSaveChanges = 'Save the changes of %s?';
  sAttributesOf = 'Attributes of %s';
  sAttributes = 'Attributes';
  sRolesOf = 'Links of %s';
  sRoles = 'Links';
  sMethodsOf = 'Methods of %s';
  sMethods = 'Methods';
  sAddAssociation = 'Add association to %s';
  sEditAssociation = 'Edit association %s';
  sConsistencyCheck = 'Consistency check';
  sAddClass = 'Add class';
  sEditClass = 'Edit class %s';
  sAddAttribute = 'Add attribute to %s';
  sEditAttribute = 'Edit attribute %s';
  sAddMethod = 'Add method to %s';
  sEditMethod = 'Edit method %s';
  sGenerated = 'Business classes generated into %s';
  sClassCount = '%d classes';
  sTypeNamesFrom = 'type names: %s';
  sFormFilter = 'Forms (*.dfm;*.lfm;*.fmx)|*.dfm;*.lfm;*.fmx|All files|*';
  sFavoriteMissing = 'The favorite model %s is not there';

var
  SelfTestLog: string = '';

function IsSelfTestRun: Boolean;
var
  I: Integer;
  Param: string;
begin
  Result := False;
  for I := 1 to ParamCount do
  begin
    Param := ParamStr(I);
    if SameText(Param, '--selftest') or SameText(Param, '-selftest') or SameText(Param, '/selftest') then
      Result := True;
  end;
end;

procedure WriteLog(const S: string; AAppend: Boolean);
var
  Log: TextFile;
begin
  AssignFile(Log, SelfTestLog);
  if AAppend then
    Append(Log)
  else
    Rewrite(Log);
  try
    Writeln(Log, S);
  finally
    CloseFile(Log);
  end;
end;

procedure StartSelfTestLog;
begin
  SelfTestLog := ChangeFileExt(ParamStr(0), '.selftest.txt');
  WriteLog('BoldDraftLCL self-test', False);
end;

procedure SelfTestTrace(const S: string);
begin
  if SelfTestLog <> '' then
    WriteLog(S, True);
end;

procedure DeleteFolder(const AFolder: string);
var
  Search: TSearchRec;
begin
  if FindFirst(IncludeTrailingPathDelimiter(AFolder) + '*', faAnyFile, Search) = 0 then
  try
    repeat
      if (Search.Attr and faDirectory) = 0 then
        DeleteFile(IncludeTrailingPathDelimiter(AFolder) + Search.Name);
    until FindNext(Search) <> 0;
  finally
    FindClose(Search);
  end;
  RemoveDir(AFolder);
end;

{ TfrmModelEditorMain }

procedure TfrmModelEditorMain.FormCreate(Sender: TObject);
var
  MissingFavorite, TypeNamesFile: string;
begin
  FSelfTest := IsSelfTestRun;
  FSelfTestDialogOK := True;
  FData := TdmModelEditor.Create(Self);
  if FSelfTest then
    // The self-test neither reads nor writes the user's settings: it gives
    // FSettings a file in its temporary folder when it checks them
    FSettings := TModelEditorSettings.Create('')
  else
  begin
    FSettings := TModelEditorSettings.Create(ModelEditorSettingsFile);
    FSettings.Load;
  end;
  // Exceptions go to BoldDraftLCL.log next to the program with their call
  // stacks, then to the user: BoldExceptionLogLCL, named in the .lpr (#130)
  if FSelfTest then
  begin
    // No window to show an error in: the self-test log gets it. The exception
    // log still logs it first, but not to its file
    Application.OnException := SelfTestException;
    BoldExceptionLogSink.Enabled := False;
  end;
  FData.OnAskSave := AskSave;
  FData.OnConfirmDelete := ConfirmDelete;
  FData.OnChooseSaveFile := ChooseSaveFile;
  dsClasses.DataSet := FData.bdsClasses;
  dsAttributes.DataSet := FData.bdsAttributes;
  dsRoles.DataSet := FData.bdsRoles;
  dsMethods.DataSet := FData.bdsOperations;
  dsFindings.DataSet := FData.bdsViolations;
  // As the FMX grids: a horizontal scroll bar only when the columns do not
  // fit. TDBGrid sets ssBoth itself, and a form file cannot keep ssAutoBoth,
  // the declared default, which the IDE leaves out when it saves the form.
  // TDBGrid shows its vertical scroll bar in either case
  grdClasses.ScrollBars := ssAutoBoth;
  grdAttributes.ScrollBars := ssAutoBoth;
  grdRoles.ScrollBars := ssAutoBoth;
  grdMethods.ScrollBars := ssAutoBoth;
  grdFindings.ScrollBars := ssAutoBoth;
  dlgOpen.Filter := 'Bold models (*.bld)|*.bld|All files|*';
  dlgSave.Filter := dlgOpen.Filter;
  dlgTypeNames.Filter := sFormFilter;
  TypeNamesFile := TypeNamesFileFromCommandLine;
  if TypeNamesFile <> '' then
    FData.LoadTypeNames(TypeNamesFile);
  // The model of the command line, else the favorite model when it is to
  // be opened at start: opened once the event loop runs, not here
  FStartModel := FSettings.ModelAtStart(ModelFileFromCommandLine, MissingFavorite);
  if FStartModel <> '' then
    Application.QueueAsyncCall(OpenStartModel, 0);
  if MissingFavorite <> '' then
    FStatus := Format(sFavoriteMissing, [MissingFavorite]);
  Application.OnIdle := AppIdle;
  ShowState;
end;

procedure TfrmModelEditorMain.FormDestroy(Sender: TObject);
begin
  Application.RemoveAsyncCalls(Self);
  Application.OnIdle := nil;
  // The grids let go of the datasets before the data module frees them
  dsFindings.DataSet := nil;
  dsMethods.DataSet := nil;
  dsRoles.DataSet := nil;
  dsAttributes.DataSet := nil;
  dsClasses.DataSet := nil;
  FreeAndNil(FData);
  FreeAndNil(FSettings);
end;

procedure TfrmModelEditorMain.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := FData.CloseModel;
end;

function TfrmModelEditorMain.AskSave(const ADocumentName: string): TModelEditorSaveAnswer;
begin
  case MessageDlg(Format(sSaveChanges, [ADocumentName]), mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
    mrYes: Result := saSave;
    mrNo: Result := saDiscard;
  else
    Result := saCancel;
  end;
end;

function TfrmModelEditorMain.ConfirmDelete(const AQuestion: string): Boolean;
begin
  if FSelfTest then
  begin
    FSelfTestQuestion := AQuestion;
    Exit(FSelfTestDialogOK);
  end;
  Result := MessageDlg(AQuestion, mtConfirmation, [mbYes, mbNo], 0) = mrYes;
end;

function TfrmModelEditorMain.ChooseSaveFile(var AFileName: string): Boolean;
begin
  if FSelfTest then
  begin
    AFileName := IncludeTrailingPathDelimiter(FSelfTestFolder) + ExtractFileName(AFileName);
    Exit(True);
  end;
  if AFileName <> '' then
  begin
    dlgSave.InitialDir := ExtractFilePath(AFileName);
    dlgSave.FileName := ExtractFileName(AFileName);
  end;
  Result := dlgSave.Execute;
  if Result then
    AFileName := dlgSave.FileName;
end;

procedure TfrmModelEditorMain.OpenStartModel(AData: PtrInt);
begin
  FData.OpenAtStart(FStartModel);
end;

procedure TfrmModelEditorMain.AppIdle(Sender: TObject; var Done: Boolean);
begin
  // Done is left alone: Bold's queue has an idle handler of its own
  ShowState;
end;

procedure TfrmModelEditorMain.ShowState;
var
  AClass: TUMLClass;
begin
  Caption := FData.Title;
  AClass := FData.CurrentClass;
  if Assigned(AClass) then
  begin
    lblAttributes.Caption := Format(sAttributesOf, [AClass.name]);
    lblRoles.Caption := Format(sRolesOf, [AClass.name]);
    lblMethods.Caption := Format(sMethodsOf, [AClass.name]);
  end
  else
  begin
    lblAttributes.Caption := sAttributes;
    lblRoles.Caption := sRoles;
    lblMethods.Caption := sMethods;
  end;
  if FData.ValidationSummary <> '' then
    lblFindings.Caption := FData.ValidationSummary
  else
    lblFindings.Caption := sConsistencyCheck;
  if FStatus <> '' then
    sbStatus.SimpleText := FStatus
  else if FData.bdsClasses.Active then
    sbStatus.SimpleText := FData.Document.FileName + '  ' +
      Format(sClassCount, [FData.bdsClasses.RecordCount]) + '  ' +
      Format(sTypeNamesFrom, [FData.TypeNamesName]);
end;

procedure TfrmModelEditorMain.alActionsUpdate(AAction: TBasicAction; var Handled: Boolean);
begin
  actEditClass.Enabled := FData.CanEditClass;
  actDeleteClass.Enabled := FData.CanDeleteClass;
  actAddAttribute.Enabled := FData.CanAddAttribute;
  actEditAttribute.Enabled := FData.CanEditAttribute;
  actDeleteAttribute.Enabled := FData.CanDeleteAttribute;
  actAddAssociation.Enabled := FData.CanAddAssociation;
  actEditRole.Enabled := FData.CanEditRole;
  actDeleteAssociation.Enabled := FData.CanDeleteAssociation;
  actAddMethod.Enabled := FData.CanAddMethod;
  actEditMethod.Enabled := FData.CanEditMethod;
  actDeleteMethod.Enabled := FData.CanDeleteMethod;
end;

procedure TfrmModelEditorMain.chkShowInheritedChange(Sender: TObject);
begin
  FData.ShowInherited := chkShowInherited.Checked;
end;

procedure TfrmModelEditorMain.actNewExecute(Sender: TObject);
begin
  if FData.CloseModel then
  begin
    FData.NewModel;
    FStatus := '';
  end;
end;

procedure TfrmModelEditorMain.actOpenExecute(Sender: TObject);
begin
  if not FData.CloseModel then
    Exit;
  if FData.Document.FileName <> '' then
    dlgOpen.InitialDir := ExtractFilePath(FData.Document.FileName);
  if dlgOpen.Execute then
  begin
    FData.Open(dlgOpen.FileName);
    FStatus := '';
  end;
end;

procedure TfrmModelEditorMain.actSaveExecute(Sender: TObject);
begin
  FData.SaveModel;
end;

procedure TfrmModelEditorMain.actSaveAsExecute(Sender: TObject);
begin
  FData.SaveModelAs;
end;

procedure TfrmModelEditorMain.actGenerateExecute(Sender: TObject);
var
  Folder: string;
begin
  if FSelfTest then
    Folder := FSelfTestFolder
  else
  begin
    dlgCodeFolder.InitialDir := FData.DefaultCodeFolder;
    if not dlgCodeFolder.Execute then
      Exit;
    Folder := dlgCodeFolder.FileName;
  end;
  FData.GenerateCode(Folder);
  FStatus := Format(sGenerated, [Folder]);
end;

procedure TfrmModelEditorMain.actTypeNamesExecute(Sender: TObject);
begin
  if FData.Document.TypeNamesFile <> '' then
    dlgTypeNames.InitialDir := ExtractFilePath(FData.Document.TypeNamesFile)
  else
    dlgTypeNames.InitialDir := FData.DefaultCodeFolder;
  if dlgTypeNames.Execute then
  begin
    FData.LoadTypeNames(dlgTypeNames.FileName);
    FStatus := '';
  end;
end;

procedure TfrmModelEditorMain.actSettingsExecute(Sender: TObject);
begin
  if EditSettings then
    FSettings.Save;
end;

function TfrmModelEditorMain.EditSettings: Boolean;
begin
  if FSelfTest then
  begin
    // No window: OK gives FSelfTestName as the favorite model, opened at
    // start
    if FSelfTestDialogOK then
    begin
      FSettings.FavoriteModel := FSelfTestName;
      FSettings.OpenFavoriteAtStart := True;
    end;
    Exit(FSelfTestDialogOK);
  end;
  Result := EditModelEditorSettings(FSettings, FData.Document.FileName);
end;

procedure TfrmModelEditorMain.actExitExecute(Sender: TObject);
begin
  Close;
end;

function TfrmModelEditorMain.EditClass(const ACaption: string; AClass: TUMLClass; var AValues: TModelEditorClassValues): Boolean;
var
  SuperclassNames: TStringList;
begin
  if FSelfTest then
  begin
    if FSelfTestName <> '' then
      AValues.Name := FSelfTestName;
    if FSelfTestSuperclass <> '' then
      AValues.Superclass := FSelfTestSuperclass;
    Exit(FSelfTestDialogOK);
  end;
  SuperclassNames := TStringList.Create;
  try
    // AClass is nil for a new class
    FData.GetSuperclassNames(AClass, SuperclassNames);
    Result := EditClassValues(ACaption, SuperclassNames, AValues);
  finally
    SuperclassNames.Free;
  end;
end;

function TfrmModelEditorMain.EditAttribute(const ACaption, AClassName: string; var AValues: TModelEditorAttributeValues): Boolean;
var
  TypeNames: TStringList;
begin
  if FSelfTest then
  begin
    FSelfTestDialogClass := AClassName;
    if FSelfTestName <> '' then
      AValues.Name := FSelfTestName;
    Exit(FSelfTestDialogOK);
  end;
  TypeNames := TStringList.Create;
  try
    FData.GetTypeNames(TypeNames);
    Result := EditAttributeValues(ACaption, AClassName, TypeNames, EditOcl, AValues);
  finally
    TypeNames.Free;
  end;
end;

function TfrmModelEditorMain.EditAssociation(const ACaption, AClassName: string; var AValues: TModelEditorAssociationValues): Boolean;
var
  ClassNames: TStringList;
begin
  if FSelfTest then
  begin
    FSelfTestDialogClass := AClassName;
    if FSelfTestName <> '' then
      AValues.Other.RoleName := FSelfTestName;
    Exit(FSelfTestDialogOK);
  end;
  ClassNames := TStringList.Create;
  try
    FData.GetClassNames(ClassNames);
    Result := EditAssociationValues(ACaption, AClassName, ClassNames, EditOcl, AValues);
  finally
    ClassNames.Free;
  end;
end;

function TfrmModelEditorMain.EditMethod(const ACaption, AClassName: string; var AValues: TModelEditorMethodValues): Boolean;
var
  TypeNames, Kinds: TStringList;
begin
  if FSelfTest then
  begin
    FSelfTestDialogClass := AClassName;
    if FSelfTestName <> '' then
      AValues.Name := FSelfTestName;
    Exit(FSelfTestDialogOK);
  end;
  TypeNames := TStringList.Create;
  Kinds := TStringList.Create;
  try
    FData.GetMethodTypeNames(TypeNames);
    FData.GetMethodKinds(Kinds);
    Result := EditMethodValues(ACaption, TypeNames, Kinds, AValues);
  finally
    Kinds.Free;
    TypeNames.Free;
  end;
end;

function TfrmModelEditorMain.EditOcl(const AClassName: string; var AExpression: string): Boolean;
begin
  if FSelfTest then
  begin
    // No window: the self-test notes the class and answers for the editor
    FSelfTestOclClass := AClassName;
    if FSelfTestOcl <> '' then
      AExpression := FSelfTestOcl;
    Exit(FSelfTestDialogOK);
  end;
  Result := BoldEditOclExpressionLCL(AExpression, FData.OclContext(AClassName));
end;

procedure TfrmModelEditorMain.actAddClassExecute(Sender: TObject);
var
  Values: TModelEditorClassValues;
begin
  Values := FData.NewClassValues;
  if EditClass(sAddClass, nil, Values) then
    FData.AddClass(Values);
end;

procedure TfrmModelEditorMain.actEditClassExecute(Sender: TObject);
var
  Values: TModelEditorClassValues;
begin
  if not FData.CanEditClass then
    Exit;
  Values := FData.ClassValues(FData.CurrentClass);
  if EditClass(Format(sEditClass, [Values.Name]), FData.CurrentClass, Values) then
    FData.ApplyClassValues(FData.CurrentClass, Values);
end;

procedure TfrmModelEditorMain.grdClassesDblClick(Sender: TObject);
begin
  actEditClass.Execute;
end;

procedure TfrmModelEditorMain.actDeleteClassExecute(Sender: TObject);
begin
  FData.DeleteClass;
end;

procedure TfrmModelEditorMain.actAddAttributeExecute(Sender: TObject);
var
  Values: TModelEditorAttributeValues;
begin
  Values := FData.NewAttributeValues;
  if EditAttribute(Format(sAddAttribute, [FData.CurrentClass.name]), FData.CurrentClass.name, Values) then
    FData.AddAttribute(Values);
end;

procedure TfrmModelEditorMain.actEditAttributeExecute(Sender: TObject);
var
  Values: TModelEditorAttributeValues;
begin
  if not FData.CanEditAttribute then
    Exit;
  Values := FData.AttributeValues(FData.CurrentAttribute);
  if EditAttribute(Format(sEditAttribute, [Values.Name]), FData.OwnerName(FData.CurrentAttribute), Values) then
    FData.ApplyAttributeValues(FData.CurrentAttribute, Values);
end;

procedure TfrmModelEditorMain.grdAttributesDblClick(Sender: TObject);
begin
  actEditAttribute.Execute;
end;

procedure TfrmModelEditorMain.actDeleteAttributeExecute(Sender: TObject);
begin
  FData.DeleteAttribute;
end;

procedure TfrmModelEditorMain.actAddAssociationExecute(Sender: TObject);
var
  Values: TModelEditorAssociationValues;
begin
  Values := FData.NewAssociationValues;
  if EditAssociation(Format(sAddAssociation, [FData.CurrentClass.name]), FData.CurrentClass.name, Values) then
    FData.AddAssociation(Values);
end;

procedure TfrmModelEditorMain.actEditRoleExecute(Sender: TObject);
var
  Values: TModelEditorAssociationValues;
begin
  if not FData.CanEditRole then
    Exit;
  Values := FData.AssociationValues(FData.CurrentRole);
  if EditAssociation(Format(sEditAssociation, [Values.Name]), FData.OwnerName(FData.CurrentRole), Values) then
    FData.ApplyAssociationValues(FData.CurrentRole, Values);
end;

procedure TfrmModelEditorMain.grdRolesDblClick(Sender: TObject);
begin
  actEditRole.Execute;
end;

procedure TfrmModelEditorMain.actDeleteAssociationExecute(Sender: TObject);
begin
  FData.DeleteAssociation;
end;

procedure TfrmModelEditorMain.actAddMethodExecute(Sender: TObject);
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.NewMethodValues;
  if EditMethod(Format(sAddMethod, [FData.CurrentClass.name]), FData.CurrentClass.name, Values) then
    FData.AddMethod(Values);
end;

procedure TfrmModelEditorMain.actEditMethodExecute(Sender: TObject);
var
  Values: TModelEditorMethodValues;
begin
  if not FData.CanEditMethod then
    Exit;
  Values := FData.MethodValues(FData.CurrentOperation);
  if EditMethod(Format(sEditMethod, [Values.Name]), FData.OwnerName(FData.CurrentOperation), Values) then
    FData.ApplyMethodValues(FData.CurrentOperation, Values);
end;

procedure TfrmModelEditorMain.grdMethodsDblClick(Sender: TObject);
begin
  actEditMethod.Execute;
end;

procedure TfrmModelEditorMain.actDeleteMethodExecute(Sender: TObject);
begin
  FData.DeleteMethod;
end;

procedure TfrmModelEditorMain.actValidateExecute(Sender: TObject);
begin
  FData.Validate;
end;

procedure TfrmModelEditorMain.grdFindingsDblClick(Sender: TObject);
begin
  if FData.SelectViolationElement then
    ShowTabFor(FData.ViolationElementKind);
end;

procedure TfrmModelEditorMain.GridPrepareCanvas(Sender: TObject; DataCol: Integer;
  Column: TColumn; AState: TGridDrawState);
var
  Grid: TDBGrid;
begin
  // A TDBGrid shows one empty row for an empty dataset, selected; the FMX
  // grids show no row then
  Grid := Sender as TDBGrid;
  if not (gdFixed in AState) and Assigned(Grid.DataSource.DataSet) and
    Grid.DataSource.DataSet.IsEmpty then
    Grid.Canvas.Brush.Color := Grid.Color;
end;

procedure TfrmModelEditorMain.ShowTabFor(AKind: TModelEditorElementKind);
begin
  case AKind of
    ekAttribute: pcMembers.ActivePage := tsAttributes;
    ekRole: pcMembers.ActivePage := tsLinks;
    ekOperation: pcMembers.ActivePage := tsMethods;
  else
    // A class, or something else: the tab stays
  end;
end;

procedure TfrmModelEditorMain.SelfTestException(Sender: TObject; E: Exception);
begin
  if FExceptionExpected then
  begin
    FExpectedExceptionSeen := True;
    FExpectedExceptionMessage := E.Message;
    Exit;
  end;
  SelfTestTrace('EXCEPTION ' + BoldExceptionReport(E));
end;

{ Raises for the self-test's check of the call stack }
procedure RaiseForTheSelfTest;
begin
  raise Exception.Create('raised for the self-test');
end;

procedure TfrmModelEditorMain.Settle;
var
  Start: QWord;
  i: Integer;
begin
  // What Application.Run does, for a while and without waiting: messages,
  // then the idle handlers, where the LCL environment drains Bold's display
  // queue. TBoldDataSet refreshes after a Bold-side change through
  // BoldSharedClock, which arrives on the main thread with the messages.
  Start := GetTickCount64;
  repeat
    Application.ProcessMessages;
    Application.Idle(False);
    Sleep(10);
  until GetTickCount64 - Start > 300;
  // The idle handling updates the actions of the forms that are shown only;
  // this one is not
  for i := 0 to alActions.ActionCount - 1 do
    alActions.Actions[i].Update;
end;

function TfrmModelEditorMain.RunSelfTest: Integer;
var
  Failures: Integer;
  Guid: TGUID;
  ClassCount: Integer;
  Report: string;
  Memory: TBoldMemoryLogSink;
  MemoryRef: IBoldLogSink;
  ClassDialog: TfrmModelEditorClass;
  AttributeDialog: TfrmModelEditorAttribute;
  ClassValues: TModelEditorClassValues;
  SuperclassNames: TStringList;
  AttributeValues: TModelEditorAttributeValues;
  TypeNames: TStringList;
  RoleCount: Integer;
  AssociationDialog: TfrmModelEditorAssociation;
  AssociationValues: TModelEditorAssociationValues;
  ClassNames: TStringList;
  MethodCount: Integer;
  MethodDialog: TfrmModelEditorMethod;
  MethodValues: TModelEditorMethodValues;
  Kinds: TStringList;
  OclDialog: TBoldOclExpressionDialog;
  SettingsDialog: TfrmModelEditorSettings;
  Settings: TModelEditorSettings;
  BrokenModel, ModelBefore: string;
  Lines: TStringList;
  Found: Boolean;
  i: Integer;

  procedure Check(const AWhat: string; APassed: Boolean; const AActual: string);
  begin
    if APassed then
      SelfTestTrace('  OK    ' + AWhat + ' = ' + AActual)
    else
    begin
      SelfTestTrace('  FAIL  ' + AWhat + ' = ' + AActual);
      Inc(Failures);
    end;
  end;

  function SelectFindingWith(const AText: string): Boolean;
  begin
    Result := False;
    FData.bdsViolations.First;
    while not FData.bdsViolations.Eof do
    begin
      if Pos(AText, FData.bdsViolations.FieldByName('Description').AsString) > 0 then
        Exit(True);
      FData.bdsViolations.Next;
    end;
  end;

  function SelectClassNamed(const AName: string): Boolean;
  begin
    Result := False;
    FData.bdsClasses.First;
    while not FData.bdsClasses.Eof do
    begin
      if FData.bdsClasses.FieldByName('Name').AsString = AName then
        Exit(True);
      FData.bdsClasses.Next;
    end;
  end;

  function SelectRoleNamed(const AName: string): Boolean;
  begin
    Result := False;
    FData.bdsRoles.First;
    while not FData.bdsRoles.Eof do
    begin
      if FData.bdsRoles.FieldByName('Role').AsString = AName then
        Exit(True);
      FData.bdsRoles.Next;
    end;
  end;

  { The column of a grid that shows the field AFieldName is visible }
  function ColumnShown(AGrid: TDBGrid; const AFieldName: string): Boolean;
  var
    j: Integer;
  begin
    Result := False;
    for j := 0 to AGrid.Columns.Count - 1 do
      if SameText(AGrid.Columns[j].FieldName, AFieldName) then
        Exit(AGrid.Columns[j].Visible);
  end;

  { AControl is on ATab, directly or inside a panel of it }
  function IsOn(AControl: TControl; ATab: TTabSheet): Boolean;
  var
    Parent: TWinControl;
  begin
    Parent := AControl.Parent;
    while Assigned(Parent) and (Parent <> ATab) do
      Parent := Parent.Parent;
    Result := Parent = ATab;
  end;

  function SelectAttributeNamed(const AName: string): Boolean;
  begin
    Result := False;
    FData.bdsAttributes.First;
    while not FData.bdsAttributes.Eof do
    begin
      if FData.bdsAttributes.FieldByName('Name').AsString = AName then
        Exit(True);
      FData.bdsAttributes.Next;
    end;
  end;

  function SelectMethodNamed(const AName: string): Boolean;
  begin
    Result := False;
    FData.bdsOperations.First;
    while not FData.bdsOperations.Eof do
    begin
      if FData.bdsOperations.FieldByName('Name').AsString = AName then
        Exit(True);
      FData.bdsOperations.Next;
    end;
  end;

begin
  Failures := 0;
  CreateGUID(Guid);
  FSelfTestFolder := IncludeTrailingPathDelimiter(GetTempDir) + 'BoldDraftLCL-selftest-' + Copy(GUIDToString(Guid), 2, 36);
  ForceDirectories(FSelfTestFolder);
  try
    Settle;
    Check('the model of the command line is open', ExtractFileName(FData.Document.FileName) = 'Invoicing.bld',
      FData.Document.FileName);
    Check('the window title', Caption = 'Invoicing.bld - ' + cModelEditorTitle, Caption);
    Check('the type names of the form on the command line', FData.TypeNamesName = 'MainForm.dfm', FData.TypeNamesName);
    Check('the status bar names them', Pos('type names: MainForm.dfm', sbStatus.SimpleText) > 0, sbStatus.SimpleText);
    Check('the class grid shows the class dataset', grdClasses.DataSource.DataSet = FData.bdsClasses, '');
    Check('the attribute grid shows the attribute dataset', grdAttributes.DataSource.DataSet = FData.bdsAttributes, '');
    ClassCount := FData.Document.UMLModel.Classes.Count;
    Check('a row per class', FData.bdsClasses.RecordCount = ClassCount, IntToStr(FData.bdsClasses.RecordCount));
    Check('the grids neither insert nor delete rows themselves',
      ([dgDisableInsert, dgDisableDelete] <= grdClasses.Options) and
      ([dgDisableInsert, dgDisableDelete] <= grdAttributes.Options), '');
    Check('the class and attribute grids are read-only, the dialogs edit',
      grdClasses.ReadOnly and grdAttributes.ReadOnly and not (dgEditing in grdClasses.Options) and
      not (dgEditing in grdAttributes.Options), '');

    // File > Settings: OK writes the favorite model and whether it is
    // opened at start to the settings file, Cancel writes nothing. The
    // self-test's settings file is in its temporary folder
    Check('File > Settings', mniSettings.Action = actSettings, mniSettings.Caption);
    FreeAndNil(FSettings);
    FSettings := TModelEditorSettings.Create(IncludeTrailingPathDelimiter(FSelfTestFolder) + 'BoldDraft.ini');
    FSelfTestName := FData.Document.FileName;
    FSelfTestDialogOK := False;
    actSettings.Execute;
    Check('Settings, then Cancel, writes nothing', not FileExists(FSettings.FileName), FSettings.FileName);
    FSelfTestDialogOK := True;
    actSettings.Execute;
    FSelfTestName := '';
    Settings := TModelEditorSettings.Create(FSettings.FileName);
    try
      Settings.Load;
      Check('Settings, then OK, writes the favorite model, opened at start',
        (Settings.FavoriteModel = FData.Document.FileName) and Settings.OpenFavoriteAtStart, Settings.FavoriteModel);
    finally
      Settings.Free;
    end;
    // The settings dialog shows the settings and gives them back; created,
    // not shown
    SettingsDialog := TfrmModelEditorSettings.Create(nil);
    try
      SettingsDialog.LoadSettings(FSettings, FData.Document.FileName);
      Check('the settings dialog shows the favorite model', SettingsDialog.edtFavorite.Text = FSettings.FavoriteModel,
        SettingsDialog.edtFavorite.Text);
      Check('and that it is opened at start', SettingsDialog.chkOpenAtStart.Checked, '');
      SettingsDialog.edtFavorite.Text := '';
      SettingsDialog.chkOpenAtStart.Checked := False;
      SettingsDialog.SaveSettings(FSettings);
      Check('the settings dialog gives them back', (FSettings.FavoriteModel = '') and
        not FSettings.OpenFavoriteAtStart, FSettings.FavoriteModel);
    finally
      SettingsDialog.Free;
    end;

    Check('select Customer in the class grid', SelectClassNamed('Customer'), '');
    Settle;
    Check('the attribute grid follows', FData.bdsAttributes.RecordCount = 10, IntToStr(FData.bdsAttributes.RecordCount));
    Check('the label of the attribute grid', lblAttributes.Caption = 'Attributes of Customer', lblAttributes.Caption);
    Check('Delete class is enabled for Customer', actDeleteClass.Enabled, '');

    Check('select the root class', SelectClassNamed('InvoicingRoot'), '');
    Settle;
    Check('Delete class is disabled for the root class', not actDeleteClass.Enabled, '');

    actAddClass.Execute;
    Settle;
    Check('Add class adds a row', FData.bdsClasses.RecordCount = ClassCount + 1, IntToStr(FData.bdsClasses.RecordCount));
    Check('the new class is selected', FData.bdsClasses.FieldByName('Name').AsString = 'NewClass',
      FData.bdsClasses.FieldByName('Name').AsString);
    Check('the title shows the change', Caption = 'Invoicing.bld* - ' + cModelEditorTitle, Caption);
    Check('Add attribute is enabled', actAddAttribute.Enabled, '');
    actAddAttribute.Execute;
    Settle;
    Check('Add attribute adds a row', FData.bdsAttributes.RecordCount = 1, IntToStr(FData.bdsAttributes.RecordCount));
    Check('Delete attribute is enabled', actDeleteAttribute.Enabled, '');
    // A delete asks first, naming what goes: No keeps it, Yes deletes it
    FSelfTestDialogOK := False;
    actDeleteAttribute.Execute;
    FSelfTestDialogOK := True;
    Settle;
    Check('Delete attribute asks first', FSelfTestQuestion = 'Delete the attribute NewAttribute of the class NewClass?',
      FSelfTestQuestion);
    Check('and No keeps the attribute', FData.bdsAttributes.RecordCount = 1, IntToStr(FData.bdsAttributes.RecordCount));
    actDeleteAttribute.Execute;
    Settle;
    Check('Delete attribute removes the row', FData.bdsAttributes.RecordCount = 0, IntToStr(FData.bdsAttributes.RecordCount));
    FSelfTestDialogOK := False;
    actDeleteClass.Execute;
    FSelfTestDialogOK := True;
    Settle;
    Check('Delete class asks first', FSelfTestQuestion = 'Delete the class NewClass?', FSelfTestQuestion);
    Check('and No keeps the class', FData.bdsClasses.RecordCount = ClassCount + 1, IntToStr(FData.bdsClasses.RecordCount));
    actDeleteClass.Execute;
    Settle;
    Check('Delete class removes the row', FData.bdsClasses.RecordCount = ClassCount, IntToStr(FData.bdsClasses.RecordCount));

    // Add opens the class dialog: Cancel adds nothing, OK adds the class
    // with the name the dialog gives
    FSelfTestDialogOK := False;
    actAddClass.Execute;
    Settle;
    Check('Add class, then Cancel, adds nothing', FData.bdsClasses.RecordCount = ClassCount, IntToStr(FData.bdsClasses.RecordCount));
    FSelfTestDialogOK := True;
    FSelfTestName := 'Reminder';
    FSelfTestSuperclass := 'Customer';
    actAddClass.Execute;
    FSelfTestName := '';
    FSelfTestSuperclass := '';
    Settle;
    Check('Add class, then OK, adds the class the dialog names', Assigned(FData.CurrentClass) and
      (FData.CurrentClass.name = 'Reminder'), FData.bdsClasses.FieldByName('Name').AsString);
    Check('under the superclass the dialog chose', FData.bdsClasses.FieldByName('Superclass').AsString = 'Customer',
      FData.bdsClasses.FieldByName('Superclass').AsString);
    FSelfTestName := 'Notice';
    actEditClass.Execute;
    FSelfTestName := '';
    Settle;
    Check('Edit class renames the class', FData.CurrentClass.name = 'Notice', FData.CurrentClass.name);
    Check('and the grid shows the new name', FData.bdsClasses.FieldByName('Name').AsString = 'Notice',
      FData.bdsClasses.FieldByName('Name').AsString);
    FSelfTestDialogOK := False;
    FSelfTestName := 'Ignored';
    actEditClass.Execute;
    FSelfTestDialogOK := True;
    FSelfTestName := '';
    Settle;
    Check('Edit class, then Cancel, keeps the name', FData.CurrentClass.name = 'Notice', FData.CurrentClass.name);
    actDeleteClass.Execute;
    Settle;

    // The two dialogs show the values and give them back; created, not shown
    Check('select Customer for its dialog', SelectClassNamed('Customer'), '');
    ClassDialog := TfrmModelEditorClass.Create(nil);
    SuperclassNames := TStringList.Create;
    try
      ClassValues := FData.ClassValues(FData.CurrentClass);
      FData.GetSuperclassNames(FData.CurrentClass, SuperclassNames);
      ClassDialog.LoadValues(ClassValues, SuperclassNames);
      Check('the class dialog shows the name', ClassDialog.edtName.Text = 'Customer', ClassDialog.edtName.Text);
      Check('and the superclass', ClassDialog.cbSuperclass.Text = ClassValues.Superclass, ClassDialog.cbSuperclass.Text);
      Check('the superclass box offers the other classes, not the class itself',
        ClassDialog.cbSuperclass.Enabled and (ClassDialog.cbSuperclass.Items.IndexOf('Invoice') >= 0) and
        (ClassDialog.cbSuperclass.Items.IndexOf('Customer') < 0), IntToStr(ClassDialog.cbSuperclass.Items.Count));
      Check('and persistent', ClassDialog.chkPersistent.Checked = ClassValues.Persistent, '');
      Check('OK is enabled for a class with a name', ClassDialog.btnOK.Enabled, '');
      ClassDialog.edtName.Text := '';
      Check('and disabled for one without', not ClassDialog.btnOK.Enabled, '');
      ClassDialog.edtName.Text := 'Client';
      ClassDialog.cbSuperclass.ItemIndex := ClassDialog.cbSuperclass.Items.IndexOf('Invoice');
      ClassDialog.chkAbstract.Checked := True;
      ClassDialog.SaveValues(ClassValues);
      Check('the class dialog gives the values back', (ClassValues.Name = 'Client') and ClassValues.Abstract and
        (ClassValues.Superclass = 'Invoice'), ClassValues.Name + ' ' + ClassValues.Superclass);
      Check('select the root class for its dialog', SelectClassNamed('InvoicingRoot'), '');
      FData.GetSuperclassNames(FData.CurrentClass, SuperclassNames);
      ClassDialog.LoadValues(FData.ClassValues(FData.CurrentClass), SuperclassNames);
      Check('the root class has no superclass to pick', not ClassDialog.cbSuperclass.Enabled and
        (ClassDialog.cbSuperclass.Text = '(none)'), ClassDialog.cbSuperclass.Text);
      Check('select Customer again', SelectClassNamed('Customer'), '');
    finally
      SuperclassNames.Free;
      ClassDialog.Free;
    end;
    FData.bdsAttributes.First;
    AttributeDialog := TfrmModelEditorAttribute.Create(nil);
    TypeNames := TStringList.Create;
    try
      FData.GetTypeNames(TypeNames);
      AttributeValues := FData.AttributeValues(FData.CurrentAttribute);
      AttributeDialog.LoadValues(FData.CurrentClass.name, AttributeValues, TypeNames);
      Check('the attribute dialog shows the name', AttributeDialog.edtName.Text = AttributeValues.Name,
        AttributeDialog.edtName.Text);
      Check('and the type', AttributeDialog.cbType.Text = AttributeValues.TypeName, AttributeDialog.cbType.Text);
      // A typed beginning is completed from the list, as FMX's TComboEdit does
      Check('the type box completes what is typed', AttributeDialog.cbType.AutoComplete, '');
      Check('the type box offers the type names', (AttributeDialog.cbType.Items.IndexOf('Integer') >= 0) and
        (AttributeDialog.cbType.Items.IndexOf('Coordinate') >= 0), IntToStr(AttributeDialog.cbType.Items.Count));
      AttributeDialog.cbType.Text := 'String';
      AttributeDialog.chkDerived.Checked := True;
      AttributeDialog.SaveValues(AttributeValues);
      Check('the attribute dialog gives the values back', (AttributeValues.TypeName = 'String') and
        AttributeValues.Derived, AttributeValues.TypeName);
    finally
      TypeNames.Free;
      AttributeDialog.Free;
    end;

    // Derivations: the derived attribute AsText of Address in its dialog,
    // and Bold's OCL editor in the class of the attribute
    Check('select Address', SelectClassNamed('Address'), '');
    Settle;
    Check('select its derived attribute AsText', SelectAttributeNamed('AsText'), '');
    AttributeDialog := TfrmModelEditorAttribute.Create(nil);
    TypeNames := TStringList.Create;
    try
      FData.GetTypeNames(TypeNames);
      AttributeDialog.OnEditOcl := EditOcl;
      AttributeValues := FData.AttributeValues(FData.CurrentAttribute);
      AttributeDialog.LoadValues('Address', AttributeValues, TypeNames);
      Check('the attribute dialog shows the derivation', (AttributeValues.DerivationOCL <> '') and
        (AttributeDialog.memDerivation.Text = AttributeValues.DerivationOCL), AttributeDialog.memDerivation.Text);
      Check('which a derived attribute can edit', AttributeDialog.memDerivation.Enabled and
        AttributeDialog.btnDerivation.Enabled, '');
      Check('no note on Delphi code for a derivation in OCL', not AttributeDialog.lblDerivedInCode.Visible, '');
      AttributeDialog.memDerivation.Text := '';
      AttributeDialog.ValuesChange(AttributeDialog.memDerivation);
      Check('an empty derivation is derived in Delphi code', AttributeDialog.lblDerivedInCode.Visible and
        (Pos('_AsText_DeriveAndSubscribe', AttributeDialog.lblDerivedInCode.Caption) > 0),
        AttributeDialog.lblDerivedInCode.Caption);
      FSelfTestOcl := 'city';
      FSelfTestOclClass := '';
      AttributeDialog.btnDerivation.Click;
      FSelfTestOcl := '';
      Check('the OCL editor is asked in the class of the attribute', FSelfTestOclClass = 'Address', FSelfTestOclClass);
      Check('and what it gives goes to the dialog', AttributeDialog.memDerivation.Text = 'city',
        AttributeDialog.memDerivation.Text);
      AttributeDialog.chkPersistent.Checked := True;
      Check('persistent is not derived', not AttributeDialog.chkDerived.Checked and
        not AttributeDialog.memDerivation.Enabled, '');
      AttributeDialog.chkDerived.Checked := True;
      Check('derived is not persistent', not AttributeDialog.chkPersistent.Checked, '');
      AttributeDialog.SaveValues(AttributeValues);
      Check('the dialog gives the derivation back', AttributeValues.Derived and not AttributeValues.Persistent and
        (AttributeValues.DerivationOCL = 'city'), AttributeValues.DerivationOCL);
    finally
      TypeNames.Free;
      AttributeDialog.Free;
    end;
    OclDialog := TBoldOclExpressionDialog.CreateDialog(nil, FData.OclContext('Address'), nil);
    try
      OclDialog.Expression := FData.AttributeValues(FData.CurrentAttribute).DerivationOCL;
      Check('the OCL editor checks the derivation in Address', OclDialog.LastCheck.Valid, OclDialog.StatusText);
      OclDialog.Expression := '';
      Found := False;
      for i := 0 to OclDialog.CompletionCount - 1 do
        if OclDialog.Completions[i].Name = 'street' then
          Found := True;
      Check('and offers the members of Address', Found, IntToStr(OclDialog.CompletionCount));
    finally
      OclDialog.Free;
    end;

    // The roles of the selected class: its associations, added and changed
    // in the association dialog
    Check('the role grid shows the role dataset', grdRoles.DataSource.DataSet = FData.bdsRoles, '');
    Check('the role grid is read-only', grdRoles.ReadOnly and not (dgEditing in grdRoles.Options) and
      (dgRowSelect in grdRoles.Options) and ([dgDisableInsert, dgDisableDelete] <= grdRoles.Options), '');
    Check('select Invoice for its roles', SelectClassNamed('Invoice'), '');
    Settle;
    RoleCount := FData.bdsRoles.RecordCount;
    Check('the role grid follows', RoleCount = 4, IntToStr(RoleCount));
    Check('the label of the role grid', lblRoles.Caption = 'Links of Invoice', lblRoles.Caption);

    // The members of the selected class on three tabs (#137)
    Check('three tabs', (pcMembers.PageCount = 3) and (tsAttributes.Caption = 'Attributes') and
      (tsLinks.Caption = 'Links') and (tsMethods.Caption = 'Methods'), IntToStr(pcMembers.PageCount));
    Check('each grid on its tab', IsOn(grdAttributes, tsAttributes) and IsOn(grdRoles, tsLinks) and
      IsOn(grdMethods, tsMethods), '');
    Check('the method grid shows the method dataset', grdMethods.DataSource.DataSet = FData.bdsOperations, '');
    Check('the method grid is read-only', grdMethods.ReadOnly and not (dgEditing in grdMethods.Options) and
      (dgRowSelect in grdMethods.Options), '');
    Check('the method grid follows', FData.bdsOperations.RecordCount = 5, IntToStr(FData.bdsOperations.RecordCount));
    Check('the label of the method grid', lblMethods.Caption = 'Methods of Invoice', lblMethods.Caption);
    Found := False;
    for i := 0 to grdMethods.Columns.Count - 1 do
      if grdMethods.Columns[i].Title.Caption = 'Return type' then
        Found := True;
    Check('its columns have titles to read', Found, IntToStr(grdMethods.Columns.Count) + ' columns');
    ShowTabFor(ekRole);
    Check('a finding about a role shows the Links tab', pcMembers.ActivePage = tsLinks, pcMembers.ActivePage.Caption);
    ShowTabFor(ekOperation);
    Check('one about a method the Methods tab', pcMembers.ActivePage = tsMethods, pcMembers.ActivePage.Caption);
    ShowTabFor(ekClass);
    Check('one about a class leaves the tab', pcMembers.ActivePage = tsMethods, pcMembers.ActivePage.Caption);
    ShowTabFor(ekAttribute);
    Check('one about an attribute the Attributes tab', pcMembers.ActivePage = tsAttributes,
      pcMembers.ActivePage.Caption);
    Check('Add association is enabled', actAddAssociation.Enabled, '');
    Check('Edit association is enabled for a role', actEditRole.Enabled, '');
    FSelfTestDialogOK := False;
    actAddAssociation.Execute;
    Settle;
    Check('Add association, then Cancel, adds nothing', FData.bdsRoles.RecordCount = RoleCount,
      IntToStr(FData.bdsRoles.RecordCount));
    FSelfTestDialogOK := True;
    FSelfTestName := 'Reminders';
    actAddAssociation.Execute;
    FSelfTestName := '';
    Settle;
    Check('Add association, then OK, adds the role the dialog names', Assigned(FData.CurrentRole) and
      (FData.CurrentRole.name = 'Reminders'), FData.bdsRoles.FieldByName('Role').AsString);
    Check('a row more', FData.bdsRoles.RecordCount = RoleCount + 1, IntToStr(FData.bdsRoles.RecordCount));
    Check('and the grid shows it', FData.bdsRoles.FieldByName('Role').AsString = 'Reminders',
      FData.bdsRoles.FieldByName('Role').AsString);
    FSelfTestName := 'Notices';
    actEditRole.Execute;
    FSelfTestName := '';
    Settle;
    Check('Edit association renames the role', Assigned(FData.CurrentRole) and (FData.CurrentRole.name = 'Notices'),
      FData.bdsRoles.FieldByName('Role').AsString);
    Check('and the grid shows the new name', FData.bdsRoles.FieldByName('Role').AsString = 'Notices',
      FData.bdsRoles.FieldByName('Role').AsString);
    FSelfTestDialogOK := False;
    actDeleteAssociation.Execute;
    FSelfTestDialogOK := True;
    Settle;
    Check('Delete association asks first', (Pos('Delete the association ', FSelfTestQuestion) = 1) and
      (Pos(' between Invoice and ', FSelfTestQuestion) > 0), FSelfTestQuestion);
    Check('and No keeps the association', FData.bdsRoles.RecordCount = RoleCount + 1,
      IntToStr(FData.bdsRoles.RecordCount));
    actDeleteAssociation.Execute;
    Settle;
    Check('Delete association removes the row', FData.bdsRoles.RecordCount = RoleCount,
      IntToStr(FData.bdsRoles.RecordCount));

    // The association dialog shows the values and gives them back; created,
    // not shown
    Check('select the role Lines', SelectRoleNamed('Lines'), '');
    AssociationDialog := TfrmModelEditorAssociation.Create(nil);
    ClassNames := TStringList.Create;
    try
      FData.GetClassNames(ClassNames);
      AssociationValues := FData.AssociationValues(FData.CurrentRole);
      AssociationDialog.OnEditOcl := EditOcl;
      AssociationDialog.LoadValues('Invoice', AssociationValues, ClassNames);
      Check('the multiplicity boxes complete what is typed', AssociationDialog.cbOtherMultiplicity.AutoComplete and
        AssociationDialog.cbOwnMultiplicity.AutoComplete, '');
      Check('the association dialog shows the association', AssociationDialog.edtName.Text = 'InvoiceLines',
        AssociationDialog.edtName.Text);
      Check('and the other class', AssociationDialog.cbOtherClass.Text = 'InvoiceLine',
        AssociationDialog.cbOtherClass.Text);
      Check('and both roles', (AssociationDialog.edtOtherRole.Text = 'Lines') and
        (AssociationDialog.edtOwnRole.Text = 'Invoice'),
        AssociationDialog.edtOtherRole.Text + ' ' + AssociationDialog.edtOwnRole.Text);
      Check('the boxes name the directions', (AssociationDialog.gbOther.Caption = 'From Invoice to InvoiceLine') and
        (AssociationDialog.gbOwn.Caption = 'From InvoiceLine to Invoice'), AssociationDialog.gbOther.Caption);
      Check('OK is enabled for an association with names', AssociationDialog.btnOK.Enabled, '');
      AssociationDialog.edtOtherRole.Text := '';
      Check('and disabled for a role without a name', not AssociationDialog.btnOK.Enabled, '');
      AssociationDialog.edtOtherRole.Text := 'Items';
      AssociationDialog.cbOtherAggregation.ItemIndex := Ord(akComposite);
      AssociationDialog.cbOtherClass.ItemIndex := AssociationDialog.cbOtherClass.Items.IndexOf('Payment');
      AssociationDialog.ValuesChange(AssociationDialog.cbOtherClass);
      Check('the boxes follow the other class', AssociationDialog.gbOwn.Caption = 'From Payment to Invoice',
        AssociationDialog.gbOwn.Caption);
      Check('a role of an association that is not derived has no derivation',
        not AssociationDialog.memOtherDerivation.Enabled and not AssociationDialog.btnOwnDerivation.Enabled, '');
      AssociationDialog.chkDerived.Checked := True;
      Check('a role of a derived one has', AssociationDialog.memOtherDerivation.Enabled and
        AssociationDialog.btnOwnDerivation.Enabled, '');
      FSelfTestOclClass := '';
      AssociationDialog.btnOwnDerivation.Click;
      Check('the role back is derived in the other class', FSelfTestOclClass = 'Payment', FSelfTestOclClass);
      FSelfTestOcl := 'Invoice.allInstances->first';
      AssociationDialog.btnOtherDerivation.Click;
      FSelfTestOcl := '';
      Check('the role to it in the class', FSelfTestOclClass = 'Invoice', FSelfTestOclClass);
      Check('the role with a derivation has no note on Delphi code',
        not AssociationDialog.lblOtherDerivedInCode.Visible, AssociationDialog.memOtherDerivation.Text);
      Check('the role without one is derived in Delphi code', AssociationDialog.lblOwnDerivedInCode.Visible and
        (Pos('_Invoice_DeriveAndSubscribe', AssociationDialog.lblOwnDerivedInCode.Caption) > 0),
        AssociationDialog.lblOwnDerivedInCode.Caption);
      AssociationDialog.SaveValues(AssociationValues);
      Check('the association dialog gives the values back', (AssociationValues.Other.RoleName = 'Items') and
        (AssociationValues.Other.Aggregation = akComposite) and (AssociationValues.OtherClass = 'Payment'),
        AssociationValues.Other.RoleName + ' ' + AssociationValues.OtherClass);
      Check('and the derivation', AssociationValues.Derived and
        (AssociationValues.Other.DerivationOCL = 'Invoice.allInstances->first'), AssociationValues.Other.DerivationOCL);
    finally
      ClassNames.Free;
      AssociationDialog.Free;
    end;

    // The methods of the selected class, added and changed in the method
    // dialog (#143)
    Check('select Invoice for its methods', SelectClassNamed('Invoice'), '');
    Settle;
    MethodCount := FData.bdsOperations.RecordCount;
    Check('the Methods tab has the method commands', IsOn(btnAddMethod, tsMethods) and IsOn(btnEditMethod, tsMethods) and
      IsOn(btnDeleteMethod, tsMethods), '');
    Check('and the Model menu', (mniAddMethod.Action = actAddMethod) and (mniEditMethod.Action = actEditMethod) and
      (mniDeleteMethod.Action = actDeleteMethod), '');
    Check('Add method is enabled', actAddMethod.Enabled, '');
    FSelfTestDialogOK := False;
    actAddMethod.Execute;
    Settle;
    Check('Add method, then Cancel, adds nothing', FData.bdsOperations.RecordCount = MethodCount,
      IntToStr(FData.bdsOperations.RecordCount));
    FSelfTestDialogOK := True;
    FSelfTestName := 'Remind';
    actAddMethod.Execute;
    FSelfTestName := '';
    Settle;
    Check('Add method, then OK, adds the method the dialog names', Assigned(FData.CurrentOperation) and
      (FData.CurrentOperation.name = 'Remind'), FData.bdsOperations.FieldByName('Name').AsString);
    Check('a row more', FData.bdsOperations.RecordCount = MethodCount + 1, IntToStr(FData.bdsOperations.RecordCount));
    Check('and the grid shows it', FData.bdsOperations.FieldByName('Name').AsString = 'Remind',
      FData.bdsOperations.FieldByName('Name').AsString);
    Check('Edit method is enabled', actEditMethod.Enabled, '');
    FSelfTestName := 'RemindAll';
    grdMethodsDblClick(grdMethods);
    FSelfTestName := '';
    Settle;
    Check('a double click edits the method', Assigned(FData.CurrentOperation) and
      (FData.CurrentOperation.name = 'RemindAll'), FData.bdsOperations.FieldByName('Name').AsString);
    Check('and the grid shows the new name', FData.bdsOperations.FieldByName('Name').AsString = 'RemindAll',
      FData.bdsOperations.FieldByName('Name').AsString);
    FSelfTestDialogOK := False;
    actDeleteMethod.Execute;
    FSelfTestDialogOK := True;
    Settle;
    Check('Delete method asks first', FSelfTestQuestion = 'Delete the method RemindAll of the class Invoice?',
      FSelfTestQuestion);
    Check('and No keeps the method', FData.bdsOperations.RecordCount = MethodCount + 1,
      IntToStr(FData.bdsOperations.RecordCount));
    actDeleteMethod.Execute;
    Settle;
    Check('Delete method removes the row', FData.bdsOperations.RecordCount = MethodCount,
      IntToStr(FData.bdsOperations.RecordCount));

    // The method dialog shows the values and gives them back; created, not
    // shown
    Check('select the method AddLine', SelectMethodNamed('AddLine'), '');
    MethodDialog := TfrmModelEditorMethod.Create(nil);
    TypeNames := TStringList.Create;
    Kinds := TStringList.Create;
    try
      FData.GetMethodTypeNames(TypeNames);
      FData.GetMethodKinds(Kinds);
      MethodValues := FData.MethodValues(FData.CurrentOperation);
      MethodDialog.LoadValues(MethodValues, TypeNames, Kinds);
      Check('the method dialog shows the name', MethodDialog.edtName.Text = 'AddLine', MethodDialog.edtName.Text);
      Check('its grid lists the parameters', (MethodDialog.grdParameters.RowCount = MethodDialog.grdParameters.FixedRows + 2) and
        (MethodDialog.grdParameters.Cells[1, 1] = 'AProduct') and (MethodDialog.grdParameters.Cells[2, 2] = 'Double'),
        IntToStr(MethodDialog.grdParameters.RowCount));
      Check('the fields under it show the first', (MethodDialog.ParameterIndex = 0) and
        (MethodDialog.edtParameterName.Text = 'AProduct') and (MethodDialog.cbParameterType.Text = 'TProduct') and
        (MethodDialog.cbKeyword.Text = '(none)'), MethodDialog.edtParameterName.Text + ' ' + MethodDialog.cbKeyword.Text);
      Check('the type boxes offer the classes and the Delphi types',
        (MethodDialog.cbParameterType.Items.IndexOf('TInvoice') >= 0) and
        (MethodDialog.cbReturnType.Items.IndexOf('Currency') >= 0), IntToStr(MethodDialog.cbParameterType.Items.Count));
      Check('and complete what is typed', MethodDialog.cbParameterType.AutoComplete and
        MethodDialog.cbReturnType.AutoComplete, '');
      Check('a function, with its return type', MethodDialog.chkFunction.Checked and MethodDialog.cbReturnType.Enabled and
        (MethodDialog.cbReturnType.Text = 'TInvoiceLine'), MethodDialog.cbReturnType.Text);
      Check('public, not a class method, Common', (MethodDialog.cbVisibility.Text = 'public') and
        not MethodDialog.chkClassMethod.Checked and (MethodDialog.cbKind.Text = 'Common'),
        MethodDialog.cbVisibility.Text + ' ' + MethodDialog.cbKind.Text);
      Check('OK is enabled, nothing lacks', MethodDialog.btnOK.Enabled and (MethodDialog.lblMissing.Caption = ''),
        MethodDialog.lblMissing.Caption);
      Check('the first parameter moves down, not up', not MethodDialog.btnUpParameter.Enabled and
        MethodDialog.btnDownParameter.Enabled, '');
      MethodDialog.grdParameters.Row := 2;
      MethodDialog.grdParametersSelection(MethodDialog.grdParameters, 0, 2);
      Check('selecting a row shows its parameter', (MethodDialog.ParameterIndex = 1) and
        (MethodDialog.edtParameterName.Text = 'AQuantity'), MethodDialog.edtParameterName.Text);
      MethodDialog.cbKeyword.ItemIndex := Ord(pkConst);
      MethodDialog.ParameterChange(MethodDialog.cbKeyword);
      Check('a keyword goes to the grid', MethodDialog.grdParameters.Cells[0, 2] = 'const',
        MethodDialog.grdParameters.Cells[0, 2]);
      MethodDialog.btnAddParameter.Click;
      Check('Add adds a parameter and selects it', (MethodDialog.grdParameters.RowCount = MethodDialog.grdParameters.FixedRows + 3) and
        (MethodDialog.ParameterIndex = 2) and (MethodDialog.edtParameterName.Text = 'NewParameter') and
        (MethodDialog.cbParameterType.Text = 'String'), MethodDialog.edtParameterName.Text);
      MethodDialog.edtParameterName.Text := '';
      MethodDialog.ParameterChange(MethodDialog.edtParameterName);
      Check('a parameter without a name disables OK, and the dialog says why', not MethodDialog.btnOK.Enabled and
        (MethodDialog.lblMissing.Caption = 'Parameter 3 of the method AddLine needs a name'), MethodDialog.lblMissing.Caption);
      MethodDialog.edtParameterName.Text := 'ANote';
      MethodDialog.ParameterChange(MethodDialog.edtParameterName);
      Check('with a name OK is enabled again', MethodDialog.btnOK.Enabled, MethodDialog.lblMissing.Caption);
      MethodDialog.btnUpParameter.Click;
      Check('Up moves it before AQuantity', (MethodDialog.ParameterIndex = 1) and
        (MethodDialog.grdParameters.Cells[1, 2] = 'ANote') and (MethodDialog.grdParameters.Cells[1, 3] = 'AQuantity'),
        MethodDialog.grdParameters.Cells[1, 2]);
      MethodDialog.btnDeleteParameter.Click;
      Check('Delete removes it', (MethodDialog.grdParameters.RowCount = MethodDialog.grdParameters.FixedRows + 2) and
        (MethodDialog.grdParameters.Cells[1, 2] = 'AQuantity'), IntToStr(MethodDialog.grdParameters.RowCount));
      MethodDialog.chkFunction.Checked := False;
      MethodDialog.ValuesChange(MethodDialog.chkFunction);
      Check('a procedure has no return type', not MethodDialog.cbReturnType.Enabled, '');
      MethodDialog.cbKind.ItemIndex := MethodDialog.cbKind.Items.IndexOf('Virtual');
      MethodDialog.SaveValues(MethodValues);
      Check('the method dialog gives the values back', (Length(MethodValues.Parameters) = 2) and
        (MethodValues.Parameters[1].Keyword = pkConst) and (MethodValues.Parameters[1].Name = 'AQuantity') and
        not MethodValues.IsFunction and (MethodValues.Kind = 'Virtual'),
        IntToStr(Length(MethodValues.Parameters)) + ' ' + MethodValues.Kind);
    finally
      Kinds.Free;
      TypeNames.Free;
      MethodDialog.Free;
    end;

    // Show inherited: the members of the superclasses too, with the class
    // each belongs to; an inherited member is edited in that class
    Check('Show inherited is off at first', not chkShowInherited.Checked and not FData.ShowInherited, '');
    Check('select Company', SelectClassNamed('Company'), '');
    Settle;
    Check('the attributes of Company', FData.bdsAttributes.RecordCount = 2, IntToStr(FData.bdsAttributes.RecordCount));
    Check('no Owner column without it', not ColumnShown(grdAttributes, 'Owner') and
      not ColumnShown(grdRoles, 'Owner') and not ColumnShown(grdMethods, 'Owner'), '');
    Check('the attribute grid shows Reverse derived', ColumnShown(grdAttributes, 'ReverseDerived'), '');
    chkShowInherited.Checked := True;
    Settle;
    Check('Show inherited adds those of Customer', FData.ShowInherited and (FData.bdsAttributes.RecordCount = 12),
      IntToStr(FData.bdsAttributes.RecordCount));
    Check('and its links and methods', (FData.bdsRoles.RecordCount = 4) and (FData.bdsOperations.RecordCount = 2),
      IntToStr(FData.bdsRoles.RecordCount) + ' ' + IntToStr(FData.bdsOperations.RecordCount));
    Check('the Owner column on the three tabs', ColumnShown(grdAttributes, 'Owner') and
      ColumnShown(grdRoles, 'Owner') and ColumnShown(grdMethods, 'Owner'), '');
    Check('select the inherited attribute Email', SelectAttributeNamed('Email'), '');
    Check('its owner', FData.bdsAttributes.FieldByName('Owner').AsString = 'Customer',
      FData.bdsAttributes.FieldByName('Owner').AsString);
    FSelfTestDialogClass := '';
    FSelfTestName := 'EmailAddress';
    actEditAttribute.Execute;
    FSelfTestName := '';
    Settle;
    Check('its dialog is for Customer', FSelfTestDialogClass = 'Customer', FSelfTestDialogClass);
    Check('Edit renames it in Customer', Assigned(FData.CurrentAttribute) and
      (FData.CurrentAttribute.name = 'EmailAddress') and (FData.OwnerName(FData.CurrentAttribute) = 'Customer'),
      FData.bdsAttributes.FieldByName('Name').AsString);
    FSelfTestName := 'Email';
    actEditAttribute.Execute;
    FSelfTestName := '';
    Check('select the inherited role Invoices', SelectRoleNamed('Invoices'), '');
    FSelfTestDialogClass := '';
    FSelfTestDialogOK := False;
    actEditRole.Execute;
    FSelfTestDialogOK := True;
    Check('its dialog is for Customer, which navigates it', FSelfTestDialogClass = 'Customer', FSelfTestDialogClass);
    Check('select the inherited method NewInvoice', SelectMethodNamed('NewInvoice'), '');
    FSelfTestDialogClass := '';
    FSelfTestDialogOK := False;
    actEditMethod.Execute;
    FSelfTestDialogOK := True;
    Check('its dialog is for Customer, which declares it', FSelfTestDialogClass = 'Customer', FSelfTestDialogClass);
    FSelfTestDialogOK := False;
    actAddAttribute.Execute;
    FSelfTestDialogOK := True;
    Check('a new attribute is for the selected class', FSelfTestDialogClass = 'Company', FSelfTestDialogClass);
    chkShowInherited.Checked := False;
    Settle;
    Check('off: Company''s own again', not FData.ShowInherited and (FData.bdsAttributes.RecordCount = 2),
      IntToStr(FData.bdsAttributes.RecordCount));
    Check('and no Owner column', not ColumnShown(grdAttributes, 'Owner'), '');

    actAddClass.Execute;
    actSaveAs.Execute;
    Settle;
    Check('Save as writes the model', FileExists(IncludeTrailingPathDelimiter(FSelfTestFolder) + 'Invoicing.bld'),
      FData.Document.FileName);
    Check('the title after saving', Caption = 'Invoicing.bld - ' + cModelEditorTitle, Caption);
    actGenerate.Execute;
    Settle;
    Check('Generate writes the unit', FileExists(IncludeTrailingPathDelimiter(FSelfTestFolder) + 'InvoicingClasses.pas'), '');
    Check('the status bar tells where', Pos(FSelfTestFolder, sbStatus.SimpleText) > 0, sbStatus.SimpleText);

    // The consistency check: a class renamed to the name of another is a
    // finding, and a double click on it selects the class
    Check('the findings grid shows the findings dataset', grdFindings.DataSource.DataSet = FData.bdsViolations, '');
    Check('the findings grid is read-only', grdFindings.ReadOnly and (dgRowSelect in grdFindings.Options), '');
    Check('no findings before the check', FData.bdsViolations.RecordCount = 0, IntToStr(FData.bdsViolations.RecordCount));
    Check('the label before the check', lblFindings.Caption = 'Consistency check', lblFindings.Caption);
    Check('select NewClass', SelectClassNamed('NewClass'), '');
    FSelfTestName := 'Customer';
    actEditClass.Execute;
    FSelfTestName := '';
    Check('select Invoice', SelectClassNamed('Invoice'), '');
    actValidate.Execute;
    Settle;
    Check('the check lists findings', FData.bdsViolations.RecordCount > 0, IntToStr(FData.bdsViolations.RecordCount));
    Check('the label sums them up', Pos(' errors', lblFindings.Caption) > 0, lblFindings.Caption);
    Check('a finding for the duplicate class name', SelectFindingWith('Duplicate class name'), '');
    Check('its severity', FData.bdsViolations.FieldByName('Severity').AsString = 'Error',
      FData.bdsViolations.FieldByName('Severity').AsString);
    grdFindingsDblClick(grdFindings);
    Settle;
    Check('a double click selects the class it is about',
      Assigned(FData.CurrentClass) and (TObject(FData.CurrentClass) = TObject(FData.CurrentViolation.ModelElement)),
      FData.bdsClasses.FieldByName('Name').AsString);

    // The report of an exception names the routine that raised it: Free
    // Pascal's own frames, with line information from -gl (#130)
    Report := '';
    try
      RaiseForTheSelfTest;
    except
      on E: Exception do
        Report := BoldExceptionReport(E);
    end;
    Check('the report of an exception names the routine that raised it',
      Pos('RAISEFORTHESELFTEST', UpperCase(Report)) > 0, Report);

    // An exception in the event loop goes to Bold's log with its call
    // stack, then to the program's own handler, here SelfTestException: the
    // hook of BoldExceptionLogLCL took that handler over when the event
    // loop started
    Memory := TBoldMemoryLogSink.Create;
    MemoryRef := Memory;
    BoldLogManager.RegisterSink(MemoryRef);
    FExceptionExpected := True;
    try
      try
        RaiseForTheSelfTest;
      except
        // What the LCL's event loop does with an exception
        Application.HandleException(Self);
      end;
    finally
      FExceptionExpected := False;
      BoldLogManager.UnregisterSink(MemoryRef);
    end;
    Check('an exception in the event loop goes to the log with its call stack',
      Pos('RAISEFORTHESELFTEST', UpperCase(Memory.Lines.Text)) > 0, Memory.Lines.Text);
    MemoryRef := nil;
    Check('and then to the program''s own handler', FExpectedExceptionSeen, BoolToStr(FExpectedExceptionSeen, True));

    // A model that cannot be opened at start, the command line's or the
    // favorite, goes to the exception handler with the file in its message,
    // and BoldDraft goes on with the model it had (at start none), so that
    // File > Settings can change the favorite
    BrokenModel := IncludeTrailingPathDelimiter(FSelfTestFolder) + 'Broken.bld';
    Lines := TStringList.Create;
    try
      Lines.Add('not a model');
      Lines.SaveToFile(BrokenModel);
    finally
      Lines.Free;
    end;
    ModelBefore := FData.Document.FileName;
    FStartModel := BrokenModel;
    FExceptionExpected := True;
    FExpectedExceptionSeen := False;
    FExpectedExceptionMessage := '';
    try
      try
        OpenStartModel(0);
      except
        // What the LCL's event loop does with an exception from a queued call
        Application.HandleException(Self);
      end;
    finally
      FExceptionExpected := False;
    end;
    Check('a model that cannot be opened at start goes to the exception handler', FExpectedExceptionSeen,
      BoolToStr(FExpectedExceptionSeen, True));
    Check('with the file in its message', Pos('Broken.bld', FExpectedExceptionMessage) > 0, FExpectedExceptionMessage);
    Check('and BoldDraft goes on with the model it had', (FData.Document.FileName = ModelBefore) and
      FData.bdsClasses.Active, FData.Document.FileName);
  finally
    Result := Failures;
    SelfTestTrace(Format('%d checks failed', [Failures]));
    DeleteFolder(FSelfTestFolder);
  end;
end;

end.
