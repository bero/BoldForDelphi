unit fModelEditorMain;

{ The FMX client of the standalone model editor (#128), the FireMonkey twin
  of ../LCL/fModelEditorMain.pas: the classes of a model in one grid, the
  attributes and the roles (associations) of the selected class side by side
  below it, and the findings of the consistency check at the bottom; a
  double click on a finding selects what it is about.

  What it shows and does is in the data module the two clients share
  (../Core/BoldModelEditorData.pas): the model document, the Bold handles,
  the commands, and the question about unsaved changes. The form adds what
  is FireMonkey's: the grids (a TBoldGridFMX on each list handle of the data
  module, with a column per OCL expression), an action per command with its
  menu item and button, and the dialogs. File > Settings edits the settings
  the clients share (../Core/BoldModelEditorSettings.pas, kept in
  BoldDraft.ini next to the program) in fModelEditorSettings: a favorite
  model, opened at start when it is to be and the command line names no
  model. The model to open at start is opened once the event loop runs
  (OpenStartModel), so that an error in it goes to the global exception
  handler with the window up and BoldDraft goes on without it. The grids get their handles in
  FormCreate, as the data module is made there. A click on a header sorts
  by the column, and the class grid has a filter row. The grids show and
  select: a selected row is the handle's current element, which is what the
  data module's commands act on;
  a class, an attribute, an association or a method is added and changed in
  its dialog (fModelEditorClass, fModelEditorAttribute,
  fModelEditorAssociation, fModelEditorMethod), opened by Add, Edit or a
  double click on a cell (OnCellDblClick), and deleted by its command.

  The project defines BOLD_NO_VCL, so Bold's control packs link no VCL
  unit. Nothing drains Bold's display queue by itself under FMX: AppIdle
  does it from FMX's idle loop. }

interface

uses
  System.SysUtils,
  System.Classes,
  System.Types,
  System.UITypes,
  System.Rtti,
  System.Actions,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.StdCtrls,
  FMX.Layouts,
  FMX.TabControl,
  FMX.Grid,
  FMX.Grid.Style,
  FMX.ScrollBox,
  FMX.Controls.Presentation,
  FMX.Menus,
  FMX.ActnList,
  FMX.Dialogs,
  BoldGridFMX,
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
    layToolbar: TLayout;
    btnOpen: TButton;
    layClasses: TLayout;
    layClassBar: TLayout;
    lblClasses: TLabel;
    btnAddClass: TButton;
    btnEditClass: TButton;
    btnDeleteClass: TButton;
    chkShowInherited: TCheckBox;
    grdClasses: TBoldGridFMX;
    colClassName: TBoldGridColumnFMX;
    colClassSuperclass: TBoldGridColumnFMX;
    colClassAbstract: TBoldGridColumnFMX;
    colClassPersistent: TBoldGridColumnFMX;
    splGrids: TSplitter;
    tcMembers: TTabControl;
    tiAttributes: TTabItem;
    layAttributes: TLayout;
    layAttributeBar: TLayout;
    lblAttributes: TLabel;
    btnAddAttribute: TButton;
    btnEditAttribute: TButton;
    btnDeleteAttribute: TButton;
    grdAttributes: TBoldGridFMX;
    colAttributeName: TBoldGridColumnFMX;
    colAttributeType: TBoldGridColumnFMX;
    colAttributePersistent: TBoldGridColumnFMX;
    colAttributeDerived: TBoldGridColumnFMX;
    colAttributeReverseDerived: TBoldGridColumnFMX;
    colAttributeOwner: TBoldGridColumnFMX;
    tiLinks: TTabItem;
    layRoles: TLayout;
    layRoleBar: TLayout;
    lblRoles: TLabel;
    btnAddAssociation: TButton;
    btnEditRole: TButton;
    btnDeleteAssociation: TButton;
    grdRoles: TBoldGridFMX;
    colRoleName: TBoldGridColumnFMX;
    colRoleClass: TBoldGridColumnFMX;
    colRoleMultiplicity: TBoldGridColumnFMX;
    colRoleNavigable: TBoldGridColumnFMX;
    colRoleAggregation: TBoldGridColumnFMX;
    colRoleAssociation: TBoldGridColumnFMX;
    colRoleDerived: TBoldGridColumnFMX;
    colRoleOwner: TBoldGridColumnFMX;
    tiMethods: TTabItem;
    layMethods: TLayout;
    layMethodBar: TLayout;
    lblMethods: TLabel;
    btnAddMethod: TButton;
    btnEditMethod: TButton;
    btnDeleteMethod: TButton;
    grdMethods: TBoldGridFMX;
    colMethodName: TBoldGridColumnFMX;
    colMethodParameters: TBoldGridColumnFMX;
    colMethodReturnType: TBoldGridColumnFMX;
    colMethodClassMethod: TBoldGridColumnFMX;
    colMethodKind: TBoldGridColumnFMX;
    colMethodOwner: TBoldGridColumnFMX;
    splFindings: TSplitter;
    layFindings: TLayout;
    layFindingBar: TLayout;
    btnValidate: TButton;
    lblFindings: TLabel;
    grdFindings: TBoldGridFMX;
    colFindingSeverity: TBoldGridColumnFMX;
    colFindingDescription: TBoldGridColumnFMX;
    colFindingElement: TBoldGridColumnFMX;
    layStatus: TLayout;
    lblStatus: TLabel;
    dlgOpen: TOpenDialog;
    dlgSave: TSaveDialog;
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
    procedure grdClassesCellDblClick(const Column: TColumn; const Row: Integer);
    procedure grdAttributesCellDblClick(const Column: TColumn; const Row: Integer);
    procedure actAddAssociationExecute(Sender: TObject);
    procedure actEditRoleExecute(Sender: TObject);
    procedure actDeleteAssociationExecute(Sender: TObject);
    procedure grdRolesCellDblClick(const Column: TColumn; const Row: Integer);
    procedure actAddMethodExecute(Sender: TObject);
    procedure actEditMethodExecute(Sender: TObject);
    procedure actDeleteMethodExecute(Sender: TObject);
    procedure grdMethodsCellDblClick(const Column: TColumn; const Row: Integer);
    procedure actValidateExecute(Sender: TObject);
    procedure grdFindingsCellDblClick(const Column: TColumn; const Row: Integer);
    procedure alActionsUpdate(Action: TBasicAction; var Handled: Boolean);
    procedure chkShowInheritedChange(Sender: TObject);
  private
    FData: TdmModelEditor;
    // BoldDraft.ini next to the program; the self-test's are its own
    FSettings: TModelEditorSettings;
    // The model FormCreate found to open at start, for OpenStartModel
    FStartModel: string;
    FSelfTest: Boolean;
    FSelfTestException: Boolean;
    // The self-test's own exception in the event loop (#130)
    FExceptionExpected: Boolean;
    FExpectedExceptionSeen: Boolean;
    FExpectedExceptionMessage: string;
    // Where the self-test saves and generates, instead of asking
    FSelfTestFolder: string;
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
    FStatus: string;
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
    { The Owner columns of the member grids are shown with Show inherited
      only; ShowState keeps them in step with the data module }
    procedure ShowOwnerColumns;
    { The dialogs' OnEditOcl: Bold's OCL editor in the class AClassName }
    function EditOcl(const AClassName: string; var AExpression: string): Boolean;
    function AskSave(const ADocumentName: string): TModelEditorSaveAnswer;
    { The data module's OnConfirmDelete: Yes or No to its question before a
      class, an attribute, an association or a method is deleted }
    function ConfirmDelete(const AQuestion: string): Boolean;
    function ChooseSaveFile(var AFileName: string): Boolean;
    procedure AppIdle(Sender: TObject; var Done: Boolean);
    { Opens FStartModel, queued by FormCreate (TThread.ForceQueue).
      CheckSynchronize gives an exception from a queued call to
      Application.HandleException (FMX sets System.Classes.
      ApplicationHandleException to it), on Windows and on FMXLinux, so the
      global handler logs it with its call stack and shows it, and BoldDraft
      goes on with no model }
    procedure OpenStartModel;
    procedure ShowState;
    { Shows the tab of what a finding is about: Attributes, Links or Methods }
    procedure ShowTabFor(AKind: TModelEditorElementKind);
    procedure Settle;
    procedure SelfTestException(Sender: TObject; E: Exception);
  public
    { Opens the model named on the command line, checks what the grids and
      the commands do, as the dpr's --selftest describes, and returns the
      number of failed checks, or 100 after an exception }
    function RunSelfTest: Integer;
  end;

var
  frmModelEditorMain: TfrmModelEditorMain;

{ True when the command line has --selftest, -selftest or /selftest }
function IsSelfTestRun: Boolean;

{ Starts BoldDraftFMX.selftest.txt next to the program; the self-test
  writes its steps there as it goes, so a run that stops shows where }
procedure StartSelfTestLog;
procedure SelfTestTrace(const S: string);

implementation

{$R *.fmx}

uses
  System.IOUtils,
  FMX.DialogService.Sync,
  BoldLogInterfaces,
  BoldLogSinks,
  BoldExceptionTrace,
  BoldExceptionLog,
  BoldUMLTypes,
  BoldGridCore,
  BoldOclExpressionDialogFMX,
  fModelEditorClass,
  fModelEditorAttribute,
  fModelEditorAssociation,
  fModelEditorMethod,
  ModelEditorAutoCompleteFMX,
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
  sGenerateInto = 'Generate the business classes into';
  sFavoriteMissing = 'The favorite model %s is not there';

var
  SelfTestLog: string = '';

function IsSelfTestRun: Boolean;
begin
  // FindCmdLineSwitch strips one switch character, so --selftest needs its own check
  Result := FindCmdLineSwitch('selftest', ['-', '/'], True) or FindCmdLineSwitch('-selftest', ['-'], True);
end;

procedure StartSelfTestLog;
begin
  SelfTestLog := ChangeFileExt(ParamStr(0), '.selftest.txt');
  TFile.WriteAllText(SelfTestLog, 'BoldDraftFMX self-test' + sLineBreak);
end;

procedure SelfTestTrace(const S: string);
begin
  if SelfTestLog <> '' then
    TFile.AppendAllText(SelfTestLog, S + sLineBreak);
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
  // Exceptions go to BoldDraftFMX.log next to the program with their call
  // stacks, then to the user: BoldExceptionLogFMX, named in the .dpr (#130)
  if FSelfTest then
  begin
    // No window to show an error in: the self-test log gets it, and the exit
    // code is 100. The exception log still logs it first, but not to its file
    Application.OnException := SelfTestException;
    BoldExceptionLogSink.Enabled := False;
  end;
  FData.OnAskSave := AskSave;
  FData.OnConfirmDelete := ConfirmDelete;
  FData.OnChooseSaveFile := ChooseSaveFile;
  // The grids show the list handles of the data module
  grdClasses.BoldHandle := FData.lhClasses;
  grdAttributes.BoldHandle := FData.lhAttributes;
  grdRoles.BoldHandle := FData.lhRoles;
  grdMethods.BoldHandle := FData.lhOperations;
  grdFindings.BoldHandle := FData.lhViolations;
  // The headings in bold, over the style's font
  lblClasses.StyledSettings := lblClasses.StyledSettings - [TStyledSetting.Style];
  lblClasses.TextSettings.Font.Style := [TFontStyle.fsBold];
  lblAttributes.StyledSettings := lblAttributes.StyledSettings - [TStyledSetting.Style];
  lblAttributes.TextSettings.Font.Style := [TFontStyle.fsBold];
  lblRoles.StyledSettings := lblRoles.StyledSettings - [TStyledSetting.Style];
  lblRoles.TextSettings.Font.Style := [TFontStyle.fsBold];
  lblMethods.StyledSettings := lblMethods.StyledSettings - [TStyledSetting.Style];
  lblMethods.TextSettings.Font.Style := [TFontStyle.fsBold];
  lblFindings.StyledSettings := lblFindings.StyledSettings - [TStyledSetting.Style];
  lblFindings.TextSettings.Font.Style := [TFontStyle.fsBold];
  dlgOpen.Filter := 'Bold models (*.bld)|*.bld|All files|*';
  dlgSave.Filter := dlgOpen.Filter;
  dlgTypeNames.Filter := sFormFilter;
  TypeNamesFile := TypeNamesFileFromCommandLine;
  if TypeNamesFile <> '' then
    FData.LoadTypeNames(TypeNamesFile);
  // The model of the command line, else the favorite model when it is to
  // be opened at start: opened once the event loop runs, not here. FMX has
  // no handler around FormCreate: an exception here ends the program
  FStartModel := FSettings.ModelAtStart(ModelFileFromCommandLine, MissingFavorite);
  if FStartModel <> '' then
    TThread.ForceQueue(nil, OpenStartModel);
  if MissingFavorite <> '' then
    FStatus := Format(sFavoriteMissing, [MissingFavorite]);
  Application.OnIdle := AppIdle;
  ShowState;
  SelfTestTrace('form created');
end;

procedure TfrmModelEditorMain.FormDestroy(Sender: TObject);
begin
  TThread.RemoveQueuedEvents(nil, OpenStartModel);
  Application.OnIdle := nil;
  // The grids let go of the handles before the data module frees them
  grdFindings.BoldHandle := nil;
  grdMethods.BoldHandle := nil;
  grdRoles.BoldHandle := nil;
  grdAttributes.BoldHandle := nil;
  grdClasses.BoldHandle := nil;
  FreeAndNil(FData);
  FreeAndNil(FSettings);
end;

procedure TfrmModelEditorMain.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := FSelfTest or FData.CloseModel;
end;

function TfrmModelEditorMain.AskSave(const ADocumentName: string): TModelEditorSaveAnswer;
begin
  case TDialogServiceSync.MessageDialog(Format(sSaveChanges, [ADocumentName]), TMsgDlgType.mtConfirmation,
    [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbNo, TMsgDlgBtn.mbCancel], TMsgDlgBtn.mbYes, 0) of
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
  Result := TDialogServiceSync.MessageDialog(AQuestion, TMsgDlgType.mtConfirmation,
    [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbNo], TMsgDlgBtn.mbYes, 0) = mrYes;
end;

function TfrmModelEditorMain.ChooseSaveFile(var AFileName: string): Boolean;
begin
  if FSelfTest then
  begin
    AFileName := TPath.Combine(FSelfTestFolder, ExtractFileName(AFileName));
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

procedure TfrmModelEditorMain.OpenStartModel;
begin
  FData.OpenAtStart(FStartModel);
end;

procedure TfrmModelEditorMain.AppIdle(Sender: TObject; var Done: Boolean);
begin
  // Brings the Bold-aware followers, TBoldDataSet's among them, up to date
  FData.Refresh;
  ShowState;
  Done := True;
end;

procedure TfrmModelEditorMain.ShowState;
var
  AClass: TUMLClass;
begin
  if not Assigned(FData) then
    Exit;
  Caption := FData.Title;
  AClass := FData.CurrentClass;
  if Assigned(AClass) then
  begin
    lblAttributes.Text := Format(sAttributesOf, [AClass.name]);
    lblRoles.Text := Format(sRolesOf, [AClass.name]);
    lblMethods.Text := Format(sMethodsOf, [AClass.name]);
  end
  else
  begin
    lblAttributes.Text := sAttributes;
    lblRoles.Text := sRoles;
    lblMethods.Text := sMethods;
  end;
  if FData.ValidationSummary <> '' then
    lblFindings.Text := FData.ValidationSummary
  else
    lblFindings.Text := sConsistencyCheck;
  ShowOwnerColumns;
  if FStatus <> '' then
    lblStatus.Text := FStatus
  else if FData.bdsClasses.Active then
    lblStatus.Text := FData.Document.FileName + '  ' + Format(sClassCount, [FData.bdsClasses.RecordCount]) +
      '  ' + Format(sTypeNamesFrom, [FData.TypeNamesName]);
end;

procedure TfrmModelEditorMain.ShowOwnerColumns;

  procedure ShowOwner(AColumn: TBoldGridColumnFMX);
  begin
    if AColumn.Visible <> FData.ShowInherited then
      AColumn.Visible := FData.ShowInherited;
  end;

begin
  ShowOwner(colAttributeOwner);
  ShowOwner(colRoleOwner);
  ShowOwner(colMethodOwner);
end;

procedure TfrmModelEditorMain.chkShowInheritedChange(Sender: TObject);
begin
  FData.ShowInherited := chkShowInherited.IsChecked;
  ShowOwnerColumns;
end;

procedure TfrmModelEditorMain.alActionsUpdate(Action: TBasicAction; var Handled: Boolean);
begin
  if not Assigned(FData) then
    Exit;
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
    Folder := FData.DefaultCodeFolder;
    if not SelectDirectory(sGenerateInto, '', Folder) then
      Exit;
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
  if EditClass(Format(sEditClass, [Values.Name]), FData.CurrentClass(), Values) then
    FData.ApplyClassValues(FData.CurrentClass, Values);
end;

procedure TfrmModelEditorMain.grdClassesCellDblClick(const Column: TColumn; const Row: Integer);
begin
  // The click before selected the row, and the grid moved the handle
  actEditClass.Execute;
end;

procedure TfrmModelEditorMain.actDeleteClassExecute(Sender: TObject);
begin
  FData.DeleteClass;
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
  Result := BoldEditOclExpressionFMX(AExpression, FData.OclContext(AClassName));
end;

procedure TfrmModelEditorMain.actAddAttributeExecute(Sender: TObject);
var
  Values: TModelEditorAttributeValues;
begin
  Values := FData.NewAttributeValues;
  if EditAttribute(Format(sAddAttribute, [FData.CurrentClass().name]), FData.CurrentClass().name, Values) then
    FData.AddAttribute(Values);
end;

procedure TfrmModelEditorMain.actEditAttributeExecute(Sender: TObject);
var
  Values: TModelEditorAttributeValues;
begin
  if not FData.CanEditAttribute then
    Exit;
  Values := FData.AttributeValues(FData.CurrentAttribute);
  if EditAttribute(Format(sEditAttribute, [Values.Name]), FData.OwnerName(FData.CurrentAttribute()), Values) then
    FData.ApplyAttributeValues(FData.CurrentAttribute, Values);
end;

procedure TfrmModelEditorMain.grdAttributesCellDblClick(const Column: TColumn; const Row: Integer);
begin
  actEditAttribute.Execute;
end;

procedure TfrmModelEditorMain.actAddAssociationExecute(Sender: TObject);
var
  Values: TModelEditorAssociationValues;
begin
  Values := FData.NewAssociationValues;
  if EditAssociation(Format(sAddAssociation, [FData.CurrentClass().name]), FData.CurrentClass().name, Values) then
    FData.AddAssociation(Values);
end;

procedure TfrmModelEditorMain.actEditRoleExecute(Sender: TObject);
var
  Values: TModelEditorAssociationValues;
begin
  if not FData.CanEditRole then
    Exit;
  Values := FData.AssociationValues(FData.CurrentRole());
  if EditAssociation(Format(sEditAssociation, [Values.Name]), FData.OwnerName(FData.CurrentRole()), Values) then
    FData.ApplyAssociationValues(FData.CurrentRole(), Values);
end;

procedure TfrmModelEditorMain.grdRolesCellDblClick(const Column: TColumn; const Row: Integer);
begin
  actEditRole.Execute;
end;

procedure TfrmModelEditorMain.actDeleteAssociationExecute(Sender: TObject);
begin
  FData.DeleteAssociation;
end;

procedure TfrmModelEditorMain.actDeleteAttributeExecute(Sender: TObject);
begin
  FData.DeleteAttribute;
end;

procedure TfrmModelEditorMain.actAddMethodExecute(Sender: TObject);
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.NewMethodValues;
  if EditMethod(Format(sAddMethod, [FData.CurrentClass().name]), FData.CurrentClass().name, Values) then
    FData.AddMethod(Values);
end;

procedure TfrmModelEditorMain.actEditMethodExecute(Sender: TObject);
var
  Values: TModelEditorMethodValues;
begin
  if not FData.CanEditMethod then
    Exit;
  Values := FData.MethodValues(FData.CurrentOperation());
  if EditMethod(Format(sEditMethod, [Values.Name]), FData.OwnerName(FData.CurrentOperation()), Values) then
    FData.ApplyMethodValues(FData.CurrentOperation(), Values);
end;

procedure TfrmModelEditorMain.grdMethodsCellDblClick(const Column: TColumn; const Row: Integer);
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

procedure TfrmModelEditorMain.grdFindingsCellDblClick(const Column: TColumn; const Row: Integer);
begin
  // An FMX grid publishes OnCellDblClick, not OnDblClick. The click before
  // selected the row, and the grid moved the handle
  if FData.SelectViolationElement then
    ShowTabFor(FData.ViolationElementKind);
end;

procedure TfrmModelEditorMain.ShowTabFor(AKind: TModelEditorElementKind);
begin
  case AKind of
    ekAttribute: tcMembers.ActiveTab := tiAttributes;
    ekRole: tcMembers.ActiveTab := tiLinks;
    ekOperation: tcMembers.ActiveTab := tiMethods;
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
  // No Halt: the dpr frees the form before Bold's units are finalized
  SelfTestTrace('EXCEPTION ' + BoldExceptionReport(E));
  FSelfTestException := True;
end;

{ Raises for the self-test's check of the call stack }
procedure RaiseForTheSelfTest;
begin
  raise Exception.Create('raised for the self-test');
end;

procedure TfrmModelEditorMain.Settle;
var
  Start: Cardinal;
  i: Integer;
begin
  Start := TThread.GetTickCount;
  repeat
    FData.Refresh;
    CheckSynchronize(10);
    Application.ProcessMessages;
  until TThread.GetTickCount - Start > 300;
  // FMX updates the actions of the forms that are shown; this one is not
  for i := 0 to alActions.ActionCount - 1 do
    alActions.Actions[i].Update;
  ShowState;
end;

function TfrmModelEditorMain.RunSelfTest: Integer;
var
  Log: TStringList;
  Failures: Integer;
  ClassCount: Integer;

  procedure Check(const AWhat: string; APassed: Boolean; const AActual: string);
  begin
    if APassed then
      Log.Add('  OK    ' + AWhat + ' = ' + AActual)
    else
    begin
      Log.Add('  FAIL  ' + AWhat + ' = ' + AActual);
      Inc(Failures);
    end;
  end;

  { The index of a grid's column by its header, -1 when there is none }
  { AControl is on ATab: a tab item holds its controls in its Content, a
    child of the item }
  function IsOn(AControl: TFmxObject; ATab: TTabItem): Boolean;
  var
    Parent: TFmxObject;
  begin
    Parent := AControl.Parent;
    while (Parent <> nil) and (Parent <> ATab) do
      Parent := Parent.Parent;
    Result := Parent = ATab;
  end;

  function ColumnIndex(AGrid: TBoldGridFMX; const AHeader: string): Integer;
  var
    Col: Integer;
  begin
    for Col := 0 to AGrid.ColumnCount - 1 do
      if AGrid.Columns[Col].Header = AHeader then
        Exit(Col);
    Result := -1;
  end;

  { The column AHeader of a grid is there and visible }
  function ColumnShown(AGrid: TBoldGridFMX; const AHeader: string): Boolean;
  var
    Col: Integer;
  begin
    Col := ColumnIndex(AGrid, AHeader);
    Result := (Col >= 0) and AGrid.Columns[Col].Visible;
  end;

  { The text of a cell as the grid shows it: the grid's column ACol holds its
    column of the core }
  function CellText(AGrid: TBoldGridFMX; ACol, ARow: Integer): string;
  begin
    Result := AGrid.Core.CellText((AGrid.Columns[ACol] as TBoldGridColumnFMX).CoreColumn.Index, ARow);
  end;

  { The row of a grid whose Name column shows AName, -1 when there is none }
  function RowNamed(AGrid: TBoldGridFMX; const AName: string): Integer;
  var
    Col, Row: Integer;
  begin
    Col := ColumnIndex(AGrid, 'Name');
    if Col >= 0 then
      for Row := 0 to AGrid.RowCount - 1 do
        if CellText(AGrid, Col, Row) = AName then
          Exit(Row);
    Result := -1;
  end;

  { The row of a grid whose column AHeader has AText, -1 when there is none }
  function RowWith(AGrid: TBoldGridFMX; const AHeader, AText: string): Integer;
  var
    Col, Row: Integer;
  begin
    Col := ColumnIndex(AGrid, AHeader);
    if Col >= 0 then
      for Row := 0 to AGrid.RowCount - 1 do
        if Pos(AText, CellText(AGrid, Col, Row)) > 0 then
          Exit(Row);
    Result := -1;
  end;

  { The text of a column in the selected row of a grid }
  function SelectedCell(AGrid: TBoldGridFMX; const AHeader: string): string;
  var
    Col: Integer;
  begin
    Col := ColumnIndex(AGrid, AHeader);
    if (Col >= 0) and (AGrid.Row >= 0) then
      Result := CellText(AGrid, Col, AGrid.Row)
    else
      Result := '(no cell)';
  end;

var
  Guid: TGUID;
  Row: Integer;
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
  OclDialog: TBoldOclExpressionDialogFMX;
  SettingsDialog: TfrmModelEditorSettings;
  Settings: TModelEditorSettings;
  BrokenModel, ModelBefore: string;
  Found: Boolean;
  i: Integer;
begin
  Log := TStringList.Create;
  Failures := 0;
  CreateGUID(Guid);
  FSelfTestFolder := TPath.Combine(TPath.GetTempPath, 'BoldDraftFMX-selftest-' + Copy(GUIDToString(Guid), 2, 36));
  TDirectory.CreateDirectory(FSelfTestFolder);
  try
    try
      Settle;
      SelfTestTrace('settled');
      Check('the model of the command line is open', ExtractFileName(FData.Document.FileName) = 'Invoicing.bld',
        FData.Document.FileName);
      Check('the window title', Caption = 'Invoicing.bld - ' + cModelEditorTitle, Caption);
      Check('the type names of the form on the command line', FData.TypeNamesName = 'MainForm.dfm', FData.TypeNamesName);
      Check('the status names them', Pos('type names: MainForm.dfm', lblStatus.Text) > 0, lblStatus.Text);
      ClassCount := FData.Document.UMLModel.Classes.Count;
      Check('the class grid has a row per class', grdClasses.RowCount = ClassCount,
        Format('%d rows, %d classes', [grdClasses.RowCount, ClassCount]));
      Check('the class grid has the columns of the dataset', (ColumnIndex(grdClasses, 'Name') >= 0) and
        (ColumnIndex(grdClasses, 'Superclass') >= 0) and (ColumnIndex(grdClasses, 'Abstract') >= 0) and
        (ColumnIndex(grdClasses, 'Persistent') >= 0), IntToStr(grdClasses.ColumnCount) + ' columns');
      Check('the class and attribute grids are read-only, the dialogs edit',
        grdClasses.ReadOnly and grdAttributes.ReadOnly and not (TGridOption.Editing in grdClasses.Options) and
        not (TGridOption.Editing in grdAttributes.Options), '');
      Check('the grids are Bold grids on the handles of the data module',
        (grdClasses.BoldHandle = FData.lhClasses) and (grdAttributes.BoldHandle = FData.lhAttributes) and
        (grdRoles.BoldHandle = FData.lhRoles) and (grdMethods.BoldHandle = FData.lhOperations) and
        (grdFindings.BoldHandle = FData.lhViolations), '');
      Check('a click on a header sorts every grid', (TGridOption.HeaderClick in grdClasses.Options) and
        (TGridOption.HeaderClick in grdAttributes.Options) and (TGridOption.HeaderClick in grdRoles.Options) and
        (TGridOption.HeaderClick in grdMethods.Options) and (TGridOption.HeaderClick in grdFindings.Options), '');
      Check('only the class grid has the filter row', grdClasses.FilterRow and not grdAttributes.FilterRow and
        not grdRoles.FilterRow and not grdMethods.FilterRow and not grdFindings.FilterRow, '');

      // File > Settings: OK writes the favorite model and whether it is
      // opened at start to the settings file, Cancel writes nothing. The
      // self-test's settings file is in its temporary folder
      Check('File > Settings', mniSettings.Action = actSettings, mniSettings.Text);
      FreeAndNil(FSettings);
      FSettings := TModelEditorSettings.Create(TPath.Combine(FSelfTestFolder, 'BoldDraft.ini'));
      FSelfTestName := FData.Document.FileName;
      FSelfTestDialogOK := False;
      actSettings.Execute;
      Check('Settings, then Cancel, writes nothing', not TFile.Exists(FSettings.FileName), FSettings.FileName);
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
        Check('and that it is opened at start', SettingsDialog.chkOpenAtStart.IsChecked, '');
        SettingsDialog.edtFavorite.Text := '';
        SettingsDialog.chkOpenAtStart.IsChecked := False;
        SettingsDialog.SaveSettings(FSettings);
        Check('the settings dialog gives them back', (FSettings.FavoriteModel = '') and
          not FSettings.OpenFavoriteAtStart, FSettings.FavoriteModel);
      finally
        SettingsDialog.Free;
      end;

      // A class selected in the grid as a click selects it: SelectRow moves
      // the handle, whose current element the data module acts on
      Row := RowNamed(grdClasses, 'Customer');
      Check('Customer is in the class grid', Row >= 0, IntToStr(Row));
      grdClasses.SelectRow(Row);
      Settle;
      Check('selecting a row of the class grid selects the class', (FData.CurrentClass <> nil) and
        (FData.CurrentClass.name = 'Customer'), SelectedCell(grdClasses, 'Name'));
      Check('the attribute grid follows', grdAttributes.RowCount = 10, IntToStr(grdAttributes.RowCount));
      Check('the attribute grid shows the attributes of Customer', RowNamed(grdAttributes, 'PaymentTermDays') >= 0,
        IntToStr(RowNamed(grdAttributes, 'PaymentTermDays')));
      Check('the label of the attribute grid', lblAttributes.Text = 'Attributes of Customer', lblAttributes.Text);
      Check('Delete class is enabled for Customer', actDeleteClass.Enabled, '');
      Check('a boolean column shows True or False', (SelectedCell(grdClasses, 'Persistent') = 'True') or
        (SelectedCell(grdClasses, 'Persistent') = 'False'), SelectedCell(grdClasses, 'Persistent'));

      // Sorted by a column, the selected class stays selected
      grdClasses.SortBy(colClassName, bsdDescending);
      Settle;
      Check('sorted by name, descending', (grdClasses.RowCount > 1) and
        (CompareText(CellText(grdClasses, 0, 0), CellText(grdClasses, 0, 1)) > 0),
        CellText(grdClasses, 0, 0) + ', ' + CellText(grdClasses, 0, 1));
      Check('the sorted grid keeps the selected class', (SelectedCell(grdClasses, 'Name') = 'Customer') and
        (FData.CurrentClass <> nil) and (FData.CurrentClass.name = 'Customer'), SelectedCell(grdClasses, 'Name'));
      grdClasses.SortBy(colClassName, bsdNone);
      Settle;

      // A filter that hides the selected class: what is selected is still the
      // class the grid shows as selected, or none
      colClassName.FilterText := 'Invoice';
      Settle;
      Check('the filter row filters the classes', (grdClasses.RowCount > 0) and (grdClasses.RowCount < ClassCount) and
        (RowNamed(grdClasses, 'Customer') < 0), IntToStr(grdClasses.RowCount) + ' rows');
      if FData.CurrentClass = nil then
        Check('with the selected class filtered away, nothing is selected', not actEditClass.Enabled,
          SelectedCell(grdClasses, 'Name'))
      else
        Check('with the selected class filtered away, the selected row is the class', (grdClasses.Row >= 0) and
          (SelectedCell(grdClasses, 'Name') = FData.CurrentClass.name),
          SelectedCell(grdClasses, 'Name') + ' / ' + FData.CurrentClass.name);
      colClassName.FilterText := '';
      Settle;
      Check('without the filter every class is shown again', grdClasses.RowCount = ClassCount,
        IntToStr(grdClasses.RowCount));

      grdClasses.SelectRow(RowNamed(grdClasses, 'InvoicingRoot'));
      Settle;
      Check('Delete class is disabled for the root class', not actDeleteClass.Enabled,
        SelectedCell(grdClasses, 'Name'));

      actAddClass.Execute;
      Settle;
      Check('Add class adds a row', grdClasses.RowCount = ClassCount + 1, IntToStr(grdClasses.RowCount));
      Check('the new class is the selected row', SelectedCell(grdClasses, 'Name') = 'NewClass',
        SelectedCell(grdClasses, 'Name'));
      Check('with the root class as its superclass', SelectedCell(grdClasses, 'Superclass') = 'InvoicingRoot',
        SelectedCell(grdClasses, 'Superclass'));
      Check('the title shows the change', Caption = 'Invoicing.bld* - ' + cModelEditorTitle, Caption);

      // A new name as the class dialog gives it
      FSelfTestName := 'Reminder';
      actEditClass.Execute;
      FSelfTestName := '';
      Settle;
      Check('Edit class renames the class, and the grid shows it', RowNamed(grdClasses, 'Reminder') >= 0,
        IntToStr(RowNamed(grdClasses, 'Reminder')));
      FSelfTestDialogOK := False;
      FSelfTestName := 'Ignored';
      actEditClass.Execute;
      FSelfTestDialogOK := True;
      FSelfTestName := '';
      Settle;
      Check('Edit class, then Cancel, keeps the name', FData.CurrentClass().name = 'Reminder', FData.CurrentClass().name);

      Check('Add attribute is enabled', actAddAttribute.Enabled, '');
      actAddAttribute.Execute;
      Settle;
      Check('Add attribute adds a row', grdAttributes.RowCount = 1, IntToStr(grdAttributes.RowCount));
      Check('the new attribute has the type String', SelectedCell(grdAttributes, 'Type') = 'String',
        SelectedCell(grdAttributes, 'Type'));
      Check('Delete attribute is enabled', actDeleteAttribute.Enabled, '');
      // A delete asks first, naming what goes: No keeps it, Yes deletes it
      FSelfTestDialogOK := False;
      actDeleteAttribute.Execute;
      FSelfTestDialogOK := True;
      Settle;
      Check('Delete attribute asks first', FSelfTestQuestion = 'Delete the attribute NewAttribute of the class Reminder?',
        FSelfTestQuestion);
      Check('and No keeps the attribute', grdAttributes.RowCount = 1, IntToStr(grdAttributes.RowCount));
      actDeleteAttribute.Execute;
      Settle;
      Check('Delete attribute removes the row', grdAttributes.RowCount = 0, IntToStr(grdAttributes.RowCount));
      FSelfTestDialogOK := False;
      actDeleteClass.Execute;
      FSelfTestDialogOK := True;
      Settle;
      Check('Delete class asks first', FSelfTestQuestion = 'Delete the class Reminder?', FSelfTestQuestion);
      Check('and No keeps the class', grdClasses.RowCount = ClassCount + 1, IntToStr(grdClasses.RowCount));
      actDeleteClass.Execute;
      Settle;
      Check('Delete class removes the row', grdClasses.RowCount = ClassCount, IntToStr(grdClasses.RowCount));

      // Add opens the class dialog: Cancel adds nothing
      FSelfTestDialogOK := False;
      actAddClass.Execute;
      FSelfTestDialogOK := True;
      Settle;
      Check('Add class, then Cancel, adds nothing', grdClasses.RowCount = ClassCount, IntToStr(grdClasses.RowCount));
      FSelfTestName := 'Subtype';
      FSelfTestSuperclass := 'Customer';
      actAddClass.Execute;
      FSelfTestName := '';
      FSelfTestSuperclass := '';
      Settle;
      Check('Add class, then OK, adds the class under the superclass the dialog chose',
        (SelectedCell(grdClasses, 'Name') = 'Subtype') and (SelectedCell(grdClasses, 'Superclass') = 'Customer'),
        SelectedCell(grdClasses, 'Name') + ' ' + SelectedCell(grdClasses, 'Superclass'));
      actDeleteClass.Execute;
      Settle;

      // The two dialogs show the values and give them back; created, not
      // shown. A text set in code does not fire OnChangeTracking, so the
      // check of the OK button calls the handler, as typing does
      grdClasses.SelectRow(RowNamed(grdClasses, 'Customer'));
      Settle;
      ClassDialog := TfrmModelEditorClass.Create(nil);
      SuperclassNames := TStringList.Create;
      try
        ClassValues := FData.ClassValues(FData.CurrentClass());
        FData.GetSuperclassNames(FData.CurrentClass(), SuperclassNames);
        ClassDialog.LoadValues(ClassValues, SuperclassNames);
        Check('the class dialog shows the name', ClassDialog.edtName.Text = 'Customer', ClassDialog.edtName.Text);
        Check('and the superclass', ClassDialog.SelectedSuperclassText = ClassValues.Superclass,
          ClassDialog.SelectedSuperclassText);
        Check('the superclass box offers the other classes, not the class itself',
          ClassDialog.cbSuperclass.Enabled and (ClassDialog.cbSuperclass.Items.IndexOf('Invoice') >= 0) and
          (ClassDialog.cbSuperclass.Items.IndexOf('Customer') < 0), IntToStr(ClassDialog.cbSuperclass.Items.Count));
        Check('and persistent', ClassDialog.chkPersistent.IsChecked = ClassValues.Persistent, '');
        Check('OK is enabled for a class with a name', ClassDialog.btnOK.Enabled, '');
        ClassDialog.edtName.Text := '';
        ClassDialog.edtNameChange(ClassDialog.edtName);
        Check('and disabled for one without', not ClassDialog.btnOK.Enabled, '');
        ClassDialog.edtName.Text := 'Client';
        ClassDialog.cbSuperclass.ItemIndex := ClassDialog.cbSuperclass.Items.IndexOf('Invoice');
        ClassDialog.chkAbstract.IsChecked := True;
        ClassDialog.SaveValues(ClassValues);
        Check('the class dialog gives the values back', (ClassValues.Name = 'Client') and ClassValues.Abstract and
          (ClassValues.Superclass = 'Invoice'), ClassValues.Name + ' ' + ClassValues.Superclass);
        grdClasses.SelectRow(RowNamed(grdClasses, 'InvoicingRoot'));
        Settle;
        FData.GetSuperclassNames(FData.CurrentClass(), SuperclassNames);
        ClassDialog.LoadValues(FData.ClassValues(FData.CurrentClass()), SuperclassNames);
        Check('the root class has no superclass to pick', not ClassDialog.cbSuperclass.Enabled and
          (ClassDialog.SelectedSuperclassText = '(none)'), ClassDialog.SelectedSuperclassText);
        grdClasses.SelectRow(RowNamed(grdClasses, 'Customer'));
        Settle;
      finally
        SuperclassNames.Free;
        ClassDialog.Free;
      end;
      AttributeDialog := TfrmModelEditorAttribute.Create(nil);
      TypeNames := TStringList.Create;
      try
        FData.bdsAttributes.First;
        FData.GetTypeNames(TypeNames);
        AttributeValues := FData.AttributeValues(FData.CurrentAttribute());
        AttributeDialog.LoadValues(FData.CurrentClass().name, AttributeValues, TypeNames);
        Check('the attribute dialog shows the name', AttributeDialog.edtName.Text = AttributeValues.Name,
          AttributeDialog.edtName.Text);
        Check('and the type', AttributeDialog.cbType.Text = AttributeValues.TypeName, AttributeDialog.cbType.Text);
        // A typed beginning is completed ignoring case, as LCL's AutoComplete does
        Check('the type box completes what is typed', Assigned(AttributeDialog.cbType.OnTyping), '');
        Check('the type box offers the type names', (AttributeDialog.cbType.Items.IndexOf('Integer') >= 0) and
          (AttributeDialog.cbType.Items.IndexOf('Coordinate') >= 0), IntToStr(AttributeDialog.cbType.Items.Count));
        AttributeDialog.cbType.Text := 'String';
        AttributeDialog.chkDerived.IsChecked := True;
        AttributeDialog.SaveValues(AttributeValues);
        Check('the attribute dialog gives the values back', (AttributeValues.TypeName = 'String') and
          AttributeValues.Derived, AttributeValues.TypeName);
      finally
        TypeNames.Free;
        AttributeDialog.Free;
      end;

      // Derivations: the derived attribute AsText of Address in its dialog,
      // and Bold's OCL editor in the class of the attribute
      grdClasses.SelectRow(RowNamed(grdClasses, 'Address'));
      Settle;
      grdAttributes.SelectRow(RowWith(grdAttributes, 'Name', 'AsText'));
      Settle;
      Check('select the derived attribute AsText of Address', (FData.CurrentAttribute() <> nil) and
        (FData.CurrentAttribute().name = 'AsText'), SelectedCell(grdAttributes, 'Name'));
      AttributeDialog := TfrmModelEditorAttribute.Create(nil);
      TypeNames := TStringList.Create;
      try
        FData.GetTypeNames(TypeNames);
        AttributeDialog.OnEditOcl := EditOcl;
        AttributeValues := FData.AttributeValues(FData.CurrentAttribute());
        AttributeDialog.LoadValues('Address', AttributeValues, TypeNames);
        Check('the attribute dialog shows the derivation', (AttributeValues.DerivationOCL <> '') and
          (AttributeDialog.memDerivation.Text = AttributeValues.DerivationOCL), AttributeDialog.memDerivation.Text);
        Check('which a derived attribute can edit', AttributeDialog.memDerivation.Enabled and
          AttributeDialog.btnDerivation.Enabled, '');
        Check('no note on Delphi code for a derivation in OCL', not AttributeDialog.lblDerivedInCode.Visible, '');
        AttributeDialog.memDerivation.Text := '';
        AttributeDialog.ValuesChange(AttributeDialog.memDerivation);
        Check('an empty derivation is derived in Delphi code', AttributeDialog.lblDerivedInCode.Visible and
          (Pos('_AsText_DeriveAndSubscribe', AttributeDialog.lblDerivedInCode.Text) > 0),
          AttributeDialog.lblDerivedInCode.Text);
        FSelfTestOcl := 'city';
        FSelfTestOclClass := '';
        AttributeDialog.btnDerivationClick(AttributeDialog.btnDerivation);
        FSelfTestOcl := '';
        Check('the OCL editor is asked in the class of the attribute', FSelfTestOclClass = 'Address', FSelfTestOclClass);
        Check('and what it gives goes to the dialog', AttributeDialog.memDerivation.Text = 'city',
          AttributeDialog.memDerivation.Text);
        AttributeDialog.chkPersistent.IsChecked := True;
        Check('persistent is not derived', not AttributeDialog.chkDerived.IsChecked and
          not AttributeDialog.memDerivation.Enabled, '');
        AttributeDialog.chkDerived.IsChecked := True;
        Check('derived is not persistent', not AttributeDialog.chkPersistent.IsChecked, '');
        AttributeDialog.SaveValues(AttributeValues);
        Check('the dialog gives the derivation back', AttributeValues.Derived and not AttributeValues.Persistent and
          (AttributeValues.DerivationOCL = 'city'), AttributeValues.DerivationOCL);
      finally
        TypeNames.Free;
        AttributeDialog.Free;
      end;
      OclDialog := TBoldOclExpressionDialogFMX.CreateDialog(nil, FData.OclContext('Address'), nil);
      try
        OclDialog.Expression := FData.AttributeValues(FData.CurrentAttribute()).DerivationOCL;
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
      Check('the role grid is read-only', grdRoles.ReadOnly and not (TGridOption.Editing in grdRoles.Options) and
        (TGridOption.RowSelect in grdRoles.Options), '');
      Check('the role grid has the columns', (ColumnIndex(grdRoles, 'Role') >= 0) and
        (ColumnIndex(grdRoles, 'Class') >= 0) and (ColumnIndex(grdRoles, 'Association') >= 0),
        IntToStr(grdRoles.ColumnCount) + ' columns');
      grdClasses.SelectRow(RowNamed(grdClasses, 'Invoice'));
      Settle;
      RoleCount := grdRoles.RowCount;
      Check('the role grid follows', RoleCount = 4, IntToStr(RoleCount));
      Check('the role grid shows the roles of Invoice', RowWith(grdRoles, 'Role', 'Lines') >= 0,
        IntToStr(RowWith(grdRoles, 'Role', 'Lines')));
      Check('the label of the role grid', lblRoles.Text = 'Links of Invoice', lblRoles.Text);

      // The members of the selected class on three tabs (#137)
      Check('three tabs', (tcMembers.TabCount = 3) and (tiAttributes.Text = 'Attributes') and
        (tiLinks.Text = 'Links') and (tiMethods.Text = 'Methods'), IntToStr(tcMembers.TabCount));
      Check('each grid on its tab', IsOn(grdAttributes, tiAttributes) and IsOn(grdRoles, tiLinks) and
        IsOn(grdMethods, tiMethods), '');
      Check('the method grid is read-only', grdMethods.ReadOnly and not (TGridOption.Editing in grdMethods.Options) and
        (TGridOption.RowSelect in grdMethods.Options), '');
      Check('the method grid has the columns', (ColumnIndex(grdMethods, 'Name') >= 0) and
        (ColumnIndex(grdMethods, 'Parameters') >= 0) and (ColumnIndex(grdMethods, 'Return type') >= 0),
        IntToStr(grdMethods.ColumnCount) + ' columns');
      Check('the method grid follows', grdMethods.RowCount = 5, IntToStr(grdMethods.RowCount));
      Check('the method grid shows the parameters', RowWith(grdMethods, 'Parameters',
        'AProduct: TProduct; AQuantity: Double') >= 0, IntToStr(grdMethods.RowCount));
      Check('the label of the method grid', lblMethods.Text = 'Methods of Invoice', lblMethods.Text);
      ShowTabFor(ekRole);
      Check('a finding about a role shows the Links tab', tcMembers.ActiveTab = tiLinks, tcMembers.ActiveTab.Text);
      ShowTabFor(ekOperation);
      Check('one about a method the Methods tab', tcMembers.ActiveTab = tiMethods, tcMembers.ActiveTab.Text);
      ShowTabFor(ekClass);
      Check('one about a class leaves the tab', tcMembers.ActiveTab = tiMethods, tcMembers.ActiveTab.Text);
      ShowTabFor(ekAttribute);
      Check('one about an attribute the Attributes tab', tcMembers.ActiveTab = tiAttributes,
        tcMembers.ActiveTab.Text);
      Check('Add association is enabled', actAddAssociation.Enabled, '');
      FSelfTestDialogOK := False;
      actAddAssociation.Execute;
      Settle;
      Check('Add association, then Cancel, adds nothing', grdRoles.RowCount = RoleCount, IntToStr(grdRoles.RowCount));
      FSelfTestDialogOK := True;
      FSelfTestName := 'Reminders';
      actAddAssociation.Execute;
      FSelfTestName := '';
      Settle;
      Check('Add association, then OK, adds the role the dialog names', (FData.CurrentRole() <> nil) and
        (FData.CurrentRole().name = 'Reminders'), SelectedCell(grdRoles, 'Role'));
      Check('a row more', grdRoles.RowCount = RoleCount + 1, IntToStr(grdRoles.RowCount));
      Check('and the grid selects it', SelectedCell(grdRoles, 'Role') = 'Reminders', SelectedCell(grdRoles, 'Role'));
      Check('Edit association is enabled for the role', actEditRole.Enabled, '');
      FSelfTestName := 'Notices';
      actEditRole.Execute;
      FSelfTestName := '';
      Settle;
      Check('Edit association renames the role', (FData.CurrentRole() <> nil) and
        (FData.CurrentRole().name = 'Notices'), SelectedCell(grdRoles, 'Role'));
      Check('and the grid shows the new name', RowWith(grdRoles, 'Role', 'Notices') >= 0,
        IntToStr(RowWith(grdRoles, 'Role', 'Notices')));
      FSelfTestDialogOK := False;
      actDeleteAssociation.Execute;
      FSelfTestDialogOK := True;
      Settle;
      Check('Delete association asks first', (Pos('Delete the association ', FSelfTestQuestion) = 1) and
        (Pos(' between Invoice and ', FSelfTestQuestion) > 0), FSelfTestQuestion);
      Check('and No keeps the association', grdRoles.RowCount = RoleCount + 1, IntToStr(grdRoles.RowCount));
      actDeleteAssociation.Execute;
      Settle;
      Check('Delete association removes the row', grdRoles.RowCount = RoleCount, IntToStr(grdRoles.RowCount));

      // The association dialog shows the values and gives them back; created,
      // not shown. A role selected in the grid as a click selects it
      grdRoles.SelectRow(RowWith(grdRoles, 'Role', 'Lines'));
      Settle;
      Check('selecting a row of the role grid selects the role', (FData.CurrentRole() <> nil) and
        (FData.CurrentRole().name = 'Lines'), SelectedCell(grdRoles, 'Role'));
      AssociationDialog := TfrmModelEditorAssociation.Create(nil);
      ClassNames := TStringList.Create;
      try
        FData.GetClassNames(ClassNames);
        AssociationValues := FData.AssociationValues(FData.CurrentRole());
        AssociationDialog.OnEditOcl := EditOcl;
        AssociationDialog.LoadValues('Invoice', AssociationValues, ClassNames);
        Check('the multiplicity boxes complete what is typed', Assigned(AssociationDialog.cbOtherMultiplicity.OnTyping) and
          Assigned(AssociationDialog.cbOwnMultiplicity.OnTyping), '');
        Check('the association dialog shows the association', AssociationDialog.edtName.Text = 'InvoiceLines',
          AssociationDialog.edtName.Text);
        Check('and the other class', AssociationDialog.OtherClassName = 'InvoiceLine', AssociationDialog.OtherClassName);
        Check('and both roles', (AssociationDialog.edtOtherRole.Text = 'Lines') and
          (AssociationDialog.edtOwnRole.Text = 'Invoice'),
          AssociationDialog.edtOtherRole.Text + ' ' + AssociationDialog.edtOwnRole.Text);
        Check('the boxes name the directions', (AssociationDialog.gbOther.Text = 'From Invoice to InvoiceLine') and
          (AssociationDialog.gbOwn.Text = 'From InvoiceLine to Invoice'), AssociationDialog.gbOther.Text);
        Check('OK is enabled for an association with names', AssociationDialog.btnOK.Enabled, '');
        AssociationDialog.edtOtherRole.Text := '';
        AssociationDialog.ValuesChange(AssociationDialog.edtOtherRole);
        Check('and disabled for a role without a name', not AssociationDialog.btnOK.Enabled, '');
        AssociationDialog.edtOtherRole.Text := 'Items';
        AssociationDialog.cbOtherAggregation.ItemIndex := Ord(akComposite);
        AssociationDialog.cbOtherClass.ItemIndex := AssociationDialog.cbOtherClass.Items.IndexOf('Payment');
        AssociationDialog.ValuesChange(AssociationDialog.cbOtherClass);
        Check('the boxes follow the other class', AssociationDialog.gbOwn.Text = 'From Payment to Invoice',
          AssociationDialog.gbOwn.Text);
        Check('a role of an association that is not derived has no derivation',
          not AssociationDialog.memOtherDerivation.Enabled and not AssociationDialog.btnOwnDerivation.Enabled, '');
        AssociationDialog.chkDerived.IsChecked := True;
        Check('a role of a derived one has', AssociationDialog.memOtherDerivation.Enabled and
          AssociationDialog.btnOwnDerivation.Enabled, '');
        FSelfTestOclClass := '';
        AssociationDialog.btnOwnDerivationClick(AssociationDialog.btnOwnDerivation);
        Check('the role back is derived in the other class', FSelfTestOclClass = 'Payment', FSelfTestOclClass);
        FSelfTestOcl := 'Invoice.allInstances->first';
        AssociationDialog.btnOtherDerivationClick(AssociationDialog.btnOtherDerivation);
        FSelfTestOcl := '';
        Check('the role to it in the class', FSelfTestOclClass = 'Invoice', FSelfTestOclClass);
        Check('the role with a derivation has no note on Delphi code',
          not AssociationDialog.lblOtherDerivedInCode.Visible, AssociationDialog.memOtherDerivation.Text);
        Check('the role without one is derived in Delphi code', AssociationDialog.lblOwnDerivedInCode.Visible and
          (Pos('_Invoice_DeriveAndSubscribe', AssociationDialog.lblOwnDerivedInCode.Text) > 0),
          AssociationDialog.lblOwnDerivedInCode.Text);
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
      grdClasses.SelectRow(RowNamed(grdClasses, 'Invoice'));
      Settle;
      MethodCount := grdMethods.RowCount;
      Check('the Methods tab has the method commands', IsOn(btnAddMethod, tiMethods) and IsOn(btnEditMethod, tiMethods) and
        IsOn(btnDeleteMethod, tiMethods), '');
      Check('and the Model menu', (mniAddMethod.Action = actAddMethod) and (mniEditMethod.Action = actEditMethod) and
        (mniDeleteMethod.Action = actDeleteMethod), '');
      Check('Add method is enabled', actAddMethod.Enabled, '');
      FSelfTestDialogOK := False;
      actAddMethod.Execute;
      Settle;
      Check('Add method, then Cancel, adds nothing', grdMethods.RowCount = MethodCount, IntToStr(grdMethods.RowCount));
      FSelfTestDialogOK := True;
      FSelfTestName := 'Remind';
      actAddMethod.Execute;
      FSelfTestName := '';
      Settle;
      Check('Add method, then OK, adds the method the dialog names', (FData.CurrentOperation() <> nil) and
        (FData.CurrentOperation().name = 'Remind'), SelectedCell(grdMethods, 'Name'));
      Check('a row more', grdMethods.RowCount = MethodCount + 1, IntToStr(grdMethods.RowCount));
      Check('and the grid selects it', SelectedCell(grdMethods, 'Name') = 'Remind', SelectedCell(grdMethods, 'Name'));
      Check('Edit method is enabled', actEditMethod.Enabled, '');
      FSelfTestName := 'RemindAll';
      grdMethodsCellDblClick(nil, grdMethods.Row);
      FSelfTestName := '';
      Settle;
      Check('a double click edits the method', (FData.CurrentOperation() <> nil) and
        (FData.CurrentOperation().name = 'RemindAll'), SelectedCell(grdMethods, 'Name'));
      Check('and the grid shows the new name', RowNamed(grdMethods, 'RemindAll') >= 0,
        IntToStr(RowNamed(grdMethods, 'RemindAll')));
      FSelfTestDialogOK := False;
      actDeleteMethod.Execute;
      FSelfTestDialogOK := True;
      Settle;
      Check('Delete method asks first', FSelfTestQuestion = 'Delete the method RemindAll of the class Invoice?',
        FSelfTestQuestion);
      Check('and No keeps the method', grdMethods.RowCount = MethodCount + 1, IntToStr(grdMethods.RowCount));
      actDeleteMethod.Execute;
      Settle;
      Check('Delete method removes the row', grdMethods.RowCount = MethodCount, IntToStr(grdMethods.RowCount));

      // The method dialog shows the values and gives them back; created, not
      // shown
      grdMethods.SelectRow(RowNamed(grdMethods, 'AddLine'));
      Settle;
      Check('select the method AddLine', (FData.CurrentOperation() <> nil) and
        (FData.CurrentOperation().name = 'AddLine'), SelectedCell(grdMethods, 'Name'));
      MethodDialog := TfrmModelEditorMethod.Create(nil);
      TypeNames := TStringList.Create;
      Kinds := TStringList.Create;
      try
        FData.GetMethodTypeNames(TypeNames);
        FData.GetMethodKinds(Kinds);
        MethodValues := FData.MethodValues(FData.CurrentOperation());
        MethodDialog.LoadValues(MethodValues, TypeNames, Kinds);
        Check('the method dialog shows the name', MethodDialog.edtName.Text = 'AddLine', MethodDialog.edtName.Text);
        Check('its grid lists the parameters', (MethodDialog.grdParameters.RowCount = 2) and
          (MethodDialog.grdParameters.Cells[1, 0] = 'AProduct') and (MethodDialog.grdParameters.Cells[2, 1] = 'Double'),
          IntToStr(MethodDialog.grdParameters.RowCount));
        Check('the fields under it show the first', (MethodDialog.ParameterIndex = 0) and
          (MethodDialog.edtParameterName.Text = 'AProduct') and (MethodDialog.cbParameterType.Text = 'TProduct') and
          (MethodDialog.cbKeyword.ItemIndex = Ord(pkNone)) and (MethodDialog.cbKeyword.Items[0] = '(none)'),
          MethodDialog.edtParameterName.Text + ' ' + IntToStr(MethodDialog.cbKeyword.ItemIndex));
        Check('the type boxes offer the classes and the Delphi types',
          (MethodDialog.cbParameterType.Items.IndexOf('TInvoice') >= 0) and
          (MethodDialog.cbReturnType.Items.IndexOf('Currency') >= 0), IntToStr(MethodDialog.cbParameterType.Items.Count));
        Check('and complete what is typed', Assigned(MethodDialog.cbParameterType.OnTyping) and
          Assigned(MethodDialog.cbReturnType.OnTyping), '');
        Check('a function, with its return type', MethodDialog.chkFunction.IsChecked and MethodDialog.cbReturnType.Enabled and
          (MethodDialog.cbReturnType.Text = 'TInvoiceLine'), MethodDialog.cbReturnType.Text);
        Check('public, not a class method, Common', (MethodDialog.cbVisibility.ItemIndex = Ord(vkPublic)) and
          not MethodDialog.chkClassMethod.IsChecked and
          (MethodDialog.cbKind.ItemIndex = MethodDialog.cbKind.Items.IndexOf('Common')),
          IntToStr(MethodDialog.cbVisibility.ItemIndex) + ' ' + IntToStr(MethodDialog.cbKind.ItemIndex));
        Check('OK is enabled, nothing lacks', MethodDialog.btnOK.Enabled and (MethodDialog.lblMissing.Text = ''),
          MethodDialog.lblMissing.Text);
        Check('the first parameter moves down, not up', not MethodDialog.btnUpParameter.Enabled and
          MethodDialog.btnDownParameter.Enabled, '');
        MethodDialog.grdParameters.SelectRow(1);
        MethodDialog.grdParametersSelChanged(MethodDialog.grdParameters);
        Check('selecting a row shows its parameter', (MethodDialog.ParameterIndex = 1) and
          (MethodDialog.edtParameterName.Text = 'AQuantity'), MethodDialog.edtParameterName.Text);
        MethodDialog.cbKeyword.ItemIndex := Ord(pkConst);
        MethodDialog.ParameterChange(MethodDialog.cbKeyword);
        Check('a keyword goes to the grid', MethodDialog.grdParameters.Cells[0, 1] = 'const',
          MethodDialog.grdParameters.Cells[0, 1]);
        MethodDialog.btnAddParameterClick(MethodDialog.btnAddParameter);
        Check('Add adds a parameter and selects it', (MethodDialog.grdParameters.RowCount = 3) and
          (MethodDialog.ParameterIndex = 2) and (MethodDialog.edtParameterName.Text = 'NewParameter') and
          (MethodDialog.cbParameterType.Text = 'String'), MethodDialog.edtParameterName.Text);
        MethodDialog.edtParameterName.Text := '';
        MethodDialog.ParameterChange(MethodDialog.edtParameterName);
        Check('a parameter without a name disables OK, and the dialog says why', not MethodDialog.btnOK.Enabled and
          (MethodDialog.lblMissing.Text = 'Parameter 3 of the method AddLine needs a name'), MethodDialog.lblMissing.Text);
        MethodDialog.edtParameterName.Text := 'ANote';
        MethodDialog.ParameterChange(MethodDialog.edtParameterName);
        Check('with a name OK is enabled again', MethodDialog.btnOK.Enabled, MethodDialog.lblMissing.Text);
        MethodDialog.btnUpParameterClick(MethodDialog.btnUpParameter);
        Check('Up moves it before AQuantity', (MethodDialog.ParameterIndex = 1) and
          (MethodDialog.grdParameters.Cells[1, 1] = 'ANote') and (MethodDialog.grdParameters.Cells[1, 2] = 'AQuantity'),
          MethodDialog.grdParameters.Cells[1, 1]);
        MethodDialog.btnDeleteParameterClick(MethodDialog.btnDeleteParameter);
        Check('Delete removes it', (MethodDialog.grdParameters.RowCount = 2) and
          (MethodDialog.grdParameters.Cells[1, 1] = 'AQuantity'), IntToStr(MethodDialog.grdParameters.RowCount));
        MethodDialog.chkFunction.IsChecked := False;
        MethodDialog.ValuesChange(MethodDialog.chkFunction);
        Check('a procedure has no return type', not MethodDialog.cbReturnType.Enabled, '');
        MethodDialog.cbKind.ItemIndex := MethodDialog.cbKind.Items.IndexOf('Virtual');
        MethodDialog.SaveValues(MethodValues);
        Check('the method dialog gives the values back', (Length(MethodValues.Parameters) = 2) and
          (MethodValues.Parameters[1].Keyword = pkConst) and (MethodValues.Parameters[1].Name = 'AQuantity') and
          not MethodValues.IsFunction and (MethodValues.Kind = 'Virtual'),
          IntToStr(Length(MethodValues.Parameters)) + ' ' + MethodValues.Kind);
        // What OnTyping does: boo takes the case of Boolean, so that
        // TComboEdit's own completion, which heeds case, finds it
        MethodDialog.cbParameterType.Text := 'boo';
        MethodDialog.cbParameterType.CaretPosition := 3;
        ModelEditorCompleteIgnoringCase(MethodDialog.cbParameterType);
        Check('a typed beginning takes the case of the type it begins', MethodDialog.cbParameterType.Text = 'Boo',
          MethodDialog.cbParameterType.Text);
      finally
        Kinds.Free;
        TypeNames.Free;
        MethodDialog.Free;
      end;

      // Show inherited: the members of the superclasses too, with the class
      // each belongs to; an inherited member is edited in that class
      Check('Show inherited is off at first', not chkShowInherited.IsChecked and not FData.ShowInherited, '');
      grdClasses.SelectRow(RowNamed(grdClasses, 'Company'));
      Settle;
      Check('the attributes of Company', grdAttributes.RowCount = 2, IntToStr(grdAttributes.RowCount));
      Check('no Owner column without it', not ColumnShown(grdAttributes, 'Owner') and
        not ColumnShown(grdRoles, 'Owner') and not ColumnShown(grdMethods, 'Owner'), '');
      Check('the attribute grid shows Reverse derived', ColumnShown(grdAttributes, 'Reverse derived'), '');
      chkShowInherited.IsChecked := True;
      Settle;
      Check('Show inherited adds those of Customer', FData.ShowInherited and (grdAttributes.RowCount = 12),
        IntToStr(grdAttributes.RowCount));
      Check('and its links and methods', (grdRoles.RowCount = 4) and (grdMethods.RowCount = 2),
        IntToStr(grdRoles.RowCount) + ' ' + IntToStr(grdMethods.RowCount));
      Check('the Owner column on the three tabs', ColumnShown(grdAttributes, 'Owner') and
        ColumnShown(grdRoles, 'Owner') and ColumnShown(grdMethods, 'Owner'), '');
      grdAttributes.SelectRow(RowNamed(grdAttributes, 'Email'));
      Settle;
      Check('select the inherited attribute Email', (FData.CurrentAttribute() <> nil) and
        (FData.CurrentAttribute().name = 'Email'), SelectedCell(grdAttributes, 'Name'));
      Check('its owner', SelectedCell(grdAttributes, 'Owner') = 'Customer', SelectedCell(grdAttributes, 'Owner'));
      FSelfTestDialogClass := '';
      FSelfTestName := 'EmailAddress';
      actEditAttribute.Execute;
      FSelfTestName := '';
      Settle;
      Check('its dialog is for Customer', FSelfTestDialogClass = 'Customer', FSelfTestDialogClass);
      Check('Edit renames it in Customer', (FData.CurrentAttribute() <> nil) and
        (FData.CurrentAttribute().name = 'EmailAddress') and (FData.OwnerName(FData.CurrentAttribute()) = 'Customer'),
        SelectedCell(grdAttributes, 'Name'));
      FSelfTestName := 'Email';
      actEditAttribute.Execute;
      FSelfTestName := '';
      grdRoles.SelectRow(RowWith(grdRoles, 'Role', 'Invoices'));
      Settle;
      FSelfTestDialogClass := '';
      FSelfTestDialogOK := False;
      actEditRole.Execute;
      FSelfTestDialogOK := True;
      Check('the dialog of the inherited role Invoices is for Customer, which navigates it',
        FSelfTestDialogClass = 'Customer', FSelfTestDialogClass);
      grdMethods.SelectRow(RowNamed(grdMethods, 'NewInvoice'));
      Settle;
      Check('select the inherited method NewInvoice', (FData.CurrentOperation() <> nil) and
        (FData.CurrentOperation().name = 'NewInvoice'), SelectedCell(grdMethods, 'Name'));
      FSelfTestDialogClass := '';
      FSelfTestDialogOK := False;
      actEditMethod.Execute;
      FSelfTestDialogOK := True;
      Check('its dialog is for Customer, which declares it', FSelfTestDialogClass = 'Customer', FSelfTestDialogClass);
      FSelfTestDialogOK := False;
      actAddAttribute.Execute;
      FSelfTestDialogOK := True;
      Check('a new attribute is for the selected class', FSelfTestDialogClass = 'Company', FSelfTestDialogClass);
      chkShowInherited.IsChecked := False;
      Settle;
      Check('off: Company''s own again', not FData.ShowInherited and (grdAttributes.RowCount = 2),
        IntToStr(grdAttributes.RowCount));
      Check('and no Owner column', not ColumnShown(grdAttributes, 'Owner'), '');

      actAddClass.Execute;
      actSaveAs.Execute;
      Settle;
      Check('Save as writes the model', TFile.Exists(TPath.Combine(FSelfTestFolder, 'Invoicing.bld')),
        FData.Document.FileName);
      Check('the title after saving', Caption = 'Invoicing.bld - ' + cModelEditorTitle, Caption);
      actGenerate.Execute;
      Settle;
      Check('Generate writes the unit', TFile.Exists(TPath.Combine(FSelfTestFolder, 'InvoicingClasses.pas')), '');
      Check('the status tells where', Pos(FSelfTestFolder, lblStatus.Text) > 0, lblStatus.Text);

      // The consistency check: a class renamed to the name of another is a
      // finding, and a double click on it selects the class
      Check('the findings grid has the columns of the dataset', (ColumnIndex(grdFindings, 'Severity') >= 0) and
        (ColumnIndex(grdFindings, 'Description') >= 0) and (ColumnIndex(grdFindings, 'Element') >= 0),
        IntToStr(grdFindings.ColumnCount) + ' columns');
      Check('the findings grid is read-only', grdFindings.ReadOnly, '');
      Check('no findings before the check', grdFindings.RowCount = 0, IntToStr(grdFindings.RowCount));
      Check('the label before the check', lblFindings.Text = 'Consistency check', lblFindings.Text);
      Row := RowNamed(grdClasses, 'NewClass');
      Check('NewClass is in the class grid', Row >= 0, IntToStr(Row));
      grdClasses.SelectRow(Row);
      Settle;
      FSelfTestName := 'Customer';
      actEditClass.Execute;
      FSelfTestName := '';
      grdClasses.SelectRow(RowNamed(grdClasses, 'Invoice'));
      Settle;
      actValidate.Execute;
      Settle;
      Check('the check fills the findings grid', grdFindings.RowCount > 0, IntToStr(grdFindings.RowCount));
      Check('the label sums them up', Pos(' errors', lblFindings.Text) > 0, lblFindings.Text);
      Row := RowWith(grdFindings, 'Description', 'Duplicate class name');
      Check('a finding for the duplicate class name', Row >= 0, IntToStr(Row));
      grdFindings.SelectRow(Row);
      Settle;
      Check('its severity', SelectedCell(grdFindings, 'Severity') = 'Error', SelectedCell(grdFindings, 'Severity'));
      grdFindingsCellDblClick(nil, grdFindings.Selected);
      Settle;
      Check('a double click selects the class it is about',
        (FData.CurrentClass <> nil) and (FData.CurrentViolation <> nil) and
        (TObject(FData.CurrentClass()) = TObject(FData.CurrentViolation.ModelElement)),
        SelectedCell(grdClasses, 'Name'));

      // The report of an exception (#130): with Stacker linked it names the
      // routine that raised it; without a provider it gives the address
      Report := '';
      try
        RaiseForTheSelfTest;
      except
        on E: Exception do
          Report := BoldExceptionReport(E);
      end;
      {$IFDEF BOLD_STACKER}
      Check('the report of an exception names the routine that raised it (Stacker)',
        Pos('RAISEFORTHESELFTEST', UpperCase(Report)) > 0, Report);
      {$ELSE}
      Check('the report of an exception gives where it was raised (no provider)',
        Pos('Raised at $', Report) > 0, Report);
      {$ENDIF}

      // An exception in the event loop goes to Bold's log with its call
      // stack, then to the program's own handler, here SelfTestException: the
      // hook of BoldExceptionLogFMX took that handler over when the event
      // loop started
      Memory := TBoldMemoryLogSink.Create;
      MemoryRef := Memory;
      BoldLogManager.RegisterSink(MemoryRef);
      FExceptionExpected := True;
      try
        try
          RaiseForTheSelfTest;
        except
          // What FMX's event loop does with an exception
          Application.HandleException(Self);
        end;
      finally
        FExceptionExpected := False;
        BoldLogManager.UnregisterSink(MemoryRef);
      end;
      {$IFDEF BOLD_STACKER}
      Check('an exception in the event loop goes to the log with its call stack',
        Pos('RAISEFORTHESELFTEST', UpperCase(Memory.Lines.Text)) > 0, Memory.Lines.Text);
      {$ELSE}
      Check('an exception in the event loop goes to the log with where it was raised',
        Pos('Raised at $', Memory.Lines.Text) > 0, Memory.Lines.Text);
      {$ENDIF}
      MemoryRef := nil;
      Check('and then to the program''s own handler', FExpectedExceptionSeen, BoolToStr(FExpectedExceptionSeen, True));

      // A model that cannot be opened at start, the command line's or the
      // favorite, goes to the exception handler with the file in its
      // message, and BoldDraft goes on with the model it had (at start
      // none), so that File > Settings can change the favorite
      BrokenModel := TPath.Combine(FSelfTestFolder, 'Broken.bld');
      TFile.WriteAllText(BrokenModel, 'not a model');
      ModelBefore := FData.Document.FileName;
      FStartModel := BrokenModel;
      FExceptionExpected := True;
      FExpectedExceptionSeen := False;
      FExpectedExceptionMessage := '';
      try
        try
          OpenStartModel;
        except
          // What CheckSynchronize does with an exception from a queued call
          Application.HandleException(Self);
        end;
      finally
        FExceptionExpected := False;
      end;
      Check('a model that cannot be opened at start goes to the exception handler', FExpectedExceptionSeen,
        BoolToStr(FExpectedExceptionSeen, True));
      Check('with the file in its message', Pos('Broken.bld', FExpectedExceptionMessage) > 0,
        FExpectedExceptionMessage);
      Check('and BoldDraft goes on with the model it had', (FData.Document.FileName = ModelBefore) and
        FData.bdsClasses.Active, FData.Document.FileName);

      Check('no exception in the event loop', not FSelfTestException, BoolToStr(FSelfTestException, True));
    except
      on E: Exception do
      begin
        Log.Add('  EXCEPTION ' + E.ClassName + ': ' + E.Message);
        Failures := 100;
      end;
    end;
  finally
    TDirectory.Delete(FSelfTestFolder, True);
  end;
  Log.Add(IntToStr(Failures) + ' failed');
  SelfTestTrace(Log.Text);
  Log.Free;
  Result := Failures;
end;

end.
