{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit BoldModelEditorDialogBinding;

{ The glue between the dialogs of BoldDraft, the standalone model editor
  (#128), and their models (BoldModelEditorDialogModels), written once for
  its LCL and its FMX client (#144). A binder per dialog makes the dialog's
  model, copies it to the dialog's controls, gives each change of a control
  to the model, and shows what the model says then: what is enabled, the
  captions, the notes and what is missing. It sees the controls through the
  abstract classes below. Each client wraps its own controls in them
  (LCL/ModelEditorControlsLCL.pas, FMX/ModelEditorControlsFMX.pas), and the
  tests use fakes (Tests/Test.BoldModelEditorDialogBinding.pas). A dialog
  hands its controls to its binder when it is created and calls the binder
  from its event handlers; what is left in it is what only its toolkit has
  (focus, hints, the file dialog, completing a typed type). The unit imports
  no VCL, LCL or FMX unit. }

interface

uses
  Classes,
  BoldModelEditorData,
  BoldModelEditorSettings,
  BoldModelEditorDialogModels;

type
  { A control of a dialog: whether it is enabled and visible. A button is
    one of these. }
  TModelEditorControl = class
  protected
    function GetEnabled: Boolean; virtual; abstract;
    procedure SetEnabled(AValue: Boolean); virtual; abstract;
    function GetVisible: Boolean; virtual; abstract;
    procedure SetVisible(AValue: Boolean); virtual; abstract;
  public
    property Enabled: Boolean read GetEnabled write SetEnabled;
    property Visible: Boolean read GetVisible write SetVisible;
  end;

  { An edit, a memo, a label or a group box: its text or caption }
  TModelEditorTextControl = class(TModelEditorControl)
  protected
    function GetText: string; virtual; abstract;
    procedure SetText(const AValue: string); virtual; abstract;
  public
    property Text: string read GetText write SetText;
  end;

  { A check box }
  TModelEditorCheckControl = class(TModelEditorControl)
  protected
    function GetChecked: Boolean; virtual; abstract;
    procedure SetChecked(AValue: Boolean); virtual; abstract;
  public
    property Checked: Boolean read GetChecked write SetChecked;
  end;

  { A combo box: its items, the item picked (-1 for none) and its text. The
    binders read the text of a box that takes typing (a type, a
    multiplicity) and the item of one that does not. }
  TModelEditorChoiceControl = class(TModelEditorTextControl)
  protected
    function GetItemIndex: Integer; virtual; abstract;
    procedure SetItemIndex(AValue: Integer); virtual; abstract;
  public
    procedure SetItems(AItems: TStrings); virtual; abstract;
    property ItemIndex: Integer read GetItemIndex write SetItemIndex;
  end;

  { The parameter grid of the method dialog. Rows are counted from the first
    parameter, without a client's fixed rows. }
  TModelEditorGridControl = class(TModelEditorControl)
  public
    procedure SetRowCount(ACount: Integer); virtual; abstract;
    procedure SetCell(ACol, ARow: Integer; const AText: string); virtual; abstract;
    procedure SelectRow(ARow: Integer); virtual; abstract;
  end;

  { What every binder does: it owns the controls it is given and frees them,
    and it ignores the change events its own copying causes }
  TModelEditorDialogBinder = class
  private
    FOwnedControls: TList;
  protected
    { True while the binder sets controls: their change events do nothing }
    FLoading: Boolean;
    procedure Own(AControl: TModelEditorControl);
  public
    constructor Create;
    destructor Destroy; override;
  end;

  TModelEditorClassDialogControls = record
    Name: TModelEditorTextControl;
    Superclass: TModelEditorChoiceControl;
    Persistent: TModelEditorCheckControl;
    Abstract: TModelEditorCheckControl;
    OK: TModelEditorControl;
  end;

  { The class dialog: OK while the class has a name }
  TModelEditorClassDialogBinder = class(TModelEditorDialogBinder)
  private
    FParts: TModelEditorClassDialogControls;
    FModel: TModelEditorClassDialogModel;
    procedure ReadControls;
  public
    constructor Create(const AParts: TModelEditorClassDialogControls);
    destructor Destroy; override;
    { ASuperclassNames are the superclasses the box offers, an empty name
      for none }
    procedure Load(const AValues: TModelEditorClassValues; ASuperclassNames: TStrings);
    { A control changed }
    procedure Changed;
    function Values: TModelEditorClassValues;
    property Model: TModelEditorClassDialogModel read FModel;
  end;

  TModelEditorAttributeDialogControls = record
    Name: TModelEditorTextControl;
    TypeName: TModelEditorChoiceControl;
    Persistent: TModelEditorCheckControl;
    Derived: TModelEditorCheckControl;
    Derivation: TModelEditorTextControl;
    DerivationButton: TModelEditorControl;
    DerivedInCode: TModelEditorTextControl;
    OK: TModelEditorControl;
  end;

  { The attribute dialog: checking Persistent clears Derived and the other
    way round; the derivation, its OCL editor button and the note on a
    derivation in Delphi code follow Derived }
  TModelEditorAttributeDialogBinder = class(TModelEditorDialogBinder)
  private
    FParts: TModelEditorAttributeDialogControls;
    FModel: TModelEditorAttributeDialogModel;
    procedure ReadControls;
    procedure ShowChecks;
  public
    constructor Create(const AParts: TModelEditorAttributeDialogControls);
    destructor Destroy; override;
    { AClassName is the class of the attribute, ATypeNames the types the type
      box offers; AHasOclEditor tells that the client has an OCL editor }
    procedure Load(const AClassName: string; const AValues: TModelEditorAttributeValues;
      ATypeNames: TStrings; AHasOclEditor: Boolean);
    { A control changed }
    procedure Changed;
    { The check box Persistent or Derived changed }
    procedure PersistentChanged;
    procedure DerivedChanged;
    { Edits the derivation with AEditOcl, Bold's OCL editor, in the class of
      the attribute }
    procedure EditDerivation(AEditOcl: TModelEditorEditOclEvent);
    function Values: TModelEditorAttributeValues;
    property Model: TModelEditorAttributeDialogModel read FModel;
  end;

  { The controls of one direction of the association dialog }
  TModelEditorAssociationEndControls = record
    { The group box, captioned From <class> to <class> }
    Box: TModelEditorTextControl;
    RoleName: TModelEditorTextControl;
    Multiplicity: TModelEditorChoiceControl;
    Navigable: TModelEditorCheckControl;
    Aggregation: TModelEditorChoiceControl;
    Derivation: TModelEditorTextControl;
    DerivationButton: TModelEditorControl;
    DerivedInCode: TModelEditorTextControl;
  end;

  TModelEditorAssociationDialogControls = record
    Name: TModelEditorTextControl;
    OtherClass: TModelEditorChoiceControl;
    Derived: TModelEditorCheckControl;
    Other: TModelEditorAssociationEndControls;
    Own: TModelEditorAssociationEndControls;
    OK: TModelEditorControl;
  end;

  { The association dialog: the captions of the two boxes follow the other
    class; each role's derivation is edited in the class that navigates it }
  TModelEditorAssociationDialogBinder = class(TModelEditorDialogBinder)
  private
    FParts: TModelEditorAssociationDialogControls;
    FModel: TModelEditorAssociationDialogModel;
    procedure OwnEnd(const AEnd: TModelEditorAssociationEndControls);
    procedure ShowEnd(AEnd: TModelEditorAssociationEndModel; const AControls: TModelEditorAssociationEndControls);
    procedure ReadEnd(AEnd: TModelEditorAssociationEndModel; const AControls: TModelEditorAssociationEndControls);
    procedure ShowEndState(AEnd: TModelEditorAssociationEndModel; const AControls: TModelEditorAssociationEndControls);
    procedure ReadControls;
    procedure EditDerivation(AEnd: TModelEditorAssociationEndModel; const AControls: TModelEditorAssociationEndControls;
      AEditOcl: TModelEditorEditOclEvent);
  public
    constructor Create(const AParts: TModelEditorAssociationDialogControls);
    destructor Destroy; override;
    { AClassName is the selected class, AClassNames the classes the other
      class box offers; AHasOclEditor tells that the client has an OCL
      editor }
    procedure Load(const AClassName: string; const AValues: TModelEditorAssociationValues;
      AClassNames: TStrings; AHasOclEditor: Boolean);
    { A control changed }
    procedure Changed;
    { Edit the derivation of the role Other or Own with AEditOcl, Bold's OCL
      editor }
    procedure EditOtherDerivation(AEditOcl: TModelEditorEditOclEvent);
    procedure EditOwnDerivation(AEditOcl: TModelEditorEditOclEvent);
    function Values: TModelEditorAssociationValues;
    property Model: TModelEditorAssociationDialogModel read FModel;
  end;

  TModelEditorMethodDialogControls = record
    Name: TModelEditorTextControl;
    Parameters: TModelEditorGridControl;
    Keyword: TModelEditorChoiceControl;
    ParameterName: TModelEditorTextControl;
    ParameterType: TModelEditorChoiceControl;
    DeleteButton: TModelEditorControl;
    UpButton: TModelEditorControl;
    DownButton: TModelEditorControl;
    IsFunction: TModelEditorCheckControl;
    ReturnType: TModelEditorChoiceControl;
    Visibility: TModelEditorChoiceControl;
    ClassMethod: TModelEditorCheckControl;
    Kind: TModelEditorChoiceControl;
    Missing: TModelEditorTextControl;
    OK: TModelEditorControl;
  end;

  { The method dialog: the grid lists the parameters, the fields under it
    edit the selected one }
  TModelEditorMethodDialogBinder = class(TModelEditorDialogBinder)
  private
    FParts: TModelEditorMethodDialogControls;
    FModel: TModelEditorMethodDialogModel;
    procedure ReadControls;
    procedure ShowParameter(AIndex: Integer);
    { Shows the parameters in the grid, with the selected one in the fields }
    procedure ShowParameters;
    procedure ShowParameterFields;
  public
    constructor Create(const AParts: TModelEditorMethodDialogControls);
    destructor Destroy; override;
    { ATypeNames are the types the type boxes offer, AKinds the kinds }
    procedure Load(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
    { A control of the method changed }
    procedure Changed;
    { A field of the selected parameter changed }
    procedure ParameterChanged;
    { The grid selected the parameter ARow; nothing for a row that is no
      parameter }
    procedure ParameterSelected(ARow: Integer);
    procedure AddParameter;
    procedure DeleteParameter;
    { Moves the selected parameter one place up (ADelta -1) or down (1) }
    procedure MoveParameter(ADelta: Integer);
    function Values: TModelEditorMethodValues;
    { The selected parameter, -1 for none or before Load }
    function ParameterIndex: Integer;
    property Model: TModelEditorMethodDialogModel read FModel;
  end;

  TModelEditorSettingsDialogControls = record
    FavoriteModel: TModelEditorTextControl;
    OpenAtStart: TModelEditorCheckControl;
    { The box for the style; nil in a client that has none, which keeps the
      style (the LCL client, #147) }
    Style: TModelEditorChoiceControl;
  end;

  { The settings dialog }
  TModelEditorSettingsDialogBinder = class(TModelEditorDialogBinder)
  private
    FParts: TModelEditorSettingsDialogControls;
    FModel: TModelEditorSettingsDialogModel;
    procedure ReadControls;
  public
    constructor Create(const AParts: TModelEditorSettingsDialogControls);
    destructor Destroy; override;
    { ACurrentModel is the model file that is open, empty for none }
    procedure Load(ASettings: TModelEditorSettings; const ACurrentModel: string);
    { Where the file dialog of the browse button starts, from the text in the
      box (ModelEditorBrowseStart) }
    procedure BrowseStart(out AFolder, AFileName: string);
    { Gives the settings back, the favorite model as a full path }
    procedure SaveTo(ASettings: TModelEditorSettings);
    property Model: TModelEditorSettingsDialogModel read FModel;
  end;

implementation

uses
  SysUtils;

{ TModelEditorDialogBinder }

constructor TModelEditorDialogBinder.Create;
begin
  inherited Create;
  FOwnedControls := TList.Create;
end;

destructor TModelEditorDialogBinder.Destroy;
var
  i: Integer;
begin
  for i := FOwnedControls.Count - 1 downto 0 do
    TObject(FOwnedControls[i]).Free;
  FOwnedControls.Free;
  inherited;
end;

procedure TModelEditorDialogBinder.Own(AControl: TModelEditorControl);
begin
  FOwnedControls.Add(AControl);
end;

{ TModelEditorClassDialogBinder }

constructor TModelEditorClassDialogBinder.Create(const AParts: TModelEditorClassDialogControls);
begin
  inherited Create;
  FParts := AParts;
  Own(FParts.Name);
  Own(FParts.Superclass);
  Own(FParts.Persistent);
  Own(FParts.Abstract);
  Own(FParts.OK);
end;

destructor TModelEditorClassDialogBinder.Destroy;
begin
  FModel.Free;
  inherited;
end;

procedure TModelEditorClassDialogBinder.Load(const AValues: TModelEditorClassValues; ASuperclassNames: TStrings);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorClassDialogModel.Create(AValues, ASuperclassNames);
  FLoading := True;
  try
    FParts.Name.Text := FModel.Name;
    FParts.Superclass.SetItems(FModel.SuperclassItems);
    FParts.Superclass.Enabled := FModel.CanPickSuperclass;
    FParts.Superclass.ItemIndex := FModel.SuperclassIndex;
    FParts.Persistent.Checked := FModel.Persistent;
    FParts.Abstract.Checked := FModel.Abstract;
  finally
    FLoading := False;
  end;
  Changed;
end;

procedure TModelEditorClassDialogBinder.ReadControls;
begin
  FModel.Name := FParts.Name.Text;
  FModel.SuperclassIndex := FParts.Superclass.ItemIndex;
  FModel.Persistent := FParts.Persistent.Checked;
  FModel.Abstract := FParts.Abstract.Checked;
end;

procedure TModelEditorClassDialogBinder.Changed;
begin
  if FLoading or (FModel = nil) then
    Exit;
  ReadControls;
  FParts.OK.Enabled := FModel.CanOK;
end;

function TModelEditorClassDialogBinder.Values: TModelEditorClassValues;
begin
  ReadControls;
  Result := FModel.Values;
end;

{ TModelEditorAttributeDialogBinder }

constructor TModelEditorAttributeDialogBinder.Create(const AParts: TModelEditorAttributeDialogControls);
begin
  inherited Create;
  FParts := AParts;
  Own(FParts.Name);
  Own(FParts.TypeName);
  Own(FParts.Persistent);
  Own(FParts.Derived);
  Own(FParts.Derivation);
  Own(FParts.DerivationButton);
  Own(FParts.DerivedInCode);
  Own(FParts.OK);
end;

destructor TModelEditorAttributeDialogBinder.Destroy;
begin
  FModel.Free;
  inherited;
end;

procedure TModelEditorAttributeDialogBinder.Load(const AClassName: string;
  const AValues: TModelEditorAttributeValues; ATypeNames: TStrings; AHasOclEditor: Boolean);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorAttributeDialogModel.Create(AClassName, AValues, ATypeNames, AHasOclEditor);
  // As read, also a model that is both persistent and derived
  FLoading := True;
  try
    FParts.Name.Text := FModel.Name;
    FParts.TypeName.SetItems(FModel.TypeNames);
    FParts.TypeName.Text := FModel.TypeName;
    FParts.Derivation.Text := FModel.Derivation;
  finally
    FLoading := False;
  end;
  ShowChecks;
  Changed;
end;

procedure TModelEditorAttributeDialogBinder.ReadControls;
begin
  FModel.Name := FParts.Name.Text;
  FModel.TypeName := FParts.TypeName.Text;
  FModel.Persistent := FParts.Persistent.Checked;
  FModel.Derived := FParts.Derived.Checked;
  FModel.Derivation := FParts.Derivation.Text;
end;

procedure TModelEditorAttributeDialogBinder.ShowChecks;
begin
  FLoading := True;
  try
    FParts.Persistent.Checked := FModel.Persistent;
    FParts.Derived.Checked := FModel.Derived;
  finally
    FLoading := False;
  end;
end;

procedure TModelEditorAttributeDialogBinder.Changed;
begin
  if FLoading or (FModel = nil) then
    Exit;
  ReadControls;
  FParts.Derivation.Enabled := FModel.CanEditDerivation;
  FParts.DerivationButton.Enabled := FModel.CanUseOclEditor;
  FParts.DerivedInCode.Text := FModel.DerivedInCodeNote;
  FParts.DerivedInCode.Visible := FModel.IsDerivedInCode;
  FParts.OK.Enabled := FModel.CanOK;
end;

procedure TModelEditorAttributeDialogBinder.PersistentChanged;
begin
  if FLoading or (FModel = nil) then
    Exit;
  FModel.Persistent := FParts.Persistent.Checked;
  ShowChecks;
  Changed;
end;

procedure TModelEditorAttributeDialogBinder.DerivedChanged;
begin
  if FLoading or (FModel = nil) then
    Exit;
  FModel.Derived := FParts.Derived.Checked;
  ShowChecks;
  Changed;
end;

procedure TModelEditorAttributeDialogBinder.EditDerivation(AEditOcl: TModelEditorEditOclEvent);
var
  Expression: string;
begin
  if (FModel = nil) or not Assigned(AEditOcl) then
    Exit;
  Expression := FParts.Derivation.Text;
  if AEditOcl(FModel.OclClass, Expression) then
  begin
    FParts.Derivation.Text := Expression;
    Changed;
  end;
end;

function TModelEditorAttributeDialogBinder.Values: TModelEditorAttributeValues;
begin
  ReadControls;
  Result := FModel.Values;
end;

{ TModelEditorAssociationDialogBinder }

constructor TModelEditorAssociationDialogBinder.Create(const AParts: TModelEditorAssociationDialogControls);
begin
  inherited Create;
  FParts := AParts;
  Own(FParts.Name);
  Own(FParts.OtherClass);
  Own(FParts.Derived);
  OwnEnd(FParts.Other);
  OwnEnd(FParts.Own);
  Own(FParts.OK);
end;

destructor TModelEditorAssociationDialogBinder.Destroy;
begin
  FModel.Free;
  inherited;
end;

procedure TModelEditorAssociationDialogBinder.OwnEnd(const AEnd: TModelEditorAssociationEndControls);
begin
  Own(AEnd.Box);
  Own(AEnd.RoleName);
  Own(AEnd.Multiplicity);
  Own(AEnd.Navigable);
  Own(AEnd.Aggregation);
  Own(AEnd.Derivation);
  Own(AEnd.DerivationButton);
  Own(AEnd.DerivedInCode);
end;

procedure TModelEditorAssociationDialogBinder.ShowEnd(AEnd: TModelEditorAssociationEndModel;
  const AControls: TModelEditorAssociationEndControls);
begin
  AControls.RoleName.Text := AEnd.RoleName;
  AControls.Multiplicity.SetItems(FModel.Multiplicities);
  AControls.Multiplicity.Text := AEnd.Multiplicity;
  AControls.Navigable.Checked := AEnd.Navigable;
  AControls.Aggregation.SetItems(FModel.Aggregations);
  AControls.Aggregation.ItemIndex := AEnd.AggregationIndex;
  AControls.Derivation.Text := AEnd.Derivation;
end;

procedure TModelEditorAssociationDialogBinder.ReadEnd(AEnd: TModelEditorAssociationEndModel;
  const AControls: TModelEditorAssociationEndControls);
begin
  AEnd.RoleName := AControls.RoleName.Text;
  AEnd.Multiplicity := AControls.Multiplicity.Text;
  AEnd.Navigable := AControls.Navigable.Checked;
  AEnd.AggregationIndex := AControls.Aggregation.ItemIndex;
  AEnd.Derivation := AControls.Derivation.Text;
end;

procedure TModelEditorAssociationDialogBinder.ShowEndState(AEnd: TModelEditorAssociationEndModel;
  const AControls: TModelEditorAssociationEndControls);
begin
  AControls.Derivation.Enabled := FModel.CanEditDerivations;
  AControls.DerivationButton.Enabled := FModel.CanUseOclEditor(AEnd);
  AControls.DerivedInCode.Text := AEnd.DerivedInCodeNote;
  AControls.DerivedInCode.Visible := FModel.IsDerivedInCode(AEnd);
end;

procedure TModelEditorAssociationDialogBinder.Load(const AClassName: string;
  const AValues: TModelEditorAssociationValues; AClassNames: TStrings; AHasOclEditor: Boolean);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorAssociationDialogModel.Create(AClassName, AValues, AClassNames, AHasOclEditor);
  FLoading := True;
  try
    FParts.Name.Text := FModel.Name;
    FParts.OtherClass.SetItems(FModel.ClassNames);
    FParts.OtherClass.ItemIndex := FModel.OtherClassIndex;
    FParts.Derived.Checked := FModel.Derived;
    ShowEnd(FModel.Other, FParts.Other);
    ShowEnd(FModel.Own, FParts.Own);
  finally
    FLoading := False;
  end;
  Changed;
end;

procedure TModelEditorAssociationDialogBinder.ReadControls;
begin
  FModel.Name := FParts.Name.Text;
  FModel.OtherClassIndex := FParts.OtherClass.ItemIndex;
  FModel.Derived := FParts.Derived.Checked;
  ReadEnd(FModel.Other, FParts.Other);
  ReadEnd(FModel.Own, FParts.Own);
end;

procedure TModelEditorAssociationDialogBinder.Changed;
begin
  if FLoading or (FModel = nil) then
    Exit;
  ReadControls;
  FParts.Other.Box.Text := FModel.OtherCaption;
  FParts.Own.Box.Text := FModel.OwnCaption;
  ShowEndState(FModel.Other, FParts.Other);
  ShowEndState(FModel.Own, FParts.Own);
  FParts.OK.Enabled := FModel.CanOK;
end;

procedure TModelEditorAssociationDialogBinder.EditDerivation(AEnd: TModelEditorAssociationEndModel;
  const AControls: TModelEditorAssociationEndControls; AEditOcl: TModelEditorEditOclEvent);
var
  Expression: string;
begin
  if (FModel = nil) or not Assigned(AEditOcl) then
    Exit;
  // The class that navigates the role, as the dialog has it now
  ReadControls;
  Expression := AControls.Derivation.Text;
  if AEditOcl(FModel.OclClass(AEnd), Expression) then
  begin
    AControls.Derivation.Text := Expression;
    Changed;
  end;
end;

procedure TModelEditorAssociationDialogBinder.EditOtherDerivation(AEditOcl: TModelEditorEditOclEvent);
begin
  if FModel <> nil then
    EditDerivation(FModel.Other, FParts.Other, AEditOcl);
end;

procedure TModelEditorAssociationDialogBinder.EditOwnDerivation(AEditOcl: TModelEditorEditOclEvent);
begin
  if FModel <> nil then
    EditDerivation(FModel.Own, FParts.Own, AEditOcl);
end;

function TModelEditorAssociationDialogBinder.Values: TModelEditorAssociationValues;
begin
  ReadControls;
  Result := FModel.Values;
end;

{ TModelEditorMethodDialogBinder }

constructor TModelEditorMethodDialogBinder.Create(const AParts: TModelEditorMethodDialogControls);
begin
  inherited Create;
  FParts := AParts;
  Own(FParts.Name);
  Own(FParts.Parameters);
  Own(FParts.Keyword);
  Own(FParts.ParameterName);
  Own(FParts.ParameterType);
  Own(FParts.DeleteButton);
  Own(FParts.UpButton);
  Own(FParts.DownButton);
  Own(FParts.IsFunction);
  Own(FParts.ReturnType);
  Own(FParts.Visibility);
  Own(FParts.ClassMethod);
  Own(FParts.Kind);
  Own(FParts.Missing);
  Own(FParts.OK);
end;

destructor TModelEditorMethodDialogBinder.Destroy;
begin
  FModel.Free;
  inherited;
end;

procedure TModelEditorMethodDialogBinder.Load(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorMethodDialogModel.Create(AValues, ATypeNames, AKinds);
  FLoading := True;
  try
    FParts.Name.Text := FModel.Name;
    FParts.Keyword.SetItems(FModel.Keywords);
    FParts.ParameterType.SetItems(FModel.TypeNames);
    FParts.ReturnType.SetItems(FModel.TypeNames);
    FParts.IsFunction.Checked := FModel.IsFunction;
    FParts.ReturnType.Text := FModel.ReturnType;
    FParts.Visibility.SetItems(FModel.Visibilities);
    FParts.Visibility.ItemIndex := FModel.VisibilityIndex;
    FParts.ClassMethod.Checked := FModel.ClassMethod;
    FParts.Kind.SetItems(FModel.Kinds);
    FParts.Kind.ItemIndex := FModel.KindIndex;
  finally
    FLoading := False;
  end;
  ShowParameters;
end;

procedure TModelEditorMethodDialogBinder.ReadControls;
begin
  FModel.Name := FParts.Name.Text;
  FModel.IsFunction := FParts.IsFunction.Checked;
  FModel.ReturnType := FParts.ReturnType.Text;
  FModel.VisibilityIndex := FParts.Visibility.ItemIndex;
  FModel.ClassMethod := FParts.ClassMethod.Checked;
  FModel.KindIndex := FParts.Kind.ItemIndex;
end;

procedure TModelEditorMethodDialogBinder.ShowParameter(AIndex: Integer);
begin
  FParts.Parameters.SetCell(0, AIndex, FModel.KeywordText(AIndex));
  FParts.Parameters.SetCell(1, AIndex, FModel.Parameters[AIndex].Name);
  FParts.Parameters.SetCell(2, AIndex, FModel.Parameters[AIndex].TypeName);
end;

procedure TModelEditorMethodDialogBinder.ShowParameters;
var
  i: Integer;
begin
  FLoading := True;
  try
    FParts.Parameters.SetRowCount(FModel.ParameterCount);
    for i := 0 to FModel.ParameterCount - 1 do
      ShowParameter(i);
    if FModel.HasParameter then
      FParts.Parameters.SelectRow(FModel.ParameterIndex);
    ShowParameterFields;
  finally
    FLoading := False;
  end;
  Changed;
end;

procedure TModelEditorMethodDialogBinder.ShowParameterFields;
begin
  if FModel.HasParameter then
  begin
    FParts.Keyword.ItemIndex := Ord(FModel.Parameters[FModel.ParameterIndex].Keyword);
    FParts.ParameterName.Text := FModel.Parameters[FModel.ParameterIndex].Name;
    FParts.ParameterType.Text := FModel.Parameters[FModel.ParameterIndex].TypeName;
  end
  else
  begin
    FParts.Keyword.ItemIndex := -1;
    FParts.ParameterName.Text := '';
    FParts.ParameterType.Text := '';
  end;
end;

procedure TModelEditorMethodDialogBinder.Changed;
begin
  if FLoading or (FModel = nil) then
    Exit;
  ReadControls;
  FParts.Keyword.Enabled := FModel.HasParameter;
  FParts.ParameterName.Enabled := FModel.HasParameter;
  FParts.ParameterType.Enabled := FModel.HasParameter;
  FParts.DeleteButton.Enabled := FModel.HasParameter;
  FParts.UpButton.Enabled := FModel.CanMoveUp;
  FParts.DownButton.Enabled := FModel.CanMoveDown;
  FParts.ReturnType.Enabled := FModel.CanChooseReturnType;
  FParts.Missing.Text := FModel.Missing;
  FParts.OK.Enabled := FModel.CanOK;
end;

procedure TModelEditorMethodDialogBinder.ParameterChanged;
begin
  if FLoading or (FModel = nil) or not FModel.HasParameter then
    Exit;
  FModel.SetParameterKeyword(FParts.Keyword.ItemIndex);
  FModel.SetParameterName(FParts.ParameterName.Text);
  FModel.SetParameterType(FParts.ParameterType.Text);
  ShowParameter(FModel.ParameterIndex);
  Changed;
end;

procedure TModelEditorMethodDialogBinder.ParameterSelected(ARow: Integer);
begin
  if FLoading or (FModel = nil) or (ARow < 0) or (ARow >= FModel.ParameterCount) then
    Exit;
  FModel.SelectParameter(ARow);
  FLoading := True;
  try
    ShowParameterFields;
  finally
    FLoading := False;
  end;
  Changed;
end;

procedure TModelEditorMethodDialogBinder.AddParameter;
begin
  FModel.AddParameter;
  ShowParameters;
end;

procedure TModelEditorMethodDialogBinder.DeleteParameter;
begin
  if not FModel.HasParameter then
    Exit;
  FModel.DeleteParameter;
  ShowParameters;
end;

procedure TModelEditorMethodDialogBinder.MoveParameter(ADelta: Integer);
begin
  FModel.MoveParameter(ADelta);
  ShowParameters;
end;

function TModelEditorMethodDialogBinder.ParameterIndex: Integer;
begin
  if FModel <> nil then
    Result := FModel.ParameterIndex
  else
    Result := -1;
end;

function TModelEditorMethodDialogBinder.Values: TModelEditorMethodValues;
begin
  ReadControls;
  Result := FModel.Values;
end;

{ TModelEditorSettingsDialogBinder }

constructor TModelEditorSettingsDialogBinder.Create(const AParts: TModelEditorSettingsDialogControls);
begin
  inherited Create;
  FParts := AParts;
  Own(FParts.FavoriteModel);
  Own(FParts.OpenAtStart);
  if FParts.Style <> nil then
    Own(FParts.Style);
end;

destructor TModelEditorSettingsDialogBinder.Destroy;
begin
  FModel.Free;
  inherited;
end;

procedure TModelEditorSettingsDialogBinder.Load(ASettings: TModelEditorSettings; const ACurrentModel: string);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorSettingsDialogModel.Create(ASettings, ACurrentModel);
  FParts.FavoriteModel.Text := FModel.FavoriteModel;
  FParts.OpenAtStart.Checked := FModel.OpenAtStart;
  if FParts.Style <> nil then
  begin
    FParts.Style.SetItems(FModel.Styles);
    FParts.Style.ItemIndex := FModel.StyleIndex;
  end;
end;

procedure TModelEditorSettingsDialogBinder.ReadControls;
begin
  FModel.FavoriteModel := FParts.FavoriteModel.Text;
  FModel.OpenAtStart := FParts.OpenAtStart.Checked;
  if FParts.Style <> nil then
    FModel.StyleIndex := FParts.Style.ItemIndex;
end;

procedure TModelEditorSettingsDialogBinder.BrowseStart(out AFolder, AFileName: string);
begin
  ReadControls;
  FModel.BrowseStart(AFolder, AFileName);
end;

procedure TModelEditorSettingsDialogBinder.SaveTo(ASettings: TModelEditorSettings);
begin
  ReadControls;
  FModel.SaveTo(ASettings);
end;

end.
