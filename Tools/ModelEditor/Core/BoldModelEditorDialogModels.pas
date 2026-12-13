{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit BoldModelEditorDialogModels;

{ What the dialogs of BoldDraft, the standalone model editor (#128), show and
  allow, written once for its LCL and its FMX client (#144). A model per
  dialog holds the values the dialog edits and the items its boxes offer,
  and says what is enabled, what the captions and notes say and what is
  missing. A client's dialog copies the model to its controls, gives each
  change of a control to the model, and shows what the model says then; it
  decides nothing itself. The values are the records of the data module
  (BoldModelEditorData): a dialog is created with them and gives back the
  model's Values. The tests are in Tests/Test.BoldModelEditorDialogModels.pas.
  The unit imports no VCL, LCL or FMX unit. }

interface

uses
  Classes,
  BoldUMLTypes,
  BoldModelEditorData,
  BoldModelEditorSettings;

type
  { The class dialog: the name of a class, its superclass and whether it is
    persistent and abstract. The superclass is one of the names the data
    module offers (TdmModelEditor.GetSuperclassNames). OK is allowed while
    the class has a name. }
  TModelEditorClassDialogModel = class
  private
    FName: string;
    FSuperclass: string;
    FPersistent: Boolean;
    FAbstract: Boolean;
    FSuperclassItems: TStrings;
    FSuperclassIndex: Integer;
    FCanPickSuperclass: Boolean;
  public
    { ASuperclassNames are the superclasses to offer, an empty name for
      none }
    constructor Create(const AValues: TModelEditorClassValues; ASuperclassNames: TStrings);
    destructor Destroy; override;
    function CanOK: Boolean;
    { The values as the dialog gives them back: the name trimmed, the
      superclass of the item picked }
    function Values: TModelEditorClassValues;
    property Name: string read FName write FName;
    { The items of the superclass box, "(none)" for none. The root class of a
      boldified model has none to pick: the box shows its superclass, (none),
      and CanPickSuperclass is False. }
    property SuperclassItems: TStrings read FSuperclassItems;
    property CanPickSuperclass: Boolean read FCanPickSuperclass;
    { The item picked, -1 for none }
    property SuperclassIndex: Integer read FSuperclassIndex write FSuperclassIndex;
    property Persistent: Boolean read FPersistent write FPersistent;
    property Abstract: Boolean read FAbstract write FAbstract;
  end;

  { The attribute dialog: the name and the type of an attribute, whether it
    is persistent and derived, and the OCL expression that derives a derived
    attribute. Persistent and Derived exclude each other, as in Bold's model
    editor: setting one clears the other; as read, a model can have both. The
    derivation is enabled for a derived attribute, and edited with Bold's OCL
    editor in the class of the attribute; when it is empty the attribute is
    derived in Delphi code. OK is allowed while the attribute has a name and
    a type. }
  TModelEditorAttributeDialogModel = class
  private
    FClassName: string;
    FName: string;
    FTypeName: string;
    FPersistent: Boolean;
    FDerived: Boolean;
    FDerivation: string;
    FOriginalDerivation: string;
    FHasOclEditor: Boolean;
    FTypeNames: TStrings;
    procedure SetPersistent(AValue: Boolean);
    procedure SetDerived(AValue: Boolean);
  public
    { AClassName is the class of the attribute, ATypeNames the types the type
      box offers; AHasOclEditor tells that the client has an OCL editor }
    constructor Create(const AClassName: string; const AValues: TModelEditorAttributeValues;
      ATypeNames: TStrings; AHasOclEditor: Boolean);
    destructor Destroy; override;
    { The derivation can be edited: the attribute is derived }
    function CanEditDerivation: Boolean;
    { And with the OCL editor, when the client has one }
    function CanUseOclEditor: Boolean;
    { A derived attribute without a derivation is derived in Delphi code, as
      the note says }
    function IsDerivedInCode: Boolean;
    function DerivedInCodeNote: string;
    function CanOK: Boolean;
    { The values as the dialog gives them back: the name and the type
      trimmed, the derivation as given when only its line breaks differ
      (ModelEditorExpressionText) }
    function Values: TModelEditorAttributeValues;
    { The class of the attribute, in which the OCL editor checks the
      derivation }
    property OclClass: string read FClassName;
    property TypeNames: TStrings read FTypeNames;
    property Name: string read FName write FName;
    property TypeName: string read FTypeName write FTypeName;
    property Persistent: Boolean read FPersistent write SetPersistent;
    property Derived: Boolean read FDerived write SetDerived;
    property Derivation: string read FDerivation write FDerivation;
  end;

  { One end of the association dialog: the role, its multiplicity, whether
    it is navigable, its aggregation and its derivation }
  TModelEditorAssociationEndModel = class
  private
    FRoleName: string;
    FMultiplicity: string;
    FNavigable: Boolean;
    FAggregationIndex: Integer;
    FDerivation: string;
    FOriginalDerivation: string;
  public
    constructor Create(const AValues: TModelEditorAssociationEndValues);
    { What the note under the empty derivation of the role says }
    function DerivedInCodeNote: string;
    function Values: TModelEditorAssociationEndValues;
    property RoleName: string read FRoleName write FRoleName;
    property Multiplicity: string read FMultiplicity write FMultiplicity;
    property Navigable: Boolean read FNavigable write FNavigable;
    { The item of the aggregation box (Aggregations), -1 for none }
    property AggregationIndex: Integer read FAggregationIndex write FAggregationIndex;
    property Derivation: string read FDerivation write FDerivation;
  end;

  { The association dialog: an association seen from the selected class, its
    name, the class at the other end, whether it is derived, the role the
    class navigates to the other class (Other) and the role the other class
    navigates back (Own). The derivation of a role is enabled for a derived
    association and edited with Bold's OCL editor in the class that navigates
    the role; when it is empty the role is derived in Delphi code. OK is
    allowed while the association and both roles have a name and an other
    class is chosen. }
  TModelEditorAssociationDialogModel = class
  private
    FClassName: string;
    FName: string;
    FOtherClass: string;
    FOtherClassIndex: Integer;
    FDerived: Boolean;
    FHasOclEditor: Boolean;
    FClassNames: TStrings;
    FMultiplicities: TStrings;
    FAggregations: TStrings;
    FOther: TModelEditorAssociationEndModel;
    FOwn: TModelEditorAssociationEndModel;
  public
    { AClassName is the selected class, AClassNames the classes the other
      class box offers; AHasOclEditor tells that the client has an OCL
      editor }
    constructor Create(const AClassName: string; const AValues: TModelEditorAssociationValues;
      AClassNames: TStrings; AHasOclEditor: Boolean);
    destructor Destroy; override;
    { The class chosen at the other end, empty while none is }
    function OtherClassName: string;
    { The captions of the two ends: From <class> to <other class> }
    function OtherCaption: string;
    function OwnCaption: string;
    { The class that navigates the role AEnd, in which the OCL editor checks
      its derivation: the selected class for Other, the other class for
      Own }
    function OclClass(AEnd: TModelEditorAssociationEndModel): string;
    { The derivations can be edited: the association is derived }
    function CanEditDerivations: Boolean;
    { And with the OCL editor, when the client has one and the class that
      navigates the role is chosen }
    function CanUseOclEditor(AEnd: TModelEditorAssociationEndModel): Boolean;
    { A role of a derived association without a derivation is derived in
      Delphi code, as the note of the end says }
    function IsDerivedInCode(AEnd: TModelEditorAssociationEndModel): Boolean;
    function CanOK: Boolean;
    { The values as the dialog gives them back: names and multiplicities
      trimmed, the derivations as given when only their line breaks differ }
    function Values: TModelEditorAssociationValues;
    property ClassNames: TStrings read FClassNames;
    { The items of the multiplicity boxes, which also take a typed one }
    property Multiplicities: TStrings read FMultiplicities;
    { The items of the aggregation boxes, in the order of TAggregationKind }
    property Aggregations: TStrings read FAggregations;
    property Name: string read FName write FName;
    { The item of the other class box, -1 for none }
    property OtherClassIndex: Integer read FOtherClassIndex write FOtherClassIndex;
    property Derived: Boolean read FDerived write FDerived;
    property Other: TModelEditorAssociationEndModel read FOther;
    property Own: TModelEditorAssociationEndModel read FOwn;
  end;

  { The method dialog: the name of a method, its parameters, whether it is a
    function and its return type, its visibility, whether it is a class
    method, and its Delphi kind. One parameter at a time is selected, and the
    fields of the dialog edit it; AddParameter, DeleteParameter and
    MoveParameter change the list (ModelEditorNewParameter,
    ModelEditorDeleteParameter, ModelEditorMoveParameter). The return type is
    enabled for a function. OK is allowed while the values lack nothing, and
    Missing says what they lack (ModelEditorMethodValuesError). }
  TModelEditorMethodDialogModel = class
  private
    FName: string;
    FParameters: TModelEditorParameterValuesArray;
    FParameterIndex: Integer;
    FIsFunction: Boolean;
    FReturnType: string;
    FVisibilityIndex: Integer;
    FClassMethod: Boolean;
    FKindIndex: Integer;
    FTypeNames: TStrings;
    FKinds: TStrings;
    FKeywords: TStrings;
    FVisibilities: TStrings;
    function GetParameter(AIndex: Integer): TModelEditorParameterValues;
  public
    { ATypeNames are the types the type boxes offer, AKinds the kinds }
    constructor Create(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
    destructor Destroy; override;
    function ParameterCount: Integer;
    { What the parameter grid shows of the keyword of the parameter AIndex:
      empty for none }
    function KeywordText(AIndex: Integer): string;
    { Selects the parameter AIndex, the nearest one when there is no such,
      none when there are no parameters }
    procedure SelectParameter(AIndex: Integer);
    { Change the selected parameter; nothing without one. AKeywordIndex is an
      item of Keywords, -1 leaves the keyword. }
    procedure SetParameterKeyword(AKeywordIndex: Integer);
    procedure SetParameterName(const AText: string);
    procedure SetParameterType(const AText: string);
    { A new parameter after the others, selected }
    procedure AddParameter;
    { Deletes the selected parameter and selects the one in its place }
    procedure DeleteParameter;
    { Moves the selected parameter one place up (ADelta -1) or down (1); it
      stays selected }
    procedure MoveParameter(ADelta: Integer);
    function HasParameter: Boolean;
    function CanMoveUp: Boolean;
    function CanMoveDown: Boolean;
    { The return type can be chosen: the method is a function }
    function CanChooseReturnType: Boolean;
    { What the values lack, empty when nothing }
    function Missing: string;
    function CanOK: Boolean;
    { The values as the dialog gives them back: names and types trimmed, no
      return type for a procedure }
    function Values: TModelEditorMethodValues;
    property TypeNames: TStrings read FTypeNames;
    property Kinds: TStrings read FKinds;
    { The items of the keyword box, in the order of
      TModelEditorParameterKeyword: "(none)", const, var, out }
    property Keywords: TStrings read FKeywords;
    { The items of the visibility box, in the order of TVisibilityKind }
    property Visibilities: TStrings read FVisibilities;
    property Name: string read FName write FName;
    property Parameters[AIndex: Integer]: TModelEditorParameterValues read GetParameter;
    { The selected parameter, -1 for none }
    property ParameterIndex: Integer read FParameterIndex;
    property IsFunction: Boolean read FIsFunction write FIsFunction;
    property ReturnType: string read FReturnType write FReturnType;
    { The items of the visibility and kind boxes, -1 for none }
    property VisibilityIndex: Integer read FVisibilityIndex write FVisibilityIndex;
    property ClassMethod: Boolean read FClassMethod write FClassMethod;
    property KindIndex: Integer read FKindIndex write FKindIndex;
  end;

  { The settings dialog, opened by File > Settings: the favorite model,
    whether BoldDraft opens it when it starts, and the style (#147) }
  TModelEditorSettingsDialogModel = class
  private
    FFavoriteModel: string;
    FOpenAtStart: Boolean;
    FCurrentModel: string;
    FStyles: TStrings;
    FStyleIndex: Integer;
  public
    { ACurrentModel is the model file that is open, empty for none }
    constructor Create(ASettings: TModelEditorSettings; const ACurrentModel: string);
    destructor Destroy; override;
    { Where the file dialog of the browse button starts: at the folder or the
      file in the box, typed or pasted, or at the model that is open while
      the box is empty (ModelEditorBrowseStart) }
    procedure BrowseStart(out AFolder, AFileName: string);
    { Gives the settings back, the favorite model as a full path, empty for
      none; the caller saves them }
    procedure SaveTo(ASettings: TModelEditorSettings);
    property FavoriteModel: string read FFavoriteModel write FFavoriteModel;
    property OpenAtStart: Boolean read FOpenAtStart write FOpenAtStart;
    { The items of the style box, in the order of TModelEditorStyle }
    property Styles: TStrings read FStyles;
    { The item of the style box; -1 for none keeps the style }
    property StyleIndex: Integer read FStyleIndex write FStyleIndex;
  end;

resourcestring
  sModelEditorNoSuperclass = '(none)';
  sModelEditorNoKeyword = '(none)';
  sModelEditorFromTo = 'From %s to %s';
  sModelEditorAggregationNone = 'none';
  sModelEditorAggregationAggregate = 'aggregate';
  sModelEditorAggregationComposite = 'composite';
  sModelEditorStyleLight = 'Light';
  sModelEditorStyleDark = 'Dark';

implementation

uses
  SysUtils;

const
  cMultiplicities: array[0..4] of string = ('0..1', '1', '0..*', '1..*', '*');

{ TModelEditorClassDialogModel }

constructor TModelEditorClassDialogModel.Create(const AValues: TModelEditorClassValues; ASuperclassNames: TStrings);
var
  i: Integer;
begin
  inherited Create;
  FName := AValues.Name;
  FSuperclass := AValues.Superclass;
  FPersistent := AValues.Persistent;
  FAbstract := AValues.Abstract;
  FSuperclassItems := TStringList.Create;
  for i := 0 to ASuperclassNames.Count - 1 do
    if ASuperclassNames[i] = '' then
      FSuperclassItems.Add(sModelEditorNoSuperclass)
    else
      FSuperclassItems.Add(ASuperclassNames[i]);
  FCanPickSuperclass := FSuperclassItems.Count > 0;
  if not FCanPickSuperclass then
  begin
    if FSuperclass = '' then
      FSuperclassItems.Add(sModelEditorNoSuperclass)
    else
      FSuperclassItems.Add(FSuperclass);
  end;
  if FSuperclass = '' then
    FSuperclassIndex := FSuperclassItems.IndexOf(sModelEditorNoSuperclass)
  else
    FSuperclassIndex := FSuperclassItems.IndexOf(FSuperclass);
end;

destructor TModelEditorClassDialogModel.Destroy;
begin
  FSuperclassItems.Free;
  inherited;
end;

function TModelEditorClassDialogModel.CanOK: Boolean;
begin
  Result := Trim(FName) <> '';
end;

function TModelEditorClassDialogModel.Values: TModelEditorClassValues;
begin
  Result.Name := Trim(FName);
  Result.Superclass := FSuperclass;
  if FCanPickSuperclass and (FSuperclassIndex >= 0) and (FSuperclassIndex < FSuperclassItems.Count) then
  begin
    if FSuperclassItems[FSuperclassIndex] = sModelEditorNoSuperclass then
      Result.Superclass := ''
    else
      Result.Superclass := FSuperclassItems[FSuperclassIndex];
  end;
  Result.Persistent := FPersistent;
  Result.Abstract := FAbstract;
end;

{ TModelEditorAttributeDialogModel }

constructor TModelEditorAttributeDialogModel.Create(const AClassName: string;
  const AValues: TModelEditorAttributeValues; ATypeNames: TStrings; AHasOclEditor: Boolean);
begin
  inherited Create;
  FClassName := AClassName;
  FName := AValues.Name;
  FTypeName := AValues.TypeName;
  // As read, also both
  FPersistent := AValues.Persistent;
  FDerived := AValues.Derived;
  FDerivation := AValues.DerivationOCL;
  FOriginalDerivation := AValues.DerivationOCL;
  FHasOclEditor := AHasOclEditor;
  FTypeNames := TStringList.Create;
  FTypeNames.Assign(ATypeNames);
end;

destructor TModelEditorAttributeDialogModel.Destroy;
begin
  FTypeNames.Free;
  inherited;
end;

procedure TModelEditorAttributeDialogModel.SetPersistent(AValue: Boolean);
begin
  // A change to persistent clears derived, not a box shown as it is
  if AValue and not FPersistent then
    FDerived := False;
  FPersistent := AValue;
end;

procedure TModelEditorAttributeDialogModel.SetDerived(AValue: Boolean);
begin
  if AValue and not FDerived then
    FPersistent := False;
  FDerived := AValue;
end;

function TModelEditorAttributeDialogModel.CanEditDerivation: Boolean;
begin
  Result := FDerived;
end;

function TModelEditorAttributeDialogModel.CanUseOclEditor: Boolean;
begin
  Result := FDerived and FHasOclEditor;
end;

function TModelEditorAttributeDialogModel.IsDerivedInCode: Boolean;
begin
  Result := FDerived and (Trim(FDerivation) = '');
end;

function TModelEditorAttributeDialogModel.DerivedInCodeNote: string;
begin
  Result := ModelEditorDerivedInCodeNote(Trim(FName));
end;

function TModelEditorAttributeDialogModel.CanOK: Boolean;
begin
  Result := (Trim(FName) <> '') and (Trim(FTypeName) <> '');
end;

function TModelEditorAttributeDialogModel.Values: TModelEditorAttributeValues;
begin
  Result.Name := Trim(FName);
  Result.TypeName := Trim(FTypeName);
  Result.Persistent := FPersistent;
  Result.Derived := FDerived;
  Result.DerivationOCL := ModelEditorExpressionText(FDerivation, FOriginalDerivation);
end;

{ TModelEditorAssociationEndModel }

constructor TModelEditorAssociationEndModel.Create(const AValues: TModelEditorAssociationEndValues);
begin
  inherited Create;
  FRoleName := AValues.RoleName;
  FMultiplicity := AValues.Multiplicity;
  FNavigable := AValues.Navigable;
  FAggregationIndex := Ord(AValues.Aggregation);
  FDerivation := AValues.DerivationOCL;
  FOriginalDerivation := AValues.DerivationOCL;
end;

function TModelEditorAssociationEndModel.DerivedInCodeNote: string;
begin
  Result := ModelEditorDerivedInCodeNote(Trim(FRoleName));
end;

function TModelEditorAssociationEndModel.Values: TModelEditorAssociationEndValues;
begin
  Result.RoleName := Trim(FRoleName);
  Result.Multiplicity := Trim(FMultiplicity);
  Result.Navigable := FNavigable;
  if (FAggregationIndex >= Ord(Low(TAggregationKind))) and (FAggregationIndex <= Ord(High(TAggregationKind))) then
    Result.Aggregation := TAggregationKind(FAggregationIndex)
  else
    Result.Aggregation := akNone;
  Result.DerivationOCL := ModelEditorExpressionText(FDerivation, FOriginalDerivation);
end;

{ TModelEditorAssociationDialogModel }

constructor TModelEditorAssociationDialogModel.Create(const AClassName: string;
  const AValues: TModelEditorAssociationValues; AClassNames: TStrings; AHasOclEditor: Boolean);
var
  i: Integer;
begin
  inherited Create;
  FClassName := AClassName;
  FName := AValues.Name;
  FOtherClass := AValues.OtherClass;
  FDerived := AValues.Derived;
  FHasOclEditor := AHasOclEditor;
  FClassNames := TStringList.Create;
  FClassNames.Assign(AClassNames);
  FOtherClassIndex := FClassNames.IndexOf(FOtherClass);
  FMultiplicities := TStringList.Create;
  for i := Low(cMultiplicities) to High(cMultiplicities) do
    FMultiplicities.Add(cMultiplicities[i]);
  // In the order of TAggregationKind
  FAggregations := TStringList.Create;
  FAggregations.Add(sModelEditorAggregationNone);
  FAggregations.Add(sModelEditorAggregationAggregate);
  FAggregations.Add(sModelEditorAggregationComposite);
  FOther := TModelEditorAssociationEndModel.Create(AValues.Other);
  FOwn := TModelEditorAssociationEndModel.Create(AValues.Own);
end;

destructor TModelEditorAssociationDialogModel.Destroy;
begin
  FOwn.Free;
  FOther.Free;
  FAggregations.Free;
  FMultiplicities.Free;
  FClassNames.Free;
  inherited;
end;

function TModelEditorAssociationDialogModel.OtherClassName: string;
begin
  if (FOtherClassIndex >= 0) and (FOtherClassIndex < FClassNames.Count) then
    Result := FClassNames[FOtherClassIndex]
  else
    Result := '';
end;

function TModelEditorAssociationDialogModel.OtherCaption: string;
begin
  Result := Format(sModelEditorFromTo, [FClassName, OtherClassName]);
end;

function TModelEditorAssociationDialogModel.OwnCaption: string;
begin
  Result := Format(sModelEditorFromTo, [OtherClassName, FClassName]);
end;

function TModelEditorAssociationDialogModel.OclClass(AEnd: TModelEditorAssociationEndModel): string;
begin
  // The role Other is navigated by the selected class, the role Own by the
  // other class, as the dialog has it now
  if AEnd = FOther then
    Result := FClassName
  else
    Result := OtherClassName;
end;

function TModelEditorAssociationDialogModel.CanEditDerivations: Boolean;
begin
  Result := FDerived;
end;

function TModelEditorAssociationDialogModel.CanUseOclEditor(AEnd: TModelEditorAssociationEndModel): Boolean;
begin
  Result := FDerived and FHasOclEditor and ((AEnd = FOther) or (OtherClassName <> ''));
end;

function TModelEditorAssociationDialogModel.IsDerivedInCode(AEnd: TModelEditorAssociationEndModel): Boolean;
begin
  Result := FDerived and (Trim(AEnd.Derivation) = '');
end;

function TModelEditorAssociationDialogModel.CanOK: Boolean;
begin
  Result := (Trim(FName) <> '') and (OtherClassName <> '') and (Trim(FOther.RoleName) <> '') and
    (Trim(FOwn.RoleName) <> '');
end;

function TModelEditorAssociationDialogModel.Values: TModelEditorAssociationValues;
begin
  Result.Name := Trim(FName);
  if OtherClassName <> '' then
    Result.OtherClass := OtherClassName
  else
    Result.OtherClass := FOtherClass;
  Result.Derived := FDerived;
  Result.Other := FOther.Values;
  Result.Own := FOwn.Values;
end;

{ TModelEditorMethodDialogModel }

constructor TModelEditorMethodDialogModel.Create(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
var
  Keyword: TModelEditorParameterKeyword;
  Visibility: TVisibilityKind;
begin
  inherited Create;
  FName := AValues.Name;
  // A copy: the dialog's changes are not the caller's until it takes Values
  FParameters := Copy(AValues.Parameters);
  FIsFunction := AValues.IsFunction;
  FReturnType := AValues.ReturnType;
  FVisibilityIndex := Ord(AValues.Visibility);
  FClassMethod := AValues.ClassMethod;
  FTypeNames := TStringList.Create;
  FTypeNames.Assign(ATypeNames);
  FKinds := TStringList.Create;
  FKinds.Assign(AKinds);
  FKindIndex := FKinds.IndexOf(AValues.Kind);
  FKeywords := TStringList.Create;
  for Keyword := Low(Keyword) to High(Keyword) do
    if Keyword = pkNone then
      FKeywords.Add(sModelEditorNoKeyword)
    else
      FKeywords.Add(cModelEditorParameterKeywords[Keyword]);
  FVisibilities := TStringList.Create;
  for Visibility := Low(Visibility) to High(Visibility) do
    FVisibilities.Add(cModelEditorVisibilities[Visibility]);
  SelectParameter(0);
end;

destructor TModelEditorMethodDialogModel.Destroy;
begin
  FVisibilities.Free;
  FKeywords.Free;
  FKinds.Free;
  FTypeNames.Free;
  inherited;
end;

function TModelEditorMethodDialogModel.GetParameter(AIndex: Integer): TModelEditorParameterValues;
begin
  Result := FParameters[AIndex];
end;

function TModelEditorMethodDialogModel.ParameterCount: Integer;
begin
  Result := Length(FParameters);
end;

function TModelEditorMethodDialogModel.KeywordText(AIndex: Integer): string;
begin
  Result := cModelEditorParameterKeywords[FParameters[AIndex].Keyword];
end;

procedure TModelEditorMethodDialogModel.SelectParameter(AIndex: Integer);
begin
  if Length(FParameters) = 0 then
    FParameterIndex := -1
  else if AIndex < 0 then
    FParameterIndex := 0
  else if AIndex > High(FParameters) then
    FParameterIndex := High(FParameters)
  else
    FParameterIndex := AIndex;
end;

procedure TModelEditorMethodDialogModel.SetParameterKeyword(AKeywordIndex: Integer);
begin
  if HasParameter and (AKeywordIndex >= Ord(Low(TModelEditorParameterKeyword))) and
    (AKeywordIndex <= Ord(High(TModelEditorParameterKeyword))) then
    FParameters[FParameterIndex].Keyword := TModelEditorParameterKeyword(AKeywordIndex);
end;

procedure TModelEditorMethodDialogModel.SetParameterName(const AText: string);
begin
  if HasParameter then
    FParameters[FParameterIndex].Name := AText;
end;

procedure TModelEditorMethodDialogModel.SetParameterType(const AText: string);
begin
  if HasParameter then
    FParameters[FParameterIndex].TypeName := AText;
end;

procedure TModelEditorMethodDialogModel.AddParameter;
var
  Parameter: TModelEditorParameterValues;
begin
  Parameter := ModelEditorNewParameter(FParameters);
  SetLength(FParameters, Length(FParameters) + 1);
  FParameters[High(FParameters)] := Parameter;
  SelectParameter(High(FParameters));
end;

procedure TModelEditorMethodDialogModel.DeleteParameter;
begin
  if not HasParameter then
    Exit;
  ModelEditorDeleteParameter(FParameters, FParameterIndex);
  SelectParameter(FParameterIndex);
end;

procedure TModelEditorMethodDialogModel.MoveParameter(ADelta: Integer);
begin
  SelectParameter(ModelEditorMoveParameter(FParameters, FParameterIndex, ADelta));
end;

function TModelEditorMethodDialogModel.HasParameter: Boolean;
begin
  Result := FParameterIndex >= 0;
end;

function TModelEditorMethodDialogModel.CanMoveUp: Boolean;
begin
  Result := FParameterIndex > 0;
end;

function TModelEditorMethodDialogModel.CanMoveDown: Boolean;
begin
  Result := HasParameter and (FParameterIndex < High(FParameters));
end;

function TModelEditorMethodDialogModel.CanChooseReturnType: Boolean;
begin
  Result := FIsFunction;
end;

function TModelEditorMethodDialogModel.Missing: string;
begin
  Result := ModelEditorMethodValuesError(Values);
end;

function TModelEditorMethodDialogModel.CanOK: Boolean;
begin
  Result := Missing = '';
end;

function TModelEditorMethodDialogModel.Values: TModelEditorMethodValues;
var
  i: Integer;
begin
  Result.Name := Trim(FName);
  Result.Parameters := Copy(FParameters);
  for i := 0 to High(Result.Parameters) do
  begin
    Result.Parameters[i].Name := Trim(Result.Parameters[i].Name);
    Result.Parameters[i].TypeName := Trim(Result.Parameters[i].TypeName);
  end;
  Result.IsFunction := FIsFunction;
  if FIsFunction then
    Result.ReturnType := Trim(FReturnType)
  else
    Result.ReturnType := '';
  if (FVisibilityIndex >= Ord(Low(TVisibilityKind))) and (FVisibilityIndex <= Ord(High(TVisibilityKind))) then
    Result.Visibility := TVisibilityKind(FVisibilityIndex)
  else
    Result.Visibility := Low(TVisibilityKind);
  Result.ClassMethod := FClassMethod;
  if (FKindIndex >= 0) and (FKindIndex < FKinds.Count) then
    Result.Kind := FKinds[FKindIndex]
  else
    Result.Kind := '';
end;

{ TModelEditorSettingsDialogModel }

constructor TModelEditorSettingsDialogModel.Create(ASettings: TModelEditorSettings; const ACurrentModel: string);
begin
  inherited Create;
  FFavoriteModel := ASettings.FavoriteModel;
  FOpenAtStart := ASettings.OpenFavoriteAtStart;
  FCurrentModel := ACurrentModel;
  FStyles := TStringList.Create;
  FStyles.Add(sModelEditorStyleLight);
  FStyles.Add(sModelEditorStyleDark);
  FStyleIndex := Ord(ASettings.Style);
end;

destructor TModelEditorSettingsDialogModel.Destroy;
begin
  FStyles.Free;
  inherited;
end;

procedure TModelEditorSettingsDialogModel.BrowseStart(out AFolder, AFileName: string);
begin
  ModelEditorBrowseStart(FFavoriteModel, FCurrentModel, AFolder, AFileName);
end;

procedure TModelEditorSettingsDialogModel.SaveTo(ASettings: TModelEditorSettings);
var
  FileName: string;
begin
  FileName := Trim(FFavoriteModel);
  if FileName <> '' then
    FileName := ExpandFileName(FileName);
  ASettings.FavoriteModel := FileName;
  ASettings.OpenFavoriteAtStart := FOpenAtStart;
  if (FStyleIndex >= Ord(Low(TModelEditorStyle))) and (FStyleIndex <= Ord(High(TModelEditorStyle))) then
    ASettings.Style := TModelEditorStyle(FStyleIndex);
end;

end.
