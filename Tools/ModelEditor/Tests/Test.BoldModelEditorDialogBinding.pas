{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit Test.BoldModelEditorDialogBinding;

{ Tests of the binders that the model editor's LCL and FMX dialogs share
  (#144): what each binder shows in the controls, what it reads back from
  them, and what it enables after a change. The controls are fakes that hold
  their values; each client's own wrappers are checked by its self-test. The
  rules themselves (what OK needs, what is missing) are tested once, on the
  models, in Test.BoldModelEditorDialogModels. The same source for the
  Delphi (DUnitX) and the Free Pascal (FPCUnit) test programs. }

interface

uses
  BoldTestFramework;

type
  TTestBoldModelEditorDialogBinding = class(TBoldTestCase)
  private
    FOclClass: string;
    FOclAnswer: string;
  public
    // The OCL editor of the tests: notes the class and answers FOclAnswer
    function EditOcl(const AClassName: string; var AExpression: string): Boolean;
  published
    procedure TestTheClassBinderShowsAndReadsItsControls;
    // Checking one of Persistent and Derived clears the other; a model read
    // with both shows both
    procedure TestTheAttributeBinderKeepsTheChecksApart;
    // The derivation is edited in the class of the attribute, and the note
    // on a derivation in Delphi code follows it
    procedure TestTheAttributeBinderEditsTheDerivation;
    // The captions and the class of each role's OCL editor follow the other
    // class box
    procedure TestTheAssociationBinderFollowsTheOtherClass;
    // The grid lists the parameters, the fields edit the selected one
    procedure TestTheMethodBinderShowsTheParametersInTheGrid;
    procedure TestTheSettingsBinderReadsItsControls;
    // A client without a style box (the LCL client) keeps the style (#147)
    procedure TestTheSettingsBinderWithoutAStyleBoxKeepsTheStyle;
  end;

implementation

uses
  SysUtils,
  Classes,
  BoldModelEditorData,
  BoldModelEditorSettings,
  BoldModelEditorDialogBinding,
  Test.BoldModelEditorDialogModels;

type
  TFakeControl = class(TModelEditorControl)
  private
    FEnabled: Boolean;
    FVisible: Boolean;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
  end;

  TFakeText = class(TModelEditorTextControl)
  private
    FEnabled: Boolean;
    FVisible: Boolean;
    FText: string;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
    function GetText: string; override;
    procedure SetText(const AValue: string); override;
  end;

  TFakeCheck = class(TModelEditorCheckControl)
  private
    FEnabled: Boolean;
    FVisible: Boolean;
    FChecked: Boolean;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
    function GetChecked: Boolean; override;
    procedure SetChecked(AValue: Boolean); override;
  end;

  { A combo box: its text and its item are kept apart, as the binders read
    one or the other }
  TFakeChoice = class(TModelEditorChoiceControl)
  private
    FEnabled: Boolean;
    FVisible: Boolean;
    FText: string;
    FItemIndex: Integer;
    FItems: TStringList;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
    function GetText: string; override;
    procedure SetText(const AValue: string); override;
    function GetItemIndex: Integer; override;
    procedure SetItemIndex(AValue: Integer); override;
  public
    constructor Create;
    destructor Destroy; override;
    procedure SetItems(AItems: TStrings); override;
    property Items: TStringList read FItems;
  end;

  TFakeGrid = class(TModelEditorGridControl)
  private
    FEnabled: Boolean;
    FVisible: Boolean;
    FRowCount: Integer;
    FRow: Integer;
    FCells: array of array of string;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
  public
    procedure SetRowCount(ACount: Integer); override;
    procedure SetCell(ACol, ARow: Integer; const AText: string); override;
    procedure SelectRow(ARow: Integer); override;
    function Cell(ACol, ARow: Integer): string;
    property RowCount: Integer read FRowCount;
    property Row: Integer read FRow;
  end;

{ TFakeControl }

function TFakeControl.GetEnabled: Boolean;
begin
  Result := FEnabled;
end;

procedure TFakeControl.SetEnabled(AValue: Boolean);
begin
  FEnabled := AValue;
end;

function TFakeControl.GetVisible: Boolean;
begin
  Result := FVisible;
end;

procedure TFakeControl.SetVisible(AValue: Boolean);
begin
  FVisible := AValue;
end;

{ TFakeText }

function TFakeText.GetEnabled: Boolean;
begin
  Result := FEnabled;
end;

procedure TFakeText.SetEnabled(AValue: Boolean);
begin
  FEnabled := AValue;
end;

function TFakeText.GetVisible: Boolean;
begin
  Result := FVisible;
end;

procedure TFakeText.SetVisible(AValue: Boolean);
begin
  FVisible := AValue;
end;

function TFakeText.GetText: string;
begin
  Result := FText;
end;

procedure TFakeText.SetText(const AValue: string);
begin
  FText := AValue;
end;

{ TFakeCheck }

function TFakeCheck.GetEnabled: Boolean;
begin
  Result := FEnabled;
end;

procedure TFakeCheck.SetEnabled(AValue: Boolean);
begin
  FEnabled := AValue;
end;

function TFakeCheck.GetVisible: Boolean;
begin
  Result := FVisible;
end;

procedure TFakeCheck.SetVisible(AValue: Boolean);
begin
  FVisible := AValue;
end;

function TFakeCheck.GetChecked: Boolean;
begin
  Result := FChecked;
end;

procedure TFakeCheck.SetChecked(AValue: Boolean);
begin
  FChecked := AValue;
end;

{ TFakeChoice }

constructor TFakeChoice.Create;
begin
  inherited Create;
  FItems := TStringList.Create;
  FItemIndex := -1;
end;

destructor TFakeChoice.Destroy;
begin
  FItems.Free;
  inherited;
end;

function TFakeChoice.GetEnabled: Boolean;
begin
  Result := FEnabled;
end;

procedure TFakeChoice.SetEnabled(AValue: Boolean);
begin
  FEnabled := AValue;
end;

function TFakeChoice.GetVisible: Boolean;
begin
  Result := FVisible;
end;

procedure TFakeChoice.SetVisible(AValue: Boolean);
begin
  FVisible := AValue;
end;

function TFakeChoice.GetText: string;
begin
  Result := FText;
end;

procedure TFakeChoice.SetText(const AValue: string);
begin
  FText := AValue;
end;

function TFakeChoice.GetItemIndex: Integer;
begin
  Result := FItemIndex;
end;

procedure TFakeChoice.SetItemIndex(AValue: Integer);
begin
  FItemIndex := AValue;
end;

procedure TFakeChoice.SetItems(AItems: TStrings);
begin
  FItems.Assign(AItems);
end;

{ TFakeGrid }

function TFakeGrid.GetEnabled: Boolean;
begin
  Result := FEnabled;
end;

procedure TFakeGrid.SetEnabled(AValue: Boolean);
begin
  FEnabled := AValue;
end;

function TFakeGrid.GetVisible: Boolean;
begin
  Result := FVisible;
end;

procedure TFakeGrid.SetVisible(AValue: Boolean);
begin
  FVisible := AValue;
end;

procedure TFakeGrid.SetRowCount(ACount: Integer);
begin
  FRowCount := ACount;
  SetLength(FCells, ACount, 3);
end;

procedure TFakeGrid.SetCell(ACol, ARow: Integer; const AText: string);
begin
  FCells[ARow][ACol] := AText;
end;

procedure TFakeGrid.SelectRow(ARow: Integer);
begin
  FRow := ARow;
end;

function TFakeGrid.Cell(ACol, ARow: Integer): string;
begin
  Result := FCells[ARow][ACol];
end;

function FakeEnd: TModelEditorAssociationEndControls;
begin
  Result.Box := TFakeText.Create;
  Result.RoleName := TFakeText.Create;
  Result.Multiplicity := TFakeChoice.Create;
  Result.Navigable := TFakeCheck.Create;
  Result.Aggregation := TFakeChoice.Create;
  Result.Derivation := TFakeText.Create;
  Result.DerivationButton := TFakeControl.Create;
  Result.DerivedInCode := TFakeText.Create;
end;

function FakeAttributeControls: TModelEditorAttributeDialogControls;
begin
  Result.Name := TFakeText.Create;
  Result.TypeName := TFakeChoice.Create;
  Result.Persistent := TFakeCheck.Create;
  Result.Derived := TFakeCheck.Create;
  Result.Derivation := TFakeText.Create;
  Result.DerivationButton := TFakeControl.Create;
  Result.DerivedInCode := TFakeText.Create;
  Result.OK := TFakeControl.Create;
end;

{ TTestBoldModelEditorDialogBinding }

function TTestBoldModelEditorDialogBinding.EditOcl(const AClassName: string; var AExpression: string): Boolean;
begin
  FOclClass := AClassName;
  AExpression := FOclAnswer;
  Result := True;
end;

procedure TTestBoldModelEditorDialogBinding.TestTheClassBinderShowsAndReadsItsControls;
var
  Parts: TModelEditorClassDialogControls;
  Names: TStringList;
  Binder: TModelEditorClassDialogBinder;
  Values: TModelEditorClassValues;
begin
  Parts.Name := TFakeText.Create;
  Parts.Superclass := TFakeChoice.Create;
  Parts.Persistent := TFakeCheck.Create;
  Parts.Abstract := TFakeCheck.Create;
  Parts.OK := TFakeControl.Create;
  Names := NewStrings(['', 'Party']);
  Binder := TModelEditorClassDialogBinder.Create(Parts);
  try
    Binder.Load(ClassValues('Customer', 'Party'), Names);
    Assert.AreEqual('Customer', Parts.Name.Text, 'the name shown');
    Assert.AreEqual('(none)', TFakeChoice(Parts.Superclass).Items[0], 'no superclass offered as (none)');
    Assert.AreEqual(1, Parts.Superclass.ItemIndex, 'the superclass picked');
    Assert.IsTrue(Parts.Superclass.Enabled, 'a superclass to pick');
    Assert.IsTrue(Parts.Persistent.Checked, 'persistent shown');
    Assert.IsTrue(Parts.OK.Enabled, 'OK with a name');
    Parts.Name.Text := ' ';
    Binder.Changed;
    Assert.IsFalse(Parts.OK.Enabled, 'no OK without a name');
    Parts.Name.Text := 'Client';
    Parts.Superclass.ItemIndex := 0;
    Parts.Abstract.Checked := True;
    Binder.Changed;
    Values := Binder.Values;
    Assert.AreEqual('Client', Values.Name, 'the name read');
    Assert.AreEqual('', Values.Superclass, '(none) read as no superclass');
    Assert.IsTrue(Values.Abstract, 'abstract read');
  finally
    Binder.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorDialogBinding.TestTheAttributeBinderKeepsTheChecksApart;
var
  Parts: TModelEditorAttributeDialogControls;
  TypeNames: TStringList;
  Binder: TModelEditorAttributeDialogBinder;
begin
  Parts := FakeAttributeControls;
  TypeNames := NewStrings(['String', 'Integer']);
  Binder := TModelEditorAttributeDialogBinder.Create(Parts);
  try
    Binder.Load('Customer', AttributeValues('Name', True, True, 'firstName'), TypeNames, True);
    Assert.IsTrue(Parts.Persistent.Checked and Parts.Derived.Checked, 'a model read with both shows both');
    Assert.AreEqual('String', Parts.TypeName.Text, 'the type shown');
    Assert.AreEqual(2, TFakeChoice(Parts.TypeName).Items.Count, 'the types offered');
    Parts.Persistent.Checked := False;
    Binder.PersistentChanged;
    Assert.IsTrue(Parts.Derived.Checked, 'clearing Persistent keeps Derived');
    Parts.Persistent.Checked := True;
    Binder.PersistentChanged;
    Assert.IsFalse(Parts.Derived.Checked, 'checking Persistent clears Derived');
    Assert.IsFalse(Parts.Derivation.Enabled, 'no derivation for an attribute that is not derived');
    Parts.Derived.Checked := True;
    Binder.DerivedChanged;
    Assert.IsFalse(Parts.Persistent.Checked, 'checking Derived clears Persistent');
    Assert.IsTrue(Parts.Derivation.Enabled, 'the derivation of a derived attribute');
    Assert.IsTrue(Binder.Values.Derived and not Binder.Values.Persistent, 'the values as the boxes show them');
  finally
    Binder.Free;
    TypeNames.Free;
  end;
end;

procedure TTestBoldModelEditorDialogBinding.TestTheAttributeBinderEditsTheDerivation;
var
  Parts: TModelEditorAttributeDialogControls;
  TypeNames: TStringList;
  Binder: TModelEditorAttributeDialogBinder;
begin
  Parts := FakeAttributeControls;
  TypeNames := NewStrings(['String']);
  Binder := TModelEditorAttributeDialogBinder.Create(Parts);
  try
    Binder.Load('Customer', AttributeValues('FullName', False, True, ''), TypeNames, True);
    Assert.IsTrue(Parts.DerivationButton.Enabled, 'the OCL editor for a derived attribute');
    Assert.IsTrue(Parts.DerivedInCode.Visible, 'the note while it has no derivation');
    Assert.AreEqual(ModelEditorDerivedInCodeNote('FullName'), Parts.DerivedInCode.Text, 'the note names the attribute');
    FOclAnswer := 'firstName + '' '' + lastName';
    Binder.EditDerivation(EditOcl);
    Assert.AreEqual('Customer', FOclClass, 'the OCL editor in the class of the attribute');
    Assert.AreEqual(FOclAnswer, Parts.Derivation.Text, 'the expression shown');
    Assert.IsFalse(Parts.DerivedInCode.Visible, 'no note with a derivation');
    Assert.AreEqual(FOclAnswer, Binder.Values.DerivationOCL, 'and given back');
    Binder.Load('Customer', AttributeValues('FullName', False, True, ''), TypeNames, False);
    Assert.IsFalse(Parts.DerivationButton.Enabled, 'no OCL editor button for a client without one');
  finally
    Binder.Free;
    TypeNames.Free;
  end;
end;

procedure TTestBoldModelEditorDialogBinding.TestTheAssociationBinderFollowsTheOtherClass;
var
  Parts: TModelEditorAssociationDialogControls;
  ClassNames: TStringList;
  Binder: TModelEditorAssociationDialogBinder;
  Values: TModelEditorAssociationValues;
begin
  Parts.Name := TFakeText.Create;
  Parts.OtherClass := TFakeChoice.Create;
  Parts.Derived := TFakeCheck.Create;
  Parts.Other := FakeEnd;
  Parts.Own := FakeEnd;
  Parts.OK := TFakeControl.Create;
  ClassNames := NewStrings(['InvoiceLine', 'Payment']);
  Binder := TModelEditorAssociationDialogBinder.Create(Parts);
  try
    Binder.Load('Invoice', InvoiceLinesValues, ClassNames, True);
    Assert.AreEqual(0, Parts.OtherClass.ItemIndex, 'the other class picked');
    Assert.AreEqual('From Invoice to InvoiceLine', Parts.Other.Box.Text, 'the box of the role Other');
    Assert.AreEqual('Lines', Parts.Other.RoleName.Text, 'its role');
    Assert.AreEqual('*', Parts.Other.Multiplicity.Text, 'its multiplicity');
    Assert.IsFalse(Parts.Own.Derivation.Enabled, 'no derivation for an association that is not derived');
    Parts.OtherClass.ItemIndex := 1;
    Binder.Changed;
    Assert.AreEqual('From Payment to Invoice', Parts.Own.Box.Text, 'the boxes follow the other class');
    Parts.Derived.Checked := True;
    Binder.Changed;
    Assert.IsTrue(Parts.Own.Derivation.Enabled and Parts.Own.DerivationButton.Enabled,
      'the derivations of a derived association');
    Assert.IsTrue(Parts.Own.DerivedInCode.Visible, 'a role without a derivation is derived in Delphi code');
    FOclAnswer := 'Invoice.allInstances->first';
    Binder.EditOwnDerivation(EditOcl);
    Assert.AreEqual('Payment', FOclClass, 'the role back is derived in the other class');
    Assert.IsFalse(Parts.Own.DerivedInCode.Visible, 'no note with a derivation');
    Binder.EditOtherDerivation(EditOcl);
    Assert.AreEqual('Invoice', FOclClass, 'the role to it in the class');
    Parts.Own.RoleName.Text := '';
    Binder.Changed;
    Assert.IsFalse(Parts.OK.Enabled, 'no OK for a role without a name');
    Parts.Own.RoleName.Text := 'Invoice';
    Values := Binder.Values;
    Assert.AreEqual('Payment', Values.OtherClass, 'the other class read');
    Assert.AreEqual(FOclAnswer, Values.Own.DerivationOCL, 'the derivation given back');
  finally
    Binder.Free;
    ClassNames.Free;
  end;
end;

procedure TTestBoldModelEditorDialogBinding.TestTheMethodBinderShowsTheParametersInTheGrid;
var
  Parts: TModelEditorMethodDialogControls;
  Grid: TFakeGrid;
  TypeNames, Kinds: TStringList;
  Binder: TModelEditorMethodDialogBinder;
  Values: TModelEditorMethodValues;
begin
  Grid := TFakeGrid.Create;
  Parts.Name := TFakeText.Create;
  Parts.Parameters := Grid;
  Parts.Keyword := TFakeChoice.Create;
  Parts.ParameterName := TFakeText.Create;
  Parts.ParameterType := TFakeChoice.Create;
  Parts.DeleteButton := TFakeControl.Create;
  Parts.UpButton := TFakeControl.Create;
  Parts.DownButton := TFakeControl.Create;
  Parts.IsFunction := TFakeCheck.Create;
  Parts.ReturnType := TFakeChoice.Create;
  Parts.Visibility := TFakeChoice.Create;
  Parts.ClassMethod := TFakeCheck.Create;
  Parts.Kind := TFakeChoice.Create;
  Parts.Missing := TFakeText.Create;
  Parts.OK := TFakeControl.Create;
  TypeNames := NewStrings(['Double', 'TProduct']);
  Kinds := NewStrings(['Common', 'Virtual']);
  Binder := TModelEditorMethodDialogBinder.Create(Parts);
  try
    Binder.Load(AddLineValues, TypeNames, Kinds);
    Assert.AreEqual(2, Grid.RowCount, 'a row per parameter');
    Assert.AreEqual('AQuantity', Grid.Cell(1, 1), 'the names in the second column');
    Assert.AreEqual('Double', Grid.Cell(2, 1), 'the types in the third');
    Assert.AreEqual(0, Grid.Row, 'the first selected');
    Assert.AreEqual('AProduct', Parts.ParameterName.Text, 'its fields');
    Assert.IsFalse(Parts.UpButton.Enabled, 'the first does not move up');
    Assert.IsTrue(Parts.ReturnType.Enabled, 'the return type of a function');
    Binder.ParameterSelected(1);
    Assert.AreEqual('Double', Parts.ParameterType.Text, 'the fields of the parameter selected');
    Parts.Keyword.ItemIndex := Ord(pkConst);
    Binder.ParameterChanged;
    Assert.AreEqual('const', Grid.Cell(0, 1), 'a field changed shows in the grid');
    Binder.AddParameter;
    Assert.AreEqual(3, Grid.RowCount, 'a row added');
    Assert.AreEqual(2, Grid.Row, 'the new parameter selected');
    Assert.AreEqual('NewParameter', Parts.ParameterName.Text, 'with its name in the field');
    Parts.ParameterName.Text := '';
    Binder.ParameterChanged;
    Assert.AreEqual('Parameter 3 of the method AddLine needs a name', Parts.Missing.Text, 'what the values lack');
    Assert.IsFalse(Parts.OK.Enabled, 'no OK then');
    Binder.DeleteParameter;
    Assert.AreEqual(2, Grid.RowCount, 'the row deleted');
    Assert.IsTrue(Parts.OK.Enabled, 'OK again');
    Binder.ParameterSelected(5);
    Assert.AreEqual(1, Binder.ParameterIndex, 'a row that is no parameter changes nothing');
    Parts.IsFunction.Checked := False;
    Binder.Changed;
    Assert.IsFalse(Parts.ReturnType.Enabled, 'no return type for a procedure');
    Values := Binder.Values;
    Assert.AreEqual('', Values.ReturnType, 'none given back');
    Assert.AreEqual('Common', Values.Kind, 'the kind read');
  finally
    Binder.Free;
    Kinds.Free;
    TypeNames.Free;
  end;
end;

procedure TTestBoldModelEditorDialogBinding.TestTheSettingsBinderReadsItsControls;
var
  Parts: TModelEditorSettingsDialogControls;
  Settings: TModelEditorSettings;
  Binder: TModelEditorSettingsDialogBinder;
begin
  Parts.FavoriteModel := TFakeText.Create;
  Parts.OpenAtStart := TFakeCheck.Create;
  Parts.Style := TFakeChoice.Create;
  Settings := TModelEditorSettings.Create('');
  Binder := TModelEditorSettingsDialogBinder.Create(Parts);
  try
    Settings.FavoriteModel := ExpandFileName('Invoicing.bld');
    Binder.Load(Settings, '');
    Assert.AreEqual(Settings.FavoriteModel, Parts.FavoriteModel.Text, 'the favorite shown');
    Assert.IsFalse(Parts.OpenAtStart.Checked, 'not opened at start');
    Assert.AreEqual(2, TFakeChoice(Parts.Style).Items.Count, 'the styles listed');
    Assert.IsTrue(Parts.Style.ItemIndex = Ord(msLight), 'the light style shown');
    Parts.FavoriteModel.Text := ' Demo.bld ';
    Parts.OpenAtStart.Checked := True;
    Parts.Style.ItemIndex := Ord(msDark);
    Binder.SaveTo(Settings);
    Assert.AreEqual(ExpandFileName('Demo.bld'), Settings.FavoriteModel, 'the typed favorite as a full path');
    Assert.IsTrue(Settings.OpenFavoriteAtStart, 'opened at start');
    Assert.IsTrue(Settings.Style = msDark, 'the dark style chosen');
  finally
    Binder.Free;
    Settings.Free;
  end;
end;

procedure TTestBoldModelEditorDialogBinding.TestTheSettingsBinderWithoutAStyleBoxKeepsTheStyle;
var
  Parts: TModelEditorSettingsDialogControls;
  Settings: TModelEditorSettings;
  Binder: TModelEditorSettingsDialogBinder;
begin
  Parts.FavoriteModel := TFakeText.Create;
  Parts.OpenAtStart := TFakeCheck.Create;
  Parts.Style := nil;
  Settings := TModelEditorSettings.Create('');
  Binder := TModelEditorSettingsDialogBinder.Create(Parts);
  try
    Settings.Style := msDark;
    Binder.Load(Settings, '');
    Binder.SaveTo(Settings);
    Assert.IsTrue(Settings.Style = msDark, 'still dark');
  finally
    Binder.Free;
    Settings.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorDialogBinding);

end.
