{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit Test.BoldModelEditorDialogModels;

{ Tests of the models of the dialogs that the model editor's LCL and FMX
  clients share (#144): what each dialog offers, enables and says, and the
  values it gives back. The models need no model file and no data module:
  they are created with values as the data module gives them. The same
  source for the Delphi (DUnitX) and the Free Pascal (FPCUnit) test
  programs. }

interface

uses
  Classes,
  BoldTestFramework,
  BoldModelEditorData;

type
  TTestBoldModelEditorDialogModels = class(TBoldTestCase)
  published
    // The class dialog: the superclasses to pick, "(none)" for none, and the
    // root class, which has none to pick
    procedure TestTheClassDialogOffersTheSuperclasses;
    procedure TestTheRootClassHasNoSuperclassToPick;
    // The attribute dialog: persistent and derived exclude each other when
    // one is set, not as read
    procedure TestPersistentAndDerivedExcludeEachOther;
    procedure TestADerivedAttributeWithoutOclIsDerivedInCode;
    procedure TestTheAttributeDialogGivesItsValuesBack;
    // The association dialog: the captions and the classes of the OCL editor
    // follow the other class
    procedure TestTheAssociationDialogFollowsTheOtherClass;
    procedure TestTheAssociationDialogGivesItsValuesBack;
    // The method dialog: the parameters edited one at a time, and what the
    // values lack
    procedure TestTheMethodDialogEditsTheParameters;
    procedure TestAProcedureHasNoReturnType;
    // The settings dialog gives the favorite model back as a full path
    procedure TestTheSettingsDialogGivesAFullPath;
    // The style box lists Light and Dark in the order of TModelEditorStyle;
    // no item keeps the style (#147)
    procedure TestTheSettingsDialogChoosesTheStyle;
  end;

{ Values as the data module gives them, also for the tests of the dialogs'
  binders (Test.BoldModelEditorDialogBinding) }

{ A list of ANames; the caller frees it }
function NewStrings(const ANames: array of string): TStringList;
{ A persistent, not abstract class }
function ClassValues(const AName, ASuperclass: string): TModelEditorClassValues;
{ A String attribute }
function AttributeValues(const AName: string; APersistent, ADerived: Boolean;
  const ADerivationOCL: string): TModelEditorAttributeValues;
{ A navigable role without aggregation and derivation }
function EndValues(const ARoleName, AMultiplicity: string): TModelEditorAssociationEndValues;
{ InvoiceLines seen from Invoice: the role Lines to InvoiceLine, Invoice back }
function InvoiceLinesValues: TModelEditorAssociationValues;
{ AddLine(AProduct: TProduct; AQuantity: Double): TInvoiceLine of Invoice }
function AddLineValues: TModelEditorMethodValues;

implementation

uses
  SysUtils,
  BoldUMLTypes,
  BoldModelEditorSettings,
  BoldModelEditorDialogModels;

function NewStrings(const ANames: array of string): TStringList;
var
  i: Integer;
begin
  Result := TStringList.Create;
  for i := Low(ANames) to High(ANames) do
    Result.Add(ANames[i]);
end;

function ClassValues(const AName, ASuperclass: string): TModelEditorClassValues;
begin
  Result.Name := AName;
  Result.Superclass := ASuperclass;
  Result.Persistent := True;
  Result.Abstract := False;
end;

function AttributeValues(const AName: string; APersistent, ADerived: Boolean;
  const ADerivationOCL: string): TModelEditorAttributeValues;
begin
  Result.Name := AName;
  Result.TypeName := 'String';
  Result.Persistent := APersistent;
  Result.Derived := ADerived;
  Result.DerivationOCL := ADerivationOCL;
end;

function EndValues(const ARoleName, AMultiplicity: string): TModelEditorAssociationEndValues;
begin
  Result.RoleName := ARoleName;
  Result.Multiplicity := AMultiplicity;
  Result.Navigable := True;
  Result.Aggregation := akNone;
  Result.DerivationOCL := '';
end;

function InvoiceLinesValues: TModelEditorAssociationValues;
begin
  Result.Name := 'InvoiceLines';
  Result.OtherClass := 'InvoiceLine';
  Result.Derived := False;
  Result.Other := EndValues('Lines', '*');
  Result.Own := EndValues('Invoice', '1');
end;

function AddLineValues: TModelEditorMethodValues;
begin
  Result.Name := 'AddLine';
  SetLength(Result.Parameters, 2);
  Result.Parameters[0].Keyword := pkNone;
  Result.Parameters[0].Name := 'AProduct';
  Result.Parameters[0].TypeName := 'TProduct';
  Result.Parameters[1].Keyword := pkNone;
  Result.Parameters[1].Name := 'AQuantity';
  Result.Parameters[1].TypeName := 'Double';
  Result.IsFunction := True;
  Result.ReturnType := 'TInvoiceLine';
  Result.Visibility := vkPublic;
  Result.ClassMethod := False;
  Result.Kind := 'Common';
end;

{ TTestBoldModelEditorDialogModels }

procedure TTestBoldModelEditorDialogModels.TestTheClassDialogOffersTheSuperclasses;
var
  Names: TStringList;
  Model: TModelEditorClassDialogModel;
begin
  Names := NewStrings(['', 'Party', 'Invoice']);
  Model := TModelEditorClassDialogModel.Create(ClassValues('Customer', 'Party'), Names);
  try
    Assert.AreEqual(3, Model.SuperclassItems.Count, 'the superclasses offered');
    Assert.AreEqual('(none)', Model.SuperclassItems[0], 'none as (none)');
    Assert.IsTrue(Model.CanPickSuperclass, 'one to pick');
    Assert.AreEqual(1, Model.SuperclassIndex, 'the superclass of the class');
    Model.SuperclassIndex := 0;
    Assert.AreEqual('', Model.Values.Superclass, '(none) is no superclass');
    Model.SuperclassIndex := 2;
    Model.Name := '  Client ';
    Assert.AreEqual('Invoice', Model.Values.Superclass, 'the superclass picked');
    Assert.AreEqual('Client', Model.Values.Name, 'the name trimmed');
    Assert.IsTrue(Model.CanOK, 'OK for a class with a name');
    Model.Name := ' ';
    Assert.IsFalse(Model.CanOK, 'not for one without');
  finally
    Model.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestTheRootClassHasNoSuperclassToPick;
var
  Names: TStringList;
  Model: TModelEditorClassDialogModel;
begin
  Names := NewStrings([]);
  Model := TModelEditorClassDialogModel.Create(ClassValues('InvoicingRoot', ''), Names);
  try
    Assert.IsFalse(Model.CanPickSuperclass, 'nothing to pick');
    Assert.AreEqual(1, Model.SuperclassItems.Count, 'only its own superclass');
    Assert.AreEqual('(none)', Model.SuperclassItems[Model.SuperclassIndex], 'which is none');
    Assert.AreEqual('', Model.Values.Superclass, 'and stays none');
  finally
    Model.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestPersistentAndDerivedExcludeEachOther;
var
  Names: TStringList;
  Model: TModelEditorAttributeDialogModel;
begin
  Names := NewStrings(['String', 'Integer']);
  Model := TModelEditorAttributeDialogModel.Create('Invoice', AttributeValues('Total', True, True, ''), Names, False);
  try
    Assert.IsTrue(Model.Persistent and Model.Derived, 'as read, both');
    Model.Persistent := True;
    Assert.IsTrue(Model.Derived, 'a box shown as it is changes nothing');
    Model.Derived := False;
    Model.Derived := True;
    Assert.IsFalse(Model.Persistent, 'derived is not persistent');
    Model.Persistent := True;
    Assert.IsFalse(Model.Derived, 'persistent is not derived');
    Assert.AreEqual(2, Model.TypeNames.Count, 'the types offered');
  finally
    Model.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestADerivedAttributeWithoutOclIsDerivedInCode;
var
  Names: TStringList;
  Model: TModelEditorAttributeDialogModel;
begin
  Names := NewStrings(['String']);
  Model := TModelEditorAttributeDialogModel.Create('Address', AttributeValues('AsText', False, True, 'street'),
    Names, True);
  try
    Assert.AreEqual('Address', Model.OclClass, 'the OCL editor checks in the class of the attribute');
    Assert.IsTrue(Model.CanEditDerivation, 'a derived attribute has a derivation');
    Assert.IsTrue(Model.CanUseOclEditor, 'edited with the OCL editor');
    Assert.IsFalse(Model.IsDerivedInCode, 'derived in OCL');
    Model.Derivation := ' ';
    Assert.IsTrue(Model.IsDerivedInCode, 'without OCL, in Delphi code');
    Assert.Contains(Model.DerivedInCodeNote, '_AsText_DeriveAndSubscribe', 'by the method the note names');
    Model.Derived := False;
    Assert.IsFalse(Model.CanEditDerivation or Model.CanUseOclEditor or Model.IsDerivedInCode,
      'an attribute that is not derived has no derivation');
  finally
    Model.Free;
  end;
  Model := TModelEditorAttributeDialogModel.Create('Address', AttributeValues('AsText', False, True, ''), Names, False);
  try
    Assert.IsFalse(Model.CanUseOclEditor, 'no OCL editor without one');
  finally
    Model.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestTheAttributeDialogGivesItsValuesBack;
var
  Names: TStringList;
  Model: TModelEditorAttributeDialogModel;
  Values: TModelEditorAttributeValues;
begin
  Names := NewStrings(['String']);
  Model := TModelEditorAttributeDialogModel.Create('Invoice', AttributeValues('Note', False, True, 'a'#13#10'b'),
    Names, False);
  try
    Model.Name := ' Remark ';
    Model.TypeName := ' Text ';
    Model.Derivation := 'a'#10'b';
    Values := Model.Values;
    Assert.AreEqual('Remark', Values.Name, 'the name trimmed');
    Assert.AreEqual('Text', Values.TypeName, 'the type trimmed');
    Assert.AreEqual('a'#13#10'b', Values.DerivationOCL, 'a derivation with other line breaks only is as given');
    Assert.IsTrue(Model.CanOK, 'OK with a name and a type');
    Model.TypeName := '';
    Assert.IsFalse(Model.CanOK, 'not without a type');
  finally
    Model.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestTheAssociationDialogFollowsTheOtherClass;
var
  Names: TStringList;
  Model: TModelEditorAssociationDialogModel;
begin
  Names := NewStrings(['Invoice', 'InvoiceLine', 'Payment']);
  Model := TModelEditorAssociationDialogModel.Create('Invoice', InvoiceLinesValues, Names, True);
  try
    Assert.AreEqual('InvoiceLine', Model.OtherClassName, 'the other class');
    Assert.AreEqual('From Invoice to InvoiceLine', Model.OtherCaption, 'the role the class navigates');
    Assert.AreEqual('From InvoiceLine to Invoice', Model.OwnCaption, 'the role back');
    Assert.AreEqual('Invoice', Model.OclClass(Model.Other), 'Other is derived in the class');
    Assert.AreEqual('InvoiceLine', Model.OclClass(Model.Own), 'Own in the other class');
    Assert.IsFalse(Model.CanEditDerivations or Model.CanUseOclEditor(Model.Other),
      'an association that is not derived has no derivations');
    Model.Derived := True;
    Assert.IsTrue(Model.CanEditDerivations and Model.CanUseOclEditor(Model.Own), 'a derived one has');
    Assert.IsTrue(Model.IsDerivedInCode(Model.Own), 'a role without a derivation is derived in Delphi code');
    Assert.Contains(Model.Own.DerivedInCodeNote, '_Invoice_DeriveAndSubscribe', 'by the method the note names');
    Assert.IsTrue(Model.CanOK, 'OK with the names and an other class');
    Model.OtherClassIndex := -1;
    Assert.AreEqual('', Model.OtherClassName, 'no other class chosen');
    Assert.IsFalse(Model.CanUseOclEditor(Model.Own), 'no class to derive the role back in');
    Assert.IsTrue(Model.CanUseOclEditor(Model.Other), 'the role is still derived in the class');
    Assert.IsFalse(Model.CanOK, 'no OK without an other class');
    Model.OtherClassIndex := 2;
    Assert.AreEqual('From Payment to Invoice', Model.OwnCaption, 'the captions follow the other class');
    Model.Own.RoleName := ' ';
    Assert.IsFalse(Model.CanOK, 'no OK without a role name');
  finally
    Model.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestTheAssociationDialogGivesItsValuesBack;
var
  Names: TStringList;
  Model: TModelEditorAssociationDialogModel;
  Values: TModelEditorAssociationValues;
begin
  Names := NewStrings(['Invoice', 'InvoiceLine', 'Payment']);
  Model := TModelEditorAssociationDialogModel.Create('Invoice', InvoiceLinesValues, Names, False);
  try
    Assert.AreEqual(5, Model.Multiplicities.Count, 'the multiplicities offered');
    Assert.AreEqual('composite', Model.Aggregations[Ord(akComposite)], 'the aggregations in their order');
    Assert.AreEqual(Ord(akNone), Model.Other.AggregationIndex, 'the aggregation of the role');
    Model.Other.RoleName := ' Items ';
    Model.Other.Multiplicity := ' 1..* ';
    Model.Other.AggregationIndex := Ord(akComposite);
    Model.OtherClassIndex := 2;
    Values := Model.Values;
    Assert.AreEqual('Items', Values.Other.RoleName, 'the role name trimmed');
    Assert.AreEqual('1..*', Values.Other.Multiplicity, 'the multiplicity trimmed');
    Assert.AreEqual(Ord(akComposite), Ord(Values.Other.Aggregation), 'the aggregation');
    Assert.AreEqual('Payment', Values.OtherClass, 'the other class chosen');
    Model.OtherClassIndex := -1;
    Assert.AreEqual('InvoiceLine', Model.Values.OtherClass, 'none chosen: the one given');
  finally
    Model.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestTheMethodDialogEditsTheParameters;
var
  TypeNames, Kinds: TStringList;
  Model: TModelEditorMethodDialogModel;
  Values: TModelEditorMethodValues;
begin
  TypeNames := NewStrings(['String', 'TProduct']);
  Kinds := NewStrings(['Common', 'Virtual']);
  Model := TModelEditorMethodDialogModel.Create(AddLineValues, TypeNames, Kinds);
  try
    Assert.AreEqual('(none)', Model.Keywords[Ord(pkNone)], 'no keyword as (none)');
    Assert.AreEqual('public', Model.Visibilities[Ord(vkPublic)], 'the visibilities in their order');
    Assert.AreEqual(2, Model.ParameterCount, 'the parameters');
    Assert.AreEqual(0, Model.ParameterIndex, 'the first selected');
    Assert.IsFalse(Model.CanMoveUp, 'the first does not move up');
    Assert.IsTrue(Model.CanMoveDown, 'but down');
    Model.SelectParameter(1);
    Model.SetParameterKeyword(Ord(pkConst));
    Assert.AreEqual('const', Model.KeywordText(1), 'what the grid shows of the keyword');
    Assert.AreEqual('', Model.KeywordText(0), 'and of none');
    Model.AddParameter;
    Assert.AreEqual(2, Model.ParameterIndex, 'a new parameter after the others, selected');
    Assert.AreEqual('NewParameter', Model.Parameters[2].Name, 'with a new name');
    Model.SetParameterName('');
    Assert.AreEqual('Parameter 3 of the method AddLine needs a name', Model.Missing, 'what the values lack');
    Assert.IsFalse(Model.CanOK, 'no OK then');
    Model.SetParameterName(' ANote ');
    Assert.IsTrue(Model.CanOK, 'OK with a name');
    Model.MoveParameter(-1);
    Assert.AreEqual(1, Model.ParameterIndex, 'moved up, still selected');
    Values := Model.Values;
    Assert.AreEqual('ANote', Values.Parameters[1].Name, 'before AQuantity, trimmed');
    Assert.AreEqual('AQuantity', Values.Parameters[2].Name, 'AQuantity after it');
    Model.DeleteParameter;
    Assert.AreEqual(2, Model.ParameterCount, 'deleted');
    Assert.AreEqual('AQuantity', Model.Parameters[Model.ParameterIndex].Name, 'the one in its place selected');
    Model.SelectParameter(5);
    Assert.AreEqual(1, Model.ParameterIndex, 'the nearest one for one that is not there');
  finally
    Model.Free;
    Kinds.Free;
    TypeNames.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestAProcedureHasNoReturnType;
var
  TypeNames, Kinds: TStringList;
  Model: TModelEditorMethodDialogModel;
  Values: TModelEditorMethodValues;
begin
  TypeNames := NewStrings(['String']);
  Kinds := NewStrings(['Common', 'Virtual']);
  Values := AddLineValues;
  SetLength(Values.Parameters, 0);
  Model := TModelEditorMethodDialogModel.Create(Values, TypeNames, Kinds);
  try
    Assert.IsFalse(Model.HasParameter, 'no parameter to select');
    Model.DeleteParameter;
    Model.SetParameterName('X');
    Assert.AreEqual(0, Model.ParameterCount, 'nor to change');
    Assert.IsTrue(Model.CanChooseReturnType, 'a function has a return type');
    Model.IsFunction := False;
    Model.KindIndex := 1;
    Values := Model.Values;
    Assert.IsFalse(Model.CanChooseReturnType, 'a procedure has none');
    Assert.AreEqual('', Values.ReturnType, 'and gives none back');
    Assert.AreEqual('Virtual', Values.Kind, 'the kind picked');
    Assert.AreEqual('', Model.Missing, 'it lacks nothing');
  finally
    Model.Free;
    Kinds.Free;
    TypeNames.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestTheSettingsDialogChoosesTheStyle;
var
  Settings: TModelEditorSettings;
  Model: TModelEditorSettingsDialogModel;
begin
  // Not saved: the name of its file is never used
  Settings := TModelEditorSettings.Create('BoldDraft.ini');
  try
    Settings.Style := msDark;
    Model := TModelEditorSettingsDialogModel.Create(Settings, '');
    try
      Assert.AreEqual(2, Model.Styles.Count, 'two styles');
      Assert.AreEqual(sModelEditorStyleLight, Model.Styles[Ord(msLight)], 'Light');
      Assert.AreEqual(sModelEditorStyleDark, Model.Styles[Ord(msDark)], 'Dark');
      Assert.IsTrue(Model.StyleIndex = Ord(msDark), 'the dark style chosen');
      Model.StyleIndex := Ord(msLight);
      Model.SaveTo(Settings);
      Assert.IsTrue(Settings.Style = msLight, 'now light');
      Settings.Style := msDark;
      Model.StyleIndex := -1;
      Model.SaveTo(Settings);
      Assert.IsTrue(Settings.Style = msDark, 'no item keeps it');
    finally
      Model.Free;
    end;
  finally
    Settings.Free;
  end;
end;

procedure TTestBoldModelEditorDialogModels.TestTheSettingsDialogGivesAFullPath;
var
  Settings: TModelEditorSettings;
  Model: TModelEditorSettingsDialogModel;
begin
  // Not saved: the name of its file is never used
  Settings := TModelEditorSettings.Create('BoldDraft.ini');
  try
    Settings.FavoriteModel := 'Invoicing.bld';
    Settings.OpenFavoriteAtStart := True;
    Model := TModelEditorSettingsDialogModel.Create(Settings, '');
    try
      Assert.AreEqual('Invoicing.bld', Model.FavoriteModel, 'the favorite model');
      Assert.IsTrue(Model.OpenAtStart, 'opened at start');
      Model.FavoriteModel := ' Model.bld ';
      Model.OpenAtStart := False;
      Model.SaveTo(Settings);
      Assert.AreEqual(ExpandFileName('Model.bld'), Settings.FavoriteModel, 'as a full path');
      Assert.IsFalse(Settings.OpenFavoriteAtStart, 'not opened at start');
      Model.FavoriteModel := ' ';
      Model.SaveTo(Settings);
      Assert.AreEqual('', Settings.FavoriteModel, 'none');
    finally
      Model.Free;
    end;
  finally
    Settings.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorDialogModels);

end.
