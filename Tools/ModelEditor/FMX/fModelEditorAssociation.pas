unit fModelEditorAssociation;

{ The association dialog of the standalone model editor's FMX client (#128),
  the twin of the LCL client's: an association seen from the selected class.
  Its name, the class at the other end, whether it is derived, and a box per
  direction: the role the class navigates to the other class (Other) and the
  role the other class navigates back (Own), each with its multiplicity
  (picked or typed), whether it is navigable, its aggregation and, for a
  derived association, its derivation. A derivation is typed, or edited with
  Bold's OCL editor through OnEditOcl in the class that navigates the role;
  when it is empty a note under it says that the role is derived in Delphi
  code. It edits the values the shared data module gives (AssociationValues,
  NewAssociationValues); the client gives them back to ApplyAssociationValues
  or AddAssociation. OK is enabled while the association and both roles have
  a name and an other class is chosen. }

interface

uses
  System.SysUtils,
  System.Classes,
  System.UITypes,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.StdCtrls,
  FMX.Edit,
  FMX.ComboEdit,
  FMX.ListBox,
  FMX.Memo,
  FMX.Memo.Types,
  FMX.ScrollBox,
  FMX.Controls.Presentation,
  BoldUMLTypes,
  BoldModelEditorData;

type
  TfrmModelEditorAssociation = class(TForm)
    lblName: TLabel;
    edtName: TEdit;
    lblOtherClass: TLabel;
    cbOtherClass: TComboBox;
    chkDerived: TCheckBox;
    gbOther: TGroupBox;
    lblOtherRole: TLabel;
    edtOtherRole: TEdit;
    lblOtherMultiplicity: TLabel;
    cbOtherMultiplicity: TComboEdit;
    chkOtherNavigable: TCheckBox;
    lblOtherAggregation: TLabel;
    cbOtherAggregation: TComboBox;
    lblOtherDerivation: TLabel;
    memOtherDerivation: TMemo;
    btnOtherDerivation: TButton;
    lblOtherDerivedInCode: TLabel;
    gbOwn: TGroupBox;
    lblOwnRole: TLabel;
    edtOwnRole: TEdit;
    lblOwnMultiplicity: TLabel;
    cbOwnMultiplicity: TComboEdit;
    chkOwnNavigable: TCheckBox;
    lblOwnAggregation: TLabel;
    cbOwnAggregation: TComboBox;
    lblOwnDerivation: TLabel;
    memOwnDerivation: TMemo;
    btnOwnDerivation: TButton;
    lblOwnDerivedInCode: TLabel;
    btnOK: TButton;
    btnCancel: TButton;
    procedure ValuesChange(Sender: TObject);
    procedure btnOtherDerivationClick(Sender: TObject);
    procedure btnOwnDerivationClick(Sender: TObject);
    // A typed beginning of a multiplicity is completed ignoring case
    procedure TypeBoxTyping(Sender: TObject);
  private
    FClassName: string;
    // The derivations as given, kept when only their line breaks change
    FOtherDerivation: string;
    FOwnDerivation: string;
    FOnEditOcl: TModelEditorEditOclEvent;
    procedure EditDerivation(const AClassName: string; AMemo: TMemo);
  public
    { The class chosen in the other class box, empty when none is }
    function OtherClassName: string;
    { AClassName is the selected class, AClassNames the classes the other
      class box offers }
    procedure LoadValues(const AClassName: string; const AValues: TModelEditorAssociationValues;
      AClassNames: TStrings);
    procedure SaveValues(var AValues: TModelEditorAssociationValues);
    property OnEditOcl: TModelEditorEditOclEvent read FOnEditOcl write FOnEditOcl;
  end;

{ Shows the dialog with AValues of an association of the class AClassName and
  the classes AClassNames; True with the changed values when the user
  presses OK }
function EditAssociationValues(const ACaption, AClassName: string; AClassNames: TStrings;
  AOnEditOcl: TModelEditorEditOclEvent; var AValues: TModelEditorAssociationValues): Boolean;

implementation

{$R *.fmx}

uses
  ModelEditorAutoCompleteFMX;

resourcestring
  sFromTo = 'From %s to %s';
  sAggregationNone = 'none';
  sAggregationAggregate = 'aggregate';
  sAggregationComposite = 'composite';
  sEditDerivationHint = 'Edit the derivation with the OCL editor, in the class that navigates the role';

const
  cMultiplicities: array[0..4] of string = ('0..1', '1', '0..*', '1..*', '*');

procedure FillEnd(AMultiplicity: TComboEdit; AAggregation: TComboBox; ANavigable: TCheckBox; ARole: TEdit;
  const AValues: TModelEditorAssociationEndValues);
var
  i: Integer;
begin
  ARole.Text := AValues.RoleName;
  AMultiplicity.Items.Clear;
  for i := Low(cMultiplicities) to High(cMultiplicities) do
    AMultiplicity.Items.Add(cMultiplicities[i]);
  AMultiplicity.Text := AValues.Multiplicity;
  ANavigable.IsChecked := AValues.Navigable;
  // In the order of TAggregationKind
  AAggregation.Items.Clear;
  AAggregation.Items.Add(sAggregationNone);
  AAggregation.Items.Add(sAggregationAggregate);
  AAggregation.Items.Add(sAggregationComposite);
  AAggregation.ItemIndex := Ord(AValues.Aggregation);
end;

procedure ReadEnd(AMultiplicity: TComboEdit; AAggregation: TComboBox; ANavigable: TCheckBox; ARole: TEdit;
  var AValues: TModelEditorAssociationEndValues);
begin
  AValues.RoleName := Trim(ARole.Text);
  AValues.Multiplicity := Trim(AMultiplicity.Text);
  AValues.Navigable := ANavigable.IsChecked;
  if AAggregation.ItemIndex >= 0 then
    AValues.Aggregation := TAggregationKind(AAggregation.ItemIndex)
  else
    AValues.Aggregation := akNone;
end;

function TfrmModelEditorAssociation.OtherClassName: string;
begin
  if cbOtherClass.ItemIndex >= 0 then
    Result := cbOtherClass.Items[cbOtherClass.ItemIndex]
  else
    Result := '';
end;

procedure TfrmModelEditorAssociation.LoadValues(const AClassName: string;
  const AValues: TModelEditorAssociationValues; AClassNames: TStrings);
begin
  FClassName := AClassName;
  FOtherDerivation := AValues.Other.DerivationOCL;
  FOwnDerivation := AValues.Own.DerivationOCL;
  btnOtherDerivation.Hint := sEditDerivationHint;
  btnOtherDerivation.ShowHint := True;
  btnOwnDerivation.Hint := sEditDerivationHint;
  btnOwnDerivation.ShowHint := True;
  edtName.Text := AValues.Name;
  cbOtherClass.Items.Assign(AClassNames);
  cbOtherClass.ItemIndex := cbOtherClass.Items.IndexOf(AValues.OtherClass);
  chkDerived.IsChecked := AValues.Derived;
  FillEnd(cbOtherMultiplicity, cbOtherAggregation, chkOtherNavigable, edtOtherRole, AValues.Other);
  FillEnd(cbOwnMultiplicity, cbOwnAggregation, chkOwnNavigable, edtOwnRole, AValues.Own);
  memOtherDerivation.Text := AValues.Other.DerivationOCL;
  memOwnDerivation.Text := AValues.Own.DerivationOCL;
  ValuesChange(edtName);
end;

procedure TfrmModelEditorAssociation.SaveValues(var AValues: TModelEditorAssociationValues);
begin
  AValues.Name := Trim(edtName.Text);
  if cbOtherClass.ItemIndex >= 0 then
    AValues.OtherClass := OtherClassName;
  AValues.Derived := chkDerived.IsChecked;
  ReadEnd(cbOtherMultiplicity, cbOtherAggregation, chkOtherNavigable, edtOtherRole, AValues.Other);
  ReadEnd(cbOwnMultiplicity, cbOwnAggregation, chkOwnNavigable, edtOwnRole, AValues.Own);
  AValues.Other.DerivationOCL := ModelEditorExpressionText(memOtherDerivation.Text, FOtherDerivation);
  AValues.Own.DerivationOCL := ModelEditorExpressionText(memOwnDerivation.Text, FOwnDerivation);
end;

procedure TfrmModelEditorAssociation.EditDerivation(const AClassName: string; AMemo: TMemo);
var
  Expression: string;
begin
  Expression := AMemo.Text;
  if Assigned(FOnEditOcl) and FOnEditOcl(AClassName, Expression) then
  begin
    AMemo.Text := Expression;
    ValuesChange(AMemo);
  end;
end;

procedure TfrmModelEditorAssociation.btnOtherDerivationClick(Sender: TObject);
begin
  // The role Other is navigated by the selected class
  EditDerivation(FClassName, memOtherDerivation);
end;

procedure TfrmModelEditorAssociation.btnOwnDerivationClick(Sender: TObject);
begin
  // The role Own is navigated by the other class, as the dialog has it now
  EditDerivation(OtherClassName, memOwnDerivation);
end;

procedure TfrmModelEditorAssociation.ValuesChange(Sender: TObject);
begin
  gbOther.Text := Format(sFromTo, [FClassName, OtherClassName]);
  gbOwn.Text := Format(sFromTo, [OtherClassName, FClassName]);
  memOtherDerivation.Enabled := chkDerived.IsChecked;
  memOwnDerivation.Enabled := chkDerived.IsChecked;
  btnOtherDerivation.Enabled := chkDerived.IsChecked and Assigned(FOnEditOcl);
  btnOwnDerivation.Enabled := chkDerived.IsChecked and Assigned(FOnEditOcl) and (OtherClassName <> '');
  lblOtherDerivedInCode.Text := ModelEditorDerivedInCodeNote(Trim(edtOtherRole.Text));
  lblOtherDerivedInCode.Visible := chkDerived.IsChecked and (Trim(memOtherDerivation.Text) = '');
  lblOwnDerivedInCode.Text := ModelEditorDerivedInCodeNote(Trim(edtOwnRole.Text));
  lblOwnDerivedInCode.Visible := chkDerived.IsChecked and (Trim(memOwnDerivation.Text) = '');
  btnOK.Enabled := (Trim(edtName.Text) <> '') and (OtherClassName <> '') and
    (Trim(edtOtherRole.Text) <> '') and (Trim(edtOwnRole.Text) <> '');
end;

procedure TfrmModelEditorAssociation.TypeBoxTyping(Sender: TObject);
begin
  ModelEditorCompleteIgnoringCase(Sender as TComboEdit);
end;

function EditAssociationValues(const ACaption, AClassName: string; AClassNames: TStrings;
  AOnEditOcl: TModelEditorEditOclEvent; var AValues: TModelEditorAssociationValues): Boolean;
var
  Dialog: TfrmModelEditorAssociation;
begin
  Dialog := TfrmModelEditorAssociation.Create(nil);
  try
    Dialog.Caption := ACaption;
    Dialog.OnEditOcl := AOnEditOcl;
    Dialog.LoadValues(AClassName, AValues, AClassNames);
    Result := Dialog.ShowModal = mrOk;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
