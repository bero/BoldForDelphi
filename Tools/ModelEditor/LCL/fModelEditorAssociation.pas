{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit fModelEditorAssociation;

{ The association dialog of the standalone model editor's LCL client (#128):
  an association seen from the selected class. Its name, the class at the
  other end, whether it is derived, and a box per direction: the role the
  class navigates to the other class (Other) and the role the other class
  navigates back (Own), each with its multiplicity, whether it is navigable,
  its aggregation and, for a derived association, its derivation. A
  derivation is typed, or edited with Bold's OCL editor through OnEditOcl in
  the class that navigates the role; when it is empty a note under it says
  that the role is derived in Delphi code. The multiplicity is picked or typed. It
  edits the values the shared data module gives (AssociationValues,
  NewAssociationValues); the client gives them back to ApplyAssociationValues
  or AddAssociation. OK is enabled while the association and both roles have
  a name and an other class is chosen. }

interface

uses
  SysUtils,
  Classes,
  Forms,
  Controls,
  StdCtrls,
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
    cbOtherMultiplicity: TComboBox;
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
    cbOwnMultiplicity: TComboBox;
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
  private
    FClassName: string;
    // The derivations as given, kept when only their line breaks change
    FOtherDerivation: string;
    FOwnDerivation: string;
    FOnEditOcl: TModelEditorEditOclEvent;
    function OtherClassName: string;
    procedure EditDerivation(const AClassName: string; AMemo: TMemo);
  public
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

{$R *.lfm}

resourcestring
  sFromTo = 'From %s to %s';
  sAggregationNone = 'none';
  sAggregationAggregate = 'aggregate';
  sAggregationComposite = 'composite';

const
  cMultiplicities: array[0..4] of string = ('0..1', '1', '0..*', '1..*', '*');

procedure FillEnd(AMultiplicity, AAggregation: TComboBox; ANavigable: TCheckBox; ARole: TEdit;
  const AValues: TModelEditorAssociationEndValues);
var
  i: Integer;
begin
  ARole.Text := AValues.RoleName;
  AMultiplicity.Items.Clear;
  for i := Low(cMultiplicities) to High(cMultiplicities) do
    AMultiplicity.Items.Add(cMultiplicities[i]);
  AMultiplicity.Text := AValues.Multiplicity;
  ANavigable.Checked := AValues.Navigable;
  // In the order of TAggregationKind
  AAggregation.Items.Clear;
  AAggregation.Items.Add(sAggregationNone);
  AAggregation.Items.Add(sAggregationAggregate);
  AAggregation.Items.Add(sAggregationComposite);
  AAggregation.ItemIndex := Ord(AValues.Aggregation);
end;

procedure ReadEnd(AMultiplicity, AAggregation: TComboBox; ANavigable: TCheckBox; ARole: TEdit;
  var AValues: TModelEditorAssociationEndValues);
begin
  AValues.RoleName := Trim(ARole.Text);
  AValues.Multiplicity := Trim(AMultiplicity.Text);
  AValues.Navigable := ANavigable.Checked;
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
  edtName.Text := AValues.Name;
  cbOtherClass.Items.Assign(AClassNames);
  cbOtherClass.ItemIndex := cbOtherClass.Items.IndexOf(AValues.OtherClass);
  chkDerived.Checked := AValues.Derived;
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
  AValues.Derived := chkDerived.Checked;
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
  gbOther.Caption := Format(sFromTo, [FClassName, OtherClassName]);
  gbOwn.Caption := Format(sFromTo, [OtherClassName, FClassName]);
  memOtherDerivation.Enabled := chkDerived.Checked;
  memOwnDerivation.Enabled := chkDerived.Checked;
  btnOtherDerivation.Enabled := chkDerived.Checked and Assigned(FOnEditOcl);
  btnOwnDerivation.Enabled := chkDerived.Checked and Assigned(FOnEditOcl) and (OtherClassName <> '');
  lblOtherDerivedInCode.Caption := ModelEditorDerivedInCodeNote(Trim(edtOtherRole.Text));
  lblOtherDerivedInCode.Visible := chkDerived.Checked and (Trim(memOtherDerivation.Text) = '');
  lblOwnDerivedInCode.Caption := ModelEditorDerivedInCodeNote(Trim(edtOwnRole.Text));
  lblOwnDerivedInCode.Visible := chkDerived.Checked and (Trim(memOwnDerivation.Text) = '');
  btnOK.Enabled := (Trim(edtName.Text) <> '') and (OtherClassName <> '') and
    (Trim(edtOtherRole.Text) <> '') and (Trim(edtOwnRole.Text) <> '');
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
    Result := Dialog.ShowModal = mrOK;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
