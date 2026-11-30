{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit fModelEditorAssociation;

{ The association dialog of the standalone model editor's LCL client (#128):
  an association seen from the selected class. Its name, the class at the
  other end, and a box per direction: the role the class navigates to the
  other class (Other) and the role the other class navigates back (Own),
  each with its multiplicity, whether it is navigable and its aggregation.
  The multiplicity is picked or typed. It edits the values the shared data
  module gives (AssociationValues, NewAssociationValues); the client gives
  them back to ApplyAssociationValues or AddAssociation. OK is enabled while
  the association and both roles have a name and an other class is chosen. }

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
    gbOther: TGroupBox;
    lblOtherRole: TLabel;
    edtOtherRole: TEdit;
    lblOtherMultiplicity: TLabel;
    cbOtherMultiplicity: TComboBox;
    chkOtherNavigable: TCheckBox;
    lblOtherAggregation: TLabel;
    cbOtherAggregation: TComboBox;
    gbOwn: TGroupBox;
    lblOwnRole: TLabel;
    edtOwnRole: TEdit;
    lblOwnMultiplicity: TLabel;
    cbOwnMultiplicity: TComboBox;
    chkOwnNavigable: TCheckBox;
    lblOwnAggregation: TLabel;
    cbOwnAggregation: TComboBox;
    btnOK: TButton;
    btnCancel: TButton;
    procedure ValuesChange(Sender: TObject);
  private
    FClassName: string;
    function OtherClassName: string;
  public
    { AClassName is the selected class, AClassNames the classes the other
      class box offers }
    procedure LoadValues(const AClassName: string; const AValues: TModelEditorAssociationValues;
      AClassNames: TStrings);
    procedure SaveValues(var AValues: TModelEditorAssociationValues);
  end;

{ Shows the dialog with AValues of an association of the class AClassName and
  the classes AClassNames; True with the changed values when the user
  presses OK }
function EditAssociationValues(const ACaption, AClassName: string; AClassNames: TStrings;
  var AValues: TModelEditorAssociationValues): Boolean;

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
  edtName.Text := AValues.Name;
  cbOtherClass.Items.Assign(AClassNames);
  cbOtherClass.ItemIndex := cbOtherClass.Items.IndexOf(AValues.OtherClass);
  FillEnd(cbOtherMultiplicity, cbOtherAggregation, chkOtherNavigable, edtOtherRole, AValues.Other);
  FillEnd(cbOwnMultiplicity, cbOwnAggregation, chkOwnNavigable, edtOwnRole, AValues.Own);
  ValuesChange(edtName);
end;

procedure TfrmModelEditorAssociation.SaveValues(var AValues: TModelEditorAssociationValues);
begin
  AValues.Name := Trim(edtName.Text);
  if cbOtherClass.ItemIndex >= 0 then
    AValues.OtherClass := OtherClassName;
  ReadEnd(cbOtherMultiplicity, cbOtherAggregation, chkOtherNavigable, edtOtherRole, AValues.Other);
  ReadEnd(cbOwnMultiplicity, cbOwnAggregation, chkOwnNavigable, edtOwnRole, AValues.Own);
end;

procedure TfrmModelEditorAssociation.ValuesChange(Sender: TObject);
begin
  gbOther.Caption := Format(sFromTo, [FClassName, OtherClassName]);
  gbOwn.Caption := Format(sFromTo, [OtherClassName, FClassName]);
  btnOK.Enabled := (Trim(edtName.Text) <> '') and (OtherClassName <> '') and
    (Trim(edtOtherRole.Text) <> '') and (Trim(edtOwnRole.Text) <> '');
end;

function EditAssociationValues(const ACaption, AClassName: string; AClassNames: TStrings;
  var AValues: TModelEditorAssociationValues): Boolean;
var
  Dialog: TfrmModelEditorAssociation;
begin
  Dialog := TfrmModelEditorAssociation.Create(nil);
  try
    Dialog.Caption := ACaption;
    Dialog.LoadValues(AClassName, AValues, AClassNames);
    Result := Dialog.ShowModal = mrOK;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
