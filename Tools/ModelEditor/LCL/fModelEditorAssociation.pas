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
  a name and an other class is chosen.
  What it shows and allows comes from TModelEditorAssociationDialogModel
  (../Core/BoldModelEditorDialogModels.pas), which the FMX client's dialog
  shares (#144). }

interface

uses
  SysUtils,
  Classes,
  Forms,
  Controls,
  StdCtrls,
  BoldModelEditorData,
  BoldModelEditorDialogModels;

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
    FModel: TModelEditorAssociationDialogModel;
    FLoading: Boolean;
    FOnEditOcl: TModelEditorEditOclEvent;
    procedure ReadControls;
    { Edits the derivation of the role AEnd, in the memo AMemo, with the OCL
      editor }
    procedure EditDerivation(AEnd: TModelEditorAssociationEndModel; AMemo: TMemo);
  public
    destructor Destroy; override;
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

procedure ShowEnd(AModel: TModelEditorAssociationDialogModel; AEnd: TModelEditorAssociationEndModel;
  AMultiplicity, AAggregation: TComboBox; ANavigable: TCheckBox; ARole: TEdit; ADerivation: TMemo);
begin
  ARole.Text := AEnd.RoleName;
  AMultiplicity.Items.Assign(AModel.Multiplicities);
  AMultiplicity.Text := AEnd.Multiplicity;
  ANavigable.Checked := AEnd.Navigable;
  AAggregation.Items.Assign(AModel.Aggregations);
  AAggregation.ItemIndex := AEnd.AggregationIndex;
  ADerivation.Text := AEnd.Derivation;
end;

procedure ReadEnd(AEnd: TModelEditorAssociationEndModel; AMultiplicity, AAggregation: TComboBox;
  ANavigable: TCheckBox; ARole: TEdit; ADerivation: TMemo);
begin
  AEnd.RoleName := ARole.Text;
  AEnd.Multiplicity := AMultiplicity.Text;
  AEnd.Navigable := ANavigable.Checked;
  AEnd.AggregationIndex := AAggregation.ItemIndex;
  AEnd.Derivation := ADerivation.Text;
end;

destructor TfrmModelEditorAssociation.Destroy;
begin
  FModel.Free;
  inherited;
end;

procedure TfrmModelEditorAssociation.LoadValues(const AClassName: string;
  const AValues: TModelEditorAssociationValues; AClassNames: TStrings);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorAssociationDialogModel.Create(AClassName, AValues, AClassNames, Assigned(FOnEditOcl));
  FLoading := True;
  try
    edtName.Text := FModel.Name;
    cbOtherClass.Items.Assign(FModel.ClassNames);
    cbOtherClass.ItemIndex := FModel.OtherClassIndex;
    chkDerived.Checked := FModel.Derived;
    ShowEnd(FModel, FModel.Other, cbOtherMultiplicity, cbOtherAggregation, chkOtherNavigable, edtOtherRole,
      memOtherDerivation);
    ShowEnd(FModel, FModel.Own, cbOwnMultiplicity, cbOwnAggregation, chkOwnNavigable, edtOwnRole,
      memOwnDerivation);
  finally
    FLoading := False;
  end;
  ValuesChange(edtName);
end;

procedure TfrmModelEditorAssociation.ReadControls;
begin
  FModel.Name := edtName.Text;
  FModel.OtherClassIndex := cbOtherClass.ItemIndex;
  FModel.Derived := chkDerived.Checked;
  ReadEnd(FModel.Other, cbOtherMultiplicity, cbOtherAggregation, chkOtherNavigable, edtOtherRole, memOtherDerivation);
  ReadEnd(FModel.Own, cbOwnMultiplicity, cbOwnAggregation, chkOwnNavigable, edtOwnRole, memOwnDerivation);
end;

procedure TfrmModelEditorAssociation.SaveValues(var AValues: TModelEditorAssociationValues);
begin
  ReadControls;
  AValues := FModel.Values;
end;

procedure TfrmModelEditorAssociation.EditDerivation(AEnd: TModelEditorAssociationEndModel; AMemo: TMemo);
var
  Expression: string;
begin
  ReadControls;
  Expression := AMemo.Text;
  if Assigned(FOnEditOcl) and FOnEditOcl(FModel.OclClass(AEnd), Expression) then
  begin
    AMemo.Text := Expression;
    ValuesChange(AMemo);
  end;
end;

procedure TfrmModelEditorAssociation.btnOtherDerivationClick(Sender: TObject);
begin
  EditDerivation(FModel.Other, memOtherDerivation);
end;

procedure TfrmModelEditorAssociation.btnOwnDerivationClick(Sender: TObject);
begin
  EditDerivation(FModel.Own, memOwnDerivation);
end;

procedure TfrmModelEditorAssociation.ValuesChange(Sender: TObject);
begin
  // Also while the form is read, before LoadValues
  if FLoading or not Assigned(FModel) then
    Exit;
  ReadControls;
  gbOther.Caption := FModel.OtherCaption;
  gbOwn.Caption := FModel.OwnCaption;
  memOtherDerivation.Enabled := FModel.CanEditDerivations;
  memOwnDerivation.Enabled := FModel.CanEditDerivations;
  btnOtherDerivation.Enabled := FModel.CanUseOclEditor(FModel.Other);
  btnOwnDerivation.Enabled := FModel.CanUseOclEditor(FModel.Own);
  lblOtherDerivedInCode.Caption := FModel.Other.DerivedInCodeNote;
  lblOtherDerivedInCode.Visible := FModel.IsDerivedInCode(FModel.Other);
  lblOwnDerivedInCode.Caption := FModel.Own.DerivedInCodeNote;
  lblOwnDerivedInCode.Visible := FModel.IsDerivedInCode(FModel.Own);
  btnOK.Enabled := FModel.CanOK;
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
