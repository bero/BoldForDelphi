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
  a name and an other class is chosen.
  What it shows and allows comes from TModelEditorAssociationDialogModel
  (../Core/BoldModelEditorDialogModels.pas), which the LCL client's dialog
  shares (#144). }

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
    FModel: TModelEditorAssociationDialogModel;
    FLoading: Boolean;
    FOnEditOcl: TModelEditorEditOclEvent;
    procedure ReadControls;
    { Edits the derivation of the role AEnd, in the memo AMemo, with the OCL
      editor }
    procedure EditDerivation(AEnd: TModelEditorAssociationEndModel; AMemo: TMemo);
  public
    destructor Destroy; override;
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
  sEditDerivationHint = 'Edit the derivation with the OCL editor, in the class that navigates the role';

procedure ShowEnd(AModel: TModelEditorAssociationDialogModel; AEnd: TModelEditorAssociationEndModel;
  AMultiplicity: TComboEdit; AAggregation: TComboBox; ANavigable: TCheckBox; ARole: TEdit; ADerivation: TMemo);
begin
  ARole.Text := AEnd.RoleName;
  AMultiplicity.Items.Assign(AModel.Multiplicities);
  AMultiplicity.Text := AEnd.Multiplicity;
  ANavigable.IsChecked := AEnd.Navigable;
  AAggregation.Items.Assign(AModel.Aggregations);
  AAggregation.ItemIndex := AEnd.AggregationIndex;
  ADerivation.Text := AEnd.Derivation;
end;

procedure ReadEnd(AEnd: TModelEditorAssociationEndModel; AMultiplicity: TComboEdit; AAggregation: TComboBox;
  ANavigable: TCheckBox; ARole: TEdit; ADerivation: TMemo);
begin
  AEnd.RoleName := ARole.Text;
  AEnd.Multiplicity := AMultiplicity.Text;
  AEnd.Navigable := ANavigable.IsChecked;
  AEnd.AggregationIndex := AAggregation.ItemIndex;
  AEnd.Derivation := ADerivation.Text;
end;

destructor TfrmModelEditorAssociation.Destroy;
begin
  FModel.Free;
  inherited;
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
  FreeAndNil(FModel);
  FModel := TModelEditorAssociationDialogModel.Create(AClassName, AValues, AClassNames, Assigned(FOnEditOcl));
  btnOtherDerivation.Hint := sEditDerivationHint;
  btnOtherDerivation.ShowHint := True;
  btnOwnDerivation.Hint := sEditDerivationHint;
  btnOwnDerivation.ShowHint := True;
  FLoading := True;
  try
    edtName.Text := FModel.Name;
    cbOtherClass.Items.Assign(FModel.ClassNames);
    cbOtherClass.ItemIndex := FModel.OtherClassIndex;
    chkDerived.IsChecked := FModel.Derived;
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
  FModel.Derived := chkDerived.IsChecked;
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
  gbOther.Text := FModel.OtherCaption;
  gbOwn.Text := FModel.OwnCaption;
  memOtherDerivation.Enabled := FModel.CanEditDerivations;
  memOwnDerivation.Enabled := FModel.CanEditDerivations;
  btnOtherDerivation.Enabled := FModel.CanUseOclEditor(FModel.Other);
  btnOwnDerivation.Enabled := FModel.CanUseOclEditor(FModel.Own);
  lblOtherDerivedInCode.Text := FModel.Other.DerivedInCodeNote;
  lblOtherDerivedInCode.Visible := FModel.IsDerivedInCode(FModel.Other);
  lblOwnDerivedInCode.Text := FModel.Own.DerivedInCodeNote;
  lblOwnDerivedInCode.Visible := FModel.IsDerivedInCode(FModel.Own);
  btnOK.Enabled := FModel.CanOK;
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
