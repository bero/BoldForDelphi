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
  (../Core/BoldModelEditorDialogModels.pas), and TModelEditorAssociationDialogBinder
  (../Core/BoldModelEditorDialogBinding.pas) copies between it and the
  controls; the LCL client's dialog shares both (#144). The form hands its
  controls to the binder and calls it from its event handlers; it keeps
  what only FMX has: the hints and completing a typed multiplicity. }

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
  BoldModelEditorDialogBinding;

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
    FBinder: TModelEditorAssociationDialogBinder;
    FOnEditOcl: TModelEditorEditOclEvent;
  public
    constructor Create(AOwner: TComponent); override;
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
  ModelEditorAutoCompleteFMX,
  ModelEditorControlsFMX;

resourcestring
  sEditDerivationHint = 'Edit the derivation with the OCL editor, in the class that navigates the role';

function EndControls(ABox: TGroupBox; ARole: TEdit; AMultiplicity: TComboEdit; ANavigable: TCheckBox;
  AAggregation: TComboBox; ADerivation: TMemo; ADerivationButton: TButton;
  ADerivedInCode: TLabel): TModelEditorAssociationEndControls;
begin
  ADerivationButton.Hint := sEditDerivationHint;
  ADerivationButton.ShowHint := True;
  Result.Box := TModelEditorFMXText.Create(ABox);
  Result.RoleName := TModelEditorFMXText.Create(ARole);
  Result.Multiplicity := TModelEditorFMXComboEdit.Create(AMultiplicity);
  Result.Navigable := TModelEditorFMXCheckBox.Create(ANavigable);
  Result.Aggregation := TModelEditorFMXComboBox.Create(AAggregation);
  Result.Derivation := TModelEditorFMXText.Create(ADerivation);
  Result.DerivationButton := TModelEditorFMXControl.Create(ADerivationButton);
  Result.DerivedInCode := TModelEditorFMXText.Create(ADerivedInCode);
end;

constructor TfrmModelEditorAssociation.Create(AOwner: TComponent);
var
  Parts: TModelEditorAssociationDialogControls;
begin
  inherited Create(AOwner);
  Parts.Name := TModelEditorFMXText.Create(edtName);
  Parts.OtherClass := TModelEditorFMXComboBox.Create(cbOtherClass);
  Parts.Derived := TModelEditorFMXCheckBox.Create(chkDerived);
  Parts.Other := EndControls(gbOther, edtOtherRole, cbOtherMultiplicity, chkOtherNavigable, cbOtherAggregation,
    memOtherDerivation, btnOtherDerivation, lblOtherDerivedInCode);
  Parts.Own := EndControls(gbOwn, edtOwnRole, cbOwnMultiplicity, chkOwnNavigable, cbOwnAggregation,
    memOwnDerivation, btnOwnDerivation, lblOwnDerivedInCode);
  Parts.OK := TModelEditorFMXControl.Create(btnOK);
  FBinder := TModelEditorAssociationDialogBinder.Create(Parts);
end;

destructor TfrmModelEditorAssociation.Destroy;
begin
  FreeAndNil(FBinder);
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
  FBinder.Load(AClassName, AValues, AClassNames, Assigned(FOnEditOcl));
end;

procedure TfrmModelEditorAssociation.SaveValues(var AValues: TModelEditorAssociationValues);
begin
  AValues := FBinder.Values;
end;

procedure TfrmModelEditorAssociation.ValuesChange(Sender: TObject);
begin
  // Also while the form is read, before there is a binder
  if Assigned(FBinder) then
    FBinder.Changed;
end;

procedure TfrmModelEditorAssociation.btnOtherDerivationClick(Sender: TObject);
begin
  FBinder.EditOtherDerivation(FOnEditOcl);
end;

procedure TfrmModelEditorAssociation.btnOwnDerivationClick(Sender: TObject);
begin
  FBinder.EditOwnDerivation(FOnEditOcl);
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
