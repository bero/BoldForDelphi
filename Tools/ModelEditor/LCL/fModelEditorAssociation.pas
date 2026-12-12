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
  (../Core/BoldModelEditorDialogModels.pas), and TModelEditorAssociationDialogBinder
  (../Core/BoldModelEditorDialogBinding.pas) copies between it and the
  controls; the FMX client's dialog shares both (#144). The form only hands
  its controls to the binder and calls it from its event handlers. }

interface

uses
  SysUtils,
  Classes,
  Forms,
  Controls,
  StdCtrls,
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
    FBinder: TModelEditorAssociationDialogBinder;
    FOnEditOcl: TModelEditorEditOclEvent;
  public
    constructor Create(AOwner: TComponent); override;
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

uses
  ModelEditorControlsLCL;

{$R *.lfm}

function EndControls(ABox: TGroupBox; ARole: TEdit; AMultiplicity: TComboBox; ANavigable: TCheckBox;
  AAggregation: TComboBox; ADerivation: TMemo; ADerivationButton: TButton;
  ADerivedInCode: TLabel): TModelEditorAssociationEndControls;
begin
  Result.Box := TModelEditorLCLText.Create(ABox);
  Result.RoleName := TModelEditorLCLText.Create(ARole);
  Result.Multiplicity := TModelEditorLCLComboBox.Create(AMultiplicity);
  Result.Navigable := TModelEditorLCLCheckBox.Create(ANavigable);
  Result.Aggregation := TModelEditorLCLComboBox.Create(AAggregation);
  Result.Derivation := TModelEditorLCLText.Create(ADerivation);
  Result.DerivationButton := TModelEditorLCLControl.Create(ADerivationButton);
  Result.DerivedInCode := TModelEditorLCLText.Create(ADerivedInCode);
end;

constructor TfrmModelEditorAssociation.Create(AOwner: TComponent);
var
  Parts: TModelEditorAssociationDialogControls;
begin
  inherited Create(AOwner);
  Parts.Name := TModelEditorLCLText.Create(edtName);
  Parts.OtherClass := TModelEditorLCLComboBox.Create(cbOtherClass);
  Parts.Derived := TModelEditorLCLCheckBox.Create(chkDerived);
  Parts.Other := EndControls(gbOther, edtOtherRole, cbOtherMultiplicity, chkOtherNavigable, cbOtherAggregation,
    memOtherDerivation, btnOtherDerivation, lblOtherDerivedInCode);
  Parts.Own := EndControls(gbOwn, edtOwnRole, cbOwnMultiplicity, chkOwnNavigable, cbOwnAggregation,
    memOwnDerivation, btnOwnDerivation, lblOwnDerivedInCode);
  Parts.OK := TModelEditorLCLControl.Create(btnOK);
  FBinder := TModelEditorAssociationDialogBinder.Create(Parts);
end;

destructor TfrmModelEditorAssociation.Destroy;
begin
  FreeAndNil(FBinder);
  inherited;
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
