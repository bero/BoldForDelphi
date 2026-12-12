{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit fModelEditorAttribute;

{ The attribute dialog of the standalone model editor's LCL client (#128):
  the name and the type of an attribute, whether it is persistent and
  derived, and the OCL expression that derives a derived attribute. The type
  is picked from the model names of the document's type names
  (TdmModelEditor.GetTypeNames) or typed. Persistent and Derived exclude each
  other, as in Bold's model editor. The derivation is typed, or edited with
  Bold's OCL editor through OnEditOcl in the class of the attribute; it is
  enabled for a derived attribute, and when it is empty a note under it says
  that the attribute is derived in Delphi code. It edits the values the shared data module
  gives (AttributeValues, NewAttributeValues); the client gives them back to
  ApplyAttributeValues or AddAttribute. OK is enabled while the attribute has
  a name and a type.
  What it shows and allows comes from TModelEditorAttributeDialogModel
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
  TfrmModelEditorAttribute = class(TForm)
    lblName: TLabel;
    edtName: TEdit;
    lblType: TLabel;
    cbType: TComboBox;
    chkPersistent: TCheckBox;
    chkDerived: TCheckBox;
    lblDerivation: TLabel;
    memDerivation: TMemo;
    btnDerivation: TButton;
    lblDerivedInCode: TLabel;
    btnOK: TButton;
    btnCancel: TButton;
    procedure ValuesChange(Sender: TObject);
    procedure chkPersistentChange(Sender: TObject);
    procedure chkDerivedChange(Sender: TObject);
    procedure btnDerivationClick(Sender: TObject);
  private
    FModel: TModelEditorAttributeDialogModel;
    FLoading: Boolean;
    FOnEditOcl: TModelEditorEditOclEvent;
    procedure ReadControls;
    { The boxes as the model has them: setting one clears the other }
    procedure ShowChecks;
  public
    destructor Destroy; override;
    { AClassName is the class of the attribute, ATypeNames the types the type
      box offers }
    procedure LoadValues(const AClassName: string; const AValues: TModelEditorAttributeValues;
      ATypeNames: TStrings);
    procedure SaveValues(var AValues: TModelEditorAttributeValues);
    property OnEditOcl: TModelEditorEditOclEvent read FOnEditOcl write FOnEditOcl;
  end;

{ Shows the dialog with AValues of an attribute of the class AClassName and
  the types ATypeNames; True with the changed values when the user presses
  OK }
function EditAttributeValues(const ACaption, AClassName: string; ATypeNames: TStrings;
  AOnEditOcl: TModelEditorEditOclEvent; var AValues: TModelEditorAttributeValues): Boolean;

implementation

{$R *.lfm}

destructor TfrmModelEditorAttribute.Destroy;
begin
  FModel.Free;
  inherited;
end;

procedure TfrmModelEditorAttribute.LoadValues(const AClassName: string;
  const AValues: TModelEditorAttributeValues; ATypeNames: TStrings);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorAttributeDialogModel.Create(AClassName, AValues, ATypeNames, Assigned(FOnEditOcl));
  // As read, also a model that is both persistent and derived
  FLoading := True;
  try
    edtName.Text := FModel.Name;
    cbType.Items.Assign(FModel.TypeNames);
    cbType.Text := FModel.TypeName;
    memDerivation.Text := FModel.Derivation;
  finally
    FLoading := False;
  end;
  ShowChecks;
  ValuesChange(edtName);
end;

procedure TfrmModelEditorAttribute.ReadControls;
begin
  FModel.Name := edtName.Text;
  FModel.TypeName := cbType.Text;
  FModel.Persistent := chkPersistent.Checked;
  FModel.Derived := chkDerived.Checked;
  FModel.Derivation := memDerivation.Text;
end;

procedure TfrmModelEditorAttribute.ShowChecks;
begin
  FLoading := True;
  try
    chkPersistent.Checked := FModel.Persistent;
    chkDerived.Checked := FModel.Derived;
  finally
    FLoading := False;
  end;
end;

procedure TfrmModelEditorAttribute.SaveValues(var AValues: TModelEditorAttributeValues);
begin
  ReadControls;
  AValues := FModel.Values;
end;

procedure TfrmModelEditorAttribute.ValuesChange(Sender: TObject);
begin
  // Also while the form is read, before LoadValues
  if FLoading or not Assigned(FModel) then
    Exit;
  ReadControls;
  memDerivation.Enabled := FModel.CanEditDerivation;
  btnDerivation.Enabled := FModel.CanUseOclEditor;
  lblDerivedInCode.Caption := FModel.DerivedInCodeNote;
  lblDerivedInCode.Visible := FModel.IsDerivedInCode;
  btnOK.Enabled := FModel.CanOK;
end;

procedure TfrmModelEditorAttribute.chkPersistentChange(Sender: TObject);
begin
  if FLoading or not Assigned(FModel) then
    Exit;
  FModel.Persistent := chkPersistent.Checked;
  ShowChecks;
  ValuesChange(Sender);
end;

procedure TfrmModelEditorAttribute.chkDerivedChange(Sender: TObject);
begin
  if FLoading or not Assigned(FModel) then
    Exit;
  FModel.Derived := chkDerived.Checked;
  ShowChecks;
  ValuesChange(Sender);
end;

procedure TfrmModelEditorAttribute.btnDerivationClick(Sender: TObject);
var
  Expression: string;
begin
  Expression := memDerivation.Text;
  if Assigned(FOnEditOcl) and FOnEditOcl(FModel.OclClass, Expression) then
  begin
    memDerivation.Text := Expression;
    ValuesChange(memDerivation);
  end;
end;

function EditAttributeValues(const ACaption, AClassName: string; ATypeNames: TStrings;
  AOnEditOcl: TModelEditorEditOclEvent; var AValues: TModelEditorAttributeValues): Boolean;
var
  Dialog: TfrmModelEditorAttribute;
begin
  Dialog := TfrmModelEditorAttribute.Create(nil);
  try
    Dialog.Caption := ACaption;
    Dialog.OnEditOcl := AOnEditOcl;
    Dialog.LoadValues(AClassName, AValues, ATypeNames);
    Result := Dialog.ShowModal = mrOK;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
