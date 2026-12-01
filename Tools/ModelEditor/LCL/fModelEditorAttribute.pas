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
  a name and a type. }

interface

uses
  SysUtils,
  Classes,
  Forms,
  Controls,
  StdCtrls,
  BoldModelEditorData;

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
    FClassName: string;
    FDerivationOCL: string;
    FLoading: Boolean;
    FOnEditOcl: TModelEditorEditOclEvent;
  public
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

procedure TfrmModelEditorAttribute.LoadValues(const AClassName: string;
  const AValues: TModelEditorAttributeValues; ATypeNames: TStrings);
begin
  FClassName := AClassName;
  FDerivationOCL := AValues.DerivationOCL;
  // As read, also a model that is both persistent and derived
  FLoading := True;
  try
    edtName.Text := AValues.Name;
    cbType.Items.Assign(ATypeNames);
    cbType.Text := AValues.TypeName;
    chkPersistent.Checked := AValues.Persistent;
    chkDerived.Checked := AValues.Derived;
    memDerivation.Text := AValues.DerivationOCL;
  finally
    FLoading := False;
  end;
  ValuesChange(edtName);
end;

procedure TfrmModelEditorAttribute.SaveValues(var AValues: TModelEditorAttributeValues);
begin
  AValues.Name := Trim(edtName.Text);
  AValues.TypeName := Trim(cbType.Text);
  AValues.Persistent := chkPersistent.Checked;
  AValues.Derived := chkDerived.Checked;
  AValues.DerivationOCL := ModelEditorExpressionText(memDerivation.Text, FDerivationOCL);
end;

procedure TfrmModelEditorAttribute.ValuesChange(Sender: TObject);
begin
  memDerivation.Enabled := chkDerived.Checked;
  btnDerivation.Enabled := chkDerived.Checked and Assigned(FOnEditOcl);
  lblDerivedInCode.Caption := ModelEditorDerivedInCodeNote(Trim(edtName.Text));
  lblDerivedInCode.Visible := chkDerived.Checked and (Trim(memDerivation.Text) = '');
  btnOK.Enabled := (Trim(edtName.Text) <> '') and (Trim(cbType.Text) <> '');
end;

procedure TfrmModelEditorAttribute.chkPersistentChange(Sender: TObject);
begin
  if not FLoading and chkPersistent.Checked then
    chkDerived.Checked := False;
  ValuesChange(Sender);
end;

procedure TfrmModelEditorAttribute.chkDerivedChange(Sender: TObject);
begin
  if not FLoading and chkDerived.Checked then
    chkPersistent.Checked := False;
  ValuesChange(Sender);
end;

procedure TfrmModelEditorAttribute.btnDerivationClick(Sender: TObject);
var
  Expression: string;
begin
  Expression := memDerivation.Text;
  if Assigned(FOnEditOcl) and FOnEditOcl(FClassName, Expression) then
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
