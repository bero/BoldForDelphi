unit fModelEditorAttribute;

{ The attribute dialog of the standalone model editor's FMX client (#128),
  the FireMonkey twin of ../LCL/fModelEditorAttribute.pas: the name and the
  type of an attribute, whether it is persistent and derived, and the OCL
  expression that derives a derived attribute. The type is picked from the
  model names of the document's type names (TdmModelEditor.GetTypeNames) or
  typed, in a TComboEdit. Persistent and Derived exclude each other, as in
  Bold's model editor. The derivation is typed, or edited with Bold's OCL
  editor through OnEditOcl in the class of the attribute; it is enabled for a
  derived attribute, and when it is empty a note under it says that the
  attribute is derived in Delphi code. It edits the values the shared data module gives
  (AttributeValues, NewAttributeValues); the client gives them back to
  ApplyAttributeValues or AddAttribute. OK is enabled while the attribute has
  a name and a type: ValuesChange follows the typing (OnChangeTracking), and
  a text set in code calls it itself. }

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
  FMX.Memo,
  FMX.Memo.Types,
  FMX.ScrollBox,
  FMX.Controls.Presentation,
  BoldModelEditorData;

type
  TfrmModelEditorAttribute = class(TForm)
    lblName: TLabel;
    edtName: TEdit;
    lblType: TLabel;
    cbType: TComboEdit;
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
    // A typed beginning of a type is completed ignoring case
    procedure TypeBoxTyping(Sender: TObject);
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

{$R *.fmx}

uses
  ModelEditorAutoCompleteFMX;

resourcestring
  sEditDerivationHint = 'Edit the derivation with the OCL editor, in the class of the attribute';

procedure TfrmModelEditorAttribute.LoadValues(const AClassName: string;
  const AValues: TModelEditorAttributeValues; ATypeNames: TStrings);
begin
  FClassName := AClassName;
  FDerivationOCL := AValues.DerivationOCL;
  btnDerivation.Hint := sEditDerivationHint;
  btnDerivation.ShowHint := True;
  // As read, also a model that is both persistent and derived
  FLoading := True;
  try
    edtName.Text := AValues.Name;
    cbType.Items.Assign(ATypeNames);
    cbType.Text := AValues.TypeName;
    chkPersistent.IsChecked := AValues.Persistent;
    chkDerived.IsChecked := AValues.Derived;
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
  AValues.Persistent := chkPersistent.IsChecked;
  AValues.Derived := chkDerived.IsChecked;
  AValues.DerivationOCL := ModelEditorExpressionText(memDerivation.Text, FDerivationOCL);
end;

procedure TfrmModelEditorAttribute.ValuesChange(Sender: TObject);
begin
  memDerivation.Enabled := chkDerived.IsChecked;
  btnDerivation.Enabled := chkDerived.IsChecked and Assigned(FOnEditOcl);
  lblDerivedInCode.Text := ModelEditorDerivedInCodeNote(Trim(edtName.Text));
  lblDerivedInCode.Visible := chkDerived.IsChecked and (Trim(memDerivation.Text) = '');
  btnOK.Enabled := (Trim(edtName.Text) <> '') and (Trim(cbType.Text) <> '');
end;

procedure TfrmModelEditorAttribute.chkPersistentChange(Sender: TObject);
begin
  if not FLoading and chkPersistent.IsChecked then
    chkDerived.IsChecked := False;
  ValuesChange(Sender);
end;

procedure TfrmModelEditorAttribute.chkDerivedChange(Sender: TObject);
begin
  if not FLoading and chkDerived.IsChecked then
    chkPersistent.IsChecked := False;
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

procedure TfrmModelEditorAttribute.TypeBoxTyping(Sender: TObject);
begin
  ModelEditorCompleteIgnoringCase(Sender as TComboEdit);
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
    Result := Dialog.ShowModal = mrOk;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
