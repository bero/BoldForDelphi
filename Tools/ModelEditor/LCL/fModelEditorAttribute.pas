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
  (../Core/BoldModelEditorDialogModels.pas), and TModelEditorAttributeDialogBinder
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
    FBinder: TModelEditorAttributeDialogBinder;
    FOnEditOcl: TModelEditorEditOclEvent;
  public
    constructor Create(AOwner: TComponent); override;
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

uses
  ModelEditorControlsLCL;

{$R *.lfm}

constructor TfrmModelEditorAttribute.Create(AOwner: TComponent);
var
  Parts: TModelEditorAttributeDialogControls;
begin
  inherited Create(AOwner);
  Parts.Name := TModelEditorLCLText.Create(edtName);
  Parts.TypeName := TModelEditorLCLComboBox.Create(cbType);
  Parts.Persistent := TModelEditorLCLCheckBox.Create(chkPersistent);
  Parts.Derived := TModelEditorLCLCheckBox.Create(chkDerived);
  Parts.Derivation := TModelEditorLCLText.Create(memDerivation);
  Parts.DerivationButton := TModelEditorLCLControl.Create(btnDerivation);
  Parts.DerivedInCode := TModelEditorLCLText.Create(lblDerivedInCode);
  Parts.OK := TModelEditorLCLControl.Create(btnOK);
  FBinder := TModelEditorAttributeDialogBinder.Create(Parts);
end;

destructor TfrmModelEditorAttribute.Destroy;
begin
  FreeAndNil(FBinder);
  inherited;
end;

procedure TfrmModelEditorAttribute.LoadValues(const AClassName: string;
  const AValues: TModelEditorAttributeValues; ATypeNames: TStrings);
begin
  FBinder.Load(AClassName, AValues, ATypeNames, Assigned(FOnEditOcl));
end;

procedure TfrmModelEditorAttribute.SaveValues(var AValues: TModelEditorAttributeValues);
begin
  AValues := FBinder.Values;
end;

procedure TfrmModelEditorAttribute.ValuesChange(Sender: TObject);
begin
  // Also while the form is read, before there is a binder
  if Assigned(FBinder) then
    FBinder.Changed;
end;

procedure TfrmModelEditorAttribute.chkPersistentChange(Sender: TObject);
begin
  if Assigned(FBinder) then
    FBinder.PersistentChanged;
end;

procedure TfrmModelEditorAttribute.chkDerivedChange(Sender: TObject);
begin
  if Assigned(FBinder) then
    FBinder.DerivedChanged;
end;

procedure TfrmModelEditorAttribute.btnDerivationClick(Sender: TObject);
begin
  FBinder.EditDerivation(FOnEditOcl);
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
