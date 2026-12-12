{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit fModelEditorClass;

{ The class dialog of the standalone model editor's LCL client (#128): the
  name of a class, its superclass, and whether it is persistent and
  abstract. The superclass is picked from the names the shared data module
  offers (TdmModelEditor.GetSuperclassNames), "(none)" for none; the root
  class of a boldified model has none to pick, and the box is disabled. It
  edits the values the data module gives (ClassValues, NewClassValues); the
  client gives them back to ApplyClassValues or AddClass. OK is enabled
  while the class has a name.
  What it shows and allows comes from TModelEditorClassDialogModel
  (../Core/BoldModelEditorDialogModels.pas), and TModelEditorClassDialogBinder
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
  TfrmModelEditorClass = class(TForm)
    lblName: TLabel;
    edtName: TEdit;
    lblSuperclass: TLabel;
    cbSuperclass: TComboBox;
    chkPersistent: TCheckBox;
    chkAbstract: TCheckBox;
    btnOK: TButton;
    btnCancel: TButton;
    procedure edtNameChange(Sender: TObject);
  private
    FBinder: TModelEditorClassDialogBinder;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { ASuperclassNames are the superclasses the box offers, an empty name
      for none }
    procedure LoadValues(const AValues: TModelEditorClassValues; ASuperclassNames: TStrings);
    procedure SaveValues(var AValues: TModelEditorClassValues);
  end;

{ Shows the dialog with AValues; True with the changed values when the user
  presses OK }
function EditClassValues(const ACaption: string; ASuperclassNames: TStrings;
  var AValues: TModelEditorClassValues): Boolean;

implementation

uses
  ModelEditorControlsLCL;

{$R *.lfm}

constructor TfrmModelEditorClass.Create(AOwner: TComponent);
var
  Parts: TModelEditorClassDialogControls;
begin
  inherited Create(AOwner);
  Parts.Name := TModelEditorLCLText.Create(edtName);
  Parts.Superclass := TModelEditorLCLComboBox.Create(cbSuperclass);
  Parts.Persistent := TModelEditorLCLCheckBox.Create(chkPersistent);
  Parts.Abstract := TModelEditorLCLCheckBox.Create(chkAbstract);
  Parts.OK := TModelEditorLCLControl.Create(btnOK);
  FBinder := TModelEditorClassDialogBinder.Create(Parts);
end;

destructor TfrmModelEditorClass.Destroy;
begin
  FreeAndNil(FBinder);
  inherited;
end;

procedure TfrmModelEditorClass.LoadValues(const AValues: TModelEditorClassValues; ASuperclassNames: TStrings);
begin
  FBinder.Load(AValues, ASuperclassNames);
end;

procedure TfrmModelEditorClass.SaveValues(var AValues: TModelEditorClassValues);
begin
  AValues := FBinder.Values;
end;

procedure TfrmModelEditorClass.edtNameChange(Sender: TObject);
begin
  // Also while the form is read, before there is a binder
  if Assigned(FBinder) then
    FBinder.Changed;
end;

function EditClassValues(const ACaption: string; ASuperclassNames: TStrings;
  var AValues: TModelEditorClassValues): Boolean;
var
  Dialog: TfrmModelEditorClass;
begin
  Dialog := TfrmModelEditorClass.Create(nil);
  try
    Dialog.Caption := ACaption;
    Dialog.LoadValues(AValues, ASuperclassNames);
    Result := Dialog.ShowModal = mrOK;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
