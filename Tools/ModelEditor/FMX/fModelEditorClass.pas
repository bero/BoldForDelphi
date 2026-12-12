unit fModelEditorClass;

{ The class dialog of the standalone model editor's FMX client (#128), the
  FireMonkey twin of ../LCL/fModelEditorClass.pas: the name of a class, its
  superclass, picked in a TComboBox from the names the shared data module
  offers (TdmModelEditor.GetSuperclassNames; "(none)" for none, disabled
  for the root class of a boldified model), and whether it is persistent
  and abstract. It edits the values the data module gives (ClassValues,
  NewClassValues); the client gives them back to ApplyClassValues or
  AddClass. OK is enabled while the class has a name:
  edtNameChange follows the typing (OnChangeTracking), and a text set in
  code calls it itself.
  What it shows and allows comes from TModelEditorClassDialogModel
  (../Core/BoldModelEditorDialogModels.pas), and TModelEditorClassDialogBinder
  (../Core/BoldModelEditorDialogBinding.pas) copies between it and the
  controls; the LCL client's dialog shares both (#144). The form hands its
  controls to the binder and calls it from its event handlers; it keeps
  what only FMX has. }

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
  FMX.ListBox,
  FMX.Controls.Presentation,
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
    { The text of the superclass box's selected item; empty when none is }
    function SelectedSuperclassText: string;
  end;

{ Shows the dialog with AValues; True with the changed values when the user
  presses OK }
function EditClassValues(const ACaption: string; ASuperclassNames: TStrings;
  var AValues: TModelEditorClassValues): Boolean;

implementation

{$R *.fmx}

uses
  ModelEditorControlsFMX;

constructor TfrmModelEditorClass.Create(AOwner: TComponent);
var
  Parts: TModelEditorClassDialogControls;
begin
  inherited Create(AOwner);
  Parts.Name := TModelEditorFMXText.Create(edtName);
  Parts.Superclass := TModelEditorFMXComboBox.Create(cbSuperclass);
  Parts.Persistent := TModelEditorFMXCheckBox.Create(chkPersistent);
  Parts.Abstract := TModelEditorFMXCheckBox.Create(chkAbstract);
  Parts.OK := TModelEditorFMXControl.Create(btnOK);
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

function TfrmModelEditorClass.SelectedSuperclassText: string;
begin
  if cbSuperclass.ItemIndex >= 0 then
    Result := cbSuperclass.Items[cbSuperclass.ItemIndex]
  else
    Result := '';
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
    Result := Dialog.ShowModal = mrOk;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
