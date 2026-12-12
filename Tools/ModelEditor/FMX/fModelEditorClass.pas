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
  FMX.ListBox,
  FMX.Controls.Presentation,
  BoldModelEditorData,
  BoldModelEditorDialogModels;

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
    FModel: TModelEditorClassDialogModel;
    FLoading: Boolean;
    procedure ReadControls;
  public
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

destructor TfrmModelEditorClass.Destroy;
begin
  FModel.Free;
  inherited;
end;

procedure TfrmModelEditorClass.LoadValues(const AValues: TModelEditorClassValues; ASuperclassNames: TStrings);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorClassDialogModel.Create(AValues, ASuperclassNames);
  FLoading := True;
  try
    edtName.Text := FModel.Name;
    cbSuperclass.Items.Assign(FModel.SuperclassItems);
    cbSuperclass.Enabled := FModel.CanPickSuperclass;
    cbSuperclass.ItemIndex := FModel.SuperclassIndex;
    chkPersistent.IsChecked := FModel.Persistent;
    chkAbstract.IsChecked := FModel.Abstract;
  finally
    FLoading := False;
  end;
  edtNameChange(edtName);
end;

procedure TfrmModelEditorClass.ReadControls;
begin
  FModel.Name := edtName.Text;
  FModel.SuperclassIndex := cbSuperclass.ItemIndex;
  FModel.Persistent := chkPersistent.IsChecked;
  FModel.Abstract := chkAbstract.IsChecked;
end;

procedure TfrmModelEditorClass.SaveValues(var AValues: TModelEditorClassValues);
begin
  ReadControls;
  AValues := FModel.Values;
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
  // Also while the form is read, before LoadValues
  if FLoading or not Assigned(FModel) then
    Exit;
  ReadControls;
  btnOK.Enabled := FModel.CanOK;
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
