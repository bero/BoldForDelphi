{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit fModelEditorMethod;

{ The method dialog of the standalone model editor's LCL client (#143): the
  name of a method, its parameters, whether it is a function and its return
  type, its visibility, whether it is a class method, and its Delphi kind.

  The grid lists the parameters in their order, with their keyword (const,
  var, out or none), name and type; it only shows and selects. The fields
  under it edit the selected parameter: the keyword from a list, the name,
  and the type picked from the types of TdmModelEditor.GetMethodTypeNames or
  typed. Add, Delete, Up and Down change the list (ModelEditorNewParameter,
  ModelEditorDeleteParameter, ModelEditorMoveParameter). The return type is
  picked or typed as a parameter's type, and is enabled for a function. It
  edits the values the shared data module gives (MethodValues,
  NewMethodValues); the client gives them back to ApplyMethodValues or
  AddMethod. OK is enabled while the values lack nothing, and the line above
  it says what they lack (ModelEditorMethodValuesError).
  What it shows and allows comes from TModelEditorMethodDialogModel
  (../Core/BoldModelEditorDialogModels.pas), and TModelEditorMethodDialogBinder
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
  Grids,
  BoldModelEditorData,
  BoldModelEditorDialogBinding;

type
  TfrmModelEditorMethod = class(TForm)
    lblName: TLabel;
    edtName: TEdit;
    lblParameters: TLabel;
    grdParameters: TStringGrid;
    btnAddParameter: TButton;
    btnDeleteParameter: TButton;
    btnUpParameter: TButton;
    btnDownParameter: TButton;
    lblParameter: TLabel;
    cbKeyword: TComboBox;
    edtParameterName: TEdit;
    cbParameterType: TComboBox;
    chkFunction: TCheckBox;
    cbReturnType: TComboBox;
    lblVisibility: TLabel;
    cbVisibility: TComboBox;
    chkClassMethod: TCheckBox;
    lblKind: TLabel;
    cbKind: TComboBox;
    lblMissing: TLabel;
    btnOK: TButton;
    btnCancel: TButton;
    procedure ValuesChange(Sender: TObject);
    procedure ParameterChange(Sender: TObject);
    procedure grdParametersSelection(Sender: TObject; aCol, aRow: Integer);
    procedure btnAddParameterClick(Sender: TObject);
    procedure btnDeleteParameterClick(Sender: TObject);
    procedure btnUpParameterClick(Sender: TObject);
    procedure btnDownParameterClick(Sender: TObject);
  private
    FBinder: TModelEditorMethodDialogBinder;
    function GetParameterIndex: Integer;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { ATypeNames are the types the type boxes offer, AKinds the kinds }
    procedure LoadValues(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
    procedure SaveValues(var AValues: TModelEditorMethodValues);
    { The selected parameter, -1 for none }
    property ParameterIndex: Integer read GetParameterIndex;
  end;

{ Shows the dialog with AValues of a method and the types ATypeNames and
  kinds AKinds; True with the changed values when the user presses OK }
function EditMethodValues(const ACaption: string; ATypeNames, AKinds: TStrings;
  var AValues: TModelEditorMethodValues): Boolean;

implementation

uses
  ModelEditorControlsLCL;

{$R *.lfm}

constructor TfrmModelEditorMethod.Create(AOwner: TComponent);
var
  Parts: TModelEditorMethodDialogControls;
begin
  inherited Create(AOwner);
  Parts.Name := TModelEditorLCLText.Create(edtName);
  Parts.Parameters := TModelEditorLCLGrid.Create(grdParameters);
  Parts.Keyword := TModelEditorLCLComboBox.Create(cbKeyword);
  Parts.ParameterName := TModelEditorLCLText.Create(edtParameterName);
  Parts.ParameterType := TModelEditorLCLComboBox.Create(cbParameterType);
  Parts.DeleteButton := TModelEditorLCLControl.Create(btnDeleteParameter);
  Parts.UpButton := TModelEditorLCLControl.Create(btnUpParameter);
  Parts.DownButton := TModelEditorLCLControl.Create(btnDownParameter);
  Parts.IsFunction := TModelEditorLCLCheckBox.Create(chkFunction);
  Parts.ReturnType := TModelEditorLCLComboBox.Create(cbReturnType);
  Parts.Visibility := TModelEditorLCLComboBox.Create(cbVisibility);
  Parts.ClassMethod := TModelEditorLCLCheckBox.Create(chkClassMethod);
  Parts.Kind := TModelEditorLCLComboBox.Create(cbKind);
  Parts.Missing := TModelEditorLCLText.Create(lblMissing);
  Parts.OK := TModelEditorLCLControl.Create(btnOK);
  FBinder := TModelEditorMethodDialogBinder.Create(Parts);
end;

destructor TfrmModelEditorMethod.Destroy;
begin
  FreeAndNil(FBinder);
  inherited;
end;

function TfrmModelEditorMethod.GetParameterIndex: Integer;
begin
  Result := FBinder.ParameterIndex;
end;

procedure TfrmModelEditorMethod.LoadValues(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
begin
  FBinder.Load(AValues, ATypeNames, AKinds);
end;

procedure TfrmModelEditorMethod.SaveValues(var AValues: TModelEditorMethodValues);
begin
  AValues := FBinder.Values;
end;

procedure TfrmModelEditorMethod.grdParametersSelection(Sender: TObject; aCol, aRow: Integer);
begin
  if Assigned(FBinder) then
    FBinder.ParameterSelected(aRow - grdParameters.FixedRows);
end;

procedure TfrmModelEditorMethod.ParameterChange(Sender: TObject);
begin
  if Assigned(FBinder) then
    FBinder.ParameterChanged;
end;

procedure TfrmModelEditorMethod.btnAddParameterClick(Sender: TObject);
begin
  FBinder.AddParameter;
  if Visible and edtParameterName.CanFocus then
  begin
    edtParameterName.SetFocus;
    edtParameterName.SelectAll;
  end;
end;

procedure TfrmModelEditorMethod.btnDeleteParameterClick(Sender: TObject);
begin
  FBinder.DeleteParameter;
end;

procedure TfrmModelEditorMethod.btnUpParameterClick(Sender: TObject);
begin
  FBinder.MoveParameter(-1);
end;

procedure TfrmModelEditorMethod.btnDownParameterClick(Sender: TObject);
begin
  FBinder.MoveParameter(1);
end;

procedure TfrmModelEditorMethod.ValuesChange(Sender: TObject);
begin
  // Also while the form is read, before there is a binder
  if Assigned(FBinder) then
    FBinder.Changed;
end;

function EditMethodValues(const ACaption: string; ATypeNames, AKinds: TStrings;
  var AValues: TModelEditorMethodValues): Boolean;
var
  Dialog: TfrmModelEditorMethod;
begin
  Dialog := TfrmModelEditorMethod.Create(nil);
  try
    Dialog.Caption := ACaption;
    Dialog.LoadValues(AValues, ATypeNames, AKinds);
    Result := Dialog.ShowModal = mrOK;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
