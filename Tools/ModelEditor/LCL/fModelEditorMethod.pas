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
  (../Core/BoldModelEditorDialogModels.pas), which the FMX client's dialog
  shares (#144): the dialog copies it to its controls and gives it every
  change. }

interface

uses
  SysUtils,
  Classes,
  Forms,
  Controls,
  StdCtrls,
  Grids,
  BoldModelEditorData,
  BoldModelEditorDialogModels;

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
    FModel: TModelEditorMethodDialogModel;
    FLoading: Boolean;
    function GetParameterIndex: Integer;
    procedure ReadControls;
    procedure ShowParameter(AIndex: Integer);
    { Shows the parameters of the model in the grid, with its selected one }
    procedure ShowParameters;
    procedure LoadParameterFields;
  public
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

{$R *.lfm}

destructor TfrmModelEditorMethod.Destroy;
begin
  FModel.Free;
  inherited;
end;

function TfrmModelEditorMethod.GetParameterIndex: Integer;
begin
  if Assigned(FModel) then
    Result := FModel.ParameterIndex
  else
    Result := -1;
end;

procedure TfrmModelEditorMethod.LoadValues(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
begin
  FreeAndNil(FModel);
  FModel := TModelEditorMethodDialogModel.Create(AValues, ATypeNames, AKinds);
  FLoading := True;
  try
    edtName.Text := FModel.Name;
    cbKeyword.Items.Assign(FModel.Keywords);
    cbParameterType.Items.Assign(FModel.TypeNames);
    cbReturnType.Items.Assign(FModel.TypeNames);
    chkFunction.Checked := FModel.IsFunction;
    cbReturnType.Text := FModel.ReturnType;
    cbVisibility.Items.Assign(FModel.Visibilities);
    cbVisibility.ItemIndex := FModel.VisibilityIndex;
    chkClassMethod.Checked := FModel.ClassMethod;
    cbKind.Items.Assign(FModel.Kinds);
    cbKind.ItemIndex := FModel.KindIndex;
  finally
    FLoading := False;
  end;
  ShowParameters;
end;

procedure TfrmModelEditorMethod.ReadControls;
begin
  FModel.Name := edtName.Text;
  FModel.IsFunction := chkFunction.Checked;
  FModel.ReturnType := cbReturnType.Text;
  FModel.VisibilityIndex := cbVisibility.ItemIndex;
  FModel.ClassMethod := chkClassMethod.Checked;
  FModel.KindIndex := cbKind.ItemIndex;
end;

procedure TfrmModelEditorMethod.SaveValues(var AValues: TModelEditorMethodValues);
begin
  ReadControls;
  AValues := FModel.Values;
end;

procedure TfrmModelEditorMethod.ShowParameter(AIndex: Integer);
var
  Row: Integer;
begin
  Row := grdParameters.FixedRows + AIndex;
  grdParameters.Cells[0, Row] := FModel.KeywordText(AIndex);
  grdParameters.Cells[1, Row] := FModel.Parameters[AIndex].Name;
  grdParameters.Cells[2, Row] := FModel.Parameters[AIndex].TypeName;
end;

procedure TfrmModelEditorMethod.ShowParameters;
var
  i: Integer;
begin
  FLoading := True;
  try
    grdParameters.RowCount := grdParameters.FixedRows + FModel.ParameterCount;
    for i := 0 to FModel.ParameterCount - 1 do
      ShowParameter(i);
    if FModel.HasParameter then
      grdParameters.Row := grdParameters.FixedRows + FModel.ParameterIndex;
    LoadParameterFields;
  finally
    FLoading := False;
  end;
  ValuesChange(grdParameters);
end;

procedure TfrmModelEditorMethod.LoadParameterFields;
begin
  if FModel.HasParameter then
  begin
    cbKeyword.ItemIndex := Ord(FModel.Parameters[FModel.ParameterIndex].Keyword);
    edtParameterName.Text := FModel.Parameters[FModel.ParameterIndex].Name;
    cbParameterType.Text := FModel.Parameters[FModel.ParameterIndex].TypeName;
  end
  else
  begin
    cbKeyword.ItemIndex := -1;
    edtParameterName.Text := '';
    cbParameterType.Text := '';
  end;
end;

procedure TfrmModelEditorMethod.grdParametersSelection(Sender: TObject; aCol, aRow: Integer);
begin
  if FLoading or not Assigned(FModel) or (aRow < grdParameters.FixedRows) then
    Exit;
  FModel.SelectParameter(aRow - grdParameters.FixedRows);
  FLoading := True;
  try
    LoadParameterFields;
  finally
    FLoading := False;
  end;
  ValuesChange(grdParameters);
end;

procedure TfrmModelEditorMethod.ParameterChange(Sender: TObject);
begin
  if FLoading or not Assigned(FModel) or not FModel.HasParameter then
    Exit;
  FModel.SetParameterKeyword(cbKeyword.ItemIndex);
  FModel.SetParameterName(edtParameterName.Text);
  FModel.SetParameterType(cbParameterType.Text);
  ShowParameter(FModel.ParameterIndex);
  ValuesChange(Sender);
end;

procedure TfrmModelEditorMethod.btnAddParameterClick(Sender: TObject);
begin
  FModel.AddParameter;
  ShowParameters;
  if Visible and edtParameterName.CanFocus then
  begin
    edtParameterName.SetFocus;
    edtParameterName.SelectAll;
  end;
end;

procedure TfrmModelEditorMethod.btnDeleteParameterClick(Sender: TObject);
begin
  if not FModel.HasParameter then
    Exit;
  FModel.DeleteParameter;
  ShowParameters;
end;

procedure TfrmModelEditorMethod.btnUpParameterClick(Sender: TObject);
begin
  FModel.MoveParameter(-1);
  ShowParameters;
end;

procedure TfrmModelEditorMethod.btnDownParameterClick(Sender: TObject);
begin
  FModel.MoveParameter(1);
  ShowParameters;
end;

procedure TfrmModelEditorMethod.ValuesChange(Sender: TObject);
begin
  // Also while the form is read, before LoadValues
  if FLoading or not Assigned(FModel) then
    Exit;
  ReadControls;
  cbKeyword.Enabled := FModel.HasParameter;
  edtParameterName.Enabled := FModel.HasParameter;
  cbParameterType.Enabled := FModel.HasParameter;
  btnDeleteParameter.Enabled := FModel.HasParameter;
  btnUpParameter.Enabled := FModel.CanMoveUp;
  btnDownParameter.Enabled := FModel.CanMoveDown;
  cbReturnType.Enabled := FModel.CanChooseReturnType;
  lblMissing.Caption := FModel.Missing;
  btnOK.Enabled := FModel.CanOK;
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
