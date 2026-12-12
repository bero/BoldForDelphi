unit fModelEditorMethod;

{ The method dialog of the standalone model editor's FMX client (#143), the
  FireMonkey twin of ../LCL/fModelEditorMethod.pas: the name of a method,
  its parameters, whether it is a function and its return type, its
  visibility, whether it is a class method, and its Delphi kind.

  The grid lists the parameters in their order, with their keyword (const,
  var, out or none), name and type; it only shows and selects
  (OnSelChanged). The fields under it edit the selected parameter: the
  keyword from a list, the name, and the type picked from the types of
  TdmModelEditor.GetMethodTypeNames or typed, in a TComboEdit. Add, Delete,
  Up and Down change the list (ModelEditorNewParameter,
  ModelEditorDeleteParameter, ModelEditorMoveParameter). The return type is
  picked or typed as a parameter's type, and is enabled for a function. It
  edits the values the shared data module gives (MethodValues,
  NewMethodValues); the client gives them back to ApplyMethodValues or
  AddMethod. OK is enabled while the values lack nothing, and the line above
  it says what they lack (ModelEditorMethodValuesError): the edits follow the
  typing (OnChangeTracking), and a text set in code calls the handler
  itself.
  What it shows and allows comes from TModelEditorMethodDialogModel
  (../Core/BoldModelEditorDialogModels.pas), which the LCL client's dialog
  shares (#144): the dialog copies it to its controls and gives it every
  change. }

interface

uses
  System.SysUtils,
  System.Classes,
  System.UITypes,
  System.Rtti,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.StdCtrls,
  FMX.Edit,
  FMX.ComboEdit,
  FMX.ListBox,
  FMX.Grid,
  FMX.Grid.Style,
  FMX.ScrollBox,
  FMX.Controls.Presentation,
  BoldModelEditorData,
  BoldModelEditorDialogModels;

type
  TfrmModelEditorMethod = class(TForm)
    lblName: TLabel;
    edtName: TEdit;
    lblParameters: TLabel;
    grdParameters: TStringGrid;
    colParameterKeyword: TStringColumn;
    colParameterName: TStringColumn;
    colParameterType: TStringColumn;
    btnAddParameter: TButton;
    btnDeleteParameter: TButton;
    btnUpParameter: TButton;
    btnDownParameter: TButton;
    lblParameter: TLabel;
    cbKeyword: TComboBox;
    edtParameterName: TEdit;
    cbParameterType: TComboEdit;
    chkFunction: TCheckBox;
    cbReturnType: TComboEdit;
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
    procedure grdParametersSelChanged(Sender: TObject);
    procedure btnAddParameterClick(Sender: TObject);
    procedure btnDeleteParameterClick(Sender: TObject);
    procedure btnUpParameterClick(Sender: TObject);
    procedure btnDownParameterClick(Sender: TObject);
    // A typed beginning of a type is completed ignoring case
    procedure TypeBoxTyping(Sender: TObject);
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

{$R *.fmx}

uses
  ModelEditorAutoCompleteFMX;

resourcestring
  sAddParameterHint = 'Add a parameter after the others';
  sDeleteParameterHint = 'Delete the selected parameter';
  sUpParameterHint = 'Move the selected parameter up';
  sDownParameterHint = 'Move the selected parameter down';
  sKeywordHint = 'The keyword before the parameter: const, var, out or none';
  sParameterNameHint = 'The name of the parameter';
  sParameterTypeHint = 'The type of the parameter: picked or typed';
  sReturnTypeHint = 'The return type of the function: picked or typed';
  sKindHint = 'The Delphi kind of the method (Bold.OperationKind)';

procedure SetControlHint(AControl: TControl; const AHint: string);
begin
  AControl.Hint := AHint;
  AControl.ShowHint := True;
end;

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
  SetControlHint(btnAddParameter, sAddParameterHint);
  SetControlHint(btnDeleteParameter, sDeleteParameterHint);
  SetControlHint(btnUpParameter, sUpParameterHint);
  SetControlHint(btnDownParameter, sDownParameterHint);
  SetControlHint(cbKeyword, sKeywordHint);
  SetControlHint(edtParameterName, sParameterNameHint);
  SetControlHint(cbParameterType, sParameterTypeHint);
  SetControlHint(cbReturnType, sReturnTypeHint);
  SetControlHint(cbKind, sKindHint);
  FreeAndNil(FModel);
  FModel := TModelEditorMethodDialogModel.Create(AValues, ATypeNames, AKinds);
  FLoading := True;
  try
    edtName.Text := FModel.Name;
    cbKeyword.Items.Assign(FModel.Keywords);
    cbParameterType.Items.Assign(FModel.TypeNames);
    cbReturnType.Items.Assign(FModel.TypeNames);
    chkFunction.IsChecked := FModel.IsFunction;
    cbReturnType.Text := FModel.ReturnType;
    cbVisibility.Items.Assign(FModel.Visibilities);
    cbVisibility.ItemIndex := FModel.VisibilityIndex;
    chkClassMethod.IsChecked := FModel.ClassMethod;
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
  FModel.IsFunction := chkFunction.IsChecked;
  FModel.ReturnType := cbReturnType.Text;
  FModel.VisibilityIndex := cbVisibility.ItemIndex;
  FModel.ClassMethod := chkClassMethod.IsChecked;
  FModel.KindIndex := cbKind.ItemIndex;
end;

procedure TfrmModelEditorMethod.SaveValues(var AValues: TModelEditorMethodValues);
begin
  ReadControls;
  AValues := FModel.Values;
end;

procedure TfrmModelEditorMethod.ShowParameter(AIndex: Integer);
begin
  grdParameters.Cells[0, AIndex] := FModel.KeywordText(AIndex);
  grdParameters.Cells[1, AIndex] := FModel.Parameters[AIndex].Name;
  grdParameters.Cells[2, AIndex] := FModel.Parameters[AIndex].TypeName;
end;

procedure TfrmModelEditorMethod.ShowParameters;
var
  i: Integer;
begin
  FLoading := True;
  try
    grdParameters.RowCount := FModel.ParameterCount;
    for i := 0 to FModel.ParameterCount - 1 do
      ShowParameter(i);
    if FModel.HasParameter then
      grdParameters.SelectRow(FModel.ParameterIndex);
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

procedure TfrmModelEditorMethod.grdParametersSelChanged(Sender: TObject);
begin
  if FLoading or not Assigned(FModel) or (grdParameters.Row < 0) or
    (grdParameters.Row >= FModel.ParameterCount) then
    Exit;
  FModel.SelectParameter(grdParameters.Row);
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

procedure TfrmModelEditorMethod.TypeBoxTyping(Sender: TObject);
begin
  ModelEditorCompleteIgnoringCase(Sender as TComboEdit);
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
  lblMissing.Text := FModel.Missing;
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
    Result := Dialog.ShowModal = mrOk;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
