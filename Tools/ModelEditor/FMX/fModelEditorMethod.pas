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
  itself. }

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
  BoldModelEditorData;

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
    // The parameters as the dialog has them; the grid shows them
    FParameters: TModelEditorParameterValuesArray;
    // The selected parameter, -1 for none
    FRow: Integer;
    FLoading: Boolean;
    procedure ShowParameter(AIndex: Integer);
    { Shows FParameters in the grid and selects the parameter ASelect, the
      nearest one when there is no such }
    procedure ShowParameters(ASelect: Integer);
    procedure LoadParameterFields;
  public
    { ATypeNames are the types the type boxes offer, AKinds the kinds }
    procedure LoadValues(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
    procedure SaveValues(var AValues: TModelEditorMethodValues);
    { The selected parameter, -1 for none }
    property ParameterIndex: Integer read FRow;
  end;

{ Shows the dialog with AValues of a method and the types ATypeNames and
  kinds AKinds; True with the changed values when the user presses OK }
function EditMethodValues(const ACaption: string; ATypeNames, AKinds: TStrings;
  var AValues: TModelEditorMethodValues): Boolean;

implementation

{$R *.fmx}

uses
  System.Math,
  BoldUMLTypes,
  ModelEditorAutoCompleteFMX;

resourcestring
  sNoKeyword = '(none)';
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

procedure TfrmModelEditorMethod.LoadValues(const AValues: TModelEditorMethodValues; ATypeNames, AKinds: TStrings);
var
  Keyword: TModelEditorParameterKeyword;
  Visibility: TVisibilityKind;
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
  FLoading := True;
  try
    edtName.Text := AValues.Name;
    // A copy: the dialog's changes are not the caller's until SaveValues
    FParameters := Copy(AValues.Parameters);
    cbKeyword.Items.Clear;
    for Keyword := Low(Keyword) to High(Keyword) do
      if Keyword = pkNone then
        cbKeyword.Items.Add(sNoKeyword)
      else
        cbKeyword.Items.Add(cModelEditorParameterKeywords[Keyword]);
    cbParameterType.Items.Assign(ATypeNames);
    cbReturnType.Items.Assign(ATypeNames);
    chkFunction.IsChecked := AValues.IsFunction;
    cbReturnType.Text := AValues.ReturnType;
    cbVisibility.Items.Clear;
    for Visibility := Low(Visibility) to High(Visibility) do
      cbVisibility.Items.Add(cModelEditorVisibilities[Visibility]);
    cbVisibility.ItemIndex := Ord(AValues.Visibility);
    chkClassMethod.IsChecked := AValues.ClassMethod;
    cbKind.Items.Assign(AKinds);
    cbKind.ItemIndex := cbKind.Items.IndexOf(AValues.Kind);
  finally
    FLoading := False;
  end;
  ShowParameters(0);
end;

procedure TfrmModelEditorMethod.SaveValues(var AValues: TModelEditorMethodValues);
var
  i: Integer;
begin
  AValues.Name := Trim(edtName.Text);
  AValues.Parameters := Copy(FParameters);
  for i := 0 to High(AValues.Parameters) do
  begin
    AValues.Parameters[i].Name := Trim(AValues.Parameters[i].Name);
    AValues.Parameters[i].TypeName := Trim(AValues.Parameters[i].TypeName);
  end;
  AValues.IsFunction := chkFunction.IsChecked;
  if AValues.IsFunction then
    AValues.ReturnType := Trim(cbReturnType.Text)
  else
    AValues.ReturnType := '';
  AValues.Visibility := TVisibilityKind(Max(cbVisibility.ItemIndex, 0));
  AValues.ClassMethod := chkClassMethod.IsChecked;
  if cbKind.ItemIndex >= 0 then
    AValues.Kind := cbKind.Items[cbKind.ItemIndex]
  else
    AValues.Kind := '';
end;

procedure TfrmModelEditorMethod.ShowParameter(AIndex: Integer);
begin
  grdParameters.Cells[0, AIndex] := cModelEditorParameterKeywords[FParameters[AIndex].Keyword];
  grdParameters.Cells[1, AIndex] := FParameters[AIndex].Name;
  grdParameters.Cells[2, AIndex] := FParameters[AIndex].TypeName;
end;

procedure TfrmModelEditorMethod.ShowParameters(ASelect: Integer);
var
  i: Integer;
begin
  FLoading := True;
  try
    grdParameters.RowCount := Length(FParameters);
    for i := 0 to High(FParameters) do
      ShowParameter(i);
    if Length(FParameters) = 0 then
      FRow := -1
    else
    begin
      FRow := EnsureRange(ASelect, 0, High(FParameters));
      grdParameters.SelectRow(FRow);
    end;
    LoadParameterFields;
  finally
    FLoading := False;
  end;
  ValuesChange(grdParameters);
end;

procedure TfrmModelEditorMethod.LoadParameterFields;
begin
  if FRow >= 0 then
  begin
    cbKeyword.ItemIndex := Ord(FParameters[FRow].Keyword);
    edtParameterName.Text := FParameters[FRow].Name;
    cbParameterType.Text := FParameters[FRow].TypeName;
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
  if FLoading or (grdParameters.Row < 0) or (grdParameters.Row > High(FParameters)) then
    Exit;
  FRow := grdParameters.Row;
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
  if FLoading or (FRow < 0) then
    Exit;
  if cbKeyword.ItemIndex >= 0 then
    FParameters[FRow].Keyword := TModelEditorParameterKeyword(cbKeyword.ItemIndex);
  FParameters[FRow].Name := edtParameterName.Text;
  FParameters[FRow].TypeName := cbParameterType.Text;
  ShowParameter(FRow);
  ValuesChange(Sender);
end;

procedure TfrmModelEditorMethod.btnAddParameterClick(Sender: TObject);
var
  Parameter: TModelEditorParameterValues;
begin
  Parameter := ModelEditorNewParameter(FParameters);
  SetLength(FParameters, Length(FParameters) + 1);
  FParameters[High(FParameters)] := Parameter;
  ShowParameters(High(FParameters));
  if Visible and edtParameterName.CanFocus then
  begin
    edtParameterName.SetFocus;
    edtParameterName.SelectAll;
  end;
end;

procedure TfrmModelEditorMethod.btnDeleteParameterClick(Sender: TObject);
begin
  if FRow < 0 then
    Exit;
  ModelEditorDeleteParameter(FParameters, FRow);
  ShowParameters(FRow);
end;

procedure TfrmModelEditorMethod.btnUpParameterClick(Sender: TObject);
begin
  ShowParameters(ModelEditorMoveParameter(FParameters, FRow, -1));
end;

procedure TfrmModelEditorMethod.btnDownParameterClick(Sender: TObject);
begin
  ShowParameters(ModelEditorMoveParameter(FParameters, FRow, 1));
end;

procedure TfrmModelEditorMethod.TypeBoxTyping(Sender: TObject);
begin
  ModelEditorCompleteIgnoringCase(Sender as TComboEdit);
end;

procedure TfrmModelEditorMethod.ValuesChange(Sender: TObject);
var
  Values: TModelEditorMethodValues;
  HasParameter: Boolean;
begin
  if FLoading then
    Exit;
  HasParameter := FRow >= 0;
  cbKeyword.Enabled := HasParameter;
  edtParameterName.Enabled := HasParameter;
  cbParameterType.Enabled := HasParameter;
  btnDeleteParameter.Enabled := HasParameter;
  btnUpParameter.Enabled := FRow > 0;
  btnDownParameter.Enabled := HasParameter and (FRow < High(FParameters));
  cbReturnType.Enabled := chkFunction.IsChecked;
  SaveValues(Values);
  lblMissing.Text := ModelEditorMethodValuesError(Values);
  btnOK.Enabled := lblMissing.Text = '';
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
