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
  (../Core/BoldModelEditorDialogModels.pas), and TModelEditorMethodDialogBinder
  (../Core/BoldModelEditorDialogBinding.pas) copies between it and the
  controls; the LCL client's dialog shares both (#144). The form hands its
  controls to the binder and calls it from its event handlers; it keeps
  what only FMX has: the hints, focus after Add and completing a typed type. }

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
  BoldModelEditorDialogBinding;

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

{$R *.fmx}

uses
  ModelEditorAutoCompleteFMX,
  ModelEditorControlsFMX;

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

constructor TfrmModelEditorMethod.Create(AOwner: TComponent);
var
  Parts: TModelEditorMethodDialogControls;
begin
  inherited Create(AOwner);
  SetControlHint(btnAddParameter, sAddParameterHint);
  SetControlHint(btnDeleteParameter, sDeleteParameterHint);
  SetControlHint(btnUpParameter, sUpParameterHint);
  SetControlHint(btnDownParameter, sDownParameterHint);
  SetControlHint(cbKeyword, sKeywordHint);
  SetControlHint(edtParameterName, sParameterNameHint);
  SetControlHint(cbParameterType, sParameterTypeHint);
  SetControlHint(cbReturnType, sReturnTypeHint);
  SetControlHint(cbKind, sKindHint);
  Parts.Name := TModelEditorFMXText.Create(edtName);
  Parts.Parameters := TModelEditorFMXGrid.Create(grdParameters);
  Parts.Keyword := TModelEditorFMXComboBox.Create(cbKeyword);
  Parts.ParameterName := TModelEditorFMXText.Create(edtParameterName);
  Parts.ParameterType := TModelEditorFMXComboEdit.Create(cbParameterType);
  Parts.DeleteButton := TModelEditorFMXControl.Create(btnDeleteParameter);
  Parts.UpButton := TModelEditorFMXControl.Create(btnUpParameter);
  Parts.DownButton := TModelEditorFMXControl.Create(btnDownParameter);
  Parts.IsFunction := TModelEditorFMXCheckBox.Create(chkFunction);
  Parts.ReturnType := TModelEditorFMXComboEdit.Create(cbReturnType);
  Parts.Visibility := TModelEditorFMXComboBox.Create(cbVisibility);
  Parts.ClassMethod := TModelEditorFMXCheckBox.Create(chkClassMethod);
  Parts.Kind := TModelEditorFMXComboBox.Create(cbKind);
  Parts.Missing := TModelEditorFMXText.Create(lblMissing);
  Parts.OK := TModelEditorFMXControl.Create(btnOK);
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

procedure TfrmModelEditorMethod.grdParametersSelChanged(Sender: TObject);
begin
  if Assigned(FBinder) then
    FBinder.ParameterSelected(grdParameters.Row);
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

procedure TfrmModelEditorMethod.TypeBoxTyping(Sender: TObject);
begin
  ModelEditorCompleteIgnoringCase(Sender as TComboEdit);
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
    Result := Dialog.ShowModal = mrOk;
    if Result then
      Dialog.SaveValues(AValues);
  finally
    Dialog.Free;
  end;
end;

end.
