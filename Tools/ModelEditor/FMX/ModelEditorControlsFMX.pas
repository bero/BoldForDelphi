unit ModelEditorControlsFMX;

{ The FMX client's controls as the dialog binders of BoldDraft see them
  (../Core/BoldModelEditorDialogBinding.pas, #144): each class wraps one
  control and only reads and writes it. The binder that is given a wrapper
  frees it; the control stays the form's. The LCL client has the same in
  ../LCL/ModelEditorControlsLCL.pas. }

interface

uses
  System.SysUtils,
  System.Classes,
  FMX.Controls,
  FMX.StdCtrls,
  FMX.Edit,
  FMX.ComboEdit,
  FMX.ListBox,
  FMX.Memo,
  FMX.Grid,
  BoldModelEditorDialogBinding;

type
  { Any control, such as a button: whether it is enabled and visible }
  TModelEditorFMXControl = class(TModelEditorControl)
  private
    FControl: TControl;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
  public
    constructor Create(AControl: TControl);
  end;

  { A TEdit, a TMemo, a TLabel or a TGroupBox: its Text }
  TModelEditorFMXText = class(TModelEditorTextControl)
  private
    FControl: TControl;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
    function GetText: string; override;
    procedure SetText(const AValue: string); override;
  public
    constructor Create(AControl: TControl);
  end;

  TModelEditorFMXCheckBox = class(TModelEditorCheckControl)
  private
    FCheckBox: TCheckBox;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
    function GetChecked: Boolean; override;
    procedure SetChecked(AValue: Boolean); override;
  public
    constructor Create(ACheckBox: TCheckBox);
  end;

  { A TComboBox, which only picks: its text is the item picked }
  TModelEditorFMXComboBox = class(TModelEditorChoiceControl)
  private
    FComboBox: TComboBox;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
    function GetText: string; override;
    procedure SetText(const AValue: string); override;
    function GetItemIndex: Integer; override;
    procedure SetItemIndex(AValue: Integer); override;
  public
    constructor Create(AComboBox: TComboBox);
    procedure SetItems(AItems: TStrings); override;
  end;

  { A TComboEdit, which also takes typing: its item is the one its text
    names }
  TModelEditorFMXComboEdit = class(TModelEditorChoiceControl)
  private
    FComboEdit: TComboEdit;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
    function GetText: string; override;
    procedure SetText(const AValue: string); override;
    function GetItemIndex: Integer; override;
    procedure SetItemIndex(AValue: Integer); override;
  public
    constructor Create(AComboEdit: TComboEdit);
    procedure SetItems(AItems: TStrings); override;
  end;

  { Radio buttons, one per item: the item picked is the button checked.
    The buttons share a GroupName, so that checking one unchecks the
    others. }
  TModelEditorFMXRadioButtons = class(TModelEditorChoiceControl)
  private
    FButtons: TArray<TRadioButton>;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
    function GetText: string; override;
    procedure SetText(const AValue: string); override;
    function GetItemIndex: Integer; override;
    procedure SetItemIndex(AValue: Integer); override;
  public
    { The buttons in the order of the items }
    constructor Create(const AButtons: array of TRadioButton);
    { The texts of the buttons; the items beyond the buttons have none }
    procedure SetItems(AItems: TStrings); override;
  end;

  { A TStringGrid without fixed rows }
  TModelEditorFMXGrid = class(TModelEditorGridControl)
  private
    FGrid: TStringGrid;
  protected
    function GetEnabled: Boolean; override;
    procedure SetEnabled(AValue: Boolean); override;
    function GetVisible: Boolean; override;
    procedure SetVisible(AValue: Boolean); override;
  public
    constructor Create(AGrid: TStringGrid);
    procedure SetRowCount(ACount: Integer); override;
    procedure SetCell(ACol, ARow: Integer; const AText: string); override;
    procedure SelectRow(ARow: Integer); override;
  end;

implementation

resourcestring
  sNoTextControl = '%s is no TEdit, TMemo, TLabel or TGroupBox';

{ TModelEditorFMXControl }

constructor TModelEditorFMXControl.Create(AControl: TControl);
begin
  inherited Create;
  FControl := AControl;
end;

function TModelEditorFMXControl.GetEnabled: Boolean;
begin
  Result := FControl.Enabled;
end;

procedure TModelEditorFMXControl.SetEnabled(AValue: Boolean);
begin
  FControl.Enabled := AValue;
end;

function TModelEditorFMXControl.GetVisible: Boolean;
begin
  Result := FControl.Visible;
end;

procedure TModelEditorFMXControl.SetVisible(AValue: Boolean);
begin
  FControl.Visible := AValue;
end;

{ TModelEditorFMXText }

constructor TModelEditorFMXText.Create(AControl: TControl);
begin
  inherited Create;
  if not ((AControl is TEdit) or (AControl is TMemo) or (AControl is TLabel) or (AControl is TGroupBox)) then
    raise EArgumentException.CreateFmt(sNoTextControl, [AControl.Name]);
  FControl := AControl;
end;

function TModelEditorFMXText.GetEnabled: Boolean;
begin
  Result := FControl.Enabled;
end;

procedure TModelEditorFMXText.SetEnabled(AValue: Boolean);
begin
  FControl.Enabled := AValue;
end;

function TModelEditorFMXText.GetVisible: Boolean;
begin
  Result := FControl.Visible;
end;

procedure TModelEditorFMXText.SetVisible(AValue: Boolean);
begin
  FControl.Visible := AValue;
end;

function TModelEditorFMXText.GetText: string;
begin
  if FControl is TEdit then
    Result := TEdit(FControl).Text
  else if FControl is TMemo then
    Result := TMemo(FControl).Text
  else if FControl is TLabel then
    Result := TLabel(FControl).Text
  else
    Result := TGroupBox(FControl).Text;
end;

procedure TModelEditorFMXText.SetText(const AValue: string);
begin
  if FControl is TEdit then
    TEdit(FControl).Text := AValue
  else if FControl is TMemo then
    TMemo(FControl).Text := AValue
  else if FControl is TLabel then
    TLabel(FControl).Text := AValue
  else
    TGroupBox(FControl).Text := AValue;
end;

{ TModelEditorFMXCheckBox }

constructor TModelEditorFMXCheckBox.Create(ACheckBox: TCheckBox);
begin
  inherited Create;
  FCheckBox := ACheckBox;
end;

function TModelEditorFMXCheckBox.GetEnabled: Boolean;
begin
  Result := FCheckBox.Enabled;
end;

procedure TModelEditorFMXCheckBox.SetEnabled(AValue: Boolean);
begin
  FCheckBox.Enabled := AValue;
end;

function TModelEditorFMXCheckBox.GetVisible: Boolean;
begin
  Result := FCheckBox.Visible;
end;

procedure TModelEditorFMXCheckBox.SetVisible(AValue: Boolean);
begin
  FCheckBox.Visible := AValue;
end;

function TModelEditorFMXCheckBox.GetChecked: Boolean;
begin
  Result := FCheckBox.IsChecked;
end;

procedure TModelEditorFMXCheckBox.SetChecked(AValue: Boolean);
begin
  FCheckBox.IsChecked := AValue;
end;

{ TModelEditorFMXComboBox }

constructor TModelEditorFMXComboBox.Create(AComboBox: TComboBox);
begin
  inherited Create;
  FComboBox := AComboBox;
end;

function TModelEditorFMXComboBox.GetEnabled: Boolean;
begin
  Result := FComboBox.Enabled;
end;

procedure TModelEditorFMXComboBox.SetEnabled(AValue: Boolean);
begin
  FComboBox.Enabled := AValue;
end;

function TModelEditorFMXComboBox.GetVisible: Boolean;
begin
  Result := FComboBox.Visible;
end;

procedure TModelEditorFMXComboBox.SetVisible(AValue: Boolean);
begin
  FComboBox.Visible := AValue;
end;

function TModelEditorFMXComboBox.GetText: string;
begin
  if FComboBox.ItemIndex >= 0 then
    Result := FComboBox.Items[FComboBox.ItemIndex]
  else
    Result := '';
end;

procedure TModelEditorFMXComboBox.SetText(const AValue: string);
begin
  FComboBox.ItemIndex := FComboBox.Items.IndexOf(AValue);
end;

function TModelEditorFMXComboBox.GetItemIndex: Integer;
begin
  Result := FComboBox.ItemIndex;
end;

procedure TModelEditorFMXComboBox.SetItemIndex(AValue: Integer);
begin
  FComboBox.ItemIndex := AValue;
end;

procedure TModelEditorFMXComboBox.SetItems(AItems: TStrings);
begin
  FComboBox.Items.Assign(AItems);
end;

{ TModelEditorFMXComboEdit }

constructor TModelEditorFMXComboEdit.Create(AComboEdit: TComboEdit);
begin
  inherited Create;
  FComboEdit := AComboEdit;
end;

function TModelEditorFMXComboEdit.GetEnabled: Boolean;
begin
  Result := FComboEdit.Enabled;
end;

procedure TModelEditorFMXComboEdit.SetEnabled(AValue: Boolean);
begin
  FComboEdit.Enabled := AValue;
end;

function TModelEditorFMXComboEdit.GetVisible: Boolean;
begin
  Result := FComboEdit.Visible;
end;

procedure TModelEditorFMXComboEdit.SetVisible(AValue: Boolean);
begin
  FComboEdit.Visible := AValue;
end;

function TModelEditorFMXComboEdit.GetText: string;
begin
  Result := FComboEdit.Text;
end;

procedure TModelEditorFMXComboEdit.SetText(const AValue: string);
begin
  FComboEdit.Text := AValue;
end;

function TModelEditorFMXComboEdit.GetItemIndex: Integer;
begin
  Result := FComboEdit.Items.IndexOf(FComboEdit.Text);
end;

procedure TModelEditorFMXComboEdit.SetItemIndex(AValue: Integer);
begin
  if (AValue >= 0) and (AValue < FComboEdit.Items.Count) then
    FComboEdit.Text := FComboEdit.Items[AValue]
  else
    FComboEdit.Text := '';
end;

procedure TModelEditorFMXComboEdit.SetItems(AItems: TStrings);
begin
  FComboEdit.Items.Assign(AItems);
end;

{ TModelEditorFMXRadioButtons }

constructor TModelEditorFMXRadioButtons.Create(const AButtons: array of TRadioButton);
var
  i: Integer;
begin
  inherited Create;
  SetLength(FButtons, Length(AButtons));
  for i := 0 to High(AButtons) do
    FButtons[i] := AButtons[i];
end;

function TModelEditorFMXRadioButtons.GetEnabled: Boolean;
begin
  Result := (Length(FButtons) > 0) and FButtons[0].Enabled;
end;

procedure TModelEditorFMXRadioButtons.SetEnabled(AValue: Boolean);
var
  Button: TRadioButton;
begin
  for Button in FButtons do
    Button.Enabled := AValue;
end;

function TModelEditorFMXRadioButtons.GetVisible: Boolean;
begin
  Result := (Length(FButtons) > 0) and FButtons[0].Visible;
end;

procedure TModelEditorFMXRadioButtons.SetVisible(AValue: Boolean);
var
  Button: TRadioButton;
begin
  for Button in FButtons do
    Button.Visible := AValue;
end;

function TModelEditorFMXRadioButtons.GetText: string;
var
  Index: Integer;
begin
  Index := GetItemIndex;
  if Index >= 0 then
    Result := FButtons[Index].Text
  else
    Result := '';
end;

procedure TModelEditorFMXRadioButtons.SetText(const AValue: string);
var
  i, Index: Integer;
begin
  Index := -1;
  for i := 0 to High(FButtons) do
    if FButtons[i].Text = AValue then
      Index := i;
  SetItemIndex(Index);
end;

function TModelEditorFMXRadioButtons.GetItemIndex: Integer;
var
  i: Integer;
begin
  Result := -1;
  for i := 0 to High(FButtons) do
    if FButtons[i].IsChecked then
      Result := i;
end;

procedure TModelEditorFMXRadioButtons.SetItemIndex(AValue: Integer);
var
  i: Integer;
begin
  for i := 0 to High(FButtons) do
    FButtons[i].IsChecked := i = AValue;
end;

procedure TModelEditorFMXRadioButtons.SetItems(AItems: TStrings);
var
  i: Integer;
begin
  for i := 0 to High(FButtons) do
    if i < AItems.Count then
      FButtons[i].Text := AItems[i]
    else
      FButtons[i].Text := '';
end;

{ TModelEditorFMXGrid }

constructor TModelEditorFMXGrid.Create(AGrid: TStringGrid);
begin
  inherited Create;
  FGrid := AGrid;
end;

function TModelEditorFMXGrid.GetEnabled: Boolean;
begin
  Result := FGrid.Enabled;
end;

procedure TModelEditorFMXGrid.SetEnabled(AValue: Boolean);
begin
  FGrid.Enabled := AValue;
end;

function TModelEditorFMXGrid.GetVisible: Boolean;
begin
  Result := FGrid.Visible;
end;

procedure TModelEditorFMXGrid.SetVisible(AValue: Boolean);
begin
  FGrid.Visible := AValue;
end;

procedure TModelEditorFMXGrid.SetRowCount(ACount: Integer);
begin
  FGrid.RowCount := ACount;
end;

procedure TModelEditorFMXGrid.SetCell(ACol, ARow: Integer; const AText: string);
begin
  FGrid.Cells[ACol, ARow] := AText;
end;

procedure TModelEditorFMXGrid.SelectRow(ARow: Integer);
begin
  FGrid.SelectRow(ARow);
end;

end.
