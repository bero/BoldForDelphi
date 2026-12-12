{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit ModelEditorControlsLCL;

{ The LCL client's controls as the dialog binders of BoldDraft see them
  (../Core/BoldModelEditorDialogBinding.pas, #144): each class wraps one
  control and only reads and writes it. The binder that is given a wrapper
  frees it; the control stays the form's. The FMX client has the same in
  ../FMX/ModelEditorControlsFMX.pas. }

interface

uses
  Classes,
  Controls,
  StdCtrls,
  Grids,
  BoldModelEditorDialogBinding;

type
  { Any control, such as a button: whether it is enabled and visible }
  TModelEditorLCLControl = class(TModelEditorControl)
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

  { An edit, a memo, a label or a group box. In LCL a control's Caption and
    Text are the same property (TControl.GetText and SetText). }
  TModelEditorLCLText = class(TModelEditorTextControl)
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

  TModelEditorLCLCheckBox = class(TModelEditorCheckControl)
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

  { A combo box, with or without typing }
  TModelEditorLCLComboBox = class(TModelEditorChoiceControl)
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

  { A string grid; its fixed rows come before the rows the binder counts }
  TModelEditorLCLGrid = class(TModelEditorGridControl)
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

{ TModelEditorLCLControl }

constructor TModelEditorLCLControl.Create(AControl: TControl);
begin
  inherited Create;
  FControl := AControl;
end;

function TModelEditorLCLControl.GetEnabled: Boolean;
begin
  Result := FControl.Enabled;
end;

procedure TModelEditorLCLControl.SetEnabled(AValue: Boolean);
begin
  FControl.Enabled := AValue;
end;

function TModelEditorLCLControl.GetVisible: Boolean;
begin
  Result := FControl.Visible;
end;

procedure TModelEditorLCLControl.SetVisible(AValue: Boolean);
begin
  FControl.Visible := AValue;
end;

{ TModelEditorLCLText }

constructor TModelEditorLCLText.Create(AControl: TControl);
begin
  inherited Create;
  FControl := AControl;
end;

function TModelEditorLCLText.GetEnabled: Boolean;
begin
  Result := FControl.Enabled;
end;

procedure TModelEditorLCLText.SetEnabled(AValue: Boolean);
begin
  FControl.Enabled := AValue;
end;

function TModelEditorLCLText.GetVisible: Boolean;
begin
  Result := FControl.Visible;
end;

procedure TModelEditorLCLText.SetVisible(AValue: Boolean);
begin
  FControl.Visible := AValue;
end;

function TModelEditorLCLText.GetText: string;
begin
  Result := FControl.Caption;
end;

procedure TModelEditorLCLText.SetText(const AValue: string);
begin
  FControl.Caption := AValue;
end;

{ TModelEditorLCLCheckBox }

constructor TModelEditorLCLCheckBox.Create(ACheckBox: TCheckBox);
begin
  inherited Create;
  FCheckBox := ACheckBox;
end;

function TModelEditorLCLCheckBox.GetEnabled: Boolean;
begin
  Result := FCheckBox.Enabled;
end;

procedure TModelEditorLCLCheckBox.SetEnabled(AValue: Boolean);
begin
  FCheckBox.Enabled := AValue;
end;

function TModelEditorLCLCheckBox.GetVisible: Boolean;
begin
  Result := FCheckBox.Visible;
end;

procedure TModelEditorLCLCheckBox.SetVisible(AValue: Boolean);
begin
  FCheckBox.Visible := AValue;
end;

function TModelEditorLCLCheckBox.GetChecked: Boolean;
begin
  Result := FCheckBox.Checked;
end;

procedure TModelEditorLCLCheckBox.SetChecked(AValue: Boolean);
begin
  FCheckBox.Checked := AValue;
end;

{ TModelEditorLCLComboBox }

constructor TModelEditorLCLComboBox.Create(AComboBox: TComboBox);
begin
  inherited Create;
  FComboBox := AComboBox;
end;

function TModelEditorLCLComboBox.GetEnabled: Boolean;
begin
  Result := FComboBox.Enabled;
end;

procedure TModelEditorLCLComboBox.SetEnabled(AValue: Boolean);
begin
  FComboBox.Enabled := AValue;
end;

function TModelEditorLCLComboBox.GetVisible: Boolean;
begin
  Result := FComboBox.Visible;
end;

procedure TModelEditorLCLComboBox.SetVisible(AValue: Boolean);
begin
  FComboBox.Visible := AValue;
end;

function TModelEditorLCLComboBox.GetText: string;
begin
  Result := FComboBox.Text;
end;

procedure TModelEditorLCLComboBox.SetText(const AValue: string);
begin
  FComboBox.Text := AValue;
end;

function TModelEditorLCLComboBox.GetItemIndex: Integer;
begin
  Result := FComboBox.ItemIndex;
end;

procedure TModelEditorLCLComboBox.SetItemIndex(AValue: Integer);
begin
  FComboBox.ItemIndex := AValue;
end;

procedure TModelEditorLCLComboBox.SetItems(AItems: TStrings);
begin
  FComboBox.Items.Assign(AItems);
end;

{ TModelEditorLCLGrid }

constructor TModelEditorLCLGrid.Create(AGrid: TStringGrid);
begin
  inherited Create;
  FGrid := AGrid;
end;

function TModelEditorLCLGrid.GetEnabled: Boolean;
begin
  Result := FGrid.Enabled;
end;

procedure TModelEditorLCLGrid.SetEnabled(AValue: Boolean);
begin
  FGrid.Enabled := AValue;
end;

function TModelEditorLCLGrid.GetVisible: Boolean;
begin
  Result := FGrid.Visible;
end;

procedure TModelEditorLCLGrid.SetVisible(AValue: Boolean);
begin
  FGrid.Visible := AValue;
end;

procedure TModelEditorLCLGrid.SetRowCount(ACount: Integer);
begin
  FGrid.RowCount := FGrid.FixedRows + ACount;
end;

procedure TModelEditorLCLGrid.SetCell(ACol, ARow: Integer; const AText: string);
begin
  FGrid.Cells[ACol, FGrid.FixedRows + ARow] := AText;
end;

procedure TModelEditorLCLGrid.SelectRow(ARow: Integer);
begin
  FGrid.Row := FGrid.FixedRows + ARow;
end;

end.
