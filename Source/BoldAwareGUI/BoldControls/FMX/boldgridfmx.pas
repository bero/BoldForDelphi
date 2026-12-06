{ Global compiler directives }
{$include bold.inc}
unit BoldGridFMX;

{ A Bold-aware grid for FireMonkey (#140). The rows are the elements of a
  list handle and each column shows an OCL expression; the selected row and
  the handle's current element follow each other, so a second grid on a
  handle rooted on this one shows the details of the selected row.

  TBoldGridFMX is an FMX TCustomGrid with its own model, TBoldGridModelFMX,
  which takes the values of the cells from a TBoldGridCore: the part of a
  Bold grid that does not depend on a GUI framework, shared with the LCL
  grid of #141. This unit only connects the FMX grid to it. Columns are
  TBoldGridColumnFMX; each holds a column of the core with the OCL
  expression in BoldProperties. It is drawn by FMX's styled grid, the
  presentation FMX.Grid.Style registers for TCustomGrid.

  A row is an object: a click selects the whole row, and the selected row
  shows also when the grid has no focus (RowSelect and AlwaysShowSelection
  are in the default Options).

  Editing: a cell can be edited when its expression can be written to
  (TBoldGridColumnFMX.CanEdit asks the core for the selected row), and the
  finished text goes to the core, which writes it to the element. Append and
  DeleteRow add and delete objects; the grid has no keys or buttons for them,
  so a form calls them, from a navigator or a menu.

  Sorting and filtering, on a TBoldListHandle: a click on a column's header
  sorts by it ascending, a second click descending, a third takes the sort
  away (TGridOption.HeaderClick turns header clicks off). An arrow in the
  header shows the sort column and its direction. A column's FilterText
  shows only the rows whose text in that column contains it; a Boolean
  column's CheckFilter only its checked or only its unchecked rows. The core
  does both through the handle; see BoldGridCore.

  The filter row (FilterRow) is a filter per column under the header, inside
  the header. For most columns it is an edit: what is typed in it is the
  column's FilterText, filtered as it is typed. A column whose expression
  gives a Boolean gets a check instead, TBoldGridFilterCheckFMX, with three
  states: a dash for no filter, a check mark for only the checked rows, an
  empty box for only the unchecked rows; a click or Space goes to the next.
  FilterRowShortCut, Ctrl+F unless a form says otherwise, shows and hides
  the row from the grid and from the row itself; a shown row takes the
  focus, in the filter of the selected column. A hidden row keeps its
  filters. TStyledBoldGridFMX, the grid's presentation, is FMX's styled grid
  with that row.

  A Boolean column's cells are check boxes, drawn as the filter row's check:
  a check mark for True, an empty box for False, a dash for null. A click on
  the box or Space toggles the value (ToggleCell) when the grid can be
  edited (Editing in Options, not ReadOnly) and so can the column and the
  cell; the value is written to the attribute at once, and no text editor
  opens on such a cell. }

interface

uses
  System.Classes,
  System.Types,
  System.UITypes,
  System.Rtti,
  System.Generics.Collections,
  FMX.Types,
  FMX.Graphics,
  FMX.Controls,
  FMX.Controls.Model,
  FMX.Header,
  FMX.Edit,
  FMX.Layouts,
  FMX.Grid,
  FMX.Grid.Style,
  BoldElements,
  BoldControlPack,
  BoldStringControlPack,
  BoldListListControlPack,
  BoldAbstractListHandle,
  BoldGridCore;

const
  { TBoldGridFMX.FilterRowShortCut unless a form gives another: Ctrl+F }
  cBoldGridFilterRowShortCut = scCtrl or Ord('F');

type
  TBoldGridFMX = class;
  TStyledBoldGridFMX = class;

  { A column of TBoldGridFMX: the OCL expression of its cells is in
    BoldProperties. The column exists, with its expression, before the grid
    takes it in, as the form designer and the .fmx reader make it. }
  TBoldGridColumnFMX = class(TColumn)
  private
    fCoreColumn: TBoldGridCoreColumn;
    function IsColumnOf(ACore: TBoldGridCore): Boolean;
    function GetBoldProperties: TBoldStringFollowerController;
    procedure SetBoldProperties(Value: TBoldStringFollowerController);
    function GetFilterText: string;
    procedure SetFilterText(const Value: string);
    function GetCheckFilter: TBoldGridCheckFilter;
    procedure SetCheckFilter(Value: TBoldGridCheckFilter);
    function GetSortDirection: TBoldGridSortDirection;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { The selected cell of this column can be edited in a text editor; never
      a check box, which ToggleCell changes }
    function CanEdit: Boolean; override;
    { The cells are check boxes: the expression gives a Boolean for the
      elements of the grid's handle }
    function IsCheckBoxColumn: Boolean;
    { A check box for a Boolean column, the text for any other }
    procedure DefaultDrawCell(const Canvas: TCanvas; const Bounds: TRectF; const Row: Integer; const Value: TValue;
      const State: TGridDrawStates); override;
    property CoreColumn: TBoldGridCoreColumn read fCoreColumn;
    { The direction the grid sorts by this column in, bsdNone when it does
      not sort by it }
    property SortDirection: TBoldGridSortDirection read GetSortDirection;
  published
    property BoldProperties: TBoldStringFollowerController read GetBoldProperties write SetBoldProperties;
    { Only rows whose text in this column contains it are shown,
      case-insensitive; '' shows every row }
    property FilterText: string read GetFilterText write SetFilterText;
    { Only rows whose value in this column is True (bcfChecked) or False
      (bcfUnchecked) are shown; the filter row shows it as a check when the
      column's expression gives a Boolean }
    property CheckFilter: TBoldGridCheckFilter read GetCheckFilter write SetCheckFilter default bcfNone;
  end;

  { The model of TBoldGridFMX: the cells' values come from the grid's core,
    and a selected row moves the handle's current element }
  TBoldGridModelFMX = class(TGridModel)
  private
    function Grid: TBoldGridFMX;
  protected
    function GetDefaultGridOptions: TGridOptions; override;
    function DoGetValue(Col, Row: Integer): TValue; override;
    procedure DoSetValue(Col, Row: Integer; const Value: TValue); override;
    procedure DoSelChanged; override;
    procedure DoColumnAdded(const Column: TColumn); override;
    procedure DoColumnRemoved(const Column: TColumn); override;
  end;

  { The filter of a Boolean column in TBoldGridFMX's filter row: a box with
    the three states of the column's CheckFilter. A dash in it is no filter,
    a check mark only the checked rows, an empty box only the unchecked rows,
    as a filter row's check has it in other grids. A click or Space asks for
    the next state through OnCycle; the grid sets CheckFilter from the
    column. Its hint says what it shows and what a click gives. }
  TBoldGridFilterCheckFMX = class(TControl)
  private
    fCheckFilter: TBoldGridCheckFilter;
    fColor: TAlphaColor;
    fOnCycle: TNotifyEvent;
    procedure SetCheckFilter(Value: TBoldGridCheckFilter);
    procedure SetColor(Value: TAlphaColor);
    procedure UpdateHint;
  protected
    procedure Paint; override;
    procedure Click; override;
    procedure KeyDown(var Key: Word; var KeyChar: WideChar; Shift: TShiftState); override;
  public
    constructor Create(AOwner: TComponent); override;
    { What a click does: asks OnCycle for the next state }
    procedure Cycle;
    property CheckFilter: TBoldGridCheckFilter read fCheckFilter write SetCheckFilter;
    { The colour of the box and what is in it: the header's text colour }
    property Color: TAlphaColor read fColor write SetColor;
    property OnCycle: TNotifyEvent read fOnCycle write fOnCycle;
  end;

  {$IFNDEF FPC}[ComponentPlatforms(pidWin32 or pidWin64 or pidLinux64)]{$ENDIF}
  TBoldGridFMX = class(TCustomGrid)
  private
    fCore: TBoldGridCore;
    // The grid is moving its selection to the core's current row
    fFollowingCore: Boolean;
    fFilterRow: Boolean;
    fFilterRowShortCut: TShortCut;
    fOnHeaderClick: THeaderClick;
    fOnDrawColumnHeader: TDrawColumnHeaderEvent;
    function GetBoldHandle: TBoldAbstractListHandle;
    procedure SetBoldHandle(Value: TBoldAbstractListHandle);
    function GetBoldProperties: TBoldListAsFollowerListController;
    procedure SetBoldProperties(Value: TBoldListAsFollowerListController);
    function ColumnIndexOf(ACoreIndex: Integer): Integer;
    procedure CoreRowsChanged(Sender: TObject);
    procedure CoreCellChanged(Sender: TBoldGridCore; ACol, ARow: Integer);
    procedure CoreCurrentRowChanged(Sender: TObject);
    procedure CoreSortChanged(Sender: TObject);
    procedure CoreFilterChanged(Sender: TObject);
    procedure SetFilterRow(Value: Boolean);
    function StyledBoldGrid: TStyledBoldGridFMX;
    procedure ModelHeaderClick(Column: TColumn);
    procedure ModelDrawColumnHeader(Sender: TObject; const Canvas: TCanvas; const Column: TColumn;
      const Bounds: TRectF);
    function HeaderTextColor(AColumn: TColumn): TAlphaColor;
  protected
    function DefineModelClass: TDataModelClass; override;
    function DefinePresentationName: string; override;
    function GetDefaultStyleLookupName: string; override;
    procedure Loaded; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { A new column with the OCL expression, at the end }
    function AddColumn(const AExpression, AHeader: string): TBoldGridColumnFMX;
    { The element of a row, nil outside the rows }
    function Element(ARow: Integer): TBoldElement;
    { A new element can be added to the handle's list }
    function CanAppend: Boolean;
    { Adds a new element to the handle's list; its row is selected once
      Bold shows it. Nil when no element can be added. }
    function Append: TBoldElement;
    { The object of the row can be deleted }
    function CanDeleteRow(ARow: Integer): Boolean;
    { Deletes the object of the row }
    procedure DeleteRow(ARow: Integer);
    { Sorts the rows by the column; bsdNone takes the sort away }
    procedure SortBy(AColumn: TBoldGridColumnFMX; ADirection: TBoldGridSortDirection);
    { Empties the FilterText of every column, and takes its CheckFilter away }
    procedure ClearFilters;
    { What a click on a check box or Space does: toggles the Boolean value
      of the cell when the grid (Editing in Options, not ReadOnly), the
      column (not ReadOnly) and the cell (TBoldGridCore.CanEditCell) can be
      edited. False when it did not. }
    function ToggleCell(AColumn: TBoldGridColumnFMX; ARow: Integer): Boolean;
    { Shows or hides the filter row, as FilterRowShortCut does: a shown row
      takes the focus, in the filter of the selected column; a hidden one
      gives it back to the grid when it had it }
    procedure ToggleFilterRow;
    { The check of a Boolean column in the filter row; nil when the row is
      not shown or the column's filter is an edit }
    function FilterCheck(AColumn: TBoldGridColumnFMX): TBoldGridFilterCheckFMX;
    { The edit of the column in the filter row; nil when the row is not
      shown, or the grid has no style yet }
    function FilterEdit(AColumn: TBoldGridColumnFMX): TEdit;
    property Core: TBoldGridCore read fCore;
  published
    property BoldHandle: TBoldAbstractListHandle read GetBoldHandle write SetBoldHandle;
    property BoldProperties: TBoldListAsFollowerListController read GetBoldProperties write SetBoldProperties;
    { An edit per column under the header, for the column's FilterText. Its
      edits are disabled when the rows cannot be filtered (no
      TBoldListHandle, or design time). }
    property FilterRow: Boolean read fFilterRow write SetFilterRow default True;
    { The key that shows and hides the filter row (ToggleFilterRow), in the
      grid and in the row; scNone for no key }
    property FilterRowShortCut: TShortCut read fFilterRowShortCut write fFilterRowShortCut
      default cBoldGridFilterRowShortCut;

    property Anchors;
    property Align;
    property CanFocus;
    property CanParentFocus;
    property ClipChildren;
    property ClipParent;
    property ControlType;
    property Cursor;
    property DisableFocusEffect;
    property DragMode;
    property EnableDragHighlight;
    property Enabled;
    property Height;
    property HelpContext;
    property HelpKeyword;
    property HelpType;
    property HitTest;
    property Locked;
    property Padding;
    property Opacity;
    property Margins;
    property PopupMenu;
    property Position;
    property ReadOnly;
    property RotationAngle;
    property RotationCenter;
    property Scale;
    property Size;
    property StyleLookup;
    property TextSettings;
    property StyledSettings;
    property TabOrder;
    property TabStop;
    property TouchTargetExpansion;
    property Visible;
    property Width;
    property RowHeight;
    property Options;
    property DefaultDrawing;
    property Images;

    property OnApplyStyleLookup;
    {$IF CompilerVersion >= 36.0}  // Delphi 12+: FMX has no OnFreeStyle in 11
    property OnFreeStyle;
    {$IFEND}
    { Called after the grid has sorted by the column clicked }
    property OnHeaderClick: THeaderClick read fOnHeaderClick write fOnHeaderClick;
    property OnColumnMoved;
    { Called before the grid draws its sort arrow over the header }
    property OnDrawColumnHeader: TDrawColumnHeaderEvent read fOnDrawColumnHeader write fOnDrawColumnHeader;
    property OnSelectCell;
    property OnSelChanged;
    property OnDrawColumnBackground;
    property OnDrawColumnCell;
    property OnResize;
    property OnResized;
    property OnCellClick;
    property OnCellDblClick;
    property OnDragEnter;
    property OnDragLeave;
    property OnDragOver;
    property OnDragDrop;
    property OnDragEnd;
  end;

  { The presentation of TBoldGridFMX: FMX's styled grid with the filter row.
    THeader lays out its items in the header less its Padding, and nothing
    else; the filter row is a band in the Padding.Bottom it adds to the
    header, with an edit under each header item. The edits are placed again
    before the grid paints its children, so they follow every change FMX
    makes to the header: column widths, moved, added or removed columns, and
    the horizontal scroll. }
  TStyledBoldGridFMX = class(TStyledGrid)
  private
    fHeader: THeader;
    // The style's own height and bottom padding of the header
    fHeaderHeight: Single;
    fHeaderPaddingBottom: Single;
    fFilterBand: TLayout;
    fFilterEdits: TList<TEdit>;
    fFilterChecks: TList<TBoldGridFilterCheckFMX>;
    // Text set from the column, not typed
    fSettingFilterText: Boolean;
    // The check box a mouse button went down on; the cell click that follows
    // toggles it
    fPressedCheckColumn: TColumn;
    fPressedCheckRow: Integer;
    function BoldGrid: TBoldGridFMX;
    function CheckBoxAt(const APoint: TPointF; out AColumn: TBoldGridColumnFMX; out ARow: Integer): Boolean;
    function ToggleSelectedCell: Boolean;
    function FilterRowShown: Boolean;
    function NewFilterEdit: TEdit;
    function NewFilterCheck: TBoldGridFilterCheckFMX;
    procedure FreeFilterBand;
    function ColumnOfControl(AControl: TControl): TBoldGridColumnFMX;
    function FilterControl(AColumn: TColumn): TControl;
    function FilterRowHasFocus: Boolean;
    procedure FocusFilterRow;
    function FilterRowKey(var Key: Word; var KeyChar: WideChar; Shift: TShiftState): Boolean;
    procedure FilterEditChangeTracking(Sender: TObject);
    procedure FilterCheckCycle(Sender: TObject);
    procedure FilterControlKeyDown(Sender: TObject; var Key: Word; var KeyChar: WideChar; Shift: TShiftState);
  protected
    procedure ApplyStyle; override;
    procedure FreeStyle; override;
    procedure PaintChildren; override;
    procedure KeyDown(var Key: Word; var KeyChar: WideChar; Shift: TShiftState); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Single); override;
    procedure CellClick(const Column: TColumn; const Row: Integer); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Shows or hides the filter row as the grid's FilterRow says }
    procedure UpdateFilterRow;
    { Places the edits and checks under the header items, and shows each
      column's FilterText in its edit unless the edit is being typed in, or
      its CheckFilter in its check }
    procedure LayoutFilterRow;
    { TBoldGridFMX.ToggleFilterRow }
    procedure ToggleFilterRow;
    { The edit of the column, nil when the filter row is not shown or the
      column has a check }
    function FilterEdit(AColumn: TColumn): TEdit;
    { The check of the column, nil when the filter row is not shown or the
      column has an edit }
    function FilterCheck(AColumn: TColumn): TBoldGridFilterCheckFMX;
  end;

implementation

uses
  System.SysUtils,
  System.Math,
  System.Math.Vectors,
  FMX.Presentation.Factory,
  FMX.Presentation.Style;

const
  // An edit of the filter row, and the space around it
  cFilterEditHeight = 22;
  cFilterEditMargin = 2;
  // The box of a check in the filter row
  cFilterCheckBox = 14;

resourcestring
  sFilterCheckNone = 'Every row. Click for only the checked rows';
  sFilterCheckChecked = 'Only the checked rows. Click for only the unchecked rows';
  sFilterCheckUnchecked = 'Only the unchecked rows. Click for every row';

{ The shortcut of a key with its Shift, Ctrl, Alt and Command, as TShortCut
  holds it }
function KeyShortCut(AKey: Word; AShift: TShiftState): TShortCut;
var
  Value: Integer;
begin
  Value := AKey;
  if ssShift in AShift then
    Value := Value or scShift;
  if ssCtrl in AShift then
    Value := Value or scCtrl;
  if ssAlt in AShift then
    Value := Value or scAlt;
  if ssCommand in AShift then
    Value := Value or scCommand;
  Result := Value;
end;

{ A control of the filter row that can take the focus }
function CanFocusFilter(AControl: TControl): Boolean;
begin
  Result := Assigned(AControl) and AControl.Visible and AControl.Enabled;
end;

type
  // What a check box shows: a dash for neither, a check mark, or nothing
  TCheckMark = (cmDash, cmCheck, cmNone);

const
  cFilterMarks: array[TBoldGridCheckFilter] of TCheckMark = (cmDash, cmCheck, cmNone);
  cCellMarks: array[TBoldGridCheckState] of TCheckMark = (cmDash, cmCheck, cmNone);

{ A check box in the middle of ABounds, on whole pixels; a thicker frame
  when AThick (a focused filter check) }
procedure DrawCheckBox(const ACanvas: TCanvas; const ABounds: TRectF; AMark: TCheckMark; AColor: TAlphaColor;
  AOpacity: Single; AThick: Boolean);
var
  Left, Top: Single;
  Box: TRectF;
  Center: TPointF;
  State: TCanvasSaveState;
begin
  Left := Round(ABounds.Left + (ABounds.Width - cFilterCheckBox) / 2);
  Top := Round(ABounds.Top + (ABounds.Height - cFilterCheckBox) / 2);
  Box := TRectF.Create(Left + 0.5, Top + 0.5, Left + cFilterCheckBox - 0.5, Top + cFilterCheckBox - 0.5);
  Center := Box.CenterPoint;
  State := ACanvas.SaveState;
  try
    ACanvas.Stroke.Kind := TBrushKind.Solid;
    ACanvas.Stroke.Color := AColor;
    if AThick then
      ACanvas.Stroke.Thickness := 2
    else
      ACanvas.Stroke.Thickness := 1;
    ACanvas.DrawRect(Box, 2, 2, AllCorners, AOpacity);
    case AMark of
      cmDash:
        begin
          ACanvas.Fill.Kind := TBrushKind.Solid;
          ACanvas.Fill.Color := AColor;
          ACanvas.FillRect(TRectF.Create(Center.X - 4, Center.Y - 1, Center.X + 4, Center.Y + 1), 0, 0, AllCorners,
            AOpacity);
        end;
      cmCheck:
        begin
          ACanvas.Stroke.Thickness := 2;
          ACanvas.DrawLine(TPointF.Create(Box.Left + 3, Center.Y), TPointF.Create(Center.X - 1, Box.Bottom - 3.5),
            AOpacity);
          ACanvas.DrawLine(TPointF.Create(Center.X - 1, Box.Bottom - 3.5), TPointF.Create(Box.Right - 3, Box.Top + 3),
            AOpacity);
        end;
    end;
  finally
    ACanvas.RestoreState(State);
  end;
end;

{ TBoldGridColumnFMX }

constructor TBoldGridColumnFMX.Create(AOwner: TComponent);
begin
  inherited;
  fCoreColumn := TBoldGridCoreColumn.Create(Self);
end;

{ The column's own part leaves the core when it is freed, before FMX takes
  the column out of the grid's model in the inherited destructor }
destructor TBoldGridColumnFMX.Destroy;
begin
  FreeAndNil(fCoreColumn);
  inherited;
end;

function TBoldGridColumnFMX.CanEdit: Boolean;
begin
  Result := inherited CanEdit and not IsCheckBoxColumn;
  if Result and Assigned(fCoreColumn) and Assigned(fCoreColumn.Core) and Assigned(Model) then
    Result := fCoreColumn.Core.CanEditCell(fCoreColumn.Index, Model.Row);
end;

function TBoldGridColumnFMX.IsCheckBoxColumn: Boolean;
begin
  Result := Assigned(fCoreColumn) and Assigned(fCoreColumn.Core) and fCoreColumn.IsBoolean;
end;

{ The value comes from the core, not from Value: the text of a Boolean is
  not its state }
procedure TBoldGridColumnFMX.DefaultDrawCell(const Canvas: TCanvas; const Bounds: TRectF; const Row: Integer;
  const Value: TValue; const State: TGridDrawStates);
begin
  if IsCheckBoxColumn then
    DrawCheckBox(Canvas, Bounds, cCellMarks[fCoreColumn.Core.CellCheckState(fCoreColumn.Index, Row)],
      DefaultTextSettings.FontColor, 1, False)
  else
    inherited;
end;

function TBoldGridColumnFMX.IsColumnOf(ACore: TBoldGridCore): Boolean;
begin
  Result := Assigned(fCoreColumn) and Assigned(ACore) and (fCoreColumn.Core = ACore);
end;

function TBoldGridColumnFMX.GetBoldProperties: TBoldStringFollowerController;
begin
  Result := fCoreColumn.BoldProperties;
end;

procedure TBoldGridColumnFMX.SetBoldProperties(Value: TBoldStringFollowerController);
begin
  fCoreColumn.BoldProperties := Value;
end;

function TBoldGridColumnFMX.GetFilterText: string;
begin
  Result := fCoreColumn.FilterText;
end;

procedure TBoldGridColumnFMX.SetFilterText(const Value: string);
begin
  fCoreColumn.FilterText := Value;
end;

function TBoldGridColumnFMX.GetCheckFilter: TBoldGridCheckFilter;
begin
  Result := fCoreColumn.CheckFilter;
end;

procedure TBoldGridColumnFMX.SetCheckFilter(Value: TBoldGridCheckFilter);
begin
  fCoreColumn.CheckFilter := Value;
end;

function TBoldGridColumnFMX.GetSortDirection: TBoldGridSortDirection;
begin
  Result := fCoreColumn.SortDirection;
end;

{ TBoldGridModelFMX }

function TBoldGridModelFMX.Grid: TBoldGridFMX;
begin
  if Owner is TBoldGridFMX then
    Result := TBoldGridFMX(Owner)
  else
    Result := nil;
end;

{ A row is an object: it is selected as a whole, and shown also when the
  grid has no focus. The Options a form stores are those that differ. }
function TBoldGridModelFMX.GetDefaultGridOptions: TGridOptions;
begin
  Result := inherited GetDefaultGridOptions + [TGridOption.RowSelect, TGridOption.AlwaysShowSelection];
end;

function TBoldGridModelFMX.DoGetValue(Col, Row: Integer): TValue;
var
  Column: TColumn;
begin
  Result := TValue.Empty;
  if (Grid = nil) or not Assigned(Grid.Core) or (Col < 0) or (Col >= ColumnCount) then
    Exit;
  // CoreRowsChanged clears the cache when the rows are shown
  if Grid.Core.RowsPending then
    Exit;
  Column := Columns[Col];
  if (Column is TBoldGridColumnFMX) and TBoldGridColumnFMX(Column).IsColumnOf(Grid.Core) then
    Result := Grid.Core.CellText(TBoldGridColumnFMX(Column).CoreColumn.Index, Row)
  else
    Result := inherited DoGetValue(Col, Row);
end;

procedure TBoldGridModelFMX.DoSetValue(Col, Row: Integer; const Value: TValue);
var
  Column: TColumn;
begin
  if (Grid <> nil) and (Col >= 0) and (Col < ColumnCount) then
  begin
    Column := Columns[Col];
    if (Column is TBoldGridColumnFMX) and TBoldGridColumnFMX(Column).IsColumnOf(Grid.Core) then
    begin
      Grid.Core.SetCellText(TBoldGridColumnFMX(Column).CoreColumn.Index, Row, Value.ToString);
      Exit;
    end;
  end;
  inherited;
end;

procedure TBoldGridModelFMX.DoSelChanged;
begin
  if (Grid <> nil) and Assigned(Grid.Core) and not Grid.fFollowingCore and (Row >= 0) then
    Grid.Core.CurrentRow := Row;
  inherited;
end;

procedure TBoldGridModelFMX.DoColumnAdded(const Column: TColumn);
begin
  inherited;
  if (Grid <> nil) and Assigned(Grid.Core) and (Column is TBoldGridColumnFMX) and
     Assigned(TBoldGridColumnFMX(Column).CoreColumn) then
    Grid.Core.AddColumn(TBoldGridColumnFMX(Column).CoreColumn);
end;

procedure TBoldGridModelFMX.DoColumnRemoved(const Column: TColumn);
begin
  if (Grid <> nil) and (Column is TBoldGridColumnFMX) and TBoldGridColumnFMX(Column).IsColumnOf(Grid.Core) then
    Grid.Core.RemoveColumn(TBoldGridColumnFMX(Column).CoreColumn);
  inherited;
end;

{ TBoldGridFilterCheckFMX }

constructor TBoldGridFilterCheckFMX.Create(AOwner: TComponent);
begin
  inherited;
  CanFocus := True;
  Width := cFilterEditHeight;
  Height := cFilterEditHeight;
  fColor := TAlphaColors.Black;
  ShowHint := True;
  UpdateHint;
end;

procedure TBoldGridFilterCheckFMX.SetCheckFilter(Value: TBoldGridCheckFilter);
begin
  if Value = fCheckFilter then
    Exit;
  fCheckFilter := Value;
  UpdateHint;
  Repaint;
end;

procedure TBoldGridFilterCheckFMX.SetColor(Value: TAlphaColor);
begin
  if Value = fColor then
    Exit;
  fColor := Value;
  Repaint;
end;

procedure TBoldGridFilterCheckFMX.UpdateHint;
begin
  case fCheckFilter of
    bcfChecked: Hint := sFilterCheckChecked;
    bcfUnchecked: Hint := sFilterCheckUnchecked;
  else
    Hint := sFilterCheckNone;
  end;
end;

procedure TBoldGridFilterCheckFMX.Cycle;
begin
  if Assigned(fOnCycle) then
    fOnCycle(Self);
end;

procedure TBoldGridFilterCheckFMX.Click;
begin
  inherited;
  Cycle;
end;

{ Space, as FMX's TCheckBox takes it }
procedure TBoldGridFilterCheckFMX.KeyDown(var Key: Word; var KeyChar: WideChar; Shift: TShiftState);
begin
  inherited;
  if KeyChar = ' ' then
  begin
    Cycle;
    KeyChar := #0;
  end;
end;

{ A thicker frame while focused }
procedure TBoldGridFilterCheckFMX.Paint;
begin
  DrawCheckBox(Canvas, LocalRect, cFilterMarks[fCheckFilter], fColor, AbsoluteOpacity, IsFocused);
end;

{ TBoldGridFMX }

constructor TBoldGridFMX.Create(AOwner: TComponent);
begin
  inherited;
  fCore := TBoldGridCore.Create(Self);
  fCore.OnRowsChanged := CoreRowsChanged;
  fCore.OnCellChanged := CoreCellChanged;
  fCore.OnCurrentRowChanged := CoreCurrentRowChanged;
  fCore.OnSortChanged := CoreSortChanged;
  fCore.OnFilterChanged := CoreFilterChanged;
  fFilterRow := True;
  fFilterRowShortCut := cBoldGridFilterRowShortCut;
  // The grid's own handlers; the published events are called from them
  Model.OnHeaderClick := ModelHeaderClick;
  Model.OnDrawColumnHeader := ModelDrawColumnHeader;
  // The rows come from the handle
  RowCount := 0;
end;

destructor TBoldGridFMX.Destroy;
begin
  // Before the columns: they only lose their core
  FreeAndNil(fCore);
  inherited;
end;

function TBoldGridFMX.DefineModelClass: TDataModelClass;
begin
  Result := TBoldGridModelFMX;
end;

{ FMX finds a control's presentation by a name made from its class. This
  unit registers TStyledBoldGridFMX under TBoldGridFMX's name, which also
  serves a class derived from TBoldGridFMX; any other control type gets
  what FMX has for TCustomGrid. }
function TBoldGridFMX.DefinePresentationName: string;
begin
  if ControlType = TControlType.Styled then
    Result := TPresentationProxyFactory.GeneratePresentationName(TBoldGridFMX, ControlType)
  else
    Result := TPresentationProxyFactory.GeneratePresentationName(TCustomGrid, ControlType);
end;

function TBoldGridFMX.GetDefaultStyleLookupName: string;
begin
  Result := 'gridstyle';
end;

procedure TBoldGridFMX.Loaded;
begin
  inherited;
  // The handle and the columns' filters were read in any order
  fCore.Loaded;
end;

function TBoldGridFMX.GetBoldHandle: TBoldAbstractListHandle;
begin
  Result := fCore.BoldHandle;
end;

procedure TBoldGridFMX.SetBoldHandle(Value: TBoldAbstractListHandle);
begin
  fCore.BoldHandle := Value;
end;

function TBoldGridFMX.GetBoldProperties: TBoldListAsFollowerListController;
begin
  Result := fCore.BoldProperties;
end;

procedure TBoldGridFMX.SetBoldProperties(Value: TBoldListAsFollowerListController);
begin
  fCore.BoldProperties.Assign(Value);
end;

function TBoldGridFMX.AddColumn(const AExpression, AHeader: string): TBoldGridColumnFMX;
begin
  Result := TBoldGridColumnFMX.Create(Owner);
  Result.BoldProperties.Expression := AExpression;
  Result.Header := AHeader;
  Result.Parent := Self;
end;

function TBoldGridFMX.Element(ARow: Integer): TBoldElement;
begin
  Result := fCore.Element(ARow);
end;

function TBoldGridFMX.CanAppend: Boolean;
begin
  Result := fCore.CanAppend;
end;

function TBoldGridFMX.Append: TBoldElement;
begin
  Result := fCore.Append;
end;

function TBoldGridFMX.CanDeleteRow(ARow: Integer): Boolean;
begin
  Result := fCore.CanDeleteRow(ARow);
end;

procedure TBoldGridFMX.DeleteRow(ARow: Integer);
begin
  fCore.DeleteRow(ARow);
end;

procedure TBoldGridFMX.SortBy(AColumn: TBoldGridColumnFMX; ADirection: TBoldGridSortDirection);
begin
  if Assigned(AColumn) then
    fCore.SortBy(AColumn.CoreColumn, ADirection)
  else
    fCore.SortBy(nil, bsdNone);
end;

procedure TBoldGridFMX.ClearFilters;
begin
  fCore.ClearFilters;
end;

function TBoldGridFMX.StyledBoldGrid: TStyledBoldGridFMX;
begin
  if Presentation is TStyledBoldGridFMX then
    Result := TStyledBoldGridFMX(Presentation)
  else
    Result := nil;
end;

function TBoldGridFMX.FilterEdit(AColumn: TBoldGridColumnFMX): TEdit;
begin
  if StyledBoldGrid <> nil then
    Result := StyledBoldGrid.FilterEdit(AColumn)
  else
    Result := nil;
end;

function TBoldGridFMX.FilterCheck(AColumn: TBoldGridColumnFMX): TBoldGridFilterCheckFMX;
begin
  if StyledBoldGrid <> nil then
    Result := StyledBoldGrid.FilterCheck(AColumn)
  else
    Result := nil;
end;

procedure TBoldGridFMX.ToggleFilterRow;
begin
  if StyledBoldGrid <> nil then
    StyledBoldGrid.ToggleFilterRow
  else
    FilterRow := not FilterRow;
end;

function TBoldGridFMX.ToggleCell(AColumn: TBoldGridColumnFMX; ARow: Integer): Boolean;
begin
  Result := Assigned(AColumn) and AColumn.IsColumnOf(fCore) and AColumn.IsCheckBoxColumn and
    (TGridOption.Editing in Options) and not ReadOnly and not AColumn.ReadOnly and AColumn.Enabled and
    fCore.ToggleCell(AColumn.CoreColumn.Index, ARow);
end;

procedure TBoldGridFMX.SetFilterRow(Value: Boolean);
begin
  if Value = fFilterRow then
    Exit;
  fFilterRow := Value;
  if StyledBoldGrid <> nil then
    StyledBoldGrid.UpdateFilterRow;
end;

{ A FilterText set in code shows in the filter row }
procedure TBoldGridFMX.CoreFilterChanged(Sender: TObject);
begin
  if StyledBoldGrid <> nil then
    StyledBoldGrid.LayoutFilterRow;
end;

{ The index in the grid of the column with that index in the core, -1 when
  it has none }
function TBoldGridFMX.ColumnIndexOf(ACoreIndex: Integer): Integer;
var
  i: Integer;
begin
  for i := 0 to ColumnCount - 1 do
    if (Columns[i] is TBoldGridColumnFMX) and TBoldGridColumnFMX(Columns[i]).IsColumnOf(fCore) and
       (TBoldGridColumnFMX(Columns[i]).CoreColumn.Index = ACoreIndex) then
      Exit(i);
  Result := -1;
end;

procedure TBoldGridFMX.CoreRowsChanged(Sender: TObject);
begin
  // Rows may have been added, removed or moved: no cached value is safe
  Model.ClearCache;
  if RowCount <> fCore.RowCount then
    RowCount := fCore.RowCount
  else
    Model.ContentChanged;
end;

procedure TBoldGridFMX.CoreCellChanged(Sender: TBoldGridCore; ACol, ARow: Integer);
var
  Index: Integer;
begin
  Index := ColumnIndexOf(ACol);
  if Index >= 0 then
    Model.DataChanged(Index, ARow);
end;

procedure TBoldGridFMX.CoreCurrentRowChanged(Sender: TObject);
begin
  if Row = fCore.CurrentRow then
    Exit;
  fFollowingCore := True;
  try
    Row := fCore.CurrentRow;
  finally
    fFollowingCore := False;
  end;
end;

{ The arrows in the header show the new sort column; the rows come when Bold
  shows them }
procedure TBoldGridFMX.CoreSortChanged(Sender: TObject);
begin
  Repaint;
end;

procedure TBoldGridFMX.ModelHeaderClick(Column: TColumn);
begin
  if (Column is TBoldGridColumnFMX) and TBoldGridColumnFMX(Column).IsColumnOf(fCore) and
     fCore.CanSortAndFilter then
    fCore.ToggleSort(TBoldGridColumnFMX(Column).CoreColumn);
  if Assigned(fOnHeaderClick) then
    fOnHeaderClick(Column);
end;

{ The colour of the header's text in the grid's style }
function TBoldGridFMX.HeaderTextColor(AColumn: TColumn): TAlphaColor;
var
  StyledGrid: TStyledGrid;
  i: Integer;
begin
  if Presentation is TStyledGrid then
  begin
    StyledGrid := TStyledGrid(Presentation);
    // HeaderItem casts every item, also the header's last, empty one
    for i := 0 to StyledGrid.HeaderItemCount - 1 do
      if (TObject(StyledGrid.HeaderItem[i]) is TGridHeaderItem) and (StyledGrid.HeaderItem[i].Column = AColumn) then
        Exit(StyledGrid.HeaderItem[i].ResultingTextSettings.FontColor);
  end;
  Result := TextSettings.FontColor;
end;

{ A small triangle at the right of the header: up when ascending, down when
  descending }
procedure DrawSortArrow(const ACanvas: TCanvas; const ABounds: TRectF;
  ADirection: TBoldGridSortDirection; AColor: TAlphaColor);
const
  cWidth = 8;
  cHeight = 4;
  cMargin = 6;
var
  Arrow: TPolygon;
  X, Y, Tip, Base: Single;
  State: TCanvasSaveState;
begin
  if (ADirection = bsdNone) or (ABounds.Width < 2 * cWidth) then
    Exit;
  X := ABounds.Right - cMargin - cWidth;
  Y := (ABounds.Top + ABounds.Bottom) / 2;
  if ADirection = bsdAscending then
  begin
    Tip := Y - cHeight / 2;
    Base := Y + cHeight / 2;
  end
  else
  begin
    Tip := Y + cHeight / 2;
    Base := Y - cHeight / 2;
  end;
  SetLength(Arrow, 3);
  Arrow[0] := TPointF.Create(X, Base);
  Arrow[1] := TPointF.Create(X + cWidth, Base);
  Arrow[2] := TPointF.Create(X + cWidth / 2, Tip);
  State := ACanvas.SaveState;
  try
    ACanvas.Fill.Kind := TBrushKind.Solid;
    ACanvas.Fill.Color := AColor;
    ACanvas.FillPolygon(Arrow, 1);
  finally
    ACanvas.RestoreState(State);
  end;
end;

procedure TBoldGridFMX.ModelDrawColumnHeader(Sender: TObject; const Canvas: TCanvas;
  const Column: TColumn; const Bounds: TRectF);
begin
  if Assigned(fOnDrawColumnHeader) then
    fOnDrawColumnHeader(Sender, Canvas, Column, Bounds);
  if (Column is TBoldGridColumnFMX) and TBoldGridColumnFMX(Column).IsColumnOf(fCore) then
    DrawSortArrow(Canvas, Bounds, TBoldGridColumnFMX(Column).SortDirection, HeaderTextColor(Column));
end;

{ TStyledBoldGridFMX }

constructor TStyledBoldGridFMX.Create(AOwner: TComponent);
begin
  inherited;
  fFilterEdits := TList<TEdit>.Create;
  fFilterChecks := TList<TBoldGridFilterCheckFMX>.Create;
end;

destructor TStyledBoldGridFMX.Destroy;
begin
  FreeFilterBand;
  FreeAndNil(fFilterEdits);
  FreeAndNil(fFilterChecks);
  inherited;
end;

function TStyledBoldGridFMX.BoldGrid: TBoldGridFMX;
begin
  if (Model <> nil) and (Model.Owner is TBoldGridFMX) then
    Result := TBoldGridFMX(Model.Owner)
  else
    Result := nil;
end;

function TStyledBoldGridFMX.FilterRowShown: Boolean;
begin
  Result := (fHeader <> nil) and (BoldGrid <> nil) and BoldGrid.FilterRow;
end;

procedure TStyledBoldGridFMX.ApplyStyle;
begin
  inherited;
  if FindStyleResource<THeader>('header', fHeader) then
  begin
    fHeaderHeight := fHeader.Height;
    fHeaderPaddingBottom := fHeader.Padding.Bottom;
  end
  else
    fHeader := nil;
  UpdateFilterRow;
end;

procedure TStyledBoldGridFMX.FreeStyle;
begin
  // The band is in the header, which goes with the style
  FreeFilterBand;
  fHeader := nil;
  inherited;
end;

procedure TStyledBoldGridFMX.FreeFilterBand;
begin
  if Assigned(fFilterEdits) then
    fFilterEdits.Clear;
  if Assigned(fFilterChecks) then
    fFilterChecks.Clear;
  // Its edits and checks go with it
  FreeAndNil(fFilterBand);
end;

procedure TStyledBoldGridFMX.UpdateFilterRow;
var
  BandHeight: Single;
begin
  if fHeader = nil then
    Exit;
  if FilterRowShown then
  begin
    if fFilterBand = nil then
    begin
      fFilterBand := TLayout.Create(nil);
      fFilterBand.Stored := False;
      fFilterBand.Locked := True;
      fFilterBand.HitTest := False;
      fFilterBand.Parent := fHeader;
    end;
    fFilterBand.Visible := True;
    BandHeight := cFilterEditHeight + 2 * cFilterEditMargin;
    fHeader.Padding.Bottom := fHeaderPaddingBottom + BandHeight;
    fHeader.Height := fHeaderHeight + BandHeight;
    LayoutFilterRow;
  end
  else
  begin
    // Hidden, not freed: the key that hides the row may be one of its
    // controls' (ToggleFilterRow). The focus goes back to the grid.
    if FilterRowHasFocus and (BoldGrid <> nil) then
      BoldGrid.SetFocus;
    if fFilterBand <> nil then
      fFilterBand.Visible := False;
    fHeader.Padding.Bottom := fHeaderPaddingBottom;
    fHeader.Height := fHeaderHeight;
  end;
end;

function TStyledBoldGridFMX.NewFilterEdit: TEdit;
begin
  // Freed with the band, its parent
  Result := TEdit.Create(nil);
  Result.Stored := False;
  Result.Locked := True;
  Result.OnChangeTracking := FilterEditChangeTracking;
  Result.OnKeyDown := FilterControlKeyDown;
  Result.Parent := fFilterBand;
end;

function TStyledBoldGridFMX.NewFilterCheck: TBoldGridFilterCheckFMX;
begin
  // Freed with the band, its parent
  Result := TBoldGridFilterCheckFMX.Create(nil);
  Result.Stored := False;
  Result.Locked := True;
  Result.OnCycle := FilterCheckCycle;
  Result.OnKeyDown := FilterControlKeyDown;
  Result.Parent := fFilterBand;
end;

procedure TStyledBoldGridFMX.LayoutFilterRow;
var
  i, UsedEdits, UsedChecks: Integer;
  Grid: TBoldGridFMX;
  Item: THeaderItem;
  Column: TBoldGridColumnFMX;
  Edit: TEdit;
  Check: TBoldGridFilterCheckFMX;
  CanFilter: Boolean;
  Bounds: TRectF;
  Middle: Single;
begin
  Grid := BoldGrid;
  // The grid frees its core before its presentation
  if (fFilterBand = nil) or (fHeader = nil) or (Grid = nil) or (Grid.Core = nil) or not Grid.FilterRow then
    Exit;
  // Under the header items, above the style's own bottom padding
  Bounds := TRectF.Create(0, fHeaderHeight - fHeaderPaddingBottom, fHeader.Width,
    fHeaderHeight - fHeaderPaddingBottom + cFilterEditHeight + 2 * cFilterEditMargin);
  if fFilterBand.BoundsRect <> Bounds then
    fFilterBand.BoundsRect := Bounds;
  CanFilter := Grid.Core.CanSortAndFilter;
  UsedEdits := 0;
  UsedChecks := 0;
  for i := 0 to fHeader.Count - 1 do
  begin
    Item := fHeader.Items[i];
    // The header's last item is no column's
    if not (Item is TGridHeaderItem) or not (TGridHeaderItem(Item).Column is TBoldGridColumnFMX) then
      Continue;
    Column := TBoldGridColumnFMX(TGridHeaderItem(Item).Column);
    if not Column.IsColumnOf(Grid.Core) then
      Continue;
    if Column.CoreColumn.IsBoolean then
    begin
      if UsedChecks = fFilterChecks.Count then
        fFilterChecks.Add(NewFilterCheck);
      Check := fFilterChecks[UsedChecks];
      Inc(UsedChecks);
      Check.TagObject := Column;
      // A square in the middle of the column
      Middle := Item.Position.X + Item.Width / 2;
      Bounds := TRectF.Create(Middle - cFilterEditHeight / 2, cFilterEditMargin, Middle + cFilterEditHeight / 2,
        cFilterEditMargin + cFilterEditHeight);
      if Check.BoundsRect <> Bounds then
        Check.BoundsRect := Bounds;
      Check.Visible := Item.Visible and (Item.Width > cFilterEditHeight);
      Check.Enabled := CanFilter;
      Check.Color := Grid.HeaderTextColor(Column);
      Check.CheckFilter := Column.CheckFilter;
      Continue;
    end;
    if UsedEdits = fFilterEdits.Count then
      fFilterEdits.Add(NewFilterEdit);
    Edit := fFilterEdits[UsedEdits];
    Inc(UsedEdits);
    Edit.TagObject := Column;
    Bounds := TRectF.Create(Item.Position.X + cFilterEditMargin, cFilterEditMargin,
      Item.Position.X + Max(Item.Width - cFilterEditMargin, cFilterEditMargin), cFilterEditMargin + cFilterEditHeight);
    if Edit.BoundsRect <> Bounds then
      Edit.BoundsRect := Bounds;
    Edit.Visible := Item.Visible and (Item.Width > 2 * cFilterEditMargin);
    Edit.Enabled := CanFilter;
    if not Edit.IsFocused and (Edit.Text <> Column.FilterText) then
    begin
      fSettingFilterText := True;
      try
        Edit.Text := Column.FilterText;
      finally
        fSettingFilterText := False;
      end;
    end;
  end;
  for i := UsedEdits to fFilterEdits.Count - 1 do
  begin
    fFilterEdits[i].Visible := False;
    fFilterEdits[i].TagObject := nil;
  end;
  for i := UsedChecks to fFilterChecks.Count - 1 do
  begin
    fFilterChecks[i].Visible := False;
    fFilterChecks[i].TagObject := nil;
  end;
end;

{ Before the children paint, every change to the header has been laid out }
procedure TStyledBoldGridFMX.PaintChildren;
begin
  LayoutFilterRow;
  inherited;
end;

{ The column of an edit or a check, nil when the column has gone since the
  control was laid out }
function TStyledBoldGridFMX.ColumnOfControl(AControl: TControl): TBoldGridColumnFMX;
var
  i: Integer;
  Grid: TBoldGridFMX;
begin
  Result := nil;
  Grid := BoldGrid;
  if (Grid = nil) or (Grid.Core = nil) or (AControl.TagObject = nil) then
    Exit;
  for i := 0 to ColumnCount - 1 do
    if (TObject(Columns[i]) = AControl.TagObject) and (Columns[i] is TBoldGridColumnFMX) and
       TBoldGridColumnFMX(Columns[i]).IsColumnOf(Grid.Core) then
      Exit(TBoldGridColumnFMX(Columns[i]));
end;

procedure TStyledBoldGridFMX.FilterEditChangeTracking(Sender: TObject);
var
  Column: TBoldGridColumnFMX;
begin
  if fSettingFilterText or not (Sender is TEdit) then
    Exit;
  Column := ColumnOfControl(TEdit(Sender));
  if Column <> nil then
    Column.FilterText := TEdit(Sender).Text;
end;

{ The column's CheckFilter goes to its next state; the core tells the grid,
  which lays the row out with it }
procedure TStyledBoldGridFMX.FilterCheckCycle(Sender: TObject);
var
  Column: TBoldGridColumnFMX;
begin
  if not (Sender is TBoldGridFilterCheckFMX) then
    Exit;
  Column := ColumnOfControl(TBoldGridFilterCheckFMX(Sender));
  if Column <> nil then
    Column.CoreColumn.CycleCheckFilter;
end;

{ The edit or check of the column, as last laid out }
function TStyledBoldGridFMX.FilterControl(AColumn: TColumn): TControl;
var
  Edit: TEdit;
  Check: TBoldGridFilterCheckFMX;
begin
  Result := nil;
  if AColumn = nil then
    Exit;
  for Edit in fFilterEdits do
    if Edit.TagObject = AColumn then
      Exit(Edit);
  for Check in fFilterChecks do
    if Check.TagObject = AColumn then
      Exit(Check);
end;

function TStyledBoldGridFMX.FilterEdit(AColumn: TColumn): TEdit;
var
  Control: TControl;
begin
  Result := nil;
  if not FilterRowShown then
    Exit;
  LayoutFilterRow;
  Control := FilterControl(AColumn);
  if Control is TEdit then
    Result := TEdit(Control);
end;

function TStyledBoldGridFMX.FilterCheck(AColumn: TColumn): TBoldGridFilterCheckFMX;
var
  Control: TControl;
begin
  Result := nil;
  if not FilterRowShown then
    Exit;
  LayoutFilterRow;
  Control := FilterControl(AColumn);
  if Control is TBoldGridFilterCheckFMX then
    Result := TBoldGridFilterCheckFMX(Control);
end;

function TStyledBoldGridFMX.FilterRowHasFocus: Boolean;
var
  Edit: TEdit;
  Check: TBoldGridFilterCheckFMX;
begin
  for Edit in fFilterEdits do
    if Edit.IsFocused then
      Exit(True);
  for Check in fFilterChecks do
    if Check.IsFocused then
      Exit(True);
  Result := False;
end;

{ The filter of the selected column takes the focus; when it cannot, the
  first filter from the left that can }
procedure TStyledBoldGridFMX.FocusFilterRow;
var
  i: Integer;
  Grid: TBoldGridFMX;
  Target: TControl;
  Item: THeaderItem;
begin
  Grid := BoldGrid;
  if not FilterRowShown then
    Exit;
  LayoutFilterRow;
  Target := nil;
  if (Grid.ColumnIndex >= 0) and (Grid.ColumnIndex < Grid.ColumnCount) then
    Target := FilterControl(Grid.Columns[Grid.ColumnIndex]);
  if not CanFocusFilter(Target) then
  begin
    Target := nil;
    for i := 0 to fHeader.Count - 1 do
    begin
      Item := fHeader.Items[i];
      if (Item is TGridHeaderItem) and CanFocusFilter(FilterControl(TGridHeaderItem(Item).Column)) then
      begin
        Target := FilterControl(TGridHeaderItem(Item).Column);
        Break;
      end;
    end;
  end;
  if Target <> nil then
    Target.SetFocus;
end;

procedure TStyledBoldGridFMX.ToggleFilterRow;
var
  Grid: TBoldGridFMX;
begin
  Grid := BoldGrid;
  if Grid = nil then
    Exit;
  Grid.FilterRow := not Grid.FilterRow;
  if Grid.FilterRow then
    FocusFilterRow;
end;

{ The grid's FilterRowShortCut shows or hides the row; True when it was that
  key, which is then taken }
function TStyledBoldGridFMX.FilterRowKey(var Key: Word; var KeyChar: WideChar; Shift: TShiftState): Boolean;
var
  Grid: TBoldGridFMX;
begin
  Grid := BoldGrid;
  Result := (Grid <> nil) and (Key <> 0) and (Grid.FilterRowShortCut <> scNone) and
    (KeyShortCut(Key, Shift) = Grid.FilterRowShortCut);
  if Result then
  begin
    Key := 0;
    KeyChar := #0;
    ToggleFilterRow;
  end;
end;

{ A key in an edit or check of the filter row; FMX gives it to the focused
  control only }
procedure TStyledBoldGridFMX.FilterControlKeyDown(Sender: TObject; var Key: Word; var KeyChar: WideChar;
  Shift: TShiftState);
begin
  FilterRowKey(Key, KeyChar, Shift);
end;

{ After the grid's OnKeyDown, which a form may take the key in. Space on a
  check box toggles it, as on a check box control. }
procedure TStyledBoldGridFMX.KeyDown(var Key: Word; var KeyChar: WideChar; Shift: TShiftState);
begin
  if FilterRowKey(Key, KeyChar, Shift) then
    Exit;
  if (KeyChar = ' ') and (Shift * [ssCtrl, ssAlt, ssCommand] = []) and ToggleSelectedCell then
  begin
    Key := 0;
    KeyChar := #0;
    Exit;
  end;
  inherited;
end;

{ The check box of the selected cell, when it is one that can be toggled }
function TStyledBoldGridFMX.ToggleSelectedCell: Boolean;
var
  Grid: TBoldGridFMX;
begin
  Grid := BoldGrid;
  Result := (Grid <> nil) and (Grid.ColumnIndex >= 0) and (Grid.ColumnIndex < Grid.ColumnCount) and
    (Grid.Columns[Grid.ColumnIndex] is TBoldGridColumnFMX) and
    Grid.ToggleCell(TBoldGridColumnFMX(Grid.Columns[Grid.ColumnIndex]), Grid.Row);
end;

{ The check box cell under a point in absolute coordinates, when the point
  is on its box: in the middle of the column, under its header item }
function TStyledBoldGridFMX.CheckBoxAt(const APoint: TPointF; out AColumn: TBoldGridColumnFMX;
  out ARow: Integer): Boolean;
var
  Grid: TBoldGridFMX;
  Local: TPointF;
  Col, i: Integer;
  Item: THeaderItem;
  Middle: Single;
begin
  Result := False;
  AColumn := nil;
  ARow := -1;
  Grid := BoldGrid;
  if (Grid = nil) or (fHeader = nil) then
    Exit;
  Local := Grid.AbsoluteToLocal(APoint);
  if not Grid.CellByPoint(Local.X, Local.Y, Col, ARow) or (Col < 0) or (Col >= Grid.ColumnCount) or
     not (Grid.Columns[Col] is TBoldGridColumnFMX) then
    Exit;
  AColumn := TBoldGridColumnFMX(Grid.Columns[Col]);
  if not AColumn.IsCheckBoxColumn then
    Exit;
  for i := 0 to fHeader.Count - 1 do
  begin
    Item := fHeader.Items[i];
    if (Item is TGridHeaderItem) and (TGridHeaderItem(Item).Column = AColumn) then
    begin
      Middle := Item.LocalToAbsolute(TPointF.Create(Item.Width / 2, 0)).X;
      Exit(Abs(APoint.X - Middle) <= cFilterCheckBox / 2 + cFilterEditMargin);
    end;
  end;
end;

{ A press on a check box; the cell click that follows toggles it, after the
  grid has selected the cell. A double click toggles once. }
procedure TStyledBoldGridFMX.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Single);
var
  Column: TBoldGridColumnFMX;
  Row: Integer;
begin
  fPressedCheckColumn := nil;
  if (Button = TMouseButton.mbLeft) and CheckBoxAt(LocalToAbsolute(TPointF.Create(X, Y)), Column, Row) then
  begin
    fPressedCheckColumn := Column;
    fPressedCheckRow := Row;
  end;
  inherited;
end;

{ Before the form's OnCellClick }
procedure TStyledBoldGridFMX.CellClick(const Column: TColumn; const Row: Integer);
begin
  if (Column <> nil) and (Column = fPressedCheckColumn) and (Row = fPressedCheckRow) and (BoldGrid <> nil) then
  begin
    fPressedCheckColumn := nil;
    BoldGrid.ToggleCell(TBoldGridColumnFMX(Column), Row);
  end;
  inherited;
end;

initialization
  // A form file names its columns by class: the reader finds them only when
  // they are registered. Not with TColumnClasses, which would offer the Bold
  // column in the Items Editor of every FMX grid.
  RegisterFmxClasses([TBoldGridFMX, TBoldGridColumnFMX]);
  TPresentationProxyFactory.Current.Register(TBoldGridFMX, TControlType.Styled,
    TStyledPresentationProxy<TStyledBoldGridFMX>);

finalization
  TPresentationProxyFactory.Current.Unregister(TBoldGridFMX, TControlType.Styled,
    TStyledPresentationProxy<TStyledBoldGridFMX>);
  UnRegisterClasses([TBoldGridFMX, TBoldGridColumnFMX]);

end.
