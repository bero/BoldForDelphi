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
  shows only the rows whose text in that column contains it. The core does
  both through the handle; see BoldGridCore. }

interface

uses
  System.Classes,
  System.Types,
  System.UITypes,
  System.Rtti,
  FMX.Types,
  FMX.Graphics,
  FMX.Controls,
  FMX.Controls.Model,
  FMX.Grid,
  BoldElements,
  BoldControlPack,
  BoldStringControlPack,
  BoldListListControlPack,
  BoldAbstractListHandle,
  BoldGridCore;

type
  TBoldGridFMX = class;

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
    function GetSortDirection: TBoldGridSortDirection;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { The selected cell of this column can be edited }
    function CanEdit: Boolean; override;
    property CoreColumn: TBoldGridCoreColumn read fCoreColumn;
    { The direction the grid sorts by this column in, bsdNone when it does
      not sort by it }
    property SortDirection: TBoldGridSortDirection read GetSortDirection;
  published
    property BoldProperties: TBoldStringFollowerController read GetBoldProperties write SetBoldProperties;
    { Only rows whose text in this column contains it are shown,
      case-insensitive; '' shows every row }
    property FilterText: string read GetFilterText write SetFilterText;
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

  {$IFNDEF FPC}[ComponentPlatforms(pidWin32 or pidWin64 or pidLinux64)]{$ENDIF}
  TBoldGridFMX = class(TCustomGrid)
  private
    fCore: TBoldGridCore;
    // The grid is moving its selection to the core's current row
    fFollowingCore: Boolean;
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
    { Empties the FilterText of every column }
    procedure ClearFilters;
    property Core: TBoldGridCore read fCore;
  published
    property BoldHandle: TBoldAbstractListHandle read GetBoldHandle write SetBoldHandle;
    property BoldProperties: TBoldListAsFollowerListController read GetBoldProperties write SetBoldProperties;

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
    property OnFreeStyle;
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

implementation

uses
  System.SysUtils,
  System.Math.Vectors,
  FMX.Presentation.Factory,
  // Registers the styled grid presentation for TCustomGrid
  FMX.Grid.Style;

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
  Result := inherited CanEdit;
  if Result and Assigned(fCoreColumn) and Assigned(fCoreColumn.Core) and Assigned(Model) then
    Result := fCoreColumn.Core.CanEditCell(fCoreColumn.Index, Model.Row);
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

{ TBoldGridFMX }

constructor TBoldGridFMX.Create(AOwner: TComponent);
begin
  inherited;
  fCore := TBoldGridCore.Create(Self);
  fCore.OnRowsChanged := CoreRowsChanged;
  fCore.OnCellChanged := CoreCellChanged;
  fCore.OnCurrentRowChanged := CoreCurrentRowChanged;
  fCore.OnSortChanged := CoreSortChanged;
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

{ FMX finds a control's presentation by the name of its class, and
  FMX.Grid.Style registers the styled grid for TCustomGrid, TGrid and
  TStringGrid only: without this, a form shows an error text instead of the
  grid. TCustomGrid's name also serves a class derived from this one. }
function TBoldGridFMX.DefinePresentationName: string;
begin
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
    for i := 0 to StyledGrid.HeaderItemCount - 1 do
      if StyledGrid.HeaderItem[i].Column = AColumn then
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

end.
