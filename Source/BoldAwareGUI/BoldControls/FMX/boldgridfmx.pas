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
  expression in BoldProperties.

  Editing: a cell can be edited when its expression can be written to
  (TBoldGridColumnFMX.CanEdit asks the core for the selected row), and the
  finished text goes to the core, which writes it to the element. Append and
  DeleteRow add and delete objects; the grid has no keys or buttons for them,
  so a form calls them, from a navigator or a menu.

  Sorting and the filter row come in the next step (#140). }

interface

uses
  System.Classes,
  System.Rtti,
  FMX.Types,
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
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { The selected cell of this column can be edited }
    function CanEdit: Boolean; override;
    property CoreColumn: TBoldGridCoreColumn read fCoreColumn;
  published
    property BoldProperties: TBoldStringFollowerController read GetBoldProperties write SetBoldProperties;
  end;

  { The model of TBoldGridFMX: the cells' values come from the grid's core,
    and a selected row moves the handle's current element }
  TBoldGridModelFMX = class(TGridModel)
  private
    function Grid: TBoldGridFMX;
  protected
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
    function GetBoldHandle: TBoldAbstractListHandle;
    procedure SetBoldHandle(Value: TBoldAbstractListHandle);
    function GetBoldProperties: TBoldListAsFollowerListController;
    procedure SetBoldProperties(Value: TBoldListAsFollowerListController);
    function ColumnIndexOf(ACoreIndex: Integer): Integer;
    procedure CoreRowsChanged(Sender: TObject);
    procedure CoreCellChanged(Sender: TBoldGridCore; ACol, ARow: Integer);
    procedure CoreCurrentRowChanged(Sender: TObject);
  protected
    function DefineModelClass: TDataModelClass; override;
    function GetDefaultStyleLookupName: string; override;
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
    property OnHeaderClick;
    property OnColumnMoved;
    property OnDrawColumnHeader;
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
  System.SysUtils;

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

{ TBoldGridModelFMX }

function TBoldGridModelFMX.Grid: TBoldGridFMX;
begin
  if Owner is TBoldGridFMX then
    Result := TBoldGridFMX(Owner)
  else
    Result := nil;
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

function TBoldGridFMX.GetDefaultStyleLookupName: string;
begin
  Result := 'gridstyle';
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

end.
