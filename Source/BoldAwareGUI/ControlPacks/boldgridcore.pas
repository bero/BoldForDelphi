unit BoldGridCore;

{ The part of a Bold-aware grid that does not depend on a GUI framework
  (#140). It holds the columns and the OCL expressions of their cells, the
  rows of a list handle, the text of each cell, and the current row, which
  follows the handle's current element both ways. It tells the grid when
  something changed. All of it goes through Bold's followers, as in the VCL
  TBoldGrid.

  A grid of a framework only connects its drawing and its input to it:
  TBoldGridFMX an FMX TGrid, a later LCL grid (#141) an LCL one. No VCL, FMX
  or LCL unit is used, so it is in Bold.lpk and both test suites test it
  without a form.

  Rows: the list follower makes a row follower for every element; a row is
  active, and its cells followed, while it is in the active range, which the
  grid sets to the rows it shows (SetVisibleRows). Cells: a cell's follower
  is made when its text is first asked for, as in TBoldGrid.

  Editing goes through the cell's follower, as in TBoldGrid: EditCell takes
  the text being typed, ApplyCell writes it to the element (the column's
  ApplyPolicy decides whether that happens already while typing), and
  DiscardCell takes it back. A new row is created in the handle's
  MutableList, which is the list before a comparer or a filter (#142). }

interface

uses
  Classes,
  BoldElements,
  BoldControlPack,
  BoldStringControlPack,
  BoldListListControlPack,
  BoldControllerListControlPack,
  BoldListHandleFollower,
  BoldAbstractListHandle;

type
  TBoldGridCore = class;

  { A column: the OCL expression of its cells is in BoldProperties. A column
    of the framework's grid owns one and frees it with itself. It exists
    before it is added to a core and after it is removed from one, with its
    expression: a form designer reads a column's properties before the grid
    takes the column in. }
  TBoldGridCoreColumn = class(TPersistent)
  private
    fCore: TBoldGridCore;
    fBoldProperties: TBoldStringFollowerController;
    fTitle: string;
    function GetIndex: Integer;
    procedure SetBoldProperties(Value: TBoldStringFollowerController);
  public
    { AOwningComponent: the column of the framework's grid, or the grid }
    constructor Create(AOwningComponent: TComponent);
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    property Core: TBoldGridCore read fCore;
    property Index: Integer read GetIndex;
  published
    property BoldProperties: TBoldStringFollowerController read fBoldProperties write SetBoldProperties;
    property Title: string read fTitle write fTitle;
  end;

  TBoldGridCoreCellEvent = procedure(Sender: TBoldGridCore; ACol, ARow: Integer) of object;

  TBoldGridCore = class
  private
    fOwningComponent: TComponent;
    fColumnControllers: TBoldControllerList;
    fListController: TBoldListAsFollowerListController;
    fHandleFollower: TBoldListHandleFollower;
    fColumns: TList;
    fCurrentRow: Integer;
    // Append's element, whose row becomes current once it is shown
    fAppended: TBoldElement;
    fOnRowsChanged: TNotifyEvent;
    fOnCellChanged: TBoldGridCoreCellEvent;
    fOnCurrentRowChanged: TNotifyEvent;
    function GetBoldHandle: TBoldAbstractListHandle;
    procedure SetBoldHandle(Value: TBoldAbstractListHandle);
    function GetColumn(Index: Integer): TBoldGridCoreColumn;
    function GetColumnCount: Integer;
    function GetFollower: TBoldFollower;
    function GetRowCount: Integer;
    function GetCurrentRow: Integer;
    procedure SetCurrentRow(Value: Integer);
    function GetContextType: TBoldElementTypeInfo;
    function RowFollower(ARow: Integer): TBoldFollower;
    function CellFollower(ACol, ARow: Integer): TBoldFollower;
    procedure EnsureRowActive(ARow: Integer);
    procedure _AfterMakeListUptoDate(Follower: TBoldFollower);
    procedure _AfterMakeCellUptoDate(Follower: TBoldFollower);
    function EditableCell(ACol, ARow: Integer): TBoldFollower;
    procedure EnsureRowsShown;
  public
    { AOwningComponent is the grid; the followers report to its form }
    constructor Create(AOwningComponent: TComponent);
    destructor Destroy; override;
    { A new column at the end; free it to remove it }
    function NewColumn: TBoldGridCoreColumn;
    { Takes a column in at the end, out of the core it was in before }
    procedure AddColumn(AColumn: TBoldGridCoreColumn);
    { Lets a column go; it keeps its expression and can be added again }
    procedure RemoveColumn(AColumn: TBoldGridCoreColumn);
    procedure MoveColumn(ACurIndex, ANewIndex: Integer);
    { The text of a cell, '' outside the rows and the columns }
    function CellText(ACol, ARow: Integer): string;
    { The element of a row, nil outside the rows }
    function Element(ARow: Integer): TBoldElement;
    { The rows the grid shows: only they and a few around them are followed }
    procedure SetVisibleRows(AFirst, ALast: Integer);
    { True when the cell can be edited: its expression can be written to
      and the element allows it }
    function CanEditCell(ACol, ARow: Integer): Boolean;
    { The text being typed into a cell. It is written to the element now
      when the column's ApplyPolicy is bapChange, else by ApplyCell. Raises
      EBold when the cell is not there, so that no typed text is lost
      without a word. }
    procedure EditCell(ACol, ARow: Integer; const AText: string);
    { Writes what was typed into the cell to the element }
    procedure ApplyCell(ACol, ARow: Integer);
    { Takes back what was typed into the cell and not yet written }
    procedure DiscardCell(ACol, ARow: Integer);
    { EditCell and then ApplyCell, unless the column's ApplyPolicy is
      bapDemand: for a grid that hands over the finished text, as FMX does }
    procedure SetCellText(ACol, ARow: Integer; const AText: string);
    { True when a new element can be added to the handle's list }
    function CanAppend: Boolean;
    { Adds a new element to the handle's list (its MutableList) and makes
      its row the current row once the row is shown. Nil when it cannot. }
    function Append: TBoldElement;
    { True when the element of the row is an object that can be deleted }
    function CanDeleteRow(ARow: Integer): Boolean;
    { Deletes the object of the row }
    procedure DeleteRow(ARow: Integer);
    { The rows wait in Bold's display queue: OnRowsChanged comes when they
      are shown. A grid should not read cells then, as TBoldGrid does not
      draw them: reading one would show the rows from inside the grid's
      drawing. }
    function RowsPending: Boolean;
    property BoldHandle: TBoldAbstractListHandle read GetBoldHandle write SetBoldHandle;
    property BoldProperties: TBoldListAsFollowerListController read fListController;
    property Columns[Index: Integer]: TBoldGridCoreColumn read GetColumn;
    property ColumnCount: Integer read GetColumnCount;
    property RowCount: Integer read GetRowCount;
    { -1 when there is no row. Setting it moves the handle's current element. }
    property CurrentRow: Integer read GetCurrentRow write SetCurrentRow;
    property Follower: TBoldFollower read GetFollower;
    property OwningComponent: TComponent read fOwningComponent;
    { The rows were made up to date: their number or order may have changed }
    property OnRowsChanged: TNotifyEvent read fOnRowsChanged write fOnRowsChanged;
    { The text of one cell may have changed }
    property OnCellChanged: TBoldGridCoreCellEvent read fOnCellChanged write fOnCellChanged;
    { The current row moved, also when the handle's current element moved }
    property OnCurrentRowChanged: TNotifyEvent read fOnCurrentRowChanged write fOnCurrentRowChanged;
  end;

implementation

uses
  {$IFNDEF FPC}
  Types, // TList.Remove is inlined from it (H2443 without)
  {$ENDIF}
  SysUtils,
  BoldDefs,
  BoldControlPackDefs,
  BoldSystem;

type
  // Reaches the protected Display of the handle's follower
  TBoldListHandleFollowerAccess = class(TBoldListHandleFollower);

{ TBoldGridCoreColumn }

constructor TBoldGridCoreColumn.Create(AOwningComponent: TComponent);
begin
  inherited Create;
  fBoldProperties := TBoldStringFollowerController.Create(AOwningComponent);
end;

destructor TBoldGridCoreColumn.Destroy;
begin
  if Assigned(fCore) then
    fCore.RemoveColumn(Self);
  FreeAndNil(fBoldProperties);
  inherited;
end;

procedure TBoldGridCoreColumn.Assign(Source: TPersistent);
begin
  if Source is TBoldGridCoreColumn then
  begin
    BoldProperties := TBoldGridCoreColumn(Source).BoldProperties;
    Title := TBoldGridCoreColumn(Source).Title;
  end
  else
    inherited;
end;

function TBoldGridCoreColumn.GetIndex: Integer;
begin
  if Assigned(fCore) then
    Result := fCore.fColumns.IndexOf(Self)
  else
    Result := -1;
end;

procedure TBoldGridCoreColumn.SetBoldProperties(Value: TBoldStringFollowerController);
begin
  fBoldProperties.Assign(Value);
end;

{ TBoldGridCore }

constructor TBoldGridCore.Create(AOwningComponent: TComponent);
begin
  inherited Create;
  fOwningComponent := AOwningComponent;
  fColumns := TList.Create;
  fColumnControllers := TBoldControllerList.Create(AOwningComponent);
  fListController := TBoldListAsFollowerListController.Create(AOwningComponent, fColumnControllers);
  fListController.AfterMakeUptoDate := _AfterMakeListUptoDate;
  fListController.OnGetContextType := GetContextType;
  fHandleFollower := TBoldListHandleFollower.Create(AOwningComponent, fListController);
  fCurrentRow := -1;
end;

destructor TBoldGridCore.Destroy;
var
  i: Integer;
begin
  FreeAndNil(fHandleFollower);
  // The columns belong to the framework's grid; they only lose their core
  for i := fColumns.Count - 1 downto 0 do
    RemoveColumn(TBoldGridCoreColumn(fColumns[i]));
  FreeAndNil(fListController);
  FreeAndNil(fColumnControllers);
  FreeAndNil(fColumns);
  inherited;
end;

function TBoldGridCore.NewColumn: TBoldGridCoreColumn;
begin
  Result := TBoldGridCoreColumn.Create(OwningComponent);
  AddColumn(Result);
end;

procedure TBoldGridCore.AddColumn(AColumn: TBoldGridCoreColumn);
begin
  if AColumn.fCore = Self then
    Exit;
  if Assigned(AColumn.fCore) then
    AColumn.fCore.RemoveColumn(AColumn);
  AColumn.fCore := Self;
  AColumn.BoldProperties.AfterMakeUptoDate := _AfterMakeCellUptoDate;
  AColumn.BoldProperties.OnGetContextType := GetContextType;
  fColumns.Add(AColumn);
  fColumnControllers.Add(AColumn.BoldProperties);
end;

procedure TBoldGridCore.RemoveColumn(AColumn: TBoldGridCoreColumn);
begin
  if AColumn.fCore <> Self then
    Exit;
  fColumns.Remove(AColumn);
  // Remove, not Delete: the column owns its controller
  fColumnControllers.Remove(AColumn.BoldProperties);
  AColumn.BoldProperties.AfterMakeUptoDate := nil;
  AColumn.BoldProperties.OnGetContextType := nil;
  AColumn.fCore := nil;
end;

procedure TBoldGridCore.MoveColumn(ACurIndex, ANewIndex: Integer);
begin
  if ACurIndex = ANewIndex then
    Exit;
  fColumns.Move(ACurIndex, ANewIndex);
  fColumnControllers.Move(ACurIndex, ANewIndex);
end;

function TBoldGridCore.GetBoldHandle: TBoldAbstractListHandle;
begin
  Result := fHandleFollower.BoldHandle;
end;

procedure TBoldGridCore.SetBoldHandle(Value: TBoldAbstractListHandle);
begin
  fHandleFollower.BoldHandle := Value;
end;

function TBoldGridCore.GetColumn(Index: Integer): TBoldGridCoreColumn;
begin
  Result := TBoldGridCoreColumn(fColumns[Index]);
end;

function TBoldGridCore.GetColumnCount: Integer;
begin
  Result := fColumns.Count;
end;

function TBoldGridCore.GetFollower: TBoldFollower;
begin
  Result := fHandleFollower.Follower;
end;

{ The type an expression of a column is checked against, as in TBoldGrid }
function TBoldGridCore.GetContextType: TBoldElementTypeInfo;
begin
  if Assigned(BoldHandle) then
    Result := BoldHandle.StaticBoldType
  else
    Result := nil;
end;

function TBoldGridCore.GetRowCount: Integer;
begin
  if Assigned(Follower.Element) then
    Result := Follower.SubFollowerCount
  else
    Result := 0;
end;

function TBoldGridCore.GetCurrentRow: Integer;
begin
  if RowCount = 0 then
    Result := -1
  else
    Result := Follower.CurrentIndex;
end;

procedure TBoldGridCore.SetCurrentRow(Value: Integer);
begin
  if (Value < 0) or (Value >= RowCount) or (Value = CurrentRow) then
    Exit;
  fHandleFollower.SetFollowerIndex(Value);
  fCurrentRow := Value;
end;

function TBoldGridCore.RowFollower(ARow: Integer): TBoldFollower;
begin
  if (ARow < 0) or (ARow >= RowCount) then
    Result := nil
  else
    Result := Follower.SubFollowers[ARow];
end;

function TBoldGridCore.CellFollower(ACol, ARow: Integer): TBoldFollower;
var
  Row: TBoldFollower;
begin
  Result := nil;
  Row := RowFollower(ARow);
  if Assigned(Row) and (ACol >= 0) and (ACol < Row.SubFollowerCount) then
    Result := Row.SubFollowers[ACol];
end;

{ As TBoldGrid.EnsureRowActive: a row outside the active range widens it }
procedure TBoldGridCore.EnsureRowActive(ARow: Integer);
var
  Row: TBoldFollower;
begin
  if (ARow < 0) or (ARow >= RowCount) then
    Exit;
  Row := Follower.SubFollowers[ARow];
  if not Assigned(Row) or not Row.Active then
  begin
    fListController.SetActiveRange(Follower, ARow, ARow, 10);
    Follower.EnsureDisplayable;
  end;
end;

procedure TBoldGridCore.SetVisibleRows(AFirst, ALast: Integer);
begin
  if Assigned(Follower.Element) then
    fListController.SetActiveRange(Follower, AFirst, ALast, 10);
end;

{ The handle's follower waits when the handle has a new list, and has taken
  the list from the list follower until it is shown; the list follower waits
  when the list changed }
function TBoldGridCore.RowsPending: Boolean;
begin
  Result := fHandleFollower.IsInDisplayList or Follower.IsInDisplayList;
end;

function TBoldGridCore.CellText(ACol, ARow: Integer): string;
var
  Cell: TBoldFollower;
begin
  Result := '';
  if (ACol < 0) or (ACol >= ColumnCount) then
    Exit;
  EnsureRowActive(ARow);
  Cell := CellFollower(ACol, ARow);
  if Assigned(Cell) and Assigned(Cell.Controller) then
  begin
    Follower.EnsureDisplayable;
    Result := TBoldStringFollowerController(Cell.Controller).GetCurrentAsString(Cell);
  end;
end;

function TBoldGridCore.Element(ARow: Integer): TBoldElement;
var
  Row: TBoldFollower;
begin
  Row := RowFollower(ARow);
  if Assigned(Row) then
    Result := Row.Element
  else
    Result := nil;
end;

procedure TBoldGridCore._AfterMakeListUptoDate(Follower: TBoldFollower);
var
  NewCurrentRow: Integer;
  Row: Integer;
begin
  if Assigned(fOnRowsChanged) then
    fOnRowsChanged(Self);
  if Assigned(fAppended) then
  begin
    for Row := 0 to RowCount - 1 do
      if Element(Row) = fAppended then
      begin
        fAppended := nil;
        SetCurrentRow(Row);
        Break;
      end;
  end;
  NewCurrentRow := CurrentRow;
  if NewCurrentRow <> fCurrentRow then
  begin
    fCurrentRow := NewCurrentRow;
    if Assigned(fOnCurrentRowChanged) then
      fOnCurrentRowChanged(Self);
  end;
end;

{ Selecting a row moves the handle's current element, and the handle's
  follower then lets go of the list until Bold's display queue shows it
  again: until then there are no rows. An edit cannot wait for that, so the
  followers are shown first, as the display queue would show them. }
procedure TBoldGridCore.EnsureRowsShown;
begin
  if fHandleFollower.IsInDisplayList then
    TBoldListHandleFollowerAccess(fHandleFollower).Display;
  Follower.EnsureDisplayable;
end;

function TBoldGridCore.EditableCell(ACol, ARow: Integer): TBoldFollower;
begin
  Result := nil;
  if (ACol < 0) or (ACol >= ColumnCount) then
    Exit;
  EnsureRowsShown;
  EnsureRowActive(ARow);
  Result := CellFollower(ACol, ARow);
  if Assigned(Result) then
    Follower.EnsureDisplayable;
end;

function TBoldGridCore.CanEditCell(ACol, ARow: Integer): Boolean;
var
  Cell: TBoldFollower;
begin
  Cell := EditableCell(ACol, ARow);
  Result := Assigned(Cell) and Cell.MayModify;
end;

procedure TBoldGridCore.EditCell(ACol, ARow: Integer; const AText: string);
var
  Cell: TBoldFollower;
begin
  Cell := EditableCell(ACol, ARow);
  if not Assigned(Cell) then
    raise EBold.CreateFmt('%s.EditCell: there is no cell in column %d, row %d to take "%s"',
      [ClassName, ACol, ARow, AText]);
  TBoldStringFollowerController(Cell.Controller).MayHaveChanged(AText, Cell);
end;

procedure TBoldGridCore.ApplyCell(ACol, ARow: Integer);
var
  Cell: TBoldFollower;
begin
  EnsureRowsShown;
  Cell := CellFollower(ACol, ARow);
  if Assigned(Cell) then
    Cell.Apply;
end;

procedure TBoldGridCore.DiscardCell(ACol, ARow: Integer);
var
  Cell: TBoldFollower;
begin
  EnsureRowsShown;
  Cell := CellFollower(ACol, ARow);
  if Assigned(Cell) then
    Cell.DiscardChange;
end;

procedure TBoldGridCore.SetCellText(ACol, ARow: Integer; const AText: string);
var
  Cell: TBoldFollower;
begin
  EditCell(ACol, ARow, AText);
  Cell := CellFollower(ACol, ARow);
  if Assigned(Cell) and (Cell.Controller.ApplyPolicy <> bapDemand) then
    Cell.Apply;
end;

function TBoldGridCore.CanAppend: Boolean;
begin
  Result := Assigned(BoldHandle) and Assigned(BoldHandle.MutableList) and
    BoldHandle.MutableList.CanCreateNew;
end;

function TBoldGridCore.Append: TBoldElement;
begin
  if not CanAppend then
    Exit(nil);
  Result := BoldHandle.MutableList.AddNew;
  fAppended := Result;
end;

function TBoldGridCore.CanDeleteRow(ARow: Integer): Boolean;
var
  Elem: TBoldElement;
begin
  Elem := Element(ARow);
  Result := (Elem is TBoldObject) and TBoldObject(Elem).CanDelete;
end;

procedure TBoldGridCore.DeleteRow(ARow: Integer);
begin
  if CanDeleteRow(ARow) then
    TBoldObject(Element(ARow)).Delete;
end;

procedure TBoldGridCore._AfterMakeCellUptoDate(Follower: TBoldFollower);
begin
  if Assigned(fOnCellChanged) and Assigned(Follower.OwningFollower) then
    fOnCellChanged(Self, Follower.Index, Follower.OwningFollower.Index);
end;

end.
