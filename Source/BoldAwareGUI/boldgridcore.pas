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
  MutableList, which is the list before a comparer or a filter (#142).

  Sorting and filtering go through the handle, so that its current element,
  a master-detail and every other control on it see the same rows in the
  same order. They need a TBoldListHandle and are off at design time. While
  the grid sorts or filters, it puts its own TBoldComparer and TBoldFilter on
  the handle; they call the comparer and the filter that were on the handle
  before (the designer's), which come back when the grid no longer sorts or
  filters:
  - SortBy and ToggleSort sort by one column. Ties keep the designer's order,
    then the order of the list. The values compared are each row's value of
    the column's expression, computed once per sort: attributes compare as
    Bold compares them (numbers as numbers, nulls first), anything else by
    its text.
  - A column's FilterText shows only the rows whose text in that column
    contains it, case-insensitive. A Boolean column (IsBoolean) can filter on
    its value instead: CheckFilter shows only the rows whose value is True,
    or only those whose value is False; a grid shows it as a check with
    three states in its filter row. A row must pass every column's filters
    and the designer's filter.
  - A grid draws a Boolean cell as a check box (CellCheckState) and a click
    or Space toggles it (ToggleCell), as the VCL TBoldGrid's check box
    columns do: the value is written to the Boolean attribute at once.
  - The comparer and the filter subscribe to what they read, so an edited
    value sorts and filters again.
  - A row added by Append while the grid sorts or filters stays last and
    visible until the handle's current element is another one; then it is
    sorted and filtered like the others.
  The texts filtered and the values sorted come from the expression, not
  from a renderer's OnGetAsString. }

interface

uses
  Classes,
  BoldSubscription,
  BoldElements,
  BoldControlPack,
  BoldStringControlPack,
  BoldListListControlPack,
  BoldControllerListControlPack,
  BoldListHandleFollower,
  BoldAbstractListHandle,
  BoldSortedHandle,
  BoldFilteredHandle,
  BoldListHandle;

type
  TBoldGridCore = class;

  TBoldGridSortDirection = (bsdNone, bsdAscending, bsdDescending);

  { The filter on the value of a Boolean column: bcfNone shows every row,
    bcfChecked the rows whose value is True, bcfUnchecked those whose value
    is False }
  TBoldGridCheckFilter = (bcfNone, bcfChecked, bcfUnchecked);

  { The value of a Boolean cell, as a grid draws its check box: bcsNull for
    a null, and for a value that is not a Boolean }
  TBoldGridCheckState = (bcsNull, bcsChecked, bcsUnchecked);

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
    fFilterText: string;
    // FilterText in lower case, which the filter looks for
    fFilterKey: string;
    fCheckFilter: TBoldGridCheckFilter;
    // IsBoolean's answer, for the expression and the element type it was
    // found for
    fBooleanKnown: Boolean;
    fIsBoolean: Boolean;
    fBooleanExpression: string;
    fBooleanContext: TBoldElementTypeInfo;
    function GetIndex: Integer;
    function GetSortDirection: TBoldGridSortDirection;
    function GetIsBoolean: Boolean;
    procedure SetBoldProperties(Value: TBoldStringFollowerController);
    procedure SetFilterText(const Value: string);
    procedure SetCheckFilter(Value: TBoldGridCheckFilter);
    // FilterText or CheckFilter filters the rows
    function HasFilter: Boolean;
  public
    { AOwningComponent: the column of the framework's grid, or the grid }
    constructor Create(AOwningComponent: TComponent);
    destructor Destroy; override;
    procedure Assign(Source: TPersistent); override;
    property Core: TBoldGridCore read fCore;
    property Index: Integer read GetIndex;
    { The direction the core sorts its rows by this column in, bsdNone when
      it sorts by another column or not at all }
    property SortDirection: TBoldGridSortDirection read GetSortDirection;
    { True when the column's expression gives a Boolean for the elements of
      the grid's handle: a grid shows a check in its filter row then. False
      while the column has no grid or the grid no handle. }
    property IsBoolean: Boolean read GetIsBoolean;
    { The next CheckFilter, as a click on the check in a filter row gives it:
      no filter, only checked rows, only unchecked rows, no filter }
    procedure CycleCheckFilter;
  published
    property BoldProperties: TBoldStringFollowerController read fBoldProperties write SetBoldProperties;
    property Title: string read fTitle write fTitle;
    { Only rows whose text in this column contains it are shown,
      case-insensitive; '' shows every row }
    property FilterText: string read fFilterText write SetFilterText;
    { Only rows whose value in this column is True (bcfChecked) or False
      (bcfUnchecked) are shown. A null value, or one that is not a Boolean,
      is neither: its row shows only with bcfNone. }
    property CheckFilter: TBoldGridCheckFilter read fCheckFilter write SetCheckFilter default bcfNone;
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
    fSortColumn: TBoldGridCoreColumn;
    fSortDirection: TBoldGridSortDirection;
    // The grid's comparer and filter, and the handle they are on
    fComparer: TBoldComparer;
    fFilter: TBoldFilter;
    fInstalledOn: TBoldListHandle;
    // What was on that handle before them
    fDesignerComparer: TBoldComparer;
    fDesignerFilter: TBoldFilter;
    // Append's element while it stays last and visible
    fPinned: TBoldElement;
    fPinnedSubscriber: TBoldPassthroughSubscriber;
    fDestroying: Boolean;
    fOnRowsChanged: TNotifyEvent;
    fOnCellChanged: TBoldGridCoreCellEvent;
    fOnCurrentRowChanged: TNotifyEvent;
    fOnSortChanged: TNotifyEvent;
    fOnFilterChanged: TNotifyEvent;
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
    // Sorting and filtering
    function ListHandle: TBoldListHandle;
    function IsDesigning: Boolean;
    function HasColumnFilter: Boolean;
    function NeedsHandle: Boolean;
    procedure UpdateHandle(AResort, ARefilter: Boolean);
    procedure Install(AHandle: TBoldListHandle);
    procedure Uninstall;
    procedure SetDesignerComparer(Value: TBoldComparer);
    procedure SetDesignerFilter(Value: TBoldFilter);
    procedure ComponentRemoved(AComponent: TComponent);
    procedure ColumnFilterChanged(AColumn: TBoldGridCoreColumn);
    procedure SortChanged;
    procedure Pin(AElement: TBoldElement);
    procedure ClearPin;
    procedure ReleasePin(AInDisplay: Boolean);
    procedure _PinnedReceive(Originator: TObject; OriginalEvent: TBoldEvent; RequestedEvent: TBoldRequestedEvent);
    function PassesColumnFilters(AElement: TBoldElement): Boolean;
    procedure SubscribeToColumn(AColumn: TBoldGridCoreColumn; AElement: TBoldElement; ASubscriber: TBoldSubscriber);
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
    { The value of a cell whose column IsBoolean, for its check box; bcsNull
      outside the rows and the columns }
    function CellCheckState(ACol, ARow: Integer): TBoldGridCheckState;
    { Checks an unchecked or null Boolean cell and unchecks a checked one,
      written to the attribute at once. False, and nothing changed, when the
      cell cannot be edited (CanEditCell) or its value is no Boolean. }
    function ToggleCell(ACol, ARow: Integer): Boolean;
    { True when a new element can be added to the handle's list }
    function CanAppend: Boolean;
    { Adds a new element to the handle's list (its MutableList) and makes
      its row the current row once the row is shown. While the grid sorts or
      filters, the row stays last and visible until another row is current.
      Nil when it cannot. }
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
    { True when the rows can be sorted and filtered: the handle is a
      TBoldListHandle, and not at design time }
    function CanSortAndFilter: Boolean;
    { Sorts the rows by the column; bsdNone or a nil column takes the sort
      away, and the order of the designer's comparer, or of the list, comes
      back }
    procedure SortBy(AColumn: TBoldGridCoreColumn; ADirection: TBoldGridSortDirection);
    { What a click on a column's header does: another column sorts
      ascending, the sort column turns from ascending to descending and from
      descending to no sort }
    procedure ToggleSort(AColumn: TBoldGridCoreColumn);
    { Empties the FilterText of every column, and takes its CheckFilter away }
    procedure ClearFilters;
    { The grid's own comparer and filter are on the handle }
    function SortsOrFiltersTheHandle: Boolean;
    { A form's Loaded: puts the sort and the filters on the handle, which
      waits while the owning component loads }
    procedure Loaded;
    property BoldHandle: TBoldAbstractListHandle read GetBoldHandle write SetBoldHandle;
    property BoldProperties: TBoldListAsFollowerListController read fListController;
    property Columns[Index: Integer]: TBoldGridCoreColumn read GetColumn;
    property ColumnCount: Integer read GetColumnCount;
    property RowCount: Integer read GetRowCount;
    { -1 when there is no row. Setting it moves the handle's current element. }
    property CurrentRow: Integer read GetCurrentRow write SetCurrentRow;
    property Follower: TBoldFollower read GetFollower;
    property OwningComponent: TComponent read fOwningComponent;
    { The column the rows are sorted by, nil when none }
    property SortColumn: TBoldGridCoreColumn read fSortColumn;
    property SortDirection: TBoldGridSortDirection read fSortDirection;
    { The rows were made up to date: their number or order may have changed }
    property OnRowsChanged: TNotifyEvent read fOnRowsChanged write fOnRowsChanged;
    { The text of one cell may have changed }
    property OnCellChanged: TBoldGridCoreCellEvent read fOnCellChanged write fOnCellChanged;
    { The current row moved, also when the handle's current element moved }
    property OnCurrentRowChanged: TNotifyEvent read fOnCurrentRowChanged write fOnCurrentRowChanged;
    { The sort column or its direction changed: a grid shows it in the header }
    property OnSortChanged: TNotifyEvent read fOnSortChanged write fOnSortChanged;
    { A column's FilterText or CheckFilter changed: a grid shows it in its
      filter row }
    property OnFilterChanged: TNotifyEvent read fOnFilterChanged write fOnFilterChanged;
  end;

implementation

uses
  {$IFNDEF FPC}
  Types, // TList.Remove is inlined from it (H2443 without)
  {$ENDIF}
  SysUtils,
  BoldDefs,
  BoldHashIndexes,
  BoldControlPackDefs,
  BoldSystem,
  BoldSystemRT,
  BoldAttributes;

type
  // Reaches the protected Display of the handle's follower
  TBoldListHandleFollowerAccess = class(TBoldListHandleFollower);

  { A row of a sort: its position in the list sorted, and its value of the
    sort column once computed }
  TBoldGridSortEntry = class
  private
    fElement: TBoldElement;
    fPosition: Integer;
    fValue: TBoldIndirectElement;
  public
    constructor Create(AElement: TBoldElement; APosition: Integer);
    destructor Destroy; override;
  end;

  { The rows of a sort by their element }
  TBoldGridSortIndex = class(TBoldObjectHashIndex)
  protected
    function ItemAsKeyObject(Item: TObject): TObject; override;
  end;

  { The grid's comparer: the sort column, then the designer's comparer, then
    the order of the list. The values of the sort column are computed once
    per sort, between PrepareSort and FinishSort. }
  TBoldGridCoreComparer = class(TBoldComparer)
  private
    fCore: TBoldGridCore;
    fEntries: TBoldGridSortIndex;
    procedure _PrepareSort(List: TBoldList);
    procedure _FinishSort(List: TBoldList);
    procedure ClearEntries;
    function Entry(AElement: TBoldElement): TBoldGridSortEntry;
    function Value(AElement: TBoldElement; AHolder: TBoldIndirectElement): TBoldElement;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor CreateForCore(ACore: TBoldGridCore);
    destructor Destroy; override;
    procedure Subscribe(boldElement: TBoldElement; Subscriber: TBoldSubscriber); override;
    function Compare(Item1, Item2: TBoldElement): Integer; override;
  end;

  { The grid's filter: the new row passes, the others pass the designer's
    filter and the filter of every column }
  TBoldGridCoreFilter = class(TBoldFilter)
  private
    fCore: TBoldGridCore;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor CreateForCore(ACore: TBoldGridCore);
    procedure Subscribe(boldElement: TBoldElement; Subscriber: TBoldSubscriber); override;
    function Filter(Element: TBoldElement): Boolean; override;
  end;

{ The value of a column's expression for an element, subscribed to with
  ASubscriber when there is one, as the column's renderer subscribes }
procedure EvaluateColumn(AColumn: TBoldGridCoreColumn; AElement: TBoldElement;
  ASubscriber: TBoldSubscriber; AResult: TBoldIndirectElement);
var
  Props: TBoldStringFollowerController;
begin
  Props := AColumn.BoldProperties;
  if Assigned(ASubscriber) then
  begin
    AElement.EvaluateAndSubscribeToExpression(Props.Expression, ASubscriber, AResult, False, False,
      Props.GetVariableListAndSubscribe(ASubscriber));
    if Assigned(AResult.Value) then
      AResult.Value.SubscribeToStringRepresentation(Props.Representation, ASubscriber, breReEvaluate);
  end
  else
    AElement.EvaluateExpression(Props.Expression, AResult, False, Props.VariableList);
end;

function IsNullValue(AValue: TBoldElement): Boolean;
begin
  Result := not Assigned(AValue) or
    ((AValue is TBoldAttribute) and TBoldAttribute(AValue).IsNull) or
    ((AValue is TBoldObjectReference) and not Assigned(TBoldObjectReference(AValue).BoldObject));
end;

{ The text of a column's value, as the column's default renderer shows it }
function ValueText(AColumn: TBoldGridCoreColumn; AValue: TBoldElement): string;
begin
  if not Assigned(AValue) or
     ((AValue is TBoldObjectReference) and not Assigned(TBoldObjectReference(AValue).BoldObject)) then
    Result := AColumn.BoldProperties.NilStringRepresentation
  else
    Result := AValue.StringRepresentation[AColumn.BoldProperties.Representation];
end;

{ A row's value passes a column's CheckFilter: a Boolean that is True for
  bcfChecked, False for bcfUnchecked }
function PassesCheckFilter(AFilter: TBoldGridCheckFilter; AValue: TBoldElement): Boolean;
begin
  if AFilter = bcfNone then
    Result := True
  else if not (AValue is TBABoolean) or TBABoolean(AValue).IsNull then
    Result := False
  else
    Result := TBABoolean(AValue).AsBoolean = (AFilter = bcfChecked);
end;

{ The column's expression gives a Boolean for elements of AContext, as
  TBoldGrid finds the columns it draws a check box in }
function ExpressionGivesBoolean(AColumn: TBoldGridCoreColumn; AContext: TBoldElementTypeInfo): Boolean;
var
  SystemTypeInfo: TBoldSystemTypeInfo;
  BooleanType: TBoldAttributeTypeInfo;
  ResultType: TBoldElementTypeInfo;
begin
  Result := False;
  if not (AContext.SystemTypeInfo is TBoldSystemTypeInfo) then
    Exit;
  SystemTypeInfo := TBoldSystemTypeInfo(AContext.SystemTypeInfo);
  BooleanType := SystemTypeInfo.AttributeTypeInfoByExpressionName['Boolean'];
  if not Assigned(BooleanType) then
    Exit;
  ResultType := SystemTypeInfo.Evaluator.ExpressionType(AColumn.BoldProperties.Expression, AContext, False,
    AColumn.BoldProperties.VariableList);
  Result := Assigned(ResultType) and ResultType.ConformsTo(BooleanType);
end;

{ Nulls first; attributes of one kind as Bold compares them; anything else
  by its text, case-insensitive }
function CompareValues(AColumn: TBoldGridCoreColumn; A, B: TBoldElement): Integer;
var
  NullA, NullB: Boolean;
begin
  NullA := IsNullValue(A);
  NullB := IsNullValue(B);
  if NullA or NullB then
    Result := Ord(NullB) - Ord(NullA)
  else if ((A is TBAString) and (B is TBAString)) or
          ((A is TBAMoment) and (B is TBAMoment)) or
          ((A is TBANumeric) and (B is TBANumeric) and not (A is TBAMoment) and not (B is TBAMoment)) or
          ((A is TBAValueSet) and (A.ClassType = B.ClassType)) then
    Result := A.CompareTo(B)
  else
    Result := AnsiCompareText(ValueText(AColumn, A), ValueText(AColumn, B));
  // Ord gives -1..1 above; CompareTo and AnsiCompareText any size
  if Result < 0 then
    Result := -1
  else if Result > 0 then
    Result := 1;
end;

{ TBoldGridSortEntry }

constructor TBoldGridSortEntry.Create(AElement: TBoldElement; APosition: Integer);
begin
  inherited Create;
  fElement := AElement;
  fPosition := APosition;
end;

destructor TBoldGridSortEntry.Destroy;
begin
  FreeAndNil(fValue);
  inherited;
end;

{ TBoldGridSortIndex }

function TBoldGridSortIndex.ItemAsKeyObject(Item: TObject): TObject;
begin
  Result := TBoldGridSortEntry(Item).fElement;
end;

{ TBoldGridCoreComparer }

constructor TBoldGridCoreComparer.CreateForCore(ACore: TBoldGridCore);
begin
  inherited Create(nil);
  fCore := ACore;
  fEntries := TBoldGridSortIndex.Create;
  OnPrepareSort := _PrepareSort;
  OnFinishSort := _FinishSort;
end;

destructor TBoldGridCoreComparer.Destroy;
begin
  ClearEntries;
  FreeAndNil(fEntries);
  inherited;
end;

procedure TBoldGridCoreComparer.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and Assigned(fCore) then
    fCore.ComponentRemoved(AComponent);
end;

procedure TBoldGridCoreComparer.ClearEntries;
begin
  if Assigned(fEntries) then
    fEntries.Clear(True);
end;

function TBoldGridCoreComparer.Entry(AElement: TBoldElement): TBoldGridSortEntry;
begin
  Result := TBoldGridSortEntry(fEntries.FindByObject(AElement));
end;

procedure TBoldGridCoreComparer._PrepareSort(List: TBoldList);
var
  i: Integer;
begin
  ClearEntries;
  for i := 0 to List.Count - 1 do
    // An element that is twice in the list sorts by its first place
    if not Assigned(Entry(List[i])) then
      fEntries.Add(TBoldGridSortEntry.Create(List[i], i));
  if Assigned(fCore.fDesignerComparer) then
    fCore.fDesignerComparer.PrepareSort(List);
end;

procedure TBoldGridCoreComparer._FinishSort(List: TBoldList);
begin
  try
    if Assigned(fCore.fDesignerComparer) then
      fCore.fDesignerComparer.FinishSort(List);
  finally
    ClearEntries;
  end;
end;

{ The value of the sort column for an element: from this sort's entries,
  computed the first time it is asked for; in AHolder when the element has
  no entry }
function TBoldGridCoreComparer.Value(AElement: TBoldElement; AHolder: TBoldIndirectElement): TBoldElement;
var
  SortEntry: TBoldGridSortEntry;
begin
  SortEntry := Entry(AElement);
  if Assigned(SortEntry) then
  begin
    if not Assigned(SortEntry.fValue) then
    begin
      SortEntry.fValue := TBoldIndirectElement.Create;
      EvaluateColumn(fCore.fSortColumn, AElement, nil, SortEntry.fValue);
    end;
    Result := SortEntry.fValue.Value;
  end
  else
  begin
    EvaluateColumn(fCore.fSortColumn, AElement, nil, AHolder);
    Result := AHolder.Value;
  end;
end;

procedure TBoldGridCoreComparer.Subscribe(boldElement: TBoldElement; Subscriber: TBoldSubscriber);
var
  SortEntry: TBoldGridSortEntry;
  Holder: TBoldIndirectElement;
begin
  if Assigned(fCore.fDesignerComparer) then
    fCore.fDesignerComparer.Subscribe(boldElement, Subscriber);
  if not Assigned(fCore.fSortColumn) then
    Exit;
  // The sorted handle subscribes to each element between PrepareSort and
  // the sort: the value evaluated to subscribe is the one sorted by
  SortEntry := Entry(boldElement);
  if Assigned(SortEntry) and not Assigned(SortEntry.fValue) then
  begin
    SortEntry.fValue := TBoldIndirectElement.Create;
    EvaluateColumn(fCore.fSortColumn, boldElement, Subscriber, SortEntry.fValue);
  end
  else
  begin
    Holder := TBoldIndirectElement.Create;
    try
      EvaluateColumn(fCore.fSortColumn, boldElement, Subscriber, Holder);
    finally
      Holder.Free;
    end;
  end;
end;

function TBoldGridCoreComparer.Compare(Item1, Item2: TBoldElement): Integer;
var
  Holder1, Holder2: TBoldIndirectElement;
  Entry1, Entry2: TBoldGridSortEntry;
begin
  if Item1 = Item2 then
    Exit(0);
  // The new row stays last, in either direction
  if Item1 = fCore.fPinned then
    Exit(1);
  if Item2 = fCore.fPinned then
    Exit(-1);
  Result := 0;
  if Assigned(fCore.fSortColumn) and (fCore.fSortDirection <> bsdNone) then
  begin
    Holder1 := TBoldIndirectElement.Create;
    Holder2 := TBoldIndirectElement.Create;
    try
      Result := CompareValues(fCore.fSortColumn, Value(Item1, Holder1), Value(Item2, Holder2));
    finally
      Holder2.Free;
      Holder1.Free;
    end;
    if fCore.fSortDirection = bsdDescending then
      Result := -Result;
  end;
  if (Result = 0) and Assigned(fCore.fDesignerComparer) then
    Result := fCore.fDesignerComparer.Compare(Item1, Item2);
  if Result = 0 then
  begin
    Entry1 := Entry(Item1);
    Entry2 := Entry(Item2);
    if Assigned(Entry1) and Assigned(Entry2) then
      Result := Entry1.fPosition - Entry2.fPosition;
  end;
end;

{ TBoldGridCoreFilter }

constructor TBoldGridCoreFilter.CreateForCore(ACore: TBoldGridCore);
begin
  inherited Create(nil);
  fCore := ACore;
end;

procedure TBoldGridCoreFilter.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and Assigned(fCore) then
    fCore.ComponentRemoved(AComponent);
end;

procedure TBoldGridCoreFilter.Subscribe(boldElement: TBoldElement; Subscriber: TBoldSubscriber);
var
  i: Integer;
begin
  if Assigned(fCore.fDesignerFilter) then
    fCore.fDesignerFilter.Subscribe(boldElement, Subscriber);
  for i := 0 to fCore.ColumnCount - 1 do
    if fCore.Columns[i].HasFilter then
      fCore.SubscribeToColumn(fCore.Columns[i], boldElement, Subscriber);
end;

function TBoldGridCoreFilter.Filter(Element: TBoldElement): Boolean;
begin
  if Element = fCore.fPinned then
    Exit(True);
  Result := (not Assigned(fCore.fDesignerFilter) or fCore.fDesignerFilter.Filter(Element)) and
    fCore.PassesColumnFilters(Element);
end;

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
    FilterText := TBoldGridCoreColumn(Source).FilterText;
    CheckFilter := TBoldGridCoreColumn(Source).CheckFilter;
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

function TBoldGridCoreColumn.GetSortDirection: TBoldGridSortDirection;
begin
  if Assigned(fCore) and (fCore.SortColumn = Self) then
    Result := fCore.SortDirection
  else
    Result := bsdNone;
end;

procedure TBoldGridCoreColumn.SetBoldProperties(Value: TBoldStringFollowerController);
begin
  fBoldProperties.Assign(Value);
end;

procedure TBoldGridCoreColumn.SetFilterText(const Value: string);
begin
  if Value = fFilterText then
    Exit;
  fFilterText := Value;
  fFilterKey := AnsiLowerCase(Value);
  if Assigned(fCore) then
    fCore.ColumnFilterChanged(Self);
end;

procedure TBoldGridCoreColumn.SetCheckFilter(Value: TBoldGridCheckFilter);
begin
  if Value = fCheckFilter then
    Exit;
  fCheckFilter := Value;
  if Assigned(fCore) then
    fCore.ColumnFilterChanged(Self);
end;

procedure TBoldGridCoreColumn.CycleCheckFilter;
begin
  case fCheckFilter of
    bcfNone: CheckFilter := bcfChecked;
    bcfChecked: CheckFilter := bcfUnchecked;
  else
    CheckFilter := bcfNone;
  end;
end;

function TBoldGridCoreColumn.HasFilter: Boolean;
begin
  Result := (fFilterText <> '') or (fCheckFilter <> bcfNone);
end;

{ Found again when the expression or the handle's element type changed: a
  grid asks each time it lays out its filter row }
function TBoldGridCoreColumn.GetIsBoolean: Boolean;
var
  Context: TBoldElementTypeInfo;
begin
  Context := nil;
  if Assigned(fCore) and Assigned(fCore.BoldHandle) then
    Context := fCore.BoldHandle.ListElementType;
  if not Assigned(Context) then
    Exit(False);
  if not fBooleanKnown or (Context <> fBooleanContext) or (BoldProperties.Expression <> fBooleanExpression) then
  begin
    fBooleanContext := Context;
    fBooleanExpression := BoldProperties.Expression;
    fIsBoolean := ExpressionGivesBoolean(Self, Context);
    fBooleanKnown := True;
  end;
  Result := fIsBoolean;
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
  fComparer := TBoldGridCoreComparer.CreateForCore(Self);
  fFilter := TBoldGridCoreFilter.CreateForCore(Self);
  fPinnedSubscriber := TBoldPassthroughSubscriber.Create(_PinnedReceive);
end;

destructor TBoldGridCore.Destroy;
var
  i: Integer;
begin
  fDestroying := True;
  // The handle gets back what it had
  Uninstall;
  ClearPin;
  FreeAndNil(fHandleFollower);
  // The columns belong to the framework's grid; they only lose their core
  for i := fColumns.Count - 1 downto 0 do
    RemoveColumn(TBoldGridCoreColumn(fColumns[i]));
  FreeAndNil(fListController);
  FreeAndNil(fColumnControllers);
  FreeAndNil(fColumns);
  FreeAndNil(fPinnedSubscriber);
  FreeAndNil(fFilter);
  FreeAndNil(fComparer);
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
  if AColumn.HasFilter then
    ColumnFilterChanged(AColumn);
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
  if fDestroying then
  begin
    // The handle has its own comparer and filter back, and the grid that
    // would be told is being freed
    if AColumn = fSortColumn then
      fSortColumn := nil;
    Exit;
  end;
  if AColumn = fSortColumn then
    SortBy(nil, bsdNone);
  if AColumn.HasFilter then
    ColumnFilterChanged(AColumn);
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
  if Value = BoldHandle then
    Exit;
  Uninstall;
  ClearPin;
  fAppended := nil;
  fHandleFollower.BoldHandle := Value;
  UpdateHandle(False, False);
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
  // Leaving the new row; the handle's current element moved first, so that
  // it stays current when the rows are sorted and filtered again
  if Assigned(fPinned) and not Assigned(fAppended) and Assigned(BoldHandle) and
     (BoldHandle.CurrentElement <> fPinned) then
    ReleasePin(False);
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
  // The new row was current and another one is now, moved there by the
  // handle: the row is sorted and filtered like the others from here on
  if Assigned(fPinned) and not Assigned(fAppended) and Assigned(BoldHandle) and
     (BoldHandle.CurrentElement <> fPinned) then
    ReleasePin(True);
end;

{ The new row is sorted and filtered like the others from now on. While the
  list follower is being shown (AInDisplay) the comparer and the filter stay
  on the handle, which only sorts and filters again: taking them away frees
  the sorted list, which the follower still holds. The next change of the
  sort or the filters, or of the handle, takes them away. }
procedure TBoldGridCore.ReleasePin(AInDisplay: Boolean);
begin
  ClearPin;
  if not AInDisplay then
    UpdateHandle(True, True)
  else if Assigned(fInstalledOn) then
  begin
    fInstalledOn.BoldFilter := fFilter;
    fInstalledOn.BoldComparer := fComparer;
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

{ Through the cell's follower, as the VCL grid's check box renderer reads
  it: the row is active, so a changed value shows }
function TBoldGridCore.CellCheckState(ACol, ARow: Integer): TBoldGridCheckState;
var
  Cell: TBoldFollower;
  Holder: TBoldIndirectElement;
begin
  Result := bcsNull;
  if (ACol < 0) or (ACol >= ColumnCount) then
    Exit;
  EnsureRowActive(ARow);
  Cell := CellFollower(ACol, ARow);
  if not Assigned(Cell) or not Assigned(Cell.Element) then
    Exit;
  Holder := TBoldIndirectElement.Create;
  try
    EvaluateColumn(Columns[ACol], Cell.Element, nil, Holder);
    if (Holder.Value is TBABoolean) and not TBABoolean(Holder.Value).IsNull then
      if TBABoolean(Holder.Value).AsBoolean then
        Result := bcsChecked
      else
        Result := bcsUnchecked;
  finally
    Holder.Free;
  end;
end;

function TBoldGridCore.ToggleCell(ACol, ARow: Integer): Boolean;
var
  Cell: TBoldFollower;
  Holder: TBoldIndirectElement;
  Value: TBABoolean;
begin
  Result := False;
  Cell := EditableCell(ACol, ARow);
  if not Assigned(Cell) or not Cell.MayModify or not Assigned(Cell.Element) then
    Exit;
  Holder := TBoldIndirectElement.Create;
  try
    EvaluateColumn(Columns[ACol], Cell.Element, nil, Holder);
    if not (Holder.Value is TBABoolean) then
      Exit;
    Value := TBABoolean(Holder.Value);
    if not Value.CanModify then
      Exit;
    Value.AsBoolean := Value.IsNull or not Value.AsBoolean;
    Result := True;
  finally
    Holder.Free;
  end;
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
  // Sorted or filtered, by the grid or by the designer: the new row stays
  // last and visible until it is left
  if CanSortAndFilter and (NeedsHandle or Assigned(ListHandle.BoldComparer) or
     Assigned(ListHandle.BoldFilter)) then
  begin
    Pin(Result);
    UpdateHandle(True, True);
  end;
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

{ Sorting and filtering }

function TBoldGridCore.ListHandle: TBoldListHandle;
begin
  if BoldHandle is TBoldListHandle then
    Result := TBoldListHandle(BoldHandle)
  else
    Result := nil;
end;

function TBoldGridCore.IsDesigning: Boolean;
begin
  Result := (Assigned(fOwningComponent) and (csDesigning in fOwningComponent.ComponentState)) or
    (Assigned(BoldHandle) and (csDesigning in BoldHandle.ComponentState));
end;

function TBoldGridCore.CanSortAndFilter: Boolean;
begin
  Result := (ListHandle <> nil) and not IsDesigning;
end;

function TBoldGridCore.HasColumnFilter: Boolean;
var
  i: Integer;
begin
  for i := 0 to ColumnCount - 1 do
    if Columns[i].HasFilter then
      Exit(True);
  Result := False;
end;

function TBoldGridCore.NeedsHandle: Boolean;
begin
  Result := Assigned(fSortColumn) or HasColumnFilter or Assigned(fPinned);
end;

function TBoldGridCore.SortsOrFiltersTheHandle: Boolean;
begin
  Result := Assigned(fInstalledOn);
end;

{ Puts the grid's comparer and filter on the handle when it sorts or
  filters, and gives the handle back what it had when it no longer does.
  AResort and ARefilter: assign them again, which makes the handle sort or
  filter again. }
procedure TBoldGridCore.UpdateHandle(AResort, ARefilter: Boolean);
var
  Handle: TBoldListHandle;
begin
  if fDestroying then
    Exit;
  // A loading form sets the handle and the filters in any order; Loaded
  // comes back here
  if Assigned(fOwningComponent) and (csLoading in fOwningComponent.ComponentState) then
    Exit;
  Handle := ListHandle;
  if fInstalledOn <> Handle then
    Uninstall;
  if not CanSortAndFilter or not NeedsHandle then
  begin
    Uninstall;
    Exit;
  end;
  if not Assigned(fInstalledOn) then
  begin
    Install(Handle);
    Exit;
  end;
  // A comparer or a filter put on the handle since is the designer's now
  if Handle.BoldComparer <> fComparer then
  begin
    SetDesignerComparer(Handle.BoldComparer);
    AResort := True;
  end;
  if Handle.BoldFilter <> fFilter then
  begin
    SetDesignerFilter(Handle.BoldFilter);
    ARefilter := True;
  end;
  if ARefilter then
    Handle.BoldFilter := fFilter;
  if AResort then
    Handle.BoldComparer := fComparer;
end;

procedure TBoldGridCore.Install(AHandle: TBoldListHandle);
begin
  fInstalledOn := AHandle;
  // Told when the handle goes
  fComparer.FreeNotification(AHandle);
  SetDesignerComparer(AHandle.BoldComparer);
  SetDesignerFilter(AHandle.BoldFilter);
  AHandle.BoldFilter := fFilter;
  AHandle.BoldComparer := fComparer;
end;

procedure TBoldGridCore.Uninstall;
var
  Handle: TBoldListHandle;
begin
  Handle := fInstalledOn;
  if Assigned(Handle) then
  begin
    fInstalledOn := nil;
    if Handle.BoldComparer = fComparer then
      Handle.BoldComparer := fDesignerComparer;
    if Handle.BoldFilter = fFilter then
      Handle.BoldFilter := fDesignerFilter;
    fComparer.RemoveFreeNotification(Handle);
  end;
  SetDesignerComparer(nil);
  SetDesignerFilter(nil);
end;

procedure TBoldGridCore.SetDesignerComparer(Value: TBoldComparer);
begin
  if Value = fDesignerComparer then
    Exit;
  if Assigned(fDesignerComparer) then
    fComparer.RemoveFreeNotification(fDesignerComparer);
  fDesignerComparer := Value;
  if Assigned(fDesignerComparer) then
    fComparer.FreeNotification(fDesignerComparer);
end;

procedure TBoldGridCore.SetDesignerFilter(Value: TBoldFilter);
begin
  if Value = fDesignerFilter then
    Exit;
  if Assigned(fDesignerFilter) then
    fFilter.RemoveFreeNotification(fDesignerFilter);
  fDesignerFilter := Value;
  if Assigned(fDesignerFilter) then
  begin
    fFilter.FreeNotification(fDesignerFilter);
    fFilter.PreFetchRoles := fDesignerFilter.PreFetchRoles;
  end
  else
    fFilter.PreFetchRoles.Clear;
end;

{ The grid's comparer or filter was told that a component it knows goes }
procedure TBoldGridCore.ComponentRemoved(AComponent: TComponent);
begin
  if AComponent = fInstalledOn then
    fInstalledOn := nil;
  if AComponent = fDesignerComparer then
    fDesignerComparer := nil;
  if AComponent = fDesignerFilter then
    fDesignerFilter := nil;
end;

procedure TBoldGridCore.Loaded;
begin
  UpdateHandle(False, False);
end;

procedure TBoldGridCore.SortChanged;
begin
  UpdateHandle(True, False);
  if Assigned(fOnSortChanged) then
    fOnSortChanged(Self);
end;

procedure TBoldGridCore.SortBy(AColumn: TBoldGridCoreColumn; ADirection: TBoldGridSortDirection);
begin
  if Assigned(AColumn) and (AColumn.Core <> Self) then
    raise EBold.CreateFmt('%s.SortBy: the column is not a column of this grid', [ClassName]);
  if not Assigned(AColumn) or (ADirection = bsdNone) then
  begin
    AColumn := nil;
    ADirection := bsdNone;
  end;
  if (AColumn = fSortColumn) and (ADirection = fSortDirection) then
  begin
    // Nothing to sort again; a comparer that stayed on the handle only for
    // a new row (ReleasePin) goes now
    UpdateHandle(False, False);
    Exit;
  end;
  fSortColumn := AColumn;
  fSortDirection := ADirection;
  SortChanged;
end;

procedure TBoldGridCore.ToggleSort(AColumn: TBoldGridCoreColumn);
begin
  if AColumn <> fSortColumn then
    SortBy(AColumn, bsdAscending)
  else if fSortDirection = bsdAscending then
    SortBy(AColumn, bsdDescending)
  else
    SortBy(nil, bsdNone);
end;

procedure TBoldGridCore.ColumnFilterChanged(AColumn: TBoldGridCoreColumn);
begin
  UpdateHandle(False, True);
  if Assigned(fOnFilterChanged) then
    fOnFilterChanged(Self);
end;

procedure TBoldGridCore.ClearFilters;
var
  i: Integer;
begin
  for i := 0 to ColumnCount - 1 do
  begin
    Columns[i].FilterText := '';
    Columns[i].CheckFilter := bcfNone;
  end;
end;

function TBoldGridCore.PassesColumnFilters(AElement: TBoldElement): Boolean;
var
  i: Integer;
  Column: TBoldGridCoreColumn;
  Holder: TBoldIndirectElement;
begin
  Result := True;
  Holder := nil;
  try
    for i := 0 to ColumnCount - 1 do
    begin
      Column := Columns[i];
      if not Column.HasFilter then
        Continue;
      if not Assigned(Holder) then
        Holder := TBoldIndirectElement.Create;
      EvaluateColumn(Column, AElement, nil, Holder);
      if (Column.fFilterKey <> '') and
         (Pos(Column.fFilterKey, AnsiLowerCase(ValueText(Column, Holder.Value))) = 0) then
        Exit(False);
      if not PassesCheckFilter(Column.fCheckFilter, Holder.Value) then
        Exit(False);
    end;
  finally
    Holder.Free;
  end;
end;

procedure TBoldGridCore.SubscribeToColumn(AColumn: TBoldGridCoreColumn; AElement: TBoldElement;
  ASubscriber: TBoldSubscriber);
var
  Holder: TBoldIndirectElement;
begin
  Holder := TBoldIndirectElement.Create;
  try
    EvaluateColumn(AColumn, AElement, ASubscriber, Holder);
  finally
    Holder.Free;
  end;
end;

procedure TBoldGridCore.Pin(AElement: TBoldElement);
begin
  ClearPin;
  fPinned := AElement;
  // A new object that is deleted is freed: forget it then
  if Assigned(fPinned) then
    fPinned.AddSmallSubscription(fPinnedSubscriber, [beDestroying], beDestroying);
end;

procedure TBoldGridCore.ClearPin;
begin
  fPinned := nil;
  if Assigned(fPinnedSubscriber) then
    fPinnedSubscriber.CancelAllSubscriptions;
end;

procedure TBoldGridCore._PinnedReceive(Originator: TObject; OriginalEvent: TBoldEvent;
  RequestedEvent: TBoldRequestedEvent);
begin
  if OriginalEvent = beDestroying then
    ClearPin;
end;

end.
