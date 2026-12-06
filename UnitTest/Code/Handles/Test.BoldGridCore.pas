unit Test.BoldGridCore;

{ Tests for TBoldGridCore, the framework-neutral part of the Bold-aware grids
  (#140): rows, cell texts, the current row and the handle's current element
  both ways, the changes it reports, editing, and sorting and filtering
  through the handle, without a form. Bold's display queue
  is run as an application's idle loop would run it. The Free Pascal runner
  has these fixtures too. }

interface

uses
  Classes,
  BoldTestFramework,
  BoldGridCore,
  BoldListHandle,
  // TestModel1 before jehoBCBoldTest: both declare TClassA, and the
  // unqualified TClassA here is jehoBCBoldTest's (the later unit wins)
  TestModel1,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  {$IFNDEF FPC}
  [Category('Handles')]
  {$ENDIF}
  TTestBoldGridCore = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FCore: TBoldGridCore;
    // The columns: a framework's grid owns them, here the test does
    FColumns: TList;
    FRowsChanged: Integer;
    FCurrentRowChanged: Integer;
    FCellsChanged: string;
    FSortChanged: Integer;
    // A handle of the test's own, freed while the data module lives
    FOwnHandle: TBoldListHandle;
    function Handle: TBoldListHandle;
    function AddColumn(const AExpression: string): TBoldGridCoreColumn;
    procedure FreeColumn(AColumn: TBoldGridCoreColumn);
    function ListObject(AIndex: Integer): TClassA;
    // The objects in the order they were made, whatever the grid shows
    function MadeObject(AIndex: Integer): TClassA;
    function ColumnTexts(ACol: Integer): string;
    procedure Display;
    procedure CountRowsChanged(Sender: TObject);
    procedure CountCurrentRowChanged(Sender: TObject);
    procedure NoteCellChanged(Sender: TBoldGridCore; ACol, ARow: Integer);
    procedure CountSortChanged(Sender: TObject);
    procedure EditARowThatIsNotThere;
    procedure FreeOwnHandle;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestNoHandleNoRows;
    procedure TestARowPerObject;
    procedure TestCellTextsOfTwoColumns;
    procedure TestOutsideTheCellsIsEmpty;
    procedure TestElementOfARow;
    procedure TestCurrentRowMovesTheHandle;
    procedure TestTheHandleMovesTheCurrentRow;
    procedure TestANewObjectAddsARow;
    procedure TestADeletedObjectRemovesItsRow;
    procedure TestAChangedValueReachesItsCell;
    procedure TestAFreedColumnLeavesTheOthers;
    procedure TestMovedColumn;
    procedure TestAFreedHandleLeavesNoRows;
    procedure TestColumnsOutliveTheCore;
    // A form designer reads a column's properties before the grid takes it
    procedure TestAColumnMadeBeforeItsCore;
    procedure TestARemovedColumnKeepsItsExpression;
    procedure TestRowsPendingUntilDisplayed;
    // Editing (#140 step 4)
    procedure TestSetCellTextWritesTheValue;
    procedure TestAnIntegerColumnTakesText;
    procedure TestAnEditIsWrittenOnApply;
    procedure TestDiscardTakesTheEditBack;
    procedure TestADerivedExpressionCannotBeEdited;
    procedure TestAppendAddsAnObjectAndMakesItCurrent;
    procedure TestAppendOnASortedHandle;
    procedure TestNoAppendWithoutAMutableList;
    procedure TestDeleteRowDeletesTheObject;
    // Selecting a row moves the handle's current element, and until Bold's
    // display queue runs the handle's follower has no list: an edit then
    // must still reach the element (found by the VM in the FMX grid)
    procedure TestAnEditRightAfterARowChangeIsWritten;
    procedure TestAnEditTypedBeforeARowChangeIsWrittenAfterIt;
    procedure TestACellCanBeEditedRightAfterARowChange;
    // Never drop typed text without a word
    procedure TestEditingARowThatIsNotThereRaises;
    // Sorting (#140 step 5)
    procedure TestSortByAColumn;
    procedure TestNumbersSortAsNumbers;
    procedure TestToggleSortGoesAscendingDescendingOff;
    procedure TestSortTiesKeepTheDesignerOrder;
    procedure TestTheCurrentRowFollowsItsObjectWhenSorted;
    procedure TestAnEditedValueSortsAgain;
    procedure TestRemovingTheSortColumnTakesTheSortAway;
    // Filtering
    procedure TestFilterContainsIgnoringCase;
    procedure TestFiltersOfTwoColumns;
    procedure TestFilterAndTheDesignerFilter;
    procedure TestAnEditedValueFiltersAgain;
    // A Boolean column filters on its value, with a check in a grid's filter
    // row: no filter, only checked rows, only unchecked rows (Roland,
    // 2026-12-06)
    procedure TestABooleanColumnIsKnownByItsType;
    procedure TestTheCheckFilterShowsCheckedOrUncheckedRows;
    procedure TestCycleCheckFilterGoesCheckedUncheckedNone;
    procedure TestAnEditedBooleanFiltersAgain;
    // A grid shows a Boolean cell as a check box, which a click or Space
    // toggles (Roland, 2026-12-06)
    procedure TestTheCheckStateOfABooleanCell;
    procedure TestToggleCellChecksAndUnchecks;
    procedure TestToggleCellLeavesWhatItCannotChange;
    // A new row while sorted or filtered
    procedure TestANewRowStaysLastAndVisibleUntilLeft;
    procedure TestANewRowSortsIntoPlaceWhenLeft;
    procedure TestANewRowLeftThroughTheHandle;
    procedure TestDeletingTheNewRow;
    // Only on a TBoldListHandle, and the handle is given back
    procedure TestNoSortWithoutAListHandle;
    procedure TestFreeingTheCoreGivesTheHandleBackItsComparer;
    procedure TestAFreedHandleWhileSorted;
    // A closing form takes the handle from its grid, then frees the handle
    procedure TestAHandleTakenFromASortingGridCanBeFreed;
    // A form gives its grid one handle and then another before the display
    // queue runs, then frees the first one
    procedure TestAHandleReplacedBeforeTheGridShowsItCanBeFreed;
  end;

implementation

uses
  {$IFNDEF FPC}
  Types, // TList.Remove is inlined from it (H2443 without)
  {$ENDIF}
  SysUtils,
  BoldDefs,
  BoldElements,
  BoldSubscription,
  BoldSortedHandle,
  BoldFilteredHandle,
  BoldExpressionHandle,
  BoldCursorHandle,
  BoldQueue;

type
  { Sorts by aString, descending, and sorts again when it changes }
  TDescendingComparer = class(TBoldComparer)
  public
    function Compare(Item1, Item2: TBoldElement): Integer; override;
    procedure Subscribe(boldElement: TBoldElement; Subscriber: TBoldSubscriber); override;
  end;

function TDescendingComparer.Compare(Item1, Item2: TBoldElement): Integer;
begin
  Result := CompareStr(TClassA(Item2).aString, TClassA(Item1).aString);
end;

procedure TDescendingComparer.Subscribe(boldElement: TBoldElement; Subscriber: TBoldSubscriber);
begin
  TClassA(boldElement).M_aString.DefaultSubscribe(Subscriber);
end;

type
  { Passes every ClassA but the one with aInteger 2 }
  TNotTwoFilter = class(TBoldFilter)
  public
    function Filter(Element: TBoldElement): Boolean; override;
    procedure Subscribe(boldElement: TBoldElement; Subscriber: TBoldSubscriber); override;
  end;

function TNotTwoFilter.Filter(Element: TBoldElement): Boolean;
begin
  Result := TClassA(Element).aInteger <> 2;
end;

procedure TNotTwoFilter.Subscribe(boldElement: TBoldElement; Subscriber: TBoldSubscriber);
begin
  TClassA(boldElement).M_aInteger.DefaultSubscribe(Subscriber);
end;

const
  cNames: array[0..2] of string = ('one', 'two', 'three');

{ TTestBoldGridCore }

procedure TTestBoldGridCore.SetUp;
var
  i: Integer;
  Obj: TClassA;
begin
  inherited;
  FDataModule := TjehodmBoldTest.Create(nil);
  // Read before the objects are made, so that the rows come in the order of
  // cNames (see TTestBoldDataSet.SetUp)
  Assert.AreEqual(0, Handle.List.Count, 'no ClassA before the test makes its own');
  for i := 0 to High(cNames) do
  begin
    Obj := TClassA.Create(FDataModule.BoldSystemHandle1.System);
    Obj.aString := cNames[i];
    Obj.aInteger := i + 1;
  end;
  // DUnitX runs every test on one fixture object, so the counters start again here
  FRowsChanged := 0;
  FCurrentRowChanged := 0;
  FCellsChanged := '';
  FSortChanged := 0;
  FColumns := TList.Create;
  FCore := TBoldGridCore.Create(nil);
  FCore.OnRowsChanged := CountRowsChanged;
  FCore.OnCurrentRowChanged := CountCurrentRowChanged;
  FCore.OnCellChanged := NoteCellChanged;
  FCore.OnSortChanged := CountSortChanged;
end;

procedure TTestBoldGridCore.TearDown;
begin
  while FColumns.Count > 0 do
    FreeColumn(TBoldGridCoreColumn(FColumns[0]));
  FreeAndNil(FColumns);
  FreeAndNil(FCore);
  FreeAndNil(FOwnHandle);
  FreeAndNil(FDataModule);
  // A freed follower leaves an empty place in the display queue; displaying
  // clears them, so that the next test starts with an empty queue
  TBoldQueueable.DisplayAll;
  inherited;
end;

function TTestBoldGridCore.Handle: TBoldListHandle;
begin
  Result := FDataModule.BoldListHandle1;
end;

function TTestBoldGridCore.AddColumn(const AExpression: string): TBoldGridCoreColumn;
begin
  Result := FCore.NewColumn;
  FColumns.Add(Result);
  Result.BoldProperties.Expression := AExpression;
  Result.Title := AExpression;
end;

procedure TTestBoldGridCore.FreeColumn(AColumn: TBoldGridCoreColumn);
begin
  FColumns.Remove(AColumn);
  AColumn.Free;
end;

function TTestBoldGridCore.ListObject(AIndex: Integer): TClassA;
begin
  Result := Handle.List[AIndex] as TClassA;
end;

function TTestBoldGridCore.MadeObject(AIndex: Integer): TClassA;
begin
  // The list before the comparer and the filter
  Result := Handle.MutableList[AIndex] as TClassA;
end;

{ The texts of a column, comma separated, in the order of the rows }
function TTestBoldGridCore.ColumnTexts(ACol: Integer): string;
var
  Row: Integer;
begin
  Result := '';
  for Row := 0 to FCore.RowCount - 1 do
  begin
    if Row > 0 then
      Result := Result + ',';
    Result := Result + FCore.CellText(ACol, Row);
  end;
end;

{ What the idle loop of an application does }
procedure TTestBoldGridCore.Display;
begin
  TBoldQueueable.DisplayAll;
end;

procedure TTestBoldGridCore.CountRowsChanged(Sender: TObject);
begin
  Inc(FRowsChanged);
end;

procedure TTestBoldGridCore.CountCurrentRowChanged(Sender: TObject);
begin
  Inc(FCurrentRowChanged);
end;

procedure TTestBoldGridCore.NoteCellChanged(Sender: TBoldGridCore; ACol, ARow: Integer);
begin
  FCellsChanged := FCellsChanged + Format('[%d,%d]', [ACol, ARow]);
end;

procedure TTestBoldGridCore.CountSortChanged(Sender: TObject);
begin
  Inc(FSortChanged);
end;

procedure TTestBoldGridCore.TestNoHandleNoRows;
begin
  AddColumn('aString');
  Display;
  Assert.AreEqual(0, FCore.RowCount, 'no handle, no rows');
  Assert.AreEqual(-1, FCore.CurrentRow, 'and no current row');
  Assert.AreEqual('', FCore.CellText(0, 0), 'and no text');
end;

procedure TTestBoldGridCore.TestARowPerObject;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Assert.AreEqual(3, FCore.RowCount, 'a row per ClassA');
  Assert.IsTrue(FRowsChanged > 0, 'the grid is told that the rows changed');
end;

procedure TTestBoldGridCore.TestCellTextsOfTwoColumns;
begin
  AddColumn('aString');
  AddColumn('aInteger');
  FCore.BoldHandle := Handle;
  Display;
  Assert.AreEqual(2, FCore.ColumnCount, 'two columns');
  Assert.AreEqual('one,two,three', ColumnTexts(0), 'the first column, in the order of the list');
  Assert.AreEqual('1,2,3', ColumnTexts(1), 'the second column');
end;

procedure TTestBoldGridCore.TestOutsideTheCellsIsEmpty;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Assert.AreEqual('', FCore.CellText(1, 0), 'no second column');
  Assert.AreEqual('', FCore.CellText(-1, 0), 'no column -1');
  Assert.AreEqual('', FCore.CellText(0, 3), 'no fourth row');
  Assert.AreEqual('', FCore.CellText(0, -1), 'no row -1');
end;

procedure TTestBoldGridCore.TestElementOfARow;
var
  Row: Integer;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  for Row := 0 to 2 do
    Assert.IsTrue(FCore.Element(Row) = ListObject(Row), Format('row %d is the object of the list', [Row]));
  Assert.IsTrue(FCore.Element(3) = nil, 'no element outside the rows');
end;

procedure TTestBoldGridCore.TestCurrentRowMovesTheHandle;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.CurrentRow := 2;
  Assert.AreEqual(2, Handle.CurrentIndex, 'the handle follows the current row');
  Assert.IsTrue(Handle.CurrentBoldObject = ListObject(2), 'and its current object is that row''s');
  Display;
  Assert.AreEqual(2, FCore.CurrentRow, 'the row stays current once Bold has caught up');
end;

procedure TTestBoldGridCore.TestTheHandleMovesTheCurrentRow;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCurrentRowChanged := 0;
  Handle.CurrentIndex := 1;
  Display;
  Assert.AreEqual(1, FCore.CurrentRow, 'the current row follows the handle');
  Assert.AreEqual(1, FCurrentRowChanged, 'and the grid is told once');
end;

procedure TTestBoldGridCore.TestANewObjectAddsARow;
var
  Obj: TClassA;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FRowsChanged := 0;
  Obj := TClassA.Create(FDataModule.BoldSystemHandle1.System);
  Obj.aString := 'four';
  Display;
  Assert.AreEqual(4, FCore.RowCount, 'a row for the new object');
  Assert.AreEqual('one,two,three,four', ColumnTexts(0), 'with its value, at the end of the list');
  Assert.IsTrue(FRowsChanged > 0, 'the grid is told that the rows changed');
end;

procedure TTestBoldGridCore.TestADeletedObjectRemovesItsRow;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  ListObject(1).Delete;
  Display;
  Assert.AreEqual(2, FCore.RowCount, 'the row of the deleted object is gone');
  Assert.AreEqual('one,three', ColumnTexts(0), 'the others stay');
end;

procedure TTestBoldGridCore.TestAChangedValueReachesItsCell;
begin
  AddColumn('aInteger');
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  // The grid has drawn the cells: they are followed
  ColumnTexts(1);
  FCellsChanged := '';
  ListObject(2).aString := 'drei';
  Display;
  Assert.AreEqual('[1,2]', FCellsChanged, 'the grid is told about that one cell');
  Assert.AreEqual('drei', FCore.CellText(1, 2), 'which has the new value');
end;

procedure TTestBoldGridCore.TestAFreedColumnLeavesTheOthers;
var
  First: TBoldGridCoreColumn;
begin
  First := AddColumn('aString');
  AddColumn('aInteger');
  FCore.BoldHandle := Handle;
  Display;
  ColumnTexts(0);
  FreeColumn(First);
  Display;
  Assert.AreEqual(1, FCore.ColumnCount, 'one column left');
  Assert.AreEqual(0, FCore.Columns[0].Index, 'which is the first now');
  Assert.AreEqual('1,2,3', ColumnTexts(0), 'and shows its own expression');
end;

procedure TTestBoldGridCore.TestMovedColumn;
begin
  AddColumn('aString');
  AddColumn('aInteger');
  FCore.BoldHandle := Handle;
  Display;
  ColumnTexts(0);
  FCore.MoveColumn(1, 0);
  Display;
  Assert.AreEqual('aInteger', FCore.Columns[0].Title, 'the moved column is first');
  Assert.AreEqual('1,2,3', ColumnTexts(0), 'and its cells are first too');
  Assert.AreEqual('one,two,three', ColumnTexts(1), 'the other column is second');
end;

procedure TTestBoldGridCore.TestAFreedHandleLeavesNoRows;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FDataModule.BoldListHandle1.Free;
  Display;
  Assert.IsTrue(FCore.BoldHandle = nil, 'the core lets go of a freed handle');
  Assert.AreEqual(0, FCore.RowCount, 'and has no rows');
end;

procedure TTestBoldGridCore.TestColumnsOutliveTheCore;
var
  Column: TBoldGridCoreColumn;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  ColumnTexts(0);
  FreeAndNil(FCore);
  Assert.IsTrue(Column.Core = nil, 'a column of a freed core has no core');
  Assert.AreEqual(-1, Column.Index, 'and no index');
  // TearDown frees the column, without its core
end;

procedure TTestBoldGridCore.TestAColumnMadeBeforeItsCore;
var
  Column: TBoldGridCoreColumn;
begin
  Column := TBoldGridCoreColumn.Create(nil);
  FColumns.Add(Column);
  Column.BoldProperties.Expression := 'aString';
  Assert.IsTrue(Column.Core = nil, 'no core yet');
  Assert.AreEqual(-1, Column.Index, 'and no index');
  FCore.AddColumn(Column);
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(Column.Core = FCore, 'the core took it');
  Assert.AreEqual(0, Column.Index, 'as its first column');
  Assert.AreEqual('one,two,three', ColumnTexts(0), 'with the expression it was given before');
end;

procedure TTestBoldGridCore.TestARemovedColumnKeepsItsExpression;
var
  First, Second: TBoldGridCoreColumn;
begin
  First := AddColumn('aString');
  Second := AddColumn('aInteger');
  FCore.BoldHandle := Handle;
  Display;
  ColumnTexts(0);
  FCore.RemoveColumn(First);
  Display;
  Assert.IsTrue(First.Core = nil, 'the removed column has no core');
  Assert.AreEqual('aString', First.BoldProperties.Expression, 'but keeps its expression');
  Assert.AreEqual(1, FCore.ColumnCount, 'the core has one column left');
  Assert.AreEqual('1,2,3', ColumnTexts(0), 'the other one');
  FCore.AddColumn(First);
  Display;
  Assert.AreEqual(1, First.Index, 'added again, at the end');
  Assert.AreEqual(0, Second.Index, 'after the other one');
  Assert.AreEqual('one,two,three', ColumnTexts(1), 'and shows its cells again');
end;

procedure TTestBoldGridCore.TestRowsPendingUntilDisplayed;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Assert.IsTrue(FCore.RowsPending, 'a new handle: the rows wait for the display queue');
  Display;
  Assert.IsFalse(FCore.RowsPending, 'shown');
  TClassA.Create(FDataModule.BoldSystemHandle1.System);
  Assert.IsTrue(FCore.RowsPending, 'a new object: they wait again');
  Display;
  Assert.IsFalse(FCore.RowsPending, 'shown again');
  Assert.AreEqual(4, FCore.RowCount, 'with the new row');
end;

procedure TTestBoldGridCore.TestSetCellTextWritesTheValue;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FCore.CanEditCell(0, 1), 'an attribute can be edited');
  FCore.SetCellText(0, 1, 'zwei');
  Assert.AreEqual('zwei', ListObject(1).aString, 'the object has the new value');
  Display;
  Assert.AreEqual('zwei', FCore.CellText(0, 1), 'and the cell shows it');
end;

procedure TTestBoldGridCore.TestAnIntegerColumnTakesText;
begin
  AddColumn('aInteger');
  FCore.BoldHandle := Handle;
  Display;
  FCore.SetCellText(0, 0, '42');
  Assert.AreEqual(42, ListObject(0).aInteger, 'the text is converted to the attribute''s type');
end;

procedure TTestBoldGridCore.TestAnEditIsWrittenOnApply;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.EditCell(0, 2, 'dr');
  FCore.EditCell(0, 2, 'drei');
  Assert.AreEqual('three', ListObject(2).aString, 'typing does not write yet (ApplyPolicy bapExit)');
  FCore.ApplyCell(0, 2);
  Assert.AreEqual('drei', ListObject(2).aString, 'ApplyCell writes what was typed last');
end;

procedure TTestBoldGridCore.TestDiscardTakesTheEditBack;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.EditCell(0, 0, 'eins');
  FCore.DiscardCell(0, 0);
  FCore.ApplyCell(0, 0);
  Assert.AreEqual('one', ListObject(0).aString, 'a discarded edit is not written');
  // The discarded cell is shown again by the display queue, as in TBoldGrid
  Display;
  Assert.AreEqual('one', FCore.CellText(0, 0), 'and the cell shows the value again');
end;

procedure TTestBoldGridCore.TestADerivedExpressionCannotBeEdited;
begin
  AddColumn('aString.length');
  FCore.BoldHandle := Handle;
  Display;
  Assert.AreEqual('3', FCore.CellText(0, 0), 'the length of one');
  Assert.IsFalse(FCore.CanEditCell(0, 0), 'an expression that is not a member cannot be edited');
  Assert.IsFalse(FCore.CanEditCell(1, 0), 'nor a column that is not there');
end;

procedure TTestBoldGridCore.TestAppendAddsAnObjectAndMakesItCurrent;
var
  Added: TBoldElement;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FCore.CanAppend, 'the extent of ClassA can take a new object');
  Added := FCore.Append;
  Assert.IsTrue(Added is TClassA, 'Append makes a ClassA');
  Display;
  Assert.AreEqual(4, FCore.RowCount, 'with a row');
  Assert.IsTrue(FCore.Element(FCore.CurrentRow) = Added, 'which is the current row');
  Assert.IsTrue(Handle.CurrentBoldObject = Added, 'and the handle''s current object');
end;

procedure TTestBoldGridCore.TestAppendOnASortedHandle;
var
  Comparer: TDescendingComparer;
  Added: TBoldElement;
begin
  Comparer := TDescendingComparer.Create(nil);
  try
    Handle.BoldComparer := Comparer;
    AddColumn('aString');
    FCore.BoldHandle := Handle;
    Display;
    Assert.AreEqual('two,three,one', ColumnTexts(0), 'sorted, descending');
    Assert.IsTrue(FCore.CanAppend, 'a sorted list takes a new object through its MutableList');
    Added := FCore.Append;
    Display;
    Assert.AreEqual(4, FCore.RowCount, 'a row for it');
    Assert.IsTrue(FCore.Element(FCore.CurrentRow) = Added, 'current, wherever it sorts to');
  finally
    Handle.BoldComparer := nil;
    Comparer.Free;
  end;
end;

procedure TTestBoldGridCore.TestNoAppendWithoutAMutableList;
begin
  AddColumn('aString');
  Handle.Expression := 'ClassA.allInstances->select(aInteger > 1)';
  FCore.BoldHandle := Handle;
  Display;
  Assert.AreEqual(2, FCore.RowCount, 'two and three');
  Assert.IsFalse(FCore.CanAppend, 'a selection is no list to add to');
  Assert.IsTrue(FCore.Append = nil, 'Append adds nothing');
end;

procedure TTestBoldGridCore.TestDeleteRowDeletesTheObject;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FCore.CanDeleteRow(1), 'a ClassA can be deleted');
  Assert.IsFalse(FCore.CanDeleteRow(5), 'no row 5');
  FCore.DeleteRow(1);
  Display;
  Assert.AreEqual(2, FCore.RowCount, 'its row is gone');
  Assert.AreEqual('one,three', ColumnTexts(0), 'the others stay');
  // A new object is freed when it is deleted, so it cannot be looked for
  Assert.AreEqual(2, Handle.List.Count, 'and it is no longer in the extent');
end;

procedure TTestBoldGridCore.TestAnEditRightAfterARowChangeIsWritten;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.CurrentRow := 1;
  Assert.IsTrue(FCore.RowsPending, 'the rows wait for the display queue after a row change');
  FCore.SetCellText(0, 1, 'zwei');
  Assert.AreEqual('zwei', ListObject(1).aString, 'the edit is written all the same');
end;

procedure TTestBoldGridCore.TestAnEditTypedBeforeARowChangeIsWrittenAfterIt;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.EditCell(0, 1, 'zwei');
  FCore.CurrentRow := 2;
  FCore.ApplyCell(0, 1);
  Assert.AreEqual('zwei', ListObject(1).aString, 'what was typed is kept over the row change');
end;

procedure TTestBoldGridCore.TestACellCanBeEditedRightAfterARowChange;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.CurrentRow := 2;
  Assert.IsTrue(FCore.CanEditCell(0, 2), 'the grid may open its editor at once');
end;

procedure TTestBoldGridCore.EditARowThatIsNotThere;
begin
  FCore.SetCellText(0, 5, 'lost');
end;

procedure TTestBoldGridCore.TestEditingARowThatIsNotThereRaises;
begin
  AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Assert.WillRaise(EditARowThatIsNotThere, EBold, 'an edit that has nowhere to go raises');
end;

procedure TTestBoldGridCore.TestSortByAColumn;
var
  Column: TBoldGridCoreColumn;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FCore.CanSortAndFilter, 'a list handle can be sorted');
  FCore.SortBy(Column, bsdAscending);
  Display;
  Assert.AreEqual('one,three,two', ColumnTexts(0), 'ascending');
  Assert.IsTrue(Column.SortDirection = bsdAscending, 'the column knows it sorts');
  FCore.SortBy(Column, bsdDescending);
  Display;
  Assert.AreEqual('two,three,one', ColumnTexts(0), 'descending');
  Assert.AreEqual('two,three,one', ListObject(0).aString + ',' + ListObject(1).aString + ',' +
    ListObject(2).aString, 'the handle''s list is sorted, not only the grid');
end;

procedure TTestBoldGridCore.TestNumbersSortAsNumbers;
var
  Column: TBoldGridCoreColumn;
begin
  AddColumn('aString');
  Column := AddColumn('aInteger');
  MadeObject(0).aInteger := 10;
  MadeObject(1).aInteger := 9;
  MadeObject(2).aInteger := 100;
  FCore.BoldHandle := Handle;
  Display;
  FCore.SortBy(Column, bsdAscending);
  Display;
  Assert.AreEqual('9,10,100', ColumnTexts(1), 'as numbers, not as texts');
end;

procedure TTestBoldGridCore.TestToggleSortGoesAscendingDescendingOff;
var
  Column: TBoldGridCoreColumn;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.ToggleSort(Column);
  Display;
  Assert.AreEqual('one,three,two', ColumnTexts(0), 'first click: ascending');
  FCore.ToggleSort(Column);
  Display;
  Assert.AreEqual('two,three,one', ColumnTexts(0), 'second click: descending');
  FCore.ToggleSort(Column);
  Display;
  Assert.AreEqual('one,two,three', ColumnTexts(0), 'third click: the order of the list');
  Assert.IsTrue(FCore.SortColumn = nil, 'no sort column');
  Assert.IsTrue(Column.SortDirection = bsdNone, 'the column does not sort');
  Assert.IsTrue(Handle.BoldComparer = nil, 'the handle has no comparer again');
  Assert.IsFalse(FCore.SortsOrFiltersTheHandle, 'the grid has let go of the handle');
  Assert.AreEqual(3, FSortChanged, 'the grid is told each time');
end;

procedure TTestBoldGridCore.TestSortTiesKeepTheDesignerOrder;
var
  Comparer: TDescendingComparer;
  Column: TBoldGridCoreColumn;
begin
  MadeObject(0).aInteger := 1;
  MadeObject(1).aInteger := 1;
  MadeObject(2).aInteger := 2;
  Comparer := TDescendingComparer.Create(nil);
  try
    Handle.BoldComparer := Comparer;
    AddColumn('aString');
    Column := AddColumn('aInteger');
    FCore.BoldHandle := Handle;
    Display;
    Assert.AreEqual('two,three,one', ColumnTexts(0), 'the designer''s order');
    FCore.SortBy(Column, bsdAscending);
    Display;
    Assert.AreEqual('two,one,three', ColumnTexts(0), 'by aInteger, the tie in the designer''s order');
    FCore.SortBy(nil, bsdNone);
    Display;
    Assert.AreEqual('two,three,one', ColumnTexts(0), 'the designer''s order again');
    Assert.IsTrue(Handle.BoldComparer = Comparer, 'with the designer''s comparer on the handle');
  finally
    Handle.BoldComparer := nil;
    Comparer.Free;
  end;
end;

procedure TTestBoldGridCore.TestTheCurrentRowFollowsItsObjectWhenSorted;
var
  Column: TBoldGridCoreColumn;
  Two: TClassA;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Two := MadeObject(1);
  FCore.CurrentRow := 1;
  Display;
  FCore.SortBy(Column, bsdDescending);
  Display;
  Assert.AreEqual(0, FCore.CurrentRow, 'two sorts first');
  Assert.IsTrue(FCore.Element(FCore.CurrentRow) = Two, 'and stays the current row');
  Assert.IsTrue(Handle.CurrentBoldObject = Two, 'and the handle''s current object');
end;

procedure TTestBoldGridCore.TestAnEditedValueSortsAgain;
var
  Column: TBoldGridCoreColumn;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.SortBy(Column, bsdAscending);
  Display;
  MadeObject(0).aString := 'zz';
  Display;
  Assert.AreEqual('three,two,zz', ColumnTexts(0), 'the edited object sorts to its new place');
end;

procedure TTestBoldGridCore.TestRemovingTheSortColumnTakesTheSortAway;
var
  Column: TBoldGridCoreColumn;
begin
  Column := AddColumn('aString');
  AddColumn('aInteger');
  FCore.BoldHandle := Handle;
  Display;
  FCore.SortBy(Column, bsdDescending);
  Display;
  FreeColumn(Column);
  Display;
  Assert.IsTrue(FCore.SortColumn = nil, 'no sort column');
  Assert.AreEqual('1,2,3', ColumnTexts(0), 'the order of the list');
  Assert.IsTrue(Handle.BoldComparer = nil, 'the handle has no comparer again');
end;

procedure TTestBoldGridCore.TestFilterContainsIgnoringCase;
var
  Column: TBoldGridCoreColumn;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Column.FilterText := 'T';
  Display;
  Assert.AreEqual('two,three', ColumnTexts(0), 'the texts with a t, in the order of the list');
  Column.FilterText := 'hRE';
  Display;
  Assert.AreEqual('three', ColumnTexts(0), 'anywhere in the text');
  Column.FilterText := '';
  Display;
  Assert.AreEqual('one,two,three', ColumnTexts(0), 'an empty filter shows every row');
  Assert.IsTrue(Handle.BoldFilter = nil, 'and the handle has no filter again');
end;

procedure TTestBoldGridCore.TestFiltersOfTwoColumns;
var
  Text, Number: TBoldGridCoreColumn;
begin
  Text := AddColumn('aString');
  Number := AddColumn('aInteger');
  FCore.BoldHandle := Handle;
  Display;
  Text.FilterText := 't';
  Number.FilterText := '3';
  Display;
  Assert.AreEqual('three', ColumnTexts(0), 'a row shows when it passes both');
  FCore.ClearFilters;
  Display;
  Assert.AreEqual(3, FCore.RowCount, 'ClearFilters shows every row');
end;

procedure TTestBoldGridCore.TestFilterAndTheDesignerFilter;
var
  Filter: TNotTwoFilter;
  Column: TBoldGridCoreColumn;
begin
  Filter := TNotTwoFilter.Create(nil);
  try
    Handle.BoldFilter := Filter;
    Column := AddColumn('aString');
    FCore.BoldHandle := Handle;
    Display;
    Assert.AreEqual('one,three', ColumnTexts(0), 'the designer''s filter');
    Column.FilterText := 'o';
    Display;
    Assert.AreEqual('one', ColumnTexts(0), 'two has an o but does not pass the designer''s filter');
    Column.FilterText := '';
    Display;
    Assert.AreEqual('one,three', ColumnTexts(0), 'the designer''s filter alone again');
    Assert.IsTrue(Handle.BoldFilter = Filter, 'which is on the handle again');
  finally
    Handle.BoldFilter := nil;
    Filter.Free;
  end;
end;

procedure TTestBoldGridCore.TestAnEditedValueFiltersAgain;
var
  Column: TBoldGridCoreColumn;
  One, Two: TClassA;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  One := MadeObject(0);
  Two := MadeObject(1);
  Column.FilterText := 't';
  Display;
  Assert.AreEqual('two,three', ColumnTexts(0), 'filtered');
  One.aString := 'ten';
  Display;
  Assert.AreEqual('ten,two,three', ColumnTexts(0), 'an object that passes now shows');
  Two.aString := 'zwei';
  Display;
  Assert.AreEqual('ten,three', ColumnTexts(0), 'an object that no longer passes is gone');
end;

procedure TTestBoldGridCore.TestABooleanColumnIsKnownByItsType;
var
  Flag, Text, Comparison: TBoldGridCoreColumn;
begin
  Flag := AddColumn('aBoolean');
  Text := AddColumn('aString');
  Comparison := AddColumn('aInteger = 2');
  Assert.IsFalse(Flag.IsBoolean, 'without a handle the type is not known');
  FCore.BoldHandle := Handle;
  Assert.IsTrue(Flag.IsBoolean, 'a Boolean attribute');
  Assert.IsFalse(Text.IsBoolean, 'a String attribute');
  Assert.IsTrue(Comparison.IsBoolean, 'an OCL comparison');
  Text.BoldProperties.Expression := 'aString = ''two''';
  Assert.IsTrue(Text.IsBoolean, 'a changed expression is looked at again');
end;

procedure TTestBoldGridCore.TestTheCheckFilterShowsCheckedOrUncheckedRows;
var
  Flag: TBoldGridCoreColumn;
begin
  AddColumn('aString');
  Flag := AddColumn('aBoolean');
  MadeObject(0).aBoolean := True;
  MadeObject(1).aBoolean := False;
  // Neither checked nor unchecked
  MadeObject(2).M_aBoolean.SetToNull;
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(Flag.CheckFilter = bcfNone, 'no filter at first');
  Flag.CheckFilter := bcfChecked;
  Display;
  Assert.AreEqual('one', ColumnTexts(0), 'only the checked row');
  Flag.CheckFilter := bcfUnchecked;
  Display;
  Assert.AreEqual('two', ColumnTexts(0), 'only the unchecked row; null is neither');
  Flag.CheckFilter := bcfNone;
  Display;
  Assert.AreEqual('one,two,three', ColumnTexts(0), 'every row again');
  Assert.IsTrue(Handle.BoldFilter = nil, 'and the handle has no filter again');
  Flag.CheckFilter := bcfChecked;
  FCore.ClearFilters;
  Display;
  Assert.IsTrue(Flag.CheckFilter = bcfNone, 'ClearFilters takes it away too');
  Assert.AreEqual(3, FCore.RowCount, 'and shows every row');
end;

procedure TTestBoldGridCore.TestCycleCheckFilterGoesCheckedUncheckedNone;
var
  Flag: TBoldGridCoreColumn;
begin
  Flag := AddColumn('aBoolean');
  Flag.CycleCheckFilter;
  Assert.IsTrue(Flag.CheckFilter = bcfChecked, 'no filter, then checked');
  Flag.CycleCheckFilter;
  Assert.IsTrue(Flag.CheckFilter = bcfUnchecked, 'then unchecked');
  Flag.CycleCheckFilter;
  Assert.IsTrue(Flag.CheckFilter = bcfNone, 'then no filter again');
end;

procedure TTestBoldGridCore.TestAnEditedBooleanFiltersAgain;
var
  Flag: TBoldGridCoreColumn;
begin
  AddColumn('aString');
  Flag := AddColumn('aBoolean');
  MadeObject(0).aBoolean := True;
  MadeObject(1).aBoolean := False;
  MadeObject(2).aBoolean := False;
  FCore.BoldHandle := Handle;
  Display;
  Flag.CheckFilter := bcfChecked;
  Display;
  Assert.AreEqual('one', ColumnTexts(0), 'checked');
  MadeObject(1).aBoolean := True;
  Display;
  Assert.AreEqual('one,two', ColumnTexts(0), 'a row checked now shows');
  MadeObject(0).aBoolean := False;
  Display;
  Assert.AreEqual('two', ColumnTexts(0), 'a row no longer checked is gone');
end;

procedure TTestBoldGridCore.TestTheCheckStateOfABooleanCell;
begin
  AddColumn('aString');
  AddColumn('aBoolean');
  MadeObject(0).aBoolean := True;
  MadeObject(1).aBoolean := False;
  MadeObject(2).M_aBoolean.SetToNull;
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FCore.CellCheckState(1, 0) = bcsChecked, 'True: checked');
  Assert.IsTrue(FCore.CellCheckState(1, 1) = bcsUnchecked, 'False: unchecked');
  Assert.IsTrue(FCore.CellCheckState(1, 2) = bcsNull, 'null: neither');
  Assert.IsTrue(FCore.CellCheckState(0, 0) = bcsNull, 'a string is no Boolean');
  Assert.IsTrue(FCore.CellCheckState(2, 0) = bcsNull, 'nor is a column that is not there');
  Assert.IsTrue(FCore.CellCheckState(1, 3) = bcsNull, 'nor a row that is not there');
end;

procedure TTestBoldGridCore.TestToggleCellChecksAndUnchecks;
begin
  AddColumn('aString');
  AddColumn('aBoolean');
  MadeObject(0).aBoolean := True;
  MadeObject(1).aBoolean := False;
  MadeObject(2).M_aBoolean.SetToNull;
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FCore.ToggleCell(1, 0), 'a checked cell is toggled');
  Assert.IsFalse(MadeObject(0).aBoolean, 'to unchecked');
  Assert.IsTrue(FCore.ToggleCell(1, 1), 'an unchecked cell');
  Assert.IsTrue(MadeObject(1).aBoolean, 'to checked');
  Assert.IsTrue(FCore.ToggleCell(1, 2), 'a null cell');
  Assert.IsTrue(MadeObject(2).aBoolean, 'to checked as well');
  Display;
  Assert.IsTrue(FCore.CellCheckState(1, 0) = bcsUnchecked, 'the cell shows the new value');
end;

procedure TTestBoldGridCore.TestToggleCellLeavesWhatItCannotChange;
begin
  AddColumn('aString');
  AddColumn('aInteger = 2');
  FCore.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FCore.CellCheckState(1, 1) = bcsChecked, 'a derived Boolean has a state');
  Assert.IsFalse(FCore.ToggleCell(1, 1), 'but is not toggled');
  Assert.IsTrue(FCore.CellCheckState(1, 1) = bcsChecked, 'and keeps its state');
  Assert.IsFalse(FCore.ToggleCell(0, 0), 'a string cell is not toggled');
  Assert.AreEqual('one', FCore.CellText(0, 0), 'and keeps its text');
  Assert.IsFalse(FCore.ToggleCell(2, 0), 'nor a column that is not there');
  Assert.IsFalse(FCore.ToggleCell(1, 3), 'nor a row that is not there');
end;

procedure TTestBoldGridCore.TestANewRowStaysLastAndVisibleUntilLeft;
var
  Column: TBoldGridCoreColumn;
  Added: TClassA;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.SortBy(Column, bsdAscending);
  Column.FilterText := 'o';
  Display;
  Assert.AreEqual('one,two', ColumnTexts(0), 'sorted and filtered');
  Added := FCore.Append as TClassA;
  Display;
  Assert.AreEqual(3, FCore.RowCount, 'the new row shows, empty as it is');
  Assert.IsTrue(FCore.Element(2) = Added, 'last');
  Assert.AreEqual(2, FCore.CurrentRow, 'and current');
  Added.aString := 'aaa';
  Display;
  Assert.AreEqual('one,two,aaa', ColumnTexts(0), 'still last and shown, though it sorts first and has no o');
  FCore.CurrentRow := 0;
  Display;
  Assert.AreEqual('one,two', ColumnTexts(0), 'left: it is filtered like the others');
end;

procedure TTestBoldGridCore.TestANewRowSortsIntoPlaceWhenLeft;
var
  Column: TBoldGridCoreColumn;
  Added: TClassA;
  Three: TClassA;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  Three := MadeObject(2);
  FCore.SortBy(Column, bsdAscending);
  Display;
  Added := FCore.Append as TClassA;
  Display;
  Added.aString := 'four';
  Display;
  Assert.AreEqual('one,three,two,four', ColumnTexts(0), 'the new row stays last');
  FCore.CurrentRow := 1;
  Display;
  Assert.AreEqual('four,one,three,two', ColumnTexts(0), 'left: it sorts into its place');
  Assert.IsTrue(FCore.Element(FCore.CurrentRow) = Three, 'the row chosen stays current');
end;

procedure TTestBoldGridCore.TestANewRowLeftThroughTheHandle;
var
  Comparer: TDescendingComparer;
  Added: TClassA;
begin
  Comparer := TDescendingComparer.Create(nil);
  try
    Handle.BoldComparer := Comparer;
    AddColumn('aString');
    FCore.BoldHandle := Handle;
    Display;
    Added := FCore.Append as TClassA;
    Display;
    Added.aString := 'zz';
    Display;
    Assert.AreEqual('two,three,one,zz', ColumnTexts(0), 'sorted by the designer: the new row stays last');
    Handle.CurrentIndex := 0;
    Display;
    Assert.AreEqual('zz,two,three,one', ColumnTexts(0), 'left through the handle: it sorts into its place');
    // While the rows were shown the grid's comparer stayed; the next change
    // of the sort gives the handle back the designer's
    FCore.SortBy(nil, bsdNone);
    Assert.IsTrue(Handle.BoldComparer = Comparer, 'the designer''s comparer is back');
  finally
    Handle.BoldComparer := nil;
    Comparer.Free;
  end;
end;

procedure TTestBoldGridCore.TestDeletingTheNewRow;
var
  Column: TBoldGridCoreColumn;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.SortBy(Column, bsdDescending);
  Display;
  FCore.Append;
  Display;
  Assert.AreEqual(4, FCore.RowCount, 'the new row');
  FCore.DeleteRow(FCore.CurrentRow);
  Display;
  Assert.AreEqual('two,three,one', ColumnTexts(0), 'gone, the others sorted');
end;

procedure TTestBoldGridCore.TestNoSortWithoutAListHandle;
var
  Expression: TBoldExpressionHandle;
  Cursor: TBoldCursorHandle;
  Column: TBoldGridCoreColumn;
begin
  Expression := TBoldExpressionHandle.Create(nil);
  Cursor := TBoldCursorHandle.Create(nil);
  try
    Expression.RootHandle := FDataModule.BoldSystemHandle1;
    Expression.Expression := 'ClassA.allInstances';
    Cursor.RootHandle := Expression;
    Column := AddColumn('aString');
    FCore.BoldHandle := Cursor;
    Display;
    Assert.AreEqual(3, FCore.RowCount, 'the rows of a cursor handle');
    Assert.IsFalse(FCore.CanSortAndFilter, 'which is no list handle');
    FCore.SortBy(Column, bsdDescending);
    Column.FilterText := 'one';
    Display;
    Assert.AreEqual('one,two,three', ColumnTexts(0), 'the rows stay as the handle has them');
    Assert.IsFalse(FCore.SortsOrFiltersTheHandle, 'nothing was put on the handle');
  finally
    FCore.BoldHandle := nil;
    Cursor.Free;
    Expression.Free;
  end;
end;

procedure TTestBoldGridCore.TestFreeingTheCoreGivesTheHandleBackItsComparer;
var
  Comparer: TDescendingComparer;
  Column: TBoldGridCoreColumn;
begin
  Comparer := TDescendingComparer.Create(nil);
  try
    Handle.BoldComparer := Comparer;
    Column := AddColumn('aString');
    FCore.BoldHandle := Handle;
    Display;
    FCore.SortBy(Column, bsdAscending);
    Column.FilterText := 'o';
    Display;
    Assert.IsTrue(Handle.BoldComparer <> Comparer, 'the grid''s comparer is on the handle');
    FreeAndNil(FCore);
    Assert.IsTrue(Handle.BoldComparer = Comparer, 'freeing the grid gives the handle its comparer back');
    Assert.IsTrue(Handle.BoldFilter = nil, 'and no filter, as it had');
    Assert.AreEqual('two', ListObject(0).aString, 'the handle sorts by it');
  finally
    Handle.BoldComparer := nil;
    Comparer.Free;
  end;
end;

procedure TTestBoldGridCore.TestAFreedHandleWhileSorted;
var
  Column: TBoldGridCoreColumn;
begin
  Column := AddColumn('aString');
  FCore.BoldHandle := Handle;
  Display;
  FCore.SortBy(Column, bsdAscending);
  Column.FilterText := 'o';
  Display;
  FDataModule.BoldListHandle1.Free;
  Display;
  Assert.IsTrue(FCore.BoldHandle = nil, 'the core lets go of the freed handle');
  Assert.IsFalse(FCore.SortsOrFiltersTheHandle, 'and of sorting it');
  Column.FilterText := '';
  FCore.SortBy(nil, bsdNone);
  Assert.AreEqual(0, FCore.RowCount, 'no rows, and nothing broke');
end;

procedure TTestBoldGridCore.FreeOwnHandle;
begin
  FreeAndNil(FOwnHandle);
end;

procedure TTestBoldGridCore.TestAHandleTakenFromASortingGridCanBeFreed;
var
  Column: TBoldGridCoreColumn;
begin
  FOwnHandle := TBoldListHandle.Create(nil);
  FOwnHandle.RootHandle := FDataModule.BoldSystemHandle1;
  FOwnHandle.Expression := 'ClassA.allInstances';
  Column := AddColumn('aString');
  FCore.BoldHandle := FOwnHandle;
  Display;
  FCore.SortBy(Column, bsdAscending);
  Display;
  Assert.IsTrue(FCore.SortsOrFiltersTheHandle, 'the grid sorts through the handle');
  // Taking the handle away gives it its own order back, which changes its
  // value: the grid must not go on listening to a handle it no longer has
  FCore.BoldHandle := nil;
  Assert.WillNotRaiseAny(FreeOwnHandle, 'freeing a handle the grid no longer has');
  Display;
  Assert.AreEqual(0, FCore.RowCount, 'and the grid has no rows');
end;

procedure TTestBoldGridCore.TestAHandleReplacedBeforeTheGridShowsItCanBeFreed;
begin
  FOwnHandle := TBoldListHandle.Create(nil);
  FOwnHandle.RootHandle := FDataModule.BoldSystemHandle1;
  FOwnHandle.Expression := 'ClassA.allInstances';
  AddColumn('aString');
  // No sort and no display in between: the follower is not current when
  // the second handle comes
  FCore.BoldHandle := FOwnHandle;
  FCore.BoldHandle := Handle;
  Assert.WillNotRaiseAny(FreeOwnHandle, 'freeing a handle the grid no longer has');
  Display;
  Assert.AreEqual(3, FCore.RowCount, 'the grid shows the handle it has');
end;

initialization
  BoldRegisterTest(TTestBoldGridCore);

end.
