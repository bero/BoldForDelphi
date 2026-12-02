unit Test.BoldGridCore;

{ Tests for TBoldGridCore, the framework-neutral part of the Bold-aware grids
  (#140): rows, cell texts, the current row and the handle's current element
  both ways, and the changes it reports, without a form. Bold's display queue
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
    function Handle: TBoldListHandle;
    function AddColumn(const AExpression: string): TBoldGridCoreColumn;
    procedure FreeColumn(AColumn: TBoldGridCoreColumn);
    function ListObject(AIndex: Integer): TClassA;
    function ColumnTexts(ACol: Integer): string;
    procedure Display;
    procedure CountRowsChanged(Sender: TObject);
    procedure CountCurrentRowChanged(Sender: TObject);
    procedure NoteCellChanged(Sender: TBoldGridCore; ACol, ARow: Integer);
    procedure EditARowThatIsNotThere;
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
  end;

implementation

uses
  {$IFNDEF FPC}
  Types, // TList.Remove is inlined from it (H2443 without)
  {$ENDIF}
  SysUtils,
  BoldDefs,
  BoldElements,
  BoldSortedHandle,
  BoldQueue;

type
  { Sorts by aString, descending }
  TDescendingComparer = class(TBoldComparer)
  public
    function Compare(Item1, Item2: TBoldElement): Integer; override;
  end;

function TDescendingComparer.Compare(Item1, Item2: TBoldElement): Integer;
begin
  Result := CompareStr(TClassA(Item2).aString, TClassA(Item1).aString);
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
  FColumns := TList.Create;
  FCore := TBoldGridCore.Create(nil);
  FCore.OnRowsChanged := CountRowsChanged;
  FCore.OnCurrentRowChanged := CountCurrentRowChanged;
  FCore.OnCellChanged := NoteCellChanged;
end;

procedure TTestBoldGridCore.TearDown;
begin
  while FColumns.Count > 0 do
    FreeColumn(TBoldGridCoreColumn(FColumns[0]));
  FreeAndNil(FColumns);
  FreeAndNil(FCore);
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

initialization
  BoldRegisterTest(TTestBoldGridCore);

end.
