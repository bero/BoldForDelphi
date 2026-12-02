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
  end;

implementation

uses
  {$IFNDEF FPC}
  Types, // TList.Remove is inlined from it (H2443 without)
  {$ENDIF}
  SysUtils,
  BoldQueue;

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

initialization
  BoldRegisterTest(TTestBoldGridCore);

end.
