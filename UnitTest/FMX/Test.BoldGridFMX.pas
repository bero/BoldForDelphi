unit Test.BoldGridFMX;

{ DUnitX tests for TBoldGridFMX, the Bold-aware FMX grid (#140), through its
  model: the values of the cells, the number of rows, the selected row and
  the handle's current element both ways, editing, header clicks that sort
  and column filters, the filter row with its checks for Boolean columns,
  the key that shows and hides it, and the check boxes of Boolean cells.
  The grid is never shown; Bold's
  display queue is run as an application's idle loop would run it. The
  framework-neutral part, TBoldGridCore, has its own tests in both suites
  (Test.BoldGridCore). }

interface

uses
  System.Classes,
  FMX.Controls,
  FMX.Forms,
  FMX.Grid,
  BoldTestFramework,
  BoldListHandle,
  BoldGridCore,
  BoldGridFMX,
  // TestModel1 before jehoBCBoldTest: both declare TClassA, and the
  // unqualified TClassA here is jehoBCBoldTest's (the later unit wins)
  TestModel1,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  [Category('FMX')]
  TTestBoldGridFMX = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FGrid: TBoldGridFMX;
    // Never shown; it gives the grid a scene, without which FMX applies no style
    FForm: TForm;
    FHeaderClicks: string;
    function Handle: TBoldListHandle;
    procedure StyleTheGrid;
    function ListObject(AIndex: Integer): TClassA;
    function CellText(ACol, ARow: Integer): string;
    function ColumnTexts(ACol: Integer): string;
    procedure Display;
    procedure NoteHeaderClick(Column: TColumn);
    function GridColumn(AIndex: Integer): TBoldGridColumnFMX;
    // A column for aBoolean, the third; the first ClassA is True, the second
    // False and the third null
    function AddBooleanColumn: TBoldGridColumnFMX;
    // Gives the key to the control as the form gives it to the focused one,
    // and returns what is left of it
    function PressKey(AControl: TControl; AKey: Word; AShift: TShiftState): Word;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // FMX draws the grid through a presentation it finds by the class's name;
    // without one a form shows an error text instead of the grid (found by
    // the VM's scratch program BoldGridShow on a shown form)
    procedure TestTheGridHasTheStyledGridPresentation;
    // A row is an object (Roland, 2026-12-03)
    procedure TestARowIsSelectedAsAWholeAndAlwaysShown;
    procedure TestColumnsAreTheCoresColumns;
    procedure TestARowPerObject;
    procedure TestCellValuesComeFromTheExpressions;
    procedure TestSelectingARowMovesTheHandle;
    procedure TestTheHandleMovesTheSelection;
    procedure TestAChangedValueShows;
    procedure TestANewObjectAddsARow;
    procedure TestADeletedObjectRemovesItsRow;
    procedure TestAFreedColumnLeavesTheCore;
    // Editing (#140 step 4)
    procedure TestAnEditedCellIsWrittenToTheObject;
    procedure TestOnlyAMemberCanBeEdited;
    procedure TestAppendSelectsTheNewRow;
    procedure TestDeleteRowDeletesTheObject;
    // Sorting and filtering (#140 step 5)
    procedure TestHeaderClicksSortAscendingDescendingOff;
    procedure TestAColumnFilterShowsTheRowsThatContainIt;
    // The filter row (#140 step 5, part 2). The edits come with the style,
    // which FMX applies only to a control on a form: StyleTheGrid.
    procedure TestTheFilterRowHasAnEditPerColumn;
    procedure TestTypingInTheFilterRowFilters;
    procedure TestAFilterTextSetInCodeShowsInTheRow;
    procedure TestTheFilterRowIsDisabledWithoutAListHandle;
    procedure TestNoFilterRowWhenItIsOff;
    // A Boolean column's filter is a check with three states: no filter, only
    // checked rows, only unchecked rows (Roland, 2026-12-06)
    procedure TestABooleanColumnHasACheckInTheFilterRow;
    procedure TestTheCheckCyclesTheColumnsCheckFilter;
    procedure TestACheckFilterSetInCodeShowsInTheCheck;
    // A key shows and hides the filter row, Ctrl+F unless FilterRowShortCut
    // says otherwise (Roland, 2026-12-06)
    procedure TestTheShortCutHidesAndShowsTheFilterRow;
    procedure TestTheShortCutInTheFilterRowHidesIt;
    procedure TestTheShortCutCanBeChanged;
    // A Boolean cell is a check box, toggled by a click on it or by Space
    // when the grid can be edited (Roland, 2026-12-06)
    procedure TestABooleanCellIsACheckBoxNotAnEditor;
    procedure TestACheckedAndAnUncheckedCellLookDifferent;
    procedure TestSpaceTogglesTheSelectedCheckBox;
    procedure TestAReadOnlyGridDoesNotToggle;
    // A form file (#140 step 6): the columns are child objects, which the
    // reader finds by their class name
    procedure TestTheColumnsSurviveAFormFile;
  end;

implementation

uses
  System.SysUtils,
  System.UITypes,
  System.Types,
  System.Rtti,
  FMX.Types,
  FMX.Graphics,
  FMX.Edit,
  FMX.Grid.Style,
  BoldQueue;

const
  cNames: array[0..2] of string = ('one', 'two', 'three');

{ TTestBoldGridFMX }

procedure TTestBoldGridFMX.SetUp;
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
  FGrid := TBoldGridFMX.Create(nil);
  FGrid.AddColumn('aString', 'String');
  FGrid.AddColumn('aInteger', 'Integer');
end;

procedure TTestBoldGridFMX.TearDown;
begin
  // The grid before the form, which would free it as its child
  FreeAndNil(FGrid);
  FreeAndNil(FForm);
  FreeAndNil(FDataModule);
  inherited;
end;

{ TStyledControl.ApplyStyleLookup does nothing while Scene is nil: the grid
  goes on a form that is never shown }
procedure TTestBoldGridFMX.StyleTheGrid;
begin
  if not Assigned(FForm) then
    FForm := TForm.CreateNew(nil);
  FGrid.Parent := FForm;
  FGrid.ApplyStyleLookup;
end;

function TTestBoldGridFMX.Handle: TBoldListHandle;
begin
  Result := FDataModule.BoldListHandle1;
end;

function TTestBoldGridFMX.ListObject(AIndex: Integer): TClassA;
begin
  Result := Handle.List[AIndex] as TClassA;
end;

{ The value the grid shows, from its cache when it has one }
function TTestBoldGridFMX.CellText(ACol, ARow: Integer): string;
begin
  Result := FGrid.Model.GetValue(ACol, ARow, False).ToString;
end;

function TTestBoldGridFMX.ColumnTexts(ACol: Integer): string;
var
  Row: Integer;
begin
  Result := '';
  for Row := 0 to FGrid.RowCount - 1 do
  begin
    if Row > 0 then
      Result := Result + ',';
    Result := Result + CellText(ACol, Row);
  end;
end;

{ What the idle loop of an application does }
procedure TTestBoldGridFMX.Display;
begin
  TBoldQueueable.DisplayAll;
end;

procedure TTestBoldGridFMX.NoteHeaderClick(Column: TColumn);
begin
  FHeaderClicks := FHeaderClicks + '[' + Column.Header + ']';
end;

function TTestBoldGridFMX.GridColumn(AIndex: Integer): TBoldGridColumnFMX;
begin
  Result := FGrid.Columns[AIndex] as TBoldGridColumnFMX;
end;

function TTestBoldGridFMX.AddBooleanColumn: TBoldGridColumnFMX;
begin
  ListObject(0).aBoolean := True;
  ListObject(1).aBoolean := False;
  ListObject(2).M_aBoolean.SetToNull;
  Result := FGrid.AddColumn('aBoolean', 'Boolean');
end;

function TTestBoldGridFMX.PressKey(AControl: TControl; AKey: Word; AShift: TShiftState): Word;
var
  KeyChar: WideChar;
begin
  Result := AKey;
  KeyChar := #0;
  (AControl as IControl).KeyDown(Result, KeyChar, AShift);
end;

procedure TTestBoldGridFMX.TestTheGridHasTheStyledGridPresentation;
begin
  // TPresentedControl.AfterConstruction loads the presentation
  Assert.IsTrue(FGrid.Presentation is TStyledGrid, 'the grid is drawn by FMX''s styled grid');
  Assert.IsTrue(FGrid.Presentation is TStyledBoldGridFMX, 'with the filter row');
end;

procedure TTestBoldGridFMX.TestARowIsSelectedAsAWholeAndAlwaysShown;
begin
  Assert.IsTrue(TGridOption.RowSelect in FGrid.Options, 'a click selects the whole row');
  Assert.IsTrue(TGridOption.AlwaysShowSelection in FGrid.Options, 'shown also without focus');
  Assert.IsTrue(TGridOption.Editing in FGrid.Options, 'and the cells can still be edited');
  Assert.IsTrue(TGridOption.HeaderClick in FGrid.Options, 'and header clicks sort');
end;

procedure TTestBoldGridFMX.TestColumnsAreTheCoresColumns;
begin
  Assert.AreEqual(2, FGrid.ColumnCount, 'two columns in the grid');
  Assert.AreEqual(2, FGrid.Core.ColumnCount, 'and in its core');
  Assert.AreEqual('aInteger', FGrid.Core.Columns[1].BoldProperties.Expression, 'in the same order');
end;

procedure TTestBoldGridFMX.TestARowPerObject;
begin
  Assert.AreEqual(0, FGrid.RowCount, 'no handle, no rows');
  FGrid.BoldHandle := Handle;
  Display;
  Assert.AreEqual(3, FGrid.RowCount, 'a row per ClassA');
end;

procedure TTestBoldGridFMX.TestCellValuesComeFromTheExpressions;
begin
  FGrid.BoldHandle := Handle;
  Display;
  Assert.AreEqual('one,two,three', ColumnTexts(0), 'the first column');
  Assert.AreEqual('1,2,3', ColumnTexts(1), 'the second column');
end;

procedure TTestBoldGridFMX.TestSelectingARowMovesTheHandle;
begin
  FGrid.BoldHandle := Handle;
  Display;
  FGrid.Row := 2;
  Assert.AreEqual(2, Handle.CurrentIndex, 'the handle follows the selected row');
  Display;
  Assert.AreEqual(2, FGrid.Row, 'and the row stays selected once Bold has caught up');
end;

procedure TTestBoldGridFMX.TestTheHandleMovesTheSelection;
begin
  FGrid.BoldHandle := Handle;
  Display;
  Handle.CurrentIndex := 1;
  Display;
  Assert.AreEqual(1, FGrid.Row, 'the selected row follows the handle');
end;

procedure TTestBoldGridFMX.TestAChangedValueShows;
begin
  FGrid.BoldHandle := Handle;
  Display;
  Assert.AreEqual('three', CellText(0, 2), 'the value before');
  ListObject(2).aString := 'drei';
  Display;
  Assert.AreEqual('drei', CellText(0, 2), 'the grid shows the new value, not its cached one');
end;

procedure TTestBoldGridFMX.TestANewObjectAddsARow;
var
  Obj: TClassA;
begin
  FGrid.BoldHandle := Handle;
  Display;
  ColumnTexts(0);
  Obj := TClassA.Create(FDataModule.BoldSystemHandle1.System);
  Obj.aString := 'four';
  Display;
  Assert.AreEqual(4, FGrid.RowCount, 'a row for the new object');
  Assert.AreEqual('one,two,three,four', ColumnTexts(0), 'with its value');
end;

procedure TTestBoldGridFMX.TestADeletedObjectRemovesItsRow;
begin
  FGrid.BoldHandle := Handle;
  Display;
  ColumnTexts(0);
  ListObject(1).Delete;
  Display;
  Assert.AreEqual(2, FGrid.RowCount, 'the row of the deleted object is gone');
  Assert.AreEqual('one,three', ColumnTexts(0), 'and no cached value of it is left');
end;

procedure TTestBoldGridFMX.TestAFreedColumnLeavesTheCore;
begin
  FGrid.BoldHandle := Handle;
  Display;
  FGrid.Columns[0].Free;
  Display;
  Assert.AreEqual(1, FGrid.ColumnCount, 'one column left in the grid');
  Assert.AreEqual(1, FGrid.Core.ColumnCount, 'and in its core');
  Assert.AreEqual('1,2,3', ColumnTexts(0), 'the other one');
end;

procedure TTestBoldGridFMX.TestAnEditedCellIsWrittenToTheObject;
begin
  FGrid.BoldHandle := Handle;
  Display;
  FGrid.Row := 1;
  // What the cell editor does when the user leaves it
  FGrid.Columns[0].EditingDone(nil, 'zwei', True);
  Assert.AreEqual('zwei', ListObject(1).aString, 'the object has the new value');
  Display;
  Assert.AreEqual('zwei', CellText(0, 1), 'and the grid shows it');
end;

procedure TTestBoldGridFMX.TestOnlyAMemberCanBeEdited;
begin
  FGrid.AddColumn('aString.length', 'Length');
  FGrid.BoldHandle := Handle;
  Display;
  FGrid.Row := 0;
  Assert.IsTrue(FGrid.Columns[0].CanEdit, 'an attribute can be edited');
  Assert.IsFalse(FGrid.Columns[2].CanEdit, 'an expression that is not a member cannot');
end;

procedure TTestBoldGridFMX.TestAppendSelectsTheNewRow;
var
  Added: TObject;
begin
  FGrid.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FGrid.CanAppend, 'the extent of ClassA can take a new object');
  Added := FGrid.Append;
  Display;
  Assert.AreEqual(4, FGrid.RowCount, 'a row for it');
  Assert.AreEqual(3, FGrid.Row, 'which is selected');
  Assert.IsTrue(FGrid.Element(FGrid.Row) = Added, 'and is the new object');
end;

procedure TTestBoldGridFMX.TestDeleteRowDeletesTheObject;
begin
  FGrid.BoldHandle := Handle;
  Display;
  ColumnTexts(0);
  Assert.IsTrue(FGrid.CanDeleteRow(1), 'a ClassA can be deleted');
  FGrid.DeleteRow(1);
  Display;
  Assert.AreEqual(2, FGrid.RowCount, 'its row is gone');
  Assert.AreEqual('one,three', ColumnTexts(0), 'the others stay');
end;

{ A click on a header reaches the model's OnHeaderClick, as TGridHeaderItem.Click calls it }
procedure TTestBoldGridFMX.TestHeaderClicksSortAscendingDescendingOff;
begin
  FGrid.OnHeaderClick := NoteHeaderClick;
  FGrid.BoldHandle := Handle;
  Display;
  FGrid.Model.OnHeaderClick(FGrid.Columns[0]);
  Display;
  Assert.AreEqual('one,three,two', ColumnTexts(0), 'first click: ascending');
  Assert.IsTrue(GridColumn(0).SortDirection = bsdAscending, 'the column shows it');
  FGrid.Model.OnHeaderClick(FGrid.Columns[0]);
  Display;
  Assert.AreEqual('two,three,one', ColumnTexts(0), 'second click: descending');
  FGrid.Model.OnHeaderClick(FGrid.Columns[0]);
  Display;
  Assert.AreEqual('one,two,three', ColumnTexts(0), 'third click: the order of the list');
  Assert.IsTrue(GridColumn(0).SortDirection = bsdNone, 'no column sorts');
  Assert.AreEqual('[String][String][String]', FHeaderClicks, 'the form''s OnHeaderClick is called for each');
end;

procedure TTestBoldGridFMX.TestAColumnFilterShowsTheRowsThatContainIt;
begin
  FGrid.BoldHandle := Handle;
  Display;
  GridColumn(0).FilterText := 'T';
  Display;
  Assert.AreEqual(2, FGrid.RowCount, 'two rows have a t');
  Assert.AreEqual('two,three', ColumnTexts(0), 'these');
  Assert.AreEqual('2,3', ColumnTexts(1), 'with their other cells');
  FGrid.ClearFilters;
  Display;
  Assert.AreEqual(3, FGrid.RowCount, 'every row again');
end;

procedure TTestBoldGridFMX.TestTheFilterRowHasAnEditPerColumn;
begin
  StyleTheGrid;
  Assert.IsNotNull(FGrid.FilterEdit(GridColumn(0)), 'an edit for the first column');
  Assert.IsNotNull(FGrid.FilterEdit(GridColumn(1)), 'and for the second');
  Assert.IsTrue(FGrid.FilterEdit(GridColumn(0)) <> FGrid.FilterEdit(GridColumn(1)), 'each its own');
end;

procedure TTestBoldGridFMX.TestTypingInTheFilterRowFilters;
begin
  FGrid.BoldHandle := Handle;
  Display;
  StyleTheGrid;
  FGrid.FilterEdit(GridColumn(0)).Text := 'T';
  Assert.AreEqual('T', GridColumn(0).FilterText, 'the edit''s text is the column''s filter');
  Display;
  Assert.AreEqual('two,three', ColumnTexts(0), 'and filters the rows');
end;

procedure TTestBoldGridFMX.TestAFilterTextSetInCodeShowsInTheRow;
begin
  StyleTheGrid;
  GridColumn(1).FilterText := '3';
  Assert.AreEqual('3', FGrid.FilterEdit(GridColumn(1)).Text, 'the edit shows it');
end;

procedure TTestBoldGridFMX.TestTheFilterRowIsDisabledWithoutAListHandle;
begin
  StyleTheGrid;
  Assert.IsFalse(FGrid.FilterEdit(GridColumn(0)).Enabled, 'no handle: nothing to filter');
  FGrid.BoldHandle := Handle;
  Display;
  Assert.IsTrue(FGrid.FilterEdit(GridColumn(0)).Enabled, 'a list handle can be filtered');
end;

procedure TTestBoldGridFMX.TestNoFilterRowWhenItIsOff;
begin
  StyleTheGrid;
  FGrid.FilterRow := False;
  Assert.IsNull(FGrid.FilterEdit(GridColumn(0)), 'no edits');
  FGrid.FilterRow := True;
  Assert.IsNotNull(FGrid.FilterEdit(GridColumn(0)), 'back again');
end;

procedure TTestBoldGridFMX.TestABooleanColumnHasACheckInTheFilterRow;
begin
  AddBooleanColumn;
  FGrid.BoldHandle := Handle;
  Display;
  StyleTheGrid;
  Assert.IsNotNull(FGrid.FilterCheck(GridColumn(2)), 'a check for the Boolean column');
  Assert.IsNull(FGrid.FilterEdit(GridColumn(2)), 'and no edit');
  Assert.IsNull(FGrid.FilterCheck(GridColumn(0)), 'no check for a string column');
  Assert.IsNotNull(FGrid.FilterEdit(GridColumn(0)), 'which has its edit');
end;

procedure TTestBoldGridFMX.TestTheCheckCyclesTheColumnsCheckFilter;
var
  Box: TBoldGridFilterCheckFMX;
  Key: Word;
  KeyChar: WideChar;
begin
  AddBooleanColumn;
  FGrid.BoldHandle := Handle;
  Display;
  StyleTheGrid;
  Box := FGrid.FilterCheck(GridColumn(2));
  Assert.IsTrue(Box.CheckFilter = bcfNone, 'no filter at first');
  Box.Cycle;
  Assert.IsTrue(GridColumn(2).CheckFilter = bcfChecked, 'a click: only checked rows');
  Assert.IsTrue(FGrid.FilterCheck(GridColumn(2)).CheckFilter = bcfChecked, 'the check shows it');
  Display;
  Assert.AreEqual('one', ColumnTexts(0), 'the row whose aBoolean is True');
  Key := 0;
  KeyChar := ' ';
  (Box as IControl).KeyDown(Key, KeyChar, []);
  Assert.IsTrue(GridColumn(2).CheckFilter = bcfUnchecked, 'Space, as a check box takes it: only unchecked rows');
  Display;
  Assert.AreEqual('two', ColumnTexts(0), 'the False row; a null is neither');
  Box.Cycle;
  Display;
  Assert.IsTrue(GridColumn(2).CheckFilter = bcfNone, 'a third time: no filter');
  Assert.AreEqual('one,two,three', ColumnTexts(0), 'every row again');
end;

procedure TTestBoldGridFMX.TestACheckFilterSetInCodeShowsInTheCheck;
begin
  AddBooleanColumn;
  FGrid.BoldHandle := Handle;
  Display;
  StyleTheGrid;
  GridColumn(2).CheckFilter := bcfUnchecked;
  Assert.IsTrue(FGrid.FilterCheck(GridColumn(2)).CheckFilter = bcfUnchecked, 'the check shows it');
  FGrid.ClearFilters;
  Assert.IsTrue(FGrid.FilterCheck(GridColumn(2)).CheckFilter = bcfNone, 'and that it is gone');
end;

procedure TTestBoldGridFMX.TestTheShortCutHidesAndShowsTheFilterRow;
begin
  FGrid.BoldHandle := Handle;
  Display;
  StyleTheGrid;
  Assert.AreEqual(Integer(scCtrl or Ord('F')), Integer(FGrid.FilterRowShortCut), 'Ctrl+F by default');
  Assert.AreEqual(0, Integer(PressKey(FGrid, vkF, [ssCtrl])), 'the grid takes Ctrl+F');
  Assert.IsFalse(FGrid.FilterRow, 'and hides the filter row');
  Assert.IsNull(FGrid.FilterEdit(GridColumn(0)), 'with its edits');
  FGrid.ColumnIndex := 1;
  PressKey(FGrid, vkF, [ssCtrl]);
  Assert.IsTrue(FGrid.FilterRow, 'Ctrl+F again shows it');
  Assert.IsTrue(FGrid.FilterEdit(GridColumn(1)).IsFocused, 'and the filter of the selected column takes the focus');
end;

{ The edit whose key hides the row is the focused control: it gives the focus
  back to the grid, and lives on in the hidden row }
procedure TTestBoldGridFMX.TestTheShortCutInTheFilterRowHidesIt;
var
  Edit: TEdit;
begin
  FGrid.BoldHandle := Handle;
  Display;
  StyleTheGrid;
  Edit := FGrid.FilterEdit(GridColumn(0));
  Edit.SetFocus;
  Assert.IsTrue(Edit.IsFocused, 'the edit has the focus');
  Assert.AreEqual(0, Integer(PressKey(Edit, vkF, [ssCtrl])), 'Ctrl+F in an edit of the row');
  Assert.IsFalse(FGrid.FilterRow, 'hides the row');
  Assert.IsFalse(Edit.IsFocused, 'the edit has given up the focus');
  Assert.IsTrue(FGrid.IsFocused, 'to the grid');
  PressKey(FGrid, vkF, [ssCtrl]);
  Assert.IsTrue(FGrid.FilterEdit(GridColumn(0)) = Edit, 'the row comes back with the same edits');
end;

procedure TTestBoldGridFMX.TestTheShortCutCanBeChanged;
begin
  StyleTheGrid;
  FGrid.FilterRowShortCut := scCtrl or Ord('G');
  PressKey(FGrid, vkF, [ssCtrl]);
  Assert.IsTrue(FGrid.FilterRow, 'Ctrl+F is no longer the grid''s');
  PressKey(FGrid, vkG, [ssCtrl]);
  Assert.IsFalse(FGrid.FilterRow, 'the grid''s new key hides the row');
  PressKey(FGrid, vkG, []);
  Assert.IsFalse(FGrid.FilterRow, 'without Ctrl it is another key');
  FGrid.FilterRowShortCut := scNone;
  PressKey(FGrid, vkG, [ssCtrl]);
  Assert.IsFalse(FGrid.FilterRow, 'no shortcut: no key shows the row');
end;

procedure TTestBoldGridFMX.TestABooleanCellIsACheckBoxNotAnEditor;
begin
  AddBooleanColumn;
  FGrid.BoldHandle := Handle;
  Display;
  Assert.IsTrue(GridColumn(2).IsCheckBoxColumn, 'the Boolean column has check boxes');
  Assert.IsFalse(GridColumn(0).IsCheckBoxColumn, 'a string column has none');
  FGrid.Row := 0;
  Assert.IsFalse(GridColumn(2).CanEdit, 'no text editor opens on a check box');
  Assert.IsTrue(GridColumn(0).CanEdit, 'one does on a string');
  Assert.IsTrue(FGrid.ToggleCell(GridColumn(2), 0), 'a click toggles the box');
  Assert.IsFalse(ListObject(0).aBoolean, 'the value is written at once');
  Assert.IsFalse(FGrid.ToggleCell(GridColumn(0), 0), 'a string cell is no check box');
end;

{ The two rows' cells drawn on bitmaps: the check mark makes them differ }
procedure TTestBoldGridFMX.TestACheckedAndAnUncheckedCellLookDifferent;

  function CellBitmap(ARow: Integer): TBitmap;
  begin
    Result := TBitmap.Create(40, 24);
    Result.Clear(TAlphaColors.White);
    if Result.Canvas.BeginScene then
    try
      GridColumn(2).DefaultDrawCell(Result.Canvas, TRectF.Create(0, 0, 40, 24), ARow, TValue.Empty, []);
    finally
      Result.Canvas.EndScene;
    end;
  end;

  function SamePixels(A, B: TBitmap): Boolean;
  var
    DataA, DataB: TBitmapData;
    X, Y: Integer;
  begin
    Result := True;
    if A.Map(TMapAccess.Read, DataA) then
    try
      if B.Map(TMapAccess.Read, DataB) then
      try
        for Y := 0 to A.Height - 1 do
          for X := 0 to A.Width - 1 do
            if DataA.GetPixel(X, Y) <> DataB.GetPixel(X, Y) then
              Exit(False);
      finally
        B.Unmap(DataB);
      end;
    finally
      A.Unmap(DataA);
    end;
  end;

var
  Checked, Unchecked, Again: TBitmap;
begin
  AddBooleanColumn;
  FGrid.BoldHandle := Handle;
  Display;
  StyleTheGrid;
  Checked := CellBitmap(0);
  Unchecked := CellBitmap(1);
  Again := CellBitmap(0);
  try
    Assert.IsFalse(SamePixels(Checked, Unchecked), 'a checked cell does not look like an unchecked one');
    Assert.IsTrue(SamePixels(Checked, Again), 'and a cell looks the same each time it is drawn');
  finally
    Checked.Free;
    Unchecked.Free;
    Again.Free;
  end;
end;

procedure TTestBoldGridFMX.TestSpaceTogglesTheSelectedCheckBox;
var
  Key: Word;
  KeyChar: WideChar;
begin
  AddBooleanColumn;
  FGrid.BoldHandle := Handle;
  Display;
  StyleTheGrid;
  FGrid.Row := 1;
  FGrid.ColumnIndex := 2;
  Key := 0;
  KeyChar := ' ';
  (FGrid as IControl).KeyDown(Key, KeyChar, []);
  Assert.IsTrue(ListObject(1).aBoolean, 'Space checks the box of the selected cell');
  Assert.IsTrue(KeyChar = #0, 'and takes the key');
end;

procedure TTestBoldGridFMX.TestAReadOnlyGridDoesNotToggle;
begin
  AddBooleanColumn;
  FGrid.BoldHandle := Handle;
  Display;
  FGrid.ReadOnly := True;
  Assert.IsFalse(FGrid.ToggleCell(GridColumn(2), 0), 'not in a read-only grid');
  FGrid.ReadOnly := False;
  FGrid.Options := FGrid.Options - [TGridOption.Editing];
  Assert.IsFalse(FGrid.ToggleCell(GridColumn(2), 0), 'nor in a grid without Editing');
  FGrid.Options := FGrid.Options + [TGridOption.Editing];
  GridColumn(2).ReadOnly := True;
  Assert.IsFalse(FGrid.ToggleCell(GridColumn(2), 0), 'nor in a read-only column');
  Assert.IsTrue(ListObject(0).aBoolean, 'the value is still True');
end;

procedure TTestBoldGridFMX.TestTheColumnsSurviveAFormFile;
var
  Stream: TMemoryStream;
  ReadGrid: TBoldGridFMX;
begin
  GridColumn(1).FilterText := '3';
  GridColumn(0).CheckFilter := bcfUnchecked;
  FGrid.FilterRowShortCut := scCtrl or Ord('G');
  Stream := TMemoryStream.Create;
  try
    Stream.WriteComponent(FGrid);
    Stream.Position := 0;
    ReadGrid := TBoldGridFMX.Create(nil);
    try
      Stream.ReadComponent(ReadGrid);
      Assert.AreEqual(2, ReadGrid.ColumnCount, 'both columns are read');
      Assert.IsTrue(ReadGrid.Columns[1] is TBoldGridColumnFMX, 'as Bold columns');
      Assert.AreEqual('aInteger', TBoldGridColumnFMX(ReadGrid.Columns[1]).BoldProperties.Expression,
        'with their expressions');
      Assert.AreEqual('3', TBoldGridColumnFMX(ReadGrid.Columns[1]).FilterText, 'and their filters');
      Assert.IsTrue(TBoldGridColumnFMX(ReadGrid.Columns[0]).CheckFilter = bcfUnchecked, 'and their check filters');
      Assert.AreEqual(Integer(scCtrl or Ord('G')), Integer(ReadGrid.FilterRowShortCut),
        'and the grid''s key for the filter row');
      Assert.AreEqual(2, ReadGrid.Core.ColumnCount, 'and in the grid''s core');
    finally
      ReadGrid.Free;
    end;
  finally
    Stream.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldGridFMX);

end.
