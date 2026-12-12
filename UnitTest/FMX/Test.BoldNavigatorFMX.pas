unit Test.BoldNavigatorFMX;

{ DUnitX tests for TBoldNavigatorFMX, the Bold navigator for FMX (#146): its
  buttons, which follow the handle through the core, clicks, the question
  before a delete, an insert through a grid, and a form file. The navigator
  is never shown; Bold's display queue is run as an application's idle loop
  would run it. What the buttons do, with every delete mode, is tested on
  the framework-neutral part, TBoldNavigatorCore, in both suites
  (Test.BoldNavigatorCore). }

interface

uses
  System.Classes,
  FMX.Forms,
  BoldTestFramework,
  BoldListHandle,
  BoldNavigatorCore,
  BoldNavigatorFMX,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  [Category('FMX')]
  TTestBoldNavigatorFMX = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FNavigator: TBoldNavigatorFMX;
    // Never shown; it gives the navigator a scene, without which FMX applies no style
    FForm: TForm;
    FClicks: string;
    FAsked: string;
    FAnswer: Boolean;
    function Handle: TBoldListHandle;
    procedure Display;
    procedure NoteClick(Sender: TObject; Button: TBoldNavigatorButton);
    procedure Answer(Sender: TObject; const AQuestion: string; var AConfirmed: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEachButtonHasAGlyphAndAHint;
    procedure TestTheVisibleButtonsShareTheWidth;
    procedure TestTheButtonsFollowTheHandle;
    procedure TestAClickOnAButtonMovesTheHandle;
    procedure TestADisabledButtonDoesNothing;
    procedure TestOnConfirmDeleteAnswersTheQuestion;
    // With a grid on the same handle, Insert goes through the grid
    procedure TestInsertThroughTheGrid;
    procedure TestAFreedGridLeavesTheNavigator;
    // The glyph takes the colour of the style's button text
    procedure TestAStyledButtonColoursItsGlyph;
    procedure TestTheNavigatorSurvivesAFormFile;
    // An OnClick handler is a method of the form: the form file names it,
    // and reading the file connects the new form's method
    procedure TestAnOnClickHandlerSurvivesAFormFile;
  end;

implementation

uses
  System.SysUtils,
  FMX.Types, // TFmxObject.GetChildrenCount is inlined from it (H2443 without)
  FMX.Grid, // TCustomGrid.GetRowCount is inlined from it (H2443 without)
  FMX.Objects,
  BoldQueue,
  BoldGridCore,
  BoldGridFMX;

const
  cNames: array[0..2] of string = ('one', 'two', 'three');

type
  { A form in small, as the root of a form file: it owns the navigator and
    has the handler of its OnClick }
  TNavigatorRoot = class(TDataModule)
  private
    FClicks: Integer;
  published
    // As on a form, a published field for the component: reading the file
    // finds the class of Navigator1 through it
    Navigator1: TBoldNavigatorFMX;
    procedure NavigatorClick(Sender: TObject; Button: TBoldNavigatorButton);
  end;

procedure TNavigatorRoot.NavigatorClick(Sender: TObject; Button: TBoldNavigatorButton);
begin
  Inc(FClicks);
end;

{ TTestBoldNavigatorFMX }

procedure TTestBoldNavigatorFMX.SetUp;
var
  i: Integer;
begin
  inherited;
  FDataModule := TjehodmBoldTest.Create(nil);
  // Read before the objects are made, so that the list has them in the order
  // of cNames (see TTestBoldDataSet.SetUp)
  Assert.AreEqual(0, Handle.List.Count, 'no ClassA before the test makes its own');
  for i := 0 to High(cNames) do
    TClassA.Create(FDataModule.BoldSystemHandle1.System).aString := cNames[i];
  // DUnitX runs every test on one fixture object, so the fields start again here
  FClicks := '';
  FAsked := '';
  FAnswer := True;
  FNavigator := TBoldNavigatorFMX.Create(nil);
  FNavigator.OnClick := NoteClick;
end;

procedure TTestBoldNavigatorFMX.TearDown;
begin
  // The navigator before the form, which would free it as its child
  FreeAndNil(FNavigator);
  FreeAndNil(FForm);
  FreeAndNil(FDataModule);
  TBoldQueueable.DisplayAll;
  inherited;
end;

function TTestBoldNavigatorFMX.Handle: TBoldListHandle;
begin
  Result := FDataModule.BoldListHandle1;
end;

{ What the idle loop of an application does }
procedure TTestBoldNavigatorFMX.Display;
begin
  TBoldQueueable.DisplayAll;
end;

procedure TTestBoldNavigatorFMX.NoteClick(Sender: TObject; Button: TBoldNavigatorButton);
begin
  FClicks := FClicks + Format('[%d]', [Ord(Button)]);
end;

procedure TTestBoldNavigatorFMX.Answer(Sender: TObject; const AQuestion: string; var AConfirmed: Boolean);
begin
  FAsked := AQuestion;
  AConfirmed := FAnswer;
end;

procedure TTestBoldNavigatorFMX.TestEachButtonHasAGlyphAndAHint;
var
  Kind: TBoldNavigatorButton;
begin
  for Kind := Low(TBoldNavigatorButton) to High(TBoldNavigatorButton) do
  begin
    Assert.IsTrue(FNavigator.Buttons[Kind].Kind = Kind, Format('button %d knows what it is', [Ord(Kind)]));
    Assert.AreNotEqual('', FNavigator.Buttons[Kind].Glyph.Data.Data, Format('button %d has a glyph', [Ord(Kind)]));
    Assert.AreEqual(TBoldNavigatorCore.ButtonHint(Kind), FNavigator.Buttons[Kind].Hint,
      Format('and the core''s hint (%d)', [Ord(Kind)]));
  end;
end;

procedure TTestBoldNavigatorFMX.TestTheVisibleButtonsShareTheWidth;
begin
  FNavigator.Width := 240;
  Assert.IsTrue(FNavigator.Buttons[nbDelete].Visible, 'Delete shows by default');
  Assert.IsFalse(FNavigator.Buttons[nbMoveUp].Visible, 'Move up does not');
  Assert.AreEqual(40, Integer(Round(FNavigator.Buttons[nbFirst].Width)), 'six buttons share 240');
  Assert.AreEqual(200, Integer(Round(FNavigator.Buttons[nbDelete].Position.X)), 'the sixth is last');
  FNavigator.VisibleButtons := [nbPrior, nbNext, nbMoveUp, nbMoveDown];
  Assert.IsFalse(FNavigator.Buttons[nbFirst].Visible, 'First is gone');
  Assert.AreEqual(60, Integer(Round(FNavigator.Buttons[nbMoveUp].Width)), 'four share 240');
  Assert.AreEqual(120, Integer(Round(FNavigator.Buttons[nbMoveUp].Position.X)), 'in the order of the buttons');
  FNavigator.Width := 400;
  Assert.AreEqual(100, Integer(Round(FNavigator.Buttons[nbMoveDown].Width)), 'and share a new width');
end;

procedure TTestBoldNavigatorFMX.TestTheButtonsFollowTheHandle;
begin
  FNavigator.BoldHandle := Handle;
  Handle.CurrentIndex := 0;
  Display;
  Assert.IsFalse(FNavigator.Buttons[nbPrior].Enabled, 'at the first: no Prior');
  Assert.IsTrue(FNavigator.Buttons[nbNext].Enabled, 'but Next');
  Assert.IsTrue(FNavigator.Buttons[nbInsert].Enabled, 'and Insert');
  Handle.CurrentIndex := 2;
  Display;
  Assert.IsTrue(FNavigator.Buttons[nbPrior].Enabled, 'at the last: Prior');
  Assert.IsFalse(FNavigator.Buttons[nbNext].Enabled, 'no Next');
  Assert.IsFalse(FNavigator.Buttons[nbMoveUp].Enabled, 'a hidden button stays disabled');
end;

procedure TTestBoldNavigatorFMX.TestAClickOnAButtonMovesTheHandle;
begin
  FNavigator.BoldHandle := Handle;
  Handle.CurrentIndex := 0;
  Display;
  // What a click on the button does
  FNavigator.Buttons[nbNext].OnClick(FNavigator.Buttons[nbNext]);
  Assert.AreEqual(1, Handle.CurrentIndex, 'Next moves the handle');
  Assert.AreEqual(Format('[%d]', [Ord(nbNext)]), FClicks, 'OnClick comes after it');
  Assert.IsTrue(FNavigator.Buttons[nbPrior].Enabled, 'and the buttons follow at once');
end;

procedure TTestBoldNavigatorFMX.TestADisabledButtonDoesNothing;
begin
  FNavigator.BoldHandle := Handle;
  Handle.CurrentIndex := 0;
  Display;
  FNavigator.BtnClick(nbPrior);
  Assert.AreEqual(0, Handle.CurrentIndex, 'no Prior at the first');
  Assert.AreEqual('', FClicks, 'and no OnClick');
end;

procedure TTestBoldNavigatorFMX.TestOnConfirmDeleteAnswersTheQuestion;
begin
  FNavigator.BoldHandle := Handle;
  FNavigator.OnConfirmDelete := Answer;
  Handle.CurrentIndex := 0;
  Display;
  FAnswer := False;
  FNavigator.BtnClick(nbDelete);
  Assert.AreEqual(FNavigator.Core.DeleteQuestionText, FAsked, 'the core''s question is asked');
  Assert.AreEqual(3, Handle.Count, 'declined: nothing deleted');
  Assert.AreEqual('', FClicks, 'and no OnClick');
  FAnswer := True;
  FNavigator.BtnClick(nbDelete);
  Assert.AreEqual(2, Handle.Count, 'confirmed: deleted');
  Assert.AreEqual(Format('[%d]', [Ord(nbDelete)]), FClicks, 'then OnClick');
end;

procedure TTestBoldNavigatorFMX.TestInsertThroughTheGrid;
var
  Grid: TBoldGridFMX;
  Column: TBoldGridColumnFMX;
begin
  Grid := TBoldGridFMX.Create(nil);
  try
    Column := Grid.AddColumn('aString', 'String');
    Grid.BoldHandle := Handle;
    Display;
    Grid.SortBy(Column, bsdAscending);
    Display;
    FNavigator.BoldHandle := Handle;
    FNavigator.Grid := Grid;
    Assert.IsTrue(FNavigator.Core.Grid = Grid.Core, 'the core inserts through the grid''s core');
    FNavigator.BtnClick(nbInsert);
    Display;
    Assert.AreEqual(4, Grid.RowCount, 'a new row');
    Assert.AreEqual('', (Grid.Element(3) as TClassA).aString, 'last, though an empty name sorts first');
    Assert.IsTrue(Handle.CurrentElement = Grid.Element(3), 'and current');
  finally
    Grid.Free;
  end;
end;

procedure TTestBoldNavigatorFMX.TestAFreedGridLeavesTheNavigator;
var
  Grid: TBoldGridFMX;
begin
  Grid := TBoldGridFMX.Create(nil);
  FNavigator.Grid := Grid;
  Grid.Free;
  Assert.IsTrue(FNavigator.Grid = nil, 'the navigator lets go of a freed grid');
  Assert.IsTrue(FNavigator.Core.Grid = nil, 'and so does its core');
end;

procedure TTestBoldNavigatorFMX.TestAStyledButtonColoursItsGlyph;
var
  Button: TBoldNavigatorButtonFMX;
begin
  FForm := TForm.CreateNew(nil);
  FNavigator.Parent := FForm;
  Button := FNavigator.Buttons[nbNext];
  Button.ApplyStyleLookup;
  Assert.IsTrue(Button.Glyph.Fill.Color = Button.ResultingTextSettings.FontColor,
    'the glyph in the colour of the button''s text');
end;

procedure TTestBoldNavigatorFMX.TestTheNavigatorSurvivesAFormFile;
var
  Stream: TMemoryStream;
  ReadNavigator: TBoldNavigatorFMX;
  i, Buttons: Integer;
begin
  FNavigator.VisibleButtons := [nbFirst, nbLast, nbMoveUp];
  FNavigator.BoldDeleteMode := dmUnlinkAllAndDelete;
  FNavigator.ConfirmDelete := False;
  FNavigator.DeleteQuestion := 'Away with "%1:s"?';
  Stream := TMemoryStream.Create;
  try
    Stream.WriteComponent(FNavigator);
    Stream.Position := 0;
    ReadNavigator := TBoldNavigatorFMX.Create(nil);
    try
      Stream.ReadComponent(ReadNavigator);
      Assert.IsTrue(ReadNavigator.VisibleButtons = [nbFirst, nbLast, nbMoveUp], 'the visible buttons');
      Assert.IsTrue(ReadNavigator.BoldDeleteMode = dmUnlinkAllAndDelete, 'the delete mode');
      Assert.IsFalse(ReadNavigator.ConfirmDelete, 'whether to ask');
      Assert.AreEqual('Away with "%1:s"?', ReadNavigator.DeleteQuestion, 'and the question');
      Assert.AreEqual(sBoldNavigatorUnlinkQuestion, ReadNavigator.UnlinkQuestion, 'the others as they were');
      Buttons := 0;
      for i := 0 to ReadNavigator.ChildrenCount - 1 do
        if ReadNavigator.Children[i] is TBoldNavigatorButtonFMX then
          Inc(Buttons);
      Assert.AreEqual(8, Buttons, 'the buttons are made, not read');
      Assert.IsFalse(ReadNavigator.Buttons[nbNext].Visible, 'and show as the file says');
    finally
      ReadNavigator.Free;
    end;
  finally
    Stream.Free;
  end;
end;

procedure TTestBoldNavigatorFMX.TestAnOnClickHandlerSurvivesAFormFile;
var
  Root, ReadRoot: TNavigatorRoot;
  Navigator, ReadNavigator: TBoldNavigatorFMX;
  Stream: TMemoryStream;
begin
  ReadRoot := nil;
  Stream := TMemoryStream.Create;
  // CreateNew: these classes have no form file of their own to load
  Root := TNavigatorRoot.CreateNew(nil);
  try
    Navigator := TBoldNavigatorFMX.Create(Root);
    Navigator.Name := 'Navigator1';
    Navigator.OnClick := Root.NavigatorClick;
    Stream.WriteComponent(Root);
    Stream.Position := 0;
    ReadRoot := TNavigatorRoot.CreateNew(nil);
    Stream.ReadComponent(ReadRoot);
    ReadNavigator := ReadRoot.FindComponent('Navigator1') as TBoldNavigatorFMX;
    Assert.IsNotNull(ReadNavigator, 'the navigator is read');
    Assert.IsTrue(Assigned(ReadNavigator.OnClick), 'with its OnClick');
    Assert.IsTrue(TMethod(ReadNavigator.OnClick).Data = ReadRoot, 'connected to the form read, not the one written');
    ReadNavigator.OnClick(ReadNavigator, nbNext);
    Assert.AreEqual(1, ReadRoot.FClicks, 'and to its NavigatorClick');
    Assert.AreEqual(0, Root.FClicks, 'not the other form''s');
  finally
    ReadRoot.Free;
    Root.Free;
    Stream.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldNavigatorFMX);

end.
