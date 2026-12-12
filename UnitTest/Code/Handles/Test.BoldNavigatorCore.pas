unit Test.BoldNavigatorCore;

{ Tests for TBoldNavigatorCore, the framework-neutral part of the Bold
  navigators (#146): which buttons can be clicked, what a click does, the
  delete modes and their questions, and an insert through a grid, without a
  form. The model is TestModel1: ClassA.allInstances is the system's list,
  ClassA.child a role, HitList.Song an ordered role through the link class
  hitListsong, and HitList.hitListsong its link role. Bold's display queue
  is run as an application's idle loop would run it. The Free Pascal runner
  has these fixtures too. }

interface

uses
  Classes,
  BoldTestFramework,
  BoldHandles,
  BoldSystemHandle,
  BoldListHandle,
  BoldGridCore,
  BoldNavigatorCore,
  TestModel1;

type
  {$IFNDEF FPC}
  [Category('Handles')]
  {$ENDIF}
  TTestBoldNavigatorCore = class(TBoldTestCase)
  private
    FTypeInfoHandle: TBoldSystemTypeInfoHandle;
    FSystemHandle: TBoldSystemHandle;
    // The handles, freed in reverse order
    FHandles: TList;
    FAll: TBoldListHandle;
    FCore: TBoldNavigatorCore;
    FGrid: TBoldGridCore;
    FGridColumn: TBoldGridCoreColumn;
    FChanged: Integer;
    FAsked: Integer;
    FQuestion: string;
    FAnswer: Boolean;
    function ListHandle(ARoot: TBoldElementHandle; const AExpression: string): TBoldListHandle;
    function NewClassA(const AName: string): TClassA;
    function NewHitListWithSongs(var ASongs: array of TSong): THitList;
    // A deleted object that was never saved is freed: the tests count instead
    function CountOf(const AClassName: string): Integer;
    procedure SortedGrid;
    procedure Display;
    procedure CountChanged(Sender: TObject);
    procedure Answer(Sender: TBoldNavigatorCore; const AQuestion: string; var AConfirmed: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestNoHandleNothingCanBeClicked;
    procedure TestMovingThroughTheList;
    procedure TestInsertAddsAnObjectAndMakesItCurrent;
    procedure TestNoInsertWithoutAMutableList;
    // With a grid on the same handle, a new row stays last when the grid sorts
    procedure TestInsertThroughASortingGrid;
    procedure TestDefaultDeletesFromAllInstances;
    procedure TestDefaultUnlinksFromARole;
    procedure TestDefaultUnlinksFromARoleThroughALinkClass;
    procedure TestDefaultDeletesTheLinkObjectOfALinkRole;
    procedure TestDeleteModeDeleteDeletesFromARole;
    procedure TestUnlinkAllAndDelete;
    procedure TestRemoveFromAListWithoutARoleAsksToRemove;
    procedure TestADeclinedDeleteChangesNothing;
    procedure TestNoQuestionWithoutConfirmDelete;
    // Only an object that can be deleted, when it is to be deleted
    procedure TestDeleteOnlyWhatCanBeDeleted;
    // A grid that sorts the handle gives it a copy of the list, which belongs
    // to neither the system nor a role
    procedure TestTheModeIsDecidedBeforeTheGridsSort;
    procedure TestMoveUpAndDownKeepTheElementCurrent;
    procedure TestChangedWhenTheHandleMoves;
    procedure TestAFreedHandleLeavesTheNavigator;
    procedure TestEveryButtonHasAHint;
  end;

implementation

uses
  {$IFNDEF FPC}
  Types, // TList.Remove is inlined from it (H2443 without)
  {$ENDIF}
  SysUtils,
  BoldElements,
  BoldSystem,
  BoldQueue,
  dmModel1;

{ TTestBoldNavigatorCore }

procedure TTestBoldNavigatorCore.SetUp;
begin
  inherited;
  Ensuredm_Model;
  FTypeInfoHandle := TBoldSystemTypeInfoHandle.Create(nil);
  FTypeInfoHandle.BoldModel := dm_Model1.BoldModel1;
  FSystemHandle := TBoldSystemHandle.Create(nil);
  FSystemHandle.SystemTypeInfoHandle := FTypeInfoHandle;
  FSystemHandle.Active := True;
  FHandles := TList.Create;
  FAll := ListHandle(FSystemHandle, 'ClassA.allInstances');
  // Read before the objects are made, so that the list has them in the order
  // they are made
  Assert.AreEqual(0, FAll.Count, 'no ClassA before the test makes its own');
  // DUnitX runs every test on one fixture object, so the fields start again here
  FChanged := 0;
  FAsked := 0;
  FQuestion := '';
  FAnswer := True;
  FGrid := nil;
  FGridColumn := nil;
  FCore := TBoldNavigatorCore.Create(nil);
  FCore.OnChanged := CountChanged;
  FCore.OnConfirm := Answer;
end;

procedure TTestBoldNavigatorCore.TearDown;
var
  i: Integer;
begin
  FreeAndNil(FCore);
  FreeAndNil(FGridColumn);
  FreeAndNil(FGrid);
  for i := FHandles.Count - 1 downto 0 do
    TObject(FHandles[i]).Free;
  FreeAndNil(FHandles);
  if FSystemHandle.Active then
  begin
    FSystemHandle.System.Discard;
    FSystemHandle.Active := False;
  end;
  FreeAndNil(FSystemHandle);
  FreeAndNil(FTypeInfoHandle);
  // A freed follower leaves an empty place in the display queue; displaying
  // clears them, so that the next test starts with an empty queue
  TBoldQueueable.DisplayAll;
  inherited;
end;

function TTestBoldNavigatorCore.ListHandle(ARoot: TBoldElementHandle; const AExpression: string): TBoldListHandle;
begin
  Result := TBoldListHandle.Create(nil);
  FHandles.Add(Result);
  Result.RootHandle := ARoot;
  Result.Expression := AExpression;
end;

function TTestBoldNavigatorCore.NewClassA(const AName: string): TClassA;
begin
  Result := TClassA.Create(FSystemHandle.System);
  Result.aString := AName;
end;

function TTestBoldNavigatorCore.NewHitListWithSongs(var ASongs: array of TSong): THitList;
var
  i: Integer;
begin
  Result := THitList.Create(FSystemHandle.System);
  Result.Name := 'hits';
  for i := 0 to High(ASongs) do
  begin
    ASongs[i] := TSong.Create(FSystemHandle.System);
    ASongs[i].Title := 'song' + IntToStr(i + 1);
    Result.Song.Add(ASongs[i]);
  end;
end;

function TTestBoldNavigatorCore.CountOf(const AClassName: string): Integer;
begin
  Result := FSystemHandle.System.ClassByExpressionName[AClassName].Count;
end;

{ A grid on FAll that sorts by aString, ascending }
procedure TTestBoldNavigatorCore.SortedGrid;
begin
  FGrid := TBoldGridCore.Create(nil);
  FGridColumn := FGrid.NewColumn;
  FGridColumn.BoldProperties.Expression := 'aString';
  FGrid.BoldHandle := FAll;
  Display;
  FGrid.SortBy(FGridColumn, bsdAscending);
  Display;
end;

{ What the idle loop of an application does }
procedure TTestBoldNavigatorCore.Display;
begin
  TBoldQueueable.DisplayAll;
end;

procedure TTestBoldNavigatorCore.CountChanged(Sender: TObject);
begin
  Inc(FChanged);
end;

procedure TTestBoldNavigatorCore.Answer(Sender: TBoldNavigatorCore; const AQuestion: string; var AConfirmed: Boolean);
begin
  Inc(FAsked);
  FQuestion := AQuestion;
  AConfirmed := FAnswer;
end;

procedure TTestBoldNavigatorCore.TestNoHandleNothingCanBeClicked;
var
  Button: TBoldNavigatorButton;
begin
  for Button := Low(TBoldNavigatorButton) to High(TBoldNavigatorButton) do
  begin
    Assert.IsFalse(FCore.CanClick(Button), Format('button %d without a handle', [Ord(Button)]));
    Assert.IsFalse(FCore.Click(Button), Format('and a click does nothing (%d)', [Ord(Button)]));
  end;
  Assert.AreEqual('', FCore.DeleteQuestionText, 'no element, no question');
end;

procedure TTestBoldNavigatorCore.TestMovingThroughTheList;
begin
  NewClassA('one');
  NewClassA('two');
  NewClassA('three');
  FCore.BoldHandle := FAll;
  FAll.CurrentIndex := 0;
  Assert.IsFalse(FCore.CanClick(nbFirst), 'at the first: no First');
  Assert.IsFalse(FCore.CanClick(nbPrior), 'nor Prior');
  Assert.IsTrue(FCore.CanClick(nbNext), 'but Next');
  Assert.IsTrue(FCore.CanClick(nbLast), 'and Last');
  Assert.IsTrue(FCore.Click(nbNext), 'Next');
  Assert.AreEqual(1, FAll.CurrentIndex, 'moves to the second');
  Assert.IsTrue(FCore.CanClick(nbFirst) and FCore.CanClick(nbPrior), 'in the middle: First and Prior');
  Assert.IsTrue(FCore.Click(nbLast), 'Last');
  Assert.AreEqual(2, FAll.CurrentIndex, 'moves to the last');
  Assert.IsFalse(FCore.CanClick(nbNext) or FCore.CanClick(nbLast), 'at the last: no Next, no Last');
  Assert.IsFalse(FCore.Click(nbNext), 'a click on Next does nothing');
  Assert.AreEqual(2, FAll.CurrentIndex, 'still the last');
  Assert.IsTrue(FCore.Click(nbPrior), 'Prior');
  Assert.AreEqual(1, FAll.CurrentIndex, 'moves back one');
  Assert.IsTrue(FCore.Click(nbFirst), 'First');
  Assert.AreEqual(0, FAll.CurrentIndex, 'moves to the first');
end;

procedure TTestBoldNavigatorCore.TestInsertAddsAnObjectAndMakesItCurrent;
begin
  NewClassA('one');
  NewClassA('two');
  FCore.BoldHandle := FAll;
  FAll.CurrentIndex := 0;
  Assert.IsTrue(FCore.CanClick(nbInsert), 'allInstances can take a new object');
  Assert.IsTrue(FCore.Click(nbInsert), 'Insert');
  Assert.AreEqual(3, FAll.Count, 'adds an object');
  Assert.IsTrue(FAll.CurrentElement is TClassA, 'a ClassA');
  Assert.AreEqual('', TClassA(FAll.CurrentElement).aString, 'the new one is the current one');
end;

procedure TTestBoldNavigatorCore.TestNoInsertWithoutAMutableList;
begin
  NewClassA('one');
  FAll.Expression := 'ClassA.allInstances->select(aString <> '''')';
  FCore.BoldHandle := FAll;
  Assert.AreEqual(1, FAll.Count, 'the selection has one');
  Assert.IsFalse(FCore.CanClick(nbInsert), 'a selection is no list to add to');
  Assert.IsFalse(FCore.Click(nbInsert), 'Insert does nothing');
  Assert.AreEqual(1, FAll.Count, 'still one');
end;

procedure TTestBoldNavigatorCore.TestInsertThroughASortingGrid;
var
  Added: TBoldElement;
begin
  NewClassA('one');
  NewClassA('two');
  SortedGrid;
  FCore.BoldHandle := FAll;
  FCore.Grid := FGrid;
  Assert.IsTrue(FCore.CanClick(nbInsert), 'the grid can append');
  Assert.IsTrue(FCore.Click(nbInsert), 'Insert');
  Display;
  Assert.AreEqual(3, FGrid.RowCount, 'a new row');
  Added := FGrid.Element(2);
  Assert.AreEqual('', TClassA(Added).aString, 'last, though an empty name sorts first');
  Assert.IsTrue(FAll.CurrentElement = Added, 'and current');
  FCore.Grid := nil;
end;

procedure TTestBoldNavigatorCore.TestDefaultDeletesFromAllInstances;
var
  Question: string;
begin
  Question := Format('Delete "%s"?', [NewClassA('one').AsString]);
  NewClassA('two');
  FCore.BoldHandle := FAll;
  FAll.CurrentIndex := 0;
  Assert.IsTrue(FCore.EffectiveDeleteMode = dmDelete, 'the system''s list: delete');
  Assert.IsTrue(FCore.CanClick(nbDelete), 'Delete can be clicked');
  Assert.IsTrue(FCore.Click(nbDelete), 'Delete');
  Assert.AreEqual(1, FAsked, 'asks first');
  Assert.AreEqual(Question, FQuestion, 'whether to delete it');
  Assert.AreEqual(1, CountOf('ClassA'), 'the object is deleted');
  Assert.AreEqual('two', TClassA(FAll.List[0]).aString, 'the other one is left');
end;

procedure TTestBoldNavigatorCore.TestDefaultUnlinksFromARole;
var
  Parent, Child1, Child2: TClassA;
  Children: TBoldListHandle;
begin
  Parent := NewClassA('parent');
  Child1 := NewClassA('child1');
  Child2 := NewClassA('child2');
  Parent.child.Add(Child1);
  Parent.child.Add(Child2);
  Children := ListHandle(FAll, 'child');
  FAll.CurrentElement := Parent;
  FCore.BoldHandle := Children;
  Children.CurrentElement := Child1;
  Assert.IsTrue(FCore.EffectiveDeleteMode = dmRemoveFromList, 'a role''s list: remove');
  Assert.IsTrue(FCore.Click(nbDelete), 'Delete');
  Assert.AreEqual(Format('Unlink "%s" from "child"?', [Child1.AsString]), FQuestion, 'whether to unlink it');
  Assert.IsFalse(Child1.BoldObjectIsDeleted, 'the object stays');
  Assert.IsTrue(Child1.parent = nil, 'unlinked');
  Assert.AreEqual(1, Parent.child.Count, 'the other child stays');
end;

procedure TTestBoldNavigatorCore.TestDefaultUnlinksFromARoleThroughALinkClass;
var
  Songs: array[0..1] of TSong;
  Hits: THitList;
  HandleOfSongs: TBoldListHandle;
begin
  Hits := NewHitListWithSongs(Songs);
  FAll.Expression := 'HitList.allInstances';
  HandleOfSongs := ListHandle(FAll, 'Song');
  FAll.CurrentElement := Hits;
  FCore.BoldHandle := HandleOfSongs;
  HandleOfSongs.CurrentElement := Songs[0];
  Assert.IsTrue(FCore.EffectiveDeleteMode = dmRemoveFromList, 'a role through a link class: remove');
  Assert.IsTrue(FCore.Click(nbDelete), 'Delete');
  Assert.AreEqual(Format('Unlink "%s" from "song"?', [Songs[0].AsString]), FQuestion,
    'whether to unlink it, with the role''s expression name');
  Assert.IsFalse(Songs[0].BoldObjectIsDeleted, 'the song stays');
  Assert.AreEqual(1, Hits.Song.Count, 'unlinked');
  Assert.AreEqual(1, Hits.hitListsong.Count, 'its link object is gone');
end;

procedure TTestBoldNavigatorCore.TestDefaultDeletesTheLinkObjectOfALinkRole;
var
  Songs: array[0..1] of TSong;
  Hits: THitList;
  Links: TBoldListHandle;
begin
  Hits := NewHitListWithSongs(Songs);
  FAll.Expression := 'HitList.allInstances';
  Links := ListHandle(FAll, 'hitListsong');
  FAll.CurrentElement := Hits;
  FCore.BoldHandle := Links;
  Links.CurrentIndex := 0;
  Assert.IsTrue(FCore.EffectiveDeleteMode = dmDelete, 'a link role''s list: delete');
  Assert.IsTrue(FCore.Click(nbDelete), 'Delete');
  Assert.AreEqual(1, CountOf('hitListsong'), 'the link object is deleted');
  Assert.AreEqual(1, Hits.Song.Count, 'its song is no longer on the list');
  Assert.IsFalse(Songs[0].BoldObjectIsDeleted or Songs[1].BoldObjectIsDeleted, 'the songs stay');
end;

procedure TTestBoldNavigatorCore.TestDeleteModeDeleteDeletesFromARole;
var
  Parent, Child: TClassA;
  Children: TBoldListHandle;
  Question: string;
begin
  Parent := NewClassA('parent');
  Child := NewClassA('child');
  Parent.child.Add(Child);
  Children := ListHandle(FAll, 'child');
  FAll.CurrentElement := Parent;
  FCore.BoldHandle := Children;
  FCore.BoldDeleteMode := dmDelete;
  Children.CurrentElement := Child;
  Question := Format('Delete "%s"?', [Child.AsString]);
  Assert.IsTrue(FCore.Click(nbDelete), 'Delete');
  Assert.AreEqual(Question, FQuestion, 'whether to delete it');
  Assert.AreEqual(1, CountOf('ClassA'), 'deleted, not only unlinked');
  Assert.AreEqual(0, Parent.child.Count, 'and gone from the role');
end;

procedure TTestBoldNavigatorCore.TestUnlinkAllAndDelete;
var
  Parent, Child1, Child2: TClassA;
  Question: string;
begin
  Parent := NewClassA('parent');
  Child1 := NewClassA('child1');
  Child2 := NewClassA('child2');
  Parent.child.Add(Child1);
  Parent.child.Add(Child2);
  FCore.BoldHandle := FAll;
  FCore.BoldDeleteMode := dmUnlinkAllAndDelete;
  FAll.CurrentElement := Parent;
  Question := Format('Delete "%s"?', [Parent.AsString]);
  Assert.IsTrue(FCore.EffectiveDeleteMode = dmUnlinkAllAndDelete, 'as chosen');
  Assert.IsTrue(FCore.Click(nbDelete), 'Delete');
  Assert.AreEqual(Question, FQuestion, 'whether to delete it');
  Assert.AreEqual(2, CountOf('ClassA'), 'the parent is deleted, its children stay');
  Assert.IsTrue((Child1.parent = nil) and (Child2.parent = nil), 'unlinked');
end;

procedure TTestBoldNavigatorCore.TestRemoveFromAListWithoutARoleAsksToRemove;
var
  One: TClassA;
begin
  One := NewClassA('one');
  FCore.BoldHandle := FAll;
  FCore.BoldDeleteMode := dmRemoveFromList;
  FAll.CurrentElement := One;
  FAnswer := False;
  Assert.IsFalse(FCore.Click(nbDelete), 'declined');
  Assert.AreEqual(Format('Remove "%s" from the list?', [One.AsString]), FQuestion,
    'the system''s list has no role: the question is to remove it');
end;

procedure TTestBoldNavigatorCore.TestADeclinedDeleteChangesNothing;
var
  One: TClassA;
begin
  One := NewClassA('one');
  FCore.BoldHandle := FAll;
  FAll.CurrentElement := One;
  FAnswer := False;
  Assert.IsFalse(FCore.Click(nbDelete), 'declined');
  Assert.AreEqual(1, FAsked, 'asked');
  Assert.IsFalse(One.BoldObjectIsDeleted, 'nothing deleted');
  Assert.AreEqual(1, FAll.Count, 'still there');
end;

procedure TTestBoldNavigatorCore.TestNoQuestionWithoutConfirmDelete;
var
  One: TClassA;
begin
  One := NewClassA('one');
  FCore.BoldHandle := FAll;
  FCore.ConfirmDelete := False;
  FAll.CurrentElement := One;
  Assert.IsTrue(FCore.Click(nbDelete), 'Delete');
  Assert.AreEqual(0, FAsked, 'nothing asked');
  Assert.AreEqual(0, CountOf('ClassA'), 'deleted');
end;

procedure TTestBoldNavigatorCore.TestDeleteOnlyWhatCanBeDeleted;
var
  One: TClassA;
begin
  One := NewClassA('one');
  FCore.BoldHandle := FAll;
  FAll.CurrentElement := One;
  One.IsReadOnly := True;
  Assert.IsFalse(One.CanDelete, 'a read-only object cannot be deleted');
  Assert.IsFalse(FCore.CanClick(nbDelete), 'so Delete cannot be clicked');
  Assert.IsFalse(FCore.Click(nbDelete), 'and a click does nothing');
  Assert.AreEqual(0, FAsked, 'nothing asked');
  FCore.BoldDeleteMode := dmUnlinkAllAndDelete;
  Assert.IsTrue(FCore.CanClick(nbDelete),
    'unlinking first can make it deletable, so that mode does not ask beforehand, as in the VCL navigator');
  One.IsReadOnly := False;
end;

procedure TTestBoldNavigatorCore.TestTheModeIsDecidedBeforeTheGridsSort;
var
  Two: TClassA;
begin
  NewClassA('one');
  Two := NewClassA('two');
  SortedGrid;
  FCore.BoldHandle := FAll;
  FAll.CurrentElement := Two;
  Assert.IsTrue(FCore.EffectiveDeleteMode = dmDelete, 'still the system''s list');
  Assert.IsTrue(FCore.Click(nbDelete), 'Delete');
  Assert.AreEqual(1, CountOf('ClassA'), 'deleted');
  Display;
  Assert.AreEqual(1, FGrid.RowCount, 'one row left');
end;

procedure TTestBoldNavigatorCore.TestMoveUpAndDownKeepTheElementCurrent;
var
  Songs: array[0..2] of TSong;
  Hits: THitList;
  HandleOfSongs: TBoldListHandle;
begin
  Hits := NewHitListWithSongs(Songs);
  FAll.Expression := 'HitList.allInstances';
  HandleOfSongs := ListHandle(FAll, 'Song');
  FAll.CurrentElement := Hits;
  FCore.BoldHandle := HandleOfSongs;
  HandleOfSongs.CurrentElement := Songs[0];
  Assert.IsFalse(FCore.CanClick(nbMoveUp), 'the first cannot move up');
  Assert.IsTrue(FCore.CanClick(nbMoveDown), 'but down');
  Assert.IsTrue(FCore.Click(nbMoveDown), 'Move down');
  Assert.IsTrue(Hits.Song[1] = Songs[0], 'it is second');
  Assert.IsTrue(HandleOfSongs.CurrentElement = Songs[0], 'and still current');
  Assert.IsTrue(FCore.Click(nbMoveDown), 'Move down again');
  Assert.IsTrue(Hits.Song[2] = Songs[0], 'it is last');
  Assert.IsFalse(FCore.CanClick(nbMoveDown), 'the last cannot move down');
  Assert.IsTrue(FCore.Click(nbMoveUp), 'Move up');
  Assert.IsTrue(Hits.Song[1] = Songs[0], 'second again');
  Assert.IsTrue(HandleOfSongs.CurrentElement = Songs[0], 'and current');
end;

procedure TTestBoldNavigatorCore.TestChangedWhenTheHandleMoves;
begin
  NewClassA('one');
  NewClassA('two');
  FCore.BoldHandle := FAll;
  Display;
  FChanged := 0;
  FAll.CurrentIndex := 1;
  Display;
  Assert.IsTrue(FChanged > 0, 'the GUI is told to ask again');
  FChanged := 0;
  NewClassA('three');
  Display;
  Assert.IsTrue(FChanged > 0, 'also when the list changes');
end;

procedure TTestBoldNavigatorCore.TestAFreedHandleLeavesTheNavigator;
begin
  NewClassA('one');
  FCore.BoldHandle := FAll;
  Display;
  FHandles.Remove(FAll);
  FreeAndNil(FAll);
  Display;
  Assert.IsTrue(FCore.BoldHandle = nil, 'the navigator lets go of a freed handle');
  Assert.IsFalse(FCore.CanClick(nbInsert), 'and nothing can be clicked');
end;

procedure TTestBoldNavigatorCore.TestEveryButtonHasAHint;
var
  Button: TBoldNavigatorButton;
begin
  for Button := Low(TBoldNavigatorButton) to High(TBoldNavigatorButton) do
    Assert.AreNotEqual('', TBoldNavigatorCore.ButtonHint(Button), Format('a hint for button %d', [Ord(Button)]));
end;

initialization
  BoldRegisterTest(TTestBoldNavigatorCore);

end.
