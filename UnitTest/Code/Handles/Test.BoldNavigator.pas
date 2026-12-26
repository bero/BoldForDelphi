unit Test.BoldNavigator;

{ Tests for the VCL TBoldNavigator (#162): its buttons are enabled by the
  place of the list handle's current element, and a click on a button moves
  the handle, inserts an object or deletes the current one. The navigator
  sits on a form that is created and never shown; Bold's display queue is run
  with TBoldQueueable.DisplayAll. The SQLite-backed BoldTestDM, BoldTestModel.

  A click is BtnClick, which the click handler of every button calls. The
  delete button is tested with ConfirmDelete off: with it on, the navigator
  asks in a dialog.

  Not covered: the confirmation dialog, the move buttons (the list of all
  instances of a class has no order to change), the delete modes other than
  the default, and as for every headless test of a control painting, focus
  and the keyboard and mouse handling of Windows.

  Windows only: TBoldNavigator is a VCL control. On other platforms the unit
  is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldListHandle,
  BoldNavigatorDefs,
  BoldNavigator;

type
  [Category('Handles')]
  TTestBoldNavigator = class(TBoldTestCase)
  private
    FListHandle: TBoldListHandle;
    FForm: TForm;
    FNavigator: TBoldNavigator;
    function IsEnabled(AButton: TBoldNavigateBtn): Boolean;
    procedure Click(AButton: TBoldNavigateBtn);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAtTheFirstElementOnlyTheWayForwardIsEnabled;
    procedure TestAtTheLastElementOnlyTheWayBackIsEnabled;
    procedure TestNextPriorFirstAndLastMoveTheHandle;
    procedure TestInsertMakesAnObjectAndGoesToIt;
    procedure TestDeleteDeletesTheCurrentObject;
    procedure TestWithAnEmptyListOnlyInsertIsEnabled;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  BoldSystem,
  BoldQueue,
  dmBoldTest,
  BoldTestModel;

const
  cNames: array[0..2] of string = ('alpha', 'beta', 'gamma');

type
  // Reaches the protected Buttons
  TBoldNavigatorAccess = class(TBoldNavigator);

{ TTestBoldNavigator }

procedure TTestBoldNavigator.SetUp;
var
  i: Integer;
  Obj: TSomeClass;
begin
  inherited;
  EnsureBoldTestDM;
  FListHandle := TBoldListHandle.Create(nil);
  FListHandle.RootHandle := BoldTestDM.BoldSystemHandle1;
  FListHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FListHandle.Expression := 'SomeClass.allInstances';
  // Read before the objects are made, so that the list has them in the order
  // of cNames (see TTestBoldGridCore.SetUp)
  Assert.AreEqual(0, FListHandle.List.Count, 'no SomeClass before the test makes its own');
  for i := 0 to High(cNames) do
  begin
    Obj := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
    Obj.aString := cNames[i];
  end;

  FForm := TForm.CreateNew(nil);
  FNavigator := TBoldNavigator.Create(FForm);
  FNavigator.Parent := FForm;
  FNavigator.ConfirmDelete := False;
  FNavigator.BoldHandle := FListHandle;
end;

procedure TTestBoldNavigator.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FListHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

function TTestBoldNavigator.IsEnabled(AButton: TBoldNavigateBtn): Boolean;
begin
  Result := TBoldNavigatorAccess(FNavigator).Buttons[AButton].Enabled;
end;

{ What the click handler of a button does; the buttons follow with the
  display queue }
procedure TTestBoldNavigator.Click(AButton: TBoldNavigateBtn);
begin
  FNavigator.BtnClick(AButton);
  TBoldQueueable.DisplayAll;
end;

procedure TTestBoldNavigator.TestAtTheFirstElementOnlyTheWayForwardIsEnabled;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(0, FListHandle.CurrentIndex, 'the handle starts at its first element');
  Assert.IsFalse(IsEnabled(nbFirst), 'first');
  Assert.IsFalse(IsEnabled(nbPrior), 'prior');
  Assert.IsTrue(IsEnabled(nbNext), 'next');
  Assert.IsTrue(IsEnabled(nbLast), 'last');
  Assert.IsTrue(IsEnabled(nbInsert), 'insert');
  Assert.IsTrue(IsEnabled(nbDelete), 'delete');
end;

procedure TTestBoldNavigator.TestAtTheLastElementOnlyTheWayBackIsEnabled;
begin
  TBoldQueueable.DisplayAll;
  FListHandle.CurrentIndex := 2;
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(IsEnabled(nbFirst), 'first');
  Assert.IsTrue(IsEnabled(nbPrior), 'prior');
  Assert.IsFalse(IsEnabled(nbNext), 'next');
  Assert.IsFalse(IsEnabled(nbLast), 'last');
end;

procedure TTestBoldNavigator.TestNextPriorFirstAndLastMoveTheHandle;
begin
  TBoldQueueable.DisplayAll;
  Click(nbNext);
  Assert.AreEqual(1, FListHandle.CurrentIndex, 'next');
  Assert.IsTrue(IsEnabled(nbPrior), 'in the middle both ways are open');
  Assert.IsTrue(IsEnabled(nbNext), 'in the middle both ways are open');
  Click(nbLast);
  Assert.AreEqual(2, FListHandle.CurrentIndex, 'last');
  Click(nbPrior);
  Assert.AreEqual(1, FListHandle.CurrentIndex, 'prior');
  Click(nbFirst);
  Assert.AreEqual(0, FListHandle.CurrentIndex, 'first');
end;

procedure TTestBoldNavigator.TestInsertMakesAnObjectAndGoesToIt;
var
  Added: TBoldObject;
  i: Integer;
begin
  TBoldQueueable.DisplayAll;
  Click(nbInsert);
  Assert.AreEqual(4, FListHandle.Count, 'an object more');
  Added := FListHandle.CurrentBoldObject;
  Assert.IsTrue(Added is TSomeClass, 'the current object is a SomeClass');
  Assert.AreEqual('', TSomeClass(Added).aString, 'and a new one');
  for i := 0 to High(cNames) do
    Assert.AreEqual(cNames[i], (FListHandle.List[i] as TSomeClass).aString, 'the others are where they were');
end;

procedure TTestBoldNavigator.TestDeleteDeletesTheCurrentObject;
var
  i: Integer;
begin
  TBoldQueueable.DisplayAll;
  Click(nbNext);
  Click(nbDelete);
  Assert.AreEqual(2, FListHandle.Count, 'an object less');
  for i := 0 to FListHandle.Count - 1 do
    Assert.AreNotEqual('beta', (FListHandle.List[i] as TSomeClass).aString, 'beta, the current one, is gone');
end;

procedure TTestBoldNavigator.TestWithAnEmptyListOnlyInsertIsEnabled;
begin
  TBoldQueueable.DisplayAll;
  Click(nbDelete);
  Click(nbDelete);
  Click(nbDelete);
  Assert.AreEqual(0, FListHandle.Count);
  Assert.IsFalse(IsEnabled(nbFirst), 'first');
  Assert.IsFalse(IsEnabled(nbPrior), 'prior');
  Assert.IsFalse(IsEnabled(nbNext), 'next');
  Assert.IsFalse(IsEnabled(nbLast), 'last');
  Assert.IsFalse(IsEnabled(nbDelete), 'delete');
  Assert.IsTrue(IsEnabled(nbInsert), 'insert');
end;

initialization
  BoldRegisterTest(TTestBoldNavigator);

{$ENDIF}

end.
