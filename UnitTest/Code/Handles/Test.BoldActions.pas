unit Test.BoldActions;

{ Tests of TBoldActivateSystemAction (BoldActions, VCL): the moment at which
  OnSystemOpened and OnSystemClosed fire. They use the jehoBCBoldTest system,
  activated in memory. Windows only: BoldActions uses the VCL. }

interface

{$IFDEF MSWINDOWS}
uses
  Classes,
  SysUtils,
  BoldTestFramework,
  BoldSubscription,
  BoldSystem,
  BoldActions,
  jehoBoldTestDataModule;  // For TjehodmBoldTest

type
  [Category('Handles')]
  TTestBoldActivateSystemAction = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FAction: TBoldActivateSystemAction;
    fOpenedCount: Integer;
    fClosedCount: Integer;
    fListAssignedWhenOpened: Boolean;
    fCountWhenOpened: Integer;
    fEvents: string;
    fReopenInOpened: Boolean;
    procedure SystemOpened(Sender: TObject);
    procedure SystemClosed(Sender: TObject);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // A list handle that was read while the system was closed must show the
    // list of the open system inside OnSystemOpened: that is where an
    // application fills an empty database (#135)
    procedure TestOnSystemOpenedSeesTheListHandleOfTheOpenSystem;
    procedure TestOnSystemOpenedCanAddThroughTheListHandle;
    procedure TestEachSwitchFiresItsEventOnce;
    // The events fire when the notification that reports the switch has
    // reached all its subscribers, not in the middle of it
    procedure TestTheEventWaitsForTheNotificationToEnd;
    procedure TestAnActionFreedBeforeTheNotificationEndsGetsNoEvent;
    // A handler of OnSystemOpened that closes the system and opens it again
    // switches twice before the waiting event runs: the handlers still hear
    // Closed between the two Opened
    procedure TestAHandlerThatReopensGetsClosedBetweenTheTwoOpened;
    // The handle tells of its destruction too; a close that was reported is
    // not reported again
    procedure TestDestroyingTheClosedHandleReportsNoSecondClose;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  jehoBCBoldTest;

{ TTestBoldActivateSystemAction }

procedure TTestBoldActivateSystemAction.SetUp;
begin
  FDataModule := TjehodmBoldTest.Create(nil);
  // The handle of the data module opens the system when somebody asks for
  // it; here only the test opens it
  FDataModule.BoldSystemHandle1.AutoActivate := False;
  FDataModule.BoldSystemHandle1.Active := False;
  // Reading the list handle now is what a grid does when its form is shown
  // before the system is opened
  Assert.IsNull(FDataModule.BoldListHandle1.List,
    'precondition: no list while the system is closed');
  // Created after the list handle, as an action list comes after the
  // handles in a form file
  FAction := TBoldActivateSystemAction.Create(nil);
  FAction.BoldSystemHandle := FDataModule.BoldSystemHandle1;
  FAction.OnSystemOpened := SystemOpened;
  FAction.OnSystemClosed := SystemClosed;
  fOpenedCount := 0;
  fClosedCount := 0;
  fListAssignedWhenOpened := False;
  fCountWhenOpened := -1;
  fEvents := '';
  fReopenInOpened := False;
end;

procedure TTestBoldActivateSystemAction.TearDown;
begin
  FreeAndNil(FAction);
  FreeAndNil(FDataModule);
end;

procedure TTestBoldActivateSystemAction.SystemOpened(Sender: TObject);
begin
  Inc(fOpenedCount);
  fEvents := fEvents + 'O';
  fListAssignedWhenOpened := Assigned(FDataModule.BoldListHandle1.List);
  if fListAssignedWhenOpened then
    fCountWhenOpened := FDataModule.BoldListHandle1.List.Count;
  if fReopenInOpened then
  begin
    fReopenInOpened := False;
    FDataModule.BoldSystemHandle1.Active := False;
    FDataModule.BoldSystemHandle1.Active := True;
  end;
end;

procedure TTestBoldActivateSystemAction.SystemClosed(Sender: TObject);
begin
  Inc(fClosedCount);
  fEvents := fEvents + 'C';
end;

procedure TTestBoldActivateSystemAction.TestOnSystemOpenedSeesTheListHandleOfTheOpenSystem;
begin
  FDataModule.BoldSystemHandle1.Active := True;
  Assert.AreEqual(1, fOpenedCount, 'OnSystemOpened fired');
  Assert.IsTrue(fListAssignedWhenOpened,
    'the list handle has its list inside OnSystemOpened');
  Assert.AreEqual(0, fCountWhenOpened, 'and it is the empty list of ClassA');
end;

procedure TTestBoldActivateSystemAction.TestOnSystemOpenedCanAddThroughTheListHandle;
begin
  // What the examples do in OnSystemOpened: look at the list handle and
  // create the first objects when it is empty. The second opening is a new
  // system here (no database), so it is empty again and seen as empty.
  FDataModule.BoldSystemHandle1.Active := True;
  Assert.IsTrue(fListAssignedWhenOpened, 'first opening');
  TClassA.Create(FDataModule.BoldSystemHandle1.System);
  Assert.AreEqual(1, FDataModule.BoldListHandle1.Count,
    'the list handle follows the system after the event');
  FDataModule.BoldSystemHandle1.System.Discard;
  FDataModule.BoldSystemHandle1.Active := False;
  fListAssignedWhenOpened := False;
  FDataModule.BoldSystemHandle1.Active := True;
  Assert.AreEqual(2, fOpenedCount, 'second opening fired');
  Assert.IsTrue(fListAssignedWhenOpened, 'second opening');
  Assert.AreEqual(0, fCountWhenOpened, 'the list of the second system');
end;

procedure TTestBoldActivateSystemAction.TestEachSwitchFiresItsEventOnce;
begin
  FDataModule.BoldSystemHandle1.Active := True;
  Assert.AreEqual(1, fOpenedCount, 'opened once');
  Assert.AreEqual(0, fClosedCount, 'not closed yet');
  FDataModule.BoldSystemHandle1.Active := False;
  Assert.AreEqual(1, fOpenedCount, 'still opened once');
  Assert.AreEqual(1, fClosedCount, 'closed once');
end;

procedure TTestBoldActivateSystemAction.TestTheEventWaitsForTheNotificationToEnd;
begin
  TBoldPublisher.StartNotify;
  try
    FDataModule.BoldSystemHandle1.Active := True;
    Assert.AreEqual(0, fOpenedCount,
      'no event while a notification is still under way');
  finally
    TBoldPublisher.EndNotify;
  end;
  Assert.AreEqual(1, fOpenedCount, 'the event fires when it has ended');
  Assert.IsTrue(fListAssignedWhenOpened, 'with the list handle up to date');
end;

procedure TTestBoldActivateSystemAction.TestAnActionFreedBeforeTheNotificationEndsGetsNoEvent;
begin
  TBoldPublisher.StartNotify;
  try
    FDataModule.BoldSystemHandle1.Active := True;
    FreeAndNil(FAction);
  finally
    TBoldPublisher.EndNotify;
  end;
  Assert.AreEqual(0, fOpenedCount, 'a freed action fires nothing');
end;

procedure TTestBoldActivateSystemAction.TestAHandlerThatReopensGetsClosedBetweenTheTwoOpened;
begin
  fReopenInOpened := True;
  FDataModule.BoldSystemHandle1.Active := True;
  Assert.AreEqual('OCO', fEvents, 'opened, closed, opened');
  Assert.IsTrue(FDataModule.BoldSystemHandle1.Active, 'and the system is open');
end;

procedure TTestBoldActivateSystemAction.TestDestroyingTheClosedHandleReportsNoSecondClose;
begin
  FDataModule.BoldSystemHandle1.Active := True;
  FDataModule.BoldSystemHandle1.Active := False;
  Assert.AreEqual('OC', fEvents, 'precondition: opened and closed');
  // The action is not owned by the data module and outlives the handle
  FreeAndNil(FDataModule);
  Assert.AreEqual('OC', fEvents, 'nothing more when the handle goes');
  Assert.IsNull(FAction.BoldSystemHandle, 'the action let go of the handle');
end;

initialization
  BoldRegisterTest(TTestBoldActivateSystemAction);
{$ENDIF}

end.
