unit Test.BoldEnvironment;

interface

uses
  BoldTestFramework,
  BoldDefs,
  BoldEnvironment;

type
  TTestBoldEnvironment = class(TBoldTestCase)
  private
    // The timer tests (#136): a freestanding configuration of their own, so
    // they are exact under every test program
    fConfiguration: TBoldFreestandingEnvironmentConfiguration;
    fTimerA: TBoldTimer;
    fTimerB: TBoldTimer;
    fTimerC: TBoldTimer;
    fLog: string;
    fFiredOnMainThread: Boolean;
    procedure RegisterFreestandingFramework;
    function StartTimer(Interval: Cardinal; Event: TBoldJustNotifyEvent): TBoldTimer;
    procedure ProcessFreestanding;
    procedure TimerA;
    procedure TimerB;
    procedure TimerC;
    procedure TimerAFreesB;
    procedure TimerACreatesC;
    procedure TimerADisablesItself;
    procedure TimerARaises;
    procedure TimerOnMainThread;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestFreestandingConfigurationHasQueue;
    procedure TestFreestandingQueueActivationNests;
    procedure TestVCLEnvironmentIsEffectiveInVCLApplication;
    procedure TestSecondFrameworkRegistrationRaises;
    procedure TestFreestandingAskUserNamesEnvironmentUnit;
    procedure TestFreestandingQueryUserNamesEnvironmentUnit;
    procedure TestCreateTimerNotOverriddenSaysWhatToDo;
    procedure TestInformUserFormatsArguments;
    procedure TestAskUserFormatsArguments;
    procedure TestQueryUserFormatsArguments;
    procedure TestTimerStartsDisabled;
    procedure TestFreestandingTimerWaitsUntilDue;
    procedure TestFreestandingTimerFiresOncePerCall;
    procedure TestFreestandingTimerIsPeriodic;
    procedure TestFreestandingTimerWithIntervalZeroDoesNotRun;
    procedure TestFreestandingTimerNewIntervalStartsAgain;
    procedure TestFreestandingTimersFireEarliestFirst;
    procedure TestFreestandingTimerDisabledInOnTimerFiresOnce;
    procedure TestFreestandingTimerFreedByEarlierOnTimerDoesNotFire;
    procedure TestFreestandingTimerCreatedInOnTimerWaitsForNextCall;
    procedure TestFreestandingTimerExceptionReachesCallerAndTimerGoesOn;
    procedure TestFreestandingTimerOutlivesItsConfiguration;
    procedure TestEffectiveEnvironmentTimerFiresOnMainThread;
    procedure TestNoEnvironmentAfterTheyAreRemoved;
    procedure TestNoTimerOffTheMainThreadIsReportedOnce;
    procedure TestFreestandingTimerDoesNotFireOffTheMainThread;
  end;

  // Bold's environment configurations, as BoldTestRemoveEnvironments kept them
  TBoldTestSavedEnvironments = record
    Framework: TBoldEnvironmentConfiguration;
    Custom: TBoldEnvironmentConfiguration;
    Freestanding: TBoldEnvironmentConfiguration;
  end;

{ Takes Bold's environment configurations away, as the finalization of
  BoldEnvironment does at the end of the program: BoldEffectiveEnvironment
  raises until BoldTestRestoreEnvironments gives them back. For the tests of
  what Bold does at the end of the program; restore in a finally. }
function BoldTestRemoveEnvironments: TBoldTestSavedEnvironments;
procedure BoldTestRestoreEnvironments(const Saved: TBoldTestSavedEnvironments);

implementation

uses
  Classes,
  SysUtils,
  BoldCoreConsts,
  BoldQueue;

type
  // Records what it would show the user instead of showing or logging it
  TUserDialogRecorder = class(TBoldFreestandingEnvironmentConfiguration)
  public
    LastTitle: string;
    LastText: string;
    function AskUser(const Text: string): Boolean; overload; override;
    function QueryUser(const Title, Query: string): TBoldQueryResult; overload; override;
    procedure InformUser(const Text: string); overload; override;
  end;

function TUserDialogRecorder.AskUser(const Text: string): Boolean;
begin
  LastText := Text;
  Result := True;
end;

function TUserDialogRecorder.QueryUser(const Title, Query: string): TBoldQueryResult;
begin
  LastTitle := Title;
  LastText := Query;
  Result := qrYesAll;
end;

procedure TUserDialogRecorder.InformUser(const Text: string);
begin
  LastText := Text;
end;

type
  // A configuration of an application's own, derived straight from the base
  // class, that does not override CreateTimer
  TConfigurationWithoutTimer = class(TBoldEnvironmentConfiguration)
  protected
    function GetName: string; override;
  end;

function TConfigurationWithoutTimer.GetName: string;
begin
  Result := 'WithoutTimer';
end;

const
  // The Delphi test application on Windows links Bold VCL units, which
  // register the VCL environment. The FPC test runner and Delphi on other
  // platforms link no GUI framework environment.
  {$IF defined(FPC) or not defined(MSWINDOWS)}
  cExpectedEnvironment = 'Freestanding';
  {$ELSE}
  cExpectedEnvironment = 'VCL';
  {$IFEND}

// BoldEffectiveEnvironment keeps the configuration it found. Making a
// configuration clears it, so that the next call looks again
procedure ForgetEffectiveEnvironment;
begin
  TBoldFreestandingEnvironmentConfiguration.Create.Free;
end;

function BoldTestRemoveEnvironments: TBoldTestSavedEnvironments;
begin
  Result.Framework := BoldInternalFrameworkConfiguration;
  Result.Custom := BoldInternalCustomConfiguration;
  Result.Freestanding := BoldInternalFreestandingConfiguration;
  BoldInternalFrameworkConfiguration := nil;
  BoldInternalCustomConfiguration := nil;
  BoldInternalFreestandingConfiguration := nil;
  ForgetEffectiveEnvironment;
end;

procedure BoldTestRestoreEnvironments(const Saved: TBoldTestSavedEnvironments);
begin
  BoldInternalFrameworkConfiguration := Saved.Framework;
  BoldInternalCustomConfiguration := Saved.Custom;
  BoldInternalFreestandingConfiguration := Saved.Freestanding;
  ForgetEffectiveEnvironment;
end;

type
  // Asks BoldCreateTimer for a timer on a thread of its own
  TCreateTimerThread = class(TThread)
  protected
    procedure Execute; override;
  public
    GotTimer: Boolean;
    constructor Create;
  end;

  // Calls ProcessMessages of a freestanding configuration on a thread of its own
  TProcessMessagesThread = class(TThread)
  private
    fConfiguration: TBoldFreestandingEnvironmentConfiguration;
  protected
    procedure Execute; override;
  public
    constructor Create(Configuration: TBoldFreestandingEnvironmentConfiguration);
  end;

var
  // What BoldCreateTimer reported while the test recorded it
  gNoTimerReports: string;

procedure RecordNoTimer(const Text: string);
begin
  gNoTimerReports := gNoTimerReports + Text + '|';
end;

constructor TCreateTimerThread.Create;
begin
  inherited Create(True);
end;

procedure TCreateTimerThread.Execute;
var
  Timer: TBoldTimer;
begin
  Timer := BoldCreateTimer;
  GotTimer := Assigned(Timer);
  Timer.Free;
end;

constructor TProcessMessagesThread.Create(Configuration: TBoldFreestandingEnvironmentConfiguration);
begin
  inherited Create(True);
  fConfiguration := Configuration;
end;

procedure TProcessMessagesThread.Execute;
begin
  fConfiguration.ProcessMessages;
end;

function CreateTimerOnAThread: Boolean;
var
  Thread: TCreateTimerThread;
begin
  Thread := TCreateTimerThread.Create;
  try
    Thread.Start;
    Thread.WaitFor;
    Result := Thread.GotTimer;
  finally
    Thread.Free;
  end;
end;

const
  // Long enough for any timer of the tests with a short interval to be due
  cDueWaitMs = 40;
  cEffectiveTimerTimeoutMs = 2000;

procedure TTestBoldEnvironment.SetUp;
begin
  // DUnitX runs every test on the same fixture object
  fLog := '';
  fFiredOnMainThread := False;
  fConfiguration := TBoldFreestandingEnvironmentConfiguration.Create;
end;

procedure TTestBoldEnvironment.TearDown;
begin
  FreeAndNil(fTimerA);
  FreeAndNil(fTimerB);
  FreeAndNil(fTimerC);
  FreeAndNil(fConfiguration);
end;

procedure TTestBoldEnvironment.RegisterFreestandingFramework;
begin
  BoldRegisterFrameworkEnvironment(TBoldFreestandingEnvironmentConfiguration);
end;

function TTestBoldEnvironment.StartTimer(Interval: Cardinal; Event: TBoldJustNotifyEvent): TBoldTimer;
begin
  Result := fConfiguration.CreateTimer;
  Result.OnTimer := Event;
  Result.Interval := Interval;
  Result.Enabled := True;
end;

procedure TTestBoldEnvironment.ProcessFreestanding;
begin
  fConfiguration.ProcessMessages;
end;

procedure TTestBoldEnvironment.TimerA;
begin
  fLog := fLog + 'A';
end;

procedure TTestBoldEnvironment.TimerB;
begin
  fLog := fLog + 'B';
end;

procedure TTestBoldEnvironment.TimerC;
begin
  fLog := fLog + 'C';
end;

procedure TTestBoldEnvironment.TimerAFreesB;
begin
  fLog := fLog + 'A';
  FreeAndNil(fTimerB);
end;

procedure TTestBoldEnvironment.TimerACreatesC;
begin
  fLog := fLog + 'A';
  if not Assigned(fTimerC) then
    fTimerC := StartTimer(1, TimerC);
end;

procedure TTestBoldEnvironment.TimerADisablesItself;
begin
  fLog := fLog + 'A';
  fTimerA.Enabled := False;
end;

procedure TTestBoldEnvironment.TimerARaises;
begin
  fLog := fLog + 'A';
  raise EBold.Create('Raised in OnTimer');
end;

procedure TTestBoldEnvironment.TimerOnMainThread;
begin
  fLog := fLog + 'M';
  fFiredOnMainThread := TThread.CurrentThread.ThreadID = MainThreadID;
end;

procedure TTestBoldEnvironment.TestTimerStartsDisabled;
begin
  fTimerA := fConfiguration.CreateTimer;
  Assert.IsFalse(fTimerA.Enabled, 'A new timer is disabled');
  Assert.AreEqual(Cardinal(1000), fTimerA.Interval, 'Interval of a new timer, as with TTimer');
  fTimerA.OnTimer := TimerA;
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('', fLog, 'A disabled timer does not fire');
end;

procedure TTestBoldEnvironment.TestFreestandingTimerWaitsUntilDue;
begin
  fTimerA := StartTimer(60 * 1000, TimerA);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('', fLog, 'Not due for a minute');
end;

// A timer that was due many times over since the last call fires once
procedure TTestBoldEnvironment.TestFreestandingTimerFiresOncePerCall;
begin
  fTimerA := StartTimer(1, TimerA);
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('A', fLog);
end;

procedure TTestBoldEnvironment.TestFreestandingTimerIsPeriodic;
begin
  fTimerA := StartTimer(1, TimerA);
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('AA', fLog, 'Fires again in a later call while enabled');
end;

procedure TTestBoldEnvironment.TestFreestandingTimerWithIntervalZeroDoesNotRun;
begin
  fTimerA := StartTimer(0, TimerA);
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('', fLog, 'Interval 0 does not run, as with TTimer');
end;

// Setting Interval starts the timer again from now, as with TTimer
procedure TTestBoldEnvironment.TestFreestandingTimerNewIntervalStartsAgain;
begin
  fTimerA := StartTimer(60 * 1000, TimerA);
  fTimerA.Interval := 1;
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('A', fLog);
end;

procedure TTestBoldEnvironment.TestFreestandingTimersFireEarliestFirst;
begin
  fTimerA := StartTimer(20, TimerA);
  fTimerB := StartTimer(1, TimerB);
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('BA', fLog, 'B was due first');
end;

// The one-shot pattern of Bold's users: OnTimer disables the timer
procedure TTestBoldEnvironment.TestFreestandingTimerDisabledInOnTimerFiresOnce;
begin
  fTimerA := StartTimer(1, TimerADisablesItself);
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('A', fLog);
end;

// A and B are due in the same call and A's OnTimer frees B, as a model change
// frees a Bold system whose evaluator has a timer. B must not fire: with
// BoldClock, Bold's former timer, the alarm of a freed object could still
// run (#136).
procedure TTestBoldEnvironment.TestFreestandingTimerFreedByEarlierOnTimerDoesNotFire;
begin
  fTimerA := StartTimer(1, TimerAFreesB);
  fTimerB := StartTimer(5, TimerB);
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('A', fLog, 'B was freed by A');
  Assert.IsNull(fTimerB);
end;

procedure TTestBoldEnvironment.TestFreestandingTimerCreatedInOnTimerWaitsForNextCall;
begin
  fTimerA := StartTimer(1, TimerACreatesC);
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('A', fLog, 'C was created in this call and is not due in it');
  fTimerA.Enabled := False;
  Sleep(cDueWaitMs);
  fConfiguration.ProcessMessages;
  Assert.AreEqual('AC', fLog, 'C fires in the next call');
end;

procedure TTestBoldEnvironment.TestFreestandingTimerExceptionReachesCallerAndTimerGoesOn;
begin
  fTimerA := StartTimer(1, TimerARaises);
  Sleep(cDueWaitMs);
  Assert.WillRaise(ProcessFreestanding, EBold, 'The exception reaches the caller of ProcessMessages');
  Sleep(cDueWaitMs);
  Assert.WillRaise(ProcessFreestanding, EBold, 'The timer is still scheduled');
  Assert.AreEqual('AA', fLog);
end;

procedure TTestBoldEnvironment.TestFreestandingTimerOutlivesItsConfiguration;
begin
  fTimerA := StartTimer(1, TimerA);
  FreeAndNil(fConfiguration);
  // Must not touch the freed configuration
  FreeAndNil(fTimerA);
  Assert.IsNull(fTimerA);
end;

// The timer of the environment the test program has: VCL in the Delphi test
// program on Windows, freestanding in the others. ProcessMessages runs it.
procedure TTestBoldEnvironment.TestEffectiveEnvironmentTimerFiresOnMainThread;
var
  StartTicks: Int64;
begin
  fTimerA := BoldEffectiveEnvironment.CreateTimer;
  fTimerA.OnTimer := TimerOnMainThread;
  fTimerA.Interval := 10;
  fTimerA.Enabled := True;
  StartTicks := BoldTestTickCount;
  while (fLog = '') and (BoldTestTickCount - StartTicks < cEffectiveTimerTimeoutMs) do
  begin
    BoldEffectiveEnvironment.ProcessMessages;
    Sleep(5);
  end;
  fTimerA.Enabled := False;
  Assert.AreEqual('M', Copy(fLog, 1, 1), BoldEffectiveEnvironment.Name + ' timer fires from ProcessMessages');
  Assert.IsTrue(fFiredOnMainThread, 'On the main thread');
end;

procedure TTestBoldEnvironment.TestFreestandingConfigurationHasQueue;
var
  Configuration: TBoldEnvironmentConfiguration;
begin
  // An application without a GUI framework environment falls back to the
  // freestanding configuration, so it must provide a queue of its own
  Configuration := TBoldFreestandingEnvironmentConfiguration.Create;
  try
    Assert.IsNotNull(Configuration.Queue);
    Assert.IsTrue(Configuration.Queue.IsActive);
  finally
    Configuration.Free;
  end;
end;

procedure TTestBoldEnvironment.TestFreestandingQueueActivationNests;
var
  Configuration: TBoldEnvironmentConfiguration;
  Queue: TBoldQueue;
begin
  Configuration := TBoldFreestandingEnvironmentConfiguration.Create;
  try
    Queue := Configuration.Queue;
    // An unmatched activation must not let a later deactivation be skipped
    Queue.ActivateDisplayQueue;
    Queue.DeActivateDisplayQueue;
    Assert.IsFalse(Queue.IsActive, 'Deactivated after an unmatched activation');
    Queue.DeActivateDisplayQueue;
    Queue.ActivateDisplayQueue;
    Assert.IsFalse(Queue.IsActive, 'One deactivation still open');
    Queue.ActivateDisplayQueue;
    Assert.IsTrue(Queue.IsActive, 'All deactivations matched');
  finally
    Configuration.Free;
  end;
end;

// The state the tests of the end of the program start from: without the
// configurations BoldEffectiveEnvironment raises, as after BoldEnvironment's
// finalization, and with them back it finds the same one again
procedure TTestBoldEnvironment.TestNoEnvironmentAfterTheyAreRemoved;
var
  Saved: TBoldTestSavedEnvironments;
  NoEnvironment: Boolean;
begin
  Saved := BoldTestRemoveEnvironments;
  try
    try
      NoEnvironment := BoldEffectiveEnvironment = nil;
    except
      on EBoldInternal do
        NoEnvironment := True;
    end;
  finally
    BoldTestRestoreEnvironments(Saved);
  end;
  Assert.IsTrue(NoEnvironment, 'no environment without the configurations');
  Assert.AreEqual(cExpectedEnvironment, BoldEffectiveEnvironment.Name, 'the same environment again');
end;

// A timer runs on the main thread, so Bold makes none on another thread
// (#136 review). It says so once, through a reporter that is safe on any
// thread: debug output, unless the program reports it elsewhere
procedure TTestBoldEnvironment.TestNoTimerOffTheMainThreadIsReportedOnce;
var
  SavedReporter: procedure(const Text: string);
  SavedReported: Boolean;
  FirstGotTimer, SecondGotTimer: Boolean;
begin
  SavedReporter := BoldInternalNoTimerReporter;
  SavedReported := BoldInternalNoTimerReported;
  gNoTimerReports := '';
  BoldInternalNoTimerReporter := RecordNoTimer;
  BoldInternalNoTimerReported := False;
  try
    FirstGotTimer := CreateTimerOnAThread;
    SecondGotTimer := CreateTimerOnAThread;
  finally
    BoldInternalNoTimerReporter := SavedReporter;
    BoldInternalNoTimerReported := SavedReported;
  end;
  Assert.IsFalse(FirstGotTimer, 'no timer off the main thread');
  Assert.IsFalse(SecondGotTimer, 'no timer the second time either');
  Assert.AreEqual(sNoTimerOffMainThread + '|', gNoTimerReports, 'reported once');
end;

// The timers belong to the main thread: ProcessMessages called on another
// thread, as from the loop of a service thread, fires none (#136 review)
procedure TTestBoldEnvironment.TestFreestandingTimerDoesNotFireOffTheMainThread;
var
  Thread: TProcessMessagesThread;
begin
  fTimerA := StartTimer(1, TimerA);
  Sleep(cDueWaitMs);
  Thread := TProcessMessagesThread.Create(fConfiguration);
  try
    Thread.Start;
    Thread.WaitFor;
  finally
    Thread.Free;
  end;
  Assert.AreEqual('', fLog, 'not fired on another thread');
  fConfiguration.ProcessMessages;
  Assert.AreEqual('A', fLog, 'fired on the main thread');
end;

procedure TTestBoldEnvironment.TestVCLEnvironmentIsEffectiveInVCLApplication;
begin
  // The test application links Bold VCL units, so the VCL environment must be
  // registered even when BoldEnvironment itself does not import it
  Assert.AreEqual(cExpectedEnvironment, BoldEffectiveEnvironment.Name);
end;

procedure TTestBoldEnvironment.TestSecondFrameworkRegistrationRaises;
begin
  // BoldEnvironmentVCL has already registered itself in the Delphi test
  // application on Windows. The FPC runner and Delphi on other platforms have
  // no framework environment, so they register a freestanding one first (same
  // name and behaviour as the fallback).
  if not Assigned(BoldInternalFrameworkConfiguration) then
    RegisterFreestandingFramework;
  Assert.WillRaise(RegisterFreestandingFramework, EBold);
  Assert.AreEqual(cExpectedEnvironment, BoldEffectiveEnvironment.Name);
end;

// The Bold core links no GUI framework (#117). Without a framework environment
// nothing can ask the user, so the error must name the unit that registers one.
procedure TTestBoldEnvironment.TestFreestandingAskUserNamesEnvironmentUnit;
var
  Configuration: TBoldEnvironmentConfiguration;
  ErrorText: string;
begin
  Configuration := TBoldFreestandingEnvironmentConfiguration.Create;
  try
    ErrorText := '';
    try
      Configuration.AskUser('Continue?');
    except
      on E: EBold do
        ErrorText := E.Message;
    end;
    Assert.IsTrue(Pos('BoldEnvironmentVCL', ErrorText) > 0, 'AskUser error: ' + ErrorText);
  finally
    Configuration.Free;
  end;
end;

{ Since #136 the OCL evaluator, the unloader handle and TBoldDataSet make
  their timers through the environment, so a configuration that derives
  straight from the base class and has no CreateTimer fails at the first OCL
  evaluation. The error must name the class and say what to do. }
procedure TTestBoldEnvironment.TestCreateTimerNotOverriddenSaysWhatToDo;
var
  Configuration: TBoldEnvironmentConfiguration;
  ErrorText: string;
begin
  Configuration := TConfigurationWithoutTimer.Create;
  try
    ErrorText := '';
    try
      Configuration.CreateTimer.Free;
    except
      on E: EBold do
        ErrorText := E.Message;
    end;
    Assert.IsTrue(Pos('TConfigurationWithoutTimer', ErrorText) > 0, 'names the class: ' + ErrorText);
    Assert.IsTrue(Pos('override CreateTimer', ErrorText) > 0, 'says to override CreateTimer: ' + ErrorText);
    Assert.IsTrue(Pos('TBoldFreestandingEnvironmentConfiguration', ErrorText) > 0,
      'names the configuration to derive from instead: ' + ErrorText);
  finally
    Configuration.Free;
  end;
end;

procedure TTestBoldEnvironment.TestFreestandingQueryUserNamesEnvironmentUnit;
var
  Configuration: TBoldEnvironmentConfiguration;
  ErrorText: string;
begin
  Configuration := TBoldFreestandingEnvironmentConfiguration.Create;
  try
    ErrorText := '';
    try
      Configuration.QueryUser('Delete table', 'Delete table X?');
    except
      on E: EBold do
        ErrorText := E.Message;
    end;
    Assert.IsTrue(Pos('BoldEnvironmentVCL', ErrorText) > 0, 'QueryUser error: ' + ErrorText);
  finally
    Configuration.Free;
  end;
end;

// The overload with format arguments formats the text and passes it to the
// environment's own InformUser, also through a descendant that overrides it.
procedure TTestBoldEnvironment.TestInformUserFormatsArguments;
var
  Recorder: TUserDialogRecorder;
  Configuration: TBoldEnvironmentConfiguration;
begin
  Recorder := TUserDialogRecorder.Create;
  try
    Configuration := Recorder;
    Configuration.InformUser('%s.%s has moved (%d)', ['TFoo', 'Bar', 2]);
    Assert.AreEqual('TFoo.Bar has moved (2)', Recorder.LastText, 'Through the base class');
    Recorder.InformUser('Old value was "%s"', ['x']);
    Assert.AreEqual('Old value was "x"', Recorder.LastText, 'Through the descendant');
  finally
    Recorder.Free;
  end;
end;

// The overload with format arguments formats the question, passes it to the
// environment's own AskUser and returns its answer.
procedure TTestBoldEnvironment.TestAskUserFormatsArguments;
var
  Recorder: TUserDialogRecorder;
  Configuration: TBoldEnvironmentConfiguration;
begin
  Recorder := TUserDialogRecorder.Create;
  try
    Configuration := Recorder;
    Assert.IsTrue(Configuration.AskUser('Delete %d rows of %s?', [3, 'TFoo']), 'Answer through the base class');
    Assert.AreEqual('Delete 3 rows of TFoo?', Recorder.LastText, 'Through the base class');
    Assert.IsTrue(Recorder.AskUser('Drop table %s?', ['Bar']), 'Answer through the descendant');
    Assert.AreEqual('Drop table Bar?', Recorder.LastText, 'Through the descendant');
  finally
    Recorder.Free;
  end;
end;

// The overload with format arguments formats the query, not the title, passes
// both to the environment's own QueryUser and returns its answer.
procedure TTestBoldEnvironment.TestQueryUserFormatsArguments;
var
  Recorder: TUserDialogRecorder;
  Configuration: TBoldEnvironmentConfiguration;
begin
  Recorder := TUserDialogRecorder.Create;
  try
    Configuration := Recorder;
    Assert.IsTrue(Configuration.QueryUser('Delete 100%', 'Delete table %s?', ['Foo']) = qrYesAll, 'Answer through the base class');
    Assert.AreEqual('Delete 100%', Recorder.LastTitle, 'Title through the base class, not formatted');
    Assert.AreEqual('Delete table Foo?', Recorder.LastText, 'Query through the base class');
    Assert.IsTrue(Recorder.QueryUser('Missing ID', 'No ID for %s (%d)', ['TBar', 7]) = qrYesAll, 'Answer through the descendant');
    Assert.AreEqual('Missing ID', Recorder.LastTitle, 'Title through the descendant');
    Assert.AreEqual('No ID for TBar (7)', Recorder.LastText, 'Query through the descendant');
  finally
    Recorder.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldEnvironment);

end.
