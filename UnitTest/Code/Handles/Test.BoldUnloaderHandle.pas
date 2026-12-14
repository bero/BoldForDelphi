unit Test.BoldUnloaderHandle;

{ TBoldUnloaderHandle drives its TBoldUnloader with a periodic tick, a timer
  of Bold's environment (#136). The tests pump
  BoldEffectiveEnvironment.ProcessMessages, as a program without a message
  loop does: it runs the VCL's TTimer in the Delphi test program on Windows
  and the freestanding environment's timers in the others. The unloader asks
  OnMayStart on every tick while it is active, so the tests count those
  requests and refuse each one, which keeps the unloader from scanning. }

interface

uses
  BoldTestFramework,
  BoldUnloaderHandle,
  jehoBoldTestDataModule;

type
  {$IFNDEF FPC}
  [Category('Handles')]
  {$ENDIF}
  TTestBoldUnloaderHandle = class(TBoldTestCase)
  private
    fDataModule: TjehodmBoldTest;
    fHandle: TBoldUnloaderHandle;
    fStartRequests: Integer;
    procedure RefuseStart(var aStart: Boolean);
    procedure CreateHandle(Active: Boolean);
    function PumpUntilStartRequests(Count: Integer): Boolean;
    procedure PumpFor(Milliseconds: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTickIntervalDefaultAndChange;
    procedure TestTicksRepeatedly;
    procedure TestInactiveHandleDoesNotTick;
    procedure TestDeactivatedSystemStopsTicking;
    procedure TestDestroyCancelsTick;
    procedure TestStartsWithoutAnEnvironment;
  end;

implementation

uses
  SysUtils,
  BoldEnvironment,
  Test.BoldEnvironment;

const
  cTestTickMs = 20;
  cTimeoutMs = 2000;
  cQuietMs = 200;

procedure TTestBoldUnloaderHandle.SetUp;
begin
  fStartRequests := 0;
  fDataModule := TjehodmBoldTest.Create(nil);
  fDataModule.BoldSystemHandle1.Active := True;
end;

procedure TTestBoldUnloaderHandle.TearDown;
begin
  FreeAndNil(fHandle);
  FreeAndNil(fDataModule);
end;

procedure TTestBoldUnloaderHandle.RefuseStart(var aStart: Boolean);
begin
  Inc(fStartRequests);
  aStart := False;
end;

procedure TTestBoldUnloaderHandle.CreateHandle(Active: Boolean);
begin
  fHandle := TBoldUnloaderHandle.Create(nil);
  fHandle.Active := Active;
  fHandle.TickInterval := cTestTickMs;
  fHandle.OnMayStart := RefuseStart;
  fHandle.StaticSystemHandle := fDataModule.BoldSystemHandle1;
  // Activating the unloader runs one Tick at once (TBoldUnloader.SetActive),
  // so an active handle has asked OnMayStart once before its timer fired.
  // The tests count only the ticks that come from the timer.
  fStartRequests := 0;
end;

function TTestBoldUnloaderHandle.PumpUntilStartRequests(Count: Integer): Boolean;
var
  StartTicks: Int64;
begin
  StartTicks := BoldTestTickCount;
  while (fStartRequests < Count) and ((BoldTestTickCount - StartTicks) < cTimeoutMs) do
  begin
    BoldEffectiveEnvironment.ProcessMessages;
    Sleep(5);
  end;
  Result := fStartRequests >= Count;
end;

procedure TTestBoldUnloaderHandle.PumpFor(Milliseconds: Integer);
var
  StartTicks: Int64;
begin
  StartTicks := BoldTestTickCount;
  while (BoldTestTickCount - StartTicks) < Milliseconds do
  begin
    BoldEffectiveEnvironment.ProcessMessages;
    Sleep(5);
  end;
end;

procedure TTestBoldUnloaderHandle.TestTickIntervalDefaultAndChange;
begin
  fHandle := TBoldUnloaderHandle.Create(nil);
  Assert.AreEqual(cTickInterval, fHandle.TickInterval, 'default TickInterval');
  fHandle.TickInterval := 1234;
  Assert.AreEqual(1234, fHandle.TickInterval, 'TickInterval after a change');
end;

procedure TTestBoldUnloaderHandle.TestTicksRepeatedly;
begin
  CreateHandle(True);
  // The second tick shows that the timer is periodic
  Assert.IsTrue(PumpUntilStartRequests(2),
    Format('An active handle on an active system must tick repeatedly (%d OnMayStart requests in 2 s)', [fStartRequests]));
end;

procedure TTestBoldUnloaderHandle.TestInactiveHandleDoesNotTick;
begin
  CreateHandle(False);
  PumpFor(cQuietMs);
  Assert.AreEqual(0, fStartRequests, 'An inactive handle must not tick');
end;

procedure TTestBoldUnloaderHandle.TestDeactivatedSystemStopsTicking;
begin
  CreateHandle(True);
  Assert.IsTrue(PumpUntilStartRequests(1), 'The handle never ticked');
  fDataModule.BoldSystemHandle1.Active := False;
  fStartRequests := 0;
  PumpFor(cQuietMs);
  Assert.AreEqual(0, fStartRequests, 'The handle must not tick after its system was deactivated');
end;

procedure TTestBoldUnloaderHandle.TestDestroyCancelsTick;
var
  RequestsBefore: Integer;
begin
  CreateHandle(True);
  Assert.IsTrue(PumpUntilStartRequests(1), 'The handle never ticked');
  // Its timer runs; Destroy frees it
  FreeAndNil(fHandle);
  RequestsBefore := fStartRequests;
  PumpFor(cQuietMs);
  Assert.AreEqual(RequestsBefore, fStartRequests, 'No tick may arrive after Destroy');
end;

// At the end of the program, once BoldEnvironment is finalized, there is no
// environment to make a timer: a handle whose unloader starts then makes none
// and does not tick (#136 review)
procedure TTestBoldUnloaderHandle.TestStartsWithoutAnEnvironment;
var
  Saved: TBoldTestSavedEnvironments;
begin
  Saved := BoldTestRemoveEnvironments;
  try
    CreateHandle(True);
  finally
    BoldTestRestoreEnvironments(Saved);
  end;
  PumpFor(cQuietMs);
  Assert.AreEqual(0, fStartRequests, 'no timer, so no tick');
end;

initialization
  BoldRegisterTest(TTestBoldUnloaderHandle);

end.
