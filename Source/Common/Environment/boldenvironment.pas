
{ Global compiler directives }
{$include bold.inc}
unit BoldEnvironment;

interface

uses
  Classes,
  Generics.Collections,
  BoldDefs,
  BoldQueue;

type
  { forward declarations }
  TBoldEnvironmentConfiguration = class;
  TBoldApplicationSubscriber = class;
  TBoldFreestandingEnvironmentConfiguration = class;
  TBoldFreestandingTimer = class;

  TBoldQueueClass = class of TBoldQueue;
  TBoldEnvironmentConfigurationClass = class of TBoldEnvironmentConfiguration;

  { TBoldTimer
    Runs OnTimer on the main thread every Interval milliseconds while Enabled,
    as a TTimer does (#136). TBoldEnvironmentConfiguration.CreateTimer makes
    one: a GUI environment wraps its framework's own TTimer, the freestanding
    environment fires its timers from ProcessMessages. A timer that should fire
    once sets Enabled := False in its OnTimer. The caller owns the timer and
    frees it; a freed timer does not fire again. Create, change and free timers
    on the main thread. }
  TBoldTimer = class
  private
    fEnabled: Boolean;
    fInterval: Cardinal;
    fOnTimer: TBoldJustNotifyEvent;
    procedure SetEnabled(Value: Boolean);
    procedure SetInterval(Value: Cardinal);
  protected
    // Called when Enabled or Interval has changed: the timer starts again
    procedure Changed; virtual; abstract;
    procedure DoTimer;
  public
    constructor Create;
    // False after creation
    property Enabled: Boolean read fEnabled write SetEnabled;
    // In milliseconds, 1000 after creation; a timer with Interval 0 does not run
    property Interval: Cardinal read fInterval write SetInterval;
    property OnTimer: TBoldJustNotifyEvent read fOnTimer write fOnTimer;
  end;

  { TBoldApplicationSubscriber }
  TBoldApplicationSubscriber = class(TComponent)
  private
    fOnApplicationDestroyed: TBoldJustNotifyEvent;
  public
    procedure BeforeDestruction; override;
    property OnApplicationDestroyed: TBoldJustNotifyEvent read fOnApplicationDestroyed write fOnApplicationDestroyed;
  end;

  { TBoldEnvironmentConfiguration }
  TBoldEnvironmentConfiguration = class
  private
    fQueue: TBoldQueue;
    fApplicationSubscriber: TBoldApplicationSubscriber;
    fQueueFinalized: Boolean;
    procedure _ApplicationDestroyed;

    class function GetRunningInIDE: Boolean;
  protected
    procedure FinalizeQueue;
    function GetQueue: TBoldQueue;
    function GetQueueClass: TBoldQueueClass; virtual;
    procedure SetQueue(NewValue: TBoldQueue);
    function GetName: string; virtual; abstract;
    function GetRootComponent: TComponent; virtual;
    // The exception a function this configuration does not support raises.
    function UnsupportedError(const FunctionName: string): EBold; virtual;
  public
    constructor Create; virtual;
    procedure AfterConstruction; override;
    destructor Destroy; override;
    procedure HandleDesigntimeException(Sender: TObject); virtual;
    procedure UpdateDesigner(Sender: TObject); virtual;
    function IsFormOrDataModule(Sender: TObject): Boolean; virtual;
    function AskUser(const Text: string): Boolean; overload; virtual;
    // Formats Text with Args, as Format does, and passes the result to AskUser
    function AskUser(const Text: string; const Args: array of const): Boolean; overload;
    function QueryUser(const Title, Query: string): TBoldQueryResult; overload; virtual;
    // Formats Query (not Title) with Args, as Format does, and passes both to QueryUser
    function QueryUser(const Title, Query: string; const Args: array of const): TBoldQueryResult; overload;
    procedure InformUser(const Text: string); overload; virtual;
    // Formats Text with Args, as Format does, and passes the result to InformUser
    procedure InformUser(const Text: string; const Args: array of const); overload;
    // A timer of this environment, disabled; the caller frees it
    function CreateTimer: TBoldTimer; virtual;
    procedure ProcessMessages; virtual;
    procedure BringToFront; virtual;
    procedure FocusMainForm; virtual;
    procedure TriggerQueueMechanism; virtual;
    property RootComponent: TComponent read GetRootComponent;
    property Name: string read GetName;
    property RunningInIDE: Boolean read GetRunningInIDE;
    property QueueFinalized: Boolean read fQueueFinalized;
    property Queue: TBoldQueue read GetQueue;
  end;

  { TBoldFreestandingTimer
    A timer of the freestanding environment: it only records when it is due,
    and the environment's ProcessMessages fires it. }
  TBoldFreestandingTimer = class(TBoldTimer)
  private
    fConfiguration: TBoldFreestandingEnvironmentConfiguration;
    fDueAt: Int64;
    function GetRunning: Boolean;
  protected
    procedure Changed; override;
  public
    constructor Create(Configuration: TBoldFreestandingEnvironmentConfiguration);
    destructor Destroy; override;
    property Running: Boolean read GetRunning;
  end;

  { TBoldFreestandingEnvironmentConfiguration
    The environment of a program without a GUI framework environment: a console
    program, a service, or a test program. Nothing fires its timers by itself:
    the program calls ProcessMessages in its loop on the main thread (#136). }
  TBoldFreestandingEnvironmentConfiguration = class(TBoldEnvironmentConfiguration)
  private
    // Not owned: each timer adds and removes itself
    fTimers: TList<TBoldFreestandingTimer>;
    function DueTimer(CallTime: Int64): TBoldFreestandingTimer;
  protected
    function GetName: string; override;
    function GetQueueClass: TBoldQueueClass; override;
    function GetRootComponent: TComponent; override;
    // Names the unit to link: the usual reason for an unsupported call is a GUI
    // application whose framework environment is not linked (#117).
    function UnsupportedError(const FunctionName: string): EBold; override;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure BringToFront; override;
    procedure FocusMainForm; override;
    // Logs instead of raising: informing needs no answer, and a freestanding program
    // (no GUI framework registered) must not fail because it cannot show a message.
    procedure InformUser(const Text: string); overload; override;
    function CreateTimer: TBoldTimer; override;
    { Fires the timers that are due, earliest first, each at most once: a
      timer's next due time is set before its OnTimer runs. So a timer that an
      OnTimer creates, enables or frees does not fire in the same call. An
      exception from OnTimer reaches the caller, and the timer stays scheduled.
      Off the main thread it fires none: the timers belong to the main thread
      (BoldCreateTimer), and OnTimer would reach Bold systems that the calling
      thread does not own. }
    procedure ProcessMessages; override;
  end;

var
  BoldInternalRunningInIDE: Boolean = false;

  BoldInternalFrameworkConfiguration: TBoldEnvironmentConfiguration = nil;
  BoldInternalCustomConfiguration: TBoldEnvironmentConfiguration = nil;
  BoldInternalFreestandingConfiguration: TBoldEnvironmentConfiguration = nil;
  { Reports, once per program, that BoldCreateTimer made no timer on a thread
    other than the main thread. Debug output by default
    (BoldOutputDebugString), which is safe on any thread; a program may report
    it elsewhere. }
  BoldInternalNoTimerReporter: procedure(const Text: string) = nil;
  BoldInternalNoTimerReported: Boolean = False;

  function BoldEffectiveEnvironment: TBoldEnvironmentConfiguration;
  function BoldEnvironmentsFinalized: Boolean;
  function BoldInstalledQueue: TBoldQueue;
  { A timer of the effective environment, as its CreateTimer makes, for the
    caller to free; nil where Bold makes none (#136): on a thread other than
    the main thread, since a timer runs on the main thread, and without an
    environment, before BoldEnvironment is initialized and after it is
    finalized at the end of the program. }
  function BoldCreateTimer: TBoldTimer;
  // Called from the initialization of a GUI framework unit such as BoldEnvironmentVCL
  procedure BoldRegisterFrameworkEnvironment(ConfigurationClass: TBoldEnvironmentConfigurationClass);

implementation

uses
  SysUtils,
  BoldCoreConsts,
  BoldLogHandler,
  BoldPlatform;

const
  cDefaultTimerInterval = 1000;

const
  UnsupportedFunction = '%s: function unsupported in environment configuration %s';

type
  { TBoldFreestandingQueue }
  // Nothing dequeues this queue by itself. Without a GUI framework environment
  // the application calls TBoldQueueable.DisplayAll or PerformPreDisplayQueue.
  TBoldFreestandingQueue = class(TBoldQueue)
  private
    fDeactivationNesting: Integer;
  protected
    function GetIsActive: Boolean; override;
  public
    procedure ActivateDisplayQueue; override;
    procedure DeActivateDisplayQueue; override;
  end;

var
  G_EnvironmentsFinalized: Boolean = false;
  G_BoldEffectiveEnvironment: TBoldEnvironmentConfiguration;

function GetBoldEffectiveEnvironment: TBoldEnvironmentConfiguration;
begin
  if Assigned(BoldInternalCustomConfiguration) then
    Result := BoldInternalCustomConfiguration
  else if Assigned(BoldInternalFrameworkConfiguration) then
    Result := BoldInternalFrameworkConfiguration
  else if Assigned(BoldInternalFreestandingConfiguration) then
    Result := BoldInternalFreestandingConfiguration
  else
    raise EBoldInternal.Create('BoldEffectiveEnvironment, no environment available. Unit BoldEnvironment either not initialized, or already finalized');
end;

function BoldEffectiveEnvironment: TBoldEnvironmentConfiguration;
begin
  if not Assigned(G_BoldEffectiveEnvironment) then
    G_BoldEffectiveEnvironment := GetBoldEffectiveEnvironment;
  result := G_BoldEffectiveEnvironment;
end;

function BoldInstalledQueue: TBoldQueue;
begin
  if BoldEnvironmentsFinalized then
    result := nil
  else
    result := BoldEffectiveEnvironment.Queue;
end;

function BoldEnvironmentsFinalized: Boolean;
begin
  result := G_EnvironmentsFinalized;
end;

function BoldCreateTimer: TBoldTimer;
begin
  Result := nil;
  // Without a configuration BoldEffectiveEnvironment raises
  if not (Assigned(BoldInternalCustomConfiguration) or Assigned(BoldInternalFrameworkConfiguration) or
    Assigned(BoldInternalFreestandingConfiguration)) then
    Exit;
  if not BoldIsMainThread then
  begin
    // Once, as a server may run many threads; two threads at the same moment
    // may both report, which does no harm
    if not BoldInternalNoTimerReported then
    begin
      BoldInternalNoTimerReported := True;
      if Assigned(BoldInternalNoTimerReporter) then
        BoldInternalNoTimerReporter(sNoTimerOffMainThread);
    end;
    Exit;
  end;
  Result := BoldEffectiveEnvironment.CreateTimer;
end;

procedure BoldRegisterFrameworkEnvironment(ConfigurationClass: TBoldEnvironmentConfigurationClass);
begin
  if Assigned(BoldInternalFrameworkConfiguration) then
    raise EBold.CreateFmt(sFrameworkEnvironmentAlreadyRegistered,
      [ConfigurationClass.ClassName, BoldInternalFrameworkConfiguration.ClassName]);
  BoldInternalFrameworkConfiguration := ConfigurationClass.Create;
end;

{ TBoldEnvironmentConfiguration }

constructor TBoldEnvironmentConfiguration.Create;
begin
  inherited Create;
end;

procedure TBoldEnvironmentConfiguration.AfterConstruction;
begin
  inherited;
  G_BoldEffectiveEnvironment := nil;
end;

function TBoldEnvironmentConfiguration.UnsupportedError(const FunctionName: string): EBold;
begin
  Result := EBoldInternal.CreateFmt(UnsupportedFunction, [FunctionName, Name]);
end;

function TBoldEnvironmentConfiguration.AskUser(const Text: string): Boolean;
begin
  raise UnsupportedError('AskUser');
end;

function TBoldEnvironmentConfiguration.AskUser(const Text: string; const Args: array of const): Boolean;
begin
  Result := AskUser(Format(Text, Args));
end;

function TBoldEnvironmentConfiguration.QueryUser(const Title, Query: string): TBoldQueryResult;
begin
  raise UnsupportedError('QueryUser');
end;

function TBoldEnvironmentConfiguration.QueryUser(const Title, Query: string; const Args: array of const): TBoldQueryResult;
begin
  Result := QueryUser(Title, Format(Query, Args));
end;

procedure TBoldEnvironmentConfiguration.InformUser(const Text: string);
begin
  raise UnsupportedError('InformUser');
end;

procedure TBoldEnvironmentConfiguration.InformUser(const Text: string; const Args: array of const);
begin
  InformUser(Format(Text, Args));
end;

procedure TBoldEnvironmentConfiguration.BringToFront;
begin
  raise UnsupportedError('BringToFront');
end;

function TBoldEnvironmentConfiguration.GetRootComponent: TComponent;
begin
  raise UnsupportedError('GetRootComponentVCL');
end;

procedure TBoldEnvironmentConfiguration.HandleDesigntimeException(
  Sender: TObject);
begin
  raise UnsupportedError('HandleDesigntimeException');
end;

function TBoldEnvironmentConfiguration.IsFormOrDataModule(Sender: TObject): Boolean;
begin
  raise UnsupportedError('IsFormOrDataModule');
end;

{ Since #136 Bold's own timers come from here, so a configuration of an
  application's own that derives straight from this class must override it:
  the error says how. }
function TBoldEnvironmentConfiguration.CreateTimer: TBoldTimer;
begin
  raise EBold.CreateFmt(sCreateTimerNotOverridden, [ClassName]);
end;

procedure TBoldEnvironmentConfiguration.ProcessMessages;
begin
  raise UnsupportedError('ProcessMessages')
end;

class function TBoldEnvironmentConfiguration.GetRunningInIDE: Boolean;
begin
  Result := BoldInternalRunningInIDE;
end;

procedure TBoldEnvironmentConfiguration.UpdateDesigner(Sender: TObject);
begin
  raise UnsupportedError('UpdateDesigner');
end;

procedure TBoldEnvironmentConfiguration.FocusMainForm;
begin
  raise UnsupportedError('FocusMainForm');
end;

function TBoldEnvironmentConfiguration.GetQueue: TBoldQueue;
begin
  if not Assigned(fQueue) and not QueueFinalized then
  begin
    fQueue := GetQueueClass.Create;
    fApplicationSubscriber := TBoldApplicationSubscriber.Create(RootComponent);
    fApplicationSubscriber.OnApplicationDestroyed := _ApplicationDestroyed;
  end;
  Result := fQueue;
end;

procedure TBoldEnvironmentConfiguration.FinalizeQueue;
begin
  if Assigned(fQueue) then
  begin
    fQueue.Free;
    fQueue := nil;
    if assigned(fApplicationSubscriber) then
    begin
      if csDestroying in fApplicationSubscriber.ComponentState then
      begin
        fApplicationSubscriber.OnApplicationDestroyed := nil;
        fApplicationSubscriber := nil
      end
      else
        FreeAndNil(fApplicationSubscriber);
    end;
  end;
  fQueueFinalized := true;
end;

destructor TBoldEnvironmentConfiguration.Destroy;
begin
  if not QueueFinalized then
    FinalizeQueue;
  G_BoldEffectiveEnvironment := nil;
  inherited;
end;

procedure TBoldEnvironmentConfiguration.SetQueue(NewValue: TBoldQueue);
begin
  FQueue := NewValue;
end;

function TBoldEnvironmentConfiguration.GetQueueClass: TBoldQueueClass;
begin
  raise UnsupportedError('GetQueueClass');
end;

procedure TBoldEnvironmentConfiguration.TriggerQueueMechanism;
begin
  raise UnsupportedError('TriggerQueueMechanism');
end;

procedure TBoldEnvironmentConfiguration._ApplicationDestroyed;
begin
  fApplicationSubscriber := nil;
  if assigned(fQueue) and not QueueFinalized then
    fQueue.DeActivateDisplayQueue;
end;

{ TBoldTimer }

constructor TBoldTimer.Create;
begin
  inherited Create;
  fInterval := cDefaultTimerInterval;
end;

procedure TBoldTimer.SetEnabled(Value: Boolean);
begin
  if Value <> fEnabled then
  begin
    fEnabled := Value;
    Changed;
  end;
end;

procedure TBoldTimer.SetInterval(Value: Cardinal);
begin
  if Value <> fInterval then
  begin
    fInterval := Value;
    Changed;
  end;
end;

procedure TBoldTimer.DoTimer;
begin
  if Assigned(fOnTimer) then
    fOnTimer;
end;

{ TBoldFreestandingTimer }

constructor TBoldFreestandingTimer.Create(Configuration: TBoldFreestandingEnvironmentConfiguration);
begin
  inherited Create;
  fConfiguration := Configuration;
  fConfiguration.fTimers.Add(Self);
end;

destructor TBoldFreestandingTimer.Destroy;
begin
  // nil when the configuration was freed first
  if Assigned(fConfiguration) then
    fConfiguration.fTimers.Remove(Self);
  inherited;
end;

procedure TBoldFreestandingTimer.Changed;
begin
  fDueAt := BoldTickCount + Interval;
end;

function TBoldFreestandingTimer.GetRunning: Boolean;
begin
  Result := Enabled and (Interval > 0);
end;

{ TBoldFreestandingEnvironmentConfiguration }

constructor TBoldFreestandingEnvironmentConfiguration.Create;
begin
  inherited;
  fTimers := TList<TBoldFreestandingTimer>.Create;
end;

destructor TBoldFreestandingEnvironmentConfiguration.Destroy;
var
  Timer: TBoldFreestandingTimer;
begin
  // A timer can outlive its configuration, for example in an object that unit
  // finalization frees after BoldEnvironment's
  for Timer in fTimers do
    Timer.fConfiguration := nil;
  FreeAndNil(fTimers);
  inherited;
end;

function TBoldFreestandingEnvironmentConfiguration.CreateTimer: TBoldTimer;
begin
  Result := TBoldFreestandingTimer.Create(Self);
end;

function TBoldFreestandingEnvironmentConfiguration.DueTimer(CallTime: Int64): TBoldFreestandingTimer;
var
  Timer: TBoldFreestandingTimer;
begin
  Result := nil;
  for Timer in fTimers do
    if Timer.Running and (Timer.fDueAt <= CallTime) and
      (not Assigned(Result) or (Timer.fDueAt < Result.fDueAt)) then
      Result := Timer;
end;

procedure TBoldFreestandingEnvironmentConfiguration.ProcessMessages;
var
  CallTime: Int64;
  Timer: TBoldFreestandingTimer;
begin
  if not BoldIsMainThread then
    Exit;
  CallTime := BoldTickCount;
  // The list is searched again after each OnTimer, which may have created or
  // freed timers. A fired timer is due Interval (at least 1 ms) after now, so
  // later than CallTime: it cannot be found again in this call.
  Timer := DueTimer(CallTime);
  while Assigned(Timer) do
  begin
    Timer.fDueAt := BoldTickCount + Timer.Interval;
    Timer.DoTimer;
    Timer := DueTimer(CallTime);
  end;
end;

procedure TBoldFreestandingEnvironmentConfiguration.BringToFront;
begin

end;

procedure TBoldFreestandingEnvironmentConfiguration.FocusMainForm;
begin

end;

procedure TBoldFreestandingEnvironmentConfiguration.InformUser(const Text: string);
begin
  BoldLog.Log(Text, ltWarning);
end;

function TBoldFreestandingEnvironmentConfiguration.GetName: string;
begin
  Result := 'Freestanding';
end;

function TBoldFreestandingEnvironmentConfiguration.GetQueueClass: TBoldQueueClass;
begin
  Result := TBoldFreestandingQueue;
end;

function TBoldFreestandingEnvironmentConfiguration.GetRootComponent: TComponent;
begin
  Result := nil;
end;

function TBoldFreestandingEnvironmentConfiguration.UnsupportedError(const FunctionName: string): EBold;
begin
  Result := EBoldInternal.CreateFmt(sNoFrameworkEnvironment, [FunctionName]);
end;

{ TBoldFreestandingQueue }

procedure TBoldFreestandingQueue.ActivateDisplayQueue;
begin
  if fDeactivationNesting > 0 then
    Dec(fDeactivationNesting);
end;

procedure TBoldFreestandingQueue.DeActivateDisplayQueue;
begin
  Inc(fDeactivationNesting);
end;

function TBoldFreestandingQueue.GetIsActive: Boolean;
begin
  Result := fDeactivationNesting = 0;
end;

{ TBoldApplicationSubscriber }


procedure TBoldApplicationSubscriber.BeforeDestruction;
begin
  inherited;
  if Assigned(OnApplicationDestroyed) then
  begin
    OnApplicationDestroyed;
  end;
end;

initialization
  BoldInternalFreestandingConfiguration :=  TBoldFreestandingEnvironmentConfiguration.Create;
  BoldInternalNoTimerReporter := BoldOutputDebugString;

finalization
  FreeAndNil(BoldInternalFrameworkConfiguration);
  FreeAndNil(BoldInternalCustomConfiguration);
  FreeAndNil(BoldInternalFreestandingConfiguration);
  G_BoldEffectiveEnvironment := nil;
  G_EnvironmentsFinalized := true;

end.
