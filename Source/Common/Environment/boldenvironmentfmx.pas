{ Global compiler directives }
{$include bold.inc}
unit BoldEnvironmentFMX;

{ The Bold environment of a FireMonkey (FMX) application, the twin of
  BoldEnvironmentVCL and BoldEnvironmentLCL (#136). Name it in one uses clause
  of an FMX application: its initialization registers the environment. Then

  - Bold's display queue is drained from FMX's idle handling (TIdleMessage),
    so the program no longer calls TBoldQueueable.DisplayAll from
    Application.OnIdle, which stays the program's own;
  - Bold's timers (TBoldTimer) are FMX's TTimer;
  - AskUser, QueryUser and InformUser show FMX dialogs. They must be called on
    the main thread.

  The queue is drained when the application is idle. FMX's
  Application.ProcessMessages does not idle: code that keeps the user
  interface alive with ProcessMessages during a long operation calls
  TBoldQueueable.DisplayAll itself to bring Bold-aware displays up to date.

  The unit is for Delphi; it is in no package. The design-time packages run
  in the VCL IDE, which has BoldEnvironmentVCL, and a program can register
  only one framework environment. }

interface

implementation

uses
  System.SysUtils,
  System.Classes,
  System.Messaging,
  System.UITypes,
  FMX.Types,
  FMX.Forms,
  FMX.DialogService.Sync,

  BoldDefs,
  BoldQueue,
  BoldEnvironment;

type
  { forward declarations }
  TBoldFMXQueue = class;
  TBoldFMXEnvironmentConfiguration = class;

  { TBoldFMXTimer
    A Bold timer on FMX's TTimer, which the platform's message loop runs. FMX
    on Windows gives an exception from OnTimer to Application.HandleException;
    FMXLinux's timer callback does not catch it, so this timer does, on every
    platform. The timer keeps running. }
  TBoldFMXTimer = class(TBoldTimer)
  private
    fTimer: TTimer;
    procedure TimerTimer(Sender: TObject);
  protected
    procedure Changed; override;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  { TBoldFMXQueue }
  TBoldFMXQueue = class(TBoldQueue)
  private
    fBoldQueueActiveNesting: Integer;
    fIdleSubscription: Integer;
    fSubscribed: Boolean;
    procedure IdleMessage(const Sender: TObject; const M: TMessage);
    procedure Unsubscribe;
  protected
    function GetIsActive: boolean; override;
  public
    destructor Destroy; override;
    procedure ActivateDisplayQueue; override;
    procedure DeActivateDisplayQueue; override;
  end;

  { TBoldFMXEnvironmentConfiguration }
  TBoldFMXEnvironmentConfiguration = class(TBoldEnvironmentConfiguration)
  protected
    function GetName: string; override;
    function GetRootComponent: TComponent; override;
    function GetQueueClass: TBoldQueueClass; override;
  public
    procedure HandleDesigntimeException(Sender: TObject); override;
    function IsFormOrDataModule(Sender: TObject): Boolean; override;
    function AskUser(const Text: string): Boolean; overload; override;
    function QueryUser(const Title, Query: string): TBoldQueryResult; overload; override;
    procedure InformUser(const Text: string); overload; override;
    function CreateTimer: TBoldTimer; override;
    procedure ProcessMessages; override;
    procedure TriggerQueueMechanism; override;
  end;

{ TBoldFMXTimer }

constructor TBoldFMXTimer.Create;
begin
  inherited Create;
  fTimer := TTimer.Create(nil);
  fTimer.Enabled := False;
  fTimer.OnTimer := TimerTimer;
end;

destructor TBoldFMXTimer.Destroy;
begin
  FreeAndNil(fTimer);
  inherited;
end;

procedure TBoldFMXTimer.Changed;
begin
  fTimer.Enabled := False;
  fTimer.Interval := Interval;
  fTimer.Enabled := Enabled;
end;

procedure TBoldFMXTimer.TimerTimer(Sender: TObject);
begin
  try
    DoTimer;
  except
    Application.HandleException(Self);
  end;
end;

{ TBoldFMXEnvironmentConfiguration }

function TBoldFMXEnvironmentConfiguration.CreateTimer: TBoldTimer;
begin
  Result := TBoldFMXTimer.Create;
end;

function TBoldFMXEnvironmentConfiguration.AskUser(const Text: string): Boolean;
begin
  Result := TDialogServiceSync.MessageDialog(Text, TMsgDlgType.mtWarning,
    [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbNo], TMsgDlgBtn.mbYes, 0) = mrYes;
end;

function TBoldFMXEnvironmentConfiguration.QueryUser(const Title, Query: string): TBoldQueryResult;
begin
  // FMX's message dialog has no caption of its own: the title is its first
  // line. FMX on Windows shows Yes to All and No to All only with exactly
  // these five buttons (FMX.Dialogs' mbYesAllNoAllCancel); with any other set
  // it shows one OK button. Cancel, and closing the dialog, count as No
  case TDialogServiceSync.MessageDialog(Title + sLineBreak + sLineBreak + Query, TMsgDlgType.mtConfirmation,
    [TMsgDlgBtn.mbYes, TMsgDlgBtn.mbYesToAll, TMsgDlgBtn.mbNo, TMsgDlgBtn.mbNoToAll, TMsgDlgBtn.mbCancel],
    TMsgDlgBtn.mbYes, 0) of
    mrYes: Result := qrYes;
    mrYesToAll: Result := qrYesAll;
    mrNoToAll: Result := qrNoAll;
  else
    Result := qrNo;
  end;
end;

procedure TBoldFMXEnvironmentConfiguration.InformUser(const Text: string);
begin
  TDialogServiceSync.ShowMessage(Text);
end;

function TBoldFMXEnvironmentConfiguration.GetName: string;
begin
  Result := 'FMX';
end;

function TBoldFMXEnvironmentConfiguration.GetQueueClass: TBoldQueueClass;
begin
  Result := TBoldFMXQueue;
end;

function TBoldFMXEnvironmentConfiguration.GetRootComponent: TComponent;
begin
  Result := Application;
end;

procedure TBoldFMXEnvironmentConfiguration.HandleDesigntimeException(Sender: TObject);
begin
  Application.HandleException(Sender);
end;

function TBoldFMXEnvironmentConfiguration.IsFormOrDataModule(Sender: TObject): Boolean;
begin
  Result := (Sender is TCommonCustomForm) or (Sender is TDataModule);
end;

procedure TBoldFMXEnvironmentConfiguration.ProcessMessages;
begin
  Application.ProcessMessages;
end;

procedure TBoldFMXEnvironmentConfiguration.TriggerQueueMechanism;
begin
  // A queued call wakes the message loop, also from another thread, and the
  // loop idles after it, which drains the display queue. The call itself does
  // nothing and refers to no object, so nothing has to remove it
  TThread.ForceQueue(nil,
    procedure
    begin
    end);
end;

{ TBoldFMXQueue }

procedure TBoldFMXQueue.IdleMessage(const Sender: TObject; const M: TMessage);
var
  PreviousCount: integer;
  AllDisplayed: Boolean;
begin
  if IsActive and not Empty then
  try
    PerformPreDisplayQueue;
    repeat
      PreviousCount := DisplayCount;
      // TBoldQueueDisplayMode has these two values
      if DisplayMode = dmDisplayOne then
        AllDisplayed := not DisplayOne
      else
        AllDisplayed := not DisplayAll;
    until (DisplayCount = 0) or (DisplayCount = PreviousCount); // stop if count did not change in last loop run
    if AllDisplayed then
      PerformPostDisplayQueue
    else
      // TIdleMessage has no Done to ask for another idle: wake the loop instead
      BoldEffectiveEnvironment.TriggerQueueMechanism;
  except
    Application.HandleException(Self);
  end;
end;

procedure TBoldFMXQueue.ActivateDisplayQueue;
begin
  if fBoldQueueActiveNesting > 0 then
    Dec(fBoldQueueActiveNesting);
  if (fBoldQueueActiveNesting = 0) and not fSubscribed then
  begin
    fIdleSubscription := TMessageManager.DefaultManager.SubscribeToMessage(TIdleMessage, IdleMessage);
    fSubscribed := True;
  end;
end;

procedure TBoldFMXQueue.DeActivateDisplayQueue;
begin
  Inc(fBoldQueueActiveNesting);
  Unsubscribe;
end;

destructor TBoldFMXQueue.Destroy;
begin
  Unsubscribe;
  inherited;
end;

function TBoldFMXQueue.GetIsActive: boolean;
begin
  Result := fBoldQueueActiveNesting = 0;
end;

procedure TBoldFMXQueue.Unsubscribe;
begin
  if fSubscribed then
    TMessageManager.DefaultManager.Unsubscribe(TIdleMessage, fIdleSubscription, True);
  fSubscribed := False;
end;

initialization
  BoldRegisterFrameworkEnvironment(TBoldFMXEnvironmentConfiguration);

finalization
  // The queue is subscribed to FMX's idle message: unsubscribe while the FMX
  // units used here are still initialized; BoldEnvironment is finalized later
  if BoldInternalFrameworkConfiguration is TBoldFMXEnvironmentConfiguration then
    TBoldFMXEnvironmentConfiguration(BoldInternalFrameworkConfiguration).FinalizeQueue;

end.
