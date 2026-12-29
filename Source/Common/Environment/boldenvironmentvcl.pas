
{ Global compiler directives }
{$include bold.inc}
unit BoldEnvironmentVCL;

interface

uses
  Classes;

{ True when Root holds one of Bold's VCL controls, or a descendant of one. Their
  units link this unit, so the IDE need not add it to the uses clause of such a
  form (BoldHandleReg). }
function BoldVCLControlLinksEnvironment(Root: TComponent): Boolean;

implementation

uses
  SysUtils,
  UITypes,
  Windows,
  Messages,
  AppEvnts,
  Controls,
  Dialogs,
  ExtCtrls,
  Forms,

  BoldCoreConsts,
  BoldDefs,
  BoldQueue,
  BoldQueryUserDlg,
  BoldEnvironment;

function BoldVCLControlLinksEnvironment(Root: TComponent): Boolean;
var
  i: Integer;
  AClass: TClass;
begin
  Result := False;
  if not Assigned(Root) then
    Exit;
  for i := 0 to Root.ComponentCount - 1 do
    if Root.Components[i] is TControl then
    begin
      AClass := Root.Components[i].ClassType;
      while AClass <> TControl do
      begin
        // The units of Bold's controls: BoldGrid, cxBoldEditors
        if AClass.UnitName.StartsWith('Bold', True) or AClass.UnitName.StartsWith('cxBold', True) then
          Exit(True);
        AClass := AClass.ClassParent;
      end;
    end;
end;

type
  { forward declarations }
  TBoldAppEventQueue = class;
  TBoldVCLEnvironmentConfiguration = class;

  TBoldAppEventQueueDisplayMode = (dmOnMessage, dmOnIdle);

  { TBoldVCLTimer
    A Bold timer on the VCL's TTimer (#136). The TTimer runs OnTimer from the
    message loop, and gives an exception from it to Application.HandleException,
    after which it keeps running. }
  TBoldVCLTimer = class(TBoldTimer)
  private
    fTimer: TTimer;
    procedure TimerTimer(Sender: TObject);
  protected
    procedure Changed; override;
  public
    constructor Create;
    destructor Destroy; override;
  end;

  { TBoldAppEventQueue }
  TBoldAppEventQueue = class(TBoldQueue)
  private
    fAppEvents: TApplicationEvents;
    fBoldQueueActiveNesting: Integer;
    fQueueDisplayMode: TBoldAppEventQueueDisplayMode;
    procedure ApplicationEventsOnIdle(Sender: TObject; var Done: Boolean);
    procedure ApplicationEventsOnMessage(var Msg: TMsg; var Handled: Boolean);
    function GetAppEvents: TApplicationEvents;
  protected
    function GetIsActive: boolean; override;
    property AppEvents: TApplicationEvents read GetAppEvents;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure ActivateDisplayQueue; override;
    procedure DeActivateDisplayQueue; override;
    property QueueDisplayMode: TBoldAppEventQueueDisplayMode read fQueueDisplayMode write fQueueDisplayMode;
  end;

  { TBoldVCLEnvironmentConfiguration }
  TBoldVCLEnvironmentConfiguration = class(TBoldEnvironmentConfiguration)
  protected
    function GetName: string; override;
    function GetRootComponent: TComponent; override;
    function GetQueueClass: TBoldQueueClass; override;
  public
    procedure HandleDesigntimeException(Sender: TObject); override;
    procedure UpdateDesigner(Sender: TObject); override;
    function IsFormOrDataModule(Sender: TObject): Boolean;override;
    function AskUser(const Text: string): Boolean; overload; override;
    function QueryUser(const Title, Query: string): TBoldQueryResult; overload; override;
    procedure InformUser(const Text: string); overload; override;
    function CreateTimer: TBoldTimer; override;
    procedure ProcessMessages; override;
    procedure BringToFront; override;
    procedure TriggerQueueMechanism; override;
    procedure FocusMainForm; override;
  end;

{ TBoldVCLTimer }

constructor TBoldVCLTimer.Create;
begin
  inherited Create;
  fTimer := TTimer.Create(nil);
  fTimer.Enabled := False;
  fTimer.OnTimer := TimerTimer;
end;

destructor TBoldVCLTimer.Destroy;
begin
  FreeAndNil(fTimer);
  inherited;
end;

procedure TBoldVCLTimer.Changed;
begin
  fTimer.Enabled := False;
  fTimer.Interval := Interval;
  fTimer.Enabled := Enabled;
end;

procedure TBoldVCLTimer.TimerTimer(Sender: TObject);
begin
  DoTimer;
end;

{ TBoldVCLEnvironmentConfiguration }

function TBoldVCLEnvironmentConfiguration.CreateTimer: TBoldTimer;
begin
  Result := TBoldVCLTimer.Create;
end;

function TBoldVCLEnvironmentConfiguration.AskUser(const Text: string): Boolean;
begin
  Result := MessageDlg(Text, mtWarning, [mbYes, mbNo], 0) = mrYes;
end;

function TBoldVCLEnvironmentConfiguration.QueryUser(const Title, Query: string): TBoldQueryResult;
begin
  Result := BoldQueryUserDlg.QueryUser(Title, Query);
end;

procedure TBoldVCLEnvironmentConfiguration.InformUser(const Text: string);
begin
  ShowMessage(Text);
end;

procedure TBoldVCLEnvironmentConfiguration.BringToFront;
begin
  Application.BringToFront
end;

procedure TBoldVCLEnvironmentConfiguration.FocusMainForm;
begin
  if Assigned(Application) and Assigned(Application.MainForm) then
    Application.MainForm.SetFocus;
end;

function TBoldVCLEnvironmentConfiguration.GetName: string;
begin
  Result := 'VCL';
end;

function TBoldVCLEnvironmentConfiguration.GetQueueClass: TBoldQueueClass;
begin
  Result := TBoldAppEventQueue;
end;

function TBoldVCLEnvironmentConfiguration.GetRootComponent: TComponent;
begin
  Result := Application;
end;

procedure TBoldVCLEnvironmentConfiguration.HandleDesigntimeException(Sender: TObject);
begin
  Application.HandleException(Sender);
end;

function TBoldVCLEnvironmentConfiguration.IsFormOrDataModule(Sender: TObject): Boolean;
begin
  Result := (Sender is TForm) or (Sender is TDataModule);
end;

procedure TBoldVCLEnvironmentConfiguration.ProcessMessages;
begin
  Application.ProcessMessages;
end;

procedure TBoldVCLEnvironmentConfiguration.TriggerQueueMechanism;
begin
  PostMessage(Application.Handle, WM_PAINT, 0, 0);
end;

procedure TBoldVCLEnvironmentConfiguration.UpdateDesigner(Sender: TObject);
var
  ParentForm: TCustomForm;
  Owner: TComponent;
begin
  // Don't call inherited
  if not RunningInIDE then
    raise EBold.CreateFmt(sNotRunningInIDE, ['UpdateDesigner']); // do not localize
  ParentForm := nil;
  Owner := nil;
  if (Sender is TControl) then
    ParentForm := GetParentForm(TControl(Sender))
  else
  begin
    if Sender is TComponent then
      Owner := TComponent(Sender).Owner;
    if Assigned(Owner) then
    begin
      if (Owner is TCustomFrame) then
        ParentForm := GetParentForm(TCustomFrame(Owner))
      else if (Owner is TCustomForm) then
        ParentForm := TCustomForm(Owner)
      else if (Owner is TDataModule) and Assigned(Owner.Owner) and (Owner.Owner is TCustomForm) then
        ParentForm := TCustomForm(Owner.Owner);
    end;
  end;
  if Assigned(ParentForm) and Assigned(ParentForm.Designer) then
    ParentForm.Designer.Modified;
end;

{ TBoldAppEventQueue }

procedure TBoldAppEventQueue.ApplicationEventsOnIdle(Sender: TObject; var Done: Boolean);
var
  PreviousCount: integer;
begin
  if IsActive and not Empty then
  try
    PerformPreDisplayQueue;
    repeat
      PreviousCount := DisplayCount;
      case DisplayMode of
        dmDisplayOne: Done := not DisplayOne;
        dmDisplayAll: Done := not DisplayAll;
        else
          raise EBoldInternal.CreateFmt(sUnknownDisplayMode, [classname]);
      end;
    until (DisplayCount = 0) or (DisplayCount = PreviousCount); // stop if count did not change in last loop run
    if Done then
      PerformPostDisplayQueue;
  except
    Application.HandleException(nil);
  end;
end;

procedure TBoldAppEventQueue.ApplicationEventsOnMessage(var Msg: TMsg;
  var Handled: Boolean);
begin
  if IsActive then
    ApplicationEventsOnIdle(nil, Handled);
  Handled := false;
end;

constructor TBoldAppEventQueue.Create;
begin
  inherited;
  fBoldQueueActiveNesting := 0;
end;

procedure TBoldAppEventQueue.ActivateDisplayQueue;
begin
  inherited;
  if fBoldQueueActiveNesting > 0 then
    Dec(fBoldQueueActiveNesting);
  if fBoldQueueActiveNesting = 0 then
    case QueueDisplayMode of
      dmOnIdle: AppEvents.OnIdle := ApplicationEventsOnIdle;
      dmOnMessage: AppEvents.OnMessage := ApplicationEventsOnMessage;
    end;
end;

procedure TBoldAppEventQueue.DeActivateDisplayQueue;
begin
  inherited;
  Inc(fBoldQueueActiveNesting);
  if Assigned(fAppEvents) then
  begin
    AppEvents.OnIdle := nil;
    AppEvents.OnMessage := nil;
  end;
end;

destructor TBoldAppEventQueue.Destroy;
begin
  FreeAndNil(fAppEvents);
  inherited;
end;

function TBoldAppEventQueue.GetAppEvents: TApplicationEvents;
begin
  if not Assigned(fAppEvents) then
    fAppEvents := TApplicationEvents.create(nil);
  Result := fAppEvents;
end;

function TBoldAppEventQueue.GetIsActive: boolean;
begin
  result := fBoldQueueActiveNesting = 0;
end;

initialization
  BoldRegisterFrameworkEnvironment(TBoldVCLEnvironmentConfiguration);

finalization
  // The queue owns a TApplicationEvents, so free it while the VCL units used
  // here are still initialized; BoldEnvironment is finalized later
  if BoldInternalFrameworkConfiguration is TBoldVCLEnvironmentConfiguration then
    TBoldVCLEnvironmentConfiguration(BoldInternalFrameworkConfiguration).FinalizeQueue;

end.
