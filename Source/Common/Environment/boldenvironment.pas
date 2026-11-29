
{ Global compiler directives }
{$include bold.inc}
unit BoldEnvironment;

interface

uses
  Classes,
  BoldDefs,
  BoldQueue;

type
  { forward declarations }
  TBoldEnvironmentConfiguration = class;
  TBoldApplicationSubscriber = class;
  TBoldFreestandingEnvironmentConfiguration = class;

  TBoldQueueClass = class of TBoldQueue;
  TBoldEnvironmentConfigurationClass = class of TBoldEnvironmentConfiguration;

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

  { TBoldFreestandingEnvironmentConfiguration }
  TBoldFreestandingEnvironmentConfiguration = class(TBoldEnvironmentConfiguration)
  protected
    function GetName: string; override;
    function GetQueueClass: TBoldQueueClass; override;
    function GetRootComponent: TComponent; override;
    // Names the unit to link: the usual reason for an unsupported call is a GUI
    // application whose framework environment is not linked (#117).
    function UnsupportedError(const FunctionName: string): EBold; override;
  public
    procedure BringToFront; override;
    procedure FocusMainForm; override;
    // Logs instead of raising: informing needs no answer, and a freestanding program
    // (no GUI framework registered) must not fail because it cannot show a message.
    procedure InformUser(const Text: string); overload; override;
  end;

var
  BoldInternalRunningInIDE: Boolean = false;

  BoldInternalFrameworkConfiguration: TBoldEnvironmentConfiguration = nil;
  BoldInternalCustomConfiguration: TBoldEnvironmentConfiguration = nil;
  BoldInternalFreestandingConfiguration: TBoldEnvironmentConfiguration = nil;

  function BoldEffectiveEnvironment: TBoldEnvironmentConfiguration;
  function BoldEnvironmentsFinalized: Boolean;
  function BoldInstalledQueue: TBoldQueue;
  // Called from the initialization of a GUI framework unit such as BoldEnvironmentVCL
  procedure BoldRegisterFrameworkEnvironment(ConfigurationClass: TBoldEnvironmentConfigurationClass);

implementation

uses
  SysUtils,
  BoldCoreConsts,
  BoldLogHandler;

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

{ TBoldFreestandingEnvironmentConfiguration }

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

finalization
  FreeAndNil(BoldInternalFrameworkConfiguration);
  FreeAndNil(BoldInternalCustomConfiguration);
  FreeAndNil(BoldInternalFreestandingConfiguration);
  G_BoldEffectiveEnvironment := nil;
  G_EnvironmentsFinalized := true;

end.
