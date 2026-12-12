{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit BoldModelEditorClient;

{ What the LCL and the FMX client of BoldDraft, the standalone model editor
  (#128), do alike when they start and in their self-tests, written once
  (#144). The unit imports no VCL, LCL or FMX unit.

  TModelEditorClient is what a client's main form holds: the data module,
  the settings, the commands with the form's dialogs, and the model to open
  at start. Run with --selftest (IsSelfTestRun), it reads and writes no
  settings, its commands get dialogs that answer without a window
  (TModelEditorScriptedDialogs), and it has a TModelEditorSelfTest.

  TModelEditorSelfTest is what the clients' self-tests share: the count of
  the failed checks, a temporary folder, the exceptions a self-test raises on
  purpose, and the checks that need no control of a client. The steps go to
  <program>.selftest.txt next to the program (StartSelfTestLog), as they are
  taken, so a run that stops shows where. A client gives the checks of the
  event loop its Application.HandleException. }

interface

uses
  Classes,
  SysUtils,
  BoldModelEditorData,
  BoldModelEditorSettings,
  BoldModelEditorCommands;

type
  TModelEditorClient = class;

  { The self-test of a client: created by the client of a self-test run }
  TModelEditorSelfTest = class
  private
    FClient: TModelEditorClient;
    FFolder: string;
    FFailures: Integer;
    FExceptionExpected: Boolean;
    FExpectedExceptionSeen: Boolean;
    FExpectedExceptionMessage: string;
    FUnexpectedExceptions: Integer;
    procedure ExpectException;
  public
    { Makes the temporary folder, where the scripted dialogs of AClient save
      and generate }
    constructor Create(AClient: TModelEditorClient);
    { Deletes the temporary folder with what is in it }
    destructor Destroy; override;
    { One check: to the log with AActual, what was found; a check that did
      not pass counts }
    procedure Check(const AWhat: string; APassed: Boolean; const AActual: string);
    { The client's Application.OnException: an exception the self-test raises
      on purpose is noted; any other goes to the log and fails the self-test
      (Finish) }
    procedure HandleException(Sender: TObject; E: Exception);
    { Settings in the temporary folder, with the client's model as the
      favorite model opened at start, for the check of the settings dialog }
    procedure UseOwnSettings;
    { The report of an exception names the routines of its call stack: Free
      Pascal's frames with line information (-gl), Delphi's from Stacker
      (BOLD_STACKER); without Stacker it gives the address it was raised at }
    procedure CheckExceptionReport;
    { An exception in the event loop goes to Bold's log, then to the
      program's handler (HandleException): the client's exception log hooks
      that handler when the event loop starts. AHandleException is what the
      client's event loop does with an exception }
    procedure CheckEventLoopException(const AHandleException: TNotifyEvent);
    { A model that cannot be opened at start, the command line's or the
      favorite, goes to the exception handler with the file in its message,
      and the client goes on with the model it had (at start none), so that
      File > Settings can change the favorite }
    procedure CheckBrokenStartModel(const AHandleException: TNotifyEvent);
    { The last check, that no other exception reached the event loop; writes
      the number of the failed checks to the log and returns it }
    function Finish: Integer;
    property Folder: string read FFolder;
    property Failures: Integer read FFailures;
  end;

  { What a client's main form holds }
  TModelEditorClient = class
  private
    FData: TdmModelEditor;
    FSettings: TModelEditorSettings;
    FScript: TModelEditorScriptedDialogs;
    FCommands: TModelEditorCommands;
    FSelfTest: TModelEditorSelfTest;
    FStartModel: string;
  public
    { The data module, the settings in BoldDraft.ini next to the program and
      the commands with the form's dialogs ADialogs; for a self-test
      (ASelfTest) settings without a file, scripted dialogs and a
      TModelEditorSelfTest instead }
    constructor Create(const ADialogs: IModelEditorDialogs; ASelfTest: Boolean);
    destructor Destroy; override;
    { What a client does when it starts: loads the type names of the form
      the command line names, and finds the model to open at start
      (TModelEditorCommands.Start). True when there is one: the client opens
      it with OpenStartModel once its event loop runs, so that an exception
      from it goes to the event loop's handler and the client goes on }
    function Start: Boolean;
    procedure OpenStartModel;
    { Settings in the file AFileName instead, for the commands too }
    procedure UseSettingsFile(const AFileName: string);
    property Data: TdmModelEditor read FData;
    property Settings: TModelEditorSettings read FSettings;
    property Commands: TModelEditorCommands read FCommands;
    { The dialogs of a self-test; nil otherwise }
    property Script: TModelEditorScriptedDialogs read FScript;
    { The self-test of a self-test run; nil otherwise }
    property SelfTest: TModelEditorSelfTest read FSelfTest;
    { The model OpenStartModel opens }
    property StartModel: string read FStartModel write FStartModel;
  end;

{ True when the command line has --selftest, -selftest or /selftest }
function IsSelfTestRun: Boolean;

{ Starts <program>.selftest.txt next to the program, in UTF-8 }
procedure StartSelfTestLog;
{ A line to the log StartSelfTestLog started; nothing without one }
procedure SelfTestTrace(const S: string);

implementation

uses
  {$IFNDEF FPC}
  System.IOUtils,
  {$IFDEF POSIX}
  Posix.Unistd, // SysUtils.DeleteFile is inlined from it (H2443 without)
  {$ENDIF}
  {$ENDIF}
  BoldLogInterfaces,
  BoldLogSinks,
  BoldExceptionTrace;

var
  SelfTestLog: string = '';

function ProgramName: string;
begin
  Result := ChangeFileExt(ExtractFileName(ParamStr(0)), '');
end;

function IsSelfTestRun: Boolean;
var
  i: Integer;
  Param: string;
begin
  Result := False;
  for i := 1 to ParamCount do
  begin
    Param := ParamStr(i);
    if SameText(Param, '--selftest') or SameText(Param, '-selftest') or SameText(Param, '/selftest') then
      Result := True;
  end;
end;

procedure WriteLog(const S: string; AAppend: Boolean);
var
  Stream: TFileStream;
  Bytes: TBytes;
begin
  if AAppend and FileExists(SelfTestLog) then
  begin
    Stream := TFileStream.Create(SelfTestLog, fmOpenWrite or fmShareDenyWrite);
    Stream.Seek(0, soEnd);
  end
  else
    Stream := TFileStream.Create(SelfTestLog, fmCreate);
  try
    Bytes := TEncoding.UTF8.GetBytes(S + sLineBreak);
    Stream.WriteBuffer(Bytes[0], Length(Bytes));
  finally
    Stream.Free;
  end;
end;

procedure StartSelfTestLog;
begin
  SelfTestLog := ChangeFileExt(ParamStr(0), '.selftest.txt');
  WriteLog(ProgramName + ' self-test', False);
end;

procedure SelfTestTrace(const S: string);
begin
  if SelfTestLog <> '' then
    WriteLog(S, True);
end;

function TempFolder: string;
begin
  {$IFDEF FPC}
  Result := GetTempDir;
  {$ELSE}
  Result := TPath.GetTempPath;
  {$ENDIF}
end;

{ AFolder with its files and folders }
procedure DeleteFolder(const AFolder: string);
var
  Search: TSearchRec;
  Path: string;
begin
  Path := IncludeTrailingPathDelimiter(AFolder);
  if FindFirst(Path + '*', faAnyFile, Search) = 0 then
  try
    repeat
      if (Search.Attr and faDirectory) = 0 then
        DeleteFile(Path + Search.Name)
      else if (Search.Name <> '.') and (Search.Name <> '..') then
        DeleteFolder(Path + Search.Name);
    until FindNext(Search) <> 0;
  finally
    FindClose(Search);
  end;
  RemoveDir(AFolder);
end;

{ Raises for the checks of the exception report. They look for the routine
  that called it, whose frame has a return address: built by Free Pascal
  3.2.2 for Win64, the debug information of a routine reaches a few bytes
  into the next one, so the first frame, the address of the raise right
  after the prologue, can name the routine before this one }
procedure RaiseForTheSelfTest;
begin
  raise Exception.Create('raised for the self-test');
end;

{ TModelEditorSelfTest }

constructor TModelEditorSelfTest.Create(AClient: TModelEditorClient);
var
  Guid: TGUID;
begin
  inherited Create;
  FClient := AClient;
  CreateGUID(Guid);
  FFolder := IncludeTrailingPathDelimiter(TempFolder) + ProgramName + '-selftest-' + Copy(GUIDToString(Guid), 2, 36);
  ForceDirectories(FFolder);
  FClient.Script.Folder := FFolder;
end;

destructor TModelEditorSelfTest.Destroy;
begin
  DeleteFolder(FFolder);
  inherited;
end;

procedure TModelEditorSelfTest.Check(const AWhat: string; APassed: Boolean; const AActual: string);
begin
  if APassed then
    SelfTestTrace('  OK    ' + AWhat + ' = ' + AActual)
  else
  begin
    SelfTestTrace('  FAIL  ' + AWhat + ' = ' + AActual);
    Inc(FFailures);
  end;
end;

procedure TModelEditorSelfTest.HandleException(Sender: TObject; E: Exception);
begin
  if FExceptionExpected then
  begin
    FExpectedExceptionSeen := True;
    FExpectedExceptionMessage := E.Message;
  end
  else
  begin
    // No Halt: the program frees the form before Bold's units are finalized
    SelfTestTrace('EXCEPTION ' + BoldExceptionReport(E));
    Inc(FUnexpectedExceptions);
  end;
end;

procedure TModelEditorSelfTest.ExpectException;
begin
  FExceptionExpected := True;
  FExpectedExceptionSeen := False;
  FExpectedExceptionMessage := '';
end;

procedure TModelEditorSelfTest.UseOwnSettings;
begin
  FClient.UseSettingsFile(IncludeTrailingPathDelimiter(FFolder) + 'BoldDraft.ini');
  FClient.Settings.FavoriteModel := FClient.Data.Document.FileName;
  FClient.Settings.OpenFavoriteAtStart := True;
end;

procedure TModelEditorSelfTest.CheckExceptionReport;
var
  Report: string;
begin
  Report := '';
  try
    RaiseForTheSelfTest;
  except
    on E: Exception do
      Report := BoldExceptionReport(E);
  end;
  {$IF Defined(FPC) or Defined(BOLD_STACKER)}
  Check('the report of an exception names the routines of its call stack',
    Pos('CHECKEXCEPTIONREPORT', UpperCase(Report)) > 0, Report);
  {$ELSE}
  Check('the report of an exception gives where it was raised (no provider)', Pos('Raised at $', Report) > 0, Report);
  {$ENDIF}
end;

procedure TModelEditorSelfTest.CheckEventLoopException(const AHandleException: TNotifyEvent);
var
  Memory: TBoldMemoryLogSink;
  MemoryRef: IBoldLogSink;
begin
  Memory := TBoldMemoryLogSink.Create;
  MemoryRef := Memory;
  BoldLogManager.RegisterSink(MemoryRef);
  ExpectException;
  try
    try
      RaiseForTheSelfTest;
    except
      // What the client's event loop does with an exception
      AHandleException(Self);
    end;
  finally
    FExceptionExpected := False;
    BoldLogManager.UnregisterSink(MemoryRef);
  end;
  {$IF Defined(FPC) or Defined(BOLD_STACKER)}
  Check('an exception in the event loop goes to the log with its call stack',
    Pos('CHECKEVENTLOOPEXCEPTION', UpperCase(Memory.Lines.Text)) > 0, Memory.Lines.Text);
  {$ELSE}
  Check('an exception in the event loop goes to the log with where it was raised',
    Pos('Raised at $', Memory.Lines.Text) > 0, Memory.Lines.Text);
  {$ENDIF}
  Check('and then to the program''s own handler', FExpectedExceptionSeen, BoolToStr(FExpectedExceptionSeen, True));
end;

procedure TModelEditorSelfTest.CheckBrokenStartModel(const AHandleException: TNotifyEvent);
var
  BrokenModel, ModelBefore: string;
  Lines: TStringList;
begin
  BrokenModel := IncludeTrailingPathDelimiter(FFolder) + 'Broken.bld';
  Lines := TStringList.Create;
  try
    Lines.Add('not a model');
    Lines.SaveToFile(BrokenModel);
  finally
    Lines.Free;
  end;
  ModelBefore := FClient.Data.Document.FileName;
  FClient.StartModel := BrokenModel;
  ExpectException;
  try
    try
      FClient.OpenStartModel;
    except
      // What the client's event loop does with an exception from a queued
      // call
      AHandleException(Self);
    end;
  finally
    FExceptionExpected := False;
  end;
  Check('a model that cannot be opened at start goes to the exception handler', FExpectedExceptionSeen,
    BoolToStr(FExpectedExceptionSeen, True));
  Check('with the file in its message', Pos('Broken.bld', FExpectedExceptionMessage) > 0, FExpectedExceptionMessage);
  Check('and BoldDraft goes on with the model it had', (FClient.Data.Document.FileName = ModelBefore) and
    FClient.Data.bdsClasses.Active, FClient.Data.Document.FileName);
end;

function TModelEditorSelfTest.Finish: Integer;
begin
  Check('no exception in the event loop', FUnexpectedExceptions = 0, IntToStr(FUnexpectedExceptions));
  SelfTestTrace(Format('%d checks failed', [FFailures]));
  Result := FFailures;
end;

{ TModelEditorClient }

constructor TModelEditorClient.Create(const ADialogs: IModelEditorDialogs; ASelfTest: Boolean);
begin
  inherited Create;
  FData := TdmModelEditor.Create(nil);
  if ASelfTest then
  begin
    // The self-test neither reads nor writes the user's settings: it gives
    // the client a file in its temporary folder when it checks them
    FSettings := TModelEditorSettings.Create('');
    FScript := TModelEditorScriptedDialogs.Create;
    // The commands set the data module's questions (OnAskSave ...)
    FCommands := TModelEditorCommands.Create(FData, FSettings, FScript);
    FSelfTest := TModelEditorSelfTest.Create(Self);
  end
  else
  begin
    FSettings := TModelEditorSettings.Create(ModelEditorSettingsFile);
    FSettings.Load;
    FCommands := TModelEditorCommands.Create(FData, FSettings, ADialogs);
  end;
end;

destructor TModelEditorClient.Destroy;
begin
  // The commands first: they hold the dialogs
  FreeAndNil(FCommands);
  FreeAndNil(FScript);
  FreeAndNil(FData);
  FreeAndNil(FSettings);
  // Last: it deletes its folder, which nothing uses now
  FreeAndNil(FSelfTest);
  inherited;
end;

function TModelEditorClient.Start: Boolean;
begin
  FStartModel := FCommands.Start(ModelFileFromCommandLine, TypeNamesFileFromCommandLine);
  Result := FStartModel <> '';
end;

procedure TModelEditorClient.OpenStartModel;
begin
  FData.OpenAtStart(FStartModel);
end;

procedure TModelEditorClient.UseSettingsFile(const AFileName: string);
var
  Old: TModelEditorSettings;
begin
  Old := FSettings;
  FSettings := TModelEditorSettings.Create(AFileName);
  FCommands.Settings := FSettings;
  Old.Free;
end;

end.
