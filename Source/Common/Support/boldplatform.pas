/////////////////////////////////////////////////////////
//                                                     //
//              Bold for Delphi                        //
//                                                     //
/////////////////////////////////////////////////////////

{ Global compiler directives }
{$include bold.inc}
unit BoldPlatform;

// Operating-system calls used by the Bold runtime, one implementation per
// platform, so that the units calling them stay platform neutral (#117).

interface

// CPU time the current process has spent in user mode, in 100 ns units.
// Off Windows this is wall-clock time for now; it only feeds OCL timing statistics.
function BoldProcessUserTimeInTicks: Int64;
// Full file name of the module (exe or package) that contains this code.
function BoldModuleFileName: string;
// True when a debugger is attached to the process.
function BoldDebuggerPresent: Boolean;
// Login name of the user running the process.
function BoldLoginName: string;
// Locale-aware comparison of the first n characters of s1 and s2 (<0, 0, >0),
// case-insensitive unless CaseSensitive. Used for string attribute comparison.
function BoldUnicodeCompareLen(CaseSensitive: Boolean; s1, s2: string; n: Integer): Integer;
// COM initialisation for a thread that uses COM-based drivers (ADO, MSXML).
// No-ops off Windows.
procedure BoldCoInitialize;
procedure BoldCoUninitialize;
// Debugger output: OutputDebugString on Windows, standard error elsewhere.
procedure BoldOutputDebugString(const s: string);
// Id of the calling thread, as the log entries report it.
function BoldCurrentThreadId: Cardinal;
// Id of this process; the exception log names a second instance's file after it.
function BoldCurrentProcessId: Cardinal;
// Milliseconds since the system started, from a 64-bit counter that does not
// wrap. For elapsed-time measurements only.
function BoldTickCount: Int64;
// Writes the file's buffered data through to the device (FlushFileBuffers on
// Windows, fsync elsewhere).
procedure BoldFlushFile(Handle: THandle);
// Loads the shared library LibraryName (a file name or a full path) the way a
// database driver does and unloads it again: '' when it loads, otherwise the
// loader's reason (the system error text on Windows, dlerror elsewhere).
function BoldTryLoadLibrary(const LibraryName: string): string;

implementation

uses
{$IFDEF MSWINDOWS}
  Windows,
  ActiveX,
{$ELSE}
  {$IFNDEF FPC}
  Posix.Unistd,
  Posix.Dlfcn,
  {$ENDIF}
  Classes,
{$ENDIF}
{$IFDEF FPC}
  dynlibs,
{$ENDIF}
  SysUtils;

{$IFDEF MSWINDOWS}
type
  TFileTimeAligner = record
  case integer of
  0: (asFileTime: TFileTime);
  1: (asInt64: Int64);
  end;

var
  CurrentProcess: THANDLE = INVALID_HANDLE_VALUE;

function BoldProcessUserTimeInTicks: Int64;
var
  UserTime, CreationTime, ExitTime, KernelTime: TFileTimeAligner;
begin
  if CurrentProcess <> 0 then
    CloseHandle(CurrentProcess);
  CurrentProcess := OpenProcess(PROCESS_QUERY_INFORMATION, False, GetCurrentProcessId);
  if GetProcessTimes(CurrentProcess, CreationTime.asFileTime, ExitTime.asFileTime, KernelTime.asFileTime, UserTime.asFileTime) then
    Result := UserTime.asInt64
  else
    Result := 0;
end;

// The Windows calls in this unit name the W (UTF-16) functions: Delphi's Windows
// unit maps the plain names to them, Free Pascal's to the ANSI ones.
function BoldModuleFileName: string;
var
  Buffer: array[0..261] of WideChar;
begin
  SetString(Result, Buffer, GetModuleFileNameW(HInstance, Buffer, Length(Buffer)));
end;
{$ELSE}
function BoldProcessUserTimeInTicks: Int64;
begin
  Result := Int64(TThread.GetTickCount64) * 10000;
end;

function BoldModuleFileName: string;
begin
  Result := ParamStr(0);
end;
{$ENDIF}

{$IFDEF MSWINDOWS}
function BoldLoginName: string;
var
  User: array[0..256] of WideChar;
  Size: DWord;
begin
  Result := '';
  Size := Length(User);
  try
    if WNetGetUserW(nil, User, Size) = 0 then
      Result := User
    else
      RaiseLastOSError;
  except
    if GetUserNameW(User, Size) then
      Result := User
    else
      RaiseLastOSError;
  end;
end;
{$ELSE}
function BoldLoginName: string;
begin
  Result := GetEnvironmentVariable('USER');
  if Result = '' then
    Result := GetEnvironmentVariable('LOGNAME');
end;
{$ENDIF}

{$IFNDEF FPC}
function BoldDebuggerPresent: Boolean;
begin
  Result := DebugHook <> 0;
end;
{$ELSE}
{$IFDEF MSWINDOWS}
function BoldDebuggerPresent: Boolean;
begin
  Result := IsDebuggerPresent;
end;
{$ELSE}
{$IFDEF LINUX}
// The kernel reports the process id of an attached debugger as TracerPid in /proc/self/status.
function BoldDebuggerPresent: Boolean;
const
  TracerPid = 'TracerPid:';
var
  Status: TextFile;
  Line: string;
begin
  Result := False;
  AssignFile(Status, '/proc/self/status');
  {$I-}
  Reset(Status);
  {$I+}
  if IOResult <> 0 then
    Exit;
  try
    while not Eof(Status) do
    begin
      ReadLn(Status, Line);
      if Copy(Line, 1, Length(TracerPid)) = TracerPid then
      begin
        Result := StrToIntDef(Trim(Copy(Line, Length(TracerPid) + 1, MaxInt)), 0) <> 0;
        Break;
      end;
    end;
  finally
    CloseFile(Status);
  end;
end;
{$ELSE}
function BoldDebuggerPresent: Boolean;
begin
  Result := False;
end;
{$ENDIF}
{$ENDIF}
{$ENDIF}

{$IF defined(MSWINDOWS) and not defined(FPC)}
function BoldUnicodeCompareLen(CaseSensitive: Boolean; s1, s2: string; n: Integer): Integer;
const
   CSTR_EQUAL = 2;
begin
  if CaseSensitive then
    Result:=CompareStringEx(nil, 0, PWideChar(s1), n, PWideChar(s2), n, nil, nil, 0)-CSTR_EQUAL
  else
    Result:=CompareStringEx(nil, NORM_IGNORECASE, PWideChar(s1), n, PWideChar(s2), n, nil, nil, 0)-CSTR_EQUAL
end;
{$ELSE}
// Free Pascal on every platform, and Delphi off Windows: the RTL's
// locale-aware comparison.
function BoldUnicodeCompareLen(CaseSensitive: Boolean; s1, s2: string; n: Integer): Integer;
begin
  if CaseSensitive then
    Result := {$IFDEF FPC}SysUtils.UnicodeCompareStr{$ELSE}AnsiCompareStr{$ENDIF}(Copy(s1, 1, n), Copy(s2, 1, n))
  else
    Result := {$IFDEF FPC}SysUtils.UnicodeCompareText{$ELSE}AnsiCompareText{$ENDIF}(Copy(s1, 1, n), Copy(s2, 1, n));
  // CompareStringEx - CSTR_EQUAL gives -1, 0 or 1 on Windows; the RTL routines
  // return a difference, so normalise to the same three values.
  if Result < 0 then
    Result := -1
  else if Result > 0 then
    Result := 1;
end;
{$IFEND}

{$IFDEF MSWINDOWS}
procedure BoldCoInitialize;
begin
  CoInitialize(nil);
end;

procedure BoldCoUninitialize;
begin
  CoUninitialize;
end;

procedure BoldOutputDebugString(const s: string);
begin
  OutputDebugStringW(PWideChar(s));
end;

function BoldCurrentThreadId: Cardinal;
begin
  Result := GetCurrentThreadId;
end;

function BoldCurrentProcessId: Cardinal;
begin
  Result := GetCurrentProcessId;
end;

function BoldTickCount: Int64;
begin
  Result := Int64(GetTickCount64);
end;

procedure BoldFlushFile(Handle: THandle);
begin
  FlushFileBuffers(Handle);
end;
{$ELSE}
procedure BoldCoInitialize;
begin
end;

procedure BoldCoUninitialize;
begin
end;

procedure BoldOutputDebugString(const s: string);
begin
  WriteLn(ErrOutput, s);
end;

function BoldCurrentThreadId: Cardinal;
begin
  Result := Cardinal(TThread.CurrentThread.ThreadID);
end;

function BoldCurrentProcessId: Cardinal;
begin
  {$IFDEF FPC}
  Result := Cardinal(GetProcessID);
  {$ELSE}
  Result := Cardinal(getpid);
  {$ENDIF}
end;

function BoldTickCount: Int64;
begin
  Result := Int64(TThread.GetTickCount64);
end;

procedure BoldFlushFile(Handle: THandle);
begin
  {$IFDEF FPC}
  FileFlush(Handle);
  {$ELSE}
  fsync(Handle);
  {$ENDIF}
end;
{$ENDIF}

{$IFDEF FPC}
function BoldTryLoadLibrary(const LibraryName: string): string;
var
  Handle: TLibHandle;
begin
  Result := '';
  Handle := SafeLoadLibrary(LibraryName);
  if Handle = NilHandle then
    Result := GetLoadErrorStr
  else
    UnloadLibrary(Handle);
end;
{$ELSE}
{$IFDEF MSWINDOWS}
function BoldTryLoadLibrary(const LibraryName: string): string;
var
  Handle: HMODULE;
begin
  Result := '';
  // SafeLoadLibrary, as FireDAC loads its vendor libraries: no error dialog, and
  // the FPU control word is restored
  Handle := SafeLoadLibrary(LibraryName);
  if Handle = 0 then
    Result := SysErrorMessage(GetLastError)
  else
    FreeLibrary(Handle);
end;
{$ELSE}
function BoldTryLoadLibrary(const LibraryName: string): string;
var
  Handle: NativeUInt;
begin
  Result := '';
  Handle := NativeUInt(dlopen(MarshaledAString(UTF8String(LibraryName)), RTLD_LAZY));
  if Handle = 0 then
    Result := string(UTF8String(dlerror))
  else
    dlclose(Handle);
end;
{$ENDIF}
{$ENDIF}

initialization

finalization
{$IFDEF MSWINDOWS}
  if CurrentProcess <> INVALID_HANDLE_VALUE then
    CloseHandle(CurrentProcess);
{$ENDIF}
end.
