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
// True on the program's main thread, the one Bold's timers run on.
function BoldIsMainThread: Boolean;
// Id of this process; the exception log names a second instance's file after it.
function BoldCurrentProcessId: Cardinal;
// Milliseconds since the system started, from a 64-bit counter that does not
// wrap. For elapsed-time measurements only.
function BoldTickCount: Int64;
// Writes the file's buffered data through to the device (FlushFileBuffers on
// Windows, fsync elsewhere).
procedure BoldFlushFile(Handle: THandle);
// Loads the shared library LibraryName (a file name or a full path) the way a
// database driver does and unloads it again. True when it loaded; otherwise
// Reason is the loader's reason: the system error text on Windows (the error
// code when Windows has no text for it), dlerror elsewhere.
function BoldTryLoadLibrary(const LibraryName: string; out Reason: string): Boolean;

implementation

uses
{$IFDEF MSWINDOWS}
  Windows,
  ActiveX,
{$ELSE}
  {$IFNDEF FPC}
  Posix.Unistd,
  Posix.Dlfcn,
  Posix.Pthread, // GetCurrentThreadID
  {$ENDIF}
{$ENDIF}
{$IFDEF FPC}
  dynlibs,
{$ENDIF}
  Classes, // MainThreadID under Free Pascal; TThread off Windows
  SysUtils;

function BoldIsMainThread: Boolean;
begin
  // Not TThread.CurrentThread, which makes an object for a thread that TThread
  // did not start, such as a pool thread of a server
  Result := GetCurrentThreadId = MainThreadID;
end;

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

{$IFDEF MSWINDOWS}
// The system text for a Windows error code, or the code itself when Windows has
// none. FORMAT_MESSAGE_IGNORE_INSERTS: a text with an insert, such as error 193's
// "%1 is not a valid Win32 application", fails without it, which is why Free
// Pascal's GetLoadErrorStr and SysErrorMessage return '' for it
function WindowsErrorText(Code: DWORD): string;
var
  Buffer: array[0..1023] of WideChar;
  Len: DWORD;
  Text: UnicodeString;
begin
  Len := FormatMessageW(FORMAT_MESSAGE_FROM_SYSTEM or FORMAT_MESSAGE_IGNORE_INSERTS, nil, Code, 0,
    @Buffer[0], Length(Buffer), nil);
  while (Len > 0) and ((Buffer[Len - 1] <= ' ') or (Buffer[Len - 1] = '.')) do
    Dec(Len);
  SetString(Text, PWideChar(@Buffer[0]), Len);
  Result := string(Text);
  if Result = '' then
    Result := IntToStr(Code);
end;
{$ENDIF}

{$IFDEF FPC}
function BoldTryLoadLibrary(const LibraryName: string; out Reason: string): Boolean;
var
  Handle: TLibHandle;
{$IFDEF MSWINDOWS}
  OldErrorMode: UINT;
{$ENDIF}
begin
  Reason := '';
{$IFDEF MSWINDOWS}
  // SEM_FAILCRITICALERRORS: a file Windows cannot load as an image must not show
  // the system's "Bad Image" message box, which waits for a click and so hangs a
  // program without a user. dynlibs' SafeLoadLibrary keeps this error mode; the
  // SysUtils one, which the uses clause would pick, sets SEM_NOOPENFILEERRORBOX
  OldErrorMode := SetErrorMode(SEM_FAILCRITICALERRORS or SEM_NOOPENFILEERRORBOX);
  try
    Handle := dynlibs.SafeLoadLibrary(LibraryName);
    if Handle = NilHandle then
      Reason := WindowsErrorText(GetLastError);
  finally
    SetErrorMode(OldErrorMode);
  end;
{$ELSE}
  Handle := dynlibs.SafeLoadLibrary(LibraryName);
  if Handle = NilHandle then
    Reason := GetLoadErrorStr;
{$ENDIF}
  Result := Handle <> NilHandle;
  if Result then
    UnloadLibrary(Handle);
end;
{$ELSE}
{$IFDEF MSWINDOWS}
function BoldTryLoadLibrary(const LibraryName: string; out Reason: string): Boolean;
var
  Handle: HMODULE;
begin
  Reason := '';
  // SafeLoadLibrary, as FireDAC loads its vendor libraries, so the FPU control word
  // is restored. Its default error mode hides only the missing-file box;
  // SEM_FAILCRITICALERRORS keeps a file Windows cannot load as an image from
  // showing the system's "Bad Image" message box
  Handle := SafeLoadLibrary(LibraryName, SEM_FAILCRITICALERRORS or SEM_NOOPENFILEERRORBOX);
  Result := Handle <> 0;
  if Result then
    FreeLibrary(Handle)
  else
    Reason := WindowsErrorText(GetLastError);
end;
{$ELSE}
function BoldTryLoadLibrary(const LibraryName: string; out Reason: string): Boolean;
var
  Handle: NativeUInt;
begin
  Reason := '';
  Handle := NativeUInt(dlopen(MarshaledAString(UTF8String(LibraryName)), RTLD_LAZY));
  Result := Handle <> 0;
  if Result then
    dlclose(Handle)
  else
    Reason := string(UTF8String(dlerror));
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
