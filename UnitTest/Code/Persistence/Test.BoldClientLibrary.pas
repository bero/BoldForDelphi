unit Test.BoldClientLibrary;

{ A database client library that cannot be loaded (#133). BoldCheckClientLibrary
  (BoldDBInterfaces) checks one before a program connects, and its text is the
  message of EBoldDatabaseClientLibraryError: what failed, the bitness the
  library needs, where this platform's loader looks for it, and which setting
  can name it with its full path. }

interface

uses
  BoldTestFramework;

type
  {$IFNDEF FPC}
  [Category('Persistence')]
  {$ENDIF}
  TTestBoldClientLibrary = class(TBoldTestCase)
  published
    procedure TestCheckNamesAMissingLibraryAndWhatToDo;
    {$IFDEF MSWINDOWS}
    procedure TestCheckNamesTheBitnessOfALibraryOfTheOtherKind;
    {$ENDIF}
  end;

implementation

uses
  {$IFDEF MSWINDOWS}
  Classes,
  BoldPlatform,
  {$ENDIF}
  SysUtils,
  BoldDefs,
  BoldDBInterfaces;

const
  cSetting = 'the test''s library setting';
  {$IFDEF MSWINDOWS}
  cMissingLibrary = 'boldmissingclientlibrary.dll';
  {$ELSE}
  cMissingLibrary = 'libboldmissingclientlibrary.so';
  {$ENDIF}

procedure TTestBoldClientLibrary.TestCheckNamesAMissingLibraryAndWhatToDo;
var
  Text: string;
begin
  Text := BoldCheckClientLibrary(cMissingLibrary, cSetting);
  Assert.IsTrue(Pos(cMissingLibrary, Text) > 0, 'names the library: ' + Text);
  Assert.IsTrue(Pos(Format('%d-bit', [SizeOf(Pointer) * 8]), Text) > 0, 'names the bitness it needs: ' + Text);
  Assert.IsTrue(Pos(cSetting, Text) > 0, 'names the setting that can give its full path: ' + Text);
end;

{$IFDEF MSWINDOWS}
// A file with only the headers of a library of the other bitness: Windows cannot
// load it, and its PE header names the bitness. A real 32-bit system library such
// as SysWOW64\kernel32.dll does not do: Windows can hand a 64-bit program its own
// copy of a system library it has already loaded.
procedure TTestBoldClientLibrary.TestCheckNamesTheBitnessOfALibraryOfTheOtherKind;
const
  cMachineI386 = $014C;
  cMachineAMD64 = $8664;
  cPEOffset = $40;
var
  Header: array[0..cPEOffset + 7] of Byte;
  Machine: Word;
  OtherBitness: Integer;
  LibraryName: string;
  Stream: TFileStream;
  Text: string;
begin
  if SizeOf(Pointer) = 8 then
  begin
    OtherBitness := 32;
    Machine := cMachineI386;
  end
  else
  begin
    OtherBitness := 64;
    Machine := cMachineAMD64;
  end;
  FillChar(Header, SizeOf(Header), 0);
  Header[0] := Ord('M');
  Header[1] := Ord('Z');
  Header[$3C] := cPEOffset; // e_lfanew: where the PE header starts
  Header[cPEOffset] := Ord('P');
  Header[cPEOffset + 1] := Ord('E');
  Header[cPEOffset + 4] := Lo(Machine);
  Header[cPEOffset + 5] := Hi(Machine);
  LibraryName := IncludeTrailingPathDelimiter(GetEnvironmentVariable('TEMP')) +
    'boldotherbitness' + IntToStr(BoldCurrentProcessId) + '.dll';
  Stream := TFileStream.Create(LibraryName, fmCreate);
  try
    Stream.WriteBuffer(Header, SizeOf(Header));
  finally
    Stream.Free;
  end;
  try
    Text := BoldCheckClientLibrary(LibraryName, cSetting);
    Assert.IsTrue(Pos(Format(BOLD_DATABASE_CLIENT_LIBRARY_BITNESS,
      [LibraryName, OtherBitness, SizeOf(Pointer) * 8]), Text) > 0, 'the text: ' + Text);
  finally
    DeleteFile(LibraryName);
  end;
end;
{$ENDIF}

initialization
  BoldRegisterTest(TTestBoldClientLibrary);

end.
