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
    {$IFDEF WIN64}
    procedure TestCheckNamesTheBitnessOfALibraryOfTheOtherKind;
    {$ENDIF}
  end;

implementation

uses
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

{$IFDEF WIN64}
// Every 64-bit Windows keeps the 32-bit system libraries in SysWOW64: the file
// is there, and a 64-bit program cannot load it.
procedure TTestBoldClientLibrary.TestCheckNamesTheBitnessOfALibraryOfTheOtherKind;
var
  LibraryName: string;
  Text: string;
begin
  LibraryName := IncludeTrailingPathDelimiter(GetEnvironmentVariable('SystemRoot')) + 'SysWOW64\kernel32.dll';
  Assert.IsTrue(FileExists(LibraryName), 'precondition: ' + LibraryName + ' exists');
  Text := BoldCheckClientLibrary(LibraryName, cSetting);
  Assert.IsTrue(Pos(Format(BOLD_DATABASE_CLIENT_LIBRARY_BITNESS, [LibraryName, 32, 64]), Text) > 0, Text);
end;
{$ENDIF}

initialization
  BoldRegisterTest(TTestBoldClientLibrary);

end.
