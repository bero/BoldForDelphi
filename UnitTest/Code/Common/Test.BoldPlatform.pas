unit Test.BoldPlatform;

{ BoldPlatform: the operating-system calls of the Bold runtime, one
  implementation per platform. BoldUnicodeCompareLen uses CompareStringEx with
  Delphi on Windows and the RTL's locale-aware comparison elsewhere; every
  implementation must give the same three results. Non-ASCII case folding is
  left out, because under Free Pascal it follows the process locale. }

interface

uses
  BoldTestFramework;

type
  {$IFNDEF FPC}
  [Category('Common')]
  {$ENDIF}
  TTestBoldPlatform = class(TBoldTestCase)
  published
    procedure TestEqualStringsCompareEqual;
    procedure TestOrderGivesMinusOneOrOne;
    procedure TestCaseInsensitiveIgnoresCase;
    procedure TestOnlyTheFirstNCharactersCount;
    // The exception log names a second instance's file after it (#130)
    procedure TestTheProcessIdIsTheSameOnEveryCall;
    // BoldCheckClientLibrary loads a database client library through it (#133)
    procedure TestTryLoadLibraryLoadsWhatTheSystemHas;
  end;

implementation

uses
  BoldPlatform;

procedure TTestBoldPlatform.TestEqualStringsCompareEqual;
begin
  Assert.AreEqual(0, BoldUnicodeCompareLen(True, 'abc', 'abc', 3));
  Assert.AreEqual(0, BoldUnicodeCompareLen(False, 'abc', 'abc', 3));
end;

procedure TTestBoldPlatform.TestOrderGivesMinusOneOrOne;
begin
  // Exactly -1 and 1, not a difference of character codes
  Assert.AreEqual(-1, BoldUnicodeCompareLen(True, 'abc', 'abx', 3));
  Assert.AreEqual(1, BoldUnicodeCompareLen(True, 'abx', 'abc', 3));
  Assert.AreEqual(-1, BoldUnicodeCompareLen(False, 'abc', 'ABX', 3));
  Assert.AreEqual(1, BoldUnicodeCompareLen(False, 'ABX', 'abc', 3));
end;

procedure TTestBoldPlatform.TestCaseInsensitiveIgnoresCase;
begin
  Assert.AreEqual(0, BoldUnicodeCompareLen(False, 'Bold', 'bOLD', 4));
  Assert.AreNotEqual(0, BoldUnicodeCompareLen(True, 'Bold', 'bOLD', 4));
end;

procedure TTestBoldPlatform.TestOnlyTheFirstNCharactersCount;
begin
  Assert.AreEqual(0, BoldUnicodeCompareLen(True, 'abcX', 'abcY', 3));
  Assert.AreEqual(-1, BoldUnicodeCompareLen(True, 'abcX', 'abcY', 4));
end;

procedure TTestBoldPlatform.TestTheProcessIdIsTheSameOnEveryCall;
begin
  Assert.IsTrue(BoldCurrentProcessId <> 0, 'a process id');
  Assert.IsTrue(BoldCurrentProcessId = BoldCurrentProcessId, 'the same on every call');
end;

procedure TTestBoldPlatform.TestTryLoadLibraryLoadsWhatTheSystemHas;
const
  {$IFDEF MSWINDOWS}
  cPresentLibrary = 'kernel32.dll';
  cMissingLibrary = 'boldmissingclientlibrary.dll';
  {$ELSE}
  cPresentLibrary = 'libc.so.6';
  cMissingLibrary = 'libboldmissingclientlibrary.so';
  {$ENDIF}
var
  Reason: string;
begin
  Assert.IsTrue(BoldTryLoadLibrary(cPresentLibrary, Reason), 'a library the system has loads: ' + Reason);
  Assert.AreEqual('', Reason, 'nothing is reported for a library that loads');
  Assert.IsFalse(BoldTryLoadLibrary(cMissingLibrary, Reason), 'a missing library does not load');
  Assert.IsTrue(Reason <> '', 'a missing library gives the loader''s reason');
end;

initialization
  BoldRegisterTest(TTestBoldPlatform);

end.
