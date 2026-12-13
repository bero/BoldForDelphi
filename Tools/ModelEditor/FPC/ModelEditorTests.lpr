{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
program ModelEditorTests;
{ FPCUnit console runner for the tests of the standalone model editor
  (#128), the Free Pascal counterpart of ../Tests/ModelEditorTests.dpr
  (DUnitX). The test units are the same source for both compilers, through
  UnitTest/Code/Common/BoldTestFramework.pas. Build and run with build.sh
  next to this file; the exit code is non-zero when a test fails. }

uses
  {$IFDEF UNIX}cthreads, cwstring,{$ENDIF}
  Classes,
  consoletestrunner,
  Test.BoldModelDocument,
  Test.BoldModelEditorCommands,
  Test.BoldModelEditorDialogModels,
  Test.BoldModelEditorDialogBinding,
  Test.BoldModelEditorClient,
  Test.BoldModelEditorData,
  Test.BoldModelEditorSettings,
  Test.BoldModelEditorStyleColors,
  Test.BoldModelEditorIcons;

var
  App: TTestRunner;
begin
  // The RTL's ANSI strings as UTF-8, as in BoldDraftLCL, which has it from
  // LazUtils (FPCAdds) as every LCL program has. Without it they are in the
  // ANSI code page on Windows, and TMemIniFile, which works on them, loses
  // any character that code page does not have (Test.BoldModelEditorSettings
  // saves a path with a Greek omega)
  SetMultiByteConversionCodePage(CP_UTF8);
  SetMultiByteRTLFileSystemCodePage(CP_UTF8);
  DefaultRunAllTests := True;
  DefaultFormat := fPlain;
  App := TTestRunner.Create(nil);
  try
    App.Initialize;
    App.Title := 'Model editor FPC tests';
    App.Run;
  finally
    App.Free;
  end;
end.
