{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit Test.BoldModelEditorClient;

{ Tests of what the model editor's LCL and FMX clients share when they start
  and in their self-tests (#144): the client of a self-test run and of a
  user's run, and the self-test's count, temporary folder and exceptions.
  The check of an exception in the event loop needs a client's application
  and exception log, so only the clients' self-tests run it. The same source
  for the Delphi (DUnitX) and the Free Pascal (FPCUnit) test programs. }

interface

uses
  BoldTestFramework,
  BoldModelEditorClient;

type
  TTestBoldModelEditorClient = class(TBoldTestCase)
  private
    FClient: TModelEditorClient;
  protected
    procedure TearDown; override;
  public
    // What a client's Application.HandleException does: gives the exception
    // being handled to Application.OnException, the self-test's
    procedure HandleException(Sender: TObject);
  published
    // A self-test run reads and writes no settings and has scripted dialogs
    // and a temporary folder, which goes with the client
    procedure TestTheClientOfASelfTestHasAFolderOfItsOwn;
    procedure TestTheClientOfAUserHasTheSettingsNextToTheProgram;
    // A check that fails counts, and so does an exception the self-test did
    // not raise
    procedure TestTheSelfTestCountsWhatFailed;
    procedure TestTheSelfTestChecksAModelThatCannotBeOpenedAtStart;
    procedure TestTheSelfTestChecksTheReportOfAnException;
  end;

implementation

uses
  SysUtils,
  Classes,
  BoldModelEditorSettings,
  BoldModelEditorCommands,
  ModelEditorTestSupport;

const
  cInvoicing = 'examples/Compound/Invoicing/Model/Invoicing.bld';

{ TTestBoldModelEditorClient }

procedure TTestBoldModelEditorClient.TearDown;
begin
  FreeAndNil(FClient);
  inherited;
end;

procedure TTestBoldModelEditorClient.HandleException(Sender: TObject);
begin
  FClient.SelfTest.HandleException(Sender, ExceptObject as Exception);
end;

procedure TTestBoldModelEditorClient.TestTheClientOfASelfTestHasAFolderOfItsOwn;
var
  Folder: string;
  Lines: TStringList;
begin
  FClient := TModelEditorClient.Create(nil, True);
  Assert.AreEqual('', FClient.Settings.FileName, 'no settings file');
  Assert.IsTrue(FClient.Script <> nil, 'dialogs that answer without a window');
  Assert.IsTrue(FClient.SelfTest <> nil, 'a self-test');
  Folder := FClient.SelfTest.Folder;
  Assert.IsTrue(DirectoryExists(Folder), 'its temporary folder');
  Assert.AreEqual(Folder, FClient.Script.Folder, 'where the dialogs save and generate');
  FClient.SelfTest.UseOwnSettings;
  Assert.AreEqual(IncludeTrailingPathDelimiter(Folder) + 'BoldDraft.ini', FClient.Settings.FileName,
    'the settings in the folder');
  Assert.AreSame(FClient.Settings, FClient.Commands.Settings, 'for the commands too');
  Assert.IsTrue(FClient.Settings.OpenFavoriteAtStart, 'with the model opened at start');
  // What the self-test leaves in the folder, also in a folder of its own
  ForceDirectories(IncludeTrailingPathDelimiter(Folder) + 'Code');
  Lines := TStringList.Create;
  try
    Lines.Add('unit Code;');
    Lines.SaveToFile(IncludeTrailingPathDelimiter(Folder) + 'Code' + PathDelim + 'Code.pas');
  finally
    Lines.Free;
  end;
  FreeAndNil(FClient);
  Assert.IsFalse(DirectoryExists(Folder), 'the folder goes with the client');
end;

procedure TTestBoldModelEditorClient.TestTheClientOfAUserHasTheSettingsNextToTheProgram;
var
  Dialogs: TModelEditorScriptedDialogs;
begin
  // The form's dialogs, here scripted ones
  Dialogs := TModelEditorScriptedDialogs.Create;
  try
    FClient := TModelEditorClient.Create(Dialogs, False);
    Assert.AreEqual(ModelEditorSettingsFile, FClient.Settings.FileName, 'BoldDraft.ini next to the program');
    Assert.IsTrue(FClient.Script = nil, 'no scripted dialogs of its own');
    Assert.IsTrue(FClient.SelfTest = nil, 'no self-test');
    // Before the dialogs, which the commands hold
    FreeAndNil(FClient);
  finally
    Dialogs.Free;
  end;
end;

procedure TTestBoldModelEditorClient.TestTheSelfTestCountsWhatFailed;
begin
  FClient := TModelEditorClient.Create(nil, True);
  FClient.SelfTest.Check('a check that passes', True, '');
  FClient.SelfTest.Check('a check that fails', False, '');
  Assert.AreEqual(1, FClient.SelfTest.Failures, 'the check that failed');
  // An exception the self-test did not raise, as the event loop gives it
  try
    raise Exception.Create('not raised on purpose');
  except
    HandleException(Self);
  end;
  Assert.AreEqual(2, FClient.SelfTest.Finish, 'and the last check, for the exception');
end;

procedure TTestBoldModelEditorClient.TestTheSelfTestChecksAModelThatCannotBeOpenedAtStart;
begin
  FClient := TModelEditorClient.Create(nil, True);
  FClient.Data.Open(RepositoryFile(cInvoicing));
  FClient.SelfTest.CheckBrokenStartModel(HandleException);
  Assert.AreEqual(0, FClient.SelfTest.Failures, 'its three checks pass');
  Assert.AreEqual(RepositoryFile(cInvoicing), FClient.Data.Document.FileName, 'the model it had');
  Assert.AreEqual(0, FClient.SelfTest.Finish, 'the exception was raised on purpose');
end;

procedure TTestBoldModelEditorClient.TestTheSelfTestChecksTheReportOfAnException;
begin
  // The test programs are built as the clients are: Free Pascal's with line
  // information (-gl), Delphi's without Stacker
  FClient := TModelEditorClient.Create(nil, True);
  FClient.SelfTest.CheckExceptionReport;
  Assert.AreEqual(0, FClient.SelfTest.Failures, 'the report gives where it was raised');
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorClient);

end.
