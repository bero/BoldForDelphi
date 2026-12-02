unit Test.BoldDebugActions;

interface

{$IFDEF MSWINDOWS}
uses
  BoldTestFramework;

type
  // The Log menu actions of BoldDebugActions show Bold's log window. BoldLog.Show
  // reaches only the receivers registered with BoldLog, and the log window
  // (BoldLogHandlerForm) registers itself only when it is first asked for, so the
  // actions must ask for it before they show it. VCL only, like the actions.
  TTestBoldDebugActions = class(TBoldTestCase)
  private
    function LogWindowVisible: Boolean;
    procedure ForgetLogWindow;
  published
    procedure TestLogFormActionShowsTheLogWindow;
    procedure TestLogActionShowsTheLogWindow;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  Forms,
  BoldLogForm,
  BoldLogHandler,
  BoldLogHandlerForm,
  BoldDebugActions;

function TTestBoldDebugActions.LogWindowVisible: Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 0 to Screen.FormCount - 1 do
    if (Screen.Forms[i] is TBoldLogForm) and Screen.Forms[i].Visible then
      Result := True;
end;

// The log window stays registered with BoldLog once it exists; unregister it, so
// that later tests do not log into a hidden form, and so it is freed
procedure TTestBoldDebugActions.ForgetLogWindow;
begin
  BoldLog.UnregisterLogReceiver(BoldLogHandlerForm.BoldLogForm);
end;

procedure TTestBoldDebugActions.TestLogFormActionShowsTheLogWindow;
var
  Action: TBoldLogFormAction;
begin
  Action := TBoldLogFormAction.Create(nil);
  try
    // ExecuteTarget, as the form that holds the action calls it
    Action.ExecuteTarget(nil);
    Assert.IsTrue(LogWindowVisible, 'Log view showed no log window: nothing listened to BoldLog.Show');
    Action.ExecuteTarget(nil);
    Assert.IsFalse(LogWindowVisible, 'Log view a second time hides the log window');
  finally
    Action.Free;
    ForgetLogWindow;
  end;
end;

procedure TTestBoldDebugActions.TestLogActionShowsTheLogWindow;
var
  Action: TBoldLogOCLAction;
begin
  Action := TBoldLogOCLAction.Create(nil);
  try
    Action.ExecuteTarget(nil);
    try
      Assert.IsTrue(LogWindowVisible, 'Toggle OCL logs showed no log window: nothing listened to BoldLog.Show');
    finally
      // Stop logging, so the OCL log handler is nil again for later tests
      Action.ExecuteTarget(nil);
    end;
  finally
    Action.Free;
    ForgetLogWindow;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldDebugActions);

{$ENDIF}

end.
