unit TestVclExceptionReporter;

{ The VCL gives an exception from a TTimer's OnTimer to
  Application.HandleException, which without an OnException shows a message
  box and waits. Listed last in UnitTest.dpr, so that the VCL is already
  initialized by the units before it: naming Vcl.Forms in an earlier unit
  (TestRunner is the first) would finalize Application after BoldBase. }

interface

implementation

{$IFDEF MSWINDOWS}
uses
  System.SysUtils,
  Vcl.Forms,
  DUnitX.TestFramework;

type
  TApplicationExceptionReporter = class
  public
    class procedure Report(Sender: TObject; E: Exception);
  end;

class procedure TApplicationExceptionReporter.Report(Sender: TObject; E: Exception);
begin
  System.Writeln(ErrOutput, 'Application.HandleException: ', E.ClassName, ': ', E.Message);
  System.ExitCode := EXIT_ERRORS;
end;

initialization
  Application.OnException := TApplicationExceptionReporter.Report;
{$ENDIF}
end.
