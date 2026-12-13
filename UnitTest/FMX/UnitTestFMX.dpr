program UnitTestFMX;

{ DUnitX runner for the tests of Bold's FMX controls (#140): a console
  program with FMX and without the VCL (BOLD_NO_VCL), for Win64 and Linux64.
  The controls are tested through their models and are never shown. The
  framework-neutral parts under them are tested in UnitTest and in the Free
  Pascal suite. The run writes dunitx-results.xml next to the exe and returns
  a non-zero exit code when a test fails.

  Usage: UnitTestFMX [--run:Test.BoldGridFMX.] [--consolemode:Quiet|Verbose]
                     [--exit:Pause] }

{$APPTYPE CONSOLE}

{$STRONGLINKTYPES ON}

{$R *.res}

uses
  System.SysUtils,
  // FMX's platform services, which the controls ask for when they are made
  FMX.Forms,
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  DUnitX.TestFramework,
  BoldTestFramework in '..\Code\Common\BoldTestFramework.pas',
  TestModel1 in '..\Code\Main\TestModel1.pas',
  jehoBCBoldTest in '..\Code\ObjectSpace\jehoBCBoldTest.pas',
  jehoBoldTestDataModule in '..\Code\ObjectSpace\jehoBoldTestDataModule.pas',
  BoldGridCore in '..\..\Source\BoldAwareGUI\ControlPacks\boldgridcore.pas',
  BoldGridFMX in '..\..\Source\BoldAwareGUI\BoldControls\FMX\boldgridfmx.pas',
  BoldNavigatorCore in '..\..\Source\BoldAwareGUI\ControlPacks\boldnavigatorcore.pas',
  BoldNavigatorFMX in '..\..\Source\BoldAwareGUI\BoldControls\FMX\boldnavigatorfmx.pas',
  BoldStyleFMX in '..\..\Source\Common\UtilsGUI\boldstylefmx.pas',
  Test.BoldGridFMX in 'Test.BoldGridFMX.pas',
  Test.BoldNavigatorFMX in 'Test.BoldNavigatorFMX.pas',
  Test.BoldStyleFMX in 'Test.BoldStyleFMX.pas';

var
  Runner: ITestRunner;
  Results: IRunResults;
  Logger: ITestLogger;
  NUnitLogger: ITestLogger;

begin
  try
    TDUnitX.CheckCommandLine;
    Runner := TDUnitX.CreateRunner;
    Runner.UseRTTI := True;

    if TDUnitX.Options.ConsoleMode <> TDunitXConsoleMode.Off then
    begin
      Logger := TDUnitXConsoleLogger.Create(TDUnitX.Options.ConsoleMode = TDunitXConsoleMode.Quiet);
      Runner.AddLogger(Logger);
    end;

    NUnitLogger := TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile);
    Runner.AddLogger(NUnitLogger);
    Results := Runner.Execute;
    if not Results.AllPassed then
      System.ExitCode := EXIT_ERRORS;

    if TDUnitX.Options.ExitBehavior <> TDUnitXExitBehavior.Continue then
    begin
      System.Write('Done.. press <Enter> key to quit.');
      System.Readln;
    end;
  except
    on E: Exception do
    begin
      System.Writeln(E.ClassName, ': ', E.Message);
      System.ExitCode := 1;
    end;
  end;
end.
