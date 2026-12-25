# Bold for Delphi - keep UnitTestGUI.dpr's unit list identical to UnitTest.dpr's,
# and UnitTestGUI.dproj's unit search path identical to UnitTest.dproj's
#
# The console runner (UnitTest.dpr) is the source of truth for which test units
# exist. The GUI runner (UnitTestGUI.dpr, TestInsight / DUnitX VCL logger) must
# compile the same units or it silently runs a subset. This script rewrites the
# uses clause of UnitTestGUI.dpr from UnitTest.dpr, swapping the console-only
# TestRunner unit for the GUI logger units and leaving out the other console-only
# units (the FastMM4 line, TestVclExceptionReporter). The program body comes from
# the template below: change it there. Those units need the same folders, so it also copies the unit search path
# of the Base configuration from UnitTest.dproj to UnitTestGUI.dproj; nothing else
# in the dproj changes. The Windows CI workflow runs it with -Check.
#
# USAGE:
#   .\sync_gui_dpr.ps1          # rewrite UnitTestGUI.dpr and UnitTestGUI.dproj where they differ
#   .\sync_gui_dpr.ps1 -Check   # exit 1 if either is out of sync, change nothing

param(
    [switch]$Check
)

$ErrorActionPreference = "Stop"
$ScriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$ConsoleDpr = Join-Path $ScriptDir "UnitTest.dpr"
$GuiDpr = Join-Path $ScriptDir "UnitTestGUI.dpr"

$Utf8Bom = New-Object System.Text.UTF8Encoding($true)
$Console = [System.IO.File]::ReadAllText($ConsoleDpr)

# The uses clause: from the line "uses" up to and including the line that ends with ";"
$m = [regex]::Match($Console, "(?ms)^uses\r?\n(.*?;)\s*\r?\n")
if (-not $m.Success) { throw "uses clause not found in $ConsoleDpr" }
$Units = $m.Groups[1].Value

# Console-only: the FastMM4 line that check_memory.ps1's DebugFastMM4 build puts first
$Units = [regex]::Replace($Units, "(?m)^.*\bBOLD_FASTMM4\b.*\r?\n", "")

# Console-only: TestVclExceptionReporter turns an exception the VCL gives to
# Application.HandleException into a line on ErrOutput and a failing exit code. The
# GUI runner has no console and keeps the VCL's own message box. It is the last unit.
$Units = [regex]::Replace($Units, ",\r?\n\s*TestVclExceptionReporter in '[^']*';", ";")
if ($Units -match "\bTestVclExceptionReporter\b") { throw "expected TestVclExceptionReporter as the last unit of $ConsoleDpr" }

# Console-only entry point -> GUI runner units
$RunnerLine = "  TestRunner in 'Code\Main\TestRunner.pas',"
if ($Units -notmatch [regex]::Escape($RunnerLine)) { throw "expected '$RunnerLine' as the first unit of $ConsoleDpr" }
$GuiUnits = $Units.Replace($RunnerLine, "  Forms,`r`n  DUnitX.Loggers.GUI.VCL,`r`n  DUnitX.TestFramework,")

$Gui = @"
program UnitTestGUI;

{ The uses clause below is generated from UnitTest.dpr by sync_gui_dpr.ps1 -
  edit UnitTest.dpr and rerun the script instead of editing this list. }

{`$STRONGLINKTYPES ON}

uses
$GuiUnits

{`$R *.res}

begin
  // Started by the out-of-process tests of the exception log: raises here
  BoldExceptionLogRunChildWhenAsked;
  ReportMemoryLeaksOnShutdown := True;
  Application.Initialize;
  Application.Title := 'Bold for Delphi Unit Tests';
  Application.CreateForm(TGUIVCLTestRunner, GUIVCLTestRunner);
  Application.Run;
end.
"@
$Gui = $Gui -replace "(?<!\r)\n", "`r`n"

# The unit search path: the DCC_UnitSearchPath of the Base property group of
# UnitTestGUI.dproj is the one of UnitTest.dproj, character for character, as the
# order decides between units of the same name (the stub folders rely on it). The
# configurations that add to it in UnitTest.dproj (DebugUniDAC, DebugFastMM4) have
# no counterpart in UnitTestGUI.dproj.
$ConsoleProj = Join-Path $ScriptDir "UnitTest.dproj"
$GuiProj = Join-Path $ScriptDir "UnitTestGUI.dproj"
$BaseGroup = [regex]::Escape('<PropertyGroup Condition="''$(Base)''!=''''">')
$BaseSearchPath = "(?s)$BaseGroup(?:(?!</PropertyGroup>).)*?<DCC_UnitSearchPath>([^<]*)</DCC_UnitSearchPath>"
$ConsoleProjText = [System.IO.File]::ReadAllText($ConsoleProj)
$GuiProjText = [System.IO.File]::ReadAllText($GuiProj)
$cm = [regex]::Match($ConsoleProjText, $BaseSearchPath)
if (-not $cm.Success) { throw "no DCC_UnitSearchPath in the Base property group of $ConsoleProj" }
$gm = [regex]::Match($GuiProjText, $BaseSearchPath)
if (-not $gm.Success) { throw "no DCC_UnitSearchPath in the Base property group of $GuiProj" }
$GuiPath = $gm.Groups[1]
$NewGuiProjText = $GuiProjText.Substring(0, $GuiPath.Index) + $cm.Groups[1].Value +
    $GuiProjText.Substring($GuiPath.Index + $GuiPath.Length)

$Current = if (Test-Path $GuiDpr) { [System.IO.File]::ReadAllText($GuiDpr) } else { "" }
$OutOfSync = @()
if ($Current -ne $Gui) { $OutOfSync += "UnitTestGUI.dpr (uses clause)" }
if ($GuiProjText -ne $NewGuiProjText) { $OutOfSync += "UnitTestGUI.dproj (unit search path)" }
if ($OutOfSync.Count -eq 0) {
    Write-Host "UnitTestGUI.dpr and UnitTestGUI.dproj are in sync with UnitTest.dpr and UnitTest.dproj" -ForegroundColor Green
    exit 0
}
if ($Check) {
    Write-Host ("OUT OF SYNC with the console runner: " + ($OutOfSync -join ", ") + " - run sync_gui_dpr.ps1") -ForegroundColor Red
    exit 1
}
if ($Current -ne $Gui) {
    [System.IO.File]::WriteAllText($GuiDpr, $Gui, $Utf8Bom)
    $Count = ([regex]::Matches($GuiUnits, "(?m)^\s+[A-Za-z_][\w.]*")).Count
    Write-Host "UnitTestGUI.dpr rewritten: $Count units (from UnitTest.dpr)" -ForegroundColor Green
}
if ($GuiProjText -ne $NewGuiProjText) {
    [System.IO.File]::WriteAllText($GuiProj, $NewGuiProjText, $Utf8Bom)
    Write-Host "UnitTestGUI.dproj rewritten: the unit search path of UnitTest.dproj" -ForegroundColor Green
}
