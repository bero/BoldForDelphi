unit Test.BoldStyleFMX;

{ DUnitX tests for BoldStyleFMX: after a style of the program's own,
  BoldRestoreDefaultStyleFMX gives back the style the program had at start
  (#147). On Windows that is the platform's style, on Linux the GNOME style
  BoldStyleFMX chose at start. The test's own style is a layout with a name
  of its own; no control is styled with it. }

interface

uses
  BoldTestFramework;

type
  [Category('FMX')]
  TTestBoldStyleFMX = class(TBoldTestCase)
  published
    procedure TestRestoreGivesTheStartStyleBack;
  end;

implementation

uses
  System.SysUtils,
  FMX.Types,
  FMX.Layouts,
  FMX.Styles,
  BoldStyleFMX;

const
  cOwnStyle = 'BoldStyleFMXTestStyle';

function ActiveStyleName: string;
var
  Style: TFmxObject;
begin
  Style := TStyleManager.ActiveStyle(nil);
  if Style = nil then
    Result := '(none)'
  else
    Result := Style.StyleName;
end;

procedure TTestBoldStyleFMX.TestRestoreGivesTheStartStyleBack;
var
  Start: string;
  Own: TLayout;
begin
  Start := ActiveStyleName;
  Assert.AreNotEqual(cOwnStyle, Start, 'the start style is not the test''s');
  Own := TLayout.Create(nil);
  Own.StyleName := cOwnStyle;
  // TStyleManager owns it from here and frees it when the style changes
  TStyleManager.SetStyle(Own);
  try
    Assert.AreEqual(cOwnStyle, ActiveStyleName, 'the test''s style is active');
  finally
    BoldRestoreDefaultStyleFMX;
  end;
  Assert.AreEqual(Start, ActiveStyleName, 'the start style again');
end;

initialization
  BoldRegisterTest(TTestBoldStyleFMX);

end.
