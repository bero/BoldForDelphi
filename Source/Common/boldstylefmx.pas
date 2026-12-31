{ Global compiler directives }
{$include bold.inc}
unit BoldStyleFMX;

{ The style of a Bold FMX program on Linux. FmxLinux links two styles into
  every Linux program, 'ubuntustyle' and 'gnomestyle' (FMX.Controls.Linux),
  and chooses the Ubuntu style when the session is Ubuntu's
  (XDG_SESSION_DESKTOP=ubuntu), the GNOME style otherwise. The Ubuntu style
  selects a row in a salmon pink; the GNOME style in blue, as on Windows.
  Naming this unit in a program's uses clause gives the program the GNOME
  style on Linux on every desktop; a program that wants FmxLinux's choice
  does not name it. The unit also keeps FmxLinux's choice when
  FmuxSupportsGnomeStyle is False at its initialization, which only a unit
  initialized before it can see to: a program's main block runs after every
  initialization. On Windows the unit does nothing at start.

  A program that sets a style of its own and later goes back (BoldDraft's
  dark style, #147) calls BoldRestoreDefaultStyleFMX: TStyleManager.SetStyle
  with nil reloads the style under FmxLinux's name, which is FmxLinux's
  choice again, so on Linux it loads the GNOME style once more.

  FmxLinux's choice cannot be replaced: TStyleManager keeps the first
  selection registered for a platform. TrySetStyleFromResource loads the
  GNOME style instead, under the name FmxLinux chooses, before the first
  form takes its style. It needs FMX.Platform (the device behaviour) and
  FMX.Controls.Linux (the two styles and FmxLinux's selection) initialized
  first, so the unit uses both. }

interface

{ Gives the program the style it had at start again, after a style of its
  own: the platform's style on Windows; on Linux the GNOME style, or
  FmxLinux's choice when the unit kept it at start }
procedure BoldRestoreDefaultStyleFMX;

implementation

uses
  {$IFDEF LINUX}
  FMX.Platform,
  FMX.Controls.Linux,
  {$ENDIF}
  FMX.Styles;

{$IFDEF LINUX}
var
  // Whether the unit chose the GNOME style at start
  GnomeStyleChosen: Boolean = False;
{$ENDIF}

procedure BoldRestoreDefaultStyleFMX;
begin
  {$IFDEF LINUX}
  if GnomeStyleChosen then
    TStyleManager.TrySetStyleFromResource('gnomestyle')
  else
  {$ENDIF}
    TStyleManager.SetStyle(nil);
end;

{$IFDEF LINUX}
initialization
  GnomeStyleChosen := FmuxSupportsGnomeStyle;
  if GnomeStyleChosen then
    TStyleManager.TrySetStyleFromResource('gnomestyle');
{$ENDIF}

end.
