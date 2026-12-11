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
  initialization. On Windows the unit does nothing.

  FmxLinux's choice cannot be replaced: TStyleManager keeps the first
  selection registered for a platform. TrySetStyleFromResource loads the
  GNOME style instead, under the name FmxLinux chooses, before the first
  form takes its style. It needs FMX.Platform (the device behaviour) and
  FMX.Controls.Linux (the two styles and FmxLinux's selection) initialized
  first, so the unit uses both. }

interface

implementation

{$IFDEF LINUX}
uses
  FMX.Platform,
  FMX.Styles,
  FMX.Controls.Linux;

initialization
  if FmuxSupportsGnomeStyle then
    TStyleManager.TrySetStyleFromResource('gnomestyle');
{$ENDIF}

end.
