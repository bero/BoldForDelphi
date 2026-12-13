unit ModelEditorStyleFMX;

{ The style of BoldDraft's FMX client (#147), chosen in File > Settings:
  light, the platform's own style (on Linux FmxLinux's GNOME style, see
  BoldStyleFMX), or dark, Delphi's AquaGraphite style.

  The build puts AquaGraphite into the program as the resource
  BOLDDRAFTDARK, from the Redist folder of the Delphi that builds it: an
  RcItem in BoldDraftFMX.dproj, linked by the directive $R *.dres in
  BoldDraftFMX.dpr. Delphi's licence lets a program ship Delphi's styles in
  its executable, not as source, so the repository has no copy of the
  style, and the BoldDraftFMX.dres the build makes must never be committed
  (.gitignore keeps it out). A Delphi without the file fails the build; a
  dpr without that directive builds a program without the style, which the
  self-test finds. }

interface

uses
  BoldModelEditorSettings;

{ Gives the program the style AStyle; nothing when it has it already. The
  program starts with the light style. Raises when the program has no dark
  style. }
procedure ApplyModelEditorStyle(AStyle: TModelEditorStyle);

{ The style the program has }
function ModelEditorStyle: TModelEditorStyle;

const
  { The resource that holds the dark style }
  cModelEditorDarkStyle = 'BOLDDRAFTDARK';

implementation

uses
  System.SysUtils,
  FMX.Styles,
  BoldStyleFMX;

resourcestring
  sNoDarkStyle = 'This BoldDraft has no dark style: its build did not link the resource %s';

var
  CurrentStyle: TModelEditorStyle = msLight;

procedure ApplyModelEditorStyle(AStyle: TModelEditorStyle);
begin
  if AStyle = CurrentStyle then
    Exit;
  case AStyle of
    msLight:
      BoldRestoreDefaultStyleFMX;
    msDark:
      if not TStyleManager.TrySetStyleFromResource(cModelEditorDarkStyle) then
        raise Exception.CreateFmt(sNoDarkStyle, [cModelEditorDarkStyle]);
  end;
  CurrentStyle := AStyle;
end;

function ModelEditorStyle: TModelEditorStyle;
begin
  Result := CurrentStyle;
end;

end.
