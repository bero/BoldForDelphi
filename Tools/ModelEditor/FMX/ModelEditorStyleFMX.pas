unit ModelEditorStyleFMX;

{ The style of BoldDraft's FMX client (#147), chosen in File > Settings:
  light, the platform's own style (on Linux FmxLinux's GNOME style, see
  BoldStyleFMX), or dark, Delphi's AquaGraphite style with its blues made
  mild, lighter and less saturated, as Roland chose them
  (BoldModelEditorStyleColors): the program reads the style text out of
  its resource, changes the colours in memory and loads the result.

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
  program starts with the light style. Raises EResNotFound when the program
  has no dark style. }
procedure ApplyModelEditorStyle(AStyle: TModelEditorStyle);

{ The style the program has }
function ModelEditorStyle: TModelEditorStyle;

const
  { The resource that holds the dark style }
  cModelEditorDarkStyle = 'BOLDDRAFTDARK';

implementation

uses
  System.SysUtils,
  System.Classes,
  System.Types,
  FMX.Styles,
  BoldStyleFMX,
  BoldModelEditorStyleColors;

var
  CurrentStyle: TModelEditorStyle = msLight;

{ AquaGraphite from the resource, its blues mild }
procedure SetDarkStyle;
var
  Resource: TResourceStream;
  Text: TBytes;
  Stream: TBytesStream;
begin
  Resource := TResourceStream.Create(HInstance, cModelEditorDarkStyle, RT_RCDATA);
  try
    SetLength(Text, Resource.Size);
    if Length(Text) > 0 then
      Resource.ReadBuffer(Text[0], Length(Text));
  finally
    Resource.Free;
  end;
  ModelEditorMildBlueStyle(Text);
  Stream := TBytesStream.Create(Text);
  try
    // TStyleManager owns the style from here
    TStyleManager.SetStyle(TStyleStreaming.LoadFromStream(Stream));
  finally
    Stream.Free;
  end;
end;

procedure ApplyModelEditorStyle(AStyle: TModelEditorStyle);
begin
  if AStyle = CurrentStyle then
    Exit;
  case AStyle of
    msLight:
      BoldRestoreDefaultStyleFMX;
    msDark:
      SetDarkStyle;
  end;
  CurrentStyle := AStyle;
end;

function ModelEditorStyle: TModelEditorStyle;
begin
  Result := CurrentStyle;
end;

end.
