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
  self-test finds.

  On Windows the dark style also gives every window a dark title bar, which
  Windows draws, not the style: the DWM attribute
  DWMWA_USE_IMMERSIVE_DARK_MODE (Windows 10 20H1 and later; an older
  Windows refuses it and keeps the title bar light). FMX makes a form's
  window when it creates the form and makes it again when properties
  change, at the latest when it shows the form; it tells of each window with
  TAfterCreateFormHandle, so the unit sets the attribute on every window
  while the style is dark, a dialog's among them. A window already shown
  repaints its title bar with the attribute only when told to activate or
  deactivate it (WM_NCACTIVATE). On Linux GNOME draws the title bar in its
  own theme. }

interface

uses
  FMX.Forms,
  BoldModelEditorSettings;

{ Gives the program the style AStyle; nothing when it has it already. The
  program starts with the light style. Raises EResNotFound when the program
  has no dark style. }
procedure ApplyModelEditorStyle(AStyle: TModelEditorStyle);

{ The style the program has }
function ModelEditorStyle: TModelEditorStyle;

{ Whether the window of AForm has the dark title bar; False off Windows }
function ModelEditorDarkTitleBar(AForm: TCommonCustomForm): Boolean;

const
  { The resource that holds the dark style }
  cModelEditorDarkStyle = 'BOLDDRAFTDARK';

implementation

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  Winapi.Messages,
  Winapi.Dwmapi,
  System.Messaging,
  FMX.Platform.Win,
  {$ENDIF}
  System.SysUtils,
  System.Classes,
  System.Types,
  FMX.Styles,
  BoldStyleFMX,
  BoldModelEditorStyleColors;

var
  CurrentStyle: TModelEditorStyle = msLight;

{$IFDEF MSWINDOWS}
type
  { Gives each new window the title bar of the style }
  TTitleBarListener = class
  public
    // System.Messaging's TMessage: Winapi.Messages has one too
    procedure FormHandleCreated(const Sender: TObject; const AMessage: System.Messaging.TMessage);
  end;

var
  TitleBarListener: TTitleBarListener;

{ Gives the window of AForm a dark or a light title bar; ARepaint repaints a
  window that is shown. A window without a border (a popup) is left alone. }
procedure SetTitleBar(AForm: TCommonCustomForm; ADark, ARepaint: Boolean);
var
  Wnd: HWND;
  Value: BOOL;
  Active: Boolean;
begin
  if AForm.BorderStyle = TFmxFormBorderStyle.None then
    Exit;
  Wnd := FormToHWND(AForm);
  if Wnd = 0 then
    Exit;
  Value := ADark;
  // An older Windows refuses the attribute: its title bar stays light
  DwmSetWindowAttribute(Wnd, DWMWA_USE_IMMERSIVE_DARK_MODE, @Value, SizeOf(Value));
  if ARepaint and IsWindowVisible(Wnd) then
  begin
    // Deactivated and activated again, ending in the state it has
    Active := GetActiveWindow = Wnd;
    SendMessage(Wnd, WM_NCACTIVATE, WPARAM(Ord(not Active)), 0);
    SendMessage(Wnd, WM_NCACTIVATE, WPARAM(Ord(Active)), 0);
  end;
end;

procedure TTitleBarListener.FormHandleCreated(const Sender: TObject; const AMessage: System.Messaging.TMessage);
begin
  if CurrentStyle = msDark then
    SetTitleBar(TAfterCreateFormHandle(AMessage).Value, True, False);
end;
{$ENDIF}

procedure SetTitleBars(ADark: Boolean);
{$IFDEF MSWINDOWS}
var
  i: Integer;
{$ENDIF}
begin
  {$IFDEF MSWINDOWS}
  for i := 0 to Screen.FormCount - 1 do
    SetTitleBar(Screen.Forms[i], ADark, True);
  {$ENDIF}
end;

function ModelEditorDarkTitleBar(AForm: TCommonCustomForm): Boolean;
{$IFDEF MSWINDOWS}
var
  Wnd: HWND;
  Value: BOOL;
{$ENDIF}
begin
  Result := False;
  {$IFDEF MSWINDOWS}
  Wnd := FormToHWND(AForm);
  Value := False;
  if (Wnd <> 0) and Succeeded(DwmGetWindowAttribute(Wnd, DWMWA_USE_IMMERSIVE_DARK_MODE, @Value, SizeOf(Value))) then
    Result := Value;
  {$ENDIF}
end;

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
  SetTitleBars(AStyle = msDark);
end;

function ModelEditorStyle: TModelEditorStyle;
begin
  Result := CurrentStyle;
end;

{$IFDEF MSWINDOWS}
initialization
  TitleBarListener := TTitleBarListener.Create;
  TMessageManager.DefaultManager.SubscribeToMessage(TAfterCreateFormHandle, TitleBarListener.FormHandleCreated);

finalization
  TMessageManager.DefaultManager.Unsubscribe(TAfterCreateFormHandle, TitleBarListener.FormHandleCreated);
  FreeAndNil(TitleBarListener);
{$ENDIF}
end.
