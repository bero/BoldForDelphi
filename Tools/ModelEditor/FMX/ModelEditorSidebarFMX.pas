unit ModelEditorSidebarFMX;

{ The sidebar of the FMX client (#147): a button for each of its commands,
  an icon without text, whose hint is the command's name. A button runs its
  action and follows it as the menu does: enabled while the action is. The
  icons are Microsoft's Fluent UI System Icons
  (../Core/BoldModelEditorIcons.pas), each in a colour of its own, in the
  shade for the style: the lighter one when the style gives a button light
  text, the dark style, else the darker one. Settings has the colour of the
  text, as TBoldNavigatorFMX's glyphs have. }

interface

uses
  System.Classes,
  FMX.Types,
  FMX.Graphics,
  FMX.Controls,
  FMX.StdCtrls,
  FMX.Objects,
  FMX.ActnList,
  BoldModelEditorIcons;

type
  { A button of the sidebar. FMX gives a button its action's text when the
    action is set, in ActionChange (TTextControl); this button keeps no text
    and takes the command's name as its hint there. The action's Enabled
    and Visible reach it later through the action link, which does not call
    ActionChange again. Drawn as the style's ordinary button, the one of
    a TButton, which has a frame in every style: Windows' own style draws
    a speed button flat, with a frame only under the mouse, so the icons
    stood on the bare window there, where GNOME's style framed them.
    Not in the Tab order, as a TSpeedButton is not: the menu and the
    shortcuts serve the keyboard. }
  TModelEditorSideButtonFMX = class(TSpeedButton)
  private
    FIcon: TModelEditorIcon;
    FGlyph: TPath;
  protected
    procedure ActionChange(Sender: TBasicAction; CheckDefaults: Boolean); override;
    procedure ApplyStyle; override;
    function GetDefaultStyleLookupName: string; override;
  public
    constructor CreateIcon(AOwner: TComponent; AIcon: TModelEditorIcon);
    property Icon: TModelEditorIcon read FIcon;
    property Glyph: TPath read FGlyph;
  end;

const
  { The side of a sidebar button, and the room around it }
  cModelEditorSideButtonSize = 40;
  cModelEditorSideButtonMargin = 4;

{ A button for AAction with AIcon on AParent, the AIndex'th from its top,
  counted from 0 }
function AddModelEditorSideButton(AParent: TControl; AAction: TCustomAction; AIcon: TModelEditorIcon;
  AIndex: Integer): TModelEditorSideButtonFMX;

implementation

{ TModelEditorSideButtonFMX }

constructor TModelEditorSideButtonFMX.CreateIcon(AOwner: TComponent; AIcon: TModelEditorIcon);
begin
  inherited Create(AOwner);
  FIcon := AIcon;
  Stored := False;
  ShowHint := True;
  FGlyph := TPath.Create(Self);
  FGlyph.Parent := Self;
  FGlyph.Width := cModelEditorIconSize;
  FGlyph.Height := cModelEditorIconSize;
  FGlyph.Align := TAlignLayout.Center;
  FGlyph.HitTest := False;
  FGlyph.Locked := True;
  FGlyph.Stored := False;
  // Microsoft's box of 24 by 24 as it is: every icon at the same scale
  FGlyph.WrapMode := TPathWrapMode.Original;
  FGlyph.Stroke.Kind := TBrushKind.None;
  FGlyph.Data.Data := ModelEditorIconPath(AIcon);
end;

procedure TModelEditorSideButtonFMX.ActionChange(Sender: TBasicAction; CheckDefaults: Boolean);
begin
  inherited;
  if Sender is TCustomAction then
  begin
    Hint := ModelEditorCommandName(TCustomAction(Sender).Text);
    Text := '';
  end;
end;

function TModelEditorSideButtonFMX.GetDefaultStyleLookupName: string;
begin
  Result := 'buttonstyle';
end;

procedure TModelEditorSideButtonFMX.ApplyStyle;
begin
  inherited;
  // The icon's colour, in the shade for the colour the style gives a
  // button's text
  FGlyph.Fill.Color := ModelEditorIconColor(FIcon, ResultingTextSettings.FontColor);
end;

function AddModelEditorSideButton(AParent: TControl; AAction: TCustomAction; AIcon: TModelEditorIcon;
  AIndex: Integer): TModelEditorSideButtonFMX;
begin
  Result := TModelEditorSideButtonFMX.CreateIcon(AParent, AIcon);
  Result.Parent := AParent;
  Result.SetBounds(cModelEditorSideButtonMargin,
    cModelEditorSideButtonMargin + AIndex * (cModelEditorSideButtonSize + cModelEditorSideButtonMargin),
    cModelEditorSideButtonSize, cModelEditorSideButtonSize);
  Result.Action := AAction;
end;

end.
