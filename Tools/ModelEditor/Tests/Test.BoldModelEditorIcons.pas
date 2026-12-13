{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit Test.BoldModelEditorIcons;

{ Tests of the icons of BoldDraft's sidebar and the names its hints give the
  commands (#147). The same source for the Delphi (DUnitX) and the Free
  Pascal (FPCUnit) test programs. }

interface

uses
  BoldTestFramework;

type
  TTestBoldModelEditorIcons = class(TBoldTestCase)
  published
    // Every icon has a path that is whole: one figure or more, each begun
    // with a move and closed, in the commands and numbers Microsoft uses
    procedure TestEveryIconHasAWholePath;
    // The caption without the access key's '&' and without '...'
    procedure TestTheNameOfACommand;
    // The darker shade with dark text, the lighter with light text;
    // Settings in the text's colour
    procedure TestTheColourOfAnIcon;
  end;

implementation

uses
  SysUtils,
  BoldModelEditorIcons;

procedure TTestBoldModelEditorIcons.TestEveryIconHasAWholePath;
const
  cAllowed = 'MLHVCZ0123456789.- ';
var
  Icon: TModelEditorIcon;
  Path: string;
  i: Integer;
begin
  for Icon := Low(TModelEditorIcon) to High(TModelEditorIcon) do
  begin
    Path := ModelEditorIconPath(Icon);
    Assert.IsTrue(Length(Path) > 100, 'long enough ' + IntToStr(Ord(Icon)));
    Assert.AreEqual('M', Path[1], 'begins with a move ' + IntToStr(Ord(Icon)));
    Assert.AreEqual('Z', Path[Length(Path)], 'ends closed ' + IntToStr(Ord(Icon)));
    for i := 1 to Length(Path) do
      Assert.IsTrue(Pos(Path[i], cAllowed) > 0, Format('icon %d, character %d: %s', [Ord(Icon), i, Path[i]]));
  end;
end;

procedure TTestBoldModelEditorIcons.TestTheNameOfACommand;
begin
  Assert.AreEqual('New', ModelEditorCommandName('&New'));
  Assert.AreEqual('Open', ModelEditorCommandName('&Open...'));
  Assert.AreEqual('Save as', ModelEditorCommandName('Save &as...'));
  Assert.AreEqual('Settings', ModelEditorCommandName('Sett&ings...'));
  Assert.AreEqual('Check consistency', ModelEditorCommandName('Check consistency'));
  Assert.AreEqual('Tom & Jerry', ModelEditorCommandName('&Tom && Jerry'));
  Assert.AreEqual('', ModelEditorCommandName('...'));
end;

procedure TTestBoldModelEditorIcons.TestTheColourOfAnIcon;
begin
  // Black text: a light style
  Assert.AreEqual(IntToHex($FF2E7D32, 8), IntToHex(ModelEditorIconColor(icNew, $FF000000), 8), 'New, light');
  Assert.AreEqual(IntToHex($FFB7791F, 8), IntToHex(ModelEditorIconColor(icOpen, $FF000000), 8), 'Open, light');
  Assert.AreEqual(IntToHex($FFC62828, 8), IntToHex(ModelEditorIconColor(icExit, $FF000000), 8), 'Exit, light');
  Assert.AreEqual(IntToHex($FF000000, 8), IntToHex(ModelEditorIconColor(icSettings, $FF000000), 8),
    'Settings, light');
  // AquaGraphite's text, light grey: a dark style
  Assert.AreEqual(IntToHex($FF86C98E, 8), IntToHex(ModelEditorIconColor(icNew, $FFE0E0E0), 8), 'New, dark');
  Assert.AreEqual(IntToHex($FFE89090, 8), IntToHex(ModelEditorIconColor(icExit, $FFE0E0E0), 8), 'Exit, dark');
  Assert.AreEqual(IntToHex($FFE0E0E0, 8), IntToHex(ModelEditorIconColor(icSettings, $FFE0E0E0), 8),
    'Settings, dark');
  // A dark grey text is still a light style
  Assert.AreEqual(IntToHex($FF1F6FB2, 8), IntToHex(ModelEditorIconColor(icSave, $FF333333), 8), 'Save, grey');
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorIcons);

end.
