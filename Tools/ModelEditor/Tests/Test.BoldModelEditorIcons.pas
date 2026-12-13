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

initialization
  BoldRegisterTest(TTestBoldModelEditorIcons);

end.
