{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit Test.BoldModelEditorSettings;

{ Tests of BoldDraft's settings (#128): the favorite model and whether it is
  opened at start, kept in BoldDraft.ini next to the program, and which model
  a client opens when it starts. The same source for the Delphi (DUnitX) and
  the Free Pascal (FPCUnit) test programs. The tests write their ini files
  into a temporary folder, never next to the test program. }

interface

uses
  BoldTestFramework,
  BoldModelEditorSettings;

type
  TTestBoldModelEditorSettings = class(TBoldTestCase)
  private
    FTempFolder: string;
    FSettings: TModelEditorSettings;
    function TempFile(const AName: string): string;
    procedure CreateFile(const AFileName: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // A file that is not there gives the defaults: no favorite model, not
    // opened at start, the light style
    procedure TestNoFileGivesTheDefaults;
    // What Save writes Load reads back, a path with a character that no ANSI
    // code page has among it
    procedure TestSaveThenLoadGivesTheSettingsBack;
    // The file is the ini file the README shows, in UTF-8
    procedure TestTheFileHasTheFavoriteSection;
    // The style by its name in the file, case ignored; a name BoldDraft does
    // not know gives the light style (#147)
    procedure TestTheStyleIsReadByItsName;
    // The model a client opens when it starts
    procedure TestTheCommandLineModelComesFirst;
    procedure TestTheFavoriteIsOpenedAtStartWhenChecked;
    procedure TestTheFavoriteIsNotOpenedAtStartWhenNotChecked;
    procedure TestNoFavoriteOpensNothing;
    procedure TestAMissingFavoriteIsNamedNotOpened;
    // BoldDraft.ini in the folder of the program
    procedure TestTheSettingsFileIsNextToTheProgram;
    // Where the file dialog of the settings dialog starts: a pasted folder,
    // with or without a delimiter at its end, the folder of a file, or the
    // model that is open
    procedure TestTheFileDialogStartsInAPastedFolder;
    procedure TestTheFileDialogStartsAtAFile;
    procedure TestTheFileDialogStartsAtTheOpenModel;
  end;

implementation

uses
  SysUtils,
  Classes,
  ModelEditorTestSupport;

const
  // A path with a Greek capital omega, which no ANSI code page of western
  // Windows has, and an a with diaeresis
  cOmega = #$03A9;
  cADiaeresis = #$00E4;

{ TTestBoldModelEditorSettings }

procedure TTestBoldModelEditorSettings.SetUp;
begin
  inherited;
  FTempFolder := NewTempFolder('BoldModelEditorSettings');
  FSettings := TModelEditorSettings.Create(TempFile('BoldDraft.ini'));
end;

procedure TTestBoldModelEditorSettings.TearDown;
begin
  FreeAndNil(FSettings);
  DeleteFolder(FTempFolder);
  inherited;
end;

function TTestBoldModelEditorSettings.TempFile(const AName: string): string;
begin
  Result := IncludeTrailingPathDelimiter(FTempFolder) + AName;
end;

procedure TTestBoldModelEditorSettings.CreateFile(const AFileName: string);
var
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  try
    Lines.Add('a model');
    Lines.SaveToFile(AFileName);
  finally
    Lines.Free;
  end;
end;

procedure TTestBoldModelEditorSettings.TestNoFileGivesTheDefaults;
begin
  FSettings.FavoriteModel := 'Before.bld';
  FSettings.OpenFavoriteAtStart := True;
  FSettings.Style := msDark;
  FSettings.Load;
  Assert.AreEqual('', FSettings.FavoriteModel, 'no favorite model');
  Assert.IsFalse(FSettings.OpenFavoriteAtStart, 'not opened at start');
  Assert.IsTrue(FSettings.Style = msLight, 'the light style');
end;

procedure TTestBoldModelEditorSettings.TestSaveThenLoadGivesTheSettingsBack;
var
  Path: string;
  Loaded: TModelEditorSettings;
begin
  Path := TempFile('Mod' + cOmega + 'ell' + PathDelim + 'Fl' + cADiaeresis + 'kt.bld');
  FSettings.FavoriteModel := Path;
  FSettings.OpenFavoriteAtStart := True;
  FSettings.Style := msDark;
  FSettings.Save;
  Loaded := TModelEditorSettings.Create(FSettings.FileName);
  try
    Loaded.Load;
    Assert.AreEqual(Path, Loaded.FavoriteModel, 'the favorite model');
    Assert.IsTrue(Loaded.OpenFavoriteAtStart, 'opened at start');
    Assert.IsTrue(Loaded.Style = msDark, 'the dark style');
    Loaded.OpenFavoriteAtStart := False;
    Loaded.Save;
  finally
    Loaded.Free;
  end;
  FSettings.Load;
  Assert.AreEqual(Path, FSettings.FavoriteModel, 'the favorite model stays');
  Assert.IsFalse(FSettings.OpenFavoriteAtStart, 'no longer opened at start');
end;

procedure TTestBoldModelEditorSettings.TestTheFileHasTheFavoriteSection;
var
  Path, Text: string;
begin
  Path := TempFile('Mod' + cOmega + 'ell.bld');
  FSettings.FavoriteModel := Path;
  FSettings.OpenFavoriteAtStart := True;
  FSettings.Save;
  // TextOf reads the file as UTF-8
  Text := TextOf(FSettings.FileName);
  Assert.Contains(Text, '[Favorite]', Text);
  Assert.Contains(Text, 'Model=' + Path, Text);
  Assert.Contains(Text, 'OpenAtStart=1', Text);
  Assert.Contains(Text, '[Appearance]', Text);
  Assert.Contains(Text, 'Style=Light', Text);
end;

procedure TTestBoldModelEditorSettings.TestTheStyleIsReadByItsName;

  function StyleIn(const ALine: string): TModelEditorStyle;
  var
    Lines: TStringList;
  begin
    Lines := TStringList.Create;
    try
      Lines.Add('[Appearance]');
      Lines.Add(ALine);
      Lines.SaveToFile(FSettings.FileName);
    finally
      Lines.Free;
    end;
    FSettings.Load;
    Result := FSettings.Style;
  end;

begin
  Assert.IsTrue(StyleIn('Style=Dark') = msDark, 'Dark');
  Assert.IsTrue(StyleIn('Style=dark') = msDark, 'dark, case ignored');
  Assert.IsTrue(StyleIn('Style=Light') = msLight, 'Light');
  Assert.IsTrue(StyleIn('Style=Blue') = msLight, 'a style BoldDraft does not know');
end;

procedure TTestBoldModelEditorSettings.TestTheCommandLineModelComesFirst;
var
  Missing: string;
begin
  FSettings.FavoriteModel := TempFile('Favorite.bld');
  CreateFile(FSettings.FavoriteModel);
  FSettings.OpenFavoriteAtStart := True;
  Assert.AreEqual(TempFile('Other.bld'), FSettings.ModelAtStart(TempFile('Other.bld'), Missing));
  Assert.AreEqual('', Missing, 'nothing missing');
end;

procedure TTestBoldModelEditorSettings.TestTheFavoriteIsOpenedAtStartWhenChecked;
var
  Missing: string;
begin
  FSettings.FavoriteModel := TempFile('Favorite.bld');
  CreateFile(FSettings.FavoriteModel);
  FSettings.OpenFavoriteAtStart := True;
  Assert.AreEqual(TempFile('Favorite.bld'), FSettings.ModelAtStart('', Missing));
  Assert.AreEqual('', Missing, 'nothing missing');
end;

procedure TTestBoldModelEditorSettings.TestTheFavoriteIsNotOpenedAtStartWhenNotChecked;
var
  Missing: string;
begin
  FSettings.FavoriteModel := TempFile('Favorite.bld');
  CreateFile(FSettings.FavoriteModel);
  FSettings.OpenFavoriteAtStart := False;
  Assert.AreEqual('', FSettings.ModelAtStart('', Missing));
  Assert.AreEqual('', Missing, 'nothing missing');
end;

procedure TTestBoldModelEditorSettings.TestNoFavoriteOpensNothing;
var
  Missing: string;
begin
  FSettings.FavoriteModel := '';
  FSettings.OpenFavoriteAtStart := True;
  Assert.AreEqual('', FSettings.ModelAtStart('', Missing));
  Assert.AreEqual('', Missing, 'nothing missing');
end;

procedure TTestBoldModelEditorSettings.TestAMissingFavoriteIsNamedNotOpened;
var
  Missing: string;
begin
  FSettings.FavoriteModel := TempFile('Gone.bld');
  FSettings.OpenFavoriteAtStart := True;
  Assert.AreEqual('', FSettings.ModelAtStart('', Missing), 'nothing opened');
  Assert.AreEqual(TempFile('Gone.bld'), Missing, 'the missing favorite');
end;

procedure TTestBoldModelEditorSettings.TestTheSettingsFileIsNextToTheProgram;
begin
  Assert.AreEqual('BoldDraft.ini', ExtractFileName(ModelEditorSettingsFile));
  Assert.AreEqual(ExtractFilePath(ExpandFileName(ParamStr(0))), ExtractFilePath(ModelEditorSettingsFile));
end;

procedure TTestBoldModelEditorSettings.TestTheFileDialogStartsInAPastedFolder;
var
  Folder, FileName: string;
begin
  ModelEditorBrowseStart(FTempFolder, TempFile('Open.bld'), Folder, FileName);
  Assert.AreEqual(IncludeTrailingPathDelimiter(FTempFolder), Folder, 'without a delimiter at its end');
  Assert.AreEqual('', FileName, 'no file name');
  ModelEditorBrowseStart('  ' + IncludeTrailingPathDelimiter(FTempFolder) + ' ', '', Folder, FileName);
  Assert.AreEqual(IncludeTrailingPathDelimiter(FTempFolder), Folder, 'with one, and spaces around it');
  Assert.AreEqual('', FileName, 'no file name either');
end;

procedure TTestBoldModelEditorSettings.TestTheFileDialogStartsAtAFile;
var
  Folder, FileName: string;
begin
  // The file need not be there
  ModelEditorBrowseStart(TempFile('Invoicing.bld'), TempFile('Open.bld'), Folder, FileName);
  Assert.AreEqual(IncludeTrailingPathDelimiter(FTempFolder), Folder);
  Assert.AreEqual('Invoicing.bld', FileName);
end;

procedure TTestBoldModelEditorSettings.TestTheFileDialogStartsAtTheOpenModel;
var
  Folder, FileName: string;
begin
  ModelEditorBrowseStart('', TempFile('Open.bld'), Folder, FileName);
  Assert.AreEqual(IncludeTrailingPathDelimiter(FTempFolder), Folder, 'the folder of the open model');
  Assert.AreEqual('Open.bld', FileName, 'and its name');
  ModelEditorBrowseStart(' ', '', Folder, FileName);
  Assert.AreEqual('', Folder, 'no model open: no folder');
  Assert.AreEqual('', FileName, 'and no file name');
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorSettings);

end.
