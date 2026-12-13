{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit BoldModelEditorSettings;

{ The settings of BoldDraft, the standalone model editor (#128), shared by
  its LCL and FMX clients: a favorite model, a model file (.bld) by its full
  path, and whether a client opens it when it starts; and the style of the
  FMX client, light or dark (#147). Each client edits them in its settings
  dialog (File > Settings); the LCL client has no dark style yet and keeps
  the style it finds.

  They are kept in BoldDraft.ini in the folder of the program
  (ModelEditorSettingsFile), so two clients built into one folder share them:

    [Favorite]
    Model=C:\Models\Invoicing.bld
    OpenAtStart=1

    [Appearance]
    Style=Dark

  The file is UTF-8, so that a path keeps any character. Under Free Pascal
  TMemIniFile works on ANSI strings, so that needs the RTL's ANSI strings to
  be UTF-8, as LazUtils makes them in every LCL program (FPCAdds); a program
  without the LCL sets it itself (FPC/ModelEditorTests.lpr). A file that is
  not there, or a key it does not have, gives the default: no favorite
  model, not opened at start, the light style. A style the file names that
  BoldDraft does not know gives the light style too. }

interface

type
  { The style of a client: msLight is the platform's own style }
  TModelEditorStyle = (msLight, msDark);

  TModelEditorSettings = class
  private
    FFileName: string;
    FFavoriteModel: string;
    FOpenFavoriteAtStart: Boolean;
    FStyle: TModelEditorStyle;
  public
    { The settings of the file AFileName, with the defaults until Load reads
      it }
    constructor Create(const AFileName: string);
    { Reads the file; a value it does not have, or a file that is not there,
      gives the default }
    procedure Load;
    { Writes the file; raises when it cannot be written }
    procedure Save;
    { The model a client opens when it starts: ACommandLineModel when the
      command line names one; else the favorite model when it is to be
      opened at start and the file is there; else empty. AMissingFavorite is
      the favorite model that was to be opened but is not there, for the
      client to tell; else empty. }
    function ModelAtStart(const ACommandLineModel: string; out AMissingFavorite: string): string;
    property FileName: string read FFileName;
    { The full path of the favorite model; empty for none }
    property FavoriteModel: string read FFavoriteModel write FFavoriteModel;
    property OpenFavoriteAtStart: Boolean read FOpenFavoriteAtStart write FOpenFavoriteAtStart;
    property Style: TModelEditorStyle read FStyle write FStyle;
  end;

const
  { The names of the styles in the file, never translated }
  cModelEditorStyleNames: array[TModelEditorStyle] of string = ('Light', 'Dark');

{ BoldDraft.ini in the folder of the program }
function ModelEditorSettingsFile: string;

{ Where the file dialog of a client's settings dialog starts. AText is what
  the box for the favorite model holds, typed or pasted: a folder gives that
  folder and no file name, with or without a path delimiter at its end; a
  file gives its folder and its name. When AText is empty, ACurrentModel,
  the model that is open, takes its place; both empty give empty. }
procedure ModelEditorBrowseStart(const AText, ACurrentModel: string; out AFolder, AFileName: string);

implementation

uses
  SysUtils,
  IniFiles;

const
  cSettingsFileName = 'BoldDraft.ini';
  cFavoriteSection = 'Favorite';
  cModelKey = 'Model';
  cOpenAtStartKey = 'OpenAtStart';
  cAppearanceSection = 'Appearance';
  cStyleKey = 'Style';

{ The style the file names, case ignored; msLight for a name it does not
  know }
function StyleOfName(const AName: string): TModelEditorStyle;
var
  Style: TModelEditorStyle;
begin
  Result := msLight;
  for Style := Low(Style) to High(Style) do
    if SameText(AName, cModelEditorStyleNames[Style]) then
      Result := Style;
end;

function ModelEditorSettingsFile: string;
begin
  Result := ExtractFilePath(ExpandFileName(ParamStr(0))) + cSettingsFileName;
end;

procedure ModelEditorBrowseStart(const AText, ACurrentModel: string; out AFolder, AFileName: string);
var
  Path: string;
begin
  Path := Trim(AText);
  if Path = '' then
    Path := ACurrentModel;
  if (Path <> '') and DirectoryExists(Path) then
  begin
    AFolder := IncludeTrailingPathDelimiter(Path);
    AFileName := '';
  end
  else
  begin
    AFolder := ExtractFilePath(Path);
    AFileName := ExtractFileName(Path);
  end;
end;

{ TModelEditorSettings }

constructor TModelEditorSettings.Create(const AFileName: string);
begin
  inherited Create;
  FFileName := AFileName;
end;

procedure TModelEditorSettings.Load;
var
  Ini: TMemIniFile;
begin
  Ini := TMemIniFile.Create(FFileName, TEncoding.UTF8);
  try
    FFavoriteModel := Ini.ReadString(cFavoriteSection, cModelKey, '');
    FOpenFavoriteAtStart := Ini.ReadBool(cFavoriteSection, cOpenAtStartKey, False);
    FStyle := StyleOfName(Ini.ReadString(cAppearanceSection, cStyleKey, ''));
  finally
    Ini.Free;
  end;
end;

procedure TModelEditorSettings.Save;
var
  Ini: TMemIniFile;
begin
  Ini := TMemIniFile.Create(FFileName, TEncoding.UTF8);
  try
    Ini.WriteString(cFavoriteSection, cModelKey, FFavoriteModel);
    Ini.WriteBool(cFavoriteSection, cOpenAtStartKey, FOpenFavoriteAtStart);
    Ini.WriteString(cAppearanceSection, cStyleKey, cModelEditorStyleNames[FStyle]);
    Ini.UpdateFile;
  finally
    Ini.Free;
  end;
end;

function TModelEditorSettings.ModelAtStart(const ACommandLineModel: string; out AMissingFavorite: string): string;
begin
  AMissingFavorite := '';
  if ACommandLineModel <> '' then
    Result := ACommandLineModel
  else if FOpenFavoriteAtStart and (FFavoriteModel <> '') then
  begin
    if FileExists(FFavoriteModel) then
      Result := FFavoriteModel
    else
    begin
      AMissingFavorite := FFavoriteModel;
      Result := '';
    end;
  end
  else
    Result := '';
end;

end.
