{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit BoldModelEditorSettings;

{ The settings of BoldDraft, the standalone model editor (#128), shared by
  its LCL and FMX clients: a favorite model, a model file (.bld) by its full
  path, and whether a client opens it when it starts. Each client edits them
  in its settings dialog (File > Settings).

  They are kept in BoldDraft.ini in the folder of the program
  (ModelEditorSettingsFile), so two clients built into one folder share them:

    [Favorite]
    Model=C:\Models\Invoicing.bld
    OpenAtStart=1

  The file is UTF-8, so that a path keeps any character. Under Free Pascal
  TMemIniFile works on ANSI strings, so that needs the RTL's ANSI strings to
  be UTF-8, as LazUtils makes them in every LCL program (FPCAdds); a program
  without the LCL sets it itself (FPC/ModelEditorTests.lpr). A file that is
  not there, or a key it does not have, gives the default: no favorite
  model, not opened at start. }

interface

type
  TModelEditorSettings = class
  private
    FFileName: string;
    FFavoriteModel: string;
    FOpenFavoriteAtStart: Boolean;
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
  end;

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
