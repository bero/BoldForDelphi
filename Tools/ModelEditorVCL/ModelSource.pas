unit ModelSource;

interface

uses
  System.Classes,
  FireDAC.Comp.Client,
  BoldModel,
  BoldUMLBldLink,
  BoldPersistenceHandleDB,
  BoldDatabaseAdapterFireDAC;

type
  { What the data module of a Bold application holds: the model, the link to its
    .bld file and the persistence handle that the database plugins look for }
  TModelSource = class(TComponent)
  private
    FModel: TBoldModel;
    FLink: TBoldUMLBldLink;
    FConnection: TFDConnection;
    FAdapter: TBoldDatabaseAdapterFireDAC;
    FPersistenceHandle: TBoldPersistenceHandleDB;
  public
    constructor Create(AOwner: TComponent; const AModelFile: string); reintroduce;
    property Model: TBoldModel read FModel;
  end;

function ModelFileFromCommandLine: string;
procedure OpenModelEditor(AOwner: TComponent; const AModelFile: string);

implementation

uses
  System.SysUtils,
  Vcl.Forms,
  FireDAC.Stan.Def,
  FireDAC.Stan.Async,
  FireDAC.DApt,
  FireDAC.VCLUI.Wait,
  FireDAC.Phys.SQLite,
  BoldSQLDatabaseConfig,
  BoldUMLModelEdit;

const
  cDefaultModel = 'Model.bld';

function ModelFileFromCommandLine: string;
var
  sFolder: string;
begin
  if ParamCount > 0 then
  begin
    Exit(ExpandFileName(ParamStr(1)));
  end;

  // The exe is in <project>\<platform>\<config>
  sFolder := ExtractFilePath(ParamStr(0));
  Result := ExpandFileName(sFolder + '..\..\' + cDefaultModel);
end;

procedure OpenModelEditor(AOwner: TComponent; const AModelFile: string);
var
  oSource: TModelSource;
  oForm: TForm;
begin
  // The import only logs its errors, so check the file here
  if not FileExists(AModelFile) then
  begin
    raise EFileNotFoundException.CreateFmt('Model file not found: %s', [AModelFile]);
  end;

  // Some code generators write to the current folder
  SetCurrentDir(ExtractFilePath(AModelFile));

  oSource := TModelSource.Create(AOwner, AModelFile);
  oForm := UMLModelEditor.EnsureFormForBoldModel(oSource.Model);
  (oForm as IBoldModelEditForm).LoadedFrom := AModelFile;
  oForm.Show;
end;

{ TModelSource }

constructor TModelSource.Create(AOwner: TComponent; const AModelFile: string);
begin
  inherited Create(AOwner);
  FModel := TBoldModel.Create(Self);
  FModel.Name := 'BoldModel1';

  FLink := TBoldUMLBldLink.Create(Self);
  FLink.FileName := AModelFile;
  FLink.BoldModel := FModel;
  FLink.ImportModel(FModel.EnsuredUMLModel);

  FConnection := TFDConnection.Create(Self);
  FConnection.LoginPrompt := False;
  FConnection.Params.Add('DriverID=SQLite');
  FConnection.Params.Add('Database=' + ChangeFileExt(AModelFile, '.db'));

  FAdapter := TBoldDatabaseAdapterFireDAC.Create(Self);
  FAdapter.Connection := FConnection;
  FAdapter.DatabaseEngine := dbeGenericANSISQL92;

  FPersistenceHandle := TBoldPersistenceHandleDB.Create(Self);
  FPersistenceHandle.BoldModel := FModel;
  FPersistenceHandle.DatabaseAdapter := FAdapter;
end;

end.
