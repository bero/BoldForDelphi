unit dmPersistenceUnit;

interface

uses
  SysUtils, Classes, DB, BoldAbstractDatabaseAdapter,
  BoldDatabaseAdapterFireDAC, BoldSubscription, BoldHandle,
  BoldPersistenceHandle, BoldAbstractPersistenceHandleDB,
  BoldPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.Comp.Client;

type
  TdmPersistence = class(TDataModule)
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    procedure DataModuleCreate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  dmPersistence: TdmPersistence;

implementation

uses
  dmCoreUnit,
  BoldUtils,
  DemoSQLite;

{$R *.dfm}

// The database is the SQLite file httpPMapper.db next to the running module:
// next to DBGen.exe in DBGen, next to BoldHTTPServer.dll in the web server
// (not next to the web server's own program). A new file gets Bold's tables.
procedure TdmPersistence.DataModuleCreate(Sender: TObject);
begin
  UseDemoDatabase(BoldPersistenceHandleDB1,
    ExtractFilePath(GetModuleFileNameAsString(True)) + 'httpPMapper.db');
end;

end.
