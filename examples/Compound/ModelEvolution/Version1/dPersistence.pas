unit dPersistence;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  BoldAbstractObjectUpgraderHandle, BoldObjectUpgraderHandle,
  BoldSubscription, BoldHandle, BoldPersistenceHandle,
  BoldPersistenceHandleDB, DB,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TdmPersistence = class(TDataModule)
    ObjectUpgrader: TBoldObjectUpgraderHandle;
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

uses dModel, dSystemTypeInfo, DemoSQLite;

{$R *.DFM}

// The three programs share one database: the SQLite file ModelEvolution.db in
// the folder above the version folders. A new file gets the tables of this
// program's model, which needs dmModel, so the project creates dmModel first.
procedure TdmPersistence.DataModuleCreate(Sender: TObject);
begin
  UseDemoDatabase(BoldPersistenceHandleDB1,
    ExpandFileName(ExtractFilePath(ParamStr(0)) + '..\ModelEvolution.db'));
end;

end.
