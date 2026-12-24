unit PServerDM;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  BoldPersistenceHandlePassthrough, BoldSnooperHandle,
  BoldPersistenceHandle, BoldPersistenceHandleDB, 
  BoldComServerHandles, BoldSubscription, BoldHandle, BoldServerHandles,
  BoldSOAPServerPersistenceHandles, ModelDM, BoldAbstractPropagatorHandle,
  BoldPropagatorHandleCOM, BoldClientHandles, BoldComClientHandles,
  BoldAbstractLockManagerHandle, BoldLockManagerHandleCom, DB,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB, BoldPersistenceHandlePTWithModel,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TdmPServer = class(TDataModule)
    BoldSOAPServerPersistenceHandle1: TBoldSOAPServerPersistenceHandle;
    BoldComServerHandle1: TBoldComServerHandle;
    BoldSnooperHandle1: TBoldSnooperHandle;
    BoldPropagatorHandleCOM1: TBoldPropagatorHandleCOM;
    BoldLockManagerHandleCom1: TBoldLockManagerHandleCom;
    BoldComConnectionHandle1: TBoldComConnectionHandle;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
  private
    { Private declarations }
  protected
    procedure Loaded; override;
  public
    { Public declarations }
  end;

var
  dmPServer: TdmPServer;

implementation

uses
  DemoSQLite;

{$R *.DFM}

procedure TdmPServer.Loaded;
begin
  inherited;
  // The database is the SQLite file LockingDemo.db next to the program, with
  // Bold's tables when it is new. It has to be set before the handle is
  // activated below.
  UseDemoDatabase(BoldPersistenceHandleDB1, 'LockingDemo.db');
  // Due to timing-problems, it is better to activate the persistencehandles here in Loaded instead of Datamodulecreate.
  // The first client to connect might try to retrieve the com-interface to the persistencehandle before DataModuleCreate.
  BoldPersistenceHandleDB1.Active := True;
  BoldSOAPServerPersistenceHandle1.Active := True;
end;

end.
