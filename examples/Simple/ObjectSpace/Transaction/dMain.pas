unit dMain;

interface

uses
  Classes,
  Controls,
  Forms,
  BoldHandle,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldModel,
  BoldHandles,
  BoldSubscription,
  BoldSystemHandle, 
  BoldUMLModelLink, 
  BoldUMLRose98Link, 
  BoldAbstractModel,
  BoldActions,
  BoldDBActions,
  ActnList,
  BoldHandleAction, DB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB;

type
  TdmMain = class(TDataModule)
    bshMain: TBoldSystemHandle;
    stiMain: TBoldSystemTypeInfoHandle;
    bmoMain: TBoldModel;
    BoldUMLRoseLink1: TBoldUMLRoseLink;
    ActionList1: TActionList;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    BoldUpdateDBAction1: TBoldUpdateDBAction;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    actCreateDB: TAction;
    procedure DataModuleCreate(Sender: TObject);
    procedure actCreateDBExecute(Sender: TObject);
    procedure actCreateDBUpdate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  dmMain: TdmMain;

implementation

uses
  DemoSQLite;

{$R *.DFM}

// The database is the SQLite file Transaction.db next to the program. It gets
// Bold's tables here when it is new, so Open works at the first start.
procedure TdmMain.DataModuleCreate(Sender: TObject);
begin
  UseDemoDatabase(BoldPersistenceHandleDB1);
end;

// Create: empty tables again, every account and request is gone.
procedure TdmMain.actCreateDBExecute(Sender: TObject);
begin
  RecreateDemoDatabase(BoldPersistenceHandleDB1);
end;

procedure TdmMain.actCreateDBUpdate(Sender: TObject);
begin
  actCreateDB.Enabled := not bshMain.Active;
end;

end.
