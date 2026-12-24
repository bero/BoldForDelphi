unit MainDM;

interface

uses
  Classes, 
  Controls, 
  Forms, 
  BoldPersistenceHandle, 
  BoldPersistenceHandleDB, 
  BoldHandle, 
  BoldUMLModelLink, 
  BoldUMLRose98Link, 
  BoldHandles,
  BoldSystemHandle, 
  BoldSubscription, 
  BoldModel, 
  BoldAbstractModel, DB, BoldAbstractDatabaseAdapter,
  BoldDatabaseAdapterFireDAC, BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TdmMain = class(TDataModule)
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    BoldSystemHandle1: TBoldSystemHandle;
    BoldUMLRoseLink1: TBoldUMLRoseLink;
    BoldModel1: TBoldModel;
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
  dmMain: TdmMain;

implementation

uses
  DemoSQLite;

{$R *.DFM}

// A SQLite file next to the program, with Bold's tables when it is new.
procedure TdmMain.DataModuleCreate(Sender: TObject);
begin
  UseDemoDatabase(BoldPersistenceHandleDB1);
end;

end.
