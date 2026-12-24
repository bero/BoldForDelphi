unit DbGenForm;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs, ModelDM,
  StdCtrls, BoldHandle, BoldPersistenceHandle,
  BoldPersistenceHandleDB, BoldSubscription,
  BoldHandles, BoldSystemHandle, DB,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TfrmDBGen = class(TForm)
    Button1: TButton;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    procedure FormCreate(Sender: TObject);
    procedure Button1Click(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  frmDBGen: TfrmDBGen;

implementation

uses
  DemoSQLite;

{$R *.DFM}

// The database is the SQLite file LockingDemo.db next to the program, which is
// also where LockingPServer.exe is built and looks for it. A new file gets
// Bold's tables here.
procedure TfrmDBGen.FormCreate(Sender: TObject);
begin
  UseDemoDatabase(BoldPersistenceHandleDB1, 'LockingDemo.db');
end;

// Create DB: asks, then empty tables again. Stop LockingPServer first.
procedure TfrmDBGen.Button1Click(Sender: TObject);
begin
  if RecreateDemoDatabase(BoldPersistenceHandleDB1) then
    showmessage('OK');
end;

end.
