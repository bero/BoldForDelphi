unit MainDataModule;

interface

uses
  System.SysUtils, System.Classes, BoldEnvironmentVCL, BoldSubscription,
  BoldAbstractModel, BoldModel, BoldHandle, BoldPersistenceHandle,
  BoldAbstractPersistenceHandleDB, BoldPersistenceHandleDB, BoldHandles,
  BoldSystemHandle, FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error,
  FireDAC.UI.Intf, FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool,
  FireDAC.Stan.Async, FireDAC.Phys, FireDAC.Phys.SQLite, FireDAC.Phys.SQLiteDef,
  FireDAC.Stan.ExprFuncs, FireDAC.Phys.SQLiteWrapper.Stat, FireDAC.VCLUI.Wait,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC, Data.DB,
  FireDAC.Comp.Client;

type
  TDataModule1 = class(TDataModule)
    BoldModel1: TBoldModel;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    BoldSystemHandle1: TBoldSystemHandle;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    FDConnection1: TFDConnection;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    procedure DataModuleCreate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  DataModule1: TDataModule1;

implementation

{%CLASSGROUP 'Vcl.Controls.TControl'}

{$R *.dfm}

// The guide sets a full path in the Object Inspector. The example keeps its
// database next to the program, so that it runs from any folder.
procedure TDataModule1.DataModuleCreate(Sender: TObject);
begin
  FDConnection1.Params.Database := ExtractFilePath(ParamStr(0)) + 'building.db';
end;

end.
