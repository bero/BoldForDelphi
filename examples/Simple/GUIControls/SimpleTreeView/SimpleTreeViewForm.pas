unit SimpleTreeViewForm;

interface

uses
  Windows,
  Messages,
  SysUtils,
  Classes,
  Graphics,
  Controls,
  Forms,
  Dialogs,
  BoldPersistenceHandle,
  BoldHandle,
  BoldUMLModelLink,
  BoldUMLRose98Link,
  BoldAbstractModel,
  BoldModel,
  BoldHandles,
  BoldSubscription,
  BoldSystemHandle,
  BoldDBActions,
  ActnList,
  BoldHandleAction,
  BoldActions,
  StdCtrls,
  ExtCtrls,
  BoldNavigatorDefs,
  BoldNavigator,
  Grids,
  BoldGrid,
  BoldRootedHandles,
  BoldAbstractListHandle,
  BoldCursorHandle,
  BoldListHandle,
  ImgList,
  ComCtrls,
  BoldTreeView, BoldPersistenceHandleDB,
  DB, BoldAbstractDatabaseAdapter,
  BoldDatabaseAdapterFireDAC, BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TForm1 = class(TForm)
    BoldSystemHandle1: TBoldSystemHandle;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    BoldModel1: TBoldModel;
    Button2: TButton;
    Button1: TButton;
    btnUpdateDB: TButton;
    ActionList1: TActionList;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    blhCompanyList: TBoldListHandle;
    blhDepartmentList: TBoldListHandle;
    blhEmployeeList: TBoldListHandle;
    gridShool: TBoldGrid;
    BoldNavigator1: TBoldNavigator;
    gridClass: TBoldGrid;
    BoldNavigator2: TBoldNavigator;
    BoldGrid1: TBoldGrid;
    BoldNavigator3: TBoldNavigator;
    btvCompanyDepartments: TBoldTreeView;
    imlTreeStructure: TImageList;
    btvCompanyEmployees: TBoldTreeView;
    Label1: TLabel;
    Label2: TLabel;
    Bevel1: TBevel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    BoldUMLRoseLink1: TBoldUMLRoseLink;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    actCreateDB: TAction;
    procedure btnUpdateDBClick(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure actCreateDBExecute(Sender: TObject);
    procedure actCreateDBUpdate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  Form1: TForm1;

implementation

uses
  DemoSQLite;

{$R *.DFM}

procedure TForm1.btnUpdateDBClick(Sender: TObject);
begin
  BoldSystemHandle1.UpdateDatabase;
end;

procedure TForm1.FormCreate(Sender: TObject);
begin
  // A SQLite file next to the program, with Bold's tables when it is new.
  UseDemoDatabase(BoldPersistenceHandleDB1);
  // The client size, not the outer one: the window frame differs between
  // Windows versions.
  ClientWidth := 735;
  ClientHeight := 479;
end;

// Create DB: asks, then empty tables again.
procedure TForm1.actCreateDBExecute(Sender: TObject);
begin
  RecreateDemoDatabase(BoldPersistenceHandleDB1);
end;

procedure TForm1.actCreateDBUpdate(Sender: TObject);
begin
  actCreateDB.Enabled := not BoldSystemHandle1.Active;
end;

end.
