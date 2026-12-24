unit MainForm;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Forms,
  Dialogs,
  Grids,
  BoldGrid,
  ExtCtrls,
  BoldNavigator,
  StdCtrls,
  BoldActions,
  ActnList,
  BoldAbstractModel,
  BoldModel,
  BoldHandleAction,
  BoldHandle,
  BoldHandles,
  BoldSystemHandle,
  BoldVariableHandle,
  BoldRootedHandles,
  BoldCursorHandle,
  BoldAbstractListHandle,
  BoldListHandle,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldSubscription,
  BoldSystem,
  BoldListBox,
  BoldAFPPluggable,
  BoldDBActions,
  BoldNavigatorDefs, DB,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TForm1 = class(TForm)
    BoldModel1: TBoldModel;
    BoldSystemHandle1: TBoldSystemHandle;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    ActionList1: TActionList;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    GroupBox1: TGroupBox;
    cmdCreateDB: TButton;
    cmdOpen1: TButton;
    blhAllPersons1: TBoldListHandle;
    BoldGrid1: TBoldGrid;
    blhAllCars1: TBoldListHandle;
    BoldGrid2: TBoldGrid;
    BoldNavigator1: TBoldNavigator;
    BoldNavigator2: TBoldNavigator;
    BoldActivateSystemAction2: TBoldActivateSystemAction;
    cmdUpdate1: TButton;
    bvhFailedObjects1: TBoldVariableHandle;
    bchFailedObjects1: TBoldCursorHandle;
    BoldListBox1: TBoldListBox;
    cmdDiscardApp1: TButton;
    GroupBox2: TGroupBox;
    cmdOpen2: TButton;
    BoldGrid3: TBoldGrid;
    BoldGrid4: TBoldGrid;
    BoldNavigator3: TBoldNavigator;
    BoldNavigator4: TBoldNavigator;
    cmdUpdate2: TButton;
    BoldListBox2: TBoldListBox;
    cmdDiscardApp2: TButton;
    blhAllPersons2: TBoldListHandle;
    blhallCars2: TBoldListHandle;
    BoldSystemHandle2: TBoldSystemHandle;
    bvhFailedObjects2: TBoldVariableHandle;
    bchFailedObjects2: TBoldCursorHandle;
    BoldPlaceableAFP1: TBoldPlaceableAFP;
    Label1: TLabel;
    Label2: TLabel;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    BoldPersistenceHandleDB2: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC2: TBoldDatabaseAdapterFireDAC;
    FDConnection2: TFDConnection;
    actCreateDB: TAction;
    procedure FormCreate(Sender: TObject);
    procedure actCreateDBExecute(Sender: TObject);
    procedure actCreateDBUpdate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure cmdUpdate1Click(Sender: TObject);
    procedure cmdDiscardApp1Click(Sender: TObject);
    procedure cmdUpdate2Click(Sender: TObject);
    procedure cmdDiscardApp2Click(Sender: TObject);
  private
    { Private declarations }
    procedure DiscardObject(BoldObject: TBoldObject);
  public
    { Public declarations }
  end;

var
  Form1: TForm1;

implementation

uses
  DemoSQLite;

{$R *.DFM}

// Set size of form before show.
procedure TForm1.FormCreate(Sender: TObject);
begin
  // Both systems use the same SQLite file next to the program, each through
  // its own connection, as two users would. The first call gives a new file
  // Bold's tables.
  UseDemoDatabase(BoldPersistenceHandleDB1);
  UseDemoDatabase(BoldPersistenceHandleDB2);
  // The client size, not the outer one: the window frame differs between
  // Windows versions.
  ClientHeight := 443;
  ClientWidth  := 643;
end;

// Give the user the opportunity to save changes before close.
procedure TForm1.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := True;
  if ((BoldSystemHandle1.Active and BoldSystemHandle1.System.BoldDirty) or
      (BoldSystemHandle2.Active and BoldSystemHandle2.System.BoldDirty)) then
    case MessageDlg( 'There are dirty objects. save them before exit?', mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
      mrYes: begin
        BoldSystemHandle1.System.UpdateDatabase;
        BoldSystemHandle2.System.UpdateDatabase;
      end;
      mrNo: begin
        BoldSystemHandle1.System.Discard;
        BoldSystemHandle2.System.Discard;
      end;
      mrCancel: CanClose := False;
    end;
end;

procedure TForm1.cmdUpdate1Click(Sender: TObject);
begin
  bchFailedObjects1.List.Clear;
  try
    BoldSystemHandle1.UpdateDataBase;
  except
    on e: EBoldOperationFailedForObjectlist do
    begin
      bchFailedObjects1.List.AddList(e.ObjectList);
      raise;
    end;
  end;
end;

procedure TForm1.cmdDiscardApp1Click(Sender: TObject);
begin
  DiscardObject(bchFailedObjects1.CurrentBoldObject);
end;

procedure TForm1.cmdUpdate2Click(Sender: TObject);
begin
  bchFailedObjects2.List.Clear;
  try
    BoldSystemHandle2.UpdateDataBase;
  except
    on e: EBoldOperationFailedForObjectlist do
    begin
      bchFailedObjects2.List.AddList(e.ObjectList);
      raise;
    end;
  end;
end;

procedure TForm1.cmdDiscardApp2Click(Sender: TObject);
begin
  DiscardObject(bchFailedObjects2.CurrentBoldObject);
end;

procedure TForm1.DiscardObject(BoldObject: TBoldObject);
begin
  if Assigned(BoldObject) then
    BoldObject.Discard
  else
    raise Exception.Create('No object selected to discard');
end;

// Create DB: asks, then empty tables again. Both systems must be closed.
procedure TForm1.actCreateDBExecute(Sender: TObject);
begin
  RecreateDemoDatabase(BoldPersistenceHandleDB1);
end;

procedure TForm1.actCreateDBUpdate(Sender: TObject);
begin
  actCreateDB.Enabled := not BoldSystemHandle1.Active and not BoldSystemHandle2.Active;
end;

end.
