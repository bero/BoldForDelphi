unit fDerivedRelationsMain;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Forms,
  Dialogs,
  StdCtrls,
  BoldHandle,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldHandles,
  BoldSystemHandle,
  BoldSubscription,
  BoldModel,
  BoldRootedHandles,
  BoldAbstractListHandle,
  BoldCursorHandle,
  BoldListHandle,
  ExtCtrls,
  BoldNavigator,
  BoldEdit,
  BoldListBox,
  Grids,
  BoldGrid,
  BoldExpressionHandle,
  BoldActions,
  ActnList,
  BoldHandleAction,
  BoldDBActions, BoldAbstractModel, BoldNavigatorDefs,
  DB, BoldAbstractDatabaseAdapter,
  BoldDatabaseAdapterFireDAC, BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TForm1 = class(TForm)
    BoldModel1: TBoldModel;
    BoldSystemHandle1: TBoldSystemHandle;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    BoldGrid1: TBoldGrid;
    BoldGrid2: TBoldGrid;
    lblProject: TLabel;
    lblPerson: TLabel;
    BoldListBox1: TBoldListBox;
    BoldEdit1: TBoldEdit;
    lblProjectLeader: TLabel;
    lblParticipators: TLabel;
    bnavProject: TBoldNavigator;
    BoldNavigator1: TBoldNavigator;
    blhPerson: TBoldListHandle;
    blhProject: TBoldListHandle;
    blhParticipators: TBoldListHandle;
    bsltAllMembers: TBoldListBox;
    lblAllMembers: TLabel;
    blhAllMembers: TBoldListHandle;
    behProjectLeader: TBoldExpressionHandle;
    blhAssociates: TBoldListHandle;
    blstMemberOf: TBoldListBox;
    lblAssociates: TLabel;
    Bevel1: TBevel;
    btnSave: TButton;
    ActionList1: TActionList;
    Button2: TButton;
    Button3: TButton;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    actCreateDB: TAction;
    procedure FormCreate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure btnSaveClick(Sender: TObject);
    procedure BoldActivateSystemAction1SystemOpened(Sender: TObject);
    procedure BoldActivateSystemAction1SystemClosed(Sender: TObject);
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
  DemoSQLite,
  DerivedHandleExampleClasses;

{$R *.DFM}

// Set size of form before show.
procedure TForm1.FormCreate(Sender: TObject);
begin
  // A SQLite file next to the program, with Bold's tables when it is new.
  UseDemoDatabase(BoldPersistenceHandleDB1);
  // The client size, not the outer one: the window frame differs between
  // Windows versions.
  ClientWidth  := 459;
  ClientHeight := 375;
  Randomize;
end;

// Give the user the opportunity to save changes before close.
procedure TForm1.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := True;
  if BoldSystemHandle1.Active then
  if BoldSystemHandle1.System.DirtyObjects.Count > 0 then
    case MessageDlg( 'There are dirty objects. save them before exit?', mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
      mrYes: BoldSystemHandle1.System.UpdateDatabase;
      mrNo: BoldSystemHandle1.System.Discard;
      mrCancel: CanClose := False;
    end;
end;

procedure TForm1.btnSaveClick(Sender: TObject);
begin
  BoldSystemHandle1.UpdateDatabase;
end;

procedure TForm1.BoldActivateSystemAction1SystemOpened(Sender: TObject);
begin
  btnSave.Enabled := True;
end;

procedure TForm1.BoldActivateSystemAction1SystemClosed(Sender: TObject);
begin
  btnSave.Enabled := False;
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
