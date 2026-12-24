unit MainForm;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Forms,
  Dialogs,
  StdCtrls,
  ExtCtrls,
  ActnList,
  ComCtrls,
  BoldHandle,
  BoldHandles,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldTypeNameHandle,
  BoldRootedHandles,
  BoldSystemHandle,
  BoldAbstractListHandle,
  BoldCursorHandle,
  BoldListHandle,
  BoldModel,
  BoldSubscription,
  BoldListBox,
  BoldSystem,
  BoldComboBox,
  BoldEdit,
  BoldNavigator,
  BoldAFPDefault,
  BoldHandleAction,
  BoldActions,
  BoldDBActions, BoldAbstractModel, BoldNavigatorDefs,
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
    BoldListHandle1: TBoldListHandle;
    BoldListBox1: TBoldListBox;
    BoldEdit1: TBoldEdit;
    BoldEdit2: TBoldEdit;
    BoldEdit3: TBoldEdit;
    BoldComboBox1: TBoldComboBox;
    BoldEdit4: TBoldEdit;
    BoldEdit5: TBoldEdit;
    BoldEdit6: TBoldEdit;
    blhAllBudgetStatus: TBoldListHandle;
    BoldTypeNameHandle1: TBoldTypeNameHandle;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    BoldEdit7: TBoldEdit;
    Label6: TLabel;
    Label7: TLabel;
    Label8: TLabel;
    BoldNavigator1: TBoldNavigator;
    StatusBar1: TStatusBar;
    ActionList1: TActionList;
    Action1: TAction;
    Button1: TButton;
    BoldEdit8: TBoldEdit;
    Label9: TLabel;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    Button2: TButton;
    Button3: TButton;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    actCreateDB: TAction;
    procedure Action1Update(Sender: TObject);
    procedure Button1Click(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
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

procedure TForm1.Action1Update(Sender: TObject);
var
  LastFailure: TBoldFailureReason;
begin
  LastFailure:= GetBoldLastFailureReason;
  if assigned( LastFailure ) then
    StatusBar1.SimpleText := LastFailure.Reason
  else
    StatusBar1.SimpleText := '';

  Button1.Enabled :=
    BoldSystemHandle1.Active and
    (BoldSystemHandle1.System.DirtyObjects.Count <> 0);
end;

procedure TForm1.Button1Click(Sender: TObject);
begin
  BoldSystemHandle1.UpdateDatabase;
end;

procedure TForm1.FormCreate(Sender: TObject);
begin
  // A SQLite file next to the program, with Bold's tables when it is new.
  UseDemoDatabase(BoldPersistenceHandleDB1);
  Width := 330;
  Height := 350;
end;

procedure TForm1.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := True;
  if BoldSystemHandle1.Active and
  (BoldSystemHandle1.System.DirtyObjects.Count > 0) then
    case MessageDlg( 'There are dirty objects. Save them before exit?', mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
      mrYes: BoldSystemHandle1.System.UpdateDatabase;
      mrNo: BoldSystemHandle1.System.Discard;
      mrCancel: CanClose := False;
    end;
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

