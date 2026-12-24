unit fDerivedAttrMain;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Forms,
  Dialogs,
  BoldHandles,
  BoldSystemHandle,
  BoldHandle,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldSubscription,
  BoldModel,
  StdCtrls,
  Grids,
  BoldGrid,
  BoldRootedHandles,
  BoldAbstractListHandle,
  BoldCursorHandle,
  BoldListHandle,
  BoldEdit,
  BoldExpressionHandle,
  BoldActions,
  ActnList,
  BoldHandleAction,
  BoldDBActions,
  BoldAbstractModel,
  BoldListActions, DB,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TForm1 = class(TForm)
    BoldModel1: TBoldModel;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    BoldSystemHandle1: TBoldSystemHandle;
    blhProduct: TBoldListHandle;
    BoldGrid1: TBoldGrid;
    btnAddProduct: TButton;
    btnDelProduct: TButton;
    btnSave: TButton;
    gboGlobalSettings: TGroupBox;
    btxtVAT: TBoldEdit;
    lblVAT: TLabel;
    blhGlobalSettings: TBoldListHandle;
    lblPercent: TLabel;
    Label1: TLabel;
    ActionList1: TActionList;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    Button1: TButton;
    Button2: TButton;
    BoldUpdateDBAction1: TBoldUpdateDBAction;
    BoldListHandleDeleteAction1: TBoldListHandleDeleteAction;
    BoldListHandleAddNewAction1: TBoldListHandleAddNewAction;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    actCreateDB: TAction;
    procedure FormCreate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure BoldActivateSystemAction1SystemOpened(Sender: TObject);
    procedure actCreateDBExecute(Sender: TObject);
    procedure actCreateDBUpdate(Sender: TObject);
  private
    { Private declarations }
    procedure SetGlobals;
  public
    { Public declarations }
  end;

var
  Form1: TForm1;

implementation

uses
  DemoSQLite,
  DerivedAttrExampleClasses;

{$R *.DFM}

// Set Width and Height of form before show.
procedure TForm1.FormCreate(Sender: TObject);
begin
  // A SQLite file next to the program, with Bold's tables when it is new.
  UseDemoDatabase(BoldPersistenceHandleDB1);
  // The client size, not the outer one: the window frame differs between
  // Windows versions.
  ClientWidth  := 298;
  ClientHeight := 347;
end;

// Give the user the opportunity to save changes before close.
procedure TForm1.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := True;
  if BoldSystemHandle1.Active and BoldSystemHandle1.System.BoldDirty then
    case MessageDlg( 'There are dirty objects. save them before exit?', mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
      mrYes: BoldSystemHandle1.System.UpdateDatabase;
      mrNo: BoldSystemHandle1.System.Discard;
      mrCancel: CanClose := False;
    end;
end;

// Define/Redefine a  global variable 'global_VAT' in the evaluator.
procedure TForm1.SetGlobals;
var
  AGlobalSetting: TGlobalSettings;
begin
  AGlobalSetting := BoldSystemHandle1.System.ClassByExpressionName['GlobalSettings'][0]
                      as TGlobalSettings;
  if Assigned(AGlobalSetting.M_vat) then
    BoldSystemHandle1.System.Evaluator.DefineVariable('global_VAT',
      AGlobalSetting.M_vat, AGlobalSetting.M_vat.BoldType, False, False);
end;

// Ensure that there is one instance of TGlobalSettings
// in the new database and save it if needed.
// If system is active, set global variables.
procedure TForm1.BoldActivateSystemAction1SystemOpened(Sender: TObject);
begin
  if BoldSystemHandle1.Active then
  begin
    if blhGlobalSettings.Count < 1 then
      blhGlobalSettings.List.AddNew;
    if BoldSystemHandle1.System.BoldDirty then
      BoldSystemHandle1.UpdateDatabase;
    SetGlobals;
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
