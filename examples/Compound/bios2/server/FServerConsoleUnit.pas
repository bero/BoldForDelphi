unit FServerConsoleUnit;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Forms,
  dmProduct,
  StdCtrls,
  BoldLabel,
  ExtCtrls,
  BoldNavigator,
  Grids,
  BoldGrid,
  BoldActions,
  BoldDBActions,
  ActnList,
  BoldHandleAction,
  BoldNavigatorDefs;

type
  TForm1 = class(TForm)
    BoldGrid1: TBoldGrid;
    BoldNavigator1: TBoldNavigator;
    Label1: TLabel;
    BoldLabel1: TBoldLabel;
    ActionList1: TActionList;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    BoldUpdateDBAction1: TBoldUpdateDBAction;
    cmdSave: TButton;
    cmdCreateDB: TButton;
    cmdOpenSystem: TButton;
    actCreateDB: TAction;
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

// Create DB: asks, then empty tables again.
procedure TForm1.actCreateDBExecute(Sender: TObject);
begin
  RecreateDemoDatabase(DataModule2.BoldPersistenceHandleDB1);
end;

procedure TForm1.actCreateDBUpdate(Sender: TObject);
begin
  actCreateDB.Enabled := not DataModule2.BoldSystemHandle1.Active;
end;

end.
