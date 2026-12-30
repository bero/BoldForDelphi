unit uMain;

interface

uses
  Winapi.Windows, Winapi.Messages, System.SysUtils, System.Variants, System.Classes, Vcl.Graphics,
  Vcl.Controls, Vcl.Forms, Vcl.Dialogs, BoldEnvironmentVCL, BoldSubscription,
  BoldHandles, BoldRootedHandles, BoldAbstractListHandle, BoldCursorHandle,
  BoldListHandle, Vcl.StdCtrls, BoldActions, System.Actions, Vcl.ActnList,
  BoldHandleAction, Vcl.ExtCtrls, BoldNavigatorDefs, BoldNavigator, Vcl.Grids,
  BoldGrid;

type
  TForm1 = class(TForm)
    blhAllPersons: TBoldListHandle;
    blhOwnedBuildings: TBoldListHandle;
    BoldGrid1: TBoldGrid;
    BoldGrid2: TBoldGrid;
    BoldNavigator1: TBoldNavigator;
    ActionList1: TActionList;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    BoldUpdateDBAction1: TBoldUpdateDBAction;
    BoldCreateDatabaseAction1: TBoldCreateDatabaseAction;
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    BoldNavigator2: TBoldNavigator;
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  Form1: TForm1;

implementation

{$R *.dfm}

uses
  MainDataModule;

procedure TForm1.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if DataModule1.BoldSystemHandle1.Active then
  begin
    BoldActivateSystemAction1.Execute;
    CanClose := not DataModule1.BoldSystemHandle1.Active;
  end;
end;

end.
