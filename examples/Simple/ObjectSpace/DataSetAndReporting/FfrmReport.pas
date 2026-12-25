unit FfrmReport;

// The two TBoldDataSet components give a Bold list to anything that reads a
// TDataSet. The example used to feed a QuickReport with them; QuickReport no
// longer comes with Delphi, so two plain TDBGrid controls show the same rows.

interface

uses
  Classes,
  Graphics,
  Controls,
  Forms,
  StdCtrls,
  Grids,
  DBGrids,
  Db,
  BoldDataSet,
  BoldSubscription,
  BoldHandles,
  BoldRootedHandles,
  BoldAbstractListHandle,
  BoldCursorHandle,
  BoldListHandle;

type
  TfrmReport = class(TForm)
    lblBuildings: TLabel;
    lblResidents: TLabel;
    grdBuildings: TDBGrid;
    grdResidents: TDBGrid;
    dsBuilding: TDataSource;
    dsResident: TDataSource;
    blhBuildings: TBoldListHandle;
    blhResidents: TBoldListHandle;
    bdsResident: TBoldDataSet;
    bdsBuilding: TBoldDataSet;
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  frmReport: TfrmReport;

implementation

uses fMain, dMain;

{$R *.DFM}

procedure TfrmReport.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  bdsResident.Active := False;
  bdsBuilding.Active := False;
  Action := caFree;
end;

end.
