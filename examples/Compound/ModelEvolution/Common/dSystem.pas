unit dSystem;

interface

uses
  Classes,
  Controls,
  Forms,
  BoldHandle,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldModel,
  BoldHandles,
  BoldSubscription,
  BoldSystemHandle,
  BoldUMLModelLink,
  BoldUMLRose98Link,
  BoldActions,
  ActnList,
  BoldHandleAction, BoldAbstractObjectUpgraderHandle,
  BoldObjectUpgraderHandle, BoldDBActions;

type
  TdmSystem = class(TDataModule)
    SystemHandle: TBoldSystemHandle;
    ActionList1: TActionList;
    BoldUpdateDBAction1: TBoldUpdateDBAction;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    actCreateDB: TAction;
    procedure actCreateDBExecute(Sender: TObject);
    procedure actCreateDBUpdate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  dmSystem: TdmSystem;

implementation

uses dSystemTypeInfo, dPersistence, DemoSQLite;

{$R *.DFM}

// Create DB: asks, then empty tables for this program's model.
procedure TdmSystem.actCreateDBExecute(Sender: TObject);
begin
  RecreateDemoDatabase(dmPersistence.BoldPersistenceHandleDB1);
end;

procedure TdmSystem.actCreateDBUpdate(Sender: TObject);
begin
  actCreateDB.Enabled := not SystemHandle.Active;
end;

end.
