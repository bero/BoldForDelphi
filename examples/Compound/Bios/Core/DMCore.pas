unit DMCore;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Forms,
  DB,
  stdctrls,
  Graphics,
  BoldSystem,
  BoldSystemRT,
  BoldElements,
  BoldAbstractModel,
  BoldModel,
  BoldSubscription,
  BoldHandle,
  BoldHandles,
  BoldSystemHandle,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldControlPack,
  BoldCheckboxStateControlPack,
  BoldStringControlPack,
  BoldTypeNameHandle,
  BoldSortedHandle,
  BoldFilteredHandle,
  BoldUMLModelLink,
  BoldUMLRose98Link, BoldAbstractDatabaseAdapter,
  BoldDatabaseAdapterFireDAC, BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TDMSystem = class(TDataModule)
    BoldModel1: TBoldModel;
    IsRichFilter: TBoldFilter;
    SystemHandle: TBoldSystemHandle;
    BoldUMLRoseLink1: TBoldUMLRoseLink;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    NameComparer: TBoldComparer;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    procedure IsRichFilterSubscribe(element: TBoldElement;
      subscriber: TBoldSubscriber);
    function NameComparerCompare(Item1, Item2: TBoldElement): Integer;
    procedure NameComparerSubscribe(Element: TBoldElement;
      Subscriber: TBoldSubscriber);
    function IsRichFilterFilter(Element: TBoldElement): Boolean;
    procedure DataModuleCreate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  DMSystem: TDMSystem;

implementation

uses BuildingsAndOwners, DemoSQLite;

{$R *.DFM}

function TDMSystem.IsRichFilterFilter(Element: TBoldElement): Boolean;
begin
  result := false;
  if Element is TPerson then
    result := (Element as TPerson).Assets > 10000;
end;

procedure TDMSystem.IsRichFilterSubscribe(element: TBoldElement;
  subscriber: TBoldSubscriber);
begin
  Element.SubscribeToExpression('assets', Subscriber, False);
end;

function TDMSystem.NameComparerCompare(Item1,
  Item2: TBoldElement): Integer;
begin
  Result := 0;
  if (item1 is TPerson) and (item2 is TPerson) then
    result := AnsiCompareText(
      (item1 as TPerson).LastName,
      (item2 as TPerson).Lastname);
end;

procedure TDMSystem.NameComparerSubscribe(Element: TBoldElement;
  Subscriber: TBoldSubscriber);
begin
  Element.SubscribeToExpression('lastName', Subscriber, False);
end;


// The database is the SQLite file Bios.db next to the program, with Bold's
// tables when it is new.
procedure TDMSystem.DataModuleCreate(Sender: TObject);
begin
  UseDemoDatabase(BoldPersistenceHandleDB1, 'Bios.db');
end;

end.
