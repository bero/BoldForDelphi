unit dm1;

interface
uses
  SysUtils,
  Classes,
  Graphics,
  Controls,
  Forms,
  BoldModel,
  BoldControlPack,
  BoldStringControlPack,
  BoldSubscription,
  BoldElements,
  Boldhandles,
  BoldSystemHandle, BoldHandle, BoldPersistenceHandle,
  BoldPersistenceHandleDB, BoldActions, ActnList,
  BoldHandleAction, BoldAbstractModel, DB,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TdmMain = class(TDataModule)
    BoldModel: TBoldModel;
    BoldSystem: TBoldSystemHandle;
    BoldProfitAsStringRenderer: TBoldAsStringRenderer;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    procedure DataModuleCreate(Sender: TObject);
    function BoldProfitAsStringRendererGetAsString(aFollower: TBoldFollower): string;
    procedure BoldProfitAsStringRendererSubscribe(aFollower: TBoldFollower;
      Subscriber: TBoldSubscriber);
    procedure BoldProfitAsStringRendererSetAsString(aFollower: TBoldFollower;
      const Value: string);
    function BoldProfitAsStringRendererMayModify(aFollower: TBoldFollower): Boolean;
  private
    { Private declarations }
  public
    { Public declarations }
  end;
  
var
  dmMain: TdmMain;
  
implementation

uses ProdStructClasses, DemoSQLite;

{$R *.DFM}

// The database is the SQLite file ProdStruct.db next to the program, with
// Bold's tables when it is new.
procedure TdmMain.DataModuleCreate(Sender: TObject);
begin
  UseDemoDatabase(BoldPersistenceHandleDB1, 'ProdStruct.db');
end;

procedure TdmMain.BoldProfitAsStringRendererSubscribe(aFollower: TBoldFollower;
    Subscriber: TBoldSubscriber);
begin
  {You need to know when price and/or totalCost changes to correctly show the profit.
  Element is assumed to be a Product.
  The method SubscribeToExpression places subscriptions for the subscriber.
  The subscriber comes from whoever uses the AsStringRenderer.
  Resubscribe is false in most cases.}
  if assigned(aFollower.Element) then
  begin
    aFollower.Element.SubscribeToExpression('price', subscriber, false);
    aFollower.Element.SubscribeToExpression('totalCost', subscriber, false);
  end;
end;

function TdmMain.BoldProfitAsStringRendererGetAsString(aFollower: TBoldFollower): string;
begin
  {This method is called whenever any of the elements you subscribe to changes.
  Element is assumed to be a Product.
  Calculate a string to show.}
  Result := '';
  if Assigned(aFollower.Element) then
    with aFollower.Element as TProduct do
      if TotalCost <> 0 then
        Result := Format('%d%%',[Round((Price / TotalCost - 1) * 100)])
      else
        Result := 'n/a';
end;

procedure TdmMain.BoldProfitAsStringRendererSetAsString(aFollower: TBoldFollower;
  const Value: string);

var
  CleanedValue: string;

  procedure CleanValue;
  var
    I: Integer;
  begin
    {Remove spaces and %}
    I := 1;
    while I<=Length(Value) do
    begin
      if CharInSet(Value[I], ['0'..'9', FormatSettings.DecimalSeparator]) then
        CleanedValue := CleanedValue+Value[I];
      Inc(I)
    end;
  end;

begin
  {This method is called when you change the value in a control that uses this Renderer.}
  CleanValue;
  with aFollower.Element as TProduct do
    if (CleanedValue<>'') then
      Price := TotalCost * (StrToFloat(CleanedValue)/100+1);
end;

function TdmMain.BoldProfitAsStringRendererMayModify(aFollower: TBoldFollower): Boolean;
begin
  {This method is called at the same time as the GetAsString event to render the ReadOnly value.
  Result sets the ReadOnly property on the control using this Renderer.}
  Result := False;
  if Assigned(aFollower.Element) then
    with aFollower.Element as TProduct do
      Result := TotalCost <> 0;
end;

end.

