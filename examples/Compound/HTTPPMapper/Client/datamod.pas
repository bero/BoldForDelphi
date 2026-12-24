unit datamod;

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
  BoldHandles,
  BoldModel,
  BoldControlPack,
  BoldCheckboxStateControlPack,
  BoldStringControlPack,
  BoldSubscription,
  BoldElements,
  BoldSystemHandle,
  BoldHandle,
  BoldPersistenceHandle,
  BoldTypeNameHandle,
  BoldPersistenceHandleDB,
  BoldSortedHandle,
  BoldFilteredHandle,
  BoldUMLModelLink,
  BoldUMLRose98Link,
  BoldActions,
  ActnList,
  BoldHandleAction, BoldAbstractModel, BoldHTTPClientPersistenceHandle,
  BoldWebConnection;

type
  TDataModule1 = class(TDataModule)
    FullNameRenderer: TBoldAsStringRenderer;
    IsRichRenderer: TBoldAsCheckBoxStateRenderer;
    IsRichFilter: TBoldFilter;
    NameComparer: TBoldComparer;
    NegativeRedRenderer: TBoldAsStringRenderer;
    BoldSystemHandle1: TBoldSystemHandle;
    BoldUMLRoseLink1: TBoldUMLRoseLink;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    BoldHTTPClientPersistenceHandle1: TBoldHTTPClientPersistenceHandle;
    BoldWebConnection1: TBoldWebConnection;
    function FullNameRendererGetAsString(aFollower: TBoldFollower): string;
    procedure FullNameRenderStubscribe(aFollower: TBoldFollower; Subscriber: TBoldSubscriber);
    function IsRichRendererGetAsCheckBoxState(aFollower: TBoldFollower): TCheckBoxState;
    function NameComparerCompare(item1,
      item2: TBoldElement): Integer;
    procedure NameComparerSubscribe(boldElement: TBoldElement;
      subscriber: TBoldSubscriber);
    function IsRichFilterFilter(element: TBoldElement): Boolean;
    procedure NegativeRedRendererHoldsChangedValue(aFollower: TBoldFollower);
    procedure NegativeRedRendererSetFont(aFollower: TBoldFollower; AFont: TFont);
    procedure IsRichFilterSubscribe(element: TBoldElement;
      subscriber: TBoldSubscriber);
    procedure IsRichRendererSubscribe(aFollower: TBoldFollower; Subscriber: TBoldSubscriber);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  DataModule1: TDataModule1;

implementation

uses BuildingClasses, dmCoreUnit;

{$R *.DFM}

function TDataModule1.FullNameRendererGetAsString(aFollower: TBoldFollower): string;
begin
  result := '';
  if assigned( aFollower.Element ) then
    with aFollower.Element as TPerson do
      Result := Format('%s, %s', [LastName, FirstName])
end;

procedure TDataModule1.FullNameRenderStubscribe(aFollower: TBoldFollower; Subscriber: TBoldSubscriber);
begin
  aFollower.Element.SubscribeToExpression('firstName', Subscriber, false);
  aFollower.Element.SubscribeToExpression('lastName', Subscriber, false);
end;

function TDataModule1.IsRichRendererGetAsCheckBoxState(aFollower: TBoldFollower): TCheckBoxState;
begin
  result := cbGrayed;
  if assigned(aFollower.Element) then
    with aFollower.Element as TPerson do
      if Assets > 10000 then
         Result := cbChecked
      else
         Result := cbUnChecked
end;

function TDataModule1.NameComparerCompare(item1,
  item2: TBoldElement): Integer;
begin
  Result := AnsiCompareText((Item1 as TPerson).LastName, (Item2 as TPerson).LastName);
  if Result = 0 then
    Result := AnsiCompareText((Item1 as TPerson).FirstName, (Item2 as TPerson).FirstName);
end;

procedure TDataModule1.NameComparerSubscribe(boldElement: TBoldElement;
  subscriber: TBoldSubscriber);
begin
  boldElement.SubscribeToExpression('firstName', Subscriber, false);
  boldElement.SubscribeToExpression('lastName', Subscriber, false);
end;

function TDataModule1.IsRichFilterFilter(
  element: TBoldElement): Boolean;
begin
  Result := False;
  if assigned( element ) then
    with element as TPerson do
      Result := Assets > 10000;
end;

procedure TDataModule1.NegativeRedRendererHoldsChangedValue(aFollower: TBoldFollower);
begin
  // What the renderer does by default: the value shown is marked as being
  // edited by this follower.
  if Assigned(aFollower.Value) then
    aFollower.Value.RegisterModifiedValueHolder(aFollower.Subscriber);
end;

procedure TDataModule1.NegativeRedRendererSetFont(aFollower: TBoldFollower; AFont: TFont);
begin
  if assigned(aFollower.Element) then
    with aFollower.Element as TPerson do
      if Assets < 0 then
        aFont.Color :=  clRed
      else
        aFont.Color := clBlue;
end;

procedure TDataModule1.IsRichFilterSubscribe(element: TBoldElement;
  subscriber: TBoldSubscriber);
begin
  Element.SubscribeToExpression('assets', Subscriber, False);
end;

procedure TDataModule1.IsRichRendererSubscribe(aFollower: TBoldFollower; Subscriber: TBoldSubscriber);
begin
  aFollower.Element.SubscribeToExpression('assets', Subscriber, False);
end;  

end.
