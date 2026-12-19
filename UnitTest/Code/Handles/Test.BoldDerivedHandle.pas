unit Test.BoldDerivedHandle;

interface

uses
  Classes,
  BoldTestFramework,
  BoldElements,
  BoldSubscription,
  BoldDerivedHandle,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  {$IFNDEF FPC}
  [Category('Handles')]
  {$ENDIF}
  TTestBoldDerivedHandle = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FHandle: TBoldDerivedHandle;
    FDerivedObject: TClassA;
    FRootValue: TBoldElement;
    procedure DeriveTheObject(Sender: TComponent; RootValue: TBoldElement;
      ResultElement: TBoldIndirectElement; Subscriber: TBoldSubscriber);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // The value of the handle is what OnDeriveAndSubscribe puts in the
    // result, given the value of the root handle (#18)
    procedure TestValueIsWhatTheEventDerives;
  end;

implementation

uses
  SysUtils;

{ TTestBoldDerivedHandle }

procedure TTestBoldDerivedHandle.SetUp;
begin
  FDataModule := TjehodmBoldTest.Create(nil);
  FHandle := TBoldDerivedHandle.Create(nil);
  FHandle.RootHandle := FDataModule.BoldSystemHandle1;
  FDerivedObject := nil;
  FRootValue := nil;
end;

procedure TTestBoldDerivedHandle.TearDown;
begin
  FreeAndNil(FHandle);
  FreeAndNil(FDataModule);
end;

procedure TTestBoldDerivedHandle.DeriveTheObject(Sender: TComponent;
  RootValue: TBoldElement; ResultElement: TBoldIndirectElement;
  Subscriber: TBoldSubscriber);
begin
  FRootValue := RootValue;
  ResultElement.SetReferenceValue(FDerivedObject);
end;

procedure TTestBoldDerivedHandle.TestValueIsWhatTheEventDerives;
begin
  FDerivedObject := TClassA.Create(FDataModule.BoldSystemHandle1.System);
  FHandle.OnDeriveAndSubscribe := DeriveTheObject;
  Assert.IsTrue(FHandle.Value = FDerivedObject, 'the value is the object the event derived');
  Assert.IsTrue(FRootValue = FDataModule.BoldSystemHandle1.System,
    'the event got the value of the root handle, the system');
end;

initialization
  BoldRegisterTest(TTestBoldDerivedHandle);

end.
