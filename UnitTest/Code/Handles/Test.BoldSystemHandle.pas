unit Test.BoldSystemHandle;

{ Tests of TBoldSystemHandle that need no database: the jehoBCBoldTest system,
  activated and deactivated in memory. }

interface

uses
  SysUtils,
  BoldTestFramework,
  BoldElements,
  BoldSubscription,
  BoldSystemRT,
  BoldExpressionHandle,
  jehoBoldTestDataModule;  // For TjehodmBoldTest

type
  {$IFNDEF FPC}
  [Category('Handles')]
  {$ENDIF}
  TTestBoldSystemHandle = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    fEvaluatorDestroyed: Boolean;
    // The lookup of named OCL definitions (%Name), as a TBoldOclRepository
    // installs it
    function LookUpOclDefinition(Name: string): string;
    procedure EvaluatorEvent(Originator: TObject; OriginalEvent: TBoldEvent;
      RequestedEvent: TBoldRequestedEvent);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestOclDefinitionLookUpAfterReactivation;
    procedure TestDestroyingTheSystemFreesTheTypeInfoEvaluator;
  end;

implementation

const
  cDefinitionName = 'AllA';

procedure TTestBoldSystemHandle.SetUp;
begin
  FDataModule := TjehodmBoldTest.Create(nil);
end;

procedure TTestBoldSystemHandle.TearDown;
begin
  FreeAndNil(FDataModule);
end;

function TTestBoldSystemHandle.LookUpOclDefinition(Name: string): string;
begin
  if Name = cDefinitionName then
    Result := 'ClassA.allInstances'
  else
    Result := '';
end;

procedure TTestBoldSystemHandle.TestOclDefinitionLookUpAfterReactivation;
var
  Handle: TBoldExpressionHandle;
  TypeBefore, TypeAfter: TBoldElementTypeInfo;
begin
  FDataModule.BoldSystemHandle1.InstallOclDefinitionLookUp(LookUpOclDefinition);
  Handle := TBoldExpressionHandle.Create(FDataModule);
  Handle.RootHandle := FDataModule.BoldSystemHandle1;
  Handle.Expression := '%' + cDefinitionName;

  FDataModule.BoldSystemHandle1.Active := True;
  TypeBefore := Handle.StaticBoldType;
  Assert.IsNotNull(TypeBefore,
    'precondition: the expression handle finds the type of %' + cDefinitionName +
    ' while the first system is active');

  // #156: TBoldSystem.Destroy frees the evaluator of the system type info. The
  // one TBoldSystemTypeInfo.GetEvaluator creates next did not get the lookup,
  // and type-level OCL (StaticBoldType here) goes through it: "Can not find
  // OCL definition for %AllA, no repository installed".
  FDataModule.BoldSystemHandle1.Active := False;
  FDataModule.BoldSystemHandle1.Active := True;
  try
    TypeAfter := Handle.StaticBoldType;
  except
    on E: Exception do
    begin
      Assert.Fail('StaticBoldType of %' + cDefinitionName +
        ' after the system handle was deactivated and activated again raised ' +
        E.ClassName + ': ' + E.Message);
      Exit;
    end;
  end;
  Assert.AreSame(TypeBefore, TypeAfter,
    'the type of %' + cDefinitionName + ' must not change when the system is replaced');
end;

procedure TTestBoldSystemHandle.EvaluatorEvent(Originator: TObject; OriginalEvent: TBoldEvent;
  RequestedEvent: TBoldRequestedEvent);
begin
  if OriginalEvent = beDestroying then
    fEvaluatorDestroyed := True;
end;

// #35: the evaluator of the system type info is a publisher. A data module
// that owns the type info handle can be freed after BoldSubscription's
// finalization, whose leak check then reported it ("PublisherCount = 1",
// "Leaks: TBoldOcl"). Destroying the system frees that evaluator; the type
// info makes a new one when one is asked for (with the lookup, #156).
procedure TTestBoldSystemHandle.TestDestroyingTheSystemFreesTheTypeInfoEvaluator;
var
  TypeInfo: TBoldSystemTypeInfo;
  Subscriber: TBoldPassthroughSubscriber;
begin
  FDataModule.BoldSystemHandle1.Active := True;
  TypeInfo := FDataModule.BoldSystemTypeInfoHandle1.StaticSystemTypeInfo;
  Assert.IsTrue(FDataModule.BoldSystemHandle1.System.BoldSystemTypeInfo = TypeInfo,
    'precondition: the system runs on the type info of the handle');
  fEvaluatorDestroyed := False;
  Subscriber := TBoldPassthroughSubscriber.Create(EvaluatorEvent);
  try
    TypeInfo.Evaluator.AddSubscription(Subscriber, beDestroying, beDestroying);
    FDataModule.BoldSystemHandle1.Active := False;
    Assert.IsTrue(fEvaluatorDestroyed, 'destroying the system must free the evaluator of its type info');
    Assert.IsNotNull(TypeInfo.Evaluator, 'the type info makes a new evaluator when one is asked for');
  finally
    Subscriber.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldSystemHandle);

end.
