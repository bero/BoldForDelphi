unit Test.BoldSystemHandle;

{ Tests of TBoldSystemHandle that need no database: the jehoBCBoldTest system,
  activated and deactivated in memory. }

interface

uses
  SysUtils,
  BoldTestFramework,
  BoldElements,
  BoldExpressionHandle,
  jehoBoldTestDataModule;  // For TjehodmBoldTest

type
  {$IFNDEF FPC}
  [Category('Handles')]
  {$ENDIF}
  TTestBoldSystemHandle = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    // The lookup of named OCL definitions (%Name), as a TBoldOclRepository
    // installs it
    function LookUpOclDefinition(Name: string): string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestOclDefinitionLookUpAfterReactivation;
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

initialization
  BoldRegisterTest(TTestBoldSystemHandle);

end.
