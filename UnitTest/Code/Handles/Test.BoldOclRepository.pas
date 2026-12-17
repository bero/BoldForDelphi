unit Test.BoldOclRepository;

{ Tests of TBoldOclRepository: the named OCL definitions (%Name) it gives a
  system handle, and that the handle stops asking it once it lets go. }

interface

uses
  SysUtils,
  BoldTestFramework,
  BoldSystem,
  BoldSystemRT,
  BoldHandles,
  BoldSystemHandle,
  BoldOclRepository,
  jehoBoldTestDataModule;  // For TjehodmBoldTest

type
  {$IFNDEF FPC}
  [Category('Handles')]
  {$ENDIF}
  TTestBoldOclRepository = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FRepository: TBoldOclRepository;
    function CreateRepository: TBoldOclRepository;
    function GetSystem: TBoldSystem;
    function TypeLevelErrorIn(TypeInfo: TBoldSystemTypeInfo): string;
    function TypeLevelError: string;
    function ObjectLevelError: string;
    procedure CheckLookUpWorks;
    procedure CheckNoLookUp(const Situation: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDetachedRepositoryIsNotLookedUp;
    procedure TestFreedRepositoryIsNotLookedUp;
    procedure TestFreedRepositoryIsNotLookedUpAfterReactivation;
    procedure TestFreeingEarlierRepositoryKeepsLaterOne;
    procedure TestTypeInfoHandleOutlivingSystemHandleDropsLookUp;
    procedure TestSharedTypeInfoHandleKeepsOtherSystemsRepository;
  end;

implementation

uses
  BoldDefs,
  BoldOclError,
  BoldCoreConsts;

const
  cDefinition = '%AllA';

function TTestBoldOclRepository.CreateRepository: TBoldOclRepository;
var
  Definition: TBoldOclDefinition;
begin
  Result := TBoldOclRepository.Create(nil);
  Definition := Result.OclDefinitions.Add as TBoldOclDefinition;
  Definition.Name := 'AllA';
  Definition.Expression := 'ClassA.allInstances';
end;

procedure TTestBoldOclRepository.SetUp;
begin
  FDataModule := TjehodmBoldTest.Create(nil);
  FRepository := CreateRepository;
  FRepository.SystemHandle := FDataModule.BoldSystemHandle1;
  FDataModule.BoldSystemHandle1.Active := True;
end;

procedure TTestBoldOclRepository.TearDown;
begin
  // The data module first, so the repository that is still there hears that
  // its system handle goes (Notification) and lets go without touching it
  FreeAndNil(FDataModule);
  FreeAndNil(FRepository);
end;

function TTestBoldOclRepository.GetSystem: TBoldSystem;
begin
  Result := FDataModule.BoldSystemHandle1.System;
end;

// The message of evaluating %AllA with the evaluator of the system type info
// (type-level OCL, as TBoldExpressionHandle.StaticBoldType), '' when it works
function TTestBoldOclRepository.TypeLevelErrorIn(TypeInfo: TBoldSystemTypeInfo): string;
begin
  Result := '';
  try
    TypeInfo.Evaluator.ExpressionType(cDefinition, TypeInfo, True);
  except
    on E: EBoldOCLError do
      Result := E.Message;
  end;
end;

function TTestBoldOclRepository.TypeLevelError: string;
begin
  Result := TypeLevelErrorIn(GetSystem.BoldSystemTypeInfo);
end;

// The same with the evaluator of the system (OCL on objects). TBoldElement
// raises its OCL errors as EBold, with the expression in front.
function TTestBoldOclRepository.ObjectLevelError: string;
begin
  Result := '';
  try
    GetSystem.EvaluateExpressionAsDirectElement(cDefinition);
  except
    on E: EBold do
      Result := E.Message;
  end;
end;

procedure TTestBoldOclRepository.CheckLookUpWorks;
begin
  Assert.AreEqual('', TypeLevelError, 'precondition: type-level OCL finds ' + cDefinition);
  Assert.AreEqual('', ObjectLevelError, 'precondition: OCL on objects finds ' + cDefinition);
end;

// #161: SetSystemHandle(nil) and Destroy left the lookup of the repository
// installed on the system handle. The handle went on asking a repository it
// no longer had, or one that was freed.
procedure TTestBoldOclRepository.CheckNoLookUp(const Situation: string);
var
  Expected: string;
begin
  Expected := Format(sCannotFindOCLDefinitionWithoutRepository, [cDefinition]);
  Assert.AreEqual(Expected, TypeLevelError,
    Situation + ': type-level OCL must no longer ask the repository');
  Assert.AreEqual(Format(sOCLExpressionError, [cDefinition, BOLDCRLF, Expected]), ObjectLevelError,
    Situation + ': OCL on objects must no longer ask the repository');
end;

procedure TTestBoldOclRepository.TestDetachedRepositoryIsNotLookedUp;
begin
  CheckLookUpWorks;
  FRepository.SystemHandle := nil;
  CheckNoLookUp('after SystemHandle := nil');
end;

procedure TTestBoldOclRepository.TestFreedRepositoryIsNotLookedUp;
begin
  CheckLookUpWorks;
  FreeAndNil(FRepository);
  CheckNoLookUp('after the repository was freed');
end;

// The system handle gives the lookup to the evaluator of every system it
// activates, and the system type info to every evaluator it creates (#156)
procedure TTestBoldOclRepository.TestFreedRepositoryIsNotLookedUpAfterReactivation;
begin
  CheckLookUpWorks;
  FreeAndNil(FRepository);
  FDataModule.BoldSystemHandle1.Active := False;
  FDataModule.BoldSystemHandle1.Active := True;
  CheckNoLookUp('after the repository was freed and the system handle activated again');
end;

// A system handle asks one repository: the last one attached. One attached
// earlier must not take the lookup of the later one away when it lets go.
procedure TTestBoldOclRepository.TestFreeingEarlierRepositoryKeepsLaterOne;
var
  Later: TBoldOclRepository;
begin
  Later := CreateRepository;
  try
    Later.SystemHandle := FDataModule.BoldSystemHandle1;
    FreeAndNil(FRepository);
    Assert.AreEqual('', TypeLevelError,
      'type-level OCL must still find ' + cDefinition + ' in the repository attached later');
    Assert.AreEqual('', ObjectLevelError,
      'OCL on objects must still find ' + cDefinition + ' in the repository attached later');
  finally
    Later.Free;
  end;
end;

// The system handle hands the lookup on to its type info handle, which can
// outlive it (a data module with the model, shared by forms with a system
// handle and a repository each). Once both are gone, the type info handle
// must not ask the freed repository.
procedure TTestBoldOclRepository.TestTypeInfoHandleOutlivingSystemHandleDropsLookUp;
var
  TypeInfoHandle: TBoldSystemTypeInfoHandle;
begin
  CheckLookUpWorks;
  TypeInfoHandle := FDataModule.BoldSystemTypeInfoHandle1;
  FreeAndNil(FDataModule.BoldSystemHandle1);
  FreeAndNil(FRepository);
  Assert.AreEqual(Format(sCannotFindOCLDefinitionWithoutRepository, [cDefinition]),
    TypeLevelErrorIn(TypeInfoHandle.StaticSystemTypeInfo),
    'the type info handle must no longer ask the repository of a system handle that is gone');
end;

// Several system handles can share one type info handle (one model, several
// systems), each with its own repository. The type info handle asks the
// repository installed last; another system handle letting go of its own
// repository must leave that one in place.
procedure TTestBoldOclRepository.TestSharedTypeInfoHandleKeepsOtherSystemsRepository;
var
  SecondHandle: TBoldSystemHandle;
  Later: TBoldOclRepository;
begin
  Later := nil;
  SecondHandle := TBoldSystemHandle.Create(nil);
  try
    SecondHandle.SystemTypeInfoHandle := FDataModule.BoldSystemTypeInfoHandle1;
    Later := CreateRepository;
    Later.SystemHandle := SecondHandle;
    FRepository.SystemHandle := nil;
    Assert.AreEqual('', TypeLevelErrorIn(FDataModule.BoldSystemTypeInfoHandle1.StaticSystemTypeInfo),
      'type-level OCL through the shared type info handle must still find ' + cDefinition +
      ' in the repository of the other system handle');
  finally
    Later.Free;
    SecondHandle.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldOclRepository);

end.
