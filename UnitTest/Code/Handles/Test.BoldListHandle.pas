unit Test.BoldListHandle;

interface

uses
  Classes,
  BoldTestFramework,
  BoldSystem,
  BoldSystemRT,
  BoldElements,
  BoldListHandle,
  BoldSortedHandle,
  BoldFilteredHandle,
  jehoBCBoldTest,
  jehoBoldTestDataModule;  // For TjehodmBoldTest

type
  {$IFNDEF FPC}
  [Category('Handles')]
  {$ENDIF}
  TTestBoldListHandle = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    function GetSystem: TBoldSystem;
    function GetListHandle: TBoldListHandle;
    function ClassAExtent: TBoldObjectList;
    function CompareNothing(Item1, Item2: TBoldElement): Integer;
    function PassAll(Element: TBoldElement): Boolean;
    procedure CheckMutableList(ASort, AFilter: Boolean);
  private
    // TestAssigningTheSameFilterAgainFiltersAgain
    FPassNone: Boolean;
    function PassUnlessNone(Element: TBoldElement): Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Tests for TBoldListHandle using DFM-configured handle
    procedure TestListHandleNotNil;
    procedure TestListHandleCountEmpty;
    procedure TestListHandleCountWithObjects;
    procedure TestListHandleObjectListProperty;
    procedure TestListHandleFirst;
    procedure TestListHandleLast;
    procedure TestListHandleNavigation;
    procedure TestListHandleExpression;
    procedure TestListHandleCurrentElement;
    procedure TestListHandleHandleValue;
    procedure TestListHandleBoldType;
    procedure TestListHandleEnabled;
    procedure TestListHandleCurrentBoldObject;

    // The tests above all use the handle streamed from the DFM, which starts
    // out disabled and therefore never derives while it is being constructed.
    // A handle constructed in code starts enabled, so its constructor derives.
    procedure TestListHandleCreatedInCode;
    procedure TestListHandleConstructionDoesNotDerive;

    // MutableList is the list a new element goes into. With a comparer or a
    // filter, List is a sorted or filtered copy that cannot be changed, and
    // MutableList is the list the copy was made from (#142).
    procedure TestMutableListWithoutComparerOrFilterIsTheList;
    procedure TestMutableListWithAComparerIsTheListBeforeIt;
    procedure TestMutableListWithAFilterIsTheListBeforeIt;
    procedure TestMutableListWithAComparerAndAFilterIsTheListBeforeThem;
    // The case of the old jehoTestMutableList: a navigator asked for the
    // mutable list while the system of the handle was not active yet
    procedure TestMutableListWithAComparerIsNilWhileTheRootHandleHasNoValue;

    // ObjectList and MutableObjectList are nil when the list holds values
    // that are not objects (#17)
    procedure TestObjectListsOfAListOfAttributesAreNil;

    // Assigning the same comparer again sorts again; the same filter again
    // filters again, so that a filter whose condition changed can be applied
    // (#140: the column filters of the Bold grids)
    procedure TestAssigningTheSameFilterAgainFiltersAgain;
  end;

implementation

uses
  SysUtils,
  BoldSubscription,
  BoldSystemHandle,
  BoldDefs;

type
  // Counts derivations so a test can show whether a handle derives while it
  // is still being constructed.
  TDeriveCountingListHandle = class(TBoldListHandle)
  private
    fDeriveCount: Integer;
  protected
    procedure DeriveAndSubscribe(DerivedObject: TObject; Subscriber: TBoldSubscriber); override;
  public
    property DeriveCount: Integer read fDeriveCount;
  end;

{ TDeriveCountingListHandle }

procedure TDeriveCountingListHandle.DeriveAndSubscribe(DerivedObject: TObject; Subscriber: TBoldSubscriber);
begin
  Inc(fDeriveCount);
  inherited;
end;

{ TTestBoldListHandle }

procedure TTestBoldListHandle.SetUp;
begin
  FDataModule := TjehodmBoldTest.Create(nil);
end;

procedure TTestBoldListHandle.TearDown;
begin
  FreeAndNil(FDataModule);
end;

function TTestBoldListHandle.GetSystem: TBoldSystem;
begin
  Result := FDataModule.BoldSystemHandle1.System;
end;

function TTestBoldListHandle.GetListHandle: TBoldListHandle;
begin
  Result := FDataModule.BoldListHandle1;
end;

procedure TTestBoldListHandle.TestListHandleNotNil;
begin
  // Ensure system is active by accessing it
  Assert.IsNotNull(GetSystem, 'System should be active');

  Assert.IsNotNull(GetListHandle, 'BoldListHandle1 should not be nil');
  Assert.IsNotNull(GetListHandle.StaticSystemHandle, 'StaticSystemHandle should be set');
  Assert.IsTrue(GetListHandle.Enabled, 'Handle should be enabled');
end;

procedure TTestBoldListHandle.TestListHandleCountEmpty;
begin
  // Ensure system is active
  Assert.IsNotNull(GetSystem, 'System should be active');
  // No objects created yet
  Assert.AreEqual(0, GetListHandle.Count, 'Count should be 0 when no objects exist');
end;

procedure TTestBoldListHandle.TestListHandleCountWithObjects;
var
  List: TBoldList;
  ClassTypeInfo: TBoldClassTypeInfo;
  DirectList: TBoldObjectList;
  DirectCount: Integer;
begin
  // Create some objects
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);

  // Debug: Check system directly - are objects actually in the system?
  ClassTypeInfo := GetSystem.BoldSystemTypeInfo.TopSortedClasses.ItemsByExpressionName['ClassA'];
  DirectList := GetSystem.Classes[ClassTypeInfo.TopSortedIndex];
  DirectCount := DirectList.Count;  // <-- Breakpoint here, check DirectCount

  Assert.AreEqual(3, DirectCount, 'System should have 3 ClassA instances directly');

  // Now check via handle
  List := GetListHandle.List;  // <-- Breakpoint here, step into to see derivation
  Assert.IsNotNull(List, 'List should not be nil');
  Assert.AreEqual(3, List.Count, 'List should contain 3 objects');
  Assert.AreEqual(3, GetListHandle.Count, 'Count should be 3 after creating 3 objects');
end;

procedure TTestBoldListHandle.TestListHandleObjectListProperty;
begin
  // Create an object
  TClassA.Create(GetSystem);

  // Test the ObjectList property (exercises AsObjectList helper)
  Assert.IsNotNull(GetListHandle.ObjectList, 'ObjectList should not be nil');
  Assert.IsTrue(GetListHandle.ObjectList is TBoldObjectList, 'ObjectList should be TBoldObjectList');
  Assert.AreEqual(1, GetListHandle.ObjectList.Count, 'ObjectList should have 1 item');
end;

procedure TTestBoldListHandle.TestListHandleFirst;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);

  GetListHandle.First;
  Assert.AreEqual(0, GetListHandle.CurrentIndex, 'First should set CurrentIndex to 0');
end;

procedure TTestBoldListHandle.TestListHandleLast;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);

  GetListHandle.Last;
  Assert.AreEqual(2, GetListHandle.CurrentIndex, 'Last should set CurrentIndex to Count-1');
end;

procedure TTestBoldListHandle.TestListHandleNavigation;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);

  GetListHandle.First;
  Assert.IsTrue(GetListHandle.HasNext, 'HasNext should be true at first item');
  Assert.IsFalse(GetListHandle.HasPrior, 'HasPrior should be false at first item');

  GetListHandle.Next;
  Assert.IsFalse(GetListHandle.HasNext, 'HasNext should be false at last item');
  Assert.IsTrue(GetListHandle.HasPrior, 'HasPrior should be true at last item');

  GetListHandle.Prior;
  Assert.AreEqual(0, GetListHandle.CurrentIndex, 'Prior should move back to index 0');
end;

procedure TTestBoldListHandle.TestListHandleExpression;
begin
  // Expression is set in DFM to 'ClassA.allInstances'
  Assert.AreEqual('ClassA.allInstances', GetListHandle.Expression, 'Expression should be set');
end;

procedure TTestBoldListHandle.TestListHandleCurrentElement;
begin
  TClassA.Create(GetSystem);
  GetListHandle.First;
  Assert.IsTrue(GetListHandle.CurrentIndex >= 0, 'CurrentIndex should be valid after First');
end;

procedure TTestBoldListHandle.TestListHandleHandleValue;
begin
  TClassA.Create(GetSystem);
  // Value property returns the current list element
  Assert.IsNotNull(GetListHandle.Value, 'Value should not be nil when list has elements');
end;

procedure TTestBoldListHandle.TestListHandleBoldType;
begin
  Assert.IsNotNull(GetListHandle.BoldType, 'BoldType should not be nil');
end;

procedure TTestBoldListHandle.TestListHandleEnabled;
begin
  Assert.IsTrue(GetListHandle.Enabled, 'Handle should be enabled by default');
  GetListHandle.Enabled := False;
  Assert.IsFalse(GetListHandle.Enabled, 'Handle should be disabled');
  GetListHandle.Enabled := True;
  Assert.IsTrue(GetListHandle.Enabled, 'Handle should be re-enabled');
end;

procedure TTestBoldListHandle.TestListHandleCurrentBoldObject;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  GetListHandle.First;
  Assert.AreEqual(0, GetListHandle.CurrentIndex, 'Should be at first');
  GetListHandle.Last;
  Assert.AreEqual(1, GetListHandle.CurrentIndex, 'Should be at last');
end;

procedure TTestBoldListHandle.TestListHandleCreatedInCode;
var
  Handle: TBoldListHandle;
begin
  Handle := TBoldListHandle.Create(nil);
  try
    Assert.IsNotNull(Handle, 'A list handle must be constructible in code');
    Assert.AreEqual(0, Handle.Count, 'A handle without a root handle holds no elements');
  finally
    Handle.Free;
  end;
end;

procedure TTestBoldListHandle.TestListHandleConstructionDoesNotDerive;
var
  Handle: TDeriveCountingListHandle;
begin
  // A handle has no root handle yet while it is being constructed, so a
  // derivation started from the constructor can only produce an empty list.
  Handle := TDeriveCountingListHandle.Create(nil);
  try
    Assert.AreEqual(0, Handle.DeriveCount,
      'Construction must not derive before the handle is fully built');
  finally
    Handle.Free;
  end;
end;

function TTestBoldListHandle.ClassAExtent: TBoldObjectList;
begin
  Result := GetSystem.Classes[GetSystem.BoldSystemTypeInfo.TopSortedClasses.ItemsByExpressionName['ClassA'].TopSortedIndex];
end;

function TTestBoldListHandle.CompareNothing(Item1, Item2: TBoldElement): Integer;
begin
  Result := 0;
end;

function TTestBoldListHandle.PassAll(Element: TBoldElement): Boolean;
begin
  Result := True;
end;

function TTestBoldListHandle.PassUnlessNone(Element: TBoldElement): Boolean;
begin
  Result := not FPassNone;
end;

procedure TTestBoldListHandle.CheckMutableList(ASort, AFilter: Boolean);
var
  Comparer: TBoldComparer;
  Filter: TBoldFilter;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Comparer := nil;
  Filter := nil;
  try
    if ASort then
    begin
      Comparer := TBoldComparer.Create(nil);
      Comparer.OnCompare := CompareNothing;
      GetListHandle.BoldComparer := Comparer;
    end;
    if AFilter then
    begin
      Filter := TBoldFilter.Create(nil);
      Filter.OnFilter := PassAll;
      GetListHandle.BoldFilter := Filter;
    end;
    Assert.AreEqual(2, GetListHandle.Count, 'the handle shows both objects');
    Assert.AreEqual(ASort or AFilter, GetListHandle.List <> ClassAExtent,
      'List is a copy exactly when there is a comparer or a filter');
    Assert.IsTrue(GetListHandle.MutableList = ClassAExtent,
      'MutableList is the extent of ClassA, the list of the expression');
    Assert.IsTrue(GetListHandle.MutableList.CanCreateNew, 'and a new object can be added to it');
    Assert.IsTrue(GetListHandle.MutableObjectList = ClassAExtent,
      'MutableObjectList is the same list, as an object list');
  finally
    GetListHandle.BoldComparer := nil;
    GetListHandle.BoldFilter := nil;
    Comparer.Free;
    Filter.Free;
  end;
end;

procedure TTestBoldListHandle.TestMutableListWithoutComparerOrFilterIsTheList;
begin
  CheckMutableList(False, False);
end;

procedure TTestBoldListHandle.TestMutableListWithAComparerIsTheListBeforeIt;
begin
  CheckMutableList(True, False);
end;

procedure TTestBoldListHandle.TestMutableListWithAFilterIsTheListBeforeIt;
begin
  CheckMutableList(False, True);
end;

procedure TTestBoldListHandle.TestMutableListWithAComparerAndAFilterIsTheListBeforeThem;
begin
  CheckMutableList(True, True);
end;

procedure TTestBoldListHandle.TestMutableListWithAComparerIsNilWhileTheRootHandleHasNoValue;
var
  SystemHandle: TBoldSystemHandle;
  Comparer: TBoldComparer;
  Handle: TBoldListHandle;
begin
  SystemHandle := TBoldSystemHandle.Create(nil);
  Comparer := TBoldComparer.Create(nil);
  Handle := TBoldListHandle.Create(nil);
  try
    // A system handle that knows its model and is not active: it has no value
    SystemHandle.SystemTypeInfoHandle := FDataModule.BoldSystemHandle1.SystemTypeInfoHandle;
    Assert.IsFalse(SystemHandle.Active, 'the system handle is not active');
    Handle.RootHandle := SystemHandle;
    Handle.BoldComparer := Comparer;
    Handle.Expression := 'ClassA.allInstances';
    Assert.IsNull(Handle.MutableList, 'no list to add to, and no error');
    Assert.AreEqual(0, Handle.Count);
  finally
    Handle.Free;
    Comparer.Free;
    SystemHandle.Free;
  end;
end;

procedure TTestBoldListHandle.TestObjectListsOfAListOfAttributesAreNil;
begin
  TClassA.Create(GetSystem).aString := 'one';
  TClassA.Create(GetSystem).aString := 'two';
  GetListHandle.Expression := 'ClassA.allInstances.aString';
  Assert.IsNotNull(GetListHandle.List, 'the handle has a list');
  Assert.AreEqual(2, GetListHandle.Count, 'of the two strings');
  Assert.IsFalse(GetListHandle.List is TBoldObjectList, 'which holds no objects');
  Assert.IsNull(GetListHandle.ObjectList, 'so ObjectList is nil');
  Assert.IsNull(GetListHandle.MutableObjectList, 'and so is MutableObjectList');
end;

procedure TTestBoldListHandle.TestAssigningTheSameFilterAgainFiltersAgain;
var
  Filter: TBoldFilter;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Filter := TBoldFilter.Create(nil);
  try
    Filter.OnFilter := PassUnlessNone;
    GetListHandle.BoldFilter := Filter;
    Assert.AreEqual(2, GetListHandle.Count, 'the filter passes both');
    FPassNone := True;
    Assert.AreEqual(2, GetListHandle.Count, 'a changed condition alone does not filter again');
    GetListHandle.BoldFilter := Filter;
    Assert.AreEqual(0, GetListHandle.Count, 'assigning the same filter again does');
  finally
    GetListHandle.BoldFilter := nil;
    Filter.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldListHandle);

end.
