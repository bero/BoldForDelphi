unit Test.BoldGrid;

{ Tests for the VCL TBoldGrid (#142): Down at the last row of a grid with
  AddNewAtEnd adds an object to the list of the grid's handle. The grid sits
  on a form that is created and never shown. The SQLite-backed BoldTestDM,
  BoldTestModel: a SomeClass has a parent and children.

  Windows only: TBoldGrid is a VCL control. On other platforms the unit is
  empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldElements,
  BoldListHandle,
  BoldSortedHandle,
  BoldGrid;

type
  [Category('Handles')]
  TTestBoldGrid = class(TBoldTestCase)
  private
    FMasterHandle: TBoldListHandle;
    FDetailHandle: TBoldListHandle;
    FComparer: TBoldComparer;
    FForm: TForm;
    FGrid: TBoldGrid;
    FParent: TObject;
    function CompareByStringDescending(Item1, Item2: TBoldElement): Integer;
    function ObjectCount: Integer;
    procedure PressDownAtTheLastRow;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAddNewAtEndLinksTheNewObjectToTheMaster;
    // With a comparer on the detail handle, its List is a sorted copy that
    // cannot be added to: the new object goes into the master's role
    procedure TestAddNewAtEndOnASortedDetailLinksTheNewObjectToTheMaster;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Winapi.Windows,
  BoldSystem,
  BoldQueue,
  dmBoldTest,
  BoldTestModel;

type
  // Reaches the protected KeyDown and FixedRows
  TBoldGridAccess = class(TBoldGrid);

{ TTestBoldGrid }

procedure TTestBoldGrid.SetUp;
const
  cChildren: array[0..1] of string = ('first', 'second');
var
  Sys: TBoldSystem;
  Parent, Child: TSomeClass;
  i: Integer;
begin
  inherited;
  EnsureBoldTestDM;
  Sys := BoldTestDM.BoldSystemHandle1.System;
  Parent := TSomeClass.Create(Sys);
  Parent.aString := 'the parent';
  for i := 0 to High(cChildren) do
  begin
    Child := TSomeClass.Create(Sys);
    Child.aString := cChildren[i];
    Child.parent := Parent;
  end;
  FParent := Parent;

  FMasterHandle := TBoldListHandle.Create(nil);
  FMasterHandle.RootHandle := BoldTestDM.BoldSystemHandle1;
  FMasterHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FMasterHandle.Expression := 'SomeClass.allInstances->select(child->notEmpty)';
  FDetailHandle := TBoldListHandle.Create(nil);
  FDetailHandle.RootHandle := FMasterHandle;
  FDetailHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FDetailHandle.Expression := 'child';

  FForm := TForm.CreateNew(nil);
  FGrid := TBoldGrid.Create(FForm);
  FGrid.Parent := FForm;
  FGrid.AddNewAtEnd := True;
  FGrid.BoldHandle := FDetailHandle;
end;

procedure TTestBoldGrid.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FDetailHandle);
  FreeAndNil(FMasterHandle);
  FreeAndNil(FComparer);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

{ Descending, so that the sorted order is not the order of the role }
function TTestBoldGrid.CompareByStringDescending(Item1, Item2: TBoldElement): Integer;
begin
  Result := CompareStr(TSomeClass(Item2).aString, TSomeClass(Item1).aString);
end;

function TTestBoldGrid.ObjectCount: Integer;
begin
  Result := BoldTestDM.BoldSystemHandle1.System.EvaluateExpressionAsInteger('SomeClass.allInstances->size');
end;

procedure TTestBoldGrid.PressDownAtTheLastRow;
var
  Key: Word;
begin
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FMasterHandle.CurrentBoldObject = FParent, 'the master handle is on the parent');
  Assert.AreEqual(2, FGrid.RowCount - TBoldGridAccess(FGrid).FixedRows, 'a row per child');
  FGrid.Row := FGrid.RowCount - 1;
  Key := VK_DOWN;
  TBoldGridAccess(FGrid).KeyDown(Key, []);
  TBoldQueueable.DisplayAll;
end;

procedure TTestBoldGrid.TestAddNewAtEndLinksTheNewObjectToTheMaster;
begin
  PressDownAtTheLastRow;
  Assert.AreEqual(3, TSomeClass(FParent).child.Count, 'the master has a third child');
  Assert.AreEqual(4, ObjectCount, 'and no other object was made');
  Assert.AreEqual(3, FGrid.RowCount - TBoldGridAccess(FGrid).FixedRows, 'the grid has a row for it');
end;

procedure TTestBoldGrid.TestAddNewAtEndOnASortedDetailLinksTheNewObjectToTheMaster;
begin
  FComparer := TBoldComparer.Create(nil);
  FComparer.OnCompare := CompareByStringDescending;
  FDetailHandle.BoldComparer := FComparer;
  PressDownAtTheLastRow;
  Assert.AreEqual(3, TSomeClass(FParent).child.Count, 'the master has a third child');
  Assert.AreEqual(4, ObjectCount, 'and no other object was made');
  Assert.AreEqual(3, FGrid.RowCount - TBoldGridAccess(FGrid).FixedRows, 'the grid has a row for it');
end;

initialization
  BoldRegisterTest(TTestBoldGrid);

{$ENDIF}

end.
