unit Test.BoldStringsPropertyController;

{ Tests for the VCL TBoldStringsPropertyController (#162): a component
  without a window that keeps a TStrings property of another component, as
  the Items of a list box, in step with a list handle: a string per element,
  and the follower of the element as the object of the string.

  The component here is a plain TListBox on a form that is created and never
  shown; Bold's display queue is run with TBoldQueueable.DisplayAll. The
  SQLite-backed BoldTestDM, BoldTestModel: a SomeClass has aString.

  Not covered: strings that are changed by other means than the controller,
  which the controller answers with an exception inside the display queue.

  Windows only: the component here is a VCL control. On other platforms the
  unit is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  Vcl.StdCtrls,
  BoldTestFramework,
  BoldListHandle,
  BoldStringsPropertyController;

type
  [Category('Handles')]
  TTestBoldStringsPropertyController = class(TBoldTestCase)
  private
    FListHandle: TBoldListHandle;
    FForm: TForm;
    FListBox: TListBox;
    FController: TBoldStringsPropertyController;
    // SomeClass objects, in the order of the list handle
    FAlpha, FBeta, FGamma: TObject;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTheStringsGetAStringPerElement;
    procedure TestAStringFollowsARenamedElement;
    procedure TestTheStringsFollowAnAddedAndADeletedElement;
    procedure TestTheObjectOfAStringIsTheFollowerOfItsElement;
    procedure TestAFreedComponentIsForgotten;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  BoldSystem,
  BoldQueue,
  BoldControlPack,
  dmBoldTest,
  BoldTestModel;

{ TTestBoldStringsPropertyController }

procedure TTestBoldStringsPropertyController.SetUp;

  function NewSomeClass(const AString: string): TSomeClass;
  begin
    Result := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
    Result.aString := AString;
  end;

begin
  inherited;
  EnsureBoldTestDM;
  FAlpha := NewSomeClass('alpha');
  FBeta := NewSomeClass('beta');
  FGamma := NewSomeClass('gamma');

  FListHandle := TBoldListHandle.Create(nil);
  FListHandle.RootHandle := BoldTestDM.BoldSystemHandle1;
  FListHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FListHandle.Expression := 'SomeClass.allInstances->orderBy(aString)';

  FForm := TForm.CreateNew(nil);
  FListBox := TListBox.Create(FForm);
  FListBox.Parent := FForm;
  FController := TBoldStringsPropertyController.Create(FForm);
  FController.VCLComponent := FListBox;
  FController.PropertyName := 'Items';
  FController.BoldRowProperties.Expression := 'aString';
  FController.BoldHandle := FListHandle;
end;

procedure TTestBoldStringsPropertyController.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FListHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

procedure TTestBoldStringsPropertyController.TestTheStringsGetAStringPerElement;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(3, FListBox.Items.Count, 'a string per element of the list handle');
  Assert.AreEqual('alpha', FListBox.Items[0], False);
  Assert.AreEqual('beta', FListBox.Items[1], False);
  Assert.AreEqual('gamma', FListBox.Items[2], False);
end;

procedure TTestBoldStringsPropertyController.TestAStringFollowsARenamedElement;
begin
  TBoldQueueable.DisplayAll;
  // Still between alpha and gamma, so the order stays
  TSomeClass(FBeta).aString := 'beta, renamed';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(3, FListBox.Items.Count);
  Assert.AreEqual('beta, renamed', FListBox.Items[1], False);
end;

procedure TTestBoldStringsPropertyController.TestTheStringsFollowAnAddedAndADeletedElement;
var
  Delta: TSomeClass;
begin
  TBoldQueueable.DisplayAll;
  Delta := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Delta.aString := 'delta';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(4, FListBox.Items.Count, 'a string for the new element');
  Assert.AreEqual('delta', FListBox.Items[2], False, 'at its place in the order of the list handle');

  Delta.Delete;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(3, FListBox.Items.Count, 'the string of the deleted element is gone');
  Assert.AreEqual('gamma', FListBox.Items[2], False);
end;

procedure TTestBoldStringsPropertyController.TestTheObjectOfAStringIsTheFollowerOfItsElement;
var
  Follower: TObject;
begin
  TBoldQueueable.DisplayAll;
  Follower := FListBox.Items.Objects[2];
  Assert.IsTrue(Follower is TBoldFollower, 'a follower');
  Assert.IsTrue(TBoldFollower(Follower).Element = FGamma, 'of the element the string stands for');
end;

procedure TTestBoldStringsPropertyController.TestAFreedComponentIsForgotten;
var
  Delta: TSomeClass;
begin
  TBoldQueueable.DisplayAll;
  FreeAndNil(FListBox);
  Assert.IsNull(FController.VCLComponent, 'the controller has let go of the component');
  Assert.AreEqual('', FController.PropertyName, False, 'and of its property');
  // And a change of the list writes to nothing
  Delta := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Delta.aString := 'delta';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(4, FListHandle.Count);
end;

initialization
  BoldRegisterTest(TTestBoldStringsPropertyController);

{$ENDIF}

end.
