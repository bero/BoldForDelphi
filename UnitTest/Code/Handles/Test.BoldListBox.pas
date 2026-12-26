unit Test.BoldListBox;

{ Tests for the VCL TBoldListBox (#162): the list box has an item per element
  of its list handle, follows a renamed, an added and a deleted element, and
  its selected item and the current element of the handle follow each other.
  The list box sits on a form that is created and never shown; Bold's display
  queue is run with TBoldQueueable.DisplayAll. The SQLite-backed BoldTestDM,
  BoldTestModel.

  Not covered, as for every headless test of a control: painting (the list
  box draws its items itself), focus, multiple selection and the keyboard and
  mouse handling of Windows.

  Windows only: TBoldListBox is a VCL control. On other platforms the unit is
  empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldListHandle,
  BoldListBox;

type
  [Category('Handles')]
  TTestBoldListBox = class(TBoldTestCase)
  private
    FListHandle: TBoldListHandle;
    FForm: TForm;
    FListBox: TBoldListBox;
    // SomeClass objects, in the order of the list handle
    FAlpha, FBeta, FGamma: TObject;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestHasAnItemPerElementOfTheListHandle;
    procedure TestAnItemFollowsARenamedElement;
    procedure TestTheListFollowsAnAddedAndADeletedElement;
    procedure TestTheItemsAfterAMovedElementKeepTheirText;
    procedure TestTheSelectedItemFollowsTheCurrentElementOfTheHandle;
    // A program sets ItemIndex
    procedure TestSettingTheItemIndexMovesTheHandle;
    // A user clicks an item: Windows selects it and the control gets Click
    procedure TestAClickOnAnItemMovesTheHandle;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Winapi.Messages,
  BoldSystem,
  BoldQueue,
  dmBoldTest,
  BoldTestModel;

type
  // Reaches the protected Click
  TBoldListBoxAccess = class(TBoldListBox);

{ TTestBoldListBox }

procedure TTestBoldListBox.SetUp;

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
  FListBox := TBoldListBox.Create(FForm);
  FListBox.Parent := FForm;
  FListBox.BoldHandle := FListHandle;
  FListBox.BoldRowProperties.Expression := 'aString';
end;

procedure TTestBoldListBox.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FListHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

procedure TTestBoldListBox.TestHasAnItemPerElementOfTheListHandle;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(3, FListBox.Items.Count, 'an item per element of the list handle');
  Assert.AreEqual('alpha', FListBox.Items[0]);
  Assert.AreEqual('beta', FListBox.Items[1]);
  Assert.AreEqual('gamma', FListBox.Items[2]);
end;

procedure TTestBoldListBox.TestAnItemFollowsARenamedElement;
begin
  TBoldQueueable.DisplayAll;
  // Still between alpha and gamma, so the order stays
  TSomeClass(FBeta).aString := 'beta, renamed';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(3, FListBox.Items.Count);
  Assert.AreEqual('beta, renamed', FListBox.Items[1]);
end;

procedure TTestBoldListBox.TestTheListFollowsAnAddedAndADeletedElement;
var
  Delta: TSomeClass;
begin
  TBoldQueueable.DisplayAll;
  Delta := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Delta.aString := 'delta';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(4, FListBox.Items.Count, 'an item for the new element');
  Assert.AreEqual('delta', FListBox.Items[2], 'at its place in the order of the list handle');

  Delta.Delete;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(3, FListBox.Items.Count, 'the item of the deleted element is gone');
  Assert.AreEqual('gamma', FListBox.Items[2]);
end;

procedure TTestBoldListBox.TestTheSelectedItemFollowsTheCurrentElementOfTheHandle;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(0, FListHandle.CurrentIndex, 'the handle starts at its first element');
  Assert.AreEqual(0, FListBox.ItemIndex, 'and so does the list box');

  FListHandle.CurrentIndex := 2;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(2, FListBox.ItemIndex);
  Assert.IsTrue(FListBox.CurrentBoldObject = FGamma, 'the current object of the list box');
end;

procedure TTestBoldListBox.TestSettingTheItemIndexMovesTheHandle;
begin
  TBoldQueueable.DisplayAll;
  FListBox.ItemIndex := 1;
  Assert.AreEqual(1, FListHandle.CurrentIndex);
  Assert.IsTrue(FListHandle.CurrentBoldObject = FBeta, 'the current object of the handle');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(1, FListBox.ItemIndex, 'and the list box stays there');
end;

procedure TTestBoldListBox.TestAClickOnAnItemMovesTheHandle;
begin
  TBoldQueueable.DisplayAll;
  // What Windows has done before the control gets Click: the item is selected
  FListBox.Perform(LB_SETCURSEL, 2, 0);
  TBoldListBoxAccess(FListBox).Click;
  Assert.AreEqual(2, FListHandle.CurrentIndex);
  Assert.IsTrue(FListHandle.CurrentBoldObject = FGamma, 'the current object of the handle');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(2, FListBox.ItemIndex, 'and the list box stays there');
end;

procedure TTestBoldListBox.TestTheItemsAfterAMovedElementKeepTheirText;
begin
  TBoldQueueable.DisplayAll;
  // Changes place with alpha; gamma stays where it is
  TSomeClass(FBeta).aString := 'a first one';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(3, FListBox.Items.Count);
  Assert.AreEqual('a first one', FListBox.Items[0]);
  Assert.AreEqual('alpha', FListBox.Items[1]);
  Assert.AreEqual('gamma', FListBox.Items[2], 'the item after the two that changed places');
end;

initialization
  BoldRegisterTest(TTestBoldListBox);

{$ENDIF}

end.
