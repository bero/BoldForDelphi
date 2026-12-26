unit Test.BoldComboBox;

{ Tests for the VCL TBoldComboBox (#162), set up the way a combo box is used
  to choose a related object: it lists the elements of a list handle, shows
  the value of its handle, and choosing an item sets the value. The combo box
  sits on a form that is created and never shown; Bold's display queue is run
  with TBoldQueueable.DisplayAll. The SQLite-backed BoldTestDM, BoldTestModel:
  a SomeClass has a parent.

  Not covered, as for every headless test of a control: painting, focus, the
  drop-down window and the keyboard and mouse handling of Windows. A choice
  is made as the control itself reports one: the item index is set and the
  control's Click runs, which sends it the CBN_SELCHANGE of a selection.

  Windows only: TBoldComboBox is a VCL control. On other platforms the unit
  is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldListHandle,
  BoldReferenceHandle,
  BoldComboBox;

type
  [Category('Handles')]
  TTestBoldComboBox = class(TBoldTestCase)
  private
    FListHandle: TBoldListHandle;
    FValueHandle: TBoldReferenceHandle;
    FForm: TForm;
    FCombo: TBoldComboBox;
    // SomeClass objects: the three to choose from, and the one whose parent is chosen
    FAlpha, FBeta, FGamma, FChild: TObject;
    procedure Choose(AIndex: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestListsTheElementsOfTheListHandle;
    procedure TestTheTextIsTheValue;
    procedure TestTheTextFollowsAChangeOfTheValue;
    procedure TestChoosingAnItemSetsTheValue;
    procedure TestAnItemFollowsARenamedElement;
    procedure TestTheListFollowsAnAddedAndADeletedElement;
    procedure TestTheItemsAfterAMovedElementKeepTheirText;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Vcl.StdCtrls,
  BoldControlsDefs,
  BoldSystem,
  BoldQueue,
  dmBoldTest,
  BoldTestModel;

type
  // Reaches the protected Click
  TBoldComboBoxAccess = class(TBoldComboBox);

{ TTestBoldComboBox }

procedure TTestBoldComboBox.SetUp;

  function NewSomeClass(const AString: string): TSomeClass;
  begin
    Result := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
    Result.aString := AString;
  end;

begin
  inherited;
  EnsureBoldTestDM;
  // The names sort in this order, and the child's name after them
  FAlpha := NewSomeClass('alpha');
  FBeta := NewSomeClass('beta');
  FGamma := NewSomeClass('gamma');
  FChild := NewSomeClass('the child');
  TSomeClass(FChild).parent := TSomeClass(FAlpha);

  FListHandle := TBoldListHandle.Create(nil);
  FListHandle.RootHandle := BoldTestDM.BoldSystemHandle1;
  FListHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FListHandle.Expression := 'SomeClass.allInstances->orderBy(aString)';

  FValueHandle := TBoldReferenceHandle.Create(nil);
  FValueHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FValueHandle.StaticValueTypeName := 'SomeClass';
  FValueHandle.Value := TSomeClass(FChild);

  FForm := TForm.CreateNew(nil);
  FCombo := TBoldComboBox.Create(FForm);
  FCombo.Parent := FForm;
  FCombo.Style := csDropDownList;
  FCombo.BoldListHandle := FListHandle;
  FCombo.BoldRowProperties.Expression := 'aString';
  FCombo.BoldHandle := FValueHandle;
  FCombo.BoldProperties.Expression := 'parent.aString';
  FCombo.BoldSelectChangeAction := bdcsSetValue;
  FCombo.BoldSetValueExpression := 'parent';
end;

procedure TTestBoldComboBox.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FValueHandle);
  FreeAndNil(FListHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

{ The item index as the list of the control sets it, then the control's own
  report of a selection }
procedure TTestBoldComboBox.Choose(AIndex: Integer);
begin
  FCombo.ItemIndex := AIndex;
  TBoldComboBoxAccess(FCombo).Click;
end;

procedure TTestBoldComboBox.TestListsTheElementsOfTheListHandle;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(4, FCombo.Items.Count, 'an item per element of the list handle');
  Assert.AreEqual('alpha', FCombo.Items[0]);
  Assert.AreEqual('beta', FCombo.Items[1]);
  Assert.AreEqual('gamma', FCombo.Items[2]);
  Assert.AreEqual('the child', FCombo.Items[3]);
end;

procedure TTestBoldComboBox.TestTheTextIsTheValue;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('alpha', FCombo.Text, 'the name of the parent');
  Assert.AreEqual(0, FCombo.ItemIndex, 'and its item is the selected one');
end;

procedure TTestBoldComboBox.TestTheTextFollowsAChangeOfTheValue;
begin
  TBoldQueueable.DisplayAll;
  TSomeClass(FChild).parent := TSomeClass(FGamma);
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('gamma', FCombo.Text);
  Assert.AreEqual(2, FCombo.ItemIndex);
end;

procedure TTestBoldComboBox.TestChoosingAnItemSetsTheValue;
begin
  TBoldQueueable.DisplayAll;
  Choose(1);
  Assert.IsTrue(TSomeClass(FChild).parent = FBeta, 'the parent is the chosen element');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('beta', FCombo.Text);
  Assert.AreEqual(1, FCombo.ItemIndex);
end;

procedure TTestBoldComboBox.TestAnItemFollowsARenamedElement;
begin
  TBoldQueueable.DisplayAll;
  // Still between alpha and gamma, so the order stays
  TSomeClass(FBeta).aString := 'beta, renamed';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(4, FCombo.Items.Count);
  Assert.AreEqual('beta, renamed', FCombo.Items[1]);
end;

procedure TTestBoldComboBox.TestTheListFollowsAnAddedAndADeletedElement;
var
  Delta: TSomeClass;
begin
  TBoldQueueable.DisplayAll;
  Delta := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Delta.aString := 'delta';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(5, FCombo.Items.Count, 'an item for the new element');
  Assert.AreEqual('delta', FCombo.Items[2], 'at its place in the order of the list handle');
  Assert.AreEqual('alpha', FCombo.Text, 'the value is as it was');

  Delta.Delete;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(4, FCombo.Items.Count, 'the item of the deleted element is gone');
  Assert.AreEqual('gamma', FCombo.Items[2]);
  Assert.AreEqual('alpha', FCombo.Text);
end;

procedure TTestBoldComboBox.TestTheItemsAfterAMovedElementKeepTheirText;
begin
  TBoldQueueable.DisplayAll;
  // Changes place with alpha; gamma and the child stay where they are
  TSomeClass(FBeta).aString := 'a first one';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(4, FCombo.Items.Count);
  Assert.AreEqual('a first one', FCombo.Items[0]);
  Assert.AreEqual('alpha', FCombo.Items[1]);
  Assert.AreEqual('gamma', FCombo.Items[2], 'the item after the two that changed places');
  Assert.AreEqual('the child', FCombo.Items[3]);
end;
initialization
  BoldRegisterTest(TTestBoldComboBox);

{$ENDIF}

end.
