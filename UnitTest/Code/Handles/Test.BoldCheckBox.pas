unit Test.BoldCheckBox;

{ Tests for the VCL TBoldCheckBox (#162): a Boolean attribute, both ways. The
  check box shows the value (a null value greyed), follows a change of it,
  and writes a change of its state back to the object. The check box sits on
  a form that is created and never shown; Bold's display queue is run with
  TBoldQueueable.DisplayAll.

  The model is the one of Test.BoldGridCore (jehoBCBoldTest, in memory): its
  ClassA has aBoolean; BoldTestModel has no Boolean attribute.

  Not covered, as for every headless test of a control: painting, focus and
  the keyboard and mouse handling of Windows.

  Windows only: TBoldCheckBox is a VCL control. On other platforms the unit
  is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  Vcl.StdCtrls,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldCheckBox,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  [Category('Handles')]
  TTestBoldCheckBox = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FCheckBox: TBoldCheckBox;
    FObject: TClassA;
    procedure LeaveTheControl;
    procedure ClickTheControl;
    procedure CheckTheReadOnlyControl;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestShowsTheValueOfTheAttribute;
    procedure TestFollowsAChangeOfTheAttribute;
    procedure TestANullValueIsShownGreyed;
    // ApplyPolicy bapExit, the default
    procedure TestAChangeOfTheStateIsWrittenWhenTheControlIsLeft;
    procedure TestWithApplyPolicyChangeTheStateIsWrittenAtOnce;
    // A user clicks: Windows tells the control so (BN_CLICKED)
    procedure TestAClickTogglesTheValue;
    procedure TestAReadOnlyCheckBoxCannotBeChanged;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Vcl.Controls,
  BoldDefs,
  BoldSystem,
  BoldQueue,
  BoldControlPackDefs;

{ TTestBoldCheckBox }

procedure TTestBoldCheckBox.SetUp;
begin
  inherited;
  FDataModule := TjehodmBoldTest.Create(nil);
  FObject := TClassA.Create(FDataModule.BoldSystemHandle1.System);
  FObject.aBoolean := True;

  FHandle := TBoldReferenceHandle.Create(nil);
  FHandle.StaticSystemHandle := FDataModule.BoldSystemHandle1;
  FHandle.StaticValueTypeName := 'ClassA';
  FHandle.Value := FObject;

  FForm := TForm.CreateNew(nil);
  FCheckBox := TBoldCheckBox.Create(FForm);
  FCheckBox.Parent := FForm;
  FCheckBox.BoldProperties.Expression := 'aBoolean';
  FCheckBox.BoldHandle := FHandle;
end;

procedure TTestBoldCheckBox.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  FreeAndNil(FDataModule);
  // A freed follower leaves an empty place in the display queue; displaying
  // clears them, so that the next test starts with an empty queue
  TBoldQueueable.DisplayAll;
  inherited;
end;

{ What the VCL sends a control that loses the focus }
procedure TTestBoldCheckBox.LeaveTheControl;
begin
  FCheckBox.Perform(CM_EXIT, 0, 0);
end;

{ What the VCL sends a button that Windows reports as clicked: BN_CLICKED,
  which is 0, in the high word of the first parameter }
procedure TTestBoldCheckBox.ClickTheControl;
begin
  FCheckBox.HandleNeeded;
  FCheckBox.Perform(CN_COMMAND, 0, 0);
end;

procedure TTestBoldCheckBox.CheckTheReadOnlyControl;
begin
  FCheckBox.State := cbChecked;
end;

procedure TTestBoldCheckBox.TestShowsTheValueOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FCheckBox.State = cbChecked, 'True is shown checked');
  Assert.IsTrue(FCheckBox.Checked);
end;

procedure TTestBoldCheckBox.TestFollowsAChangeOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  FObject.aBoolean := False;
  Assert.IsTrue(FCheckBox.State = cbChecked, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FCheckBox.State = cbUnchecked, 'False is shown unchecked');
  Assert.IsFalse(FCheckBox.Checked);
end;

procedure TTestBoldCheckBox.TestANullValueIsShownGreyed;
begin
  TBoldQueueable.DisplayAll;
  FObject.M_aBoolean.SetToNull;
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FCheckBox.State = cbGrayed);
end;

procedure TTestBoldCheckBox.TestAChangeOfTheStateIsWrittenWhenTheControlIsLeft;
begin
  TBoldQueueable.DisplayAll;
  Assert.IsFalse(FCheckBox.EffectiveReadOnly, 'aBoolean can be modified');
  FCheckBox.State := cbUnchecked;
  Assert.IsTrue(FObject.aBoolean, 'not written while the control has the change');
  LeaveTheControl;
  Assert.IsFalse(FObject.aBoolean, 'written when the control is left');
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FCheckBox.State = cbUnchecked);
end;

procedure TTestBoldCheckBox.TestWithApplyPolicyChangeTheStateIsWrittenAtOnce;
begin
  FCheckBox.BoldProperties.ApplyPolicy := bapChange;
  TBoldQueueable.DisplayAll;
  FCheckBox.State := cbUnchecked;
  Assert.IsFalse(FObject.aBoolean);
end;

procedure TTestBoldCheckBox.TestAClickTogglesTheValue;
begin
  FCheckBox.BoldProperties.ApplyPolicy := bapChange;
  TBoldQueueable.DisplayAll;
  ClickTheControl;
  Assert.IsFalse(FObject.aBoolean, 'a click on the checked box');
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FCheckBox.State = cbUnchecked);
  ClickTheControl;
  Assert.IsTrue(FObject.aBoolean, 'and a second click');
end;

procedure TTestBoldCheckBox.TestAReadOnlyCheckBoxCannotBeChanged;
begin
  FObject.aBoolean := False;
  FCheckBox.ReadOnly := True;
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FCheckBox.EffectiveReadOnly);
  Assert.WillRaise(CheckTheReadOnlyControl, EBold);
  ClickTheControl;
  LeaveTheControl;
  Assert.IsFalse(FObject.aBoolean, 'neither the state nor a click changes the value');
end;

initialization
  BoldRegisterTest(TTestBoldCheckBox);

{$ENDIF}

end.
