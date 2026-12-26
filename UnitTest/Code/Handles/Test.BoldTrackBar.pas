unit Test.BoldTrackBar;

{ Tests for the VCL TBoldTrackBar (#162): the track bar shows the
  value of an integer attribute, follows a change of it, and writes a
  position set by a program or by the slider back to the object.
  The control sits on a form that is created and never shown; Bold's display
  queue is run with TBoldQueueable.DisplayAll.

  The model is the one of Test.BoldGridCore (jehoBCBoldTest, in memory): its
  ClassA has aInteger; BoldTestModel has no integer attribute.

  Not covered, as for every headless test of a control: painting, focus and
  the keyboard and mouse handling of Windows.

  Windows only: TBoldTrackBar is a VCL control. On other platforms the unit is
  empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldTrackBar,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  [Category('Handles')]
  TTestBoldTrackBar = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FBar: TBoldTrackBar;
    FObject: TClassA;
    function IsReadOnly: Boolean;
    procedure SetThePositionOfTheReadOnlyControl;
    procedure LeaveTheControl;
    procedure MoveTheSliderTo(APosition: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestShowsTheValueOfTheAttribute;
    procedure TestFollowsAChangeOfTheAttribute;
    // ApplyPolicy bapExit, the default
    procedure TestAPositionIsWrittenWhenTheControlIsLeft;
    procedure TestWithApplyPolicyChangeAPositionIsWrittenAtOnce;
    procedure TestMovingTheSliderWritesThePosition;
    procedure TestAReadOnlyControlCannotBeChanged;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Winapi.Messages,
  Winapi.CommCtrl,
  Vcl.Controls,
  BoldDefs,
  BoldSystem,
  BoldQueue,
  BoldControlPackDefs;

const
  cFirst = 4;
  cSet = 7;

type
  // Reaches the protected EffectiveReadOnly
  TBoldTrackBarAccess = class(TBoldTrackBar);

{ TTestBoldTrackBar }

procedure TTestBoldTrackBar.SetUp;
begin
  inherited;
  FDataModule := TjehodmBoldTest.Create(nil);
  FObject := TClassA.Create(FDataModule.BoldSystemHandle1.System);
  FObject.aInteger := cFirst;

  FHandle := TBoldReferenceHandle.Create(nil);
  FHandle.StaticSystemHandle := FDataModule.BoldSystemHandle1;
  FHandle.StaticValueTypeName := 'ClassA';
  FHandle.Value := FObject;

  FForm := TForm.CreateNew(nil);
  FBar := TBoldTrackBar.Create(FForm);
  FBar.Parent := FForm;
  FBar.BoldProperties.Expression := 'aInteger';
  FBar.BoldHandle := FHandle;
end;

procedure TTestBoldTrackBar.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  FreeAndNil(FDataModule);
  // A freed follower leaves an empty place in the display queue; displaying
  // clears them, so that the next test starts with an empty queue
  TBoldQueueable.DisplayAll;
  inherited;
end;

function TTestBoldTrackBar.IsReadOnly: Boolean;
begin
  Result := TBoldTrackBarAccess(FBar).EffectiveReadOnly;
end;

procedure TTestBoldTrackBar.SetThePositionOfTheReadOnlyControl;
begin
  FBar.Position := cSet;
end;

{ What the VCL sends a control that loses the focus }
procedure TTestBoldTrackBar.LeaveTheControl;
begin
  FBar.Perform(CM_EXIT, 0, 0);
end;

{ As a user who drags the slider: the window has the new position, and
  Windows tells the control that it was scrolled }
procedure TTestBoldTrackBar.MoveTheSliderTo(APosition: Integer);
begin
  FBar.HandleNeeded;
  FBar.Perform(TBM_SETPOS, 1, APosition);
  FBar.Perform(CN_HSCROLL, TB_ENDTRACK, 0);
end;

procedure TTestBoldTrackBar.TestShowsTheValueOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, FBar.Position);
end;

procedure TTestBoldTrackBar.TestFollowsAChangeOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  FObject.aInteger := cSet;
  Assert.AreEqual(cFirst, FBar.Position, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cSet, FBar.Position, 'after it');
end;

procedure TTestBoldTrackBar.TestAPositionIsWrittenWhenTheControlIsLeft;
begin
  TBoldQueueable.DisplayAll;
  Assert.IsFalse(IsReadOnly, 'aInteger can be modified');
  FBar.Position := cSet;
  Assert.AreEqual(cFirst, FObject.aInteger, 'not written while the control has the change');
  LeaveTheControl;
  Assert.AreEqual(cSet, FObject.aInteger, 'written when the control is left');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cSet, FBar.Position);
end;

procedure TTestBoldTrackBar.TestWithApplyPolicyChangeAPositionIsWrittenAtOnce;
begin
  FBar.BoldProperties.ApplyPolicy := bapChange;
  TBoldQueueable.DisplayAll;
  FBar.Position := cSet;
  Assert.AreEqual(cSet, FObject.aInteger);
end;

procedure TTestBoldTrackBar.TestMovingTheSliderWritesThePosition;
begin
  TBoldQueueable.DisplayAll;
  MoveTheSliderTo(cSet);
  Assert.AreEqual(cFirst, FObject.aInteger, 'not written while the control has the change');
  LeaveTheControl;
  Assert.AreEqual(cSet, FObject.aInteger, 'written when the control is left');
end;

procedure TTestBoldTrackBar.TestAReadOnlyControlCannotBeChanged;
begin
  FBar.ReadOnly := True;
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(IsReadOnly);
  Assert.WillRaise(SetThePositionOfTheReadOnlyControl, EBold);
  Assert.AreEqual(cFirst, FBar.Position, 'the control keeps its position');
  Assert.AreEqual(cFirst, FObject.aInteger, 'and the object its value');
end;

initialization
  BoldRegisterTest(TTestBoldTrackBar);

{$ENDIF}

end.
