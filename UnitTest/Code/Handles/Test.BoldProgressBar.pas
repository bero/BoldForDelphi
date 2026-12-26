unit Test.BoldProgressBar;

{ Tests for the VCL TBoldProgressBar (#162): the bar shows the value
  of an integer attribute, follows a change of it, and a position set by a
  program is written back to the object: at once with ApplyPolicy bapChange,
  and otherwise when the control is freed. A progress bar takes no input, so
  it has no way of being left.
  The control sits on a form that is created and never shown; Bold's display
  queue is run with TBoldQueueable.DisplayAll.

  The model is the one of Test.BoldGridCore (jehoBCBoldTest, in memory): its
  ClassA has aInteger; BoldTestModel has no integer attribute.

  Not covered, as for every headless test of a control: painting, focus and
  the keyboard and mouse handling of Windows.

  Windows only: TBoldProgressBar is a VCL control. On other platforms the unit is
  empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldProgressBar,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  [Category('Handles')]
  TTestBoldProgressBar = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FBar: TBoldProgressBar;
    FObject: TClassA;
    function IsReadOnly: Boolean;
    procedure SetThePositionOfTheReadOnlyControl;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestShowsTheValueOfTheAttribute;
    procedure TestFollowsAChangeOfTheAttribute;
    procedure TestWithApplyPolicyChangeAPositionIsWrittenAtOnce;
    // ApplyPolicy bapExit, the default
    procedure TestAPositionIsWrittenWhenTheControlIsFreed;
    procedure TestAReadOnlyControlCannotBeChanged;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  BoldDefs,
  BoldSystem,
  BoldQueue,
  BoldControlPackDefs;

const
  cFirst = 40;
  cSet = 70;

type
  // Reaches the protected EffectiveReadOnly
  TBoldProgressBarAccess = class(TBoldProgressBar);

{ TTestBoldProgressBar }

procedure TTestBoldProgressBar.SetUp;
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
  FBar := TBoldProgressBar.Create(FForm);
  FBar.Parent := FForm;
  FBar.BoldProperties.Expression := 'aInteger';
  FBar.BoldHandle := FHandle;
end;

procedure TTestBoldProgressBar.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  FreeAndNil(FDataModule);
  // A freed follower leaves an empty place in the display queue; displaying
  // clears them, so that the next test starts with an empty queue
  TBoldQueueable.DisplayAll;
  inherited;
end;

function TTestBoldProgressBar.IsReadOnly: Boolean;
begin
  Result := TBoldProgressBarAccess(FBar).EffectiveReadOnly;
end;

procedure TTestBoldProgressBar.SetThePositionOfTheReadOnlyControl;
begin
  FBar.Position := cSet;
end;

procedure TTestBoldProgressBar.TestShowsTheValueOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, FBar.Position);
end;

procedure TTestBoldProgressBar.TestFollowsAChangeOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  FObject.aInteger := cSet;
  Assert.AreEqual(cFirst, FBar.Position, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cSet, FBar.Position, 'after it');
end;

procedure TTestBoldProgressBar.TestWithApplyPolicyChangeAPositionIsWrittenAtOnce;
begin
  FBar.BoldProperties.ApplyPolicy := bapChange;
  TBoldQueueable.DisplayAll;
  Assert.IsFalse(IsReadOnly, 'aInteger can be modified');
  FBar.Position := cSet;
  Assert.AreEqual(cSet, FObject.aInteger);
  Assert.AreEqual(cSet, FBar.Position);
end;

procedure TTestBoldProgressBar.TestAPositionIsWrittenWhenTheControlIsFreed;
begin
  TBoldQueueable.DisplayAll;
  FBar.Position := cSet;
  Assert.AreEqual(cFirst, FObject.aInteger, 'not written while the control has the change');
  // The form owns the control
  FreeAndNil(FForm);
  Assert.AreEqual(cSet, FObject.aInteger, 'written when the control is freed');
end;

procedure TTestBoldProgressBar.TestAReadOnlyControlCannotBeChanged;
begin
  FBar.ReadOnly := True;
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(IsReadOnly);
  Assert.WillRaise(SetThePositionOfTheReadOnlyControl, EBold);
  Assert.AreEqual(cFirst, FBar.Position, 'the control keeps its position');
  Assert.AreEqual(cFirst, FObject.aInteger, 'and the object its value');
end;

initialization
  BoldRegisterTest(TTestBoldProgressBar);

{$ENDIF}

end.
