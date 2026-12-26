unit Test.BoldCaptionController;

{ Tests for the VCL TBoldCaptionController (#162): a component without a
  window of its own that writes the value of an expression into the caption
  of another control, its TrackControl. Here that control is a form that is
  created and never shown, or a panel on it; Bold's display queue is run with
  TBoldQueueable.DisplayAll. The SQLite-backed BoldTestDM, BoldTestModel: an
  APersistentClass has aString.

  The controller only shows: it has no way to write a caption back.

  Windows only: TBoldCaptionController is a VCL component. On other platforms
  the unit is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  Vcl.ExtCtrls,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldCaptionController;

type
  [Category('Handles')]
  TTestBoldCaptionController = class(TBoldTestCase)
  private
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FPanel: TPanel;
    FController: TBoldCaptionController;
    FObject: TObject;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTheTrackedControlGetsTheValueAsItsCaption;
    procedure TestFollowsAChangeOfTheAttribute;
    procedure TestFollowsAChangeOfTheExpression;
    procedure TestFollowsTheHandleToAnotherObject;
    procedure TestAControlThatIsTrackedLaterGetsTheCaptionAtOnce;
    procedure TestMovingToAnotherControlGivesThatControlTheCaption;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  BoldSystem,
  BoldQueue,
  dmBoldTest,
  BoldTestModel;

const
  cFirst = 'first';
  cSecond = 'second value';

{ TTestBoldCaptionController }

procedure TTestBoldCaptionController.SetUp;
var
  Obj: TAPersistentClass;
begin
  inherited;
  EnsureBoldTestDM;
  Obj := TAPersistentClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Obj.aString := cFirst;
  FObject := Obj;

  FHandle := TBoldReferenceHandle.Create(nil);
  FHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FHandle.StaticValueTypeName := 'APersistentClass';
  FHandle.Value := Obj;

  FForm := TForm.CreateNew(nil);
  FPanel := TPanel.Create(FForm);
  FPanel.Parent := FForm;
  FPanel.Caption := 'panel';
  FController := TBoldCaptionController.Create(FForm);
  FController.BoldProperties.Expression := 'aString';
  FController.BoldHandle := FHandle;
end;

procedure TTestBoldCaptionController.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

procedure TTestBoldCaptionController.TestTheTrackedControlGetsTheValueAsItsCaption;
begin
  FController.TrackControl := FForm;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, string(FForm.Caption), False);
  Assert.AreEqual('panel', string(FPanel.Caption), False, 'a control that is not tracked keeps its caption');
end;

procedure TTestBoldCaptionController.TestFollowsAChangeOfTheAttribute;
begin
  FController.TrackControl := FForm;
  TBoldQueueable.DisplayAll;
  TAPersistentClass(FObject).aString := cSecond;
  Assert.AreEqual(cFirst, string(FForm.Caption), False, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cSecond, string(FForm.Caption), False, 'after it');
end;

procedure TTestBoldCaptionController.TestFollowsAChangeOfTheExpression;
begin
  FController.TrackControl := FForm;
  TBoldQueueable.DisplayAll;
  FController.BoldProperties.Expression := 'aString.length';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('5', string(FForm.Caption), False, 'the length of ''first''');
end;

procedure TTestBoldCaptionController.TestFollowsTheHandleToAnotherObject;
var
  Other: TAPersistentClass;
begin
  FController.TrackControl := FForm;
  TBoldQueueable.DisplayAll;
  Other := TAPersistentClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Other.aString := cSecond;
  FHandle.Value := Other;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cSecond, string(FForm.Caption), False);
end;

procedure TTestBoldCaptionController.TestAControlThatIsTrackedLaterGetsTheCaptionAtOnce;
begin
  // No control is tracked while the value is read
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('panel', string(FPanel.Caption), False);
  FController.TrackControl := FPanel;
  Assert.AreEqual(cFirst, string(FPanel.Caption), False, 'without a run of the display queue');
end;

procedure TTestBoldCaptionController.TestMovingToAnotherControlGivesThatControlTheCaption;
begin
  FController.TrackControl := FForm;
  TBoldQueueable.DisplayAll;
  FController.TrackControl := FPanel;
  Assert.AreEqual(cFirst, string(FPanel.Caption), False, 'the control that is tracked now');
  Assert.AreEqual(cFirst, string(FForm.Caption), False, 'the control that was tracked keeps the caption it got');
  TAPersistentClass(FObject).aString := cSecond;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cSecond, string(FPanel.Caption), False);
  Assert.AreEqual(cFirst, string(FForm.Caption), False, 'and is not written to any more');
end;

initialization
  BoldRegisterTest(TTestBoldCaptionController);

{$ENDIF}

end.
