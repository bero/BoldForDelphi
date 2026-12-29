unit Test.BoldLabel;

{ Tests for the VCL TBoldLabel (#162): the label shows the value of an
  attribute and follows a change of it, of the object its handle points at,
  and of its expression. The label sits on a form that is created and never
  shown; Bold's display queue is run with TBoldQueueable.DisplayAll. The
  SQLite-backed BoldTestDM, BoldTestModel.

  Not covered, as for every headless test of a control: painting, and the
  font and colour a renderer can give.

  Windows only: TBoldLabel is a VCL control. On other platforms the unit is
  empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldLabel;

type
  [Category('Handles')]
  TTestBoldLabel = class(TBoldTestCase)
  private
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FLabel: TBoldLabel;
    FObject: TObject;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestShowsTheValueOfTheAttribute;
    procedure TestFollowsAChangeOfTheAttribute;
    procedure TestFollowsTheHandleToAnotherObject;
    procedure TestIsEmptyWhenTheHandleHasNoValue;
    procedure TestFollowsAChangeOfTheExpression;
    procedure TestBoldControlLinksTheEnvironment;
    procedure TestDescendantOfABoldControlLinksTheEnvironment;
    procedure TestFormWithoutBoldControlDoesNotLinkTheEnvironment;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Vcl.ExtCtrls,
  BoldEnvironmentVCL,
  BoldSystem,
  BoldQueue,
  dmBoldTest,
  BoldTestModel;

type
  // As in an application: a control of its own, in a unit that is not Bold's
  TMyLabel = class(TBoldLabel)
  end;

const
  cFirst = 'first';

{ TTestBoldLabel }

procedure TTestBoldLabel.SetUp;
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
  FLabel := TBoldLabel.Create(FForm);
  FLabel.Parent := FForm;
  FLabel.BoldProperties.Expression := 'aString';
  FLabel.BoldHandle := FHandle;
end;

procedure TTestBoldLabel.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

procedure TTestBoldLabel.TestShowsTheValueOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, string(FLabel.Caption));
end;

procedure TTestBoldLabel.TestFollowsAChangeOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  TAPersistentClass(FObject).aString := 'second';
  Assert.AreEqual(cFirst, string(FLabel.Caption), 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('second', string(FLabel.Caption), 'after it');
end;

procedure TTestBoldLabel.TestFollowsTheHandleToAnotherObject;
var
  Other: TAPersistentClass;
begin
  TBoldQueueable.DisplayAll;
  Other := TAPersistentClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Other.aString := 'the other';
  FHandle.Value := Other;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('the other', string(FLabel.Caption));
end;

procedure TTestBoldLabel.TestIsEmptyWhenTheHandleHasNoValue;
begin
  TBoldQueueable.DisplayAll;
  FHandle.Value := nil;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('', string(FLabel.Caption));
end;

procedure TTestBoldLabel.TestFollowsAChangeOfTheExpression;
begin
  TBoldQueueable.DisplayAll;
  // An expression that gives another text than aString does, so that only the
  // new expression explains the caption
  FLabel.BoldProperties.Expression := 'aString.length';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('5', string(FLabel.Caption), 'the length of ''first''');
end;

procedure TTestBoldLabel.TestBoldControlLinksTheEnvironment;
var
  Form: TForm;
begin
  Form := TForm.CreateNew(nil);
  try
    TPanel.Create(Form);
    TBoldLabel.Create(Form);
    Assert.IsTrue(BoldVCLControlLinksEnvironment(Form));
  finally
    Form.Free;
  end;
end;

procedure TTestBoldLabel.TestDescendantOfABoldControlLinksTheEnvironment;
var
  Form: TForm;
begin
  Form := TForm.CreateNew(nil);
  try
    TMyLabel.Create(Form);
    Assert.IsTrue(BoldVCLControlLinksEnvironment(Form));
  finally
    Form.Free;
  end;
end;

// Then the IDE has to add the unit, or Bold's questions are not shown
procedure TTestBoldLabel.TestFormWithoutBoldControlDoesNotLinkTheEnvironment;
var
  Form: TForm;
begin
  Form := TForm.CreateNew(nil);
  try
    TPanel.Create(Form);
    TBoldReferenceHandle.Create(Form);
    Assert.IsFalse(BoldVCLControlLinksEnvironment(Form), 'a handle is not a control');
    Assert.IsFalse(BoldVCLControlLinksEnvironment(nil), 'no form');
  finally
    Form.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldLabel);

{$ENDIF}

end.
