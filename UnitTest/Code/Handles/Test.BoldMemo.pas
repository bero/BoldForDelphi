unit Test.BoldMemo;

{ Tests for the VCL TBoldMemo (#162): as Test.BoldEdit, for a string of
  several lines. The memo shows the value of an attribute, follows a change
  of it, and writes an edit back to the object. The memo sits on a form that
  is created and never shown; Bold's display queue is run with
  TBoldQueueable.DisplayAll. The SQLite-backed BoldTestDM, BoldTestModel: an
  APersistentClass has aString and aDerivedString, which is derived from
  aString.

  Not covered, as for every headless test of a control: painting, focus and
  the keyboard and mouse handling of Windows.

  Windows only: TBoldMemo is a VCL control. On other platforms the unit is
  empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldMemo;

type
  [Category('Handles')]
  TTestBoldMemo = class(TBoldTestCase)
  private
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FMemo: TBoldMemo;
    FObject: TObject;
    function ValueOfTheObject: string;
    function IsReadOnly: Boolean;
    procedure TypeText(const AText: string);
    procedure LeaveTheControl;
    procedure TypeIntoTheDerivedAttribute;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestShowsTheLinesOfTheAttribute;
    procedure TestFollowsAChangeOfTheAttribute;
    // ApplyPolicy bapExit, the default
    procedure TestAnEditIsWrittenToTheObjectWhenTheControlIsLeft;
    procedure TestWithApplyPolicyChangeAnEditIsWrittenAtOnce;
    procedure TestEscapeTakesBackAnEditThatIsNotWrittenYet;
    procedure TestADerivedAttributeIsShownAndCannotBeEdited;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Vcl.Controls,
  BoldSystem,
  BoldQueue,
  BoldControlPackDefs,
  dmBoldTest,
  BoldTestModel;

const
  cFirst = 'first line'#13#10'second line';
  cTyped = 'typed'#13#10'on two lines'#13#10'or three';

type
  // Reaches the protected EffectiveReadOnly and KeyPress
  TBoldMemoAccess = class(TBoldMemo);

{ TTestBoldMemo }

procedure TTestBoldMemo.SetUp;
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
  FMemo := TBoldMemo.Create(FForm);
  FMemo.Parent := FForm;
  FMemo.BoldProperties.Expression := 'aString';
  FMemo.BoldHandle := FHandle;
end;

procedure TTestBoldMemo.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

function TTestBoldMemo.ValueOfTheObject: string;
begin
  Result := TAPersistentClass(FObject).aString;
end;

function TTestBoldMemo.IsReadOnly: Boolean;
begin
  Result := TBoldMemoAccess(FMemo).EffectiveReadOnly;
end;

{ As typing does: the text of the window changes and the control hears of it }
procedure TTestBoldMemo.TypeText(const AText: string);
begin
  FMemo.HandleNeeded;
  FMemo.Text := AText;
end;

{ What the VCL sends a control that loses the focus }
procedure TTestBoldMemo.LeaveTheControl;
begin
  FMemo.Perform(CM_EXIT, 0, 0);
end;

procedure TTestBoldMemo.TypeIntoTheDerivedAttribute;
begin
  TypeText(cTyped);
end;

procedure TTestBoldMemo.TestShowsTheLinesOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, FMemo.Text);
  Assert.AreEqual(2, FMemo.Lines.Count, 'a line of the memo per line of the value');
  Assert.AreEqual('second line', FMemo.Lines[1]);
end;

procedure TTestBoldMemo.TestFollowsAChangeOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  TAPersistentClass(FObject).aString := cTyped;
  Assert.AreEqual(cFirst, FMemo.Text, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cTyped, FMemo.Text, 'after it');
  Assert.AreEqual(3, FMemo.Lines.Count);
end;

procedure TTestBoldMemo.TestAnEditIsWrittenToTheObjectWhenTheControlIsLeft;
begin
  TBoldQueueable.DisplayAll;
  Assert.IsFalse(IsReadOnly, 'aString can be edited');
  TypeText(cTyped);
  Assert.AreEqual(cFirst, ValueOfTheObject, 'not written while the control has the edit');
  LeaveTheControl;
  Assert.AreEqual(cTyped, ValueOfTheObject, 'written when the control is left, with its line breaks');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cTyped, FMemo.Text);
end;

procedure TTestBoldMemo.TestWithApplyPolicyChangeAnEditIsWrittenAtOnce;
begin
  FMemo.BoldProperties.ApplyPolicy := bapChange;
  TBoldQueueable.DisplayAll;
  TypeText(cTyped);
  Assert.AreEqual(cTyped, ValueOfTheObject);
end;

procedure TTestBoldMemo.TestEscapeTakesBackAnEditThatIsNotWrittenYet;
var
  Key: Char;
begin
  TBoldQueueable.DisplayAll;
  TypeText(cTyped);
  Key := #27;
  TBoldMemoAccess(FMemo).KeyPress(Key);
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, FMemo.Text, 'the control shows the value of the object again');
  LeaveTheControl;
  Assert.AreEqual(cFirst, ValueOfTheObject, 'and leaving it writes nothing');
end;

procedure TTestBoldMemo.TestADerivedAttributeIsShownAndCannotBeEdited;
begin
  FMemo.BoldProperties.Expression := 'aDerivedString';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, FMemo.Text, 'aDerivedString is derived from aString');
  Assert.IsTrue(IsReadOnly, 'a derived attribute cannot be modified');
  // TBoldMemo raises a plain Exception here, where TBoldEdit raises EBold
  Assert.WillRaise(TypeIntoTheDerivedAttribute, Exception);
  Assert.AreEqual(cFirst, ValueOfTheObject);
end;

initialization
  BoldRegisterTest(TTestBoldMemo);

{$ENDIF}

end.
