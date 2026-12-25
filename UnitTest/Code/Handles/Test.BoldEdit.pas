unit Test.BoldEdit;

{ Tests for the VCL TBoldEdit (#162): the control shows the value of an
  attribute, follows a change of it, and writes an edit back to the object.
  The edit sits on a form that is created and never shown; Bold's display
  queue is run with TBoldQueueable.DisplayAll, as an application's idle loop
  would. The SQLite-backed BoldTestDM, BoldTestModel: an APersistentClass has
  aString and aDerivedString, which is derived from aString.

  Not covered, as for every headless test of a control: painting, focus and
  the keyboard and mouse handling of Windows.

  Windows only: TBoldEdit is a VCL control. On other platforms the unit is
  empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldEdit;

type
  [Category('Handles')]
  TTestBoldEdit = class(TBoldTestCase)
  private
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FEdit: TBoldEdit;
    FObject: TObject;
    function ShownText: string;
    function ValueOfTheObject: string;
    procedure TypeText(const AText: string);
    procedure LeaveTheControl;
    procedure TypeIntoTheDerivedAttribute;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestShowsTheValueOfTheAttribute;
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
  BoldDefs,
  BoldSystem,
  BoldQueue,
  BoldControlPackDefs,
  dmBoldTest,
  BoldTestModel;

const
  cFirst = 'first';
  cTyped = 'typed';

type
  // Reaches the protected Text and KeyPress
  TBoldEditAccess = class(TBoldEdit);

{ TTestBoldEdit }

procedure TTestBoldEdit.SetUp;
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
  FEdit := TBoldEdit.Create(FForm);
  FEdit.Parent := FForm;
  FEdit.BoldProperties.Expression := 'aString';
  FEdit.BoldHandle := FHandle;
end;

procedure TTestBoldEdit.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

function TTestBoldEdit.ShownText: string;
begin
  Result := TBoldEditAccess(FEdit).Text;
end;

function TTestBoldEdit.ValueOfTheObject: string;
begin
  Result := TAPersistentClass(FObject).aString;
end;

{ As typing does: the text of the window changes, and Windows tells the
  control so (EN_CHANGE), which needs the window }
procedure TTestBoldEdit.TypeText(const AText: string);
begin
  FEdit.HandleNeeded;
  TBoldEditAccess(FEdit).Text := AText;
end;

{ What the VCL sends a control that loses the focus }
procedure TTestBoldEdit.LeaveTheControl;
begin
  FEdit.Perform(CM_EXIT, 0, 0);
end;

procedure TTestBoldEdit.TypeIntoTheDerivedAttribute;
begin
  TypeText(cTyped);
end;

procedure TTestBoldEdit.TestShowsTheValueOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, ShownText);
end;

procedure TTestBoldEdit.TestFollowsAChangeOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  TAPersistentClass(FObject).aString := 'second';
  Assert.AreEqual(cFirst, ShownText, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('second', ShownText, 'after it');
end;

procedure TTestBoldEdit.TestAnEditIsWrittenToTheObjectWhenTheControlIsLeft;
begin
  TBoldQueueable.DisplayAll;
  Assert.IsFalse(FEdit.EffectiveReadOnly, 'aString can be edited');
  TypeText(cTyped);
  Assert.AreEqual(cFirst, ValueOfTheObject, 'not written while the control has the edit');
  LeaveTheControl;
  Assert.AreEqual(cTyped, ValueOfTheObject, 'written when the control is left');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cTyped, ShownText);
end;

procedure TTestBoldEdit.TestWithApplyPolicyChangeAnEditIsWrittenAtOnce;
begin
  FEdit.BoldProperties.ApplyPolicy := bapChange;
  TBoldQueueable.DisplayAll;
  TypeText(cTyped);
  Assert.AreEqual(cTyped, ValueOfTheObject);
end;

procedure TTestBoldEdit.TestEscapeTakesBackAnEditThatIsNotWrittenYet;
var
  Key: Char;
begin
  TBoldQueueable.DisplayAll;
  TypeText(cTyped);
  Key := #27;
  TBoldEditAccess(FEdit).KeyPress(Key);
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, ShownText, 'the control shows the value of the object again');
  LeaveTheControl;
  Assert.AreEqual(cFirst, ValueOfTheObject, 'and leaving it writes nothing');
end;

procedure TTestBoldEdit.TestADerivedAttributeIsShownAndCannotBeEdited;
begin
  FEdit.BoldProperties.Expression := 'aDerivedString';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, ShownText, 'aDerivedString is derived from aString');
  Assert.IsTrue(FEdit.EffectiveReadOnly, 'a derived attribute cannot be modified');
  Assert.WillRaise(TypeIntoTheDerivedAttribute, EBold);
  Assert.AreEqual(cFirst, ValueOfTheObject);
end;

initialization
  BoldRegisterTest(TTestBoldEdit);

{$ENDIF}

end.
