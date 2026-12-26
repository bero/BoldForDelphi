unit Test.BoldRichEdit;

{ Tests for the VCL TBoldRichEdit (#162): as Test.BoldEdit and Test.BoldMemo,
  for a rich edit control. It shows the value of an attribute, follows a
  change of it, and writes an edit back to the object. The control sits on a
  form that is created and never shown; Bold's display queue is run with
  TBoldQueueable.DisplayAll. The SQLite-backed BoldTestDM, BoldTestModel: an
  APersistentClass has aString and aDerivedString, which is derived from
  aString.

  The control is bound through its plain text: what it writes to the object
  is Text, not the rich text. FormattedText gives the rich text to read.

  Not covered, as for every headless test of a control: painting, focus and
  the keyboard and mouse handling of Windows.

  Windows only: TBoldRichEdit is a VCL control. On other platforms the unit
  is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldRichEdit;

type
  [Category('Handles')]
  TTestBoldRichEdit = class(TBoldTestCase)
  private
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FRich: TBoldRichEdit;
    FObject: TObject;
    function ValueOfTheObject: string;
    function IsReadOnly: Boolean;
    procedure TypeText(const AText: string);
    procedure LeaveTheControl;
    procedure TypeIntoTheControl;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestShowsTheValueOfTheAttribute;
    procedure TestShowsAValueOfSeveralLines;
    procedure TestFollowsAChangeOfTheAttribute;
    // ApplyPolicy bapExit, the default
    procedure TestAnEditIsWrittenToTheObjectWhenTheControlIsLeft;
    procedure TestWithApplyPolicyChangeAnEditIsWrittenAtOnce;
    procedure TestEscapeTakesBackAnEditThatIsNotWrittenYet;
    procedure TestADerivedAttributeIsShownAndCannotBeEdited;
    procedure TestAReadOnlyControlCannotBeEdited;
    procedure TestFormattedTextIsTheRichText;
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
  cTyped = 'typed text';

type
  // Reaches the protected EffectiveReadOnly, FormattedText, KeyPress and Lines
  TBoldRichEditAccess = class(TBoldRichEdit);

{ TTestBoldRichEdit }

procedure TTestBoldRichEdit.SetUp;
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
  FRich := TBoldRichEdit.Create(FForm);
  FRich.Parent := FForm;
  FRich.BoldProperties.Expression := 'aString';
  FRich.BoldHandle := FHandle;
end;

procedure TTestBoldRichEdit.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

function TTestBoldRichEdit.ValueOfTheObject: string;
begin
  Result := TAPersistentClass(FObject).aString;
end;

function TTestBoldRichEdit.IsReadOnly: Boolean;
begin
  Result := TBoldRichEditAccess(FRich).EffectiveReadOnly;
end;

{ As typing does: the text of the window changes and the control hears of it }
procedure TTestBoldRichEdit.TypeText(const AText: string);
begin
  FRich.HandleNeeded;
  FRich.Text := AText;
end;

{ What the VCL sends a control that loses the focus }
procedure TTestBoldRichEdit.LeaveTheControl;
begin
  FRich.Perform(CM_EXIT, 0, 0);
end;

procedure TTestBoldRichEdit.TypeIntoTheControl;
begin
  TypeText(cTyped);
end;

procedure TTestBoldRichEdit.TestShowsTheValueOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, FRich.Text, False);
end;

procedure TTestBoldRichEdit.TestShowsAValueOfSeveralLines;
begin
  TAPersistentClass(FObject).aString := 'first line'#13#10'second line';
  TBoldQueueable.DisplayAll;
  // The lines of the rich edit itself. TBoldRichEdit does not publish Lines, so
  // FRich.Lines is the line list of the memo it descends from, and that one
  // gives every line with the CR that ends it
  Assert.AreEqual(2, TBoldRichEditAccess(FRich).Lines.Count, 'a line of the control per line of the value');
  Assert.AreEqual('first line', TBoldRichEditAccess(FRich).Lines[0], False);
  Assert.AreEqual('second line', TBoldRichEditAccess(FRich).Lines[1], False);
end;

procedure TTestBoldRichEdit.TestFollowsAChangeOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  TAPersistentClass(FObject).aString := cTyped;
  Assert.AreEqual(cFirst, FRich.Text, False, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cTyped, FRich.Text, False, 'after it');
end;

procedure TTestBoldRichEdit.TestAnEditIsWrittenToTheObjectWhenTheControlIsLeft;
begin
  TBoldQueueable.DisplayAll;
  Assert.IsFalse(IsReadOnly, 'aString can be edited');
  TypeText(cTyped);
  Assert.AreEqual(cFirst, ValueOfTheObject, False, 'not written while the control has the edit');
  LeaveTheControl;
  Assert.AreEqual(cTyped, ValueOfTheObject, False, 'written when the control is left');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cTyped, FRich.Text, False);
end;

procedure TTestBoldRichEdit.TestWithApplyPolicyChangeAnEditIsWrittenAtOnce;
begin
  FRich.BoldProperties.ApplyPolicy := bapChange;
  TBoldQueueable.DisplayAll;
  TypeText(cTyped);
  Assert.AreEqual(cTyped, ValueOfTheObject, False);
end;

procedure TTestBoldRichEdit.TestEscapeTakesBackAnEditThatIsNotWrittenYet;
var
  Key: Char;
begin
  TBoldQueueable.DisplayAll;
  TypeText(cTyped);
  Key := #27;
  TBoldRichEditAccess(FRich).KeyPress(Key);
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, FRich.Text, False, 'the control shows the value of the object again');
  LeaveTheControl;
  Assert.AreEqual(cFirst, ValueOfTheObject, False, 'and leaving it writes nothing');
end;

procedure TTestBoldRichEdit.TestADerivedAttributeIsShownAndCannotBeEdited;
begin
  FRich.BoldProperties.Expression := 'aDerivedString';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, FRich.Text, False, 'aDerivedString is derived from aString');
  Assert.IsTrue(IsReadOnly, 'a derived attribute cannot be modified');
  Assert.WillRaise(TypeIntoTheControl, EBold);
  Assert.AreEqual(cFirst, ValueOfTheObject, False);
end;

procedure TTestBoldRichEdit.TestAReadOnlyControlCannotBeEdited;
begin
  FRich.ReadOnly := True;
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(IsReadOnly);
  Assert.WillRaise(TypeIntoTheControl, EBold);
  LeaveTheControl;
  Assert.AreEqual(cFirst, ValueOfTheObject, False);
end;

procedure TTestBoldRichEdit.TestFormattedTextIsTheRichText;
var
  Rich: string;
begin
  TBoldQueueable.DisplayAll;
  Rich := TBoldRichEditAccess(FRich).FormattedText;
  Assert.IsTrue(Rich.StartsWith('{\rtf'), 'rich text, got: ' + Rich);
  Assert.IsTrue(Rich.Contains(cFirst), 'with the value in it, got: ' + Rich);
  Assert.AreEqual(cFirst, FRich.Text, False, 'the text stays the plain value');
end;

initialization
  BoldRegisterTest(TTestBoldRichEdit);

{$ENDIF}

end.
