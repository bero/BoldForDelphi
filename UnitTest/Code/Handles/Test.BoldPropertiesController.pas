unit Test.BoldPropertiesController;

{ Tests for the VCL TBoldPropertiesController (#162): a component without a
  window that writes the value of one expression into published properties of
  other components, its DrivenProperties. A property is named by a path, as
  'Text' or 'Font.Height'. A driven property that is not read-only is written
  back to the object when its component is left (OnExit).

  The driven components are plain VCL controls on a form that is created and
  never shown; Bold's display queue is run with TBoldQueueable.DisplayAll.
  The model is the one of Test.BoldGridCore (jehoBCBoldTest, in memory): a
  ClassA has aString, aInteger and aBoolean.

  Not covered: a list as the value, which fills a TStrings property with a
  line per element (TBoldStringsPropertyController does that with followers,
  see Test.BoldStringsPropertyController), and a component as the value of a
  class property.

  Windows only: the driven components here are VCL controls. On other
  platforms the unit is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  Vcl.StdCtrls,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldPropertiesController,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  [Category('Handles')]
  TTestBoldPropertiesController = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FEdit: TEdit;
    FOtherEdit: TEdit;
    FController: TBoldPropertiesController;
    FObject: TClassA;
    FExits: Integer;
    procedure EditExit(Sender: TObject);
    function Drive(AComponent: TEdit; const APropertyName: string): TBoldDrivenProperty;
    procedure LeaveTheEdit;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAStringValueIsWrittenIntoTheProperty;
    procedure TestFollowsAChangeOfTheAttribute;
    procedure TestOneValueDrivesThePropertiesOfSeveralComponents;
    procedure TestABooleanValueDrivesABooleanProperty;
    procedure TestAnIntegerValueDrivesAPropertyOfASubObject;
    procedure TestAStringValueFillsAStringsProperty;
    procedure TestWithoutAnObjectTheTextIsEmpty;
    // A driven property is read-only by default
    procedure TestAReadOnlyPropertyIsNotWrittenBackWhenTheComponentIsLeft;
    procedure TestAPropertyThatIsNotReadOnlyIsWrittenBackWhenTheComponentIsLeft;
    procedure TestTheOnExitOfTheApplicationIsStillCalled;
    procedure TestAFreedComponentIsForgotten;
    procedure TestCreatePropertyControllerMappingDrivesTheProperty;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Vcl.Controls,
  Vcl.Graphics,
  BoldSystem,
  BoldQueue;

const
  cFirst = 'first';
  cSecond = 'second value';

{ TTestBoldPropertiesController }

procedure TTestBoldPropertiesController.SetUp;
begin
  inherited;
  FExits := 0;
  FDataModule := TjehodmBoldTest.Create(nil);
  FObject := TClassA.Create(FDataModule.BoldSystemHandle1.System);
  FObject.aString := cFirst;
  FObject.aInteger := 20;
  FObject.aBoolean := False;

  FHandle := TBoldReferenceHandle.Create(nil);
  FHandle.StaticSystemHandle := FDataModule.BoldSystemHandle1;
  FHandle.StaticValueTypeName := 'ClassA';
  FHandle.Value := FObject;

  FForm := TForm.CreateNew(nil);
  FEdit := TEdit.Create(FForm);
  FEdit.Parent := FForm;
  FEdit.Text := 'edit';
  FOtherEdit := TEdit.Create(FForm);
  FOtherEdit.Parent := FForm;
  FOtherEdit.Text := 'other edit';
  FController := TBoldPropertiesController.Create(FForm);
  FController.BoldProperties.Expression := 'aString';
  FController.BoldHandle := FHandle;
end;

procedure TTestBoldPropertiesController.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  FreeAndNil(FDataModule);
  // A freed follower leaves an empty place in the display queue; displaying
  // clears them, so that the next test starts with an empty queue
  TBoldQueueable.DisplayAll;
  inherited;
end;

procedure TTestBoldPropertiesController.EditExit(Sender: TObject);
begin
  Inc(FExits);
end;

function TTestBoldPropertiesController.Drive(AComponent: TEdit;
  const APropertyName: string): TBoldDrivenProperty;
begin
  Result := FController.DrivenProperties.Add;
  Result.VCLComponent := AComponent;
  Result.PropertyName := APropertyName;
end;

{ What the VCL sends a control that loses the focus; it calls OnExit }
procedure TTestBoldPropertiesController.LeaveTheEdit;
begin
  FEdit.Perform(CM_EXIT, 0, 0);
end;

procedure TTestBoldPropertiesController.TestAStringValueIsWrittenIntoTheProperty;
begin
  Drive(FEdit, 'Text');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, string(FEdit.Text), False);
  Assert.AreEqual('other edit', string(FOtherEdit.Text), False, 'a component that is not driven keeps its text');
end;

procedure TTestBoldPropertiesController.TestFollowsAChangeOfTheAttribute;
begin
  Drive(FEdit, 'Text');
  TBoldQueueable.DisplayAll;
  FObject.aString := cSecond;
  Assert.AreEqual(cFirst, string(FEdit.Text), False, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cSecond, string(FEdit.Text), False, 'after it');
end;

procedure TTestBoldPropertiesController.TestOneValueDrivesThePropertiesOfSeveralComponents;
begin
  Drive(FEdit, 'Text');
  Drive(FOtherEdit, 'Hint');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, string(FEdit.Text), False);
  Assert.AreEqual(cFirst, FOtherEdit.Hint, False);
  Assert.AreEqual('other edit', string(FOtherEdit.Text), False, 'only the named property is written');
end;

procedure TTestBoldPropertiesController.TestABooleanValueDrivesABooleanProperty;
begin
  FController.BoldProperties.Expression := 'aBoolean';
  Drive(FEdit, 'Enabled');
  TBoldQueueable.DisplayAll;
  Assert.IsFalse(FEdit.Enabled, 'aBoolean is False');
  FObject.aBoolean := True;
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FEdit.Enabled, 'aBoolean is True');
end;

procedure TTestBoldPropertiesController.TestAnIntegerValueDrivesAPropertyOfASubObject;
begin
  FController.BoldProperties.Expression := 'aInteger';
  Drive(FEdit, 'Font.Height');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(20, FEdit.Font.Height);
  FObject.aInteger := 30;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(30, FEdit.Font.Height);
end;

procedure TTestBoldPropertiesController.TestAStringValueFillsAStringsProperty;
var
  Memo: TMemo;
  Driven: TBoldDrivenProperty;
begin
  Memo := TMemo.Create(FForm);
  Memo.Parent := FForm;
  FObject.aString := 'first line'#13#10'second line';
  Driven := FController.DrivenProperties.Add;
  Driven.VCLComponent := Memo;
  Driven.PropertyName := 'Lines';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(2, Memo.Lines.Count, 'a line of the memo per line of the value');
  Assert.AreEqual('second line', Memo.Lines[1], False);
end;

procedure TTestBoldPropertiesController.TestWithoutAnObjectTheTextIsEmpty;
begin
  Drive(FEdit, 'Text');
  TBoldQueueable.DisplayAll;
  FHandle.Value := nil;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('', string(FEdit.Text), False);
end;

procedure TTestBoldPropertiesController.TestAReadOnlyPropertyIsNotWrittenBackWhenTheComponentIsLeft;
var
  Driven: TBoldDrivenProperty;
begin
  Driven := Drive(FEdit, 'Text');
  Assert.IsTrue(Driven.ReadOnly, 'the default');
  TBoldQueueable.DisplayAll;
  FEdit.Text := cSecond;
  LeaveTheEdit;
  Assert.AreEqual(cFirst, FObject.aString, False);
end;

procedure TTestBoldPropertiesController.TestAPropertyThatIsNotReadOnlyIsWrittenBackWhenTheComponentIsLeft;
begin
  Drive(FEdit, 'Text').ReadOnly := False;
  TBoldQueueable.DisplayAll;
  FEdit.Text := cSecond;
  Assert.AreEqual(cFirst, FObject.aString, False, 'not written while the component has the edit');
  LeaveTheEdit;
  Assert.AreEqual(cSecond, FObject.aString, False, 'written when the component is left');
end;

procedure TTestBoldPropertiesController.TestTheOnExitOfTheApplicationIsStillCalled;
begin
  // The controller puts its own handler into OnExit and keeps the one it found
  FEdit.OnExit := EditExit;
  Drive(FEdit, 'Text').ReadOnly := False;
  TBoldQueueable.DisplayAll;
  FEdit.Text := cSecond;
  LeaveTheEdit;
  Assert.AreEqual(1, FExits, 'the handler of the application');
  Assert.AreEqual(cSecond, FObject.aString, False, 'and the value is written');
end;

procedure TTestBoldPropertiesController.TestAFreedComponentIsForgotten;
var
  Driven: TBoldDrivenProperty;
begin
  Driven := Drive(FEdit, 'Text');
  TBoldQueueable.DisplayAll;
  FreeAndNil(FEdit);
  Assert.IsNull(Driven.VCLComponent, 'the driven property has let go of the component');
  // And a change of the value writes to nothing
  FObject.aString := cSecond;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual('other edit', string(FOtherEdit.Text), False);
end;

procedure TTestBoldPropertiesController.TestCreatePropertyControllerMappingDrivesTheProperty;
begin
  // A controller of its own, owned by the component it drives
  CreatePropertyControllerMapping(FHandle, 'aString', FOtherEdit, 'Text');
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cFirst, string(FOtherEdit.Text), False);
  FObject.aString := cSecond;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(cSecond, string(FOtherEdit.Text), False);
end;

initialization
  BoldRegisterTest(TTestBoldPropertiesController);

{$ENDIF}

end.
