unit Test.BoldPageControl;

{ Tests for the VCL TBoldPageControl (#162): a page control that makes the
  page active whose component name is the value of an expression. It only
  shows: a page that is chosen in the control is not written to the object.

  The control sits on a form that is created and never shown; Bold's display
  queue is run with TBoldQueueable.DisplayAll. The SQLite-backed BoldTestDM,
  BoldTestModel: an APersistentClass has aString.

  Not covered, as for every headless test of a control: painting, focus and
  the keyboard and mouse handling of Windows.

  Windows only: TBoldPageControl is a VCL control. On other platforms the
  unit is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  Vcl.ComCtrls,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldPageControl;

type
  [Category('Handles')]
  TTestBoldPageControl = class(TBoldTestCase)
  private
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FPages: TBoldPageControl;
    FPageOne, FPageTwo, FPageThree: TTabSheet;
    FObject: TObject;
    function NewPage(const AName: string): TTabSheet;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestThePageNamedByTheValueIsActive;
    procedure TestFollowsAChangeOfTheAttribute;
    procedure TestFollowsTheHandleToAnotherObject;
    procedure TestAValueThatNamesNoPageLeavesTheActivePage;
    procedure TestAPageChosenInTheControlIsNotWrittenToTheObject;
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
  cPageOne = 'PageOne';
  cPageTwo = 'PageTwo';
  cPageThree = 'PageThree';

{ TTestBoldPageControl }

function TTestBoldPageControl.NewPage(const AName: string): TTabSheet;
begin
  Result := TTabSheet.Create(FForm);
  Result.Name := AName;
  Result.PageControl := FPages;
end;

procedure TTestBoldPageControl.SetUp;
var
  Obj: TAPersistentClass;
begin
  inherited;
  EnsureBoldTestDM;
  Obj := TAPersistentClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Obj.aString := cPageTwo;
  FObject := Obj;

  FHandle := TBoldReferenceHandle.Create(nil);
  FHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FHandle.StaticValueTypeName := 'APersistentClass';
  FHandle.Value := Obj;

  FForm := TForm.CreateNew(nil);
  FPages := TBoldPageControl.Create(FForm);
  FPages.Parent := FForm;
  FPageOne := NewPage(cPageOne);
  FPageTwo := NewPage(cPageTwo);
  FPageThree := NewPage(cPageThree);
  FPages.BoldProperties.Expression := 'aString';
  FPages.BoldHandle := FHandle;
end;

procedure TTestBoldPageControl.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

procedure TTestBoldPageControl.TestThePageNamedByTheValueIsActive;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreSame(FPageTwo, FPages.ActivePage);
end;

procedure TTestBoldPageControl.TestFollowsAChangeOfTheAttribute;
begin
  TBoldQueueable.DisplayAll;
  TAPersistentClass(FObject).aString := cPageThree;
  Assert.AreSame(FPageTwo, FPages.ActivePage, 'before the display queue has run');
  TBoldQueueable.DisplayAll;
  Assert.AreSame(FPageThree, FPages.ActivePage, 'after it');
end;

procedure TTestBoldPageControl.TestFollowsTheHandleToAnotherObject;
var
  Other: TAPersistentClass;
begin
  TBoldQueueable.DisplayAll;
  Other := TAPersistentClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Other.aString := cPageOne;
  FHandle.Value := Other;
  TBoldQueueable.DisplayAll;
  Assert.AreSame(FPageOne, FPages.ActivePage);
end;

procedure TTestBoldPageControl.TestAValueThatNamesNoPageLeavesTheActivePage;
begin
  TBoldQueueable.DisplayAll;
  TAPersistentClass(FObject).aString := 'no page has this name';
  TBoldQueueable.DisplayAll;
  Assert.AreSame(FPageTwo, FPages.ActivePage);
end;

procedure TTestBoldPageControl.TestAPageChosenInTheControlIsNotWrittenToTheObject;
begin
  TBoldQueueable.DisplayAll;
  FPages.ActivePage := FPageOne;
  TBoldQueueable.DisplayAll;
  Assert.AreSame(FPageOne, FPages.ActivePage, 'the chosen page stays');
  Assert.AreEqual(cPageTwo, TAPersistentClass(FObject).aString, False, 'and the object keeps its value');
end;

initialization
  BoldRegisterTest(TTestBoldPageControl);

{$ENDIF}

end.
