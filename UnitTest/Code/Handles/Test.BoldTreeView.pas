unit Test.BoldTreeView;

{ Tests for the VCL TBoldTreeView (#162): the tree shows a parent/child
  structure, a node gets its children when it is expanded, and nodes follow a
  renamed, an added and a deleted element. The tree sits on a form that is
  created and never shown; Bold's display queue is run with
  TBoldQueueable.DisplayAll. The SQLite-backed BoldTestDM, BoldTestModel: a
  SomeClass has a parent and children.

  The tree is set up in code as a form file does it for the SimpleTreeView
  example: a part of the tree's controller gives the top-level nodes, and one
  node description, named as the class, gives a node its text and its
  children.

  Not covered, as for every headless test of a control: painting, icons,
  focus, drag and drop, multiple selection and the keyboard and mouse
  handling of Windows.

  Windows only: TBoldTreeView is a VCL control. On other platforms the unit
  is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  Vcl.ComCtrls,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldTreeView;

type
  [Category('Handles')]
  TTestBoldTreeView = class(TBoldTestCase)
  private
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FTree: TBoldTreeView;
    // SomeClass objects: the top has the children first and second, and
    // first has the child grandchild
    FTop, FFirst, FSecond, FGrandchild: TObject;
    function TopLevelCount: Integer;
    function TopLevelNode(AIndex: Integer): TTreeNode;
    procedure ExpandNode(ANode: TTreeNode);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTheTopLevelNodesAreTheChildrenOfTheHandlesValue;
    procedure TestExpandingANodeShowsItsChildren;
    procedure TestWithAutoExpandLevelsTheTopLevelIsExpandedAtOnce;
    procedure TestANodeFollowsARenamedElement;
    procedure TestTheTopLevelFollowsAnAddedAndADeletedElement;
    procedure TestAnExpandedNodeFollowsAnAddedChild;
    procedure TestTheCurrentElementIsTheElementOfTheSelectedNode;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  BoldSystem,
  BoldQueue,
  BoldNodeControlPack,
  BoldGenericListControlPack,
  dmBoldTest,
  BoldTestModel;

const
  cSomeClass = 'SomeClass';

{ TTestBoldTreeView }

procedure TTestBoldTreeView.SetUp;

  function NewSomeClass(const AString: string; AParent: TObject): TSomeClass;
  begin
    Result := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
    Result.aString := AString;
    if Assigned(AParent) then
      Result.parent := TSomeClass(AParent);
  end;

  // The children of an element, each shown by the node description that is
  // named as its class
  procedure TheChildren(APart: TBoldGenericListPart);
  begin
    APart.ElementExpression := 'child';
    APart.ControllerExpression := 'self.oclType';
    APart.InterpretAsList := True;
    APart.Name := cSomeClass;
  end;

var
  Description: TBoldNodeDescription;
begin
  inherited;
  EnsureBoldTestDM;
  FTop := NewSomeClass('the top', nil);
  FFirst := NewSomeClass('first', FTop);
  FSecond := NewSomeClass('second', FTop);
  FGrandchild := NewSomeClass('grandchild', FFirst);

  FHandle := TBoldReferenceHandle.Create(nil);
  FHandle.StaticSystemHandle := BoldTestDM.BoldSystemHandle1;
  FHandle.StaticValueTypeName := cSomeClass;
  FHandle.Value := TSomeClass(FTop);

  FForm := TForm.CreateNew(nil);
  FTree := TBoldTreeView.Create(FForm);
  FTree.Parent := FForm;
  TheChildren(FTree.BoldProperties.Parts.Add);
  Description := FTree.BoldProperties.NodeDescriptions.Add;
  Description.Name := cSomeClass;
  Description.ContextTypeName := cSomeClass;
  Description.HideNodeWithNoChildren := False;
  TheChildren(Description.ListController.Parts.Add);
  Description.IconController.Expression := '0';
  Description.TextController.Expression := 'aString';
  FTree.BoldHandle := FHandle;
end;

procedure TTestBoldTreeView.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  if Assigned(BoldTestDM) and BoldTestDM.BoldSystemHandle1.Active then
    BoldTestDM.BoldSystemHandle1.System.Discard;
  CloseBoldTestDM;
  inherited;
end;

function TTestBoldTreeView.TopLevelCount: Integer;
var
  Node: TTreeNode;
begin
  Result := 0;
  Node := FTree.Items.GetFirstNode;
  while Assigned(Node) do
  begin
    Inc(Result);
    Node := Node.getNextSibling;
  end;
end;

function TTestBoldTreeView.TopLevelNode(AIndex: Integer): TTreeNode;
var
  i: Integer;
begin
  Result := FTree.Items.GetFirstNode;
  for i := 1 to AIndex do
    if Assigned(Result) then
      Result := Result.getNextSibling;
  Assert.IsTrue(Assigned(Result), Format('the tree has a top-level node %d', [AIndex]));
end;

{ As a click on the button of a node does; the children come with the display
  queue }
procedure TTestBoldTreeView.ExpandNode(ANode: TTreeNode);
begin
  ANode.Expand(False);
  TBoldQueueable.DisplayAll;
end;

procedure TTestBoldTreeView.TestTheTopLevelNodesAreTheChildrenOfTheHandlesValue;
begin
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(2, TopLevelCount, 'a node per child of the top');
  Assert.AreEqual('first', TopLevelNode(0).Text);
  Assert.AreEqual('second', TopLevelNode(1).Text);
  Assert.AreEqual(2, FTree.Items.Count, 'and no node below them before one is expanded');
end;

procedure TTestBoldTreeView.TestExpandingANodeShowsItsChildren;
var
  First: TTreeNode;
begin
  TBoldQueueable.DisplayAll;
  First := TopLevelNode(0);
  Assert.AreEqual(0, First.Count, 'no child node before the node is expanded');
  ExpandNode(First);
  Assert.AreEqual(1, First.Count, 'a node per child of first');
  Assert.AreEqual('grandchild', First.Item[0].Text);
  Assert.AreEqual(3, FTree.Items.Count, 'second is not expanded');
end;

procedure TTestBoldTreeView.TestWithAutoExpandLevelsTheTopLevelIsExpandedAtOnce;
begin
  FTree.AutoExpandLevels := 0;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(2, TopLevelCount);
  Assert.AreEqual(1, TopLevelNode(0).Count, 'first has its child node without being expanded by hand');
  Assert.AreEqual('grandchild', TopLevelNode(0).Item[0].Text);
  Assert.AreEqual(0, TopLevelNode(1).Count, 'second has no child');
end;

procedure TTestBoldTreeView.TestANodeFollowsARenamedElement;
begin
  TBoldQueueable.DisplayAll;
  TSomeClass(FFirst).aString := 'first, renamed';
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(2, TopLevelCount);
  Assert.AreEqual('first, renamed', TopLevelNode(0).Text);
end;

procedure TTestBoldTreeView.TestTheTopLevelFollowsAnAddedAndADeletedElement;
var
  Third: TSomeClass;
begin
  TBoldQueueable.DisplayAll;
  Third := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Third.aString := 'third';
  Third.parent := TSomeClass(FTop);
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(3, TopLevelCount, 'a node for the new child');
  Assert.AreEqual('third', TopLevelNode(2).Text);

  Third.Delete;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(2, TopLevelCount, 'the node of the deleted child is gone');
  Assert.AreEqual('first', TopLevelNode(0).Text);
  Assert.AreEqual('second', TopLevelNode(1).Text);
end;

procedure TTestBoldTreeView.TestAnExpandedNodeFollowsAnAddedChild;
var
  Another: TSomeClass;
begin
  TBoldQueueable.DisplayAll;
  ExpandNode(TopLevelNode(0));
  Another := TSomeClass.Create(BoldTestDM.BoldSystemHandle1.System);
  Another.aString := 'another grandchild';
  Another.parent := TSomeClass(FFirst);
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(2, TopLevelNode(0).Count, 'a node for the new child of first');
  Assert.AreEqual('another grandchild', TopLevelNode(0).Item[1].Text);
end;

procedure TTestBoldTreeView.TestTheCurrentElementIsTheElementOfTheSelectedNode;
begin
  TBoldQueueable.DisplayAll;
  FTree.Selected := TopLevelNode(1) as TBoldTreeNode;
  Assert.IsTrue(FTree.CurrentElement = FSecond, 'the element of the selected node');
end;

initialization
  BoldRegisterTest(TTestBoldTreeView);

{$ENDIF}

end.
