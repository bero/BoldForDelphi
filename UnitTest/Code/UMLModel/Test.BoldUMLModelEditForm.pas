unit Test.BoldUMLModelEditForm;

{ Tests for the VCL model editor's form. The form is created for a model of its
  own and never shown; its event handlers are called as the menu and the tree do.

  Windows only: the form is VCL. On other platforms the unit is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  BoldTestFramework,
  BoldEdit,
  BoldModel,
  BoldUMLModel,
  BoldUMLModelEditForm;

type
  [Category('UMLModel')]
  TTestBoldUMLModelEditForm = class(TBoldTestCase)
  private
    FModel: TBoldModel;
    FForm: TBoldModelEditFrm;
    FRoot: TUMLClass;
    FOther: TUMLClass;
    function ClassCount: Integer;
    function DeleteCurrent: string;
    function Rename(Element: TUMLModelElement; Edit: TBoldEdit; const NewName: string): string;
    procedure CheckNeedsAName(Element: TUMLModelElement; Edit: TBoldEdit; const Kind: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDeletingTheRootClassSaysWhyNot;
    procedure TestDeletingAnotherClassDeletesIt;
    procedure TestMenuOffersDeleteForAnotherClassOnly;
    procedure TestRenamedRootClassStaysTheRootClass;
    procedure TestEmptyNameIsRefused;
    procedure TestAssociationAndRoleMayHaveAnEmptyName;
    procedure TestAnotherNameIsStored;
    procedure TestTreeAndGridsCheckTheName;
    procedure TestEditorOpensAgainAfterItsDataModuleIsFreed;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Classes,
  BoldEnvironment,
  BoldGrid,
  BoldQueue,
  BoldUMLModelEdit,
  BoldUMLModelEditorHandlesDataModule,
  BoldUMLModelSupport;

type
  TListeningEnvironment = class(TBoldFreestandingEnvironmentConfiguration)
  public
    Shown: string;
    procedure InformUser(const Text: string); overload; override;
  end;

procedure TListeningEnvironment.InformUser(const Text: string);
begin
  Shown := Shown + Text;
end;

{ TTestBoldUMLModelEditForm }

procedure TTestBoldUMLModelEditForm.SetUp;
var
  i: Integer;
begin
  inherited;
  FModel := TBoldModel.Create(nil);
  FModel.EnsuredUMLModel;
  FForm := UMLModelEditor.EnsureFormForBoldModel(FModel) as TBoldModelEditFrm;
  if not FForm.CurrentModelIsBoldified then
    FForm.Boldifymodel1Click(nil);
  FRoot := TBoldUMLBoldify.GetRootClass(FModel.EnsuredUMLModel);
  FForm.CurrentElement := FModel.EnsuredUMLModel;
  FForm.NewClass1Click(nil);
  FOther := nil;
  for i := 0 to ClassCount - 1 do
    if FModel.EnsuredUMLModel.Classes[i] <> FRoot then
      FOther := FModel.EnsuredUMLModel.Classes[i];
  Assert.IsNotNull(FOther, 'a class that is not the root class');
end;

procedure TTestBoldUMLModelEditForm.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FModel);
  inherited;
end;

function TTestBoldUMLModelEditForm.ClassCount: Integer;
begin
  Result := FModel.EnsuredUMLModel.Classes.Count;
end;

// Deletes as the Delete key and the menu item do, and returns what was shown
function TTestBoldUMLModelEditForm.DeleteCurrent: string;
var
  Environment: TListeningEnvironment;
  SavedEnvironment: TBoldEnvironmentConfiguration;
begin
  SavedEnvironment := BoldInternalCustomConfiguration;
  Environment := TListeningEnvironment.Create;
  try
    BoldInternalCustomConfiguration := Environment;
    FForm.DeleteXxx1Click(nil);
    Result := Environment.Shown;
  finally
    BoldInternalCustomConfiguration := SavedEnvironment;
    // Making a configuration makes BoldEffectiveEnvironment look again
    TBoldFreestandingEnvironmentConfiguration.Create.Free;
    Environment.Free;
  end;
end;

// Application owns the data module and frees it first when a program ends; the
// unit's finalization then relies on the variable being nil
procedure TTestBoldUMLModelEditForm.TestEditorOpensAgainAfterItsDataModuleIsFreed;
begin
  FreeAndNil(FForm);
  dmBoldUMLModelEditorHandles.Free;
  Assert.IsTrue(dmBoldUMLModelEditorHandles = nil, 'the variable is cleared');
  FForm := UMLModelEditor.EnsureFormForBoldModel(FModel) as TBoldModelEditFrm;
  Assert.IsTrue(FForm.CurrentModelIsBoldified, 'the new form shows the model');
end;

procedure TTestBoldUMLModelEditForm.TestDeletingTheRootClassSaysWhyNot;
var
  Before: Integer;
begin
  Before := ClassCount;
  FForm.CurrentElement := FRoot;
  Assert.AreEqual(FRoot.Name + ' is the root class of the model and cannot be deleted. You can rename it.',
    DeleteCurrent);
  Assert.AreEqual(Before, ClassCount, 'classes');
end;

procedure TTestBoldUMLModelEditForm.TestDeletingAnotherClassDeletesIt;
var
  Before: Integer;
begin
  Before := ClassCount;
  FForm.CurrentElement := FOther;
  Assert.AreEqual('', DeleteCurrent);
  Assert.AreEqual(Before - 1, ClassCount, 'classes');
end;

procedure TTestBoldUMLModelEditForm.TestMenuOffersDeleteForAnotherClassOnly;
begin
  FForm.CurrentElement := FOther;
  FForm.popTreePopup(nil);
  Assert.IsTrue(FForm.DeleteXxx1.Visible, 'popup menu, another class');
  Assert.IsTrue(FForm.Deletexxx2.Visible, 'main menu, another class');

  FForm.CurrentElement := FRoot;
  FForm.popTreePopup(nil);
  Assert.IsFalse(FForm.DeleteXxx1.Visible, 'popup menu, root class');
  Assert.IsFalse(FForm.Deletexxx2.Visible, 'main menu, root class');
end;

// What the message advises. Unboldify and boldify is what a save and a load do
procedure TTestBoldUMLModelEditForm.TestRenamedRootClassStaysTheRootClass;
var
  Before: Integer;
begin
  Before := ClassCount;
  FRoot.Name := 'BuildingRoot';
  FForm.Boldifymodel1Click(nil);
  Assert.IsFalse(FForm.CurrentModelIsBoldified, 'unboldified');
  FForm.Boldifymodel1Click(nil);
  Assert.IsTrue(FForm.CurrentModelIsBoldified, 'boldified again');
  Assert.AreEqual('BuildingRoot', TBoldUMLBoldify.GetRootClass(FModel.EnsuredUMLModel).Name);
  Assert.AreEqual(Before, ClassCount, 'classes');
end;

// Types NewName in the name field and leaves it. Returns what was shown
function TTestBoldUMLModelEditForm.Rename(Element: TUMLModelElement; Edit: TBoldEdit; const NewName: string): string;
var
  Environment: TListeningEnvironment;
  SavedEnvironment: TBoldEnvironmentConfiguration;
begin
  Edit.HandleNeeded; // the text is neither shown nor stored without it
  TBoldQueueable.DisplayAll; // the tree selects the model when it is shown first
  FForm.CurrentElement := Element;
  TBoldQueueable.DisplayAll;
  Assert.AreEqual(Element.Name, Edit.Text, Edit.Name + ' shows the name');
  SavedEnvironment := BoldInternalCustomConfiguration;
  Environment := TListeningEnvironment.Create;
  try
    BoldInternalCustomConfiguration := Environment;
    Edit.Text := NewName;
    TBoldQueueable.ApplyAll;
    TBoldQueueable.DisplayAll;
    Result := Environment.Shown;
  finally
    BoldInternalCustomConfiguration := SavedEnvironment;
    // Making a configuration makes BoldEffectiveEnvironment look again
    TBoldFreestandingEnvironmentConfiguration.Create.Free;
    Environment.Free;
  end;
end;

procedure TTestBoldUMLModelEditForm.CheckNeedsAName(Element: TUMLModelElement; Edit: TBoldEdit; const Kind: string);
var
  OldName: string;
  NewName: string;
begin
  Element.Name := 'OldName';
  OldName := Element.Name;
  for NewName in TArray<string>.Create('', '  ') do
  begin
    Assert.AreEqual(Kind + ' needs a name', Rename(Element, Edit, NewName), Edit.Name);
    Assert.AreEqual(OldName, Element.Name, Kind + ' keeps its name');
    Assert.AreEqual(OldName, Edit.Text, Edit.Name + ' shows the old name again');
  end;
end;

procedure TTestBoldUMLModelEditForm.TestEmptyNameIsRefused;
var
  Model: TUMLModel;
  Package: TUMLPackage;
  Attribute: TUMLAttribute;
  Operation: TUMLOperation;
  Parameter: TUMLParameter;
begin
  Model := FModel.EnsuredUMLModel;
  Package := TUMLPackage.Create(Model.BoldSystem);
  Package.namespace_ := Model;
  Attribute := TUMLAttribute.Create(Model.BoldSystem);
  Attribute.owner := FOther;
  Operation := TUMLOperation.Create(Model.BoldSystem);
  Operation.owner := FOther;
  Parameter := TUMLParameter.Create(Model.BoldSystem);
  Parameter.behavioralFeature := Operation;

  CheckNeedsAName(FOther, FForm.tbxClassName, 'A class');
  CheckNeedsAName(Attribute, FForm.tbxAttributeName, 'An attribute');
  CheckNeedsAName(Operation, FForm.tbxOperationName, 'An operation');
  CheckNeedsAName(Parameter, FForm.tbxParameterName, 'A parameter');
  CheckNeedsAName(Package, FForm.tbxPackageName, 'A package');
  CheckNeedsAName(Model, FForm.tbxModelName, 'A model');
end;

// Boldify gives them a name made from the classes
procedure TTestBoldUMLModelEditForm.TestAssociationAndRoleMayHaveAnEmptyName;
var
  Model: TUMLModel;
  Association: TUMLAssociation;
begin
  Model := FModel.EnsuredUMLModel;
  Association := TUMLAssociation.Create(Model.BoldSystem);
  Association.namespace_ := Model;
  Association.Name := 'Ownership';
  Association.connection.AddNew;
  Association.connection.AddNew;
  Association.connection[0].Name := 'Owner';

  Assert.AreEqual('', Rename(Association.connection[0], FForm.tbxAssociationEndName, ''));
  Assert.AreEqual('', Association.connection[0].Name);
  Assert.AreEqual('', Rename(Association, FForm.tbxAssociationName, ''));
  Assert.AreEqual('', Association.Name);
end;

procedure TTestBoldUMLModelEditForm.TestAnotherNameIsStored;
begin
  Assert.AreEqual('', Rename(FOther, FForm.tbxClassName, 'Building'));
  Assert.AreEqual('Building', FOther.Name);
end;

// The name can be typed there as well. They use the renderer of the name fields
procedure TTestBoldUMLModelEditForm.TestTreeAndGridsCheckTheName;
var
  i, c: Integer;
  Grid: TBoldGrid;
  Count: Integer;
begin
  Count := 0;
  for i := 0 to FForm.ComponentCount - 1 do
    if FForm.Components[i] is TBoldGrid then
    begin
      Grid := TBoldGrid(FForm.Components[i]);
      for c := 0 to Grid.Columns.Count - 1 do
        if SameText(Trim(Grid.Columns[c].BoldProperties.Expression), 'name') then
        begin
          Inc(Count);
          Assert.IsTrue(Assigned(Grid.Columns[c].BoldProperties.Renderer), Grid.Name);
        end;
    end;
  Assert.AreEqual(10, Count, 'grids with a name column');

  Count := 0;
  for i := 0 to FForm.BoldTreeView1.BoldProperties.NodeDescriptions.Count - 1 do
    with FForm.BoldTreeView1.BoldProperties.NodeDescriptions[i] do
      if SameText(Trim(TextController.Expression), 'name') then
      begin
        Inc(Count);
        Assert.IsTrue(Assigned(TextController.Renderer), Name);
      end;
  Assert.IsTrue(Count >= 5, 'nodes that show the name');
end;

initialization
  BoldRegisterTest(TTestBoldUMLModelEditForm);

{$ENDIF}

end.
