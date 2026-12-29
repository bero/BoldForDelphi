unit Test.BoldUMLModelEditForm;

{ Tests for the VCL model editor's form. The form is created for a model of its
  own and never shown; its event handlers are called as the menu and the tree do.

  Windows only: the form is VCL. On other platforms the unit is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  BoldTestFramework,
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
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDeletingTheRootClassSaysWhyNot;
    procedure TestDeletingAnotherClassDeletesIt;
    procedure TestMenuOffersDeleteForAnotherClassOnly;
    procedure TestRenamedRootClassStaysTheRootClass;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  BoldEnvironment,
  BoldUMLModelEdit,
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

initialization
  BoldRegisterTest(TTestBoldUMLModelEditForm);

{$ENDIF}

end.
