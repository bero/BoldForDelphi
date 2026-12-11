{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit Test.BoldModelEditorData;

{ Tests of the data module that the model editor's LCL and FMX clients share
  (#128): its datasets show the classes of the model and the attributes of
  the selected class, its commands change the model, and a change made
  through the values of a client's dialog is saved and generated. The same
  source for the Delphi (DUnitX) and the Free Pascal (FPCUnit) test programs.
  No user interface is involved: the data module and its datasets work
  without one. }

interface

uses
  BoldTestFramework,
  BoldUMLModel,
  BoldModelEditorData;

type
  TTestBoldModelEditorData = class(TBoldTestCase)
  private
    FTempFolder: string;
    FData: TdmModelEditor;
    // What the client's question and save dialog answer
    FAnswer: TModelEditorSaveAnswer;
    FAsked: Integer;
    FChosenFile: string;
    // What the client's question before a delete answers, and what it asked
    FConfirm: Boolean;
    FQuestion: string;
    FQuestions: Integer;
    function AskSave(const ADocumentName: string): TModelEditorSaveAnswer;
    function ConfirmDelete(const AQuestion: string): Boolean;
    function ChooseFile(var AFileName: string): Boolean;
    procedure OpenInvoicing;
    // Invoicing.bld saved to the temporary folder, opened from there
    procedure OpenACopyOfInvoicing;
    procedure SelectClassNamed(const AName: string);
    procedure DeleteTheSelectedClass;
    // For WillRaise: a class and an attribute given an empty name
    procedure ApplyAnEmptyClassName;
    procedure ApplyAnEmptyAttributeName;
    // For WillRaise: Customer given its subclass Sub, or no superclass
    procedure MakeCustomerASubclassOfSub;
    procedure TakeCustomersSuperclass;
    // Selects the role AName of the selected class in bdsRoles
    procedure SelectRoleNamed(const AName: string);
    // For WillRaise: the selected role given an empty role name, an empty
    // name for its own end, or an other class the model does not have
    procedure ApplyAnEmptyRoleName;
    procedure ApplyAnEmptyOwnRoleName;
    procedure AddAnAssociationToAnUnknownClass;
    // Selects the attribute AName of the selected class in bdsAttributes
    function SelectAttributeNamed(const AName: string): TUMLAttribute;
    // Selects the method AName of the selected class in bdsOperations
    function SelectMethodNamed(const AName: string): TUMLOperation;
    // For WillRaise: the selected method given an empty name, a parameter
    // without a name or a type, no return type as a function, a kind Bold
    // does not have; a new method without a name
    procedure ApplyAnEmptyMethodName;
    procedure ApplyAParameterWithoutAName;
    procedure ApplyAParameterWithoutAType;
    procedure ApplyAFunctionWithoutAReturnType;
    procedure ApplyAnUnknownMethodKind;
    procedure AddAMethodWithoutAName;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestOpenShowsTheClasses;
    procedure TestSelectingAClassShowsItsAttributes;
    procedure TestOpenIsNoChange;
    // The model a client opens at start: a file that cannot be read raises
    // with the file in the message, and the model before stays
    procedure TestOpenAtStartNamesAFileThatCannotBeRead;
    procedure TestOpenAtStartOpensAModel;
    procedure TestAddClassSelectsTheNewClass;
    procedure TestDeleteClassRemovesItsRow;
    procedure TestTheRootClassIsNotDeleted;
    procedure TestAddAttributeToTheSelectedClass;
    procedure TestDeleteAttributeRemovesItsRow;
    // A change made through the values of a client's dialog is saved
    procedure TestAChangeInTheDialogValuesIsSaved;
    // The grids show and select; the clients edit in a dialog
    procedure TestTheClassesAndAttributesAreReadOnly;
    // The values a client's dialogs show, and what they give back
    procedure TestClassValues;
    procedure TestNewClassValuesHaveANameNoClassHas;
    procedure TestAddClassWithTheValuesOfADialog;
    procedure TestAClassNeedsAName;
    // The superclass is chosen in the class dialog: of every class but the
    // class itself and its subclasses, so no cycle can be chosen
    procedure TestSuperclassNamesLeaveOutTheClassAndItsSubclasses;
    procedure TestTheRootClassHasNoSuperclassToChoose;
    procedure TestAddClassUnderTheChosenSuperclass;
    procedure TestApplyClassValuesMovesTheClass;
    procedure TestASuperclassThatMakesACycleIsRefused;
    procedure TestAClassOfABoldifiedModelNeedsASuperclass;
    // A model that is not boldified, as a new one, allows no superclass
    procedure TestANewModelAllowsNoSuperclass;
    procedure TestAttributeValues;
    procedure TestNewAttributeValues;
    procedure TestAddAttributeWithTheValuesOfADialog;
    procedure TestAnAttributeNeedsAName;
    // The attribute types the attribute dialog offers
    procedure TestTypeNamesForTheAttributeDialog;
    // Generating flattens and boldifies the UML model and undoes it
    procedure TestGenerateIsNoChange;
    // After a change Bold makes its stored model again from the UML model,
    // which it boldifies for that
    procedure TestGenerateAfterSavingAChangeIsNoChange;
    procedure TestAnAddedClassIsGenerated;
    procedure TestOpenAnotherModel;
    procedure TestNewModelHasTheRootClassAndCanBeSaved;
    procedure TestTitleShowsTheFileAndAChange;
    procedure TestCloseModelWithoutChangesAsksNothing;
    procedure TestCloseModelCancelKeepsTheChanges;
    procedure TestCloseModelSavesTheChanges;
    procedure TestCloseModelDiscards;
    procedure TestSaveModelOfANewModelAsksForAFile;
    procedure TestWhatCanBeDone;
    // The type names of a form, which the clients' status bars name
    procedure TestTypeNamesOfAForm;
    // The consistency check: its findings are the rows of bdsViolations,
    // the most severe first, and a status line sums them up
    procedure TestValidateShowsTheFindings;
    procedure TestValidationSummaryIsEmptyUntilAModelIsChecked;
    // A finding leads to what it is about
    procedure TestSelectViolationElementSelectsTheClass;
    procedure TestSelectViolationElementSelectsTheAttribute;
    // The findings are of the model checked: a model opened after has none
    procedure TestOpenDropsTheFindings;
    // The findings are shown, not edited
    procedure TestTheFindingsAreReadOnly;
    // Associations: the roles of the selected class are the association ends
    // it navigates to, edited in a dialog with both ends of the association
    procedure TestSelectingAClassShowsItsRoles;
    procedure TestTheRolesAreReadOnly;
    procedure TestAssociationValues;
    procedure TestNewAssociationValues;
    procedure TestAddAssociationWithTheValuesOfADialog;
    procedure TestApplyAssociationValuesChangesBothEnds;
    procedure TestDeleteAssociationRemovesTheRoleFromBothClasses;
    // A delete asks OnConfirmDelete first, with a question that names what
    // goes: No keeps it, yes deletes it
    procedure TestDeleteClassAsksFirst;
    procedure TestDeleteAttributeAsksFirstAndNamesItsClass;
    procedure TestDeleteAssociationAsksFirst;
    procedure TestAnAssociationNeedsRoleNamesAndAnOtherClass;
    procedure TestAnAddedAssociationIsSavedAndGenerated;
    procedure TestSelectViolationElementSelectsTheRole;
    // Derivations: the OCL expression of a derived attribute or role, and
    // the context Bold's OCL editor checks it in
    procedure TestAttributeValuesHoldTheDerivation;
    procedure TestApplyAttributeValuesSetsTheDerivation;
    procedure TestUnchangedValuesLeaveTheModelAsItWas;
    procedure TestOclContextIsTheClass;
    procedure TestOclContextFollowsAChangeOfTheModel;
    procedure TestOclContextOfANewModel;
    procedure TestAssociationValuesHoldTheDerivation;
    procedure TestADerivedAssociationIsNotPersistent;
    procedure TestADerivationIsSaved;
    procedure TestOnlyOtherLineBreaksAreNoEdit;
    // A derived member without a derivation is derived in Delphi code
    procedure TestADerivedAttributeWithoutOclIsDerivedInCode;
    // Methods: the operations of the selected class, shown read-only
    procedure TestSelectingAClassShowsItsMethods;
    procedure TestTheMethodsAreReadOnly;
    procedure TestSelectViolationElementSelectsTheOperation;
    // Methods are added, changed and deleted through the values of a
    // client's dialog (#143): the parameters with their keyword, a
    // function's return type, the visibility, class method and Delphi kind
    procedure TestMethodValues;
    procedure TestNewMethodValues;
    procedure TestAddMethodWithTheValuesOfADialog;
    procedure TestApplyMethodValuesChangesTheParameters;
    procedure TestUnchangedMethodValuesAreNoChange;
    procedure TestAMethodNeedsANameAndItsParametersToo;
    procedure TestDeleteMethodAsksFirstAndNamesItsClass;
    procedure TestTheTypesOfTheMethodDialog;
    procedure TestAnAddedMethodIsSavedAndGenerated;
    procedure TestWhatCanBeDoneWithMethods;
    // What a client's method dialog does with its parameters, and why its
    // OK is disabled
    procedure TestTheParametersOfTheMethodDialog;
    // What a typed beginning completes to in a type box, ignoring case
    procedure TestATypedBeginningIsCompleted;
    // Show inherited: the members of the superclasses too, with the class
    // each belongs to in the Owner column
    procedure TestShowInheritedShowsTheMembersOfTheSuperclasses;
    procedure TestTheOwnerColumnIsVisibleOnlyWithShowInherited;
    procedure TestShowInheritedKeepsTheSelectedRow;
    procedure TestAnInheritedMemberIsEditedInItsOwner;
    // The attribute grid shows whether an attribute is reverse derived
    procedure TestTheAttributesShowReverseDerived;
    // What is selected is the current element of a handle: a Bold grid
    // moves the handle, and a dataset on the handle does not follow it
    procedure TestTheSelectionIsTheHandles;
    procedure TestSelectClassAfterAGridMovedTheHandle;
    // The roles are ordered by name: a renamed role moves in the list, and
    // the dataset, which a grid on it shows, must move with it
    procedure TestARenamedRoleKeepsItsRowInTheDataset;
  end;

implementation

uses
  SysUtils,
  Classes,
  DB,
  BoldElements,
  BoldListHandle,
  BoldOclExpressionCheck,
  BoldUMLTypes,
  BoldUMLAttributes,
  ModelEditorTestSupport;

const
  cInvoicing = 'examples/Compound/Invoicing/Model/Invoicing.bld';
  // Bold's UML model, which has derived associations
  cUMLMetaModel = 'Source/Model/BoldUMLModel.bld';
  // The derivation of Address.AsText in Invoicing.bld
  cAsTextDerivation = 'street + '', '' + postalCode + '' '' + city + '', '' + country';
  cDemoModel = 'examples/Shared/DemoModel.bld';
  cTypeNamesForm = 'examples/Simple/ObjectSpace/CustomAttributes/MainForm.dfm';

{ The Name field (or AFieldName) of every row, sorted, as comma text }
function SortedNames(ADataSet: TDataSet; const AFieldName: string = 'Name'): string;
var
  Names: TStringList;
begin
  Names := TStringList.Create;
  try
    ADataSet.First;
    while not ADataSet.Eof do
    begin
      Names.Add(ADataSet.FieldByName(AFieldName).AsString);
      ADataSet.Next;
    end;
    Names.Sort;
    Result := Names.CommaText;
  finally
    Names.Free;
  end;
end;

{ The Name field (or AFieldName) of every row, in the order of the rows, as
  comma text }
function RowNames(ADataSet: TDataSet; const AFieldName: string = 'Name'): string;
var
  Names: TStringList;
begin
  Names := TStringList.Create;
  try
    ADataSet.First;
    while not ADataSet.Eof do
    begin
      Names.Add(ADataSet.FieldByName(AFieldName).AsString);
      ADataSet.Next;
    end;
    Result := Names.CommaText;
  finally
    Names.Free;
  end;
end;

{ The feature AName of AClass; nil when it has none }
function FeatureNamed(AClass: TUMLClass; const AName: string): TUMLFeature;
var
  i: Integer;
begin
  for i := 0 to AClass.feature.Count - 1 do
    if AClass.feature[i].name = AName then
      Exit(AClass.feature[i]);
  Result := nil;
end;

{ The role AName that AClass navigates; nil when it has none }
function RoleNamed(AClass: TUMLClass; const AName: string): TUMLAssociationEnd;
var
  i: Integer;
begin
  for i := 0 to AClass.associationEnd.Count - 1 do
    if Assigned(AClass.associationEnd[i].otherEnd) and (AClass.associationEnd[i].otherEnd.name = AName) then
      Exit(AClass.associationEnd[i].otherEnd);
  Result := nil;
end;

function SortedText(const ACommaText: string): string;
var
  Names: TStringList;
begin
  Names := TStringList.Create;
  try
    Names.CommaText := ACommaText;
    Names.Sort;
    Result := Names.CommaText;
  finally
    Names.Free;
  end;
end;

function ClassNamed(AModel: TUMLModel; const AName: string): TUMLClass;
var
  i: Integer;
begin
  Result := nil;
  for i := 0 to AModel.Classes.Count - 1 do
    if AModel.Classes[i].Name = AName then
      Exit(AModel.Classes[i] as TUMLClass);
end;

{ TTestBoldModelEditorData }

procedure TTestBoldModelEditorData.SetUp;
begin
  inherited;
  FTempFolder := NewTempFolder('BoldModelEditorData');
  FData := TdmModelEditor.Create(nil);
  FData.OnAskSave := AskSave;
  FData.OnChooseSaveFile := ChooseFile;
  FAnswer := saCancel;
  FAsked := 0;
  FChosenFile := '';
  FConfirm := False;
  FQuestion := '';
  FQuestions := 0;
end;

procedure TTestBoldModelEditorData.TearDown;
begin
  FreeAndNil(FData);
  DeleteFolder(FTempFolder);
  inherited;
end;

function TTestBoldModelEditorData.AskSave(const ADocumentName: string): TModelEditorSaveAnswer;
begin
  Inc(FAsked);
  Result := FAnswer;
end;

function TTestBoldModelEditorData.ConfirmDelete(const AQuestion: string): Boolean;
begin
  Inc(FQuestions);
  FQuestion := AQuestion;
  Result := FConfirm;
end;

function TTestBoldModelEditorData.ChooseFile(var AFileName: string): Boolean;
begin
  AFileName := FChosenFile;
  Result := FChosenFile <> '';
end;

procedure TTestBoldModelEditorData.OpenInvoicing;
begin
  FData.Open(RepositoryFile(cInvoicing));
end;

procedure TTestBoldModelEditorData.OpenACopyOfInvoicing;
var
  CopyName: string;
begin
  CopyName := IncludeTrailingPathDelimiter(FTempFolder) + 'Invoicing.bld';
  OpenInvoicing;
  FData.SaveAs(CopyName);
  FData.Open(CopyName);
end;

procedure TTestBoldModelEditorData.SelectClassNamed(const AName: string);
var
  AClass: TUMLClass;
begin
  AClass := ClassNamed(FData.Document.UMLModel, AName);
  Assert.IsNotNull(AClass, 'the model has a class ' + AName);
  Assert.IsTrue(FData.SelectClass(AClass), 'the class ' + AName + ' is selected');
end;

procedure TTestBoldModelEditorData.SelectRoleNamed(const AName: string);
var
  AClass: TUMLClass;
  i: Integer;
begin
  AClass := FData.CurrentClass;
  Assert.IsNotNull(AClass, 'a class is selected');
  for i := 0 to AClass.associationEnd.Count - 1 do
    if AClass.associationEnd[i].otherEnd.name = AName then
    begin
      Assert.IsTrue(FData.SelectRole(AClass.associationEnd[i].otherEnd), 'the role ' + AName + ' is selected');
      Exit;
    end;
  Assert.Fail(AClass.name + ' has a role ' + AName);
end;

function TTestBoldModelEditorData.SelectAttributeNamed(const AName: string): TUMLAttribute;
var
  AClass: TUMLClass;
  i: Integer;
begin
  AClass := FData.CurrentClass;
  Assert.IsNotNull(AClass, 'a class is selected');
  for i := 0 to AClass.feature.Count - 1 do
    if (AClass.feature[i] is TUMLAttribute) and (AClass.feature[i].name = AName) then
    begin
      Result := AClass.feature[i] as TUMLAttribute;
      Assert.IsTrue(FData.SelectAttribute(Result), 'the attribute ' + AName + ' is selected');
      Exit;
    end;
  Result := nil;
  Assert.Fail(AClass.name + ' has an attribute ' + AName);
end;

procedure TTestBoldModelEditorData.ApplyAnEmptyRoleName;
var
  Values: TModelEditorAssociationValues;
begin
  Values := FData.AssociationValues(FData.CurrentRole);
  Values.Other.RoleName := '';
  FData.ApplyAssociationValues(FData.CurrentRole, Values);
end;

procedure TTestBoldModelEditorData.ApplyAnEmptyOwnRoleName;
var
  Values: TModelEditorAssociationValues;
begin
  Values := FData.AssociationValues(FData.CurrentRole);
  Values.Own.RoleName := ' ';
  FData.ApplyAssociationValues(FData.CurrentRole, Values);
end;

procedure TTestBoldModelEditorData.AddAnAssociationToAnUnknownClass;
var
  Values: TModelEditorAssociationValues;
begin
  Values := FData.NewAssociationValues;
  Values.OtherClass := 'NoSuchClass';
  FData.AddAssociation(Values);
end;

procedure TTestBoldModelEditorData.DeleteTheSelectedClass;
begin
  FData.DeleteClass;
end;

procedure TTestBoldModelEditorData.ApplyAnEmptyClassName;
var
  Values: TModelEditorClassValues;
begin
  Values := FData.ClassValues(FData.CurrentClass);
  Values.Name := ' ';
  FData.ApplyClassValues(FData.CurrentClass, Values);
end;

procedure TTestBoldModelEditorData.MakeCustomerASubclassOfSub;
var
  Values: TModelEditorClassValues;
begin
  Values := FData.ClassValues(ClassNamed(FData.Document.UMLModel, 'Customer'));
  Values.Superclass := 'Sub';
  FData.ApplyClassValues(ClassNamed(FData.Document.UMLModel, 'Customer'), Values);
end;

procedure TTestBoldModelEditorData.TakeCustomersSuperclass;
var
  Values: TModelEditorClassValues;
begin
  Values := FData.ClassValues(ClassNamed(FData.Document.UMLModel, 'Customer'));
  Values.Superclass := '';
  FData.ApplyClassValues(ClassNamed(FData.Document.UMLModel, 'Customer'), Values);
end;

procedure TTestBoldModelEditorData.ApplyAnEmptyAttributeName;
var
  Values: TModelEditorAttributeValues;
begin
  Values := FData.AttributeValues(FData.CurrentAttribute);
  Values.Name := '';
  FData.ApplyAttributeValues(FData.CurrentAttribute, Values);
end;

procedure TTestBoldModelEditorData.TestOpenShowsTheClasses;
var
  Names: string;
begin
  OpenInvoicing;
  Assert.AreEqual(FData.Document.UMLModel.Classes.Count, FData.bdsClasses.RecordCount,
    'a row per class of the model');
  Names := SortedNames(FData.bdsClasses);
  Assert.Contains(Names, 'Customer', 'the classes');
  Assert.Contains(Names, 'Invoice', 'the classes');
  Assert.Contains(Names, 'InvoiceLine', 'the classes');
end;

procedure TTestBoldModelEditorData.TestSelectingAClassShowsItsAttributes;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Assert.AreEqual(SortedText('Number,Name,Email,Phone,PaymentTermDays,IsActive,Notes,' +
    'InvoicedTotal,OpenBalance,OverdueCount'), SortedNames(FData.bdsAttributes),
    'the attributes of Customer');
  SelectClassNamed('Payment');
  Assert.AreEqual(SortedText('PaymentDate,Amount,Reference'), SortedNames(FData.bdsAttributes),
    'the attributes of Payment');
end;

procedure TTestBoldModelEditorData.TestOpenIsNoChange;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SortedNames(FData.bdsAttributes);
  FData.Refresh;
  Assert.IsFalse(FData.Modified, 'opening and looking is no change');
end;

procedure TTestBoldModelEditorData.TestOpenAtStartNamesAFileThatCannotBeRead;
var
  Broken, Message: string;
  Lines: TStringList;
begin
  Broken := IncludeTrailingPathDelimiter(FTempFolder) + 'Broken.bld';
  Lines := TStringList.Create;
  try
    Lines.Add('not a model');
    Lines.SaveToFile(Broken);
  finally
    Lines.Free;
  end;
  Message := '';
  try
    FData.OpenAtStart(Broken);
  except
    on E: Exception do
      Message := E.Message;
  end;
  Assert.IsNotEmpty(Message, 'raised');
  Assert.Contains(Message, Broken, 'the message names the file');
  Assert.AreEqual('', FData.Document.FileName, 'no model file, as before');
  Assert.IsTrue(FData.bdsClasses.Active, 'the data module goes on');
  Assert.AreEqual('Untitled - BoldDraft', FData.Title);
end;

procedure TTestBoldModelEditorData.TestOpenAtStartOpensAModel;
begin
  FData.OpenAtStart(RepositoryFile(cInvoicing));
  Assert.AreEqual('Invoicing.bld', ExtractFileName(FData.Document.FileName));
  Assert.AreEqual(FData.Document.UMLModel.Classes.Count, FData.bdsClasses.RecordCount, 'a row per class');
end;

procedure TTestBoldModelEditorData.TestAddClassSelectsTheNewClass;
var
  Count: Integer;
  NewClass: TUMLClass;
begin
  OpenInvoicing;
  Count := FData.bdsClasses.RecordCount;
  NewClass := FData.AddClass;
  Assert.AreEqual('NewClass', NewClass.Name, 'the name of a new class');
  Assert.AreEqual(Count + 1, FData.bdsClasses.RecordCount, 'a row more');
  Assert.AreSame(NewClass, FData.CurrentClass, 'the new class is selected');
  Assert.AreEqual('NewClass', FData.bdsClasses.FieldByName('Name').AsString, 'the selected row');
  Assert.AreEqual('InvoicingRoot', FData.bdsClasses.FieldByName('Superclass').AsString,
    'in a boldified model a new class has the root class as its superclass');
  Assert.IsTrue(NewClass.persistent, 'a new class is persistent');
  Assert.AreEqual(0, FData.bdsAttributes.RecordCount, 'a new class has no attributes');
  Assert.IsTrue(FData.Modified, 'a new class is a change');
end;

procedure TTestBoldModelEditorData.TestDeleteClassRemovesItsRow;
var
  Count: Integer;
begin
  OpenInvoicing;
  Count := FData.bdsClasses.RecordCount;
  FData.AddClass;
  FData.DeleteClass;
  Assert.AreEqual(Count, FData.bdsClasses.RecordCount, 'the row is gone');
  Assert.IsNull(ClassNamed(FData.Document.UMLModel, 'NewClass'), 'the class is gone');
end;

procedure TTestBoldModelEditorData.TestTheRootClassIsNotDeleted;
begin
  OpenInvoicing;
  SelectClassNamed('InvoicingRoot');
  Assert.WillRaise(DeleteTheSelectedClass, EBoldModelEditor, 'deleting the root class');
  Assert.IsNotNull(ClassNamed(FData.Document.UMLModel, 'InvoicingRoot'), 'the root class is still there');
end;

procedure TTestBoldModelEditorData.TestAddAttributeToTheSelectedClass;
var
  Attribute: TUMLAttribute;
begin
  OpenInvoicing;
  SelectClassNamed('Payment');
  Attribute := FData.AddAttribute;
  Assert.AreSame(FData.CurrentClass, Attribute.owner, 'the attribute belongs to the selected class');
  Assert.AreEqual('NewAttribute', Attribute.Name, 'the name of a new attribute');
  Assert.AreEqual('String', Attribute.typeName, 'the type of a new attribute');
  Assert.AreEqual(4, FData.bdsAttributes.RecordCount, 'a row more');
  Assert.AreSame(Attribute, FData.CurrentAttribute, 'the new attribute is selected');
  Assert.AreEqual('NewAttribute', FData.bdsAttributes.FieldByName('Name').AsString, 'the selected row');
end;

procedure TTestBoldModelEditorData.TestDeleteAttributeRemovesItsRow;
begin
  OpenInvoicing;
  SelectClassNamed('Payment');
  FData.bdsAttributes.First;
  while not FData.bdsAttributes.Eof and (FData.bdsAttributes.FieldByName('Name').AsString <> 'Reference') do
    FData.bdsAttributes.Next;
  Assert.AreEqual('Reference', FData.CurrentAttribute.Name, 'the selected attribute');
  FData.DeleteAttribute;
  Assert.AreEqual(SortedText('PaymentDate,Amount'), SortedNames(FData.bdsAttributes), 'the attributes left');
end;

procedure TTestBoldModelEditorData.TestAChangeInTheDialogValuesIsSaved;
var
  Saved: string;
  ClassValues: TModelEditorClassValues;
  AttributeValues: TModelEditorAttributeValues;
begin
  Saved := IncludeTrailingPathDelimiter(FTempFolder) + 'Changed.bld';
  OpenInvoicing;
  SelectClassNamed('Customer');
  // As a client's class dialog gives a class its values back
  ClassValues := FData.ClassValues(FData.CurrentClass);
  ClassValues.Name := 'Client';
  FData.ApplyClassValues(FData.CurrentClass, ClassValues);
  Assert.IsTrue(FData.Modified, 'a change');
  FData.bdsAttributes.First;
  AttributeValues := FData.AttributeValues(FData.CurrentAttribute);
  AttributeValues.TypeName := 'Integer';
  FData.ApplyAttributeValues(FData.CurrentAttribute, AttributeValues);
  FData.SaveAs(Saved);
  Assert.IsFalse(FData.Modified, 'saved');
  Assert.AreEqual(Saved, FData.Document.FileName, 'the file name after SaveAs');

  FData.Open(Saved);
  Assert.IsNotNull(ClassNamed(FData.Document.UMLModel, 'Client'), 'read back, the class is called Client');
  Assert.IsNull(ClassNamed(FData.Document.UMLModel, 'Customer'), 'read back, there is no Customer');
  SelectClassNamed('Client');
  FData.bdsAttributes.First;
  Assert.AreEqual('Integer', FData.bdsAttributes.FieldByName('Type').AsString,
    'read back, the first attribute of Client has the new type');
end;

procedure TTestBoldModelEditorData.TestTheClassesAndAttributesAreReadOnly;
var
  i: Integer;
begin
  OpenInvoicing;
  for i := 0 to FData.bdsClasses.FieldCount - 1 do
    Assert.IsTrue(FData.bdsClasses.Fields[i].ReadOnly, 'the class column ' + FData.bdsClasses.Fields[i].FieldName);
  for i := 0 to FData.bdsAttributes.FieldCount - 1 do
    Assert.IsTrue(FData.bdsAttributes.Fields[i].ReadOnly, 'the attribute column ' + FData.bdsAttributes.Fields[i].FieldName);
end;

procedure TTestBoldModelEditorData.TestClassValues;
var
  Values: TModelEditorClassValues;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Values := FData.ClassValues(FData.CurrentClass);
  Assert.AreEqual('Customer', Values.Name, 'the name');
  Assert.AreEqual(FData.bdsClasses.FieldByName('Superclass').AsString, Values.Superclass, 'the superclass');
  Assert.AreEqual(FData.CurrentClass.persistent, Values.Persistent, 'persistent');
  Assert.AreEqual(FData.CurrentClass.isAbstract, Values.Abstract, 'abstract');
  Values.Name := 'Client';
  Values.Abstract := not Values.Abstract;
  Values.Persistent := not Values.Persistent;
  FData.ApplyClassValues(FData.CurrentClass, Values);
  Assert.AreEqual('Client', FData.CurrentClass.name, 'the new name');
  Assert.AreEqual(Values.Abstract, FData.CurrentClass.isAbstract, 'abstract changed');
  Assert.AreEqual(Values.Persistent, FData.CurrentClass.persistent, 'persistent changed');
  Assert.AreEqual('InvoicingRoot', FData.CurrentClass.superclass.name, 'the same superclass');
end;

procedure TTestBoldModelEditorData.TestNewClassValuesHaveANameNoClassHas;
var
  Values: TModelEditorClassValues;
begin
  OpenInvoicing;
  Values := FData.NewClassValues;
  Assert.AreEqual('NewClass', Values.Name, 'the name of a new class');
  Assert.AreEqual('InvoicingRoot', Values.Superclass, 'the root class of the boldified model');
  Assert.IsTrue(Values.Persistent, 'persistent');
  Assert.IsFalse(Values.Abstract, 'not abstract');
  FData.AddClass(Values);
  Assert.AreEqual('NewClass_1', FData.NewClassValues.Name, 'a name no class has');
end;

procedure TTestBoldModelEditorData.TestAddClassWithTheValuesOfADialog;
var
  Values: TModelEditorClassValues;
  Count: Integer;
begin
  OpenInvoicing;
  Count := FData.bdsClasses.RecordCount;
  Values := FData.NewClassValues;
  Values.Name := 'Reminder';
  Values.Abstract := True;
  FData.AddClass(Values);
  Assert.AreEqual(Count + 1, FData.bdsClasses.RecordCount, 'a row more');
  Assert.AreEqual('Reminder', FData.CurrentClass.name, 'the new class is selected');
  Assert.IsTrue(FData.CurrentClass.isAbstract, 'abstract, as the dialog said');
  Assert.AreEqual('InvoicingRoot', FData.CurrentClass.superclass.name, 'under the root class');
  Assert.IsTrue(FData.Modified, 'a change');
end;

procedure TTestBoldModelEditorData.TestAClassNeedsAName;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Assert.WillRaise(ApplyAnEmptyClassName, EBoldModelEditor, 'an empty name is refused');
  Assert.AreEqual('Customer', FData.CurrentClass.name, 'the name stays');
end;

{ Customer gets a subclass Sub, and Sub a subclass SubSub }
procedure AddSubclassesOfCustomer(AData: TdmModelEditor);
var
  Values: TModelEditorClassValues;
begin
  Values := AData.NewClassValues;
  Values.Name := 'Sub';
  Values.Superclass := 'Customer';
  AData.AddClass(Values);
  Values := AData.NewClassValues;
  Values.Name := 'SubSub';
  Values.Superclass := 'Sub';
  AData.AddClass(Values);
end;

procedure TTestBoldModelEditorData.TestSuperclassNamesLeaveOutTheClassAndItsSubclasses;
var
  Names: TStringList;
begin
  Names := TStringList.Create;
  try
    OpenInvoicing;
    AddSubclassesOfCustomer(FData);
    FData.GetSuperclassNames(ClassNamed(FData.Document.UMLModel, 'Customer'), Names);
    Assert.IsTrue(Names.IndexOf('Customer') < 0, 'not the class itself: ' + Names.CommaText);
    Assert.IsTrue(Names.IndexOf('Sub') < 0, 'nor its subclass: ' + Names.CommaText);
    Assert.IsTrue(Names.IndexOf('SubSub') < 0, 'nor the subclass of that: ' + Names.CommaText);
    Assert.IsTrue(Names.IndexOf('Invoice') >= 0, 'another class: ' + Names.CommaText);
    Assert.IsTrue(Names.IndexOf('InvoicingRoot') >= 0, 'the root class: ' + Names.CommaText);
    Assert.IsTrue(Names.IndexOf('') < 0, 'no "none" in a boldified model');
    FData.GetSuperclassNames(nil, Names);
    Assert.AreEqual(FData.Document.UMLModel.Classes.Count, Names.Count, 'every class for a new class');
  finally
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorData.TestTheRootClassHasNoSuperclassToChoose;
var
  Names: TStringList;
begin
  Names := TStringList.Create;
  try
    OpenInvoicing;
    FData.GetSuperclassNames(ClassNamed(FData.Document.UMLModel, 'InvoicingRoot'), Names);
    Assert.AreEqual(0, Names.Count, 'none: ' + Names.CommaText);
  finally
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorData.TestAddClassUnderTheChosenSuperclass;
begin
  OpenInvoicing;
  AddSubclassesOfCustomer(FData);
  Assert.AreEqual('SubSub', FData.CurrentClass.name, 'the last class added is selected');
  Assert.AreEqual('Sub', FData.CurrentClass.superclass.name, 'under the superclass chosen');
  Assert.AreEqual('Customer', ClassNamed(FData.Document.UMLModel, 'Sub').superclass.name, 'Sub under Customer');
end;

procedure TTestBoldModelEditorData.TestApplyClassValuesMovesTheClass;
var
  Values: TModelEditorClassValues;
begin
  OpenInvoicing;
  SelectClassNamed('Payment');
  Values := FData.ClassValues(FData.CurrentClass);
  Values.Superclass := 'Customer';
  FData.ApplyClassValues(FData.CurrentClass, Values);
  Assert.AreEqual('Customer', FData.CurrentClass.superclass.name, 'Payment is under Customer now');
  Assert.IsTrue(ClassNamed(FData.Document.UMLModel, 'Customer').subclasses.IndexOf(FData.CurrentClass) >= 0,
    'a subclass of Customer');
  Assert.IsTrue(FData.Modified, 'a change');
end;

procedure TTestBoldModelEditorData.TestASuperclassThatMakesACycleIsRefused;
begin
  OpenInvoicing;
  AddSubclassesOfCustomer(FData);
  Assert.WillRaise(MakeCustomerASubclassOfSub, EBoldModelEditor, 'a subclass is refused as the superclass');
  Assert.AreEqual('InvoicingRoot', ClassNamed(FData.Document.UMLModel, 'Customer').superclass.name,
    'the superclass stays');
end;

procedure TTestBoldModelEditorData.TestAClassOfABoldifiedModelNeedsASuperclass;
begin
  OpenInvoicing;
  Assert.WillRaise(TakeCustomersSuperclass, EBoldModelEditor, 'no superclass is refused');
  Assert.AreEqual('InvoicingRoot', ClassNamed(FData.Document.UMLModel, 'Customer').superclass.name,
    'the superclass stays');
end;

procedure TTestBoldModelEditorData.TestANewModelAllowsNoSuperclass;
var
  Names: TStringList;
  Values: TModelEditorClassValues;
begin
  Names := TStringList.Create;
  try
    FData.NewModel;
    Values := FData.NewClassValues;
    Assert.AreEqual('', Values.Superclass, 'a new class of a new model has none');
    FData.GetSuperclassNames(nil, Names);
    Assert.IsTrue(Names.IndexOf('') >= 0, '"none" is offered: ' + Names.CommaText);
    Assert.IsTrue(Names.Count > 1, 'and the classes: ' + Names.CommaText);
    FData.AddClass(Values);
    Assert.IsNull(FData.CurrentClass.superclass, 'added without a superclass');
    Values := FData.ClassValues(FData.CurrentClass);
    Values.Superclass := Names[1];
    FData.ApplyClassValues(FData.CurrentClass, Values);
    Assert.AreEqual(Names[1], FData.CurrentClass.superclass.name, 'given one');
    Values.Superclass := '';
    FData.ApplyClassValues(FData.CurrentClass, Values);
    Assert.IsNull(FData.CurrentClass.superclass, 'and none again');
  finally
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorData.TestAttributeValues;
var
  Values: TModelEditorAttributeValues;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  FData.bdsAttributes.First;
  Values := FData.AttributeValues(FData.CurrentAttribute);
  Assert.AreEqual(FData.bdsAttributes.FieldByName('Name').AsString, Values.Name, 'the name');
  Assert.AreEqual(FData.bdsAttributes.FieldByName('Type').AsString, Values.TypeName, 'the type');
  Values.Name := 'Renamed';
  Values.TypeName := 'Integer';
  Values.Derived := not Values.Derived;
  Values.Persistent := not Values.Persistent;
  FData.ApplyAttributeValues(FData.CurrentAttribute, Values);
  Assert.AreEqual('Renamed', FData.CurrentAttribute.name, 'the new name');
  Assert.AreEqual('Integer', FData.CurrentAttribute.typeName, 'the new type');
  Assert.AreEqual(Values.Derived, FData.CurrentAttribute.derived, 'derived changed');
  Assert.AreEqual(Values.Persistent, FData.CurrentAttribute.persistent, 'persistent changed');
end;

procedure TTestBoldModelEditorData.TestNewAttributeValues;
var
  Values: TModelEditorAttributeValues;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Values := FData.NewAttributeValues;
  Assert.AreEqual('NewAttribute', Values.Name, 'the name of a new attribute');
  Assert.AreEqual('String', Values.TypeName, 'the type');
  Assert.AreEqual(FData.CurrentClass.persistent, Values.Persistent, 'persistent as the class is');
  Assert.IsFalse(Values.Derived, 'not derived');
  FData.AddAttribute(Values);
  Assert.AreEqual('NewAttribute_1', FData.NewAttributeValues.Name, 'a name no attribute of the class has');
end;

procedure TTestBoldModelEditorData.TestAddAttributeWithTheValuesOfADialog;
var
  Values: TModelEditorAttributeValues;
  Count: Integer;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Count := FData.bdsAttributes.RecordCount;
  Values := FData.NewAttributeValues;
  Values.Name := 'Phone';
  Values.TypeName := 'Integer';
  FData.AddAttribute(Values);
  Assert.AreEqual(Count + 1, FData.bdsAttributes.RecordCount, 'a row more');
  Assert.AreEqual('Phone', FData.CurrentAttribute.name, 'the new attribute is selected');
  Assert.AreEqual('Integer', FData.CurrentAttribute.typeName, 'of the type the dialog said');
  Assert.AreEqual('Customer', TUMLClass(FData.CurrentAttribute.owner).name, 'of the selected class');
end;

procedure TTestBoldModelEditorData.TestAnAttributeNeedsAName;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  FData.bdsAttributes.First;
  Assert.WillRaise(ApplyAnEmptyAttributeName, EBoldModelEditor, 'an empty name is refused');
  Assert.AreNotEqual('', FData.CurrentAttribute.name, 'the name stays');
end;

procedure TTestBoldModelEditorData.TestTypeNamesForTheAttributeDialog;
var
  Names: TStringList;
  i: Integer;
begin
  Names := TStringList.Create;
  try
    OpenInvoicing;
    FData.GetTypeNames(Names);
    Assert.IsTrue(Names.IndexOf('String') >= 0, 'String: ' + Names.CommaText);
    Assert.IsTrue(Names.IndexOf('Integer') >= 0, 'Integer: ' + Names.CommaText);
    Assert.IsTrue(Names.IndexOf('<Default>') < 0, 'not <Default>');
    Assert.IsTrue(Names.IndexOf('<Moment>') < 0, 'nor the other abstract ones');
    Assert.IsTrue(Names.IndexOf('Coordinate') < 0, 'Bold''s type names have no Coordinate');
    for i := 1 to Names.Count - 1 do
      Assert.IsTrue(AnsiCompareText(Names[i - 1], Names[i]) < 0, 'sorted: ' + Names[i - 1] + ', ' + Names[i]);
    FData.LoadTypeNames(RepositoryFile(cTypeNamesForm));
    FData.GetTypeNames(Names);
    Assert.IsTrue(Names.IndexOf('Coordinate') >= 0, 'the form''s type names have Coordinate: ' + Names.CommaText);
  finally
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorData.TestGenerateIsNoChange;
begin
  OpenInvoicing;
  FData.GenerateCode(FTempFolder);
  Assert.IsTrue(FileExists(IncludeTrailingPathDelimiter(FTempFolder) + 'InvoicingClasses.pas'),
    'the unit is generated');
  Assert.IsFalse(FData.Modified, 'generating is no change');
end;

procedure TTestBoldModelEditorData.TestGenerateAfterSavingAChangeIsNoChange;
begin
  // A new model is not boldified (Invoicing.bld is): Bold boldifies it for
  // the generator and undoes that after
  FData.NewModel;
  FData.AddClass;
  FData.SaveAs(IncludeTrailingPathDelimiter(FTempFolder) + 'New.bld');
  Assert.IsFalse(FData.Modified, 'saved');
  FData.GenerateCode(FTempFolder);
  Assert.IsFalse(FData.Modified, 'generating is no change');
end;

procedure TTestBoldModelEditorData.TestAnAddedClassIsGenerated;
var
  NewClass: TUMLClass;
begin
  OpenInvoicing;
  NewClass := FData.AddClass;
  NewClass.Name := 'Reminder';
  FData.AddAttribute.Name := 'SentOn';
  FData.GenerateCode(FTempFolder);
  Assert.Contains(TextOf(IncludeTrailingPathDelimiter(FTempFolder) + 'InvoicingClasses_Interface.inc'),
    'TReminder = class', 'the new class in the generated code');
  Assert.Contains(TextOf(IncludeTrailingPathDelimiter(FTempFolder) + 'InvoicingClasses_Interface.inc'),
    'property SentOn', 'the new attribute in the generated code');
  Assert.IsTrue(FData.Modified, 'still changed after generating');
end;

procedure TTestBoldModelEditorData.TestOpenAnotherModel;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  FData.Open(RepositoryFile(cDemoModel));
  Assert.Contains(SortedNames(FData.bdsClasses), 'Project', 'the classes of the second model');
  Assert.IsNull(ClassNamed(FData.Document.UMLModel, 'Customer'), 'nothing of the first model');
  SelectClassNamed('Task');
  Assert.AreEqual(SortedText('Title,DueDate,Priority,IsCompleted'), SortedNames(FData.bdsAttributes),
    'the attributes of Task');
  Assert.IsFalse(FData.Modified, 'just opened');
end;

procedure TTestBoldModelEditorData.TestNewModelHasTheRootClassAndCanBeSaved;
var
  Saved: string;
begin
  Saved := IncludeTrailingPathDelimiter(FTempFolder) + 'New.bld';
  OpenInvoicing;
  FData.NewModel;
  // Bold's empty model, as the Delphi IDE makes it: New_Model with its root
  // class New_ModelRoot
  Assert.AreEqual(1, FData.bdsClasses.RecordCount, 'a new model has its root class only');
  Assert.AreEqual(FData.Document.UMLModel.Name + 'Root', SortedNames(FData.bdsClasses), 'the root class');
  Assert.AreEqual('', FData.Document.FileName, 'a new model has no file');
  FData.AddClass.Name := 'First';
  FData.AddAttribute.Name := 'Title';
  FData.SaveAs(Saved);
  FData.Open(Saved);
  SelectClassNamed('First');
  Assert.AreEqual('Title', SortedNames(FData.bdsAttributes), 'read back, the attribute of the class');
end;

procedure TTestBoldModelEditorData.TestTitleShowsTheFileAndAChange;
begin
  Assert.AreEqual('Untitled - ' + cModelEditorTitle, FData.Title, 'before a model is opened');
  OpenInvoicing;
  Assert.AreEqual('Invoicing.bld - ' + cModelEditorTitle, FData.Title, 'opened');
  FData.AddClass;
  Assert.AreEqual('Invoicing.bld* - ' + cModelEditorTitle, FData.Title, 'changed');
end;

procedure TTestBoldModelEditorData.TestCloseModelWithoutChangesAsksNothing;
begin
  OpenInvoicing;
  Assert.IsTrue(FData.CloseModel, 'a model without changes may be dropped');
  Assert.AreEqual(0, FAsked, 'nothing to ask');
end;

procedure TTestBoldModelEditorData.TestCloseModelCancelKeepsTheChanges;
begin
  OpenInvoicing;
  FData.AddClass;
  FAnswer := saCancel;
  Assert.IsFalse(FData.CloseModel, 'cancelled');
  Assert.AreEqual(1, FAsked, 'asked once');
  Assert.IsTrue(FData.Modified, 'the change is still there');
end;

procedure TTestBoldModelEditorData.TestCloseModelSavesTheChanges;
var
  FileName: string;
begin
  OpenACopyOfInvoicing;
  FileName := FData.Document.FileName;
  FData.AddClass;
  FAnswer := saSave;
  Assert.IsTrue(FData.CloseModel, 'saved, so the model may be dropped');
  Assert.IsFalse(FData.Modified, 'saved');
  Assert.Contains(TextOf(FileName), '"NewClass"', 'the file has the new class');
end;

procedure TTestBoldModelEditorData.TestCloseModelDiscards;
begin
  OpenACopyOfInvoicing;
  FData.AddClass;
  FAnswer := saDiscard;
  Assert.IsTrue(FData.CloseModel, 'discarded, so the model may be dropped');
  Assert.IsFalse(Pos('"NewClass"', TextOf(FData.Document.FileName)) > 0, 'the file is as it was');
end;

procedure TTestBoldModelEditorData.TestSaveModelOfANewModelAsksForAFile;
begin
  FData.NewModel;
  FData.AddClass;
  FChosenFile := '';
  Assert.IsFalse(FData.SaveModel, 'the save dialog was cancelled');
  Assert.IsTrue(FData.Modified, 'not saved');
  FChosenFile := IncludeTrailingPathDelimiter(FTempFolder) + 'Chosen.bld';
  Assert.IsTrue(FData.SaveModel, 'saved to the chosen file');
  Assert.AreEqual(FChosenFile, FData.Document.FileName, 'the file name after the save');
  Assert.IsTrue(FileExists(FChosenFile), 'the file is written');
  Assert.IsFalse(FData.Modified, 'saved');
end;

procedure TTestBoldModelEditorData.TestWhatCanBeDone;
begin
  OpenInvoicing;
  SelectClassNamed('InvoicingRoot');
  Assert.IsFalse(FData.CanDeleteClass, 'the root class of a boldified model');
  Assert.IsTrue(FData.CanAddAttribute, 'an attribute of the root class');
  Assert.IsFalse(FData.CanDeleteAttribute, 'the root class has no attributes');
  Assert.IsTrue(FData.CanAddAssociation, 'an association of the root class');
  Assert.IsFalse(FData.CanEditRole, 'the root class has no roles');
  Assert.IsFalse(FData.CanDeleteAssociation, 'no role is selected');
  SelectClassNamed('Payment');
  Assert.IsTrue(FData.CanDeleteClass, 'another class');
  Assert.IsTrue(FData.CanDeleteAttribute, 'the selected attribute of Payment');
  Assert.IsTrue(FData.CanEditRole, 'the selected role of Payment');
  Assert.IsTrue(FData.CanDeleteAssociation, 'the association of that role');
end;

procedure TTestBoldModelEditorData.TestTypeNamesOfAForm;
begin
  OpenInvoicing;
  Assert.AreEqual(sBoldTypeNames, FData.TypeNamesName, 'Bold''s type names at first');
  FData.LoadTypeNames(RepositoryFile(cTypeNamesForm));
  Assert.AreEqual(RepositoryFile(cTypeNamesForm), FData.Document.TypeNamesFile, 'the form of the document''s type names');
  Assert.AreEqual('MainForm.dfm', FData.TypeNamesName, 'the form''s name');
  Assert.IsFalse(FData.Modified, 'type names are no change of the model');
end;

{ Moves bdsViolations to the first finding whose description has AText }
function SelectViolationWith(AData: TdmModelEditor; const AText: string): Boolean;
begin
  Result := False;
  AData.bdsViolations.First;
  while not AData.bdsViolations.Eof do
  begin
    if Pos(AText, AData.bdsViolations.FieldByName('Description').AsString) > 0 then
      Exit(True);
    AData.bdsViolations.Next;
  end;
end;

{ The rows of bdsViolations, one per line, for a failure message }
function FindingsText(AData: TdmModelEditor): string;
begin
  Result := '';
  AData.bdsViolations.First;
  while not AData.bdsViolations.Eof do
  begin
    Result := Result + AData.bdsViolations.FieldByName('Severity').AsString + ': ' +
      AData.bdsViolations.FieldByName('Description').AsString + ' (' +
      AData.bdsViolations.FieldByName('Element').AsString + ')' + sLineBreak;
    AData.bdsViolations.Next;
  end;
end;

procedure TTestBoldModelEditorData.TestValidateShowsTheFindings;
var
  Violations: TViolationList;
begin
  OpenInvoicing;
  ClassNamed(FData.Document.UMLModel, 'Address').name := 'Customer';
  Assert.AreEqual(Ord(sError), Ord(FData.Validate), 'an error');
  Violations := FData.Document.UMLModel.Validator.Violation;
  Assert.IsTrue(Violations.Count > 0, 'findings');
  Assert.AreEqual(Violations.Count, FData.bdsViolations.RecordCount, 'a row per finding: ' + FindingsText(FData));
  FData.bdsViolations.First;
  Assert.AreEqual('Error', FData.bdsViolations.FieldByName('Severity').AsString, 'an error first: ' + FindingsText(FData));
  Assert.IsTrue(SelectViolationWith(FData, 'Duplicate class name'), 'the duplicate class name: ' + FindingsText(FData));
  Assert.AreEqual('Customer', FData.bdsViolations.FieldByName('Element').AsString, 'the element it is about');
  Assert.IsTrue(Pos('Consistency check: ', FData.ValidationSummary) = 1, FData.ValidationSummary);
  Assert.IsTrue(Pos(' errors', FData.ValidationSummary) > 0, 'the summary counts the errors: ' + FData.ValidationSummary);
end;

procedure TTestBoldModelEditorData.TestValidationSummaryIsEmptyUntilAModelIsChecked;
begin
  OpenInvoicing;
  Assert.AreEqual('', FData.ValidationSummary, 'not checked yet');
  FData.Validate;
  Assert.AreNotEqual('', FData.ValidationSummary, 'checked');
  FData.NewModel;
  Assert.AreEqual('', FData.ValidationSummary, 'a new model is not checked yet');
  FData.Validate;
  Assert.AreEqual('Consistency check: no findings', FData.ValidationSummary, 'nothing wrong with a new model');
end;

procedure TTestBoldModelEditorData.TestSelectViolationElementSelectsTheClass;
begin
  OpenInvoicing;
  ClassNamed(FData.Document.UMLModel, 'Address').name := 'Customer';
  FData.Validate;
  SelectClassNamed('Invoice');
  Assert.IsTrue(SelectViolationWith(FData, 'Duplicate class name'), 'the duplicate class name: ' + FindingsText(FData));
  Assert.IsTrue(FData.SelectViolationElement, 'the class is selected');
  Assert.AreEqual(Ord(ekClass), Ord(FData.ViolationElementKind), 'a finding about a class');
  Assert.AreEqual('Customer', FData.CurrentClass.name, 'a class named Customer');
  Assert.AreSame(FData.CurrentViolation.ModelElement, FData.CurrentClass, 'the class the finding is about');
end;

procedure TTestBoldModelEditorData.TestSelectViolationElementSelectsTheAttribute;
var
  Attribute: TUMLAttribute;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  FData.bdsAttributes.Last;
  Attribute := FData.CurrentAttribute;
  Assert.IsNotNull(Attribute, 'an attribute of Customer');
  Attribute.name := 'begin';
  SelectClassNamed('Invoice');
  Assert.AreEqual(Ord(sError), Ord(FData.Validate), 'an error');
  Assert.IsTrue(SelectViolationWith(FData, 'is a reserved word'), 'the reserved word: ' + FindingsText(FData));
  Assert.IsTrue(FData.SelectViolationElement, 'the attribute is selected');
  Assert.AreEqual(Ord(ekAttribute), Ord(FData.ViolationElementKind), 'a finding about an attribute');
  Assert.AreEqual('Customer', FData.CurrentClass.name, 'in its class');
  Assert.AreSame(Attribute, FData.CurrentAttribute, 'the attribute the finding is about');
end;

procedure TTestBoldModelEditorData.TestOpenDropsTheFindings;
begin
  OpenInvoicing;
  ClassNamed(FData.Document.UMLModel, 'Address').name := 'Customer';
  FData.Validate;
  Assert.IsTrue(FData.bdsViolations.RecordCount > 0, 'findings');
  OpenInvoicing;
  Assert.AreEqual(0, FData.bdsViolations.RecordCount, 'none for the model opened after');
  Assert.IsNull(FData.CurrentViolation, 'none selected');
  Assert.IsFalse(FData.SelectViolationElement, 'nothing to select');
end;

procedure TTestBoldModelEditorData.TestTheFindingsAreReadOnly;
var
  i: Integer;
begin
  OpenInvoicing;
  for i := 0 to FData.bdsViolations.FieldCount - 1 do
    Assert.IsTrue(FData.bdsViolations.Fields[i].ReadOnly, FData.bdsViolations.Fields[i].FieldName + ' is read-only');
end;

procedure TTestBoldModelEditorData.TestSelectingAClassShowsItsRoles;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  Assert.AreEqual('BillingAddress,Customer,Lines,Payments', SortedNames(FData.bdsRoles, 'Role'),
    'the roles Invoice navigates to');
  SelectRoleNamed('Lines');
  Assert.AreEqual('InvoiceLine', FData.bdsRoles.FieldByName('Class').AsString, 'the class of the role');
  Assert.AreEqual('*', FData.bdsRoles.FieldByName('Multiplicity').AsString, 'its multiplicity');
  Assert.IsTrue(FData.bdsRoles.FieldByName('Navigable').AsBoolean, 'navigable');
  Assert.AreEqual('none', FData.bdsRoles.FieldByName('Aggregation').AsString, 'no aggregation');
  Assert.AreEqual('InvoiceLines', FData.bdsRoles.FieldByName('Association').AsString, 'its association');
  Assert.IsFalse(FData.bdsRoles.FieldByName('Derived').AsBoolean, 'not derived');
  SelectClassNamed('InvoiceLine');
  Assert.AreEqual('Invoice,Product', SortedNames(FData.bdsRoles, 'Role'), 'the roles InvoiceLine navigates to');
end;

procedure TTestBoldModelEditorData.TestTheRolesAreReadOnly;
var
  i: Integer;
begin
  OpenInvoicing;
  for i := 0 to FData.bdsRoles.FieldCount - 1 do
    Assert.IsTrue(FData.bdsRoles.Fields[i].ReadOnly, 'the role column ' + FData.bdsRoles.Fields[i].FieldName);
end;

procedure TTestBoldModelEditorData.TestAssociationValues;
var
  Values: TModelEditorAssociationValues;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SelectRoleNamed('Lines');
  Values := FData.AssociationValues(FData.CurrentRole);
  Assert.AreEqual('InvoiceLines', Values.Name, 'the association');
  Assert.AreEqual('InvoiceLine', Values.OtherClass, 'the other class');
  Assert.AreEqual('Lines', Values.Other.RoleName, 'the role Invoice navigates');
  Assert.AreEqual('*', Values.Other.Multiplicity, 'its multiplicity');
  Assert.IsTrue(Values.Other.Navigable, 'navigable');
  Assert.AreEqual(Ord(akNone), Ord(Values.Other.Aggregation), 'no aggregation');
  Assert.AreEqual('Invoice', Values.Own.RoleName, 'the role at Invoice''s own end');
  Assert.AreEqual('1', Values.Own.Multiplicity, 'its multiplicity');
end;

procedure TTestBoldModelEditorData.TestNewAssociationValues;
var
  Values: TModelEditorAssociationValues;
  Names: TStringList;
  i: Integer;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Values := FData.NewAssociationValues;
  Assert.IsTrue(Values.Name <> '', 'an association name');
  for i := 0 to FData.Document.UMLModel.associations.Count - 1 do
    Assert.IsFalse(SameText(Values.Name, FData.Document.UMLModel.associations[i].name),
      'a name no association has: ' + Values.Name);
  Names := TStringList.Create;
  try
    FData.GetClassNames(Names);
    Assert.IsTrue(Names.IndexOf(Values.OtherClass) >= 0, 'an other class of the model: ' + Values.OtherClass);
    Assert.IsTrue(Names.IndexOf('Customer') >= 0, 'the class list holds every class');
  finally
    Names.Free;
  end;
  Assert.IsTrue(Values.Other.RoleName <> '', 'a role name');
  Assert.IsTrue(Values.Own.RoleName <> '', 'a role name for the own end');
  Assert.IsTrue(Values.Other.Navigable and Values.Own.Navigable, 'navigable both ways');
  Assert.AreEqual(Ord(akNone), Ord(Values.Other.Aggregation), 'no aggregation');
  FData.AddAssociation(Values);
  Assert.IsTrue(FData.Validate <> sError, 'the new values make a valid association: ' + FindingsText(FData));
end;

procedure TTestBoldModelEditorData.TestAddAssociationWithTheValuesOfADialog;
var
  Values: TModelEditorAssociationValues;
  Count: Integer;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Count := FData.bdsRoles.RecordCount;
  Values := FData.NewAssociationValues;
  Values.Name := 'CustomerPayments';
  Values.OtherClass := 'Payment';
  Values.Other.RoleName := 'Payments';
  Values.Other.Multiplicity := '0..*';
  Values.Own.RoleName := 'Payer';
  Values.Own.Multiplicity := '0..1';
  FData.AddAssociation(Values);
  Assert.AreEqual(Count + 1, FData.bdsRoles.RecordCount, 'a role more');
  Assert.AreEqual('Customer', FData.CurrentClass.name, 'the class stays selected');
  Assert.AreEqual('Payments', FData.CurrentRole.name, 'the new role is selected');
  Assert.AreEqual('Payment', FData.CurrentRole.type_.name, 'of the other class');
  Assert.AreEqual('CustomerPayments', FData.CurrentRole.association.name, 'in the new association');
  SelectClassNamed('Payment');
  SelectRoleNamed('Payer');
  Assert.AreEqual('Customer', FData.bdsRoles.FieldByName('Class').AsString, 'the other end, from Payment');
  Assert.AreEqual('0..1', FData.bdsRoles.FieldByName('Multiplicity').AsString, 'its multiplicity');
end;

procedure TTestBoldModelEditorData.TestApplyAssociationValuesChangesBothEnds;
var
  Values: TModelEditorAssociationValues;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SelectRoleNamed('Lines');
  Values := FData.AssociationValues(FData.CurrentRole);
  Values.Name := 'InvoiceItems';
  Values.Other.RoleName := 'Items';
  Values.Other.Aggregation := akComposite;
  Values.Own.RoleName := 'Owner';
  FData.ApplyAssociationValues(FData.CurrentRole, Values);
  // The model, not the row: without a message loop the dataset shows a
  // changed row only later (BoldSharedClock); the clients' self-tests check rows
  Assert.AreEqual('Items', FData.CurrentRole.name, 'the role is still selected, with its new name');
  Assert.AreEqual(Ord(akComposite), Ord(FData.CurrentRole.aggregation), 'and the aggregation');
  Assert.AreEqual('InvoiceItems', FData.CurrentRole.association.name, 'and the association');
  Assert.AreEqual('Owner', FData.CurrentRole.otherEnd.name, 'and the own end');
  Values := FData.AssociationValues(FData.CurrentRole);
  Values.OtherClass := 'Payment';
  FData.ApplyAssociationValues(FData.CurrentRole, Values);
  Assert.AreEqual('Payment', FData.CurrentRole.type_.name, 'the role leads to the class the dialog chose');
  SelectClassNamed('Payment');
  SelectRoleNamed('Owner');
  Assert.AreEqual('Invoice', FData.bdsRoles.FieldByName('Class').AsString, 'the own end, from Payment');
  SelectClassNamed('InvoiceLine');
  Assert.AreEqual('Product', SortedNames(FData.bdsRoles, 'Role'), 'InvoiceLine no longer takes part');
end;

procedure TTestBoldModelEditorData.TestDeleteAssociationRemovesTheRoleFromBothClasses;
var
  i: Integer;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SelectRoleNamed('Payments');
  FData.DeleteAssociation;
  Assert.AreEqual('BillingAddress,Customer,Lines', SortedNames(FData.bdsRoles, 'Role'), 'Invoice has no Payments');
  for i := 0 to FData.Document.UMLModel.associations.Count - 1 do
    Assert.AreNotEqual('InvoicePayments', FData.Document.UMLModel.associations[i].name, 'the association is gone');
  SelectClassNamed('Payment');
  Assert.AreEqual(0, FData.bdsRoles.RecordCount, 'Payment has no roles left');
  Assert.IsTrue(FData.Modified, 'a change');
end;

procedure TTestBoldModelEditorData.TestAnAssociationNeedsRoleNamesAndAnOtherClass;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SelectRoleNamed('Lines');
  Assert.WillRaise(ApplyAnEmptyRoleName, EBoldModelEditor, 'the role needs a name');
  Assert.WillRaise(ApplyAnEmptyOwnRoleName, EBoldModelEditor, 'the own end needs a name');
  Assert.AreEqual('Lines', FData.CurrentRole.name, 'a refused value changes nothing');
  Assert.AreEqual('Invoice', FData.CurrentRole.otherEnd.name, 'nor the own end');
  Assert.WillRaise(AddAnAssociationToAnUnknownClass, EBoldModelEditor, 'the other class must exist');
end;

procedure TTestBoldModelEditorData.TestAnAddedAssociationIsSavedAndGenerated;
var
  Saved: string;
  Values: TModelEditorAssociationValues;
  Interfaces: string;
begin
  Saved := IncludeTrailingPathDelimiter(FTempFolder) + 'WithAssociation.bld';
  OpenInvoicing;
  SelectClassNamed('Customer');
  Values := FData.NewAssociationValues;
  Values.Name := 'CustomerPayments';
  Values.OtherClass := 'Payment';
  Values.Other.RoleName := 'Payments';
  Values.Own.RoleName := 'Payer';
  FData.AddAssociation(Values);
  FData.SaveAs(Saved);
  FData.Open(Saved);
  SelectClassNamed('Customer');
  SelectRoleNamed('Payments');
  Assert.AreEqual('Payment', FData.bdsRoles.FieldByName('Class').AsString, 'read back, the role leads to Payment');
  FData.GenerateCode(FTempFolder);
  Interfaces := TextOf(IncludeTrailingPathDelimiter(FTempFolder) + 'InvoicingClasses_Interface.inc');
  Assert.Contains(Interfaces, 'property Payments', 'the role of Customer in the generated code');
  Assert.Contains(Interfaces, 'property Payer', 'the role of Payment in the generated code');
end;

procedure TTestBoldModelEditorData.TestSelectViolationElementSelectsTheRole;
var
  Role: TUMLAssociationEnd;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SelectRoleNamed('Lines');
  Role := FData.CurrentRole;
  Role.name := 'begin';
  SelectClassNamed('Customer');
  Assert.AreEqual(Ord(sError), Ord(FData.Validate), 'an error');
  Assert.IsTrue(SelectViolationWith(FData, 'is a reserved word'), 'the reserved word: ' + FindingsText(FData));
  Assert.IsTrue(FData.SelectViolationElement, 'the role is selected');
  Assert.AreEqual(Ord(ekRole), Ord(FData.ViolationElementKind), 'a finding about a role');
  Assert.AreEqual('Invoice', FData.CurrentClass.name, 'in the class that navigates it');
  Assert.AreSame(Role, FData.CurrentRole, 'the role the finding is about');
end;

procedure TTestBoldModelEditorData.TestAttributeValuesHoldTheDerivation;
var
  Values: TModelEditorAttributeValues;
begin
  OpenInvoicing;
  SelectClassNamed('Address');
  Values := FData.AttributeValues(SelectAttributeNamed('AsText'));
  Assert.IsTrue(Values.Derived, 'AsText is derived');
  Assert.IsFalse(Values.Persistent, 'and not persistent');
  Assert.AreEqual(cAsTextDerivation, Values.DerivationOCL, 'its derivation');
  Values := FData.AttributeValues(SelectAttributeNamed('Street'));
  Assert.AreEqual('', Values.DerivationOCL, 'Street has none');
  Assert.AreEqual('', FData.NewAttributeValues.DerivationOCL, 'nor has a new attribute');
end;

procedure TTestBoldModelEditorData.TestApplyAttributeValuesSetsTheDerivation;
var
  Attribute: TUMLAttribute;
  Values: TModelEditorAttributeValues;
begin
  OpenInvoicing;
  SelectClassNamed('Address');
  Attribute := SelectAttributeNamed('AsText');
  Values := FData.AttributeValues(Attribute);
  Values.DerivationOCL := 'city + '', '' + country';
  FData.ApplyAttributeValues(Attribute, Values);
  Assert.AreEqual('city + '', '' + country', Attribute.GetBoldTV('DerivationOCL'), 'the tagged value Bold.DerivationOCL');
  Assert.IsTrue(FData.Modified, 'a change');
  Values := FData.NewAttributeValues;
  Values.Name := 'Place';
  Values.Persistent := False;
  Values.Derived := True;
  Values.DerivationOCL := 'city';
  Attribute := FData.AddAttribute(Values);
  Assert.IsTrue(Attribute.derived, 'a new derived attribute');
  Assert.AreEqual('city', Attribute.GetBoldTV('DerivationOCL'), 'with its derivation');
end;

procedure TTestBoldModelEditorData.TestUnchangedValuesLeaveTheModelAsItWas;
var
  Attribute: TUMLAttribute;
  Before: string;
begin
  // Street and the role Lines have no derivation: giving back their empty
  // one is no change
  OpenInvoicing;
  Before := FData.Document.AsText;
  SelectClassNamed('Address');
  Attribute := SelectAttributeNamed('Street');
  FData.ApplyAttributeValues(Attribute, FData.AttributeValues(Attribute));
  Assert.AreEqual(Before, FData.Document.AsText, 'the attribute''s values given back unchanged');
  Assert.IsFalse(FData.Modified, 'and no change');
  SelectClassNamed('Invoice');
  SelectRoleNamed('Lines');
  FData.ApplyAssociationValues(FData.CurrentRole, FData.AssociationValues(FData.CurrentRole));
  Assert.AreEqual(Before, FData.Document.AsText, 'the association''s values given back unchanged');
  Assert.IsFalse(FData.Modified, 'and still no change');
end;

procedure TTestBoldModelEditorData.TestOclContextIsTheClass;
var
  Context: TBoldElementTypeInfo;
  Check: TBoldOclCheckResult;
begin
  OpenInvoicing;
  Context := FData.OclContext('Address');
  Assert.IsNotNull(Context, 'the context of a derivation of Address');
  Assert.AreEqual('Address', Context.ModelName, 'is the class Address');
  Check := BoldCheckOclExpression(cAsTextDerivation, Context, nil);
  Assert.IsTrue(Check.Valid, 'the derivation of AsText checks in it: ' + Check.ErrorMessage);
  Assert.IsNotNull(Check.ResultType, 'a result type');
  Assert.AreEqual('String', Check.ResultType.ExpressionName, 'a string, as AsText is');
  Assert.IsFalse(BoldCheckOclExpression('noSuchMember', Context, nil).Valid, 'a member Address does not have');
  Assert.IsNull(FData.OclContext('NoSuchClass'), 'no context for a class the model does not have');
  Assert.IsFalse(FData.Modified, 'making the context is no change of the model');
end;

procedure TTestBoldModelEditorData.TestOclContextFollowsAChangeOfTheModel;
var
  Values: TModelEditorAttributeValues;
begin
  OpenInvoicing;
  Assert.IsFalse(BoldCheckOclExpression('region', FData.OclContext('Address'), nil).Valid,
    'Address has no region yet');
  SelectClassNamed('Address');
  Values := FData.NewAttributeValues;
  Values.Name := 'Region';
  FData.AddAttribute(Values);
  Assert.IsTrue(BoldCheckOclExpression('region', FData.OclContext('Address'), nil).Valid,
    'the context of the changed model has it');
end;

procedure TTestBoldModelEditorData.TestOclContextOfANewModel;
var
  Root: string;
begin
  FData.NewModel;
  Root := FData.Document.UMLModel.Name + 'Root';
  FData.AddClass.Name := 'First';
  FData.AddAttribute.Name := 'Title';
  // A new model is not boldified: it is made so for the context only
  Assert.IsTrue(BoldCheckOclExpression('title', FData.OclContext('First'), nil).Valid,
    'the context of a class of a new model');
  Assert.IsNotNull(FData.OclContext(Root), 'and of its root class');
end;

procedure TTestBoldModelEditorData.TestAssociationValuesHoldTheDerivation;
var
  Values: TModelEditorAssociationValues;
  Context: TBoldElementTypeInfo;
  Check: TBoldOclCheckResult;
begin
  FData.Open(RepositoryFile(cUMLMetaModel));
  SelectClassNamed('AssociationEnd');
  SelectRoleNamed('otherEnd');
  Values := FData.AssociationValues(FData.CurrentRole);
  Assert.IsTrue(Values.Derived, 'otherEnd is a role of a derived association');
  Assert.IsTrue(FData.bdsRoles.FieldByName('Derived').AsBoolean, 'and the grid says so');
  Assert.AreEqual('association.connection->excluding(self)->first', Values.Other.DerivationOCL,
    'its derivation');
  Assert.AreEqual('', Values.Own.DerivationOCL, 'the other end has none');
  // The role is navigated by AssociationEnd, so its derivation is evaluated there
  Context := FData.OclContext('AssociationEnd');
  Check := BoldCheckOclExpression(Values.Other.DerivationOCL, Context, nil);
  Assert.IsTrue(Check.Valid, 'the derivation checks in the class that navigates the role: ' + Check.ErrorMessage);
  Assert.AreSame(Context, Check.ResultType, 'and gives an AssociationEnd');
end;

procedure TTestBoldModelEditorData.TestADerivedAssociationIsNotPersistent;
var
  Values: TModelEditorAssociationValues;
  Role: TUMLAssociationEnd;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SelectRoleNamed('Lines');
  Role := FData.CurrentRole;
  Assert.IsTrue(Role.association.persistent, 'InvoiceLines is persistent');
  Values := FData.AssociationValues(Role);
  Values.Derived := True;
  Values.Other.DerivationOCL := 'InvoiceLine.allInstances';
  FData.ApplyAssociationValues(Role, Values);
  Assert.IsTrue(Role.association.derived, 'made derived');
  Assert.IsFalse(Role.association.persistent, 'so no longer persistent');
  Assert.AreEqual('InvoiceLine.allInstances', Role.GetBoldTV('DerivationOCL'), 'the derivation of the role');
  Values.Derived := False;
  FData.ApplyAssociationValues(Role, Values);
  Assert.IsFalse(Role.association.derived, 'no longer derived');
  Assert.IsTrue(Role.association.persistent, 'persistent again, as both classes are');
  SelectClassNamed('Customer');
  Values := FData.NewAssociationValues;
  Values.Derived := True;
  Role := FData.AddAssociation(Values);
  Assert.IsTrue(Role.association.derived, 'a new derived association');
  Assert.IsFalse(Role.association.persistent, 'is not persistent');
end;

procedure TTestBoldModelEditorData.TestADerivationIsSaved;
var
  Saved: string;
  Values: TModelEditorAttributeValues;
  AssociationValues: TModelEditorAssociationValues;
begin
  Saved := IncludeTrailingPathDelimiter(FTempFolder) + 'WithDerivations.bld';
  OpenInvoicing;
  SelectClassNamed('Address');
  Values := FData.NewAttributeValues;
  Values.Name := 'Place';
  Values.Persistent := False;
  Values.Derived := True;
  Values.DerivationOCL := 'city + '', '' + country';
  FData.AddAttribute(Values);
  SelectClassNamed('Customer');
  AssociationValues := FData.NewAssociationValues;
  AssociationValues.Name := 'CustomerInvoiceLines';
  AssociationValues.OtherClass := 'InvoiceLine';
  AssociationValues.Derived := True;
  AssociationValues.Other.RoleName := 'BoughtLines';
  AssociationValues.Other.DerivationOCL := 'invoices.lines';
  AssociationValues.Own.RoleName := 'Buyer';
  AssociationValues.Own.Navigable := False;
  FData.AddAssociation(AssociationValues);
  FData.SaveAs(Saved);
  FData.Open(Saved);
  SelectClassNamed('Address');
  Values := FData.AttributeValues(SelectAttributeNamed('Place'));
  Assert.IsTrue(Values.Derived, 'read back, the attribute is derived');
  Assert.AreEqual('city + '', '' + country', Values.DerivationOCL, 'with its derivation');
  SelectClassNamed('Customer');
  SelectRoleNamed('BoughtLines');
  AssociationValues := FData.AssociationValues(FData.CurrentRole);
  Assert.IsTrue(AssociationValues.Derived, 'read back, the association is derived');
  Assert.AreEqual('invoices.lines', AssociationValues.Other.DerivationOCL, 'with the derivation of its role');
end;

procedure TTestBoldModelEditorData.TestOnlyOtherLineBreaksAreNoEdit;
begin
  // The derivation of a .bld file may have CRLF; a memo on Linux gives LF
  Assert.AreEqual('a'#13#10'b', ModelEditorExpressionText('a'#10'b', 'a'#13#10'b'),
    'the same expression with other line breaks is the expression as it was');
  Assert.AreEqual('a'#10'c', ModelEditorExpressionText('a'#10'c', 'a'#13#10'b'), 'an edited one is the edit');
  Assert.AreEqual('', ModelEditorExpressionText('', 'a'), 'also when it is emptied');
end;

procedure TTestBoldModelEditorData.TestADerivedAttributeWithoutOclIsDerivedInCode;
var
  Values: TModelEditorAttributeValues;
  Interfaces: string;
begin
  OpenInvoicing;
  SelectClassNamed('Address');
  Values := FData.NewAttributeValues;
  Values.Name := 'Summary';
  Values.Persistent := False;
  Values.Derived := True;
  FData.AddAttribute(Values);
  Values := FData.NewAttributeValues;
  Values.Name := 'Place';
  Values.Persistent := False;
  Values.Derived := True;
  Values.DerivationOCL := 'city';
  FData.AddAttribute(Values);
  FData.GenerateCode(FTempFolder);
  Interfaces := TextOf(IncludeTrailingPathDelimiter(FTempFolder) + 'InvoicingClasses_Interface.inc');
  Assert.Contains(Interfaces, '_Summary_DeriveAndSubscribe', 'the method that derives Summary in code');
  Assert.IsFalse(Pos('_Place_DeriveAndSubscribe', Interfaces) > 0, 'none for Place, which has a derivation');
  Assert.Contains(ModelEditorDerivedInCodeNote('Summary'), '_Summary_DeriveAndSubscribe',
    'the dialogs'' note names the method');
end;

{ Moves ADataSet to the row whose Name is AName; False when there is none }
function MoveToName(ADataSet: TDataSet; const AName: string): Boolean;
begin
  ADataSet.First;
  while not ADataSet.Eof do
  begin
    if ADataSet.FieldByName('Name').AsString = AName then
      Exit(True);
    ADataSet.Next;
  end;
  Result := False;
end;

procedure TTestBoldModelEditorData.TestSelectingAClassShowsItsMethods;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  Assert.AreEqual('AddLine,AddPayment,CompleteCreate,MayDelete,Post', SortedNames(FData.bdsOperations),
    'the methods of Invoice');
  Assert.IsTrue(MoveToName(FData.bdsOperations, 'AddLine'), 'AddLine');
  Assert.AreEqual('AProduct: TProduct; AQuantity: Double', FData.bdsOperations.FieldByName('Parameters').AsString,
    'its parameters, as Delphi writes them');
  Assert.AreEqual('TInvoiceLine', FData.bdsOperations.FieldByName('ReturnType').AsString, 'its return type');
  Assert.IsFalse(FData.bdsOperations.FieldByName('ClassMethod').AsBoolean, 'not a class method');
  Assert.AreEqual('AddLine', FData.CurrentOperation.name, 'the row is the operation');
  Assert.IsTrue(MoveToName(FData.bdsOperations, 'CompleteCreate'), 'CompleteCreate');
  Assert.AreEqual('', FData.bdsOperations.FieldByName('Parameters').AsString, 'no parameters');
  Assert.AreEqual('', FData.bdsOperations.FieldByName('ReturnType').AsString, 'a procedure');
  Assert.AreEqual('Override', FData.bdsOperations.FieldByName('Kind').AsString, 'it overrides Bold''s');
  SelectClassNamed('CompanySettings');
  Assert.IsTrue(MoveToName(FData.bdsOperations, 'Instance'), 'Instance of CompanySettings');
  Assert.IsTrue(FData.bdsOperations.FieldByName('ClassMethod').AsBoolean, 'a class method');
  Assert.AreEqual('ASystem: TBoldSystem', FData.bdsOperations.FieldByName('Parameters').AsString, 'its parameter');
  Assert.AreEqual('TCompanySettings', FData.bdsOperations.FieldByName('ReturnType').AsString, 'its return type');
  SelectClassNamed('Address');
  Assert.AreEqual(0, FData.bdsOperations.RecordCount, 'Address has no methods');
end;

procedure TTestBoldModelEditorData.TestTheMethodsAreReadOnly;
var
  i: Integer;
begin
  OpenInvoicing;
  for i := 0 to FData.bdsOperations.FieldCount - 1 do
    Assert.IsTrue(FData.bdsOperations.Fields[i].ReadOnly, 'the method column ' + FData.bdsOperations.Fields[i].FieldName);
  Assert.AreEqual('Return type', FData.bdsOperations.FieldByName('ReturnType').DisplayLabel, 'a title to show');
end;

procedure TTestBoldModelEditorData.TestSelectViolationElementSelectsTheOperation;
var
  Operation: TUMLOperation;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  Assert.IsTrue(MoveToName(FData.bdsOperations, 'Post'), 'Post of Invoice');
  Operation := FData.CurrentOperation;
  Operation.name := 'begin';
  SelectClassNamed('Customer');
  Assert.AreEqual(Ord(sError), Ord(FData.Validate), 'an error');
  Assert.IsTrue(SelectViolationWith(FData, 'is a reserved word'), 'the reserved word: ' + FindingsText(FData));
  Assert.IsTrue(FData.SelectViolationElement, 'the operation is selected');
  Assert.AreEqual(Ord(ekOperation), Ord(FData.ViolationElementKind), 'a finding about an operation');
  Assert.AreEqual('Invoice', FData.CurrentClass.name, 'in its class');
  Assert.AreSame(Operation, FData.CurrentOperation, 'the operation the finding is about');
end;

function MethodParameter(AKeyword: TModelEditorParameterKeyword; const AName, ATypeName: string): TModelEditorParameterValues;
begin
  Result.Keyword := AKeyword;
  Result.Name := AName;
  Result.TypeName := ATypeName;
end;

{ The parameters of a method's values as Delphi writes them }
function ParametersText(const AValues: TModelEditorMethodValues): string;
var
  i: Integer;
begin
  Result := '';
  for i := 0 to High(AValues.Parameters) do
  begin
    if i > 0 then
      Result := Result + '; ';
    if AValues.Parameters[i].Keyword <> pkNone then
      Result := Result + cModelEditorParameterKeywords[AValues.Parameters[i].Keyword] + ' ';
    Result := Result + AValues.Parameters[i].Name + ': ' + AValues.Parameters[i].TypeName;
  end;
end;

{ The parameter of kind return of AOperation; nil for a procedure }
function ReturnParameter(AOperation: TUMLOperation): TUMLParameter;
var
  i: Integer;
begin
  for i := 0 to AOperation.parameter.Count - 1 do
    if AOperation.parameter[i].kind = pdReturn then
      Exit(AOperation.parameter[i]);
  Result := nil;
end;

function TTestBoldModelEditorData.SelectMethodNamed(const AName: string): TUMLOperation;
begin
  Assert.IsNotNull(FData.CurrentClass, 'a class is selected');
  Result := FeatureNamed(FData.CurrentClass, AName) as TUMLOperation;
  Assert.IsNotNull(Result, 'the method ' + AName);
  Assert.IsTrue(FData.SelectOperation(Result), 'the method ' + AName + ' is selected');
end;

procedure TTestBoldModelEditorData.TestMethodValues;
var
  Values: TModelEditorMethodValues;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  Values := FData.MethodValues(SelectMethodNamed('AddLine'));
  Assert.AreEqual('AddLine', Values.Name, 'the name');
  Assert.AreEqual(2, Integer(Length(Values.Parameters)), 'two parameters');
  Assert.AreEqual('AProduct', Values.Parameters[0].Name, 'the first one');
  Assert.AreEqual('TProduct', Values.Parameters[0].TypeName, 'its type');
  Assert.AreEqual(Ord(pkNone), Ord(Values.Parameters[0].Keyword), 'no keyword');
  Assert.AreEqual('AQuantity', Values.Parameters[1].Name, 'the second one');
  Assert.AreEqual('Double', Values.Parameters[1].TypeName, 'its type');
  Assert.IsTrue(Values.IsFunction, 'a function');
  Assert.AreEqual('TInvoiceLine', Values.ReturnType, 'its return type');
  Assert.AreEqual(Ord(vkPublic), Ord(Values.Visibility), 'public');
  Assert.IsFalse(Values.ClassMethod, 'not a class method');
  Assert.AreEqual('Common', Values.Kind, 'no kind in the file reads as Common');
  Values := FData.MethodValues(SelectMethodNamed('CompleteCreate'));
  Assert.AreEqual(0, Integer(Length(Values.Parameters)), 'no parameters');
  Assert.IsFalse(Values.IsFunction, 'a procedure');
  Assert.AreEqual('', Values.ReturnType, 'no return type');
  Assert.AreEqual('Override', Values.Kind, 'it overrides Bold''s');
  SelectClassNamed('CompanySettings');
  Values := FData.MethodValues(SelectMethodNamed('Instance'));
  Assert.IsTrue(Values.ClassMethod, 'a class method');
  Assert.AreEqual('ASystem: TBoldSystem', ParametersText(Values), 'its parameter');
end;

procedure TTestBoldModelEditorData.TestNewMethodValues;
var
  Values: TModelEditorMethodValues;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  Values := FData.NewMethodValues;
  Assert.AreEqual('NewMethod', Values.Name, 'a name no member of Invoice has');
  Assert.AreEqual(0, Integer(Length(Values.Parameters)), 'no parameters');
  Assert.IsFalse(Values.IsFunction, 'a procedure');
  Assert.AreEqual('', Values.ReturnType, 'no return type');
  Assert.AreEqual(Ord(vkPublic), Ord(Values.Visibility), 'public');
  Assert.IsFalse(Values.ClassMethod, 'not a class method');
  Assert.AreEqual('Common', Values.Kind, 'Common');
  FData.AddMethod;
  Assert.AreEqual('NewMethod', FData.CurrentOperation.name, 'added with these values');
  Assert.AreEqual('NewMethod_1', FData.NewMethodValues.Name, 'the next one is numbered');
end;

procedure TTestBoldModelEditorData.TestAddMethodWithTheValuesOfADialog;
var
  Values: TModelEditorMethodValues;
  Operation: TUMLOperation;
  Count: Integer;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  Count := FData.bdsOperations.RecordCount;
  Values := FData.NewMethodValues;
  Values.Name := 'Total';
  SetLength(Values.Parameters, 4);
  Values.Parameters[0] := MethodParameter(pkConst, 'AVatRate', 'Double');
  Values.Parameters[1] := MethodParameter(pkVar, 'ACount', 'Integer');
  Values.Parameters[2] := MethodParameter(pkOut, 'AText', 'String');
  Values.Parameters[3] := MethodParameter(pkNone, 'ACustomer', 'TCustomer');
  Values.IsFunction := True;
  Values.ReturnType := 'Currency';
  Values.Visibility := vkProtected;
  Values.ClassMethod := True;
  Values.Kind := 'Virtual';
  Operation := FData.AddMethod(Values);
  Assert.AreEqual(Count + 1, FData.bdsOperations.RecordCount, 'a row more');
  Assert.AreSame(Operation, FData.CurrentOperation, 'the new method is selected');
  Assert.AreEqual('Invoice', FData.OwnerName(Operation), 'a method of the selected class');
  Assert.AreEqual('const AVatRate: Double; var ACount: Integer; out AText: String; ACustomer: TCustomer',
    FData.bdsOperations.FieldByName('Parameters').AsString, 'the grid shows the parameters as Delphi writes them');
  Assert.AreEqual('Currency', FData.bdsOperations.FieldByName('ReturnType').AsString, 'and the return type');
  Assert.IsTrue(FData.bdsOperations.FieldByName('ClassMethod').AsBoolean, 'a class method');
  Assert.AreEqual('Virtual', FData.bdsOperations.FieldByName('Kind').AsString, 'and the kind');
  // In the model as Bold's model converter reads it: var is inout, out is
  // out, const is the tagged value IsConst, the return type a parameter of
  // kind return
  Assert.AreEqual(5, Operation.parameter.Count, 'four parameters and the return type');
  Assert.AreEqual('True', Operation.parameter[0].GetBoldTV('IsConst'), 'const');
  Assert.AreEqual(Ord(pdIn), Ord(Operation.parameter[0].kind), 'const is in');
  Assert.AreEqual(Ord(pdInout), Ord(Operation.parameter[1].kind), 'var is inout');
  Assert.AreEqual(Ord(pdOut), Ord(Operation.parameter[2].kind), 'out');
  Assert.AreEqual('False', Operation.parameter[3].GetBoldTV('IsConst'), 'no keyword is not const');
  Assert.IsNotNull(ReturnParameter(Operation), 'a function');
  Assert.AreEqual('Currency', ReturnParameter(Operation).typeName, 'of the return type');
  Assert.AreEqual(Ord(vkProtected), Ord(Operation.visibility), 'protected');
  Assert.AreEqual(Ord(skClassifier), Ord(Operation.ownerScope), 'a class method');
  // And the dialog gets them back
  Values := FData.MethodValues(Operation);
  Assert.AreEqual('const AVatRate: Double; var ACount: Integer; out AText: String; ACustomer: TCustomer',
    ParametersText(Values), 'the parameters with their keywords');
  Assert.IsTrue(Values.IsFunction, 'a function');
  Assert.AreEqual('Currency', Values.ReturnType, 'the return type');
  Assert.AreEqual(Ord(vkProtected), Ord(Values.Visibility), 'protected');
  Assert.IsTrue(Values.ClassMethod, 'a class method');
  Assert.AreEqual('Virtual', Values.Kind, 'virtual');
end;

procedure TTestBoldModelEditorData.TestApplyMethodValuesChangesTheParameters;
var
  Values: TModelEditorMethodValues;
  Operation: TUMLOperation;
  Parameter: TModelEditorParameterValues;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  Operation := SelectMethodNamed('AddLine');
  Values := FData.MethodValues(Operation);
  Values.Name := 'AddProductLine';
  Values.Parameters[0].Keyword := pkConst;
  Values.Parameters[1].Name := 'ACount';
  Values.Parameters[1].TypeName := 'Integer';
  SetLength(Values.Parameters, 3);
  Values.Parameters[2] := MethodParameter(pkVar, 'ALine', 'TInvoiceLine');
  Values.IsFunction := False;
  Values.Visibility := vkPrivate;
  Values.Kind := 'Dynamic';
  FData.ApplyMethodValues(Operation, Values);
  Assert.AreEqual('AddProductLine', Operation.name, 'renamed');
  Values := FData.MethodValues(Operation);
  Assert.AreEqual('const AProduct: TProduct; ACount: Integer; var ALine: TInvoiceLine', ParametersText(Values),
    'a keyword, a changed parameter and a new one');
  Assert.IsFalse(Values.IsFunction, 'a procedure now');
  Assert.IsNull(ReturnParameter(Operation), 'without a return type');
  Assert.AreEqual(Ord(vkPrivate), Ord(Operation.visibility), 'private');
  Assert.AreEqual('Dynamic', Values.Kind, 'dynamic');
  Assert.AreEqual('AddProductLine', FData.CurrentOperation.name, 'it stays selected');
  // The order of the dialog's grid, fewer parameters, a function again
  Parameter := Values.Parameters[0];
  Values.Parameters[0] := Values.Parameters[2];
  Values.Parameters[2] := Parameter;
  SetLength(Values.Parameters, 2);
  Values.IsFunction := True;
  Values.ReturnType := 'Boolean';
  FData.ApplyMethodValues(Operation, Values);
  Values := FData.MethodValues(Operation);
  Assert.AreEqual('var ALine: TInvoiceLine; ACount: Integer', ParametersText(Values), 'moved and one less');
  Assert.AreEqual(3, Operation.parameter.Count, 'two parameters and the return type');
  Assert.AreEqual('Boolean', Values.ReturnType, 'a function of Boolean');
end;

procedure TTestBoldModelEditorData.TestUnchangedMethodValuesAreNoChange;
var
  Model: TUMLModel;
  Before: string;
  i, j: Integer;
  Count: Integer;
begin
  // Every method of the model given back its own values: Invoicing has
  // functions and procedures, a class method and kinds that are written and
  // that are not
  OpenInvoicing;
  Before := FData.Document.AsText;
  Model := FData.Document.UMLModel;
  Count := 0;
  for i := 0 to Model.Classes.Count - 1 do
    for j := 0 to Model.Classes[i].feature.Count - 1 do
      if Model.Classes[i].feature[j] is TUMLOperation then
      begin
        FData.ApplyMethodValues(TUMLOperation(Model.Classes[i].feature[j]),
          FData.MethodValues(TUMLOperation(Model.Classes[i].feature[j])));
        Inc(Count);
      end;
  Assert.AreEqual(11, Count, 'the methods of Invoicing');
  Assert.AreEqual(Before, FData.Document.AsText, 'the model as it was');
  Assert.IsFalse(FData.Modified, 'and no change');
end;

procedure TTestBoldModelEditorData.ApplyAnEmptyMethodName;
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.MethodValues(FData.CurrentOperation);
  Values.Name := ' ';
  FData.ApplyMethodValues(FData.CurrentOperation, Values);
end;

procedure TTestBoldModelEditorData.ApplyAParameterWithoutAName;
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.MethodValues(FData.CurrentOperation);
  Values.Parameters[1].Name := '';
  FData.ApplyMethodValues(FData.CurrentOperation, Values);
end;

procedure TTestBoldModelEditorData.ApplyAParameterWithoutAType;
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.MethodValues(FData.CurrentOperation);
  Values.Parameters[1].TypeName := '';
  FData.ApplyMethodValues(FData.CurrentOperation, Values);
end;

procedure TTestBoldModelEditorData.ApplyAFunctionWithoutAReturnType;
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.MethodValues(FData.CurrentOperation);
  Values.ReturnType := '';
  FData.ApplyMethodValues(FData.CurrentOperation, Values);
end;

procedure TTestBoldModelEditorData.ApplyAnUnknownMethodKind;
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.MethodValues(FData.CurrentOperation);
  Values.Kind := 'Static';
  FData.ApplyMethodValues(FData.CurrentOperation, Values);
end;

procedure TTestBoldModelEditorData.AddAMethodWithoutAName;
var
  Values: TModelEditorMethodValues;
begin
  Values := FData.NewMethodValues;
  Values.Name := '';
  FData.AddMethod(Values);
end;

procedure TTestBoldModelEditorData.TestAMethodNeedsANameAndItsParametersToo;
var
  Count: Integer;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SelectMethodNamed('AddLine');
  Assert.WillRaise(ApplyAnEmptyMethodName, EBoldModelEditor, 'a method needs a name');
  Assert.WillRaise(ApplyAParameterWithoutAName, EBoldModelEditor, 'a parameter needs a name');
  Assert.WillRaise(ApplyAParameterWithoutAType, EBoldModelEditor, 'a parameter needs a type');
  Assert.WillRaise(ApplyAFunctionWithoutAReturnType, EBoldModelEditor, 'a function needs a return type');
  Assert.WillRaise(ApplyAnUnknownMethodKind, EBoldModelEditor, 'a kind Bold has');
  Assert.AreEqual('AProduct: TProduct; AQuantity: Double', ParametersText(FData.MethodValues(FData.CurrentOperation)),
    'a refused value changes nothing');
  Assert.IsFalse(FData.Modified, 'no change');
  Count := FData.bdsOperations.RecordCount;
  Assert.WillRaise(AddAMethodWithoutAName, EBoldModelEditor, 'a new method needs a name');
  Assert.AreEqual(Count, FData.bdsOperations.RecordCount, 'and is not added');
end;

procedure TTestBoldModelEditorData.TestDeleteMethodAsksFirstAndNamesItsClass;
begin
  OpenInvoicing;
  FData.OnConfirmDelete := ConfirmDelete;
  // NewInvoice of Customer, inherited by Company
  SelectClassNamed('Company');
  FData.ShowInherited := True;
  Assert.IsTrue(MoveToName(FData.bdsOperations, 'NewInvoice'), 'NewInvoice');
  FData.DeleteMethod;
  Assert.AreEqual('Delete the method NewInvoice of the class Customer?', FQuestion,
    'the question names the class that declares it');
  Assert.IsTrue(MoveToName(FData.bdsOperations, 'NewInvoice'), 'No keeps it');
  Assert.IsFalse(FData.Modified, 'no change');
  FConfirm := True;
  FData.DeleteMethod;
  Assert.IsFalse(MoveToName(FData.bdsOperations, 'NewInvoice'), 'yes deletes it');
  FData.ShowInherited := False;
  SelectClassNamed('Customer');
  Assert.IsNull(FeatureNamed(FData.CurrentClass, 'NewInvoice'), 'from Customer');
end;

procedure TTestBoldModelEditorData.TestTheTypesOfTheMethodDialog;
const
  cExpected: array[0..10] of string = ('TInvoice', 'TCustomer', 'TCompanySettings', 'String', 'Integer', 'Int64',
    'Boolean', 'Double', 'Currency', 'TDateTime', 'Variant');
var
  Names, Sorted: TStringList;
  i: Integer;
begin
  OpenInvoicing;
  Names := TStringList.Create;
  Sorted := TStringList.Create;
  try
    FData.GetMethodTypeNames(Names);
    for i := Low(cExpected) to High(cExpected) do
      Assert.IsTrue(Names.IndexOf(cExpected[i]) >= 0, cExpected[i] + ' in ' + Names.CommaText);
    Assert.AreEqual(-1, Names.IndexOf('Invoice'), 'a class by its Delphi name');
    Sorted.Assign(Names);
    Sorted.Sort;
    Assert.AreEqual(Sorted.CommaText, Names.CommaText, 'sorted');
  finally
    Sorted.Free;
    Names.Free;
  end;
end;

procedure TTestBoldModelEditorData.TestAnAddedMethodIsSavedAndGenerated;
var
  Saved: string;
  Values: TModelEditorMethodValues;
  Interfaces: string;
begin
  Saved := IncludeTrailingPathDelimiter(FTempFolder) + 'WithMethod.bld';
  OpenInvoicing;
  SelectClassNamed('Customer');
  Values := FData.NewMethodValues;
  Values.Name := 'Balance';
  SetLength(Values.Parameters, 2);
  Values.Parameters[0] := MethodParameter(pkConst, 'ADate', 'TDateTime');
  Values.Parameters[1] := MethodParameter(pkOut, 'AOpen', 'Integer');
  Values.IsFunction := True;
  Values.ReturnType := 'Currency';
  FData.AddMethod(Values);
  FData.SaveAs(Saved);
  Assert.Contains(TextOf(Saved), '"const ADate: TDateTime; out AOpen: Integer"',
    'the file has the parameters as Delphi writes them');
  FData.Open(Saved);
  SelectClassNamed('Customer');
  Values := FData.MethodValues(SelectMethodNamed('Balance'));
  Assert.AreEqual('const ADate: TDateTime; out AOpen: Integer', ParametersText(Values), 'read back');
  Assert.AreEqual('Currency', Values.ReturnType, 'with the return type');
  FData.GenerateCode(FTempFolder);
  Interfaces := TextOf(IncludeTrailingPathDelimiter(FTempFolder) + 'InvoicingClasses_Interface.inc');
  Assert.Contains(Interfaces, 'function Balance(const ADate: TDateTime; out AOpen: Integer): Currency',
    'the method in the generated code');
end;

procedure TTestBoldModelEditorData.TestWhatCanBeDoneWithMethods;
begin
  OpenInvoicing;
  SelectClassNamed('Address');
  Assert.IsTrue(FData.CanAddMethod, 'a method of a class');
  Assert.IsFalse(FData.CanEditMethod, 'Address has no methods');
  Assert.IsFalse(FData.CanDeleteMethod, 'nor one to delete');
  SelectClassNamed('Invoice');
  Assert.IsTrue(FData.CanEditMethod, 'the selected method of Invoice');
  Assert.IsTrue(FData.CanDeleteMethod, 'and it can be deleted');
end;

procedure TTestBoldModelEditorData.TestTheParametersOfTheMethodDialog;
var
  Parameters: TModelEditorParameterValuesArray;
  Parameter: TModelEditorParameterValues;
  Values: TModelEditorMethodValues;
begin
  SetLength(Parameters, 0);
  Parameter := ModelEditorNewParameter(Parameters);
  Assert.AreEqual('NewParameter', Parameter.Name, 'a new parameter');
  Assert.AreEqual('String', Parameter.TypeName, 'of the type String');
  Assert.AreEqual(Ord(pkNone), Ord(Parameter.Keyword), 'without a keyword');
  SetLength(Parameters, 3);
  Parameters[0] := Parameter;
  Parameters[1] := MethodParameter(pkVar, 'B', 'Integer');
  Parameters[2] := MethodParameter(pkOut, 'C', 'Double');
  Assert.AreEqual('NewParameter_1', ModelEditorNewParameter(Parameters).Name, 'the next one is numbered');
  Assert.AreEqual(0, ModelEditorMoveParameter(Parameters, 0, -1), 'the first does not move up');
  Assert.AreEqual(2, ModelEditorMoveParameter(Parameters, 1, 1), 'B moves down');
  Assert.AreEqual(2, ModelEditorMoveParameter(Parameters, 2, 1), 'the last does not move down');
  Assert.AreEqual(1, ModelEditorMoveParameter(Parameters, 2, -1), 'and up again');
  Assert.AreEqual('B', Parameters[1].Name, 'B is back');
  Assert.AreEqual(Ord(pkVar), Ord(Parameters[1].Keyword), 'with its keyword');
  ModelEditorDeleteParameter(Parameters, 0);
  Assert.AreEqual(2, Integer(Length(Parameters)), 'one less');
  Assert.AreEqual('B', Parameters[0].Name, 'the first is deleted');
  Assert.AreEqual('C', Parameters[1].Name, 'the others stay in their order');
  // Why the dialog's OK is disabled
  Values.Name := 'Run';
  Values.Parameters := Parameters;
  Values.IsFunction := False;
  Values.ReturnType := '';
  Values.Visibility := vkPublic;
  Values.ClassMethod := False;
  Values.Kind := 'Common';
  Assert.AreEqual('', ModelEditorMethodValuesError(Values), 'nothing lacks');
  Values.IsFunction := True;
  Assert.AreEqual('The function Run needs a return type', ModelEditorMethodValuesError(Values), 'a return type');
  Values.ReturnType := 'Boolean';
  Values.Parameters[1].TypeName := ' ';
  Assert.AreEqual('The parameter C of the method Run needs a type', ModelEditorMethodValuesError(Values),
    'a type');
  Values.Name := '';
  Assert.AreEqual('A method needs a name', ModelEditorMethodValuesError(Values), 'a name first');
end;

procedure TTestBoldModelEditorData.TestATypedBeginningIsCompleted;
var
  Items: TStringList;
begin
  Items := TStringList.Create;
  try
    OpenInvoicing;
    FData.GetMethodTypeNames(Items);
    Assert.AreEqual('Boolean', ModelEditorCompletion('Boo', Items), 'Boo');
    Assert.AreEqual('Boolean', ModelEditorCompletion('boo', Items), 'boo, ignoring case');
    Assert.AreEqual('TDateTime', ModelEditorCompletion('tdate', Items), 'tdate');
    Assert.AreEqual('Boolean', ModelEditorCompletion('BOOLEAN', Items), 'the whole name');
    Assert.AreEqual('', ModelEditorCompletion('Xyz', Items), 'no type begins so');
    Assert.AreEqual('', ModelEditorCompletion('', Items), 'nothing typed');
    // The first in the order of the list. Delphi's TStringList.Assign took
    // Sorted over from GetMethodTypeNames' list (Free Pascal's does not)
    Items.Clear;
    Items.Sorted := False;
    Items.Add('0..1');
    Items.Add('0..*');
    Items.Add('1..1');
    Assert.AreEqual('0..1', ModelEditorCompletion('0', Items), 'the first of two');
    Assert.AreEqual('0..*', ModelEditorCompletion('0..*', Items), 'the one typed');
  finally
    Items.Free;
  end;
end;

const
  // The attributes of Customer in Invoicing.bld, in the order of the model
  cCustomerAttributes = 'Number,Name,Email,Phone,PaymentTermDays,IsActive,Notes,InvoicedTotal,OpenBalance,OverdueCount';

procedure TTestBoldModelEditorData.TestShowInheritedShowsTheMembersOfTheSuperclasses;
begin
  OpenInvoicing;
  // Company -> Customer -> InvoicingRoot, the root, which has no members
  SelectClassNamed('Company');
  Assert.IsFalse(FData.ShowInherited, 'off at first');
  Assert.AreEqual('VatNumber,BusinessId', RowNames(FData.bdsAttributes), 'the attributes of Company');
  Assert.AreEqual('Contacts', RowNames(FData.bdsRoles, 'Role'), 'the role it navigates');
  Assert.AreEqual('', RowNames(FData.bdsOperations), 'no methods of its own');
  FData.ShowInherited := True;
  Assert.AreEqual(cCustomerAttributes + ',VatNumber,BusinessId', RowNames(FData.bdsAttributes),
    'those of Customer first');
  Assert.IsTrue(MoveToName(FData.bdsAttributes, 'Email'), 'Email');
  Assert.AreEqual('Customer', FData.bdsAttributes.FieldByName('Owner').AsString, 'declared in Customer');
  Assert.IsTrue(MoveToName(FData.bdsAttributes, 'VatNumber'), 'VatNumber');
  Assert.AreEqual('Company', FData.bdsAttributes.FieldByName('Owner').AsString, 'declared in Company');
  Assert.AreEqual('BillingAddress,DeliveryAddress,Invoices,Contacts', RowNames(FData.bdsRoles, 'Role'),
    'the roles of Customer by name, then those of Company');
  Assert.AreEqual('Customer,Customer,Customer,Company', RowNames(FData.bdsRoles, 'Owner'),
    'the classes that navigate them');
  Assert.AreEqual('NewInvoice,CompleteCreate', RowNames(FData.bdsOperations), 'the methods of Customer');
  Assert.AreEqual('Customer,Customer', RowNames(FData.bdsOperations, 'Owner'), 'declared in Customer');
  // It follows the selected class
  SelectClassNamed('Customer');
  Assert.AreEqual(cCustomerAttributes, RowNames(FData.bdsAttributes), 'Customer has only its own');
  FData.ShowInherited := False;
  SelectClassNamed('Company');
  Assert.AreEqual('VatNumber,BusinessId', RowNames(FData.bdsAttributes), 'off: Company''s own again');
  Assert.AreEqual('Contacts', RowNames(FData.bdsRoles, 'Role'), 'and its own role');
  Assert.AreEqual('', RowNames(FData.bdsOperations), 'and no methods');
end;

procedure TTestBoldModelEditorData.TestDeleteClassAsksFirst;
var
  Count: Integer;
begin
  OpenInvoicing;
  FData.OnConfirmDelete := ConfirmDelete;
  SelectClassNamed('InvoicingRoot');
  Assert.WillRaise(DeleteTheSelectedClass, EBoldModelEditor, 'deleting the root class');
  Assert.AreEqual(0, FQuestions, 'no question for the root class');
  Count := FData.bdsClasses.RecordCount;
  FData.AddClass;
  FConfirm := False;
  FData.DeleteClass;
  Assert.AreEqual('Delete the class NewClass?', FQuestion, 'the question');
  Assert.IsNotNull(ClassNamed(FData.Document.UMLModel, 'NewClass'), 'No keeps the class');
  Assert.AreEqual(Count + 1, FData.bdsClasses.RecordCount, 'and its row');
  FConfirm := True;
  FData.DeleteClass;
  Assert.AreEqual(2, FQuestions, 'asked again');
  Assert.IsNull(ClassNamed(FData.Document.UMLModel, 'NewClass'), 'yes deletes it');
  Assert.AreEqual(Count, FData.bdsClasses.RecordCount, 'and its row');
end;

procedure TTestBoldModelEditorData.TestDeleteAttributeAsksFirstAndNamesItsClass;
begin
  OpenInvoicing;
  FData.OnConfirmDelete := ConfirmDelete;
  // Email of Customer, inherited by Company
  SelectClassNamed('Company');
  FData.ShowInherited := True;
  Assert.IsTrue(MoveToName(FData.bdsAttributes, 'Email'), 'Email');
  FData.DeleteAttribute;
  Assert.AreEqual('Delete the attribute Email of the class Customer?', FQuestion,
    'the question names the class that declares it');
  Assert.IsTrue(MoveToName(FData.bdsAttributes, 'Email'), 'No keeps it');
  Assert.IsFalse(FData.Modified, 'no change');
  FConfirm := True;
  FData.DeleteAttribute;
  Assert.IsFalse(MoveToName(FData.bdsAttributes, 'Email'), 'yes deletes it');
  FData.ShowInherited := False;
  SelectClassNamed('Customer');
  Assert.IsFalse(MoveToName(FData.bdsAttributes, 'Email'), 'from Customer');
end;

procedure TTestBoldModelEditorData.TestDeleteAssociationAsksFirst;
begin
  OpenInvoicing;
  FData.OnConfirmDelete := ConfirmDelete;
  SelectClassNamed('Invoice');
  SelectRoleNamed('Payments');
  FData.DeleteAssociation;
  Assert.AreEqual('Delete the association InvoicePayments between Invoice and Payment?', FQuestion, 'the question');
  Assert.AreEqual('BillingAddress,Customer,Lines,Payments', SortedNames(FData.bdsRoles, 'Role'), 'No keeps it');
  Assert.IsFalse(FData.Modified, 'no change');
  FConfirm := True;
  FData.DeleteAssociation;
  Assert.AreEqual('BillingAddress,Customer,Lines', SortedNames(FData.bdsRoles, 'Role'), 'yes deletes it');
end;

procedure TTestBoldModelEditorData.TestTheOwnerColumnIsVisibleOnlyWithShowInherited;

  procedure CheckVisible(AVisible: Boolean; const AWhen: string);
  begin
    Assert.AreEqual(AVisible, FData.bdsAttributes.FieldByName('Owner').Visible, 'the attributes'' Owner ' + AWhen);
    Assert.AreEqual(AVisible, FData.bdsRoles.FieldByName('Owner').Visible, 'the roles'' Owner ' + AWhen);
    Assert.AreEqual(AVisible, FData.bdsOperations.FieldByName('Owner').Visible, 'the methods'' Owner ' + AWhen);
  end;

begin
  OpenInvoicing;
  CheckVisible(False, 'at first');
  FData.ShowInherited := True;
  CheckVisible(True, 'with Show inherited');
  // Open makes the fields anew
  OpenInvoicing;
  Assert.IsTrue(FData.ShowInherited, 'Show inherited stays on for the next model');
  CheckVisible(True, 'in the next model');
  FData.ShowInherited := False;
  CheckVisible(False, 'without Show inherited');
end;

procedure TTestBoldModelEditorData.TestShowInheritedKeepsTheSelectedRow;
var
  Customer: TUMLClass;
  Email: TUMLFeature;
begin
  OpenInvoicing;
  Customer := ClassNamed(FData.Document.UMLModel, 'Customer');
  SelectClassNamed('Company');
  SelectAttributeNamed('BusinessId');
  SelectRoleNamed('Contacts');
  FData.ShowInherited := True;
  Assert.AreEqual('BusinessId', FData.CurrentAttribute.name, 'the attribute stays selected');
  Assert.AreEqual('Contacts', FData.CurrentRole.name, 'the role stays selected');
  Email := FeatureNamed(Customer, 'Email');
  Assert.IsTrue(FData.SelectAttribute(Email as TUMLAttribute), 'an inherited attribute can be selected');
  FData.ShowInherited := False;
  Assert.AreNotSame(Email, FData.CurrentAttribute, 'an inherited attribute is no longer shown');
end;

procedure TTestBoldModelEditorData.TestAnInheritedMemberIsEditedInItsOwner;
var
  Customer: TUMLClass;
  Attribute: TUMLAttribute;
  Role: TUMLAssociationEnd;
  Operation: TUMLFeature;
  Values: TModelEditorAttributeValues;
  AssociationValues: TModelEditorAssociationValues;
begin
  OpenInvoicing;
  Customer := ClassNamed(FData.Document.UMLModel, 'Customer');
  SelectClassNamed('Company');
  FData.ShowInherited := True;
  Attribute := FeatureNamed(Customer, 'Email') as TUMLAttribute;
  Assert.IsTrue(FData.SelectAttribute(Attribute), 'the inherited attribute Email');
  Assert.AreEqual('Customer', FData.OwnerName(FData.CurrentAttribute), 'belongs to Customer');
  Values := FData.AttributeValues(FData.CurrentAttribute);
  Values.Name := 'EmailAddress';
  FData.ApplyAttributeValues(FData.CurrentAttribute, Values);
  Assert.AreSame(Customer, Attribute.owner, 'it stays an attribute of Customer');
  Assert.AreEqual('EmailAddress', Attribute.name, 'renamed there');
  Assert.AreEqual('Company', FData.CurrentClass.name, 'Company stays selected');
  Assert.AreSame(Attribute, FData.CurrentAttribute, 'and the attribute');
  FData.DeleteAttribute;
  Assert.IsNull(FeatureNamed(Customer, 'EmailAddress'), 'deleted from Customer');
  Role := RoleNamed(Customer, 'Invoices');
  Assert.IsTrue(FData.SelectRole(Role), 'the inherited role Invoices');
  Assert.AreEqual('Customer', FData.OwnerName(FData.CurrentRole), 'navigated by Customer');
  AssociationValues := FData.AssociationValues(FData.CurrentRole);
  Assert.AreEqual('Invoice', AssociationValues.OtherClass, 'to Invoice');
  Assert.AreEqual('Customer', AssociationValues.Own.RoleName, 'the role back is Customer');
  Operation := FeatureNamed(Customer, 'NewInvoice');
  Assert.IsTrue(FData.SelectOperation(Operation as TUMLOperation), 'the inherited method NewInvoice');
  Assert.AreEqual('Customer', FData.OwnerName(FData.CurrentOperation), 'declared in Customer');
end;

procedure TTestBoldModelEditorData.TestTheAttributesShowReverseDerived;
begin
  // ModelElement.derived in Bold's UML model is derived and reverse derived
  FData.Open(RepositoryFile(cUMLMetaModel));
  SelectClassNamed('ModelElement');
  Assert.IsTrue(MoveToName(FData.bdsAttributes, 'derived'), 'derived');
  Assert.IsTrue(FData.bdsAttributes.FieldByName('Derived').AsBoolean, 'is derived');
  Assert.IsTrue(FData.bdsAttributes.FieldByName('ReverseDerived').AsBoolean, 'and reverse derived');
  Assert.IsTrue(MoveToName(FData.bdsAttributes, 'name'), 'name');
  Assert.IsFalse(FData.bdsAttributes.FieldByName('ReverseDerived').AsBoolean, 'is not reverse derived');
  Assert.AreEqual('Reverse derived', FData.bdsAttributes.FieldByName('ReverseDerived').DisplayLabel,
    'the title of its column');
end;

{ Moves the handle to AElement, as a Bold grid does when its row is clicked }
procedure MoveHandleTo(AData: TdmModelEditor; AHandle: TBoldListHandle; AElement: TBoldElement);
begin
  Assert.IsTrue(AHandle.List.IndexOf(AElement) >= 0, 'the element is in the list of the handle');
  AHandle.CurrentIndex := AHandle.List.IndexOf(AElement);
  AData.Refresh;
end;

procedure TTestBoldModelEditorData.TestTheSelectionIsTheHandles;
var
  Invoice: TUMLClass;
  i: Integer;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Invoice := ClassNamed(FData.Document.UMLModel, 'Invoice');
  MoveHandleTo(FData, FData.lhClasses, Invoice);
  Assert.AreSame(Invoice, FData.CurrentClass, 'the class the handle of the classes is on');
  Assert.IsTrue(FData.lhAttributes.Count > 1, 'Invoice has attributes');
  MoveHandleTo(FData, FData.lhAttributes, FData.lhAttributes.List[FData.lhAttributes.Count - 1]);
  Assert.AreSame(FData.lhAttributes.List[FData.lhAttributes.Count - 1], FData.CurrentAttribute,
    'the attribute the handle of the attributes is on');
  Assert.IsTrue(FData.lhRoles.Count > 1, 'Invoice has roles');
  MoveHandleTo(FData, FData.lhRoles, FData.lhRoles.List[FData.lhRoles.Count - 1]);
  Assert.AreSame(FData.lhRoles.List[FData.lhRoles.Count - 1], FData.CurrentRole,
    'the role the handle of the roles is on');
  Assert.IsTrue(FData.lhOperations.Count > 1, 'Invoice has methods');
  MoveHandleTo(FData, FData.lhOperations, FData.lhOperations.List[FData.lhOperations.Count - 1]);
  Assert.AreSame(FData.lhOperations.List[FData.lhOperations.Count - 1], FData.CurrentOperation,
    'the method the handle of the methods is on');
  // Two methods named with reserved words: two findings. A class would not
  // do, as its Delphi name has the T before it
  (FData.lhOperations.List[0] as TUMLOperation).name := 'begin';
  (FData.lhOperations.List[1] as TUMLOperation).name := 'end';
  FData.Validate;
  FData.Refresh;
  Assert.IsTrue(FData.lhViolations.Count > 1, 'findings: ' + FindingsText(FData));
  i := FData.lhViolations.Count - 1;
  MoveHandleTo(FData, FData.lhViolations, FData.lhViolations.List[i]);
  Assert.AreSame(FData.lhViolations.List[i], FData.CurrentViolation, 'the finding the handle of the findings is on');
end;

procedure TTestBoldModelEditorData.TestSelectClassAfterAGridMovedTheHandle;
var
  Customer: TUMLClass;
begin
  OpenInvoicing;
  SelectClassNamed('Customer');
  Customer := FData.CurrentClass;
  MoveHandleTo(FData, FData.lhClasses, ClassNamed(FData.Document.UMLModel, 'Invoice'));
  Assert.IsTrue(FData.SelectClass(Customer), 'Customer is selected again');
  Assert.AreSame(Customer, FData.lhClasses.CurrentElement, 'the handle of the classes is on Customer');
end;

procedure TTestBoldModelEditorData.TestARenamedRoleKeepsItsRowInTheDataset;
var
  Role: TUMLAssociationEnd;
  Values: TModelEditorAssociationValues;
  OldIndex: Integer;
begin
  OpenInvoicing;
  SelectClassNamed('Invoice');
  SelectRoleNamed('Lines');
  Role := FData.CurrentRole;
  OldIndex := FData.lhRoles.List.IndexOf(Role);
  Values := FData.AssociationValues(Role);
  // A name that orders the role last
  Values.Other.RoleName := 'ZLines';
  FData.ApplyAssociationValues(Role, Values);
  FData.Refresh;
  Assert.AreNotEqual(OldIndex, FData.lhRoles.List.IndexOf(Role), 'the role has moved in the list');
  Assert.AreSame(Role, FData.CurrentRole, 'the renamed role is selected');
  Assert.AreSame(Role, FData.bdsRoles.ActiveBoldObject, 'and the dataset is on its row');
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorData);

end.
