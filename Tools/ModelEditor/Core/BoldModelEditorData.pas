{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
{$INCLUDE bold.inc}
unit BoldModelEditorData;

{ The part of the standalone model editor (#128) that the LCL and the FMX
  client share: the model document, the Bold handles on its UML model, the
  datasets the clients' grids show, and the commands of the editor. A client
  adds only its controls: grids bound to the datasets (a TDataSource for the
  LCL's TDBGrid, LiveBindings for FMX), menus and buttons that call the
  commands, and the file dialogs.

  The data module (BoldModelEditorData.dfm) is read by both compilers, as
  TDataModule is declared in Classes on both. The unit imports no VCL, LCL or
  FMX unit, and nothing from Bold's VCL model editor (Source/UMLModel/Editor).

  The handles:
    rhModel       the UML model of the document
    lhClasses     its classes (classes)
    lhAttributes  the attributes of the class selected in lhClasses
                  (feature->filterOnType(UMLAttribute))
    lhRoles       the roles of the class selected in lhClasses: the
                  association ends it navigates to, by name
                  (associationEnd.otherEnd->orderby(name)). An end's type is
                  the class at that end, so a class's associationEnd are the
                  ends at the class, and their otherEnd the roles it navigates.
    lhOperations  the operations (methods) of the class selected in
                  lhClasses (feature->filterOnType(UMLOperation)), in the
                  order of the model
    lhViolations  the findings of the last consistency check, the most
                  severe first (validator.violation->orderdescending(severity),
                  as the IDE's validation form lists them)
  With ShowInherited the three member handles list the members of the
  selected class and of all its superclasses up to the root, the root's
  first (allFeature->filterOnType(UMLAttribute), the roles of each class of
  superclasses->including(self) by name, allFeature->filterOnType(UMLOperation)).
  bdsClasses, bdsAttributes, bdsRoles, bdsOperations and bdsViolations are
  TBoldDataSets on the five list handles, all read-only. bdsAttributes shows
  whether a derived attribute is reverse derived (the tagged value
  Bold.ReverseDerive, as the IDE's model editor reads it). The Owner column of
  bdsAttributes, bdsRoles and bdsOperations is the class a row belongs to
  (OwnerName), visible only with ShowInherited. bdsOperations shows
  a method's name, its parameters as Delphi writes them, with const, var or
  out ('AProduct: TProduct; const AQuantity: Double'), its return type,
  whether it is a class method and its Delphi operation kind
  (Bold.OperationKind: Override, Virtual ...).
  Selecting a row in bdsClasses moves lhClasses, and lhAttributes follows,
  as in the Master-Detail demo. The handles get the object space of the
  document's model in Connect, after each New and Open: each model has an
  object space of its own (TBoldModel.SystemHandle).

  Classes, attributes, associations and methods are added, changed and
  deleted by the commands below, not by the datasets, which are read-only:
  a client edits a class or an attribute in a dialog of its own, filled
  from ClassValues or NewClassValues (AttributeValues, NewAttributeValues,
  MethodValues ...) and given back to ApplyClassValues or AddClass
  (ApplyAttributeValues, AddAttribute, ApplyMethodValues ...). A new
  class needs its namespace, its Bold tagged values and, in a boldified
  model, the root class as its superclass, and a deleted one hands its
  subclasses to its superclass. An association is edited from one of its
  classes: AssociationValues holds both ends, the role the selected class
  navigates (Other) and the end at the class itself (Own). }

interface

uses
  SysUtils,
  Classes,
  DB,
  BoldElements,
  BoldHandles,
  BoldReferenceHandle,
  BoldListHandle,
  BoldDataSet,
  BoldUMLTypes,
  BoldUMLAttributes,
  BoldUMLModel,
  BoldModelDocument;

type
  EBoldModelEditor = class(Exception);

  { The answer to "save the changes of <model>?" }
  TModelEditorSaveAnswer = (saSave, saDiscard, saCancel);
  TModelEditorAskSaveEvent = function(const ADocumentName: string): TModelEditorSaveAnswer of object;
  { A save dialog: True with the chosen file in AFileName, False when the
    user cancels }
  TModelEditorChooseFileEvent = function(var AFileName: string): Boolean of object;
  { A question to the user that is answered yes or no: True for yes }
  TModelEditorConfirmEvent = function(const AQuestion: string): Boolean of object;
  { Bold's OCL editor on AExpression, evaluated in the class AClassName
    (OclContext): True with the edited expression when the user presses OK.
    A client's dialogs call it for a derivation. }
  TModelEditorEditOclEvent = function(const AClassName: string; var AExpression: string): Boolean of object;

  { What a client's class dialog shows and edits: the columns of bdsClasses.
    Superclass is the name of the superclass, empty for none; the dialog
    offers the names GetSuperclassNames gives. }
  TModelEditorClassValues = record
    Name: string;
    Superclass: string;
    Persistent: Boolean;
    Abstract: Boolean;
  end;

  { What a client's attribute dialog shows and edits: the columns of
    bdsAttributes, and the OCL expression that derives a derived attribute
    (the tagged value Bold.DerivationOCL), evaluated in the class of the
    attribute }
  TModelEditorAttributeValues = record
    Name: string;
    TypeName: string;
    Persistent: Boolean;
    Derived: Boolean;
    DerivationOCL: string;
  end;

  { One end of an association in a client's association dialog. The
    DerivationOCL of a role of a derived association (Bold.DerivationOCL) is
    evaluated in the class that navigates the role, the class at the other
    end. }
  TModelEditorAssociationEndValues = record
    RoleName: string;
    Multiplicity: string;
    Navigable: Boolean;
    Aggregation: TAggregationKind;
    DerivationOCL: string;
  end;

  { What a client's association dialog shows and edits, seen from the
    selected class: the association's name, the class at the other end, the
    role the selected class navigates to (Other: a row of bdsRoles) and the
    end at the selected class itself (Own), the role the other class
    navigates to }
  { What a finding is about, so that a client shows it: the class itself, or
    a member of it on the tab of its kind }
  TModelEditorElementKind = (ekNone, ekClass, ekAttribute, ekRole, ekOperation);

  TModelEditorAssociationValues = record
    Name: string;
    OtherClass: string;
    Derived: Boolean;
    Other: TModelEditorAssociationEndValues;
    Own: TModelEditorAssociationEndValues;
  end;

  { The keyword before a parameter of a method as Delphi writes it
    (cModelEditorParameterKeywords): none, const, var or out }
  TModelEditorParameterKeyword = (pkNone, pkConst, pkVar, pkOut);

  { A parameter in a client's method dialog, a row of its parameter grid }
  TModelEditorParameterValues = record
    Keyword: TModelEditorParameterKeyword;
    Name: string;
    TypeName: string;
  end;
  TModelEditorParameterValuesArray = array of TModelEditorParameterValues;

  { What a client's method dialog shows and edits: the name, the parameters
    in their order, whether it is a function and its return type, the
    visibility, whether it is a class method, and its Delphi kind, the
    tagged value Bold.OperationKind (GetMethodKinds: Common, Virtual,
    Override, Dynamic, Abstract). Parameters is a dynamic array, which a
    copy of the record shares. }
  TModelEditorMethodValues = record
    Name: string;
    Parameters: TModelEditorParameterValuesArray;
    IsFunction: Boolean;
    ReturnType: string;
    Visibility: TVisibilityKind;
    ClassMethod: Boolean;
    Kind: string;
  end;

  TdmModelEditor = class(TDataModule)
    rhModel: TBoldReferenceHandle;
    lhClasses: TBoldListHandle;
    lhAttributes: TBoldListHandle;
    bdsClasses: TBoldDataSet;
    bdsAttributes: TBoldDataSet;
    lhViolations: TBoldListHandle;
    bdsViolations: TBoldDataSet;
    lhRoles: TBoldListHandle;
    bdsRoles: TBoldDataSet;
    lhOperations: TBoldListHandle;
    bdsOperations: TBoldDataSet;
  private
    FDocument: TBoldModelDocument;
    // A consistency check ran since the model was made or opened
    FValidated: Boolean;
    FOnAskSave: TModelEditorAskSaveEvent;
    FOnChooseSaveFile: TModelEditorChooseFileEvent;
    FOnConfirmDelete: TModelEditorConfirmEvent;
    FShowInherited: Boolean;
    // OnConfirmDelete's answer to AQuestion; yes without OnConfirmDelete
    function ConfirmDelete(const AQuestion: string): Boolean;
    procedure SetShowInherited(AValue: Boolean);
    procedure ShowOwnerColumns;
    procedure Connect;
    procedure Disconnect;
    function SelectRow(ADataSet: TBoldDataSet; AElement: TBoldElement): Boolean;
    { What a client's grid selected: the current element of the handle, which
      a Bold grid moves, and a dataset on the handle as it scrolls. A dataset
      does not follow the handle. Nil while no model is open. }
    function CurrentElementOf(AHandle: TBoldListHandle): TBoldElement;
    function IsRootClass(AClass: TUMLClass): Boolean;
    function RequiredClass: TUMLClass;
    procedure SetClassValues(AClass: TUMLClass; const AValues: TModelEditorClassValues);
    function ClassNamed(const AName: string): TUMLClass;
    procedure CheckSuperclass(AClass: TUMLClass; const AName: string);
    procedure SetAttributeValues(AAttribute: TUMLAttribute; const AValues: TModelEditorAttributeValues);
    procedure CheckAssociationValues(const AValues: TModelEditorAssociationValues);
    procedure CheckMethodValues(const AValues: TModelEditorMethodValues);
    procedure SetMethodValues(AOperation: TUMLOperation; const AValues: TModelEditorMethodValues);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Bold's display queue: the datasets show changes of the model when it
      is drained. The clients' idle loops drain it too (BoldEnvironmentLCL,
      FMX's idle handling); a command that selects a new row calls it
      first. }
    procedure Refresh;
    { Ends the editing of a row in the grids: Post writes the values to the
      model, Cancel drops them }
    procedure PostEdits;
    procedure CancelEdits;

    { The document. New and Open drop the model before; the client asks
      about unsaved changes first (Modified). }
    procedure NewModel;
    procedure Open(const AFileName: string);
    { Open for the model a client opens when it starts, the command line's
      or the favorite model (TModelEditorSettings.ModelAtStart). A client
      calls it once its event loop runs, so that an exception goes to the
      global handler with the window up, as the error of a command does;
      the message of the exception names the file. The model before stays,
      at start none, so the client goes on and its settings can change the
      favorite. }
    procedure OpenAtStart(const AFileName: string);
    procedure Save;
    procedure SaveAs(const AFileName: string);
    { Generates the business classes into AFolder; DefaultCodeFolder is the
      folder of the model file }
    procedure GenerateCode(const AFolder: string);
    function DefaultCodeFolder: string;
    { The type names code generation uses, from the TBoldTypeNameHandle of a
      form (TBoldModelDocument.LoadTypeNames); TypeNamesName is the form's
      file name, or sBoldTypeNames }
    procedure LoadTypeNames(const AFormFile: string);
    function TypeNamesName: string;

    { What the clients' New, Open and close do first: True when the model
      may be dropped, as it has no changes, or the user saved them
      (OnAskSave answers saSave, then SaveModel) or discards them (saDiscard).
      False when the user cancels. Without OnAskSave the changes are
      dropped. }
    function CloseModel: Boolean;
    { Save, or for a model with no file name yet SaveAs to the file that
      OnChooseSaveFile gives. False when the user cancels. }
    function SaveModel: Boolean;
    { SaveAs to the file that OnChooseSaveFile gives. False when the user
      cancels. }
    function SaveModelAs: Boolean;

    { The values of a class for a client's dialog }
    function ClassValues(AClass: TUMLClass): TModelEditorClassValues;
    { The values a new class gets: a name no class has (NewClass,
      NewClass_1 ...), persistent, the root class of a boldified model as
      its superclass (none in a model that is not boldified) }
    function NewClassValues: TModelEditorClassValues;
    { The superclasses a client's class dialog offers AClass, sorted: every
      class of the model but AClass and its subclasses at any depth, so no
      cycle can be chosen; for a new class (nil) every class. An empty name
      (no superclass) is among them in a model that is not boldified. The
      root class of a boldified model gets none: it has no superclass. }
    procedure GetSuperclassNames(AClass: TUMLClass; AList: TStrings);
    { Gives a class the values of a client's dialog, its superclass among
      them, which must be one GetSuperclassNames gives; a class needs a
      name }
    procedure ApplyClassValues(AClass: TUMLClass; const AValues: TModelEditorClassValues);
    { A new class with the values of a client's dialog, in the namespace of
      the selected class (the model when none is selected), selected in
      bdsClasses. Without values: NewClassValues. }
    function AddClass(const AValues: TModelEditorClassValues): TUMLClass; overload;
    function AddClass: TUMLClass; overload;
    { Deletes the selected class, when OnConfirmDelete says yes; its
      subclasses get its superclass. Raises for no class or the root class
      without asking. }
    procedure DeleteClass;
    { The values of an attribute for a client's dialog }
    function AttributeValues(AAttribute: TUMLAttribute): TModelEditorAttributeValues;
    { The values a new attribute of the selected class gets: a name no
      feature of the class has (NewAttribute ...), the type String,
      persistent as the class is }
    function NewAttributeValues: TModelEditorAttributeValues;
    { Gives an attribute the values of a client's dialog; an attribute needs
      a name }
    procedure ApplyAttributeValues(AAttribute: TUMLAttribute; const AValues: TModelEditorAttributeValues);
    { A new attribute of the selected class with the values of a client's
      dialog, selected in bdsAttributes. Without values: NewAttributeValues. }
    function AddAttribute(const AValues: TModelEditorAttributeValues): TUMLAttribute; overload;
    function AddAttribute: TUMLAttribute; overload;
    { Deletes the selected attribute, when OnConfirmDelete says yes. With
      ShowInherited it can be one of a superclass: the question names the
      class that declares it. }
    procedure DeleteAttribute;
    { The attribute types a client's attribute dialog offers: the model
      names of the type names the document uses (Bold's own, or a form's),
      sorted, without the abstract ones in angle brackets (<Default>,
      <Numeric>, <Moment>, <ValueSet>). A type that is not among them can
      still be typed. }
    procedure GetTypeNames(AList: TStrings);
    { The values of the association of a role (a row of bdsRoles), seen
      from the class that navigates it }
    function AssociationValues(ARole: TUMLAssociationEnd): TModelEditorAssociationValues;
    { The values a new association of the selected class gets: a name no
      association has (NewAssociation ...), the first other class by name
      (not the root class of a boldified model; the class itself when there
      is no other), roles named after the classes and unique among the
      members of the class that navigates them, 0..* to the other class and
      0..1 back, navigable both ways, no aggregation }
    function NewAssociationValues: TModelEditorAssociationValues;
    { The classes a client's association dialog offers as the other class:
      every class of the model, sorted }
    procedure GetClassNames(AList: TStrings);
    { Gives the association of a role the values of a client's dialog, both
      ends, and moves the role to the other class of the dialog. Both roles
      and the association need a name and the other class must exist;
      a refused value changes nothing. An association made derived is no
      longer persistent, as in Bold's model editor; one that is no longer
      derived is persistent when both its classes are. }
    procedure ApplyAssociationValues(ARole: TUMLAssociationEnd; const AValues: TModelEditorAssociationValues);
    { A new association of the selected class with the values of a client's
      dialog, in the namespace of the class, persistent when it is not
      derived and both classes are persistent; its role (the end at the
      other class) is selected in bdsRoles and returned. Without values:
      NewAssociationValues. }
    function AddAssociation(const AValues: TModelEditorAssociationValues): TUMLAssociationEnd; overload;
    function AddAssociation: TUMLAssociationEnd; overload;
    { Deletes the association of the selected role, with both its ends,
      when OnConfirmDelete says yes }
    procedure DeleteAssociation;
    { The values of a method (an operation) for a client's dialog. A
      parameter's keyword is var for kind inout, out for kind out, const for
      the tagged value IsConst, as Bold's model converter reads them; the
      return type is the parameter of kind return. A method without a kind
      has Common, as Bold reads it. }
    function MethodValues(AOperation: TUMLOperation): TModelEditorMethodValues;
    { The values a new method of the selected class gets: a name no feature
      of the class has (NewMethod ...), a public procedure without
      parameters, not a class method, of the kind Common }
    function NewMethodValues: TModelEditorMethodValues;
    { Gives a method the values of a client's dialog. A method and each of
      its parameters need a name, a parameter a type, a function a return
      type, and the kind must be one of GetMethodKinds; a refused value
      changes nothing. The parameters of the method take the dialog's in
      their order, so that values given back unchanged are no change. }
    procedure ApplyMethodValues(AOperation: TUMLOperation; const AValues: TModelEditorMethodValues);
    { A new method of the selected class with the values of a client's
      dialog, selected in bdsOperations. Without values: NewMethodValues. }
    function AddMethod(const AValues: TModelEditorMethodValues): TUMLOperation; overload;
    function AddMethod: TUMLOperation; overload;
    { Deletes the selected method, when OnConfirmDelete says yes. With
      ShowInherited it can be one of a superclass: the question names the
      class that declares it. }
    procedure DeleteMethod;
    { The types a client's method dialog offers for a parameter and for the
      return type, sorted: the Delphi names of the model's classes (TInvoice
      ...) and the Delphi types String, Integer, Int64, Boolean, Double,
      Currency, TDateTime and Variant. A type that is not among them can
      still be typed. }
    procedure GetMethodTypeNames(AList: TStrings);
    { The kinds of a method, as Bold's model editor lists them }
    procedure GetMethodKinds(AList: TStrings);
    { The context in which Bold's OCL editor checks a derivation or a
      constraint of the class AClassName, or of one of its members: the class
      in the document's SystemTypeInfo. nil when the model has no such class.
      It is of the model as it is now: a client asks again after a change.
      Raises when the model cannot be made into a type info. }
    function OclContext(const AClassName: string): TBoldElementTypeInfo;
    function SelectClass(AClass: TUMLClass): Boolean;
    function SelectAttribute(AAttribute: TUMLAttribute): Boolean;
    function SelectRole(ARole: TUMLAssociationEnd): Boolean;
    function CurrentClass: TUMLClass;
    function CurrentAttribute: TUMLAttribute;
    { The role selected in lhRoles; nil when none is }
    function CurrentRole: TUMLAssociationEnd;
    function SelectOperation(AOperation: TUMLOperation): Boolean;
    { The operation selected in lhOperations; nil when none is }
    function CurrentOperation: TUMLOperation;
    { The class a row of bdsAttributes or bdsOperations (a feature) or of
      bdsRoles (a role) belongs to, its Owner column: the class that declares
      the feature, the class that navigates the role. With ShowInherited it is
      a superclass of the selected class for an inherited row; a client's
      dialog edits the member there. }
    function OwnerName(AFeature: TUMLFeature): string; overload;
    function OwnerName(ARole: TUMLAssociationEnd): string; overload;
    { What the clients enable their commands by }
    function CanEditClass: Boolean;
    function CanEditAttribute: Boolean;
    function CanDeleteClass: Boolean;
    function CanAddAttribute: Boolean;
    function CanDeleteAttribute: Boolean;
    function CanAddAssociation: Boolean;
    function CanEditRole: Boolean;
    function CanDeleteAssociation: Boolean;
    function CanAddMethod: Boolean;
    function CanEditMethod: Boolean;
    function CanDeleteMethod: Boolean;

    { The consistency check (TBoldModelDocument.Validate): its findings are
      the rows of bdsViolations; the highest severity is returned }
    function Validate: TSeverity;
    { The result of the last check for a status line: the number of errors,
      warnings and hints, or that it found nothing; empty before the first
      check of a model }
    function ValidationSummary: string;
    { The finding selected in lhViolations; nil when none is }
    function CurrentViolation: TViolation;
    { Selects what the selected finding is about: a class in bdsClasses, an
      attribute in bdsClasses and bdsAttributes, the owner class of another
      feature, a role (association end) in bdsRoles of the class that
      navigates it, an operation in bdsOperations of its class. False when
      the finding is about something else, as the model, or about an element
      that is gone }
    function SelectViolationElement: Boolean;
    { What the selected finding is about, for the tab a client shows after
      SelectViolationElement; ekNone when no finding is selected or it is
      about something else }
    function ViolationElementKind: TModelEditorElementKind;

    { The file name of the model, or Untitled, with a * when modified }
    function DocumentName: string;
    { What a client's window title shows }
    function Title: string;
    function Modified: Boolean;
    property Document: TBoldModelDocument read FDocument;
    { Show inherited: bdsAttributes, bdsRoles and bdsOperations show the
      members of the selected class and of its superclasses up to the root,
      the root's first, with their Owner column visible. The selected row
      stays selected when it is still shown. Off for a new data module; it
      stays as it is when a model is made or opened. }
    property ShowInherited: Boolean read FShowInherited write SetShowInherited;
    { Set by the client: its question and its save dialog }
    property OnAskSave: TModelEditorAskSaveEvent read FOnAskSave write FOnAskSave;
    property OnChooseSaveFile: TModelEditorChooseFileEvent read FOnChooseSaveFile write FOnChooseSaveFile;
    { Set by the client: its yes or no question before a class, an
      attribute, an association or a method is deleted, which names what is
      deleted (BoldDraft has no undo). No deletes nothing. Without it they
      are deleted without a question. }
    property OnConfirmDelete: TModelEditorConfirmEvent read FOnConfirmDelete write FOnConfirmDelete;
  end;

const
  cModelEditorTitle = 'BoldDraft';
  { What a client's method dialog shows for a keyword and a visibility }
  cModelEditorParameterKeywords: array[TModelEditorParameterKeyword] of string = ('', 'const', 'var', 'out');
  cModelEditorVisibilities: array[TVisibilityKind] of string = ('private', 'protected', 'public');

resourcestring
  sBoldTypeNames = 'Bold''s type names';

{ The model file named on the command line: the first parameter that is not
  an option (one starting with - or /, as --selftest); empty when none }
function ModelFileFromCommandLine: string;
{ The form named on the command line by --typenames=<form>, for
  LoadTypeNames; empty when none }
function TypeNamesFileFromCommandLine: string;
{ An expression a client's dialog edits in a memo, as the dialog gives it
  back: AOriginal when the memo text AEdited differs from it only in its line
  breaks, which a memo gives in its platform's form, so that an expression
  nobody edited is no change; else AEdited }
function ModelEditorExpressionText(const AEdited, AOriginal: string): string;
{ What a client's dialog says under the empty derivation of a derived member
  AMemberName: it is derived in Delphi code, by the method the code generator
  declares for it (TMoldMember.ManuallyDerived) }
function ModelEditorDerivedInCodeNote(const AMemberName: string): string;
{ What the values of a method lack for TdmModelEditor.ApplyMethodValues and
  AddMethod, as the message they raise then: a name, the name or the type of
  a parameter, the return type of a function, a kind Bold has; empty when
  they lack nothing. A client's method dialog enables OK by it and shows
  it. }
function ModelEditorMethodValuesError(const AValues: TModelEditorMethodValues): string;
{ The parameters of a client's method dialog: a new one has no keyword, a
  name no parameter of AParameters has (NewParameter, NewParameter_1 ...) and
  the type String, as Bold's model editor gives a new parameter and a new
  attribute. ModelEditorMoveParameter moves the parameter AIndex one place up
  (ADelta -1) or down (1) and returns the index it has then, AIndex when it
  cannot move. }
function ModelEditorNewParameter(const AParameters: TModelEditorParameterValuesArray): TModelEditorParameterValues;
procedure ModelEditorDeleteParameter(var AParameters: TModelEditorParameterValuesArray; AIndex: Integer);
function ModelEditorMoveParameter(var AParameters: TModelEditorParameterValuesArray; AIndex, ADelta: Integer): Integer;
{ The item of AItems that completes the typed text ATyped in a box that
  takes a typed text (a type, a multiplicity): the first one, in the order
  of the list, that begins with ATyped ignoring case; empty when none does
  or nothing is typed. LCL's AutoComplete finds the same one; the FMX
  clients give the typed text its case, so that TComboEdit's own completion,
  which heeds case, finds it too. }
function ModelEditorCompletion(const ATyped: string; AItems: TStrings): string;

implementation

uses
  BoldDefs,
  BoldSystem,
  BoldSystemRT,
  BoldQueue,
  BoldDefaultTaggedValues,
  BoldTaggedValueSupport,
  BoldNameExpander,
  BoldTypeNameDictionary,
  BoldUMLModelSupport;

{%CLASSGROUP 'System.Classes.TPersistent'}

{$R *.dfm}

resourcestring
  sUntitled = 'Untitled';
  sNoClassSelected = 'No class is selected';
  sClassNeedsAName = 'A class needs a name';
  sNotASuperclass = '"%s" cannot be the superclass of %s';
  sNotASuperclassOfANewClass = '"%s" cannot be the superclass of a new class';
  sAttributeNeedsAName = 'An attribute needs a name';
  sAssociationNeedsAName = 'An association needs a name';
  sRoleNeedsAName = 'Both ends of an association need a role name';
  sNoSuchClass = 'The model has no class "%s"';
  sTheRootClass = 'The root class %s of a boldified model cannot be deleted';
  sNoFindings = 'Consistency check: no findings';
  sFindings = 'Consistency check: %d errors, %d warnings, %d hints';
  sDerivedInCode = 'Empty: derived in Delphi code, by _%s_DeriveAndSubscribe';
  sReturnType = 'Return type';
  sClassMethod = 'Class method';
  sReverseDerived = 'Reverse derived';
  sCannotOpenAtStart = 'The model %s could not be opened: %s';
  sDeleteClass = 'Delete the class %s?';
  sDeleteAttribute = 'Delete the attribute %s of the class %s?';
  sDeleteAssociation = 'Delete the association %s between %s and %s?';
  sMethodNeedsAName = 'A method needs a name';
  sParameterNeedsAName = 'Parameter %d of the method %s needs a name';
  sParameterNeedsAType = 'The parameter %s of the method %s needs a type';
  sFunctionNeedsAReturnType = 'The function %s needs a return type';
  sNotAMethodKind = 'The kind of a method is one of %s, not "%s"';
  sDeleteMethod = 'Delete the method %s of the class %s?';

const
  cNewClassName = 'NewClass';
  cNewAttributeName = 'NewAttribute';
  cNewAttributeType = 'String';
  cNewAssociationName = 'NewAssociation';
  cNewRoleMultiplicity = '0..*';
  cNewOwnRoleMultiplicity = '0..1';
  cNewMethodName = 'NewMethod';
  cNewParameterName = 'NewParameter';
  cNewParameterType = 'String';
  // The name Bold's model converter gives the parameter of kind return
  cReturnParameterName = 'return';
  // The tagged value Bold.IsClassMethod, which a .bld file may hold besides
  // the class method flag (Bold's Rose link wrote it); kept in step with it
  cIsClassMethodTag = 'IsClassMethod';
  // The Delphi types a client's method dialog offers besides the classes
  cMethodDelphiTypes: array[0..7] of string = ('String', 'Integer', 'Int64', 'Boolean', 'Double', 'Currency',
    'TDateTime', 'Variant');
  // The kind of a parameter for each keyword, as Bold's model converter
  // reads it: const is kind in with the tagged value IsConst
  cParameterKinds: array[TModelEditorParameterKeyword] of TBoldParameterDirectionKind = (pdIn, pdIn, pdInout, pdOut);
  // The expressions of the member handles: the selected class's own members
  // (as in the .dfm), and with ShowInherited also those of its superclasses,
  // the root's first. allFeature is the superclasses' allFeature, then the
  // class's feature; superclasses is the root first, the superclass last.
  cOwnAttributes = 'feature->filterOnType(UMLAttribute)';
  cAllAttributes = 'allFeature->filterOnType(UMLAttribute)';
  cOwnRoles = 'associationEnd.otherEnd->orderby(name)';
  cAllRoles = 'superclasses->including(self)->collect(associationEnd.otherEnd->orderby(name))';
  cOwnOperations = 'feature->filterOnType(UMLOperation)';
  cAllOperations = 'allFeature->filterOnType(UMLOperation)';
  cOwnerField = 'Owner';

{ ABase, or ABase_1, ABase_2 ... as TBoldUMLSupport.UniqueName numbers
  them: the first one that ATaken does not hold, compared without case }
function UniqueName(const ABase: string; ATaken: TStrings): string;
var
  i: Integer;
begin
  Result := ABase;
  i := 0;
  while ATaken.IndexOf(Result) >= 0 do
  begin
    Inc(i);
    Result := Format('%s_%d', [ABase, i]);
  end;
end;

{ The names of what AClass has under a name: its features and the roles it
  navigates }
procedure AddMemberNames(AClass: TUMLClass; ANames: TStrings);
var
  i: Integer;
begin
  for i := 0 to AClass.feature.Count - 1 do
    ANames.Add(AClass.feature[i].name);
  for i := 0 to AClass.associationEnd.Count - 1 do
    if Assigned(AClass.associationEnd[i].otherEnd) then
      ANames.Add(AClass.associationEnd[i].otherEnd.name);
end;

{ Sets a Bold tagged value only when it changes, so that values a dialog
  gives back unchanged are no change of the model. SetBoldTV adds the tagged
  value when the element does not have it, also for the empty value it
  already reads as. }
procedure SetBoldTaggedValue(AElement: TUMLModelElement; const ATag, AValue: string);
begin
  if AElement.GetBoldTV(ATag) <> AValue then
    AElement.SetBoldTV(ATag, AValue);
end;

function EndValues(AEnd: TUMLAssociationEnd): TModelEditorAssociationEndValues;
begin
  Result.RoleName := AEnd.name;
  Result.Multiplicity := AEnd.multiplicity;
  Result.Navigable := AEnd.isNavigable;
  Result.Aggregation := AEnd.aggregation;
  Result.DerivationOCL := AEnd.GetBoldTV(TAG_DERIVATIONOCL);
end;

procedure SetEndValues(AEnd: TUMLAssociationEnd; const AValues: TModelEditorAssociationEndValues);
begin
  AEnd.name := AValues.RoleName;
  AEnd.multiplicity := AValues.Multiplicity;
  AEnd.isNavigable := AValues.Navigable;
  if AEnd.aggregation <> AValues.Aggregation then
    AEnd.aggregation := AValues.Aggregation;
  SetBoldTaggedValue(AEnd, TAG_DERIVATIONOCL, AValues.DerivationOCL);
end;

{ The name of a class's superclass, empty when it has none }
function SuperclassName(AClass: TUMLClass): string;
begin
  if Assigned(AClass.superclass) then
    Result := AClass.superclass.name
  else
    Result := '';
end;

function BooleanText(AValue: Boolean): string;
begin
  if AValue then
    Result := TV_TRUE
  else
    Result := TV_FALSE;
end;

{ The keyword of a parameter that is not the return type }
function ParameterKeyword(AParameter: TUMLParameter): TModelEditorParameterKeyword;
begin
  case AParameter.kind of
    pdInout: Result := pkVar;
    pdOut: Result := pkOut;
  else
    if SameText(AParameter.GetBoldTV(TAG_ISCONST), TV_TRUE) then
      Result := pkConst
    else
      Result := pkNone;
  end;
end;

{ Gives a parameter the values of a row of a client's parameter grid; only
  what differs is set, so that values given back unchanged are no change }
procedure SetParameterValues(AParameter: TUMLParameter; const AValues: TModelEditorParameterValues);
begin
  if AParameter.name <> AValues.Name then
    AParameter.name := AValues.Name;
  if AParameter.typeName <> AValues.TypeName then
    AParameter.typeName := AValues.TypeName;
  if AParameter.kind <> cParameterKinds[AValues.Keyword] then
    AParameter.kind := cParameterKinds[AValues.Keyword];
  if SameText(AParameter.GetBoldTV(TAG_ISCONST), TV_TRUE) <> (AValues.Keyword = pkConst) then
    AParameter.SetBoldTV(TAG_ISCONST, BooleanText(AValues.Keyword = pkConst));
end;

{ A new parameter of AOperation, after its others, as Bold's model editor
  makes one }
function NewParameter(AOperation: TUMLOperation): TUMLParameter;
begin
  Result := TUMLParameter.Create(AOperation.BoldSystem);
  TBoldUMLSupport.EnsureBoldTaggedValues(Result);
  Result.behavioralFeature := AOperation;
end;

function ModelFileFromCommandLine: string;
var
  i: Integer;
  Param: string;
begin
  Result := '';
  for i := 1 to ParamCount do
  begin
    Param := ParamStr(i);
    if (Param <> '') and (Param[1] <> '-') {$IFDEF MSWINDOWS}and (Param[1] <> '/'){$ENDIF} then
      Exit(ExpandFileName(Param));
  end;
end;

function ModelEditorDerivedInCodeNote(const AMemberName: string): string;
begin
  Result := Format(sDerivedInCode, [AMemberName]);
end;

function ModelEditorExpressionText(const AEdited, AOriginal: string): string;
begin
  if AdjustLineBreaks(AEdited, tlbsCRLF) = AdjustLineBreaks(AOriginal, tlbsCRLF) then
    Result := AOriginal
  else
    Result := AEdited;
end;

function ModelEditorMethodValuesError(const AValues: TModelEditorMethodValues): string;
var
  Kinds: TStringList;
  i: Integer;
begin
  if Trim(AValues.Name) = '' then
    Exit(sMethodNeedsAName);
  for i := 0 to High(AValues.Parameters) do
  begin
    if Trim(AValues.Parameters[i].Name) = '' then
      Exit(Format(sParameterNeedsAName, [i + 1, AValues.Name]));
    if Trim(AValues.Parameters[i].TypeName) = '' then
      Exit(Format(sParameterNeedsAType, [AValues.Parameters[i].Name, AValues.Name]));
  end;
  if AValues.IsFunction and (Trim(AValues.ReturnType) = '') then
    Exit(Format(sFunctionNeedsAReturnType, [AValues.Name]));
  Kinds := TStringList.Create;
  try
    Kinds.CaseSensitive := True;
    TBoldTaggedValueSupport.AddDelphiFunctionTypes(Kinds);
    if Kinds.IndexOf(AValues.Kind) < 0 then
      Exit(Format(sNotAMethodKind, [StringReplace(Kinds.CommaText, ',', ', ', [rfReplaceAll]), AValues.Kind]));
  finally
    Kinds.Free;
  end;
  Result := '';
end;

function ModelEditorNewParameter(const AParameters: TModelEditorParameterValuesArray): TModelEditorParameterValues;
var
  Taken: TStringList;
  i: Integer;
begin
  Taken := TStringList.Create;
  try
    Taken.CaseSensitive := False;
    for i := 0 to High(AParameters) do
      Taken.Add(AParameters[i].Name);
    Result.Name := UniqueName(cNewParameterName, Taken);
  finally
    Taken.Free;
  end;
  Result.Keyword := pkNone;
  Result.TypeName := cNewParameterType;
end;

procedure ModelEditorDeleteParameter(var AParameters: TModelEditorParameterValuesArray; AIndex: Integer);
var
  i: Integer;
begin
  if (AIndex < 0) or (AIndex > High(AParameters)) then
    Exit;
  for i := AIndex to High(AParameters) - 1 do
    AParameters[i] := AParameters[i + 1];
  SetLength(AParameters, Length(AParameters) - 1);
end;

function ModelEditorMoveParameter(var AParameters: TModelEditorParameterValuesArray; AIndex, ADelta: Integer): Integer;
var
  Parameter: TModelEditorParameterValues;
begin
  Result := AIndex + ADelta;
  if (AIndex < 0) or (AIndex > High(AParameters)) or (Result < 0) or (Result > High(AParameters)) then
    Exit(AIndex);
  Parameter := AParameters[AIndex];
  AParameters[AIndex] := AParameters[Result];
  AParameters[Result] := Parameter;
end;

function ModelEditorCompletion(const ATyped: string; AItems: TStrings): string;
var
  i: Integer;
begin
  Result := '';
  if ATyped = '' then
    Exit;
  for i := 0 to AItems.Count - 1 do
    if SameText(Copy(AItems[i], 1, Length(ATyped)), ATyped) then
      Exit(AItems[i]);
end;

function TypeNamesFileFromCommandLine: string;
const
  cOption = '--typenames=';
var
  i: Integer;
  Param: string;
begin
  Result := '';
  for i := 1 to ParamCount do
  begin
    Param := ParamStr(i);
    if SameText(Copy(Param, 1, Length(cOption)), cOption) then
      Exit(ExpandFileName(Copy(Param, Length(cOption) + 1, MaxInt)));
  end;
end;

{ TdmModelEditor }

constructor TdmModelEditor.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FDocument := TBoldModelDocument.Create;
  Connect;
end;

destructor TdmModelEditor.Destroy;
begin
  // Each component before what it refers to: the datasets, the handles,
  // then the document with the model's object space
  if Assigned(FDocument) then
    Disconnect;
  FreeAndNil(bdsViolations);
  FreeAndNil(lhViolations);
  FreeAndNil(bdsRoles);
  FreeAndNil(lhRoles);
  FreeAndNil(bdsAttributes);
  FreeAndNil(bdsClasses);
  FreeAndNil(lhAttributes);
  FreeAndNil(lhClasses);
  FreeAndNil(rhModel);
  FreeAndNil(FDocument);
  inherited;
end;

procedure TdmModelEditor.Connect;
var
  Model: TUMLModel;
  i: Integer;
begin
  Model := FDocument.UMLModel;
  for i := 0 to ComponentCount - 1 do
    if Components[i] is TBoldNonSystemHandle then
      TBoldNonSystemHandle(Components[i]).StaticSystemHandle := FDocument.Model.SystemHandle;
  rhModel.Value := Model;
  bdsClasses.Open;
  bdsAttributes.Open;
  bdsRoles.Open;
  bdsOperations.Open;
  bdsViolations.Open;
  // Shown, not edited: the clients edit classes, attributes and associations
  // in a dialog
  for i := 0 to bdsClasses.FieldCount - 1 do
    bdsClasses.Fields[i].ReadOnly := True;
  for i := 0 to bdsAttributes.FieldCount - 1 do
    bdsAttributes.Fields[i].ReadOnly := True;
  for i := 0 to bdsRoles.FieldCount - 1 do
    bdsRoles.Fields[i].ReadOnly := True;
  for i := 0 to bdsOperations.FieldCount - 1 do
    bdsOperations.Fields[i].ReadOnly := True;
  // The titles of a grid that shows the dataset's own columns
  bdsOperations.FieldByName('ReturnType').DisplayLabel := sReturnType;
  bdsOperations.FieldByName('ClassMethod').DisplayLabel := sClassMethod;
  bdsAttributes.FieldByName('ReverseDerived').DisplayLabel := sReverseDerived;
  for i := 0 to bdsViolations.FieldCount - 1 do
    bdsViolations.Fields[i].ReadOnly := True;
  // The fields are made anew by Open
  ShowOwnerColumns;
  FValidated := False;
end;

procedure TdmModelEditor.ShowOwnerColumns;
begin
  bdsAttributes.FieldByName(cOwnerField).Visible := FShowInherited;
  bdsRoles.FieldByName(cOwnerField).Visible := FShowInherited;
  bdsOperations.FieldByName(cOwnerField).Visible := FShowInherited;
end;

procedure TdmModelEditor.SetShowInherited(AValue: Boolean);
var
  Attribute: TUMLAttribute;
  Role: TUMLAssociationEnd;
  Operation: TUMLOperation;
begin
  if AValue = FShowInherited then
    Exit;
  Attribute := CurrentAttribute;
  Role := CurrentRole;
  Operation := CurrentOperation;
  FShowInherited := AValue;
  if AValue then
  begin
    lhAttributes.Expression := cAllAttributes;
    lhRoles.Expression := cAllRoles;
    lhOperations.Expression := cAllOperations;
  end
  else
  begin
    lhAttributes.Expression := cOwnAttributes;
    lhRoles.Expression := cOwnRoles;
    lhOperations.Expression := cOwnOperations;
  end;
  ShowOwnerColumns;
  Refresh;
  // Each row that is still shown stays selected; the others are not shown
  SelectAttribute(Attribute);
  SelectRole(Role);
  SelectOperation(Operation);
end;

procedure TdmModelEditor.Disconnect;
var
  i: Integer;
begin
  CancelEdits;
  bdsViolations.Close;
  bdsOperations.Close;
  bdsRoles.Close;
  bdsAttributes.Close;
  bdsClasses.Close;
  rhModel.Value := nil;
  for i := 0 to ComponentCount - 1 do
    if Components[i] is TBoldNonSystemHandle then
      TBoldNonSystemHandle(Components[i]).StaticSystemHandle := nil;
end;

procedure TdmModelEditor.Refresh;
begin
  TBoldQueueable.DisplayAll;
end;

procedure TdmModelEditor.PostEdits;
begin
  if bdsAttributes.State in dsEditModes then
    bdsAttributes.Post;
  if bdsClasses.State in dsEditModes then
    bdsClasses.Post;
end;

procedure TdmModelEditor.CancelEdits;
begin
  if bdsAttributes.State in dsEditModes then
    bdsAttributes.Cancel;
  if bdsClasses.State in dsEditModes then
    bdsClasses.Cancel;
end;

procedure TdmModelEditor.NewModel;
begin
  Disconnect;
  FDocument.NewModel;
  Connect;
end;

procedure TdmModelEditor.Open(const AFileName: string);
begin
  Disconnect;
  try
    FDocument.Open(AFileName);
  finally
    // The model before is gone when the file could not be read; the
    // document has an empty one then
    Connect;
  end;
end;

procedure TdmModelEditor.OpenAtStart(const AFileName: string);
begin
  try
    Open(AFileName);
  except
    on E: Exception do
    begin
      // For the global handler, which logs it with its call stack and shows
      // it: the message says which model it was
      E.Message := Format(sCannotOpenAtStart, [AFileName, E.Message]);
      raise;
    end;
  end;
end;

procedure TdmModelEditor.Save;
begin
  PostEdits;
  FDocument.Save;
end;

procedure TdmModelEditor.SaveAs(const AFileName: string);
begin
  PostEdits;
  FDocument.SaveAs(AFileName);
end;

procedure TdmModelEditor.GenerateCode(const AFolder: string);
begin
  PostEdits;
  FDocument.GenerateCode(AFolder);
end;

function TdmModelEditor.DefaultCodeFolder: string;
begin
  if FDocument.FileName <> '' then
    Result := ExtractFilePath(FDocument.FileName)
  else
    Result := GetCurrentDir;
end;

procedure TdmModelEditor.LoadTypeNames(const AFormFile: string);
begin
  FDocument.LoadTypeNames(AFormFile);
end;

function TdmModelEditor.TypeNamesName: string;
begin
  if FDocument.TypeNamesFile <> '' then
    Result := ExtractFileName(FDocument.TypeNamesFile)
  else
    Result := sBoldTypeNames;
end;

function TdmModelEditor.CloseModel: Boolean;
begin
  Result := True;
  if not Modified or not Assigned(FOnAskSave) then
    Exit;
  case FOnAskSave(DocumentName) of
    saSave: Result := SaveModel;
    saDiscard: CancelEdits;
    saCancel: Result := False;
  end;
end;

function TdmModelEditor.SaveModel: Boolean;
begin
  if FDocument.FileName = '' then
    Exit(SaveModelAs);
  Save;
  Result := True;
end;

function TdmModelEditor.SaveModelAs: Boolean;
var
  FileName: string;
begin
  FileName := FDocument.FileName;
  Result := Assigned(FOnChooseSaveFile) and FOnChooseSaveFile(FileName) and (FileName <> '');
  if Result then
    SaveAs(FileName);
end;

function TdmModelEditor.SelectRow(ADataSet: TBoldDataSet; AElement: TBoldElement): Boolean;
var
  Index: Integer;
begin
  Result := False;
  if not ADataSet.Active or not Assigned(AElement) then
    Exit;
  Refresh;
  // Both must be on the element: a Bold grid moves only the handle, and a
  // list that is ordered again moves the element away from the dataset's row
  if (ADataSet.BoldHandle.CurrentElement = AElement) and (ADataSet.ActiveBoldElement = AElement) then
    Exit(True);
  Index := ADataSet.BoldHandle.List.IndexOf(AElement);
  if Index < 0 then
    Exit;
  // Through the dataset, which moves the handle as it scrolls, so that a grid
  // on the dataset follows too
  ADataSet.First;
  ADataSet.MoveBy(Index);
  Refresh;
  Result := ADataSet.BoldHandle.CurrentElement = AElement;
end;

function TdmModelEditor.CurrentElementOf(AHandle: TBoldListHandle): TBoldElement;
begin
  if Assigned(rhModel.Value) then
    Result := AHandle.CurrentElement
  else
    Result := nil;
end;

function TdmModelEditor.SelectClass(AClass: TUMLClass): Boolean;
begin
  Result := SelectRow(bdsClasses, AClass);
end;

function TdmModelEditor.SelectAttribute(AAttribute: TUMLAttribute): Boolean;
begin
  Result := SelectRow(bdsAttributes, AAttribute);
end;

function TdmModelEditor.SelectRole(ARole: TUMLAssociationEnd): Boolean;
begin
  Result := SelectRow(bdsRoles, ARole);
end;

function TdmModelEditor.CurrentRole: TUMLAssociationEnd;
begin
  if CurrentElementOf(lhRoles) is TUMLAssociationEnd then
    Result := TUMLAssociationEnd(CurrentElementOf(lhRoles))
  else
    Result := nil;
end;

function TdmModelEditor.SelectOperation(AOperation: TUMLOperation): Boolean;
begin
  Result := SelectRow(bdsOperations, AOperation);
end;

function TdmModelEditor.CurrentOperation: TUMLOperation;
begin
  if CurrentElementOf(lhOperations) is TUMLOperation then
    Result := TUMLOperation(CurrentElementOf(lhOperations))
  else
    Result := nil;
end;

function TdmModelEditor.OwnerName(AFeature: TUMLFeature): string;
begin
  if Assigned(AFeature) and Assigned(AFeature.owner) then
    Result := AFeature.owner.name
  else
    Result := '';
end;

function TdmModelEditor.OwnerName(ARole: TUMLAssociationEnd): string;
begin
  if Assigned(ARole) and Assigned(ARole.otherEnd) and Assigned(ARole.otherEnd.type_) then
    Result := ARole.otherEnd.type_.name
  else
    Result := '';
end;

function TdmModelEditor.CurrentClass: TUMLClass;
begin
  if CurrentElementOf(lhClasses) is TUMLClass then
    Result := TUMLClass(CurrentElementOf(lhClasses))
  else
    Result := nil;
end;

function TdmModelEditor.CurrentAttribute: TUMLAttribute;
begin
  if CurrentElementOf(lhAttributes) is TUMLAttribute then
    Result := TUMLAttribute(CurrentElementOf(lhAttributes))
  else
    Result := nil;
end;

function TdmModelEditor.RequiredClass: TUMLClass;
begin
  Result := CurrentClass;
  if not Assigned(Result) then
    raise EBoldModelEditor.Create(sNoClassSelected);
end;

function TdmModelEditor.ClassValues(AClass: TUMLClass): TModelEditorClassValues;
begin
  Result.Name := AClass.name;
  Result.Superclass := SuperclassName(AClass);
  Result.Persistent := AClass.persistent;
  Result.Abstract := AClass.isAbstract;
end;

function TdmModelEditor.NewClassValues: TModelEditorClassValues;
var
  Model: TUMLModel;
  Taken: TStringList;
  i: Integer;
begin
  Model := FDocument.UMLModel;
  Taken := TStringList.Create;
  try
    Taken.CaseSensitive := False;
    for i := 0 to Model.Classes.Count - 1 do
      Taken.Add(Model.Classes[i].name);
    Result.Name := UniqueName(cNewClassName, Taken);
  finally
    Taken.Free;
  end;
  if TBoldUMLBoldify.IsBoldified(Model) then
    Result.Superclass := TBoldUMLBoldify.GetRootClass(Model).name
  else
    Result.Superclass := '';
  Result.Persistent := True;
  Result.Abstract := False;
end;

function TdmModelEditor.ClassNamed(const AName: string): TUMLClass;
var
  Model: TUMLModel;
  i: Integer;
begin
  Model := FDocument.UMLModel;
  for i := 0 to Model.Classes.Count - 1 do
    if SameText(Model.Classes[i].name, AName) then
      Exit(Model.Classes[i]);
  Result := nil;
end;

procedure TdmModelEditor.GetSuperclassNames(AClass: TUMLClass; AList: TStrings);
var
  Model: TUMLModel;
  Excluded: TList;
  Names: TStringList;
  i: Integer;

  procedure Exclude(AClassifier: TUMLClassifier);
  var
    j: Integer;
  begin
    if Excluded.IndexOf(AClassifier) >= 0 then
      Exit;
    Excluded.Add(AClassifier);
    for j := 0 to AClassifier.subclasses.Count - 1 do
      Exclude(AClassifier.subclasses[j]);
  end;

begin
  AList.Clear;
  if IsRootClass(AClass) then
    Exit;
  Model := FDocument.UMLModel;
  Excluded := TList.Create;
  Names := TStringList.Create;
  try
    if Assigned(AClass) then
      Exclude(AClass);
    Names.Sorted := True;
    Names.Duplicates := dupIgnore;
    Names.CaseSensitive := False;
    if not TBoldUMLBoldify.IsBoldified(Model) then
      Names.Add('');
    for i := 0 to Model.Classes.Count - 1 do
      if Excluded.IndexOf(Model.Classes[i]) < 0 then
        Names.Add(Model.Classes[i].name);
    AList.Assign(Names);
  finally
    Names.Free;
    Excluded.Free;
  end;
end;

procedure TdmModelEditor.CheckSuperclass(AClass: TUMLClass; const AName: string);
var
  Names: TStringList;
begin
  Names := TStringList.Create;
  try
    Names.CaseSensitive := False;
    GetSuperclassNames(AClass, Names);
    if Names.IndexOf(AName) < 0 then
    begin
      if Assigned(AClass) then
        raise EBoldModelEditor.CreateFmt(sNotASuperclass, [AName, AClass.name]);
      raise EBoldModelEditor.CreateFmt(sNotASuperclassOfANewClass, [AName]);
    end;
  finally
    Names.Free;
  end;
end;

procedure TdmModelEditor.SetClassValues(AClass: TUMLClass; const AValues: TModelEditorClassValues);
begin
  AClass.name := AValues.Name;
  AClass.persistent := AValues.Persistent;
  AClass.isAbstract := AValues.Abstract;
  if not SameText(SuperclassName(AClass), AValues.Superclass) then
  begin
    if AValues.Superclass = '' then
      AClass.SetFirstParent(nil)
    else
      AClass.SetFirstParent(ClassNamed(AValues.Superclass));
  end;
end;

procedure TdmModelEditor.ApplyClassValues(AClass: TUMLClass; const AValues: TModelEditorClassValues);
begin
  if Trim(AValues.Name) = '' then
    raise EBoldModelEditor.Create(sClassNeedsAName);
  // Checked before anything changes, so a refused value changes nothing
  if not SameText(SuperclassName(AClass), AValues.Superclass) then
    CheckSuperclass(AClass, AValues.Superclass);
  SetClassValues(AClass, AValues);
  Refresh;
end;

function TdmModelEditor.AddClass(const AValues: TModelEditorClassValues): TUMLClass;
var
  Model: TUMLModel;
  Namespace: TUMLNamespace;
begin
  if Trim(AValues.Name) = '' then
    raise EBoldModelEditor.Create(sClassNeedsAName);
  CheckSuperclass(nil, AValues.Superclass);
  PostEdits;
  Model := FDocument.UMLModel;
  Namespace := Model;
  if (CurrentClass <> nil) and Assigned(CurrentClass.namespace_) then
    Namespace := CurrentClass.namespace_;
  // As Bold's model editor makes a new class; SetClassValues gives it the
  // superclass of the dialog
  Result := TUMLClass.Create(Model.BoldSystem);
  TBoldUMLSupport.EnsureBoldTaggedValues(Result);
  Result.namespace_ := Namespace;
  SetClassValues(Result, AValues);
  SelectClass(Result);
end;

function TdmModelEditor.AddClass: TUMLClass;
begin
  Result := AddClass(NewClassValues);
end;

function TdmModelEditor.IsRootClass(AClass: TUMLClass): Boolean;
var
  Model: TUMLModel;
begin
  Model := FDocument.UMLModel;
  Result := Assigned(AClass) and TBoldUMLBoldify.IsBoldified(Model) and
    (TBoldUMLBoldify.GetRootClass(Model) = AClass);
end;

function TdmModelEditor.CanEditClass: Boolean;
begin
  Result := CurrentClass <> nil;
end;

function TdmModelEditor.CanEditAttribute: Boolean;
begin
  Result := CurrentAttribute <> nil;
end;

function TdmModelEditor.CanDeleteClass: Boolean;
begin
  Result := (CurrentClass <> nil) and not IsRootClass(CurrentClass);
end;

function TdmModelEditor.CanAddAttribute: Boolean;
begin
  Result := CurrentClass <> nil;
end;

function TdmModelEditor.CanDeleteAttribute: Boolean;
begin
  Result := CurrentAttribute <> nil;
end;

function TdmModelEditor.CanAddAssociation: Boolean;
begin
  Result := CurrentClass <> nil;
end;

function TdmModelEditor.CanEditRole: Boolean;
begin
  Result := CurrentRole <> nil;
end;

function TdmModelEditor.CanDeleteAssociation: Boolean;
begin
  Result := CurrentRole <> nil;
end;

function TdmModelEditor.CanAddMethod: Boolean;
begin
  Result := CurrentClass <> nil;
end;

function TdmModelEditor.CanEditMethod: Boolean;
begin
  Result := CurrentOperation <> nil;
end;

function TdmModelEditor.CanDeleteMethod: Boolean;
begin
  Result := CurrentOperation <> nil;
end;

function TdmModelEditor.ConfirmDelete(const AQuestion: string): Boolean;
begin
  Result := not Assigned(FOnConfirmDelete) or FOnConfirmDelete(AQuestion);
end;

procedure TdmModelEditor.DeleteClass;
var
  AClass: TUMLClass;
begin
  AClass := CurrentClass;
  if not Assigned(AClass) then
    raise EBoldModelEditor.Create(sNoClassSelected);
  if IsRootClass(AClass) then
    raise EBoldModelEditor.CreateFmt(sTheRootClass, [AClass.name]);
  if not ConfirmDelete(Format(sDeleteClass, [AClass.name])) then
    Exit;
  CancelEdits;
  TBoldUMLSupport.RelinkSpecializations(AClass);
  AClass.Delete;
  Refresh;
end;

function TdmModelEditor.AttributeValues(AAttribute: TUMLAttribute): TModelEditorAttributeValues;
begin
  Result.Name := AAttribute.name;
  Result.TypeName := AAttribute.typeName;
  Result.Persistent := AAttribute.persistent;
  Result.Derived := AAttribute.derived;
  Result.DerivationOCL := AAttribute.GetBoldTV(TAG_DERIVATIONOCL);
end;

function TdmModelEditor.NewAttributeValues: TModelEditorAttributeValues;
var
  AClass: TUMLClass;
  Taken: TStringList;
  i: Integer;
begin
  AClass := RequiredClass;
  Taken := TStringList.Create;
  try
    Taken.CaseSensitive := False;
    for i := 0 to AClass.feature.Count - 1 do
      Taken.Add(AClass.feature[i].name);
    Result.Name := UniqueName(cNewAttributeName, Taken);
  finally
    Taken.Free;
  end;
  Result.TypeName := cNewAttributeType;
  Result.Persistent := AClass.persistent;
  Result.Derived := False;
  Result.DerivationOCL := '';
end;

procedure TdmModelEditor.SetAttributeValues(AAttribute: TUMLAttribute; const AValues: TModelEditorAttributeValues);
begin
  AAttribute.name := AValues.Name;
  AAttribute.typeName := AValues.TypeName;
  AAttribute.persistent := AValues.Persistent;
  AAttribute.derived := AValues.Derived;
  SetBoldTaggedValue(AAttribute, TAG_DERIVATIONOCL, AValues.DerivationOCL);
end;

procedure TdmModelEditor.ApplyAttributeValues(AAttribute: TUMLAttribute; const AValues: TModelEditorAttributeValues);
begin
  if Trim(AValues.Name) = '' then
    raise EBoldModelEditor.Create(sAttributeNeedsAName);
  SetAttributeValues(AAttribute, AValues);
  Refresh;
end;

function TdmModelEditor.AddAttribute(const AValues: TModelEditorAttributeValues): TUMLAttribute;
var
  AClass: TUMLClass;
begin
  if Trim(AValues.Name) = '' then
    raise EBoldModelEditor.Create(sAttributeNeedsAName);
  PostEdits;
  AClass := RequiredClass;
  // As Bold's model editor makes a new attribute
  Result := TUMLAttribute.Create(AClass.BoldSystem);
  TBoldUMLSupport.EnsureBoldTaggedValues(Result);
  Result.owner := AClass;
  SetAttributeValues(Result, AValues);
  SelectAttribute(Result);
end;

function TdmModelEditor.AddAttribute: TUMLAttribute;
begin
  Result := AddAttribute(NewAttributeValues);
end;

procedure TdmModelEditor.GetTypeNames(AList: TStrings);
var
  Dictionary: TBoldTypeNameDictionary;
  Names: TStringList;
  i: Integer;
begin
  Names := TStringList.Create;
  try
    Names.Sorted := True;
    Names.Duplicates := dupIgnore;
    Names.CaseSensitive := False;
    Dictionary := FDocument.Model.TypeNameDictionary;
    for i := 0 to Dictionary.Count - 1 do
      if (Dictionary.Mapping[i].ModelName <> '') and (Dictionary.Mapping[i].ModelName[1] <> '<') then
        Names.Add(Dictionary.Mapping[i].ModelName);
    AList.Assign(Names);
  finally
    Names.Free;
  end;
end;

procedure TdmModelEditor.DeleteAttribute;
var
  Attribute: TUMLAttribute;
begin
  Attribute := CurrentAttribute;
  if not Assigned(Attribute) then
    Exit;
  if not ConfirmDelete(Format(sDeleteAttribute, [Attribute.name, OwnerName(Attribute)])) then
    Exit;
  CancelEdits;
  Attribute.Delete;
  Refresh;
end;

function TdmModelEditor.AssociationValues(ARole: TUMLAssociationEnd): TModelEditorAssociationValues;
begin
  Result.Name := ARole.association.name;
  if Assigned(ARole.type_) then
    Result.OtherClass := ARole.type_.name
  else
    Result.OtherClass := '';
  Result.Derived := ARole.association.derived;
  Result.Other := EndValues(ARole);
  Result.Own := EndValues(ARole.otherEnd);
end;

function TdmModelEditor.NewAssociationValues: TModelEditorAssociationValues;
var
  AClass: TUMLClass;
  Model: TUMLModel;
  Names: TStringList;
  i: Integer;
begin
  AClass := RequiredClass;
  Model := FDocument.UMLModel;
  Names := TStringList.Create;
  try
    Names.CaseSensitive := False;
    for i := 0 to Model.associations.Count - 1 do
      Names.Add(Model.associations[i].name);
    Result.Name := UniqueName(cNewAssociationName, Names);
    Names.Clear;
    GetClassNames(Names);
    Result.OtherClass := AClass.name;
    for i := 0 to Names.Count - 1 do
      if not SameText(Names[i], AClass.name) and not IsRootClass(ClassNamed(Names[i])) then
      begin
        Result.OtherClass := Names[i];
        Break;
      end;
    Names.Clear;
    AddMemberNames(AClass, Names);
    Result.Other.RoleName := UniqueName(Result.OtherClass, Names);
    Names.Clear;
    AddMemberNames(ClassNamed(Result.OtherClass), Names);
    Result.Own.RoleName := UniqueName(AClass.name, Names);
  finally
    Names.Free;
  end;
  Result.Derived := False;
  Result.Other.Multiplicity := cNewRoleMultiplicity;
  Result.Other.Navigable := True;
  Result.Other.Aggregation := akNone;
  Result.Other.DerivationOCL := '';
  Result.Own.Multiplicity := cNewOwnRoleMultiplicity;
  Result.Own.Navigable := True;
  Result.Own.Aggregation := akNone;
  Result.Own.DerivationOCL := '';
end;

procedure TdmModelEditor.GetClassNames(AList: TStrings);
var
  Model: TUMLModel;
  Names: TStringList;
  i: Integer;
begin
  Model := FDocument.UMLModel;
  Names := TStringList.Create;
  try
    Names.CaseSensitive := False;
    for i := 0 to Model.classes.Count - 1 do
      Names.Add(Model.classes[i].name);
    Names.Sort;
    AList.Assign(Names);
  finally
    Names.Free;
  end;
end;

procedure TdmModelEditor.CheckAssociationValues(const AValues: TModelEditorAssociationValues);
begin
  if Trim(AValues.Name) = '' then
    raise EBoldModelEditor.Create(sAssociationNeedsAName);
  if (Trim(AValues.Other.RoleName) = '') or (Trim(AValues.Own.RoleName) = '') then
    raise EBoldModelEditor.Create(sRoleNeedsAName);
  if ClassNamed(AValues.OtherClass) = nil then
    raise EBoldModelEditor.CreateFmt(sNoSuchClass, [AValues.OtherClass]);
end;

procedure TdmModelEditor.ApplyAssociationValues(ARole: TUMLAssociationEnd; const AValues: TModelEditorAssociationValues);
var
  OtherClass: TUMLClass;
  Association: TUMLAssociation;
begin
  // Checked before anything changes, so a refused value changes nothing
  CheckAssociationValues(AValues);
  OtherClass := ClassNamed(AValues.OtherClass);
  Association := ARole.association;
  Association.name := AValues.Name;
  if Association.derived <> AValues.Derived then
  begin
    Association.derived := AValues.Derived;
    // As Bold's model editor does: derived is not persistent. It keeps an
    // association that is no longer derived transient; here it becomes
    // persistent again as a new one is, there being no Persistent to set.
    Association.persistent := not AValues.Derived and
      Assigned(ARole.otherEnd.type_) and ARole.otherEnd.type_.persistent and OtherClass.persistent;
  end;
  SetEndValues(ARole, AValues.Other);
  SetEndValues(ARole.otherEnd, AValues.Own);
  if ARole.type_ <> OtherClass then
    ARole.type_ := OtherClass;
  // The roles are ordered by name: the row of the role may have moved
  SelectRole(ARole);
end;

function TdmModelEditor.AddAssociation(const AValues: TModelEditorAssociationValues): TUMLAssociationEnd;
var
  Model: TUMLModel;
  AClass, OtherClass: TUMLClass;
  Namespace: TUMLNamespace;
  Association: TUMLAssociation;
  OwnEnd: TUMLAssociationEnd;
begin
  CheckAssociationValues(AValues);
  PostEdits;
  AClass := RequiredClass;
  OtherClass := ClassNamed(AValues.OtherClass);
  Model := FDocument.UMLModel;
  Namespace := Model;
  if Assigned(AClass.namespace_) then
    Namespace := AClass.namespace_;
  // As Bold's model editor makes a new association, with both ends
  Association := TUMLAssociation.Create(Model.BoldSystem);
  TBoldUMLSupport.EnsureBoldTaggedValues(Association);
  Association.namespace_ := Namespace;
  Association.name := AValues.Name;
  Association.derived := AValues.Derived;
  Association.persistent := not AValues.Derived and AClass.persistent and OtherClass.persistent;
  OwnEnd := TUMLAssociationEnd.Create(Model.BoldSystem);
  TBoldUMLSupport.EnsureBoldTaggedValues(OwnEnd);
  OwnEnd.association := Association;
  OwnEnd.type_ := AClass;
  SetEndValues(OwnEnd, AValues.Own);
  Result := TUMLAssociationEnd.Create(Model.BoldSystem);
  TBoldUMLSupport.EnsureBoldTaggedValues(Result);
  Result.association := Association;
  Result.type_ := OtherClass;
  SetEndValues(Result, AValues.Other);
  SelectRole(Result);
end;

function TdmModelEditor.AddAssociation: TUMLAssociationEnd;
begin
  Result := AddAssociation(NewAssociationValues);
end;

procedure TdmModelEditor.DeleteAssociation;
var
  Role: TUMLAssociationEnd;
  Association: TUMLAssociation;
  OtherClass: string;
  i: Integer;
begin
  Role := CurrentRole;
  if not Assigned(Role) then
    Exit;
  if Assigned(Role.type_) then
    OtherClass := Role.type_.name
  else
    OtherClass := '';
  if not ConfirmDelete(Format(sDeleteAssociation, [Role.association.name, OwnerName(Role), OtherClass])) then
    Exit;
  CancelEdits;
  Association := Role.association;
  for i := Association.connection.Count - 1 downto 0 do
    Association.connection[i].Delete;
  Association.Delete;
  Refresh;
end;

function TdmModelEditor.MethodValues(AOperation: TUMLOperation): TModelEditorMethodValues;
var
  Parameter: TUMLParameter;
  i, Count: Integer;
begin
  Result.Name := AOperation.name;
  Result.IsFunction := False;
  Result.ReturnType := '';
  SetLength(Result.Parameters, AOperation.parameter.Count);
  Count := 0;
  for i := 0 to AOperation.parameter.Count - 1 do
  begin
    Parameter := AOperation.parameter[i];
    if Parameter.kind = pdReturn then
    begin
      // The first one, as Bold's model converter takes it
      if not Result.IsFunction then
        Result.ReturnType := Parameter.typeName;
      Result.IsFunction := True;
    end
    else
    begin
      Result.Parameters[Count].Keyword := ParameterKeyword(Parameter);
      Result.Parameters[Count].Name := Parameter.name;
      Result.Parameters[Count].TypeName := Parameter.typeName;
      Inc(Count);
    end;
  end;
  SetLength(Result.Parameters, Count);
  Result.Visibility := AOperation.visibility;
  Result.ClassMethod := AOperation.ownerScope = skClassifier;
  Result.Kind := TBoldTaggedValueSupport.DelphiFunctionTypeToString(
    TBoldTaggedValueSupport.StringToDelphiFunctionType(AOperation.GetBoldTV(TAG_DELPHIOPERATIONKIND)));
end;

function TdmModelEditor.NewMethodValues: TModelEditorMethodValues;
var
  AClass: TUMLClass;
  Taken: TStringList;
  i: Integer;
begin
  AClass := RequiredClass;
  Taken := TStringList.Create;
  try
    Taken.CaseSensitive := False;
    for i := 0 to AClass.feature.Count - 1 do
      Taken.Add(AClass.feature[i].name);
    Result.Name := UniqueName(cNewMethodName, Taken);
  finally
    Taken.Free;
  end;
  SetLength(Result.Parameters, 0);
  Result.IsFunction := False;
  Result.ReturnType := '';
  Result.Visibility := vkPublic;
  Result.ClassMethod := False;
  Result.Kind := TBoldTaggedValueSupport.DelphiFunctionTypeToString(dfNormal);
end;

procedure TdmModelEditor.CheckMethodValues(const AValues: TModelEditorMethodValues);
var
  Error: string;
begin
  Error := ModelEditorMethodValuesError(AValues);
  if Error <> '' then
    raise EBoldModelEditor.Create(Error);
end;

procedure TdmModelEditor.SetMethodValues(AOperation: TUMLOperation; const AValues: TModelEditorMethodValues);
var
  Parameters: TList;
  ReturnParameter: TUMLParameter;
  i: Integer;
begin
  if AOperation.name <> AValues.Name then
    AOperation.name := AValues.Name;
  // The parameters keep their place: the first ones take the dialog's
  // first rows, extra ones are deleted, missing ones added
  Parameters := TList.Create;
  try
    ReturnParameter := nil;
    for i := 0 to AOperation.parameter.Count - 1 do
      if AOperation.parameter[i].kind <> pdReturn then
        Parameters.Add(AOperation.parameter[i])
      else if not Assigned(ReturnParameter) then
        ReturnParameter := AOperation.parameter[i];
    for i := 0 to High(AValues.Parameters) do
      if i < Parameters.Count then
        SetParameterValues(TUMLParameter(Parameters[i]), AValues.Parameters[i])
      else
        SetParameterValues(NewParameter(AOperation), AValues.Parameters[i]);
    for i := Parameters.Count - 1 downto Length(AValues.Parameters) do
      TUMLParameter(Parameters[i]).Delete;
  finally
    Parameters.Free;
  end;
  if AValues.IsFunction then
  begin
    if not Assigned(ReturnParameter) then
    begin
      ReturnParameter := NewParameter(AOperation);
      ReturnParameter.name := cReturnParameterName;
      ReturnParameter.kind := pdReturn;
    end;
    if ReturnParameter.typeName <> AValues.ReturnType then
      ReturnParameter.typeName := AValues.ReturnType;
  end
  else if Assigned(ReturnParameter) then
    ReturnParameter.Delete;
  if AOperation.visibility <> AValues.Visibility then
    AOperation.visibility := AValues.Visibility;
  if (AOperation.ownerScope = skClassifier) <> AValues.ClassMethod then
  begin
    if AValues.ClassMethod then
      AOperation.ownerScope := skClassifier
    else
      AOperation.ownerScope := skInstance;
  end;
  if Assigned(AOperation.taggedValue[BOLDTVPREFIX + cIsClassMethodTag]) and
    (SameText(AOperation.GetBoldTV(cIsClassMethodTag), TV_TRUE) <> AValues.ClassMethod) then
    AOperation.SetBoldTV(cIsClassMethodTag, BooleanText(AValues.ClassMethod));
  // A method without a kind is Common, as Bold reads it
  if TBoldTaggedValueSupport.StringToDelphiFunctionType(AOperation.GetBoldTV(TAG_DELPHIOPERATIONKIND)) <>
    TBoldTaggedValueSupport.StringToDelphiFunctionType(AValues.Kind) then
    AOperation.SetBoldTV(TAG_DELPHIOPERATIONKIND, AValues.Kind);
end;

procedure TdmModelEditor.ApplyMethodValues(AOperation: TUMLOperation; const AValues: TModelEditorMethodValues);
begin
  // Checked before anything changes, so a refused value changes nothing
  CheckMethodValues(AValues);
  SetMethodValues(AOperation, AValues);
  Refresh;
end;

function TdmModelEditor.AddMethod(const AValues: TModelEditorMethodValues): TUMLOperation;
var
  AClass: TUMLClass;
begin
  CheckMethodValues(AValues);
  PostEdits;
  AClass := RequiredClass;
  // As Bold's model editor makes a new operation
  Result := TUMLOperation.Create(AClass.BoldSystem);
  TBoldUMLSupport.EnsureBoldTaggedValues(Result);
  Result.owner := AClass;
  SetMethodValues(Result, AValues);
  SelectOperation(Result);
end;

function TdmModelEditor.AddMethod: TUMLOperation;
begin
  Result := AddMethod(NewMethodValues);
end;

procedure TdmModelEditor.DeleteMethod;
var
  Operation: TUMLOperation;
  i: Integer;
begin
  Operation := CurrentOperation;
  if not Assigned(Operation) then
    Exit;
  if not ConfirmDelete(Format(sDeleteMethod, [Operation.name, OwnerName(Operation)])) then
    Exit;
  CancelEdits;
  for i := Operation.parameter.Count - 1 downto 0 do
    Operation.parameter[i].Delete;
  Operation.Delete;
  Refresh;
end;

procedure TdmModelEditor.GetMethodTypeNames(AList: TStrings);
var
  Model: TUMLModel;
  Conversion: TBoldNationalCharConversion;
  Names: TStringList;
  i: Integer;
begin
  Model := FDocument.UMLModel;
  Names := TStringList.Create;
  try
    Names.Sorted := True;
    Names.Duplicates := dupIgnore;
    Names.CaseSensitive := False;
    for i := Low(cMethodDelphiTypes) to High(cMethodDelphiTypes) do
      Names.Add(cMethodDelphiTypes[i]);
    // The Delphi name of a class as the code generator writes it
    // (TMoldElement.ExpandedDelphiName)
    Conversion := TBoldTaggedValueSupport.StringToNationalCharConversion(Model.GetBoldTV(TAG_NATIONALCHARCONVERSION));
    for i := 0 to Model.Classes.Count - 1 do
      if Model.Classes[i].name <> '' then
        Names.Add(BoldExpandName(Model.Classes[i].GetBoldTV(TAG_DELPHINAME), Model.Classes[i].name, xtDelphi, -1,
          Conversion));
    AList.Assign(Names);
  finally
    Names.Free;
  end;
end;

procedure TdmModelEditor.GetMethodKinds(AList: TStrings);
begin
  AList.Clear;
  TBoldTaggedValueSupport.AddDelphiFunctionTypes(AList);
end;

function TdmModelEditor.OclContext(const AClassName: string): TBoldElementTypeInfo;
begin
  if ClassNamed(AClassName) = nil then
    Exit(nil);
  Result := FDocument.SystemTypeInfo.ClassTypeInfoByModelName[AClassName];
end;

function TdmModelEditor.Validate: TSeverity;
begin
  PostEdits;
  Result := FDocument.Validate;
  FValidated := True;
  Refresh;
end;

function TdmModelEditor.ValidationSummary: string;
var
  Violations: TViolationList;
  Counts: array[TSeverity] of Integer;
  Severity: TSeverity;
  i: Integer;
begin
  if not FValidated then
    Exit('');
  for Severity := Low(TSeverity) to High(TSeverity) do
    Counts[Severity] := 0;
  Violations := FDocument.UMLModel.Validator.Violation;
  for i := 0 to Violations.Count - 1 do
    Inc(Counts[Violations[i].Severity]);
  if Violations.Count = 0 then
    Result := sNoFindings
  else
    Result := Format(sFindings, [Counts[sError], Counts[sWarning], Counts[sHint]]);
end;

function TdmModelEditor.CurrentViolation: TViolation;
begin
  if CurrentElementOf(lhViolations) is TViolation then
    Result := TViolation(CurrentElementOf(lhViolations))
  else
    Result := nil;
end;

function TdmModelEditor.SelectViolationElement: Boolean;
var
  Violation: TViolation;
  Element: TUMLModelElement;
  OwnerClass: TUMLClassifier;
  Role: TUMLAssociationEnd;
begin
  Result := False;
  Violation := CurrentViolation;
  if not Assigned(Violation) then
    Exit;
  Element := Violation.ModelElement;
  if Element is TUMLClass then
    Exit(SelectClass(TUMLClass(Element)));
  if Element is TUMLAssociationEnd then
  begin
    // A role is a row of the class that navigates it, the class at its other end
    Role := TUMLAssociationEnd(Element);
    if not Assigned(Role.otherEnd) then
      Exit;
    OwnerClass := Role.otherEnd.type_;
    if not ((OwnerClass is TUMLClass) and SelectClass(TUMLClass(OwnerClass))) then
      Exit;
    Exit(SelectRole(Role));
  end;
  if Element is TUMLFeature then
  begin
    OwnerClass := TUMLFeature(Element).owner;
    if not ((OwnerClass is TUMLClass) and SelectClass(TUMLClass(OwnerClass))) then
      Exit;
    if Element is TUMLAttribute then
      Exit(SelectAttribute(TUMLAttribute(Element)));
    if Element is TUMLOperation then
      Exit(SelectOperation(TUMLOperation(Element)));
    Result := True;
  end;
end;

function TdmModelEditor.ViolationElementKind: TModelEditorElementKind;
var
  Violation: TViolation;
  Element: TUMLModelElement;
begin
  Result := ekNone;
  Violation := CurrentViolation;
  if not Assigned(Violation) then
    Exit;
  Element := Violation.ModelElement;
  if Element is TUMLClass then
    Result := ekClass
  else if Element is TUMLAttribute then
    Result := ekAttribute
  else if Element is TUMLAssociationEnd then
    Result := ekRole
  else if Element is TUMLOperation then
    Result := ekOperation;
end;

function TdmModelEditor.Modified: Boolean;
begin
  Result := FDocument.Modified or
    (bdsClasses.State in dsEditModes) or (bdsAttributes.State in dsEditModes);
end;

function TdmModelEditor.DocumentName: string;
begin
  if FDocument.FileName <> '' then
    Result := ExtractFileName(FDocument.FileName)
  else
    Result := sUntitled;
  if Modified then
    Result := Result + '*';
end;

function TdmModelEditor.Title: string;
begin
  Result := DocumentName + ' - ' + cModelEditorTitle;
end;

end.
