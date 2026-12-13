# BoldDraft

BoldDraft is Bold's standalone model editor (#128): a program that opens and saves
`.bld` model files, shows the model for editing and generates the business
classes, for Delphi and Lazarus projects alike, without the Delphi IDE.

Use it where the Delphi IDE is not at hand: with Lazarus or on Linux. Bold's
classic model editor (`Source/UMLModel/Editor`) is VCL and runs inside the
Delphi IDE, through the design package `dclBold`. So far BoldDraft
edits the classes, their attributes, their associations and their methods,
with the derivations of derived attributes and roles in Bold's OCL editor,
and checks the model as Bold's model editor does.

It follows the pattern of the Invoicing example: a part without user
interface, and two programs on top of it, an LCL client built with Lazarus and
an FMX client built with Delphi, both for Windows and Linux.

## Layout

| Folder | What it holds |
| --- | --- |
| `Core` | what both clients share: `BoldModelDocument.pas` (open a `.bld` file, save it, generate the business classes), `BoldModelEditorData.pas` (the handles, the datasets and what changes the model), `BoldModelEditorCommands.pas` (what the clients' actions do, and the dialogs they ask the clients for), `BoldModelEditorDialogModels.pas` (what each dialog holds, allows and gives back), `BoldModelEditorDialogBinding.pas` (what copies between a dialog's controls and its model), `BoldModelEditorClient.pas` (what a client's main form holds, and what both self-tests share), `BoldModelEditorSettings.pas` (the settings in `BoldDraft.ini`), `BoldModelEditorStyleColors.pas` (the mild blue of the FMX client's dark style) and `BoldModelEditorIcons.pas` (the FMX client's sidebar icons, from Microsoft's Fluent UI System Icons, and their colours) |
| `LCL` | the LCL client, `BoldDraftLCL.lpi`, with `build.sh`; `ModelEditorControlsLCL.pas` wraps its controls for the dialog binders |
| `FMX` | the FMX client, `BoldDraftFMX.dproj` (Win64, Linux64); `ModelEditorControlsFMX.pas` wraps its controls for the dialog binders |
| `Tests` | the tests and the Delphi test program `ModelEditorTests.dpr` with `build.ps1` |
| `FPC` | the Free Pascal test program `ModelEditorTests.lpr` with `build.sh` |

## The model document

`TBoldModelDocument` holds a `TBoldModel`:

- `Open(FileName)` reads a `.bld` file and `NewModel` makes an empty one,
  Bold's `New_Model` with its root class. The model's UML model, `UMLModel`,
  is what a client shows and edits.
- `Save` and `SaveAs(FileName)` write the UML model back as the Delphi
  IDE's `.bld` link does, with CRLF line breaks on every platform, so a file
  saved on Linux and on Windows is the same. A file is written in the
  encoding `Open` found (`FileEncoding`), so it comes back byte for byte also
  with non-ASCII characters: UTF-8 with its BOM, UTF-8 without one, or ANSI,
  which is the system's code page on Windows (as the IDE reads and writes a
  `.bld` file) and Windows-1252 elsewhere. A new model is UTF-8 with a BOM,
  which the IDE reads as UTF-8; a file without a BOM it reads as ANSI.
- `GenerateCode(Folder)` runs Bold's code generator with the Delphi
  templates, as the IDE's Save and Generate does: the unit named by the
  model's tagged value `Bold.UnitName`, its `_Interface.inc`, and an include
  file with method stubs, which is written only where it does not exist yet.
- `LoadTypeNames(FormFile)` reads the type names, which map the model's
  attribute types to Delphi classes, units and persistence mappers, from the
  `TBoldTypeNameHandle` on a text form (`.dfm`, `.lfm`, `.fmx`), as the IDE
  takes them from the handle its `TBoldModel` names. The `.bld` file does not
  hold them. Until a form is read the document uses Bold's own type names,
  which give an attribute type of the project's own, such as the
  CustomAttributes example's `Coordinate`, as a string. New and Open keep
  the type names; a form with no such handle, or with more than one, is
  refused and the type names stay as they were.
- `Validate` checks the model with Bold's `TBoldUMLModelValidator` and the
  document's type names: as the IDE's Tools > Consistency Check does, with
  the database names of the model's mapper, and with the checks of the
  Delphi names that the IDE's Save and Generate adds. The findings are the
  violations of the UML model's validator (`UMLModel.Validator.Violation`),
  each with a severity, a description and the model element it is about; it
  returns the highest severity. A model read from a file the IDE saved is
  flattened and boldified, as the validator needs it, and the check changes
  nothing. A new model is flattened and boldified for the check and given
  back as Bold's `TBoldModel` does it; boldifying gives its root class the
  tagged value `persistence=persistent`, which stays and sets `Modified`.
- `SystemTypeInfo` is the model as Bold's object space sees it (a
  `TBoldSystemTypeInfo` of the classes and the document's type names, without
  generated code): the context in which Bold's OCL editor checks a
  derivation, as the IDE's model editor does. It is made on first use and
  again after a change of the model or of the type names; like `Validate`, it
  flattens and boldifies a new model only while it is made.
- `Modified` follows every change of the UML model, made in code or in a
  client's grid, until the next save.

It builds on what Bold has: the `.bld` reader and writer (`BoldBld`), the
conversion between the stored model and the UML model
(`BoldUMLModelConverter`) and the code generator (`BoldGen`). The code it
generates from the Invoicing model is the code the Delphi IDE generated
(`examples/Compound/Invoicing/Model`), apart from the line with the date.

## What the clients share

`TdmModelEditor` (`Core/BoldModelEditorData.pas` with its `.dfm`) is a data
module that both clients create; Delphi and Free Pascal read the same `.dfm`.
It imports no VCL, LCL or FMX unit and nothing from Bold's VCL model editor
in `Source/UMLModel/Editor`. It holds:

- the document, and the Bold handles on its UML model: `rhModel` (the model),
  `lhClasses` (`classes`) and `lhAttributes`, rooted on `lhClasses`
  (`feature->filterOnType(UMLAttribute)`), so the attributes follow the
  selected class, as in the Master-Detail demo; `lhRoles`, rooted on
  `lhClasses` too (`associationEnd.otherEnd->orderby(name)`), holds the roles
  the selected class navigates to: an end's type is the class at that end,
  so a class's `associationEnd` are the ends at the class and their
  `otherEnd` its roles; `lhViolations` holds the
  findings of the last check, the most severe first
  (`validator.violation->orderdescending(severity)`, as the IDE's validation
  form lists them);
- `bdsClasses` (name, superclass, abstract, persistent) and `bdsAttributes`
  (name, type, persistent, derived, reverse derived: the tagged value
  `Bold.ReverseDerive`, as the IDE's model editor reads it) and `bdsRoles`
  (role, class, multiplicity, navigable, aggregation, association, derived),
  the `TBoldDataSet`s the LCL client's grids show; the FMX client's grids show
  the handles themselves, with the same columns. They are read-only: a client edits a class, an attribute or an
  association in a dialog of its own. `bdsViolations` (severity, description, element) shows
  the findings and is read-only too. What is selected is the current element
  of a handle (`CurrentClass`, `CurrentAttribute`, `CurrentRole`,
  `CurrentOperation`, `CurrentViolation`): a dataset moves its handle as it
  scrolls and a Bold grid moves the handle itself, but a dataset does not
  follow its handle, so `SelectClass` and the other `Select` functions move
  the dataset to the element whenever it is not on it, as after a rename has
  ordered the roles again;
- the commands: `NewModel`, `Open`, `Save`, `SaveAs`, `GenerateCode`,
  `LoadTypeNames` (with `TypeNamesName`, the form's file name for a status
  line), `AddClass`, `DeleteClass`, `AddAttribute`, `DeleteAttribute`, and what
  enables them (`CanEditClass`, `CanDeleteClass` ...); what the dialogs
  edit, `TModelEditorClassValues` (name, superclass, persistent, abstract)
  and `TModelEditorAttributeValues` (name,
  type, persistent, derived), with `ClassValues` and `NewClassValues` (a
  name no class has, NewClass, NewClass_1 ...) to fill a dialog and
  `ApplyClassValues` or `AddClass(Values)` to take its values, the same for
  attributes; `GetSuperclassNames`, the superclasses the class dialog offers
  a class: every class but the class itself and its subclasses at any
  depth, so no cycle can be chosen (every class for a new one), "none" only
  in a model that is not boldified, and nothing for the root class of a
  boldified model, which keeps no superclass; `ApplyClassValues` and
  `AddClass` refuse any other; and `GetTypeNames`, the types the attribute
  dialog offers (the model names of the document's type names, without the
  abstract ones in angle brackets); a class or an attribute needs a name;
  `Validate`, the check, with
  `ValidationSummary` (the numbers of errors, warnings and hints for a
  status line) and `SelectViolationElement`, which selects what the selected
  finding is about: its class, its attribute in its class, or a role in the
  class that navigates it. Associations: `TModelEditorAssociationValues` holds
  the association's name, the other class and both ends, the role the
  selected class navigates (`Other`) and the end at the class itself (`Own`),
  each with role name, multiplicity, navigable and aggregation;
  `AssociationValues`, `NewAssociationValues` (a name no association has,
  the first other class by name, roles named after the classes, 0..* and
  0..1), `GetClassNames` (the other classes the dialog offers),
  `ApplyAssociationValues`, `AddAssociation` (in the namespace of the class,
  with the Bold tagged values on the association and both ends, as Bold's
  model editor makes one) and `DeleteAssociation` (both ends with it); the
  association and both roles need a name. Derivations: the attribute values
  and each end's values hold the derivation (the tagged value
  `Bold.DerivationOCL`), the association values whether it is derived; an
  association made derived is not persistent, as in Bold's model editor.
  `OclContext` gives the OCL editor the class a derivation is checked in (the
  class of the attribute, or the class that navigates the role), and a
  client's dialogs open the editor through `TModelEditorEditOclEvent`.
  Methods: `bdsOperations` shows the operations of the selected class
  (`feature->filterOnType(UMLOperation)`) with their parameters as Delphi
  writes them, the return type, whether it is a class method and the Delphi
  operation kind, read-only; `ViolationElementKind` tells a client which tab
  a finding is about. `TModelEditorMethodValues` holds what the method
  dialog edits: the name, the parameters (`TModelEditorParameterValues`:
  keyword, name, type), whether it is a function and its return type, the
  visibility, whether it is a class method and the kind. `MethodValues`,
  `NewMethodValues` (a name no member of the class has, NewMethod,
  NewMethod_1 ..., a public procedure of the kind Common),
  `ApplyMethodValues`, `AddMethod` and `DeleteMethod` work as those of
  attributes. A method is stored as Bold's model converter stores one: `var`
  is a parameter of the kind `inout`, `out` one of the kind `out`, `const` the
  tagged value `Bold.IsConst`, the return type a parameter named `return` of
  the kind `return`, a class method the owner scope `classifier`, the kind
  the tagged value `Bold.OperationKind`. Only what differs is set, so a
  dialog confirmed without an edit does not mark the model modified. A
  method needs a name, each parameter a name and a type, a function a return
  type, and the kind one of `GetMethodKinds` (Bold's: Common, Virtual,
  Override, Dynamic, Abstract); `ModelEditorMethodValuesError` says what is
  missing, for the message a command raises and for the line above a
  dialog's OK. `GetMethodTypeNames` gives the types the dialog offers: the
  common Delphi types and the Delphi names of the classes (`TInvoice`).
  Bold keeps one data type per name, without regard to case, so a typed
  `string` becomes the model's `String`. `ModelEditorNewParameter`,
  `ModelEditorDeleteParameter` and `ModelEditorMoveParameter` change a
  dialog's list of parameters. `ModelEditorCompletion` gives the item a
  typed beginning completes to in a box that takes a typed text: the first
  that begins with it, ignoring case, as LCL's `AutoComplete` finds it.
  Show inherited: with `ShowInherited` the three member handles also list the
  members of the superclasses up to the root, the root's first
  (`allFeature->filterOnType(UMLAttribute)`, the roles of each class of
  `superclasses->including(self)` by name,
  `allFeature->filterOnType(UMLOperation)`), and the Owner column of the three
  datasets (the class that declares a feature, the class that navigates a
  role; `OwnerName`) is visible, which it is not otherwise; the FMX client
  shows and hides its grids' Owner columns with it. A row that is
  still shown stays selected. An inherited member is edited and deleted where
  it is declared: a client opens its dialog for `OwnerName`, so the OCL
  editor checks a derivation in that class.
  `ModelEditorExpressionText` gives back an expression a memo only changed the
  line breaks of as it was, so a dialog confirmed without an edit changes
  nothing. A new class gets the Bold tagged
  values and, in a boldified model, the root class as its superclass, as in
  Bold's model editor; a deleted class hands its subclasses to its
  superclass; the root class of a boldified model is not deleted. Adding,
  changing and deleting go through these commands, not through the grids;
- the question before a delete: `DeleteClass`, `DeleteAttribute`,
  `DeleteAssociation` and `DeleteMethod` ask through `OnConfirmDelete` with a question that
  names what goes, for an inherited attribute the class that declares it
  ("Delete the attribute Email of the class Customer?"); No deletes
  nothing, and without the event they delete without asking. BoldDraft has
  no undo. Both clients answer it with a Yes/No dialog;
- the question about unsaved changes: `CloseModel`, which a client calls
  before New, Open and closing, asks through `OnAskSave` (save, discard or
  cancel), and `SaveModel` asks for a file through `OnChooseSaveFile` when
  the model has none yet. The commands (below) give these events and
  `OnConfirmDelete` to the client's dialogs;
- the window title (`Title`: the file name, a `*` when modified); the unit
  also has `ModelFileFromCommandLine`, the model file named on the command
  line, and `TypeNamesFileFromCommandLine`, the form of `--typenames=<form>`.

`TModelEditorCommands` (`Core/BoldModelEditorCommands.pas`, #144) does what
the clients' actions do, written once for both: `NewModel`, `OpenModel`,
`SaveModel`, `SaveModelAs`, `GenerateCode`, `ChooseTypeNames`,
`EditSettings`, Add, Edit and Delete for classes, attributes, associations
(`EditRole`) and methods, and `Validate`; `Start` loads the type names of the
command line and returns the model to open at start. Its `Status` is what a
status line shows instead of the model's file: where Generate wrote, or a
favorite model that is not there. The commands are also listed as
`TModelEditorCommand`: a client maps each of its actions to one, enables the
action by `CanExecute` (what the selection allows) and runs it by `Execute`;
in both clients every such action has the same `OnExecute`,
`CommandExecute`. What the clients' labels and status lines show comes from
there too: `AttributesCaption`, `RolesCaption` and `MethodsCaption` ("Attributes of
Customer"), `FindingsCaption` (the summary of the last check) and
`StatusText` (the model's file, its classes and its type names, unless a
command has something to tell). A command fills the lists a dialog offers
from the data module and asks the client for the dialog through
`IModelEditorDialogs`: the class, attribute, association, method and
settings dialogs, the two questions, and the file and folder dialogs. Each
main form implements the interface with its own controls.
`TModelEditorScriptedDialogs` answers without a window, OK or Cancel, and
notes what it was asked (the caption, the class, the question): the clients'
self-tests run the commands with it, and so does `Test.BoldModelEditorCommands`.

Each dialog has a small model in `Core/BoldModelEditorDialogModels.pas`
(#144), which holds its values and says what the dialog shows and allows:
`TModelEditorClassDialogModel` (the superclass items, `(none)` for none, and
OK while the class has a name), `TModelEditorAttributeDialogModel`
(Persistent and Derived exclude each other, the derivation and the OCL
editor enabled for a derived attribute, the note on a derivation in Delphi
code), `TModelEditorAssociationDialogModel` (the captions of the two boxes,
which follow the other class, a `TModelEditorAssociationEndModel` per role,
and the class each role's derivation is edited in),
`TModelEditorMethodDialogModel` (the parameters: select, add, delete and
move, with what is enabled, and what the values lack) and
`TModelEditorSettingsDialogModel` (where the file dialog starts, and the
favorite saved as a full path). A binder per dialog in
`Core/BoldModelEditorDialogBinding.pas` does the copying, written once for
both clients: `Load` makes the model and copies it to the controls, each
change of a control goes to the model through `Changed` (or
`PersistentChanged`, `ParameterSelected` ...), and the binder then shows
what the model says; `Values` gives back the model's values. It sees the
controls through small abstract classes, `TModelEditorTextControl` (an
edit, a memo, a label or a group box), `TModelEditorCheckControl`,
`TModelEditorChoiceControl` (a combo box), `TModelEditorGridControl` (the
parameter grid) and `TModelEditorControl` (a button). Each client wraps its
own controls in them (`LCL/ModelEditorControlsLCL.pas`,
`FMX/ModelEditorControlsFMX.pas`) and hands them to the binder when the
dialog is created; its event handlers call the binder, and what is left in
a dialog is what only its toolkit has: focus after Add, the FMX hints,
completing a typed type, the file dialog. The handlers kept their names,
so the form files did not change.

Each main form makes a `TModelEditorClient` (`Core/BoldModelEditorClient.pas`)
in `FormCreate`: the data module, the settings and the commands, with the
form's dialogs or, run with `--selftest`, scripted ones, and the model to
open at start. The form finds the action of each command by its name
(`cModelEditorCommandActions`). A client adds only its controls: the grids
bound to the datasets, a menu item or button per command, whose action calls the command, and its dialogs:
the class, attribute, association, method and settings dialogs, the
questions and the file dialogs.

## Settings

File > Settings opens the settings dialog (`fModelEditorSettings` in each
client): the favorite model, a `.bld` file by its full path, typed or chosen
with the `...` button next to it, and a check box, Open this model when
BoldDraft starts. The button's file dialog starts in the folder the box
names, so a folder pasted there saves clicking through the folders; while
the box is empty it starts at the model that is open. On a GNOME desktop the
clients show GTK's file dialog, which takes a pasted path too: Ctrl+L, or
typing `/`, opens its location box. In the FMX client the dialog also has
the style, Light or Dark (#147; see [The FMX client](#the-fmx-client)); the
LCL client has no dark style yet and keeps the style the file names. OK
saves them to `BoldDraft.ini` in the folder of the
program, so two clients built into one folder share them; Cancel changes
nothing. The file is UTF-8:

```ini
[Favorite]
Model=/home/me/models/Invoicing.bld
OpenAtStart=1

[Appearance]
Style=Dark
```

A style that BoldDraft does not know, or none, gives the light style.

When a client starts, a model named on the command line comes first; without
one it opens the favorite model when the box is checked. A favorite model
that is not there is not opened: the status bar says so. The model is opened
once the window is up (`TdmModelEditor.OpenAtStart`, queued by the form's
`OnCreate`), so a model that cannot be read, the favorite or the one on the
command line, does not stop the program: its error goes to the exception
handler as the error of a command does, logged with its call stack in
`BoldDraftLCL.log` or `BoldDraftFMX.log` and shown with the name of the file,
and BoldDraft starts with no model, so File > Settings can change the
favorite. The shared part is
`TModelEditorSettings` (`Core/BoldModelEditorSettings.pas`): `Load`, `Save`
and `ModelAtStart`, which decides what a client opens. The self-tests never
read or write the `BoldDraft.ini` next to the program: they check the
dialog and the command with a settings file in their temporary folder.

## The LCL client

`LCL/BoldDraftLCL.lpi`: the classes in a `TDBGrid` at the top, the
members of the selected class below on three tabs of a `TPageControl`
(Attributes, Links for the roles, Methods), each grid on a `TDataSource` on
the shared dataset, and at the bottom the findings of Model > Check consistency, a
read-only grid whose label sums them up; a double click on a finding selects
what it is about. An action per command (`TActionList`) feeds the File and Model menus
and the buttons, with a hint each. The grids are read-only and select whole
rows; Add class and Edit class (or a double click on a class) open the class
dialog (`fModelEditorClass`), Add attribute and Edit attribute (or a double
click on an attribute) the attribute dialog (`fModelEditorAttribute`), whose
type box offers the type names and takes a typed one; OK is enabled while
the name is not empty. A box that takes a typed text (a type, a multiplicity)
completes a typed beginning from its list, ignoring case (`AutoComplete`):
`boo` becomes `Boo|lean`, the rest selected. Add method and Edit method (or a double click on a
method) open the method dialog (`fModelEditorMethod`): a grid lists the
parameters, the fields under it (keyword, name, a type box that takes a
typed type) edit the selected one, and Add, Delete, Up and Down change the
list; OK is enabled while nothing is missing, and the line above it says
what is. Cancel on Add adds nothing. The project requires the
Lazarus packages `Bold` and `BoldLCL` (`packages/Lazarus`); `Bold` holds the
code generator.

```sh
BoldDraftLCL [--typenames=form.dfm] [model.bld]
```

opens the model file when one is named, with the type names of the form when
one is named (File > Type names from form does the same; the status bar names
the form). `sh Tools/ModelEditor/LCL/build.sh` builds it with lazbuild and
runs `BoldDraftLCL --selftest` on the Invoicing model, with the type names
of the CustomAttributes example's form: it shows no window, checks that the
type names are the form's, that the grids are bound to the datasets and
read-only, that every command has an action and that the actions are
enabled as the selection allows, that Add class and Delete class reach the
dataset the class grid shows, that the labels, the title and the status bar
follow (after Save as and Generate into a temporary folder; the model file
is not changed), that the dialogs, created but not shown, show the
values and give them back (the method dialog also adds, moves and deletes a
parameter, and disables OK for a parameter without a name), that a double
click on a method opens its dialog, and that the check lists a class
renamed to the name of another, whose double click selects the class. What
the commands do (add, edit, delete, the questions, save, generate) is
tested once for both clients, in `Test.BoldModelEditorCommands`, and the
rules of the dialogs in `Test.BoldModelEditorDialogModels` and
`Test.BoldModelEditorDialogBinding`: the self-test checks that each dialog
gives its binder the right controls and that its handlers reach the binder.
What the two self-tests share is written once, in `TModelEditorSelfTest`
(`Core/BoldModelEditorClient.pas`): the count of the failed checks, the
temporary folder, and the checks of an exception's report, of an exception
in the event loop and of a model that cannot be opened at start. It
writes the checks to `bin/BoldDraftLCL.selftest.txt` as it goes and exits
with the number of failed checks. Without a display, `QT_QPA_PLATFORM=offscreen`
does for the Qt5 widgetset.

## The FMX client

`FMX/BoldDraftFMX.dproj`, for Win64 and Linux64 (Delphi 13 with FmxLinux;
Win32 still compiles but is not tested): the same grids, the members of the
class on the three tabs of a `TTabControl`, Bold's FMX grids
(`TBoldGridFMX`, #140) on the list handles of the shared data module, with a
column per OCL expression in the form file (the form gives the grids their
handles when it makes the data module), read-only. A click on a header sorts
by the column, and the class grid has a filter row. The same dialogs
(`fModelEditorClass`, `fModelEditorAttribute`, `fModelEditorAssociation`,
`fModelEditorMethod`; a type that can be typed in a `TComboEdit`, the
method dialog's parameters in a read-only `TStringGrid`) are opened by the
commands or a double click on a cell (`OnCellDblClick`). `TComboEdit`
completes a typed beginning by itself, but only in the same case; the
dialogs' `OnTyping` (`ModelEditorAutoCompleteFMX`) first gives the typed text
the case of the item it begins, so `boo` becomes `Boo|lean` as in LCL. An
action per command feeds the File and Model menus and the buttons, with a
hint each; the boolean columns show `True` and `False`, Bold's long
representation (`BoldProperties.Representation = 3`). The project defines `BOLD_NO_VCL` and its unit search
path leaves out `Source\UMLModel\Editor`; `UnitTest\check_no_vcl.ps1` builds
it and checks that it links no VCL unit. As in the other FMX clients, the
dpr links the resource file with the manifest that the hints need on
Windows, and names `BoldStyleFMX`, which gives the program FmxLinux's GNOME
style on Linux on every desktop: a row is selected in blue, as on Windows,
where FmxLinux by itself would choose its Ubuntu style, with a salmon pink
selection, on an Ubuntu session.

The style is Light or Dark, chosen in File > Settings and applied when the
window is made and after OK (`ModelEditorStyleFMX`, #147). Light is the
platform's own style, the GNOME style on Linux. Dark is Delphi's
AquaGraphite style, on Windows and Linux alike, with its blues made mild:
every colour of hue 190 to 215 degrees and saturation above 0.35 gets 0.30
of its saturation and 0.16 more lightness (`BoldModelEditorStyleColors` in
Core). The program reads the style text out of its resource, changes the
colours in memory and loads the result. The build takes it from the
Delphi that builds BoldDraftFMX: an `RcItem` in `BoldDraftFMX.dproj`
names `$(BDS)\Redist\styles\Fmx\AquaGraphite.style`, MSBuild compiles it
into `BoldDraftFMX.dres` as the resource `BOLDDRAFTDARK`, and `{$R *.dres}`
in the dpr links it. Delphi's licence lets a program ship Delphi's styles in
its executable, not as source, so the repository has no copy of the style
and `.gitignore` keeps the `.dres` out. A Delphi without the file fails the
build; a dpr without `{$R *.dres}` builds a program without the dark style,
which the self-test's last checks find. The File and Model menus are a
`TMenuBar`, drawn by the style in both styles, not the native menu of
Windows or GTK (`TMainMenu`), which no FMX style reaches. On Windows the
dark style also asks Windows for a dark title bar on every window, dialogs
included (the DWM attribute `DWMWA_USE_IMMERSIVE_DARK_MODE`, Windows 10
20H1 and later; Windows 10 draws it black, not in the style's grey). The
file and message dialogs are Windows' own and stay light. On Linux GNOME
draws the title bar in its own theme.

The menu bar is in a header bar with the model's title on its right. A
sidebar on the left has a button with an icon for New, Open, Save, Save as,
Generate code and Check consistency, and at its bottom for Settings and
Exit (`ModelEditorSidebarFMX`, #147); its hints name the commands. The
buttons run the same actions as the menu and are enabled as they are; they
are not in the Tab order, as the menu and the shortcuts serve the keyboard.
They are drawn as the style's ordinary button, with a frame in every style:
Windows' own style draws a speed button flat until the mouse is over it.
The icons are Microsoft's [Fluent UI System Icons](https://github.com/microsoft/fluentui-system-icons),
24 pixel regular, under the MIT licence, which `Core/BoldModelEditorIcons.pas`
quotes with Microsoft's copyright: their SVG path data in an FMX `TPath`.
Each icon has a colour of its own: New and Check consistency green, Open
amber, Save and Save as blue, Generate code purple, Exit red, and Settings
the colour of the style's text. Each colour has a darker shade for a light
style and a lighter one for a dark style, a style whose button text is
light.

```text
BoldDraftFMX [--typenames=form.dfm] [model.bld]
BoldDraftFMX --selftest --typenames=examples\Simple\ObjectSpace\CustomAttributes\MainForm.dfm examples\Compound\Invoicing\Model\Invoicing.bld
```

The self-test is the LCL client's, on the grids: it selects a class with
`SelectRow`, as a click does, which moves the handle, and checks that the
attribute grid follows, that a grid sorted by a column keeps the selected
class, that a filter which hides the selected class leaves the selection on a
row that is shown, that the grids follow what the commands add, rename and
delete (No to the question keeps the row), that the title and the status
follow (after Save as and Generate into a temporary folder), and that the
check finds a duplicate class name whose double click selects the class,
that the sidebar has its commands and its buttons follow their actions,
that the header shows the title, and last that the dark style is in the
program, that its blues are mild, that the icons have their colours in its
shade and in the light style's, that on Windows it gives the window a dark
title bar, and that the light style comes back; the checks go to
`BoldDraftFMX.selftest.txt` next to the program and the exit code is the
number of failed checks. It found a bug in
`TBoldDataSet` (the handle followed every row while LiveBindings filled a grid,
#128), fixed with its tests in `UnitTest/Code/Handles/Test.BoldDataSet.pas`.
FMX programs need a desktop session: on Windows run the self-test there, not
over SSH.

## Exceptions and their call stacks

Both clients write an exception that reaches their exception handler to a log
file next to the program (`BoldDraftLCL.log`, `BoldDraftFMX.log`) with its
call stack, then show it; so does one that no handler takes. The programs name
`BoldExceptionLogLCL` and `BoldExceptionLogFMX` in their uses clauses, which
do that (#130; see `docs/concepts/logging.md`, also for where the log goes when
the program's folder cannot be written). The self-tests write the call stack
of an exception to their logs, check one, and check that an exception in the
event loop goes to Bold's log with its call stack and then to their own
handler (`TModelEditorSelfTest`, written once for both).

- The LCL client is compiled with `-gl`, so Free Pascal's frames name routine,
  line and file.
- The FMX client takes [Stacker](https://codeberg.org/sivv/stacker) as its
  stack-trace provider, through `Tools/BoldStacker.targets`: from the
  environment variable `STACKER`, else from a folder `stacker` next to the
  repository. The project names the unit `Stacker` first in its uses clause
  (under `BOLD_STACKER`) and imports Stacker's build step, which embeds the
  symbols in the program. Windows gets routine, line and file from the map;
  Linux64 gets routine names from DWARF (the Linux64 build writes no map
  here). When Stacker is not there, the build stops with a message that gives
  the commands to clone it at the tested commit, or says to build without it:
  `STACKER=off`, and the log then gives the address an exception was raised
  at, which `BoldDraftFMX.map` resolves.

```bat
rem next to the repository, at the version it is tested with
git clone https://codeberg.org/sivv/stacker.git ..\stacker
git -C ..\stacker checkout 525dc8fe5d5ac36fea8e0e18c2da46188a517276
```

## Tests

The test units are the same source for Delphi (DUnitX) and Free Pascal
(FPCUnit), through `UnitTest/Code/Common/BoldTestFramework.pas`:
`Test.BoldModelDocument` (the document, its check among it),
`Test.BoldModelEditorCommands` (the commands the clients' actions call, with
dialogs that answer without a window: the caption and the class each dialog
is for, OK and Cancel, the question before a delete and about unsaved
changes, the file and folder chosen, the status line, the settings saved on
OK only, the dialog of a member shown with Show inherited for the class that
owns it; the clients' self-tests check only their controls and dialogs,
#144), `Test.BoldModelEditorDialogBinding` (the dialogs' binders, with fake
controls: what they show, read back and enable), `Test.BoldModelEditorClient`
(the client of a self-test run and of a user's run, and the self-test's
count, temporary folder and exceptions), `Test.BoldModelEditorDialogModels` (the dialogs' models: the
superclasses offered, Persistent and Derived, a derivation in Delphi code,
the captions that follow the other class, the parameters added, moved and
deleted, the values given back, the favorite as a full path),
`Test.BoldModelEditorData` (the shared data module, with no user interface:
its datasets, its commands, the values of the class and attribute dialogs,
the question about unsaved changes, a change made through a dialog's values
saved and generated, the findings of the check and the selection of what
they are about), `Test.BoldModelEditorStyleColors` (the mild blue: AquaGraphite's
blues as Delphi computes them, other colours kept, the colours of a style
text), `Test.BoldModelEditorIcons` (the sidebar's icons whole, their
colours in a light and a dark style, the commands' names in its hints) and `Test.BoldModelEditorSettings` (the settings: saved and
read back, the defaults without a file, and which model a client opens at
start). The models are the Invoicing example's and the Master-Detail
demos', found by walking up from the test program to the repository.

```sh
sh Tools/ModelEditor/FPC/build.sh                 # Free Pascal, Linux or Git Bash
```

```powershell
.\Tools\ModelEditor\Tests\build.ps1 -Platform Win64   # Delphi; DUnitX from $env:DUnitX
```

The Delphi test program defines `BOLD_NO_VCL` and has no `Vcl` unit scope,
so a VCL unit in the shared part fails its build.

Both CI jobs (Linux and Windows) run the Free Pascal tests and the LCL
client's self-test on every push and pull request to `develop`. The FMX
client is built and run with Delphi, which CI does not have.
