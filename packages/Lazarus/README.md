# Bold for Lazarus

Three runtime packages: `Bold.lpk`, the framework-neutral core, `BoldLCL.lpk`,
what an LCL application adds to it, and `BoldZeos.lpk`, the database adapter.
And two design-time packages: `dclBold.lpk`, which puts Bold's non-visual
components on the component palette, and `dclBoldZeos.lpk`, which adds the
Zeos database adapter to it.

`Bold.lpk` is the runtime package of Bold for Lazarus / Free Pascal (#117 step
17). It holds the framework-neutral units that build with Free Pascal: object
space, OCL, handles, persistence mappers, XML file persistence,
`TBoldDataSet` and the code generator that writes the business classes of a
model (`BoldGen` with the Delphi templates). It requires only the FCL: no LCL
unit and no database library.

`BoldLCL.lpk` requires `Bold` and the LCL. It holds `BoldEnvironmentLCL`
(`Source/Common/EnvironmentLCL`), the twin of `BoldEnvironmentVCL`: name it in
one uses clause of an LCL application, and Bold's display queue is drained
from the LCL's idle handling, Bold's timers are the LCL's `TTimer` (#136), and
`AskUser`, `QueryUser` and `InformUser` show LCL dialogs. A console program or
a service needs only `Bold`; it calls `BoldEffectiveEnvironment.ProcessMessages`
in a loop on its main thread, which fires Bold's timers there. It also holds
Bold's OCL editor as an LCL dialog (`BoldOclExpressionDialogLCL`,
`Source/ObjectSpace/UtilsGUI/LCL`): `BoldEditOclExpressionLCL` opens it on
an expression from an application, as `BoldEditOclExpressionFMX` does in an
FMX one, and the design package opens the same dialog from the Object
Inspector.

The queue is drained when the application is idle. Under the VCL Bold drains
it before every message, so also inside a loop that calls
`Application.ProcessMessages`; code that loops that way in an LCL application
calls `TBoldQueueable.DisplayAll` itself.

`BoldZeos.lpk` requires `Bold` and Zeos's package `zcomponent` (ZeosLib 8.0,
not part of this repository). It holds `TBoldDatabaseAdapterZeos`
(`Source/Persistence/Zeos`), which Bold uses for SQL databases under Free
Pascal, where Delphi uses FireDAC. Lazarus must know the Zeos packages first:
open `zcomponent.lpk` from Zeos's `packages/lazarus` folder once, or see
`examples/Compound/Invoicing/Zeos/build.sh` for the command line.

`dclBold.lpk` is installed in the IDE; the steps, with the questions Lazarus
asks on the way, are in
[Installation](../../docs/getting-started/installation.md#lazarus-and-free-pascal).
It requires `Bold` and `BoldLCL` and
registers, on the same pages as the Delphi package of that name:

- **Bold Handles**: `TBoldModel`, `TBoldSystemHandle`,
  `TBoldSystemTypeInfoHandle`, `TBoldExpressionHandle`, `TBoldDerivedHandle`,
  `TBoldVariableHandle`, `TBoldListHandle`, `TBoldCursorHandle`,
  `TBoldFilteredHandle`, `TBoldReferenceHandle`, `TBoldOclVariables`,
  `TBoldUnloaderHandle`
- **Bold Persistence**: `TBoldPersistenceHandleDB`,
  `TBoldPersistenceHandleFileXML`
- **Bold Misc**: `TBoldFilter`, `TBoldComparer`, `TBoldPlaceableSubscriber`,
  `TBoldExceptionHandler`, `TBoldDataSet`

The components have the icons of the Delphi palette (`TBoldFilteredHandle`
has none there either and shows the default icon). The icons are PNG files in
`Source/Common/IDELazarus/images`; `make_res.sh` there makes them from the
bitmaps in `Images/Components` and packs them into `boldlazarusreg.res`, and
makes the icons of the OCL editor's lists from the image list of Delphi's
editor (`boldoclexpressionpropedit.res`).

`dclBoldZeos.lpk` is installed the same way, by those who use Zeos. It
requires `dclBold` and `BoldZeos` and puts `TBoldDatabaseAdapterZeos` on the
page **Bold Persistence**, so a form or data module can hold the whole
database setup: a `TZConnection` (from Zeos's own design-time package
`zcomponentdesign`), the adapter with its `Connection`, and a
`TBoldPersistenceHandleDB` with its `DatabaseAdapter`. Its icon is the one of
Bold's general database adapter. `tests/BoldZeosRegistrationCheck`
(`tests/build-zeos.sh`, needs `ZEOS`) checks the registration and such a data
module. A `TZConnection` read from a form writes four more of its format
settings than a new one, so a form with one changes once, the first time it
is saved again.

`dclBold` also has a property editor for OCL expressions: `Expression` and
`MutableListExpression` of a list handle, `Expression` of an expression
handle, and `Expression` under `BoldProperties` of a `TBoldDataSet` field. The
"..." button in the Object Inspector opens Delphi's OCL editor as an LCL
dialog. In the middle is the expression and, under it, the parser messages:
the type of the result, or the expression with a pointer at the error. At the
right is what can follow the expression, the members of its type (the classes,
for the system) and the operations, with the filter and the Derived,
Persistent and Transient boxes; a double click or Enter adds the line. At the
left are the OCL variables. The checking, the messages and the lists are one
unit that Delphi's form uses too, `BoldOclExpressionCheck`
(`Source/ObjectSpace/Ocl`, in `Bold.lpk`; #124), so the two editors show the
same. The dialog keeps what the user has done in that unit's
`TBoldOclEditorState`, as Delphi's FMX dialog `BoldOclExpressionDialogFMX`
does, so the LCL and the FMX dialog share the filter, the options and the
additions too, and their captions. Remove Last, Clear, Show Original Parser Errors
and Show Info are there; the font button and the list of recently used
expressions, which Delphi keeps in the Windows registry, are not. The model
must be in the form (a `TBoldModel` that the handles reach through their
system handle); a handle that is not connected to one can be edited, but is
not checked. The package requires `IDEIntf` for it, so it is built for a
widgetset (`lazbuild --ws=qt5`). On Debian and Ubuntu `lazbuild` needs the
package `lazarus-src` for that: `IDEIntf` uses `BuildIntf`, which those
distributions ship as source only.

A `TBoldDataSet` in a form has the commands of Delphi's component editor in
its context menu (`BoldDataSetComponentEditor`): **Fields Editor...** opens
the field descriptions in the collection editor, as a double click on the
component does; **Create default fields** replaces them with one for each
attribute of the class its handle lists (nothing happens without a handle);
**Clear all columns** removes them. A dataset with no field descriptions
gets the default ones when the program starts. Below them is the command
every dataset has in Lazarus, **Edit Fields ...**, for persistent `TField`
components.

A single link is edited with the LCL's lookup controls
(`TDBLookupComboBox`, `TDBLookupListBox`) or a lookup field. A field
description whose expression gives an object, such as `customer` of an
invoice, is a 64-bit integer field with a key of that object, null when
there is none. A dataset of the objects to choose from has the same key in a
field with the expression `self`; name the field `self` too, and the dataset
finds a key without searching its rows. The control gets the link field as
`DataField` and the `self` field as `KeyField`. The Invoicing LCL client has
one (`examples/Compound/Invoicing/LCL`, where its README says more).

A `TBoldModel` has one command, also on a double click
(`BoldModelComponentEditor`): **Load model from file...** replaces its model
with the one of a `.bld` file, the format Bold's model editor in Delphi
saves, and says which model it loaded. The form file then holds the model, the OCL editor checks the
expressions of the handles against it and `TBoldDataSet` can make its default
fields. A file that is not a model is refused and the model stays as it was.
The form holds a copy: after a change of the file, load it again.

A project never requires `dclBold`: it requires `Bold` (and `BoldLCL`), so an
application links no registration code. When a component is dropped on a
form, Lazarus adds the package of its unit to the project and, by default,
also the design-time package that registered it; `dclBold` and `dclBoldZeos`
register requirements for their components that leave the design-time
package out (`BoldLazarusRequirements`), so the project gets `Bold`, or
`BoldZeos`, only. `tests/BoldRegistrationCheck` checks
without the IDE what the package registers, that every component, and a
data module of them that refer to each other, is written as form text and
read back, that every component has its icon, and the OCL editor against the
Invoicing model: the parser messages, the lists and their filter, adding a
line, Remove Last, and that an edited expression is written back; and the
commands of the `TBoldDataSet` and `TBoldModel` component editors.
`tests/build.sh` builds and runs it, on Linux or in Git Bash on Windows, as
`tests/build-zeos.sh` does the Zeos check (Lazarus in `C:\lazarus`, or in
`LAZARUS_DIR`).

## Using it

Open `Bold.lpk` in Lazarus 4 (FPC 3.2.2 or later) once, so the IDE knows where
it is, and add **Bold** to the required packages of a project (**BoldLCL**
for an LCL application; it brings Bold with it). A project in
this repository can name the file itself, as
`examples/Compound/Invoicing/LCL/InvoicingLCL.lpi` does, and then builds with
`lazbuild` on a machine that has never opened the package.

Bold's source needs the mode `delphiunicode`. The package compiles its own
units that way; a project that uses Bold's types in its own units should add
`-Mdelphiunicode` to its custom options too, or start those units with
`{$mode delphiunicode}`.

## What is in it

The units of `Bold` are the ones that the Free Pascal test suite
(`UnitTest/FPC`) and the Free Pascal examples compile, so they are built and
tested on each push. Four more are there for the palette and are built, and
written and read as components, but have no tests under Free Pascal yet:
`BoldDerivedHandle`, `BoldVariableHandle`, `BoldReferenceHandle` and
`BoldPlaceableSubscriber`. The code generator (`BoldGen`,
`BoldGeneratorTemplates`, `BoldGeneratorTemplatesDelphi`, `BoldTemplateExpander`
and `BoldFileHandler`) is tested by the standalone model editor's tests
(`Tools/ModelEditor`), whose LCL client is built on this package. `Bold.pas`, `BoldLCL.pas`, `BoldZeos.pas`, `dclBold.pas` and
`dclBoldZeos.pas` are the packages' main units, which Lazarus writes.

`BoldZeos` is built and run on each push too, by the Invoicing runner in
`examples/Compound/Invoicing/Zeos`.

Not there yet:

- The other property and component editors of the Delphi design package
  (the model editor among them): they are written against Delphi's
  design-time API. A model is edited with the standalone model editor
  (`Tools/ModelEditor`, #128) or in Delphi, and loaded from its `.bld` file. Other properties are edited in the Object Inspector as
  text.
- Bold's visual controls.
