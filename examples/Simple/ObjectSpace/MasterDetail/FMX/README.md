# Master-Detail - FMX

The [Master-Detail demo](../README.md) of the folder above in FireMonkey (#117
step 10): projects at the top, the tasks of the selected project at the bottom
left, and all tasks at the bottom right.

## How it works

The handle chain is the one of the VCL demo:

| Handle | Root | Expression | Grid |
| --- | --- | --- | --- |
| `lhaProjects` | the system handle | `Project.allInstances` | `grdProjects`, top |
| `lhaProjectTasks` | **`lhaProjects`** | `tasks` | `grdProjectTasks`, bottom left |
| `lhaTasks` | the system handle | `Task.allInstances` | `grdTasks`, bottom right |

The second handle is rooted on the first, not on the system, and that single
property is the whole master-detail mechanism: select another project and the
bottom left grid follows, with no code.

The grids and navigators are Bold's own for FireMonkey, as the VCL demo has
`TBoldGrid` and `TBoldNavigator`:

- **`TBoldGridFMX`** (#140) on each handle. Its columns are OCL expressions,
  `name` or `project.name`, in the form file. An edited cell is written to its
  object at once; the derived `dueDate` (the end date of the project plus 7
  days) is read-only. **Done** is a check box: a click or Space toggles it. A
  click on a column's header sorts by it, a second click descending, a third
  takes the sort away. The filter row under the headers filters each column
  by what is typed in it; Ctrl+F hides and shows it.
- **`TBoldNavigatorFMX`** (#146) under each grid, on the same handle and with
  the grid in its `Grid` property, so Insert adds the new object through the
  grid and its row stays in place. Insert makes the object in the list of the
  handle, so a task inserted at the bottom left belongs to the selected
  project at once. Delete asks first, with FMX's dialog, and does what the
  VCL demo's navigators do: a project, and a task under All Tasks, are
  deleted (`BoldDeleteMode` default and `dmDelete`); a task under the
  selected project only leaves the project and stays in All Tasks
  (`dmRemoveFromList`).

There is no dataset and no LiveBindings in between, and no Post or Cancel:
what is typed is in the object as soon as the cell is left, and Save Changes
writes it to the database.

The handles, grids and navigators are components in the form file,
`fMasterDetailMain.fmx`. The system handle is in the data module, which the
code creates, so the code gives the handles their system and the two lists of
all instances their root.

The project count next to **Projects** is the OCL expression of the VCL
demo's `TBoldLabel`, `'(' + Project.allInstances->size.asString + ')'`,
evaluated from FMX's idle loop. Bold's display queue is drained there too, by
`BoldEnvironmentFMX`, which the form names in a uses clause; that is where the
grids and navigators follow a change.

## The data module

The VCL demo's data module (`examples\Shared\DemoDataModule.pas`) holds a VCL
action list and asks its questions with VCL dialogs, so this client has its
own: `dmMasterDetail.pas`, framework neutral, with SQLite through FireDAC. It
loads `examples\Shared\DemoModel.bld`, the model the shared `DemoClasses`
unit is generated from, so the classes and their code are the VCL demo's.
`MasterDetailFMX.db` next to the exe is created on the first run; the other
databases and the XML file of `MasterDetail.ini` are not offered here.

New objects are named `Project1`, `Task1` and so on by the model code, and
after the system opens the counters continue from the highest number in the
database, as in the VCL demo.

**Clear All Data** deletes every project (their tasks go with them), **Save
Changes** writes to the database, and **Drop Database** deletes the file and
opens an empty one. Closing the window with unsaved changes asks first.

## No VCL

The project defines `BOLD_NO_VCL`, so Bold's control packs, which
`TBoldGridFMX` builds on, compile without their VCL parts and link no VCL
unit (see `BOLD_VCL` in `Source\Common\Include\bold.inc`). The grid and
the navigator are in `Source\BoldAwareGUI\BoldControls\FMX`, on the
project's search path.

## Running it

Build `MasterDetailFMX.dproj` for Win64 and run it. The project still has
Win32, which compiles but is no longer tested.

The project also has the Linux64 platform (Delphi 13 with FmxLinux). Its
deployment puts `DemoModel.bld` next to the program, where the client looks
for the model first, before `examples/Shared`; the Linux machine needs
`libsqlite3-dev`. The build needs the two FmxLinux workarounds described in
the [Linux64 section](../../../../Compound/Invoicing/FMX/README.md#linux64) of
the Invoicing FMX client's README, which also tells why the program names
`BoldStyleFMX`: FmxLinux's GNOME style on every Linux desktop. Its self-test
passes on Linux64; the
dialogs of Clear All Data, Drop Database, closing and the navigators' Delete
have not been tried by hand there.

`MasterDetailFMX --selftest` shows no window: on a temporary database it
makes projects and tasks through the navigators, selects projects, edits a
cell and a check box in the grids, deletes and takes out through the
navigators (answering their question itself), saves, opens the system again,
sorts and filters, clears and drops, checks what the grids show, writes the
checks to `MasterDetailFMX.selftest.txt` and exits with the number of failed
checks.

## Exceptions and their call stacks

An exception that reaches the application's exception handler goes to
`MasterDetailFMX.log` next to the program, with its call stack, and is then shown;
so does one that no handler takes. The program names `BoldExceptionLogFMX` in
its uses clause, which does that (#130; see `docs/concepts/logging.md`, also
for where the log goes when the program's folder cannot be written). The project
takes [Stacker](https://codeberg.org/sivv/stacker) as its stack-trace provider
(`Tools/BoldStacker.targets`): from the environment variable `STACKER`, else
from a folder `stacker` next to the repository. The frames then name the
routines: with line and file on Windows, from DWARF without lines on Linux64.
When Stacker is not there, the build stops with a message that gives the
commands to clone it, or says to build without it: `STACKER=off`, and the log
then gives the address the exception was raised at, which `MasterDetailFMX.map`
resolves. The self-test checks the report of one exception either way.

## Files

| File | What it holds |
| --- | --- |
| `MasterDetailFMX.dpr` | creates the form; `--selftest` runs the self-test |
| `fMasterDetailMain.pas` / `.fmx` | the handles, grids and navigators |
| `dmMasterDetail.pas` / `.dfm` | the model, the system handle and SQLite persistence |
