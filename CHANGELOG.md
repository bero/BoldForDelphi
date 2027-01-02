# Changelog

All notable changes to Bold for Delphi will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

---

## [Unreleased]

### Fixed
- **Save scripts in the Db Evolution window** saved only the SQL script and left
  out the mapping info script without a message. It now saves both, in the order
  to run them: the SQL script first (#201).
- **The mapping info script could not be run by hand** on SQL Server, PostgreSQL,
  MySQL and MariaDB: an `INSERT` with many rows had a `;` after each row. The
  button Execute was not affected (#201).
- **FireDAC: `String` attributes lost characters outside the Windows code page**,
  such as Chinese or Cyrillic ones in Western Europe: they were saved as `?`. They
  are now sent as Unicode when `SQLDatabaseConfig.TreatStringFieldAsUnicode` is on,
  which is the default. Texts above 4000 characters can be saved too. On SQL Server
  this needs Unicode columns, see below (#203).

### Changed
- **FireDAC with SQL Server:** when the columns are NVARCHAR, set
  `ColumnTypeForString` of `SQLDatabaseConfig` to `NVARCHAR(%d)` and
  `UnicodeStringPrefix` to `N`. With the default, `VARCHAR(%d)`, strings are sent
  as before (#203).
- **FireDAC with Oracle:** strings are now sent as national characters, which may
  keep an index on a VARCHAR2 column from being used. See "Characters outside the
  Windows code page" in `docs/concepts/persistence.md` (#203).

## [27.1.0] - 2027-01-01

The first release since 26.9.0. Version 26.9.1 was prepared but never released;
its changes are part of this one.

### Highlights
- **VCL applications stay supported**, on Delphi 11.3, 12.3 and 13. Upgrading
  takes a few steps; see [Upgrading from 26.9.0](#upgrading-from-2690). Bold is
  now tested as 64-bit programs. Win32 still compiles, but is no longer tested.
- **The core no longer needs the VCL.** Handles, the model and persistence run
  in console programs and services, and on Linux with Delphi.
- **Preview: Lazarus and Free Pascal**, on Windows and Linux: runtime and
  design-time packages, a Zeos database adapter and an OCL editor.
- **Preview: FireMonkey**, on Windows and Linux: a Bold grid and navigator, and
  any LiveBindings control through `TBoldDataSet`.
- **Preview: BoldDraft**, a model editor outside the Delphi IDE that edits
  `.bld` models, checks them and generates the business classes.
- **An exception log**, switched on by naming one unit in the program. With Free
  Pascal it has call stacks; with Delphi it has them when a stack-trace library
  such as Stacker is linked, and otherwise the address of the error.
- **Code-derived attributes follow what they read**: AutoSubscription is on by
  default.
- **Many fixes** in saving, undo, database evolution and validation,
  multi-language strings, the VCL controls and the 64-bit IDE.
- **Every example has a README** that says what works, and most of the examples
  that needed InterBase now run on SQLite.

A preview ships with its tests, but its installation and walkthroughs are
checked less than the VCL's.

### Upgrading from 26.9.0
Check each line; most VCL applications need only the first three. The entries
below have the details.

**Every VCL application**

1. **Rebuild the design-time package** `dclBold`, or install the new one, in
   place of the old one.
2. **Replace Bold's folders on the search path** (#194). The units of each
   subject folder moved from its subfolders into the folder itself, so an
   application names far fewer folders: `Source\Common\Core`,
   `Source\Common\Support`, `Source\Common\Logging` and the others are now
   `Source\Common`. The Delphi design-time units are in one folder,
   `Source\IDE`, which an application does not need, and the units of one
   toolkit in `Source\FMX` and `Source\LCL`. Subfolders remain only for the
   COM units (`COM`, `IDECOM`), the Lazarus units (`IDELazarus`,
   `Common\EnvironmentLCL`), one database adapter (`Persistence\FireDAC`,
   `UniDAC`, `Zeos`), and for `Common\Include` and `Common\Stubs`. No unit
   was renamed. Copy the search path of an example, such as
   `examples\Tutorial\Step1_NewProject\Step1.dproj` (15 folders, before 55),
   and adjust its relative paths; the installation guide describes it in
   step 3, "Let your projects find Bold's source".
   Some applications need more folders than that. When Delphi reports a Bold
   unit as not found (F2613), add the folder that holds the unit:
   `BoldExternalObjectSpaceEventHandler`, for example, also needs
   `Source\Propagator`. `examples\Simple\FirstApplication` names 31 folders.
   Also delete the old `.dcu` files that Delphi left in the subfolders of
   Bold's `Source` folder. While the search path still names the old folders,
   Delphi finds those files and reports an undeclared identifier inside Bold's
   own source instead of a missing unit.
   If you registered `BoldSOAP.tlb` with `tregsvr` (the SOAP and HTTP
   persistence clients and `examples\Compound\ASP` need it), register it
   again from its new place, `Source\Common\BoldSOAP.tlb`, before
   `Source\Common\SOAP`. The old registration points at a file that is gone,
   and the program fails with "Unable to load type library LIBID_BoldSOAP".
3. **Link the VCL environment.** The Bold core no longer links the VCL by
   itself. Bold's VCL controls still link it, and the IDE adds
   `BoldEnvironmentVCL` to the uses clause of a VCL form, frame or data module
   that holds a non-visual Bold component and no Bold control, when it is saved
   or its designer is left for another tab. Add
   `BoldEnvironmentVCL` to one uses clause yourself, for example the project
   file's, when:
    - the application has no Bold-aware control and its forms are not saved
      again in the IDE, or
    - it queues display work through its own `TBoldQueueable` descendants or
      through `AddToPreDisplayQueue` and `AddToPostDisplayQueue`, and links none
      of the units that import the VCL environment.

    Without it, Bold's questions to the user (deleting Bold's tables when the
    database is created, the database validator) raise an error that names
    `BoldEnvironmentVCL`, and informational messages go to the log. The question about deleting one table that is not Bold's does not raise:
    the error goes to the log and the table is kept.

**Only if the application uses it**

- **Multi-language strings (`TBAMLString`): upgrade every program on the
  database together.** They are stored in a new form. The new Bold reads the old
  form, but an older Bold shows a text in the new form as empty, without an
  error. Back up the database first.
- **`TBoldPersistenceProgressNotifier`** is in the new unit
  `BoldPersistenceProgressNotifier`. It is in `Source\Persistence`, which is on the
  search path already. The IDE adds the unit to the uses clause when the form is saved.
- **Code derivations** (`_<Name>_DeriveAndSubscribe`) are now computed again when
  any member they read changes, also without `DefaultSubscribe`. A project that
  wants the former behaviour defines `NoAutoSubscription`.
- **An empty text assigned to a value set or a Boolean** through `AssignValue`
  or `AssignContentValue` raises an error. Before, it silently selected the
  first value.
- **A mapper called directly** (`PMCreate`, `PMUpdate`, `PMDelete`) needs an open
  database transaction.
- **An environment configuration of your own** that derives from
  `TBoldEnvironmentConfiguration` overrides `CreateTimer`.
- **Renamed or removed names:**

    | Before | Now |
    |--------|-----|
    | `BoldInternalVCLConfiguration` | `BoldInternalFrameworkConfiguration` |
    | `BoldLogSQLWide` | `BoldLogSQLWithParams`, which takes a `TStrings` |
    | `TDOMDocument` and the other component wrappers in `Bold_MSXML_TLB` | the interfaces in the same unit, such as `IXMLDOMDocument` |
    | the define `BOLD_UNICODE` | remove the test; it was set for every supported Delphi |

**Console programs, services and FireMonkey**

- **A console program** calls `BoldEffectiveEnvironment.ProcessMessages` in its
  main-thread loop. Without it, `now` and `today` in OCL keep their values from
  the start and the unloader does not run.
- **A Windows service** opens and frees its Bold systems on the main thread, and
  has that thread call `ProcessMessages`. It does not name `BoldEnvironmentVCL`,
  which would show dialogs nobody can answer.
- **A FireMonkey application** names `BoldEnvironmentFMX` in one uses clause.

### Added
- A CI check that the Delphi GUI test runner (`UnitTestGUI.dpr`) compiles the
  test units of the console runner: `UnitTest\sync_gui_dpr.ps1 -Check`, the
  first step of the Windows FPC workflow. Five test units added to
  `UnitTest.dpr` since 2026-11-29 were missing from it and are back;
  `TestVclExceptionReporter` stays in the console runner only. The script
  also keeps the unit search path of `UnitTestGUI.dproj` equal to that of
  `UnitTest.dproj`, which lacked two folders the five units need (#84)
- A CI check that every Delphi design-time package (`dclBold*.dproj`) defines
  `NoObjectSpaceTransactions` in its Base property group, the only place TMS
  Smart Setup reads it, and that `bold.inc` leaves it off for everything
  else: `packages/check_package_defines.sh`, the first step of the Linux FPC
  workflow. The 12.3 package lost the define twice (#85)
- Timers through Bold's environment (#136):
  `TBoldEnvironmentConfiguration.CreateTimer` gives a `TBoldTimer` with the
  API of `TTimer` (`Enabled`, `Interval`, `OnTimer`, periodic, disabled after
  creation), which runs `OnTimer` on the main thread; the caller frees it.
  `BoldEnvironmentVCL` and `BoldEnvironmentLCL` wrap their framework's own
  `TTimer`, so a GUI program runs no timer code of Bold's. In the
  freestanding environment of a console program or service a timer only
  records when it is due, and `BoldEffectiveEnvironment.ProcessMessages`,
  which raised there before, fires the due timers when it is called on the
  main thread, and none on another thread: earliest first, each at most
  once per call, so a timer that an `OnTimer` creates, enables or frees
  does not fire in the same call. An exception from `OnTimer` reaches the
  caller there, and the timer stays scheduled. The OCL evaluator, the
  unloader handle and `TBoldDataSet` make their timers through the new
  `BoldCreateTimer`, which makes none on a thread other than the main
  thread, and none without an environment, before `BoldEnvironment` is
  initialized or after it is finalized. An evaluator made in either case has
  no timer, and its `now` and `today` keep the values they got when it was
  made; an unloader handle that starts in either case does not tick; a
  `TBoldDataSet` re-reads at once for each change, and on another thread it
  leaves alone a timer it made on the main thread. The first time it makes
  no timer on another thread, Bold says so as debug output
  (`OutputDebugString` on Windows, standard error elsewhere).
- `BoldEnvironmentFMX` (`Source/Common/boldenvironmentfmx.pas`,
  #136), the FireMonkey twin of `BoldEnvironmentVCL` and
  `BoldEnvironmentLCL`. An FMX program that names it in one uses clause runs
  on Bold's FMX environment: Bold's display queue is drained from FMX's idle
  handling (`TIdleMessage`), so `Application.OnIdle` stays the program's own;
  Bold's timers are FMX's `TTimer`, which passes an exception from `OnTimer`
  to `Application.HandleException` on Linux too; and `AskUser`, `QueryUser`
  and `InformUser` show FMX dialogs. It is in no package, as the IDE runs
  on the VCL environment. BoldDraftFMX, InvoicingFMX and MasterDetailFMX name
  it and no longer drain the queue from `Application.OnIdle`.
- `BoldStyleFMX` (`Source/Common/boldstylefmx.pas`): an FMX program
  that names it in its uses clause has FmxLinux's GNOME style on Linux on
  every desktop, which selects a row in blue as on Windows. FmxLinux by
  itself chooses its Ubuntu style on an Ubuntu session, with a salmon pink
  selection. The unit loads the GNOME style
  (`TStyleManager.TrySetStyleFromResource('gnomestyle')`) before the first
  form takes its style; FmxLinux's own choice cannot be replaced, as
  TStyleManager keeps the first selection registered. It does nothing on
  Windows; a program that wants FmxLinux's choice does not name it.
  BoldDraftFMX, InvoicingFMX and MasterDetailFMX name it.
- `TBoldGridCore` (`boldgridcore.pas`, in `Bold.lpk`, #140): the part of a
  Bold-aware grid that does not depend on a GUI framework. It holds the
  columns and the OCL expressions of their cells, the rows of a list handle,
  the text of each cell, and the current row, which follows the handle's
  current element both ways. It tells the grid when the rows, a cell or the
  current row changed. It edits cells through their followers (EditCell,
  ApplyCell, DiscardCell, SetCellText), and appends and deletes rows. All of it goes through Bold's followers, as in the
  VCL `TBoldGrid`. It is the base of the FMX grid (#140) and the coming LCL
  grid (#141); no VCL, FMX or LCL unit, tested in both suites without a form.
  On a `TBoldListHandle` it sorts by a column (`SortBy`, `ToggleSort`:
  ascending, descending, off) and filters on each column's `FilterText`
  (contains, case-insensitive). A column whose expression gives a Boolean
  (`IsBoolean`, found as the VCL `TBoldGrid` finds its check box columns) can
  filter on its value instead: `CheckFilter` shows every row (`bcfNone`),
  only those whose value is True (`bcfChecked`) or only those whose value is
  False (`bcfUnchecked`); a null is neither. `CycleCheckFilter` goes through
  the three, as a click on a filter row's check does. A grid draws a Boolean
  cell as a check box from `CellCheckState` (checked, unchecked, null), and
  `ToggleCell` checks an unchecked or null cell and unchecks a checked one,
  written to the attribute at once, as the VCL `TBoldGrid`'s check box
  columns do. Both go through the handle: while the grid
  sorts or filters, its own `TBoldComparer` and `TBoldFilter` are on the
  handle and call the ones that were there before, which come back when the
  grid stops. Ties keep that comparer's order, then the list's; numbers and
  dates sort as values, nulls first. An edited value sorts and filters again.
  A row added by `Append` stays last and visible until another row is
  current.
- `TBoldGridFMX` (`Source/FMX/boldgridfmx.pas`,
  #140), a Bold-aware grid for FireMonkey on `TBoldGridCore`: an FMX
  `TCustomGrid` whose model takes the cells' values from the core, with
  `TBoldGridColumnFMX` columns that hold the OCL expression in
  `BoldProperties`. The selected row and the handle's current element follow
  each other. A cell whose expression can be written to can be edited, and
  `Append` and `DeleteRow` add and delete objects (through the handle's
  `MutableList`, so also on a sorted or filtered handle). A click on a
  column's header sorts by it (ascending, descending, off) and an arrow in
  the header shows it; a column's `FilterText` filters the rows. A click
  selects the whole row, which stays visible when the grid has no focus
  (`RowSelect` and `AlwaysShowSelection` in the default `Options`). The
  filter row (`FilterRow`) is an edit per column under the header: what is
  typed in it is the column's `FilterText`, filtered as it is typed. A
  Boolean column gets a check there instead (`TBoldGridFilterCheckFMX`, the
  column's `CheckFilter`): a dash for every row, a check mark for only the
  checked rows, an empty box for only the unchecked rows; a click or Space
  goes to the next, and its hint says what a click gives. `FilterRowShortCut`
  (Ctrl+F unless the form says otherwise, `scNone` for no key) shows and
  hides the filter row, in the grid and in the row itself (`ToggleFilterRow`
  in code); a shown row takes the focus in the selected column's filter, and
  a hidden row keeps its filters. A Boolean column's cells are check boxes
  (`TBoldGridColumnFMX.IsCheckBoxColumn`), drawn as the filter row's check:
  a check mark for True, an empty box for False, a dash for null. A click on
  the box or Space toggles the value (`ToggleCell`) when the grid, the
  column and the cell can be edited, and no text editor opens on such a
  cell. The
  grid's presentation, `TStyledBoldGridFMX`, is FMX's styled grid with that
  row. At design time it is in the new package `dclBoldFMX` (Delphi 11.3,
  12.3 and 13; it requires `dclBold`): on the Bold Controls page of FMX
  forms, with an Items Editor that adds Bold columns. Its tests are in a new DUnitX program for Bold's FMX
  controls, `UnitTest/FMX/UnitTestFMX`, which uses FMX and not the VCL.
- `BoldExceptionTrace` (`Source/Common`, #130): an exception with its
  call stack, for Bold's log (`BoldLogException`, `BoldExceptionReport`,
  `BoldExceptionCallStack`). Bold names no stack-trace library: under Delphi it
  reads `Exception.StackTrace`, which a provider such as Stacker fills, and
  gives the raise address when there is none; under Free Pascal it reads the
  RTL's own frames, up to 64 instead of the RTL's 16 (`-gl` for names and
  lines). The Free Pascal test programs
  are now compiled with `-gl`.
- `BoldExceptionLog` (#130): naming one unit early in a program's uses clause
  switches on its exception log. `BoldExceptionLogVCL`, `BoldExceptionLogFMX`
  or `BoldExceptionLogLCL` in a GUI program, `BoldExceptionLog` alone in a
  console program. The exceptions the application's message loop handles go
  to the log with their call stacks before they are shown; a handler the
  program sets in `Application.OnException` at start-up is called instead of
  the dialog. An exception that no handler takes (the program's main block, a
  console program) is logged by the RTL's last-resort handler
  (`System.ExceptProc`) before the program ends; so is one raised in the
  initialization or the finalization of a unit after it, which Delphi itself
  reports only as `Runtime error 217 at <address>`. The log file is
  `<program>.log` next to the program, `<program>-<process id>.log` when
  another instance holds that file, and the same two in the user's folder for
  logs when the program's folder cannot be written. `TBoldFileLogSink` takes
  several files and writes to the first that opens;
  `BoldUnhandledExceptionReport` gives the report of an unhandled exception;
  `BoldCurrentProcessId` is new in `BoldPlatform`.
- `TBoldDbValidator`: an exception in one of its worker threads still goes
  to `Errors`, and now also to Bold's log with its call stack (#130). A
  thread's exception never reaches the global exception handler: the RTL
  keeps it in the thread's `FatalException`.
- The model editor's clients write their exceptions with call stacks to a log
  file next to the program (#130), now through `BoldExceptionLogLCL` and
  `BoldExceptionLogFMX`; `TdmModelEditor.StartLogFile` and `LogException` are
  gone.
- So do the examples' clients (Invoicing LCL and FMX, Master-Detail FMX), each
  through the framework unit of `BoldExceptionLog`; the
  Invoicing console runner prints the call stack of an exception that stops
  it (#130).
- The FMX programs of this repository take Stacker as their stack-trace
  provider (`Tools/BoldStacker.targets`, #130): from the environment variable
  `STACKER`, else from a folder `stacker` next to the repository. When it is
  not there the build stops with a message that gives the commands to clone
  it at the tested commit, or how to build without it (`STACKER=off`).
- Lazarus packages in `packages/Lazarus` (#117): `Bold.lpk`, the
  framework-neutral runtime that builds with Free Pascal; `BoldLCL.lpk` with
  `BoldEnvironmentLCL`, the LCL twin of `BoldEnvironmentVCL`; and
  `BoldZeos.lpk` with the Zeos database adapter. The Invoicing example shows
  them: an LCL client with `TDBGrid`s over `TBoldDataSet`, and a
  `TDBLookupComboBox` that picks the customer of an invoice, a single link
  through two datasets
  (`examples/Compound/Invoicing/LCL`) and a console runner on SQLite through
  Zeos (`examples/Compound/Invoicing/Zeos`). GitHub Actions builds both with
  lazbuild and runs them on every push. The design-time package `dclBold.lpk`
  puts the handles, the model, the persistence handles and `TBoldDataSet` on
  the Lazarus component palette, with the icons of the Delphi palette, and
  `dclBoldZeos.lpk` adds `TBoldDatabaseAdapterZeos`. `Expression` of the
  handles and of a `TBoldDataSet` field opens Delphi's OCL editor as an LCL
  dialog: the parser messages under the expression, the members and
  operations that can follow it at the right, the variables at the left. `TBoldDataSet` has the commands
  of Delphi's component editor in the form designer: Fields Editor (the
  field descriptions, also on a double click), Create default fields and
  Clear all columns. `TBoldModel` has the command Load model from file,
  which reads a `.bld` file into the model of the form. A project that gets
  a Bold component in the form designer requires the runtime package, not
  the design-time package. The other property and component editors of the Delphi
  package are not ported
- Bold's OCL editor for the LCL is in the runtime package `BoldLCL`
  (`BoldOclExpressionDialogLCL`, with `BoldEditOclExpressionLCL`), so an LCL
  application can open it, as an FMX one opens `BoldEditOclExpressionFMX`; it
  was part of the design package's property editor. The Invoicing LCL client
  has the Edit OCL button of the FMX client, and the FMX client has its
  components in the form file, so the two forms are alike. The lines of a
  draft invoice are edited in the grid, with New invoice and Post invoice
  (#117)
- `TBoldDataSet` is on the Delphi component palette (page Bold Misc), with
  its component editor: Fields Editor, Create default fields, Clear all
  columns. The design package `dclBold` registers it, as the Lazarus package
  does, so a form can hold the datasets that FMX's LiveBindings and the
  data-aware controls show (#117)
- The Invoicing FMX client (`examples/Compound/Invoicing/FMX`) has the Linux64
  platform (#117): the project deploys `Invoicing.bld` next to the program,
  where the client now looks for the model first
- The Delphi test suite builds and runs on Linux64: `UnitTest\build.ps1
  -Platform Linux64` builds the console runner, and `UnitTest/README.md` says
  how to run it. Test units whose subject is Windows only are empty there, and
  the leak checks count through a wrapper around libc's `malloc` (#117)
- Memory checks for both test suites, each failing on a leak or a use of freed
  memory with the stack trace or line that caused it (#117):
  - `UnitTest\check_memory.ps1` runs the Delphi suite under FastMM4 in
    FullDebugMode (build configuration `DebugFastMM4`). FastMM4 is an optional
    dependency through the `FastMM4` environment variable, not distributed
    with Bold; normal builds do not need it. `-Run <filter>` (or
    `--run:<filter>`, in any shell) checks a part of the suite; a run in which
    no test ran fails.
  - `BOLD_HEAPTRC=1 sh UnitTest/FPC/build.sh` runs the Free Pascal suite under
    heaptrc, which the GitHub Actions job does on every push.
- XML streaming builds on Delphi's cross-platform `Xml.xmldom` with the OmniXML
  vendor for Delphi targets other than Windows, so the runtime core no longer
  needs MSXML or COM there. Windows keeps MSXML; defining `BOLD_XMLDOM` selects
  the new backend on Windows too, for example to test it (#117)
- Bold's OCL editor as an FMX dialog for Windows, macOS and Linux (#124):
  `BoldOclExpressionDialogFMX` (`Source/FMX`), with
  `BoldEditOclExpressionFMX` to open it on an expression. It and the Lazarus
  dialog are views over the new `TBoldOclEditorState` in
  `BoldOclExpressionCheck`, which holds the expression, the check, the lists,
  the filter and the member options between the user's steps, so the two
  share that logic and their captions (in `BoldCoreConsts`). The Invoicing
  FMX client opens it with **Edit OCL**, and its `--selftest` drives it; the
  state has tests `TTestBoldOclEditorState` (Delphi and Free Pascal)
- The Free Pascal and Lazarus `build.sh` scripts (`UnitTest/FPC`, the
  Invoicing examples `FPC`, `LCL` and `Zeos`, `packages/Lazarus/tests`) also
  run in Git Bash on Windows. `Tools/fpc-env.sh`, which they read, gives the
  Windows programs `fpc` and `lazbuild` paths in the form `C:/...`, keeps Git
  Bash from rewriting their arguments, finds Free Pascal and lazbuild in the
  Lazarus folder (`C:\lazarus` or `LAZARUS_DIR`) and builds the LCL for win32;
  on Linux it does nothing (#117)
- The Free Pascal test suite also runs on PostgreSQL through the Zeos
  adapter, next to SQLite. The engine is chosen as for the Delphi tests:
  `BOLD_TEST_ENGINE`, otherwise `[Database] Engine` in `UnitTest.ini`;
  `BOLD_TEST_PG_SERVER` and `BOLD_TEST_PG_PORT` override the host and the port
  of `[PostgreSQL]` there, and the test databases are created when the server
  does not have them. The Linux job of GitHub Actions runs the suite once
  more on a PostgreSQL 18 service container on every push. On the Delphi
  side the FireDAC test bases now create their database on PostgreSQL too,
  the batch query and database copy fixtures run there, and
  `run_matrix.ps1` has a FireDAC x PostgreSQL row. With that the whole suite
  passes on PostgreSQL 18 with Delphi (FireDAC and UniDAC, Windows; FireDAC
  on Linux64) and with Free Pascal (Zeos, Linux and Windows) (#117)
- The components that run off Windows are offered for Linux64 on the Delphi
  palette (#117): 43 non-visual classes carry `pidLinux64` in their
  `ComponentPlatformsAttribute` (the handles, the persistence handles, the
  FireDAC adapter, `TBoldModel`, `TBoldDataSet` and the string, integer and
  float renderers), so they can be dropped on a data module or form while
  Linux 64-bit is the active target; before they were greyed out there. The
  VCL controls and the COM, SOAP, HTTP, propagator and DevExpress components
  stay Windows-only, and macOS is not in the set yet.
  `Test.BoldComponentPlatforms` keeps the list: it is part of the Linux64
  build of the test runner, so a listed class must compile there.
- The Master-Detail demo in FireMonkey
  (`examples/Simple/ObjectSpace/MasterDetail/FMX`, #117): the handle chain of
  the VCL demo, with each handle feeding a `TBoldDataSet` that LiveBindings
  binds to an FMX grid and a `TBindNavigator`. It has its own framework-neutral
  data module on SQLite and shares the model and its classes with the VCL
  demo; `MasterDetailFMX --selftest` drives it without a window.
- A standalone model editor, begun (`Tools/ModelEditor`, #128): the part
  without user interface opens a `.bld` file, saves it and generates the
  business classes, as the Delphi IDE's Save and Generate does, with Delphi
  and with Free Pascal. A data module that the LCL and the FMX client share
  holds the Bold handles on the model, the datasets of its classes and of the
  attributes of the selected class, the commands (new, open, save, generate,
  add and delete a class or an attribute) and the question about unsaved
  changes; it uses no VCL, LCL or FMX unit. The LCL client
  (`Tools/ModelEditor/LCL`) shows the classes and the attributes of the
  selected class in two `TDBGrid`s that edit them in place, with a menu and
  buttons for the commands; `BoldDraftLCL model.bld` opens a model. The
  tests run in the Delphi and the Free Pascal test programs of the tool, and
  in CI on Linux and Windows with the LCL client's self-test. The FMX client
  (`Tools/ModelEditor/FMX`, Win32, Win64 and Linux64) has the same grids,
  bound to the shared datasets through LiveBindings, the same commands and a
  self-test; `check_no_vcl.ps1` checks that it links no VCL unit.
- The standalone model editor checks the model (#128): Model > Check
  consistency runs Bold's `TBoldUMLModelValidator` with the document's type
  names, as the IDE's Tools > Consistency Check does, with the checks of the
  Delphi names that the IDE's Save and Generate adds. Both clients list the
  findings (severity, description, element) in a read-only grid with their
  numbers in its label, and a double click on a finding selects its class,
  or its attribute in its class. `TBoldModelDocument.Validate` and the shared
  data module's `Validate`, `bdsViolations`, `ValidationSummary` and
  `SelectViolationElement` do it without user interface.
- The standalone model editor's class and attribute grids are read-only;
  a class and an attribute are added and changed in a dialog of each client
  (#128), opened by Add, Edit or a double click: the class dialog edits the
  name, the superclass (any class but the class itself and its subclasses;
  the root class of a boldified model keeps none), persistent and abstract,
  the attribute
  dialog the name, the type (picked from the type names, or typed),
  persistent and derived. Cancel on Add adds nothing. The shared data module
  fills and takes the dialogs' values (`ClassValues`, `NewClassValues`,
  `ApplyClassValues`, `AddClass(Values)`, `GetSuperclassNames`, the same for
  attributes,
  `GetTypeNames`).
- The standalone model editor edits associations (#128). Beside the
  attributes, each client shows the roles of the selected class (role, class,
  multiplicity, navigable, aggregation, association, derived) in a read-only grid;
  Add association, Edit association (or a double click) and Delete
  association work through an association dialog with the association's
  name, the other class and a box per direction, each with role name,
  multiplicity, navigable and aggregation. Delete removes the association
  with both its ends. A finding about a role selects it in the class that
  navigates it. The shared data module does it without user interface
  (`bdsRoles`, `AssociationValues`, `NewAssociationValues`, `GetClassNames`,
  `ApplyAssociationValues`, `AddAssociation`, `DeleteAssociation`).
- The standalone model editor is named **BoldDraft** (#128). Its programs are
  `BoldDraftLCL` and `BoldDraftFMX` (before `ModelEditorLCL` and
  `ModelEditorFMX`, with the projects `BoldDraftLCL.lpi` and
  `BoldDraftFMX.dproj`), and the window title is "BoldDraft". The folder
  `Tools/ModelEditor`, its units and the test programs keep their names.
- The standalone model editor shows the members of the selected class on
  three tabs (#137, part of #128): Attributes, Links (the roles the class
  navigates, before beside the attributes) and Methods. Methods is new, a
  read-only list of the class's operations with their parameters as Delphi
  writes them, the return type, whether it is a class method and the Delphi
  operation kind. The windows are back to their earlier width (LCL 960, FMX
  1000). A double click on a finding shows the tab of what it is about. The
  shared data module has `bdsOperations`, `CurrentOperation`,
  `SelectOperation` and `ViolationElementKind`.
- The standalone model editor edits derivations (#128). The attribute dialog
  has the derivation of a derived attribute (the tagged value
  `Bold.DerivationOCL`), and the association dialog has Derived and the
  derivation of each role. A derivation is typed in a memo or edited with
  Bold's OCL editor (the LCL or FMX dialog) through the button beside it. The
  OCL editor checks it in the class the IDE's editor uses: the class of the
  attribute, or the class that navigates the role.
  - Persistent and Derived exclude each other, as in the IDE. An association
    made derived is no longer persistent; one that is derived no more becomes
    persistent when both its classes are.
  - A derived member with an empty derivation is derived in Delphi code, as
    in Bold. The dialogs say so under the empty field, with the method the
    code generator declares for it (`_<Name>_DeriveAndSubscribe`).
  - An expression nobody edited is given back as it was, also when a memo
    changes its line breaks, so opening and confirming a dialog is no change.
  - `TBoldModelDocument.SystemTypeInfo` and the data module's `OclContext`
    give the OCL editor its context. That is the model as Bold's object space
    sees it, made again after a change. A new model is flattened and
    boldified only while the context is made, as for `Validate`.
- BoldDraft, the standalone model editor, has a Show inherited checkbox
  (#128). Checked, the Attributes, Links and Methods tabs also show the
  members of the selected class's superclasses up to the root, the root's
  first, with an Owner column that names the class each member belongs to.
  The Owner column is not shown otherwise. Edit and Delete on an inherited row
  change the member in the class that declares it, and its dialog and OCL
  editor work in that class. The Attributes tab has a Reverse derived column
  (the tagged value `Bold.ReverseDerive`). The shared data module has
  `ShowInherited` and `OwnerName`.
- BoldDraft adds, edits and deletes the methods of a class (#143, part of
  #128). The Methods tab and the Model menu have Add method, Edit method and
  Delete method, and a double click on a method edits it. The method dialog
  edits the name, the parameters, whether it is a function and its return
  type, the visibility, whether it is a class method, and the Delphi kind
  (Common, Virtual, Override, Dynamic or Abstract: the tagged value
  `Bold.OperationKind`). Its grid lists the parameters with their keyword
  (const, var, out or none), name and type. The fields under the grid edit
  the selected parameter, and Add, Delete, Up and Down change the list. A
  type is picked from the classes of the model and the common Delphi types,
  or typed. OK is enabled while nothing is missing, and the dialog says what
  is missing. Both clients have the dialog. The Parameters column of the
  Methods tab shows the keywords. The data module has `MethodValues`,
  `NewMethodValues`, `ApplyMethodValues`, `AddMethod`, `DeleteMethod` (which
  asks first), `GetMethodTypeNames` and `GetMethodKinds`.
- BoldDraft's boxes that take a typed text (the type of an attribute, a
  parameter or a return value, and the multiplicities of an association)
  complete a typed beginning from their list, ignoring case: `boo` becomes
  `Boolean`, with the completed part selected, in both clients. LCL's
  `AutoComplete` does it; FMX's `TComboEdit` completes only in the same case
  by itself, so the FMX dialogs first give the typed text the case of the
  item (`ModelEditorAutoCompleteFMX`, `ModelEditorCompletion` in the data
  module).
- `TBoldEnvironmentConfiguration.InformUser`, `AskUser` and `QueryUser` have
  an overload that takes the arguments of `Format`:
  `BoldEffectiveEnvironment.InformUser(sText, [Value])` formats the text and
  passes it to the environment's `InformUser`; `AskUser(sQuestion, [Value])`
  and `QueryUser(sTitle, sQuery, [Value])` do the same and return the answer
  (`QueryUser` formats the query, not the title). Bold's environments (VCL,
  LCL, freestanding) declare their overrides `overload; override;`; an override
  without the directive keeps working. `BoldFileHandler`, `BoldSnooperHandle`,
  `BoldPSDescriptionsSQL` and `BoldDbStructureValidator` call the overloads.
- A database client library that cannot be loaded, such as a missing
  `libpq.dll`, is reported as `EBoldDatabaseClientLibraryError` (new error type
  `bdetClientLibrary`) instead of "Unknown Error" (#133). Its message says what
  to do: the bitness the library needs, where this platform's loader looks for
  it (Windows: the program's folder and the PATH; Linux: the system library
  folders and `LD_LIBRARY_PATH`, not the program's folder), and the setting that
  can name it with its full path; the driver's own message follows in
  parentheses and stays in `OriginalExceptionMessage`. The FireDAC adapter
  recognises `er_FD_AccCantLoadLibrary`, the Zeos adapter its "library not
  found" and "not compatible" errors, the UniDAC adapter the plain exception
  "Cannot load ..." of its providers (InterBase, Oracle, SQL Server OLE DB, ODBC,
  SQLite, MongoDB; the PostgreSQL and MySQL providers load no client library).
  `BoldCheckClientLibrary(LibraryName, LibrarySetting)` (`BoldDBInterfaces`)
  checks a library before a program connects: it loads and unloads it and
  returns `''` or the same text, on Windows with the file's bitness when it is
  the other one. It opens no connection and shows nothing; a program can pass
  the text to `BoldEffectiveEnvironment.InformUser`. `BoldTryLoadLibrary`
  (`BoldPlatform`) is the loader call behind it: it returns whether the library
  loaded and the loader's reason, and on Windows a file that is no valid image
  shows no system "Bad Image" message box.
- `TBoldNavigatorFMX` (`Source/FMX/boldnavigatorfmx.pas`,
  #146), a Bold navigator for FireMonkey: first, prior, next, last, insert,
  delete, move up and move down on a list handle, as the VCL `TBoldNavigator`
  has them. With `Grid` set to a `TBoldGridFMX` on the same handle, Insert goes
  through the grid, so the new row stays in place. It is in `dclBoldFMX`, on
  the Bold Controls page of FMX forms. What the buttons do is in
  `TBoldNavigatorCore` (`boldnavigatorcore.pas`), which uses no GUI framework.
- BoldDraftFMX has a dark style next to the light one, chosen in
  File > Settings, with a header bar and a sidebar of icons (#147).
- `TBoldDbDataValidator.CorruptObjectsAction` chooses the remedy for a corrupt
  object: delete it (`caDelete`, the default, as before) or insert the missing
  row (`caInsert`), which could not be reached before (#107).
- Example `examples/Simple/FirstApplication`: the finished program of the First
  Application guide, to compare with your own (#150)
- Win64 packages for Delphi 12 and 13 in the DPM specification. DPM derives the
  platforms a package supports from its build and design entries rather than from
  `targetPlatforms`, so declaring Win64 there is what `dpm install
  -platforms=Win64` needed (#87)
- An OCL workbench demo, and a Database menu that lets the demos switch engine
  with their preconditions checked first
- A generated class reference converted from the Bold 4.0 help file
- A README for every example, recording which ones no longer run as shipped
- Conway gained a usable interface: load, save, draw and help
- **BoldModelEditor** (`Tools/ModelEditorVCL`, #150): the VCL model editor of
  the Delphi IDE as a Windows program of its own. It debugs the model editor,
  its plugins and the database evolutor without a second Delphi IDE; its README
  has the steps. It is for work on Bold itself. To edit the model of an
  application outside the IDE, use BoldDraft.

### Changed
- The Delphi GUI test runner (`UnitTestGUI.dproj`) is a 64-bit program by
  default, as the console runner is: Win64 is a target platform of the
  project and its default, and Win32 still builds. Until now the project
  had Win32 only, so `UnitTest\build.ps1 -GUI` failed on the script's Win64
  default (F2613, unit `Windows` not found). Both runners now find the same
  tests; the 32-bit one lacks the test that needs an address above 2 GB (#84)
- `TBoldDerivedHandle` no longer tests the `ATTRACS` define. Like the cursor,
  expression, filtered and sorted handles since 26.1.0, it always times its
  derivation through `BoldPerformanceStub`, whose methods do nothing. No unit
  in `Source/Handles` tests `ATTRACS` any more (#18)
- `TBoldPMString.CreateFromMold` no longer sets `AllowNull` again when an
  `EmptyStringMarker` is set. The 26.8.0 fix for #11 did nothing: the base
  mapper already takes `AllowNull` from the model, and did before that fix,
  so a nullable string column was nullable with a marker too. A test now
  covers it; the ORA-01400 reported in #11 had another cause (#11)
- BoldDraft's LCL and FMX clients share their commands (#144, part of #128):
  `TModelEditorCommands` (`Tools/ModelEditor/Core/BoldModelEditorCommands.pas`)
  does what each client's actions did in code written twice: New, Open,
  Save, Save as, Generate, Type names, Settings, Validate, and Add, Edit and
  Delete for classes, attributes, associations and methods. It asks the
  client for its dialogs through `IModelEditorDialogs`, which each main form
  implements with its own controls. `TModelEditorScriptedDialogs` answers
  without a window, for the clients' self-tests and for
  `Test.BoldModelEditorCommands` (23 tests, in the Delphi and the Free
  Pascal test program). The checks of the two self-tests on the model and
  the commands moved there, tested once instead of twice; each self-test
  keeps its checks on its controls, its dialogs and the program. Core also says which commands are enabled
  (`TModelEditorCommand`, `CanExecute`, `Execute`: each client maps its
  actions to the commands, and every such action runs through one
  `CommandExecute`) and what the labels, the status line and the question
  about unsaved changes say, and a small model per dialog
  (`BoldModelEditorDialogModels`: class, attribute, association, method and
  settings) holds the dialog's values and says what it allows and what is
  missing; each dialog of the two clients only copies values between its
  controls and its model (`Test.BoldModelEditorDialogModels`, 10 tests).
  That copying is written once too: a binder per dialog
  (`BoldModelEditorDialogBinding`) copies between the model and the
  controls, which each client wraps in small classes
  (`ModelEditorControlsLCL`, `ModelEditorControlsFMX`); a dialog keeps only
  what its toolkit alone has (`Test.BoldModelEditorDialogBinding`, 6 tests,
  with fake controls). What the two main forms did alike when they start is
  written once as well: a `TModelEditorClient` (`BoldModelEditorClient`)
  holds the data module, the settings and the commands, with scripted
  dialogs in a self-test run, and each form finds the action of a command by
  its name. `TModelEditorSelfTest` holds what the two self-tests share: the
  log, the count of the failed checks, the temporary folder and the checks
  of exceptions (`Test.BoldModelEditorClient`, 5 tests). The self-tests
  dropped the dialog checks that those tests cover and keep the ones on
  their controls and handlers. The clients look and work as before.
- BoldDraftFMX (`Tools/ModelEditor/FMX`, #128) shows the classes, the
  members of the selected class and the findings in Bold's FMX grid,
  `TBoldGridFMX` (#140), on the list handles of the shared data module,
  instead of `TStringGrid`s bound to its datasets through LiveBindings. A
  click on a header sorts by the column, and the class grid has a filter row.
  The data module takes what is selected from the handles
  (`CurrentClass` and the others), which a dataset moves as it scrolls and a
  Bold grid moves itself; `SelectClass` and the others move the dataset too
  when it is not on the element, as after a rename has ordered the roles
  again.
- `TBoldListHandle.BoldFilter`: assigning the filter the handle already has
  filters the list again, as assigning the same `BoldComparer` sorts it
  again; before, it did nothing. A filter whose condition changed can be
  applied that way (#140, the column filters of the Bold grids).
- The Free Pascal builds compile Bold without warnings; a clean build of the
  test program had 2684. 2633 of them were four kinds that `bold.inc` now
  switches off for Free Pascal, saying why: the implicit string conversions
  between Free Pascal 3.2's AnsiString RTL and Bold's UnicodeString (4104,
  4105), constructors that are not public (3018) and the result of a function
  that only raises (5033); the repository's Free Pascal builds pass them with
  `-vm` as well. The other 51 were fixed: casts to crackers go through their
  base class, managed results are set before `SetLength`,
  `FormatSettings.DecimalSeparator`, and the .NET-only
  `UNSAFE_CODE`/`UNSAFE_CAST` directives are gone.
- Free Pascal's hints and notes too. `bold.inc` (and the `-vm` of the
  repository's Free Pascal builds) switches off the kinds that are noise in
  Bold, saying why: unused parameters (5024, nearly all in overrides and
  callbacks), RTL routines the compiler does not inline (6058), the variables
  of Bold's guard (`G := TBoldGuard.Create(List1, List2)`: 5057, 5091, 5027)
  and pointer/ordinal casts (4055); the Lazarus packages also 5023 for their
  generated main units. The rest were fixed: 79 unused units are gone from
  uses clauses (`BoldTraceLog` in `BoldOcl` stays for the `ATTRACS` build;
  for Delphi only, `Types` stays in six units, which Delphi needs to inline
  `TList.Remove`, and `Windows` in `BoldExternalObjectSpaceEventHandler`),
  unused constants and types are gone, overrides have their
  parent's visibility, and routines that only write a parameter declare it
  `out`. What remains is in generated code, in data modules whose uses clause
  the Delphi IDE keeps, and in Free Pascal's `Generics.Collections`.
- AutoSubscription is on in every build, with Delphi and Free Pascal, in
  programs and in the design-time packages. `bold.inc` switched it off
  (`NoAutoSubscription`) in every build without the `Attracs` define, so a code
  derivation that read members without subscribing to them (`DefaultSubscribe`)
  was not computed again when they changed; now it is. A project that defines
  `NoAutoSubscription` switches it off. See `docs/concepts/derived-attributes.md`.
- The Lazarus package `Bold.lpk` holds the code generator (`BoldGen`, the
  Delphi templates, `BoldTemplateExpander`, `BoldFileHandler`), so a Lazarus
  program can generate the business classes of a model; the standalone model
  editor's LCL client does (#128).
- The OCL editor (`BoldOclPropEditor`) takes its checking, parser messages
  and lists of members, operations and variables from the new unit
  `BoldOclExpressionCheck` (`Source/ObjectSpace`), which the Lazarus OCL
  editor uses too, so there is one copy of that logic (#124). The form shows
  what it showed before; a line of the list now carries its OCL symbol
  through the filter. New tests `Test.BoldOclPropEditor` (the form, Windows)
  and `Test.BoldOclExpressionCheck` (the unit, Delphi and Free Pascal)
- The parts of `BoldControlPack`, `BoldStringControlPack` and `BoldGUI` that
  need the VCL (`DrawOnCanvas`, the renderer's `OnSetFont`/`OnSetColor`, the
  popup menu, the lookup of the hosting form) are compiled only under the new
  define `BOLD_VCL`, which `bold.inc` sets for Delphi on Windows. Without it
  the followers and `TBoldDataSet` link no VCL unit, so `TBoldDataSet` now
  builds and passes its tests on Linux64 too. A Windows project defines
  `BOLD_NO_VCL` to leave the VCL parts out, for example an FMX application.
  Without the VCL the application drains the display queue itself
  (`TBoldQueueable.DisplayAll`), and `FindHostingForm` returns nil, so
  `ApplyAllMatching`/`DiscardChangeAllMatching` match no form. `BOLD_NO_VCL`
  was removed in 956a3ad, when the core stopped needing it; it is back with
  this narrower meaning (#117)
- `TBoldOcl` refreshes its `today` and `now` variables with one timer of
  Bold's environment instead of two VCL `TTimer`s, so `BoldOcl` no longer
  imports `ExtCtrls` (#119, #136). The timer comes at every full minute and
  sets `today` too when the date has changed; a variable is set only when
  its value changes.
- `TBoldUnloaderHandle` ticks with a timer of Bold's environment instead of a
  VCL `TTimer`, so `BoldUnloaderHandle` no longer imports `ExtCtrls`, and the
  unloader also runs in console programs and services, on Linux too (#117,
  #136). The timer runs only while the unloader is active.
- `TBoldDataSet` refreshes after Bold-side changes with a timer of Bold's
  environment instead of a VCL `TTimer`, so `BoldDataSet` no longer imports
  `ExtCtrls` or `BoldEnvironmentVCL` (#117, #136). As before, the first
  change re-reads the records at once, and the ones within the next 100 ms
  together after that. On a thread other than the main thread it has no
  timer and re-reads at once for each change; before, it made its timer
  there. A change that reaches it while it reads a row on that thread shows
  with its next re-read.
  **Action needed** for these three: nothing in a VCL or LCL application. A
  console program calls `BoldEffectiveEnvironment.ProcessMessages` in its
  loop on the main thread to get their timers; without it `now` and `today`
  keep their values from the start, the unloader does not run, and a dataset
  re-reads only on the first change. An FMX application names
  `BoldEnvironmentFMX` in one uses clause; without it the application runs
  on the freestanding environment, and nothing calls its `ProcessMessages`.
  Bold makes its timers on the main thread only, so a program opens and
  frees its Bold systems there: on another thread `now` and `today` keep
  their values and the unloader does not run. A Windows service opens and
  frees them through `TThread.Synchronize` in `OnStart` and `OnStop`, and
  has the main thread call `BoldEffectiveEnvironment.ProcessMessages`, for
  example by passing it to `TThread.Queue` from the loop of its `OnExecute`.
  It does not name `BoldEnvironmentVCL`: that would fire the timers too, but
  its `InformUser`, `AskUser` and `QueryUser` show VCL dialogs, which nobody
  can answer in a service. A Bold system's OCL evaluator is made with its
  first OCL, on the thread that evaluates it. An environment configuration
  of an application's own that derives straight from
  `TBoldEnvironmentConfiguration` overrides `CreateTimer`, or derives from
  `TBoldFreestandingEnvironmentConfiguration` instead: without it the first
  OCL evaluation raises an `EBold` that names the class and says so. Bold's
  own environments have it.
- `TBoldPersistenceProgressNotifier`, which shows fetch and update progress in
  VCL controls, moved from `BoldPersistenceNotifier` to the new unit
  `BoldPersistenceProgressNotifier` (`Source\Persistence`, part of
  `dclBold`). `BoldPersistenceNotifier` with `TBoldPersistenceNotifier` imports
  no VCL unit now and compiles for every platform and for Free Pascal (#117).
  **Action needed:** a unit that declares a `TBoldPersistenceProgressNotifier`
  adds `BoldPersistenceProgressNotifier` to its uses clause; the IDE does so
  when the form is saved. Forms load unchanged, the class name is the same.
- `BoldSnooperHandle` and `BoldIDAdderHandle` import no dialog unit (#117).
  The snooper handle's design-time note that `MachineName` moved to
  `TBoldPropagatorHandleCom` goes through `BoldEffectiveEnvironment.InformUser`;
  in the IDE that is a plain message box, without the warning icon.
  `BoldIDAdderHandle` listed `Dialogs` without using it.
- `TBoldExternalObjectSpaceEventHandler` has its `PropagatorHandle` property
  only on Windows, where the COM propagator exists. So `BoldExternalObjectSpaceEventHandler`
  and `BoldExpressionSubscriber` (`TExpressionSubscriber` listens to the handler)
  no longer pull in the propagator's COM type library, and they compile for every
  platform and for Free Pascal (#117). The handler only kept that reference and
  never used it, so nothing changes on Windows; the UDP broadcaster feeds the
  handler without a propagator.
- `BoldEnvironment` no longer links the VCL environment into every application.
  A GUI framework unit registers its environment with
  `BoldRegisterFrameworkEnvironment`. `BoldEnvironmentVCL` does so, and the
  units that need it import it: the Bold-aware VCL controls, `BoldControlPack`
  (so the DevExpress Bold controls too), `BoldListenerHandle`,
  `BoldUDPModificationBroadcaster` and `BoldComEventQueue`. Without a framework
  environment the freestanding environment now provides a queue, which the
  application drains itself with
  `TBoldQueueable.DisplayAll` or `PerformPreDisplayQueue` (#118)
  **Action needed:** a VCL application that queues display work through its own
  `TBoldQueueable` descendants or `AddToPreDisplayQueue`/`AddToPostDisplayQueue`,
  and links none of those units, must add `BoldEnvironmentVCL` to one uses
  clause. `BoldInternalVCLConfiguration` is renamed
  `BoldInternalFrameworkConfiguration`.
- The Bold core links no GUI framework: `BoldComponentValidator` no longer imports
  `BoldEnvironmentVCL`, so handles, the model and persistence no longer pull the
  VCL into an application, and a console, service or FMX program built on them
  links no VCL unit (#117). In the IDE, saving a VCL form, frame or data module
  that holds a non-visual Bold component and no Bold control, or leaving its
  designer for another tab, adds `BoldEnvironmentVCL` to its uses clause; Bold's
  VCL controls import it as before. The IDE treats a data module
  without a class group as VCL, so a data module that a console, service or FMX
  program shares declares `{%CLASSGROUP 'System.Classes.TPersistent'}` in its
  implementation section, as the Invoicing example's `dmInvoicing` now does.
  When a function needs a GUI framework and none is registered, the error now
  names the unit to link.
  **Action needed:** a VCL application with no Bold-aware control whose forms are
  not saved again in the IDE adds `BoldEnvironmentVCL` to one uses clause.
  Without it the application runs on the freestanding environment, where Bold's
  questions to the user (deleting tables when the database is created, the
  database validator) raise that error and informational messages go to the log.
- Most of the original Boldsoft examples that used InterBase (IBX) run on
  FireDAC with SQLite, so they need no database server. Each README says what
  works, and names the issue for what does not (#135)
- Generated SQL Server scripts (evolution, database creation, the validator's
  remedies) separate their statements with `GO`. A script that dropped two
  columns declared the same variable twice in one batch, which SQL Server
  rejects
- The ASP example is ported off IBX to FireDAC with SQLite, so it builds with
  nothing installed; its README now documents hosting the ISAPI extension under
  IIS
- The OCL Explorer is ported off DevExpress onto `TBoldGrid`, taking the
  executable from 26.7 MB to 10.6 MB
- The GUI uses Segoe UI 9 pt throughout
- Releases ship the Win32 design BPLs only, with the reasoning recorded in the
  release checklist (#87)
- Bold is listed on the TMS Smart Setup community registry; installing with
  Smart Setup and with DPM is documented (#87)
- Documentation is consolidated: ROADMAP.md is the single roadmap, CHANGELOG.md
  is included into the docs site rather than duplicated, and the landing page
  explains what Bold is for

### Removed
- The tutorial's `Step1User` and `Step2User` projects and the `Step_1` and
  `Step_2` group projects that held them. `Step1User` was an empty VCL
  application, which **File > New** makes as well; `Step2User` was the same
  empty form under another name, without Bold's search path, and no README
  named it. Step 1's README starts from **File > New** now (#150)
- `BOLD_UNICODE`, which `bold.inc` defined for every supported Delphi. The OCL
  parser (`boldoclconstructors.inc`) and the DevExpress units no longer test it
  or `BOLD_DELPHI16_OR_LATER`; `bolddelphiver.inc` still defines the version
  defines for applications. Under Free Pascal, which never defined
  `BOLD_UNICODE`, the OCL parser now compiles the same code as under Delphi
  (#21)
- `BoldEnvironmentAllowBothUseVCL`, which needed the removed CLX environment and
  did not compile (#118)
- The Getting Started expert (`BoldGettingStartedExpert`,
  `BoldGettingStartedForm`, and `BoldExpertMenus` from dclBold): no package
  contained it, so the IDE never loaded it, and the HTML guide it opened
  (`doc\frames\getting_started_f.html`) is not part of Bold. With it
  go the constants `GETTINGSTARTEDPATH`, `GETTINGSTARTEDDOCNAME`,
  `sInitExpertFailed` and `sGettingStartedNotFound`.
- `BoldLogSQLWide` (`BoldDBInterfaces`), which logged SQL from a
  `TWideStrings`. `BoldLogSQLWithParams` does the same from a `TStrings` (#117)
- The component wrappers of the MSXML import (`TDOMDocument`,
  `TXMLHTTPRequest` and the others in `Bold_MSXML_TLB`), which linked the VCL.
  The unit now has the interfaces and CoClasses only (#117)

### Fixed
- Generating the business classes of a new project failed in Delphi 13 with
  "The project already contains a form or module named BusinessClasses", and
  left the project with an entry for a file that was not on disk. Bold named
  the new unit to the IDE without its folder. It now gives the full path, no
  Save As dialog asks where to save a new file, and the file is on disk as soon
  as the project lists it. In a project that already has such an entry, the
  missing file is created. When a file in the IDE is not saved, Bold asks to
  save all files before it generates; on Cancel it writes nothing (#190)
- `TBoldCreateDatabaseAction` with FireDAC and SQLite sent `CREATE DATABASE`,
  which SQLite does not have. The tables were created all the same, but in the
  debugger the program stopped with `near "DATABASE": syntax error`. Bold no
  longer sends the statement to SQLite (#188)
- A program that saved something and ended with the system still open leaked one
  database query, which `ReportMemoryLeaksOnShutdown` showed. It is now freed
  with the persistence mapper (#150)
- With the DPM package, an application that uses Bold did not compile ("File not
  found: 'BoldQueryUserDlg.dfm'"): the forms, the resources and `bold.inc` were
  not in the folder that DPM puts on the project's search path (#150)
- The model editor stored an empty name for a class, an attribute, an operation
  and the other elements, and only a validation of the model reported it. It now
  says that the element needs a name and keeps the old one, in the tree, the
  name fields and the grids. An association and its ends can still be without a
  name, as Bold then makes one from the classes (#150)
- The model editor offered to delete the root class of the model, and then did
  nothing. Its menu no longer offers it, and the **Delete** key says that the
  root class cannot be deleted, but can be renamed (#150)
- Opening the model editor marked the form or data module of the model as
  modified, although nothing in it had changed: the data types the editor adds
  are not stored. After a save, the next real change was then not reported to
  the IDE (#190)
- Delphi raised an access violation in `rtl*.bpl` when Bold's design-time
  package was unloaded after the model editor had been opened, as DPM does when
  the project closes: a data module of the editor stayed behind in the IDE. It
  is now freed with the package (#150)
- Checking a database for schema changes before its tables exist, as a new
  user does at the first **Save and Generate All**, showed only the database's
  own error, such as "no such table" or "unable to open database file". Bold
  now offers to create the tables, and keeps tables that are not its own; this
  also goes for `TBoldEvolveDBAction`. When the database cannot be opened, the
  message says in which folder a database file without a folder is looked for,
  followed by that error (#190)
- **Save and Generate All** did not show its last message, "completed
  successfully", after a check for schema changes: the message box belonged to
  the window of the check, which was closing, and disappeared with it (#190)
- Opening the `VCLComponent` list of a driven property of
  `TBoldPropertiesController` in the Object Inspector raised an access
  violation: the property was registered with the editor of
  `TBoldPropertyMapper`, whose class has the same name (#113)
- A `TBoldComboBox` or `TBoldListBox` on a sorted list showed the text of
  another element in the row after two elements that changed places; choosing
  the row still gave the right element. A new row wrote its text before it was
  in the list, to the row that had its index at that moment. Seen in the model
  editor: the Class list of an association end showed one class twice and left
  another out
- Deleting a link object that was read from the database raised an access
  violation in `AdjustLists` (`BoldLinks`) when the association has an ordered
  end and the role list at one of its ends was not loaded: the delete clears
  the two ends one after the other, clearing the second one fetches that role
  list, and the fetch then took the half-cleared link object for an unsaved
  link of the list. A link object without its other end is no longer added to
  a fetched list. The failing delete was rolled back. Found in the OCL
  Workbench example, whose File, Clear all data failed after a restart (#176).
- An object with a multi-language string (`TBAMLString`) could not be saved:
  `UpdateDatabase` raised "Interface not supported" in the blob mapper. The
  member handed the mapper the value of a plain string, which has no blob
  content. It now hands out `TBAMLString_Proxy`, which also has the blob
  stream content the mapper asks for when it reads, and whose `asString` is
  the stored form of all languages (for a blob column stored as a string)
  (#168).
- **Action needed:** the stored form of a multi-language string
  (`TBAMLString`) is now UTF-8, with the unit separator (character 31) before
  each language name and each text. An older Bold finds no language in a
  value of the new form and shows every text empty, without an error: every
  program on a database must be upgraded together. The former form was an
  ANSI string in the code page of the machine with character 255 between the
  parts: a text outside that code page was stored as question marks, a text
  with character 255 in it could not be read back, and under Free Pascal on
  Linux nothing was read back at all. The former form is still read, in the
  code page of the reading machine, and written in the new form at the next
  save. A non-ASCII text needs more bytes than before. A name or a text that
  holds character 31 is refused at the save with an error, and so is a value
  that is neither form at the read. With `FieldTypeForBlob = ftString` the
  column holds the same UTF-8 bytes as an ANSI string (a non-ASCII text is
  not readable in the column), and the save is refused where the code page of
  the machine does not give those bytes back. The representation
  `brMLString` has the new form too and still accepts the former one (#168).
- The empty text found the first value of a value set. Since the merge of
  April 2021 `TBAValueSetValueList.FindByString` and `FindByText` compare every
  representation of a value, and they started at representation 0, an empty
  slot that every value has. So an empty string given to a value set as string
  content set its first value: a Boolean that was True became False. The
  searches now start at representation 1. **Behaviour change:** assigning an
  empty text to a value set through `AssignValue` or `AssignContentValue` now
  raises the "unknown string" error that any other unknown text gets, where
  it selected the first value before; through `IBoldStringContent` the
  attribute keeps its value (#168).
- `FindByString` and `FindByText` on the value list of a multi-language value
  set raised "TBAMLValueSetValue: representation not supported 0", and with
  them `ValidateString` and `allInstances` of the value-set class. The two
  searches go through representations 0 to `StringRepresentationCount - 1`,
  which fits a plain value (the texts are 1..n, slot 0 is empty and counted)
  and did not fit a multi-language value, which counted n. It now counts as the
  plain value does and answers an empty string for representation 0. Visible
  side effect: the model validator's hint "ValueSet ... is not comparable
  without second String Representation" no longer appears for a multi-language
  value set that has two texts. The error text of
  `TBAMLValueSetValue.SubscribeToStringRepresentation` for an unknown
  representation was itself a format error and is repaired (#168).
- A clone of a multi-language string (`TBAMLString`) was empty: only the null
  flag and the plain value were copied, not the string of each language. The
  value list of a multi-language value set holds such clones, so every value
  had empty texts and `allInstances` of the value-set class raised "String
  validation failed". The list of languages, built once for the process, is
  now freed when the unit finalizes (#168).
- Every write to a multi-language string (`TBAMLString`) raised "Invalid class
  typecast", and so did opening a system that initializes one. The string of
  each language is owned by the multi-language string, and
  `TBoldMember.BoldSystem` had no answer for a member owned by another member.
  It now answers the system of the owner, or nil when there is none (#167).
- `TBoldActivateSystemAction` fired `OnSystemOpened` and `OnSystemClosed` in the
  middle of the notification that reports the switch, before the handles
  subscribed ahead of it had heard of it. A list handle that a grid had read
  while the system was closed then still answered with no list inside
  `OnSystemOpened`: a handler that fills an empty database there got an access
  violation, or saw an empty list and filled the database again at every
  opening. The events now fire when the notification has reached all its
  subscribers, still before `Active := True` returns unless the switch itself
  happens inside another notification. `BoldRemoveFromPostNotifyQueue`
  (`BoldSubscription`) is new: a receiver of queued events calls it when it is
  destroyed (#135).
- `IBoldDatabase.TableExists` answered from the table list of its first call
  for as long as the connection wrapper lived, so a table created or dropped
  since was reported wrongly. An application that checked for `BOLD_TYPE`,
  created the schema, closed the system and opened it again in the same run
  (the tutorial steps do) then created the schema a second time and was asked
  "Persistent Storage Seems to Contain a Bold Database. Continuing Will
  Permanently Destroy Data. Continue?" for the database it had just made.
  `TableExists` now reads the table names on every call. The Zeos adapter also
  clears Zeos' own metadata cache before it lists tables, which had the same
  effect (#150).
- `TBoldListHandleFollower` (the list follower of `TBoldGrid`, `TBoldListBox`,
  `TBoldComboBox`, `TBoldNavigator`, `TBoldDataSet` and `TBoldGridFMX`) kept
  listening for the destruction of a handle it no longer had, when its handle
  changed while it was not current: after a sort in `TBoldGridFMX`, or after
  two handle changes before the display queue ran. Freeing the old handle
  then failed the assertion in `TBoldListHandleFollower.Receive`; BoldDraftFMX
  hit it on closing after a sort. Every change of the handle now cancels the
  subscriptions to the old one.
- A new row on a `TBoldListHandle` with a `BoldComparer` or a `BoldFilter`
  (#142). The handle's `List` is then a sorted or filtered copy, which cannot
  be added to.
  - `TBoldDataSet`'s Append and Insert did nothing: `InsertElement` called
    `Abort` without a message.
  - `TBoldGrid` with `AddNewAtEnd` raised `EBoldFailure` ("...EnsureCanCreateNew
    failed: Member is immutable") on Down at the last row, and created nothing.
  - Both now create the object through `MutableList`, so in a detail it is
    linked to the master.
  - `TBoldListHandle.MutableList` now also looks past a filter: it is the list
    of the handle's expression when there is a comparer, a filter or both.
    Before, it was nil with a filter, unless `MutableListExpression` was set.
- The standalone model editor wrote a UTF-8 `.bld` file without a BOM back
  with its non-ASCII characters double encoded (#128): it read the file in the
  system's code page, as `TMoldBLDRW.ModelFromFile` does, and wrote UTF-8, so
  on Windows a `¿` came back as `Â¿`, one layer more with every save. A file
  is now written in the encoding it was read in (UTF-8 with or without a BOM,
  or ANSI: the system's code page on Windows, Windows-1252 elsewhere), so it
  comes back byte for byte; a new model is UTF-8 with a BOM, which the Delphi
  IDE reads as UTF-8.
- The Log menu actions of `BoldDebugActions` (`TBoldLogFormAction`, "Log view",
  and the `TBoldLogAction` toggles for OCL, SQL, PMCalls and OSS logs) showed
  no log window. `BoldLog.Show` reaches only the receivers registered with
  `BoldLog`, and since 2024 the log window of `BoldLogHandlerForm` registers
  itself only when `BoldLogForm` is first called, which nothing did. The
  actions now ask for it before they show the log. VCL only; a log window for
  the LCL and FireMonkey is #134.
- An access violation in `TBoldPublisher.PackSubscriptions` after a publisher
  was freed during a notification, seen when the Building example opens the
  model editor. `ClearEntry` reset `NeedsPacking` to `False` when the last
  subscription went, while the `PackSubscriptions` it had queued stayed in the
  post-notify queue; `Destroy` drops that entry only while the flag is set, so
  the next `EndNotify` ran it on freed memory. `ClearEntry` now only sets the
  flag; `PackSubscriptions` clears it. Also, a deferred event that raised left
  the post-notify flag set, so no later `EndNotify` drained the queue again:
  `EndNotify` and `BoldForcedDequeuePostNotify` now reset the flag in a
  `finally`. Both fixes come from Attracs-Bold.
- The IDE's About box told `GetModuleFileName` that its buffer was twice as
  large as it is (the size in bytes, where Windows expects characters), so a
  package path longer than 260 characters would have been written past the end
  of the buffer (#101). `BoldModuleFileName` in
  `BoldPlatform`, which `GetModuleFileNameAsString` now uses, already passed
  the right size.
- `TBoldSystemTypeInfo.FindElement` returned the first role of the model for
  any text when roles were searched (`stRole`, in the default search types):
  the name was compared only for attributes. It now finds a role by its name
  as well, and nothing when no role has it.
- Three results that could hold leftovers, found through Free Pascal's
  warnings: `TBoldSQLIndexDescription.CreateBDEIndex` gave `IndexDefs.Add`
  index options that were never initialized (a stray `ixPrimary` also dropped
  the index name); `TBoldFollower.CollectMatchingSiblings` returned its
  caller's old array when it left early; `TBoldObject.GetGlobalId` returned
  whatever the caller's string held.
- AutoSubscription: a member that a code derivation read and then discarded
  (`TBoldMember.Discard`, the modified member of a saved object) was taken off
  the members the derivation depends on, so the derived member was not
  computed again when that member changed later. It now stays one.
- `TBoldFileLogSink` on Linux and macOS (#130): Delphi could not open a log
  file that already existed (a read lock on a file opened for writing), so a
  program logged only on the run that created the file; with Free Pascal two
  processes could open the same file and overwrite each other's entries. The
  file is now locked exclusively there (readers take no lock, so they still
  read it); on Windows others can still read it while it is written.
- `TBoldDataSet` moved its handle's current element with every row while the
  dataset was read with the controls disabled, as LiveBindings reads it to fill
  an FMX grid, so the handles rooted on it followed every row (#128). With a
  detail on a derived list, as the attributes of the selected class in the
  model editor's FMX client, a click on a master row raised an assertion in
  Bold's list follower. The handle now stays while the controls are disabled
  and is put on the dataset's row when they are enabled again, or, when an
  edit or insert is open then, when it ends.
- The code generator kept the line-continuation backslashes of its templates
  in the code it generated under Free Pascal on Linux (#128).
  `BoldTemplateExpander` joins a line that ends in a backslash with the next
  one, but only looked for the backslash before CRLF; the expanded text has
  the platform's line breaks, LF there. The code generated on Linux is now the
  code generated on Windows.
- `TBoldDataSet`: an access violation when a row that was being inserted, or
  a new object that was being edited, was cancelled after its object had been
  deleted or discarded elsewhere (#117). A new object is destroyed at once
  then; in the FMX Master-Detail demo, Clear All Data with a task row open
  deleted it. The dataset now follows the object of the row it edits, lets
  go of it when it is destroyed, and ends the row without touching it: Cancel
  discards nothing, and Post or setting a field of that row is refused.
- `TBoldDataSet`: the first row typed into an empty FMX grid was posted at
  once, so the grid's Insert or Append gave an object but no row to type in
  (#117). Reading a value set the field's `ReadOnly` (from the attribute's
  `CanModify`) and, for a wide string, its `DisplayWidth`; when the first row
  changed them, the field told the dataset's controls that the layout had
  changed, and LiveBindings rebuilt its grid and posted the row. Both are now
  set once when the dataset opens: `ReadOnly` from the model, for an attribute
  that is not a member (such as `aString.length`) or is derived and cannot be
  reverse derived. Reading a row changes no field.
- PostgreSQL: `DatabaseExists` was True for every name (#126). The
  `DatabaseExistsTemplate` was `select exists(...)`, which always returns one
  row, and the FireDAC, UniDAC and Zeos adapters take a returned row for
  "exists". So `CreateDatabase` with `DropExisting` tried to drop a database
  that was not there. The template now selects the name, as the other engines'
  templates do.
  Two dfm files still stored older templates, which override the library's:
  the Building example (`select exists(...)` for PostgreSQL, and for SQL Server
  `IF EXISTS (...)` with no statement after it, the library's template until
  2024) and the SQL Server adapter of the UML model editor's persistence data
  module (`boldumlmodelpersistencedatamodule.dfm`). They now store the
  library's current templates.
- The Building example (`BldOwn.dpr`) compiles and opens its person form
  again. In 2024 `TBoldFormSaver` lost `OnlyFirstDirty`, and its own
  `SystemHandle` gave way to the inherited `StaticSystemHandle`, but
  `PersonAutoFormUnit.dfm` still stored the property and `Datamod.pas` still
  set `SystemHandle`. Its main form opens in the form designer without
  "incompatible parameter list": `UndoSubscriberReceive` declared
  `RequestedEvent` as `Integer`, the event type as `TBoldRequestedEvent`.
  It also ships `BldOwn.dproj` now, with a search path into the repository's
  `Source` folders: the project the IDE made from the `.dpr` had none, so it
  built against whatever Bold the IDE's library path held. The main form
  compiles without warnings or hints: the rent-per-resident character check
  uses `CharInSet` (it accepts exactly the characters it accepted before), and
  the undo list selects its newest entry instead of the loop variable left
  undefined after the loop.
- `TBase64.DecodeData` (`BoldBase64`) under Free Pascal on Windows decoded
  every byte from 128 up as `?`, so binary data that `BoldXMLStreaming`
  writes as base64, such as blobs in the XML file persistence, came back
  changed. The decoder appended each byte as an `AnsiChar`, which Free Pascal
  converts from the unit's UTF-8 to the string's code page; it now writes the
  bytes into the string. On Linux, where the code page is UTF-8, and in Delphi
  nothing changes (#117)
- `TBoldDataSet`: a row that is being inserted and whose list changes under
  it no longer stays on screen. In the grid of an invoice's lines, a new line
  was typed and another invoice selected: the grid kept showing the new line
  of the first invoice. The dataset ends the insert, keeps the new object
  with what was typed, and shows the rows of the list it has now (#117)
- `TBoldDataSet`: the other fields of a row follow when a field is set. A
  calculated column, such as the amount of a line, stayed 0 in a new row
  until the row was posted, and lagged in an edited one (#117)
- `TBoldDataSet`: Cancel takes back what the edit set, and only that. It
  discarded the whole object, so an earlier change of the row that was
  posted but not saved was lost with it, and the cancelled edit of a new
  row deleted the row. The dataset now remembers the fields when the edit
  starts: a field that had its saved value is discarded, one that was
  changed before gets its value back. Cancel of an append still removes
  the new object (#117)
- The Lazarus packages `Bold`, `BoldLCL` and `dclBold` compile with Free
  Pascal on 64-bit Windows; the CI builds them on Linux, where these errors
  do not occur. `BoldPlatform` calls the Unicode (W) Windows functions by
  name, as Free Pascal's `Windows` unit maps the plain names to the ANSI
  ones; the OCL operations `maxValue` and `minValue` and the date-time
  fields of `TBoldDataSet` no longer depend on how Free Pascal's 64-bit
  Windows target treats `Currency` and `Comp`; and the `PropagatorHandle`
  of `TBoldExternalObjectSpaceEventHandler` is Delphi on Windows only, as
  `Bold.lpk` has no propagator units. The installation guide has the steps
  that install the packages in the Lazarus IDE (#117)
- `BoldModuleFileName` passed the size of its buffer in bytes where Windows
  expects characters, so a module path longer than 261 characters could be
  written past the end of the buffer; such a path is now cut off (#117)
- `TBoldDataSet`: an edit that takes the row out of its list is kept. In the
  grid of a customer's invoices, an invoice that got another customer left
  the list while its row was edited; the dataset then stayed in edit mode on
  a row it no longer had, or cancelled the edit and with it discarded the
  change. It now ends the edit, keeps what was set (a field is written to
  the object when it is set) and reads the rows again. The same holds when
  something else removes the edited row from the list; Cancel by the user
  discards as before (#117)
- Discarding a changed single link no longer raises `StateError: Invalidate`
  with file persistence (`TBoldPersistenceHandleFileXML`). There the
  multilinks are stored in the object too, so the change marks the list of
  the other end as modified, which the discard then tried to invalidate. The
  modified lists of both ends are now discarded with the link; database
  persistence, where they are never modified, is unchanged (#117)
- `TBoldDataSet`: fields read their values while the dataset is read with
  `BlockReadSize` set (the state `dsBlockRead`); they read as empty. The LCL's
  `TDBLookupComboBox` reads its list that way (#117)
- `TBoldDataSet`: calculated and lookup fields no longer raise an access
  violation when they read another field of the row. The dataset calculated
  them once before the record buffer had the row's object (#117)
- `TBoldDataSet`: the field of a single link (an expression that gives an
  object) is null when it links to no object; it read as 0. With the two
  fixes a lookup field or lookup combo box picks a linked object: the link
  field as key field, a field with the expression `self` in the dataset of
  the objects to choose from as lookup key (#117)
- `TBoldDataSet` no longer loses a Bold-side change of one row that is
  displayed while it reads another row and creates that row's cell followers
  (a log window that pumps messages during a fetch does that). The dataset
  ignored every follower in that moment; it now ignores only those of the
  row being read and refreshes for the others once the row is read (#117)
- `TBoldDataSet` no longer overflows the stack when the object space changes
  while its form is being destroyed, for example a `Discard` in the form's
  `OnDestroy`. The form's list handles then raise when asked for their list
  and tell again that their value changed, and the dataset asked again each
  time. It now leaves a handle alone that is being destroyed, as it does when
  it is being destroyed itself (#117)
- `TBoldDataSet` compiles again with Delphi 11-13. It still overrode the
  `TDataSet` methods from before Delphi 2009 and is now ported to the current
  API, with `Test.BoldDataSet` (Windows for now). The port also fixes text
  fields that wrote past their record buffer and lost non-ASCII text, object
  references cut to 32 bits on Win64, date and time fields that were read
  back wrong, `AppendRecord`/`InsertRecord` creating two objects, the dataset
  reopening on its first record after the first scroll, and an empty list that
  could not be opened. Text fields are now `ftWideString` (were `ftString`),
  and object-reference fields `ftLargeint` (were `ftInteger`) (#117)
- `TBoldDataSet` shows a changed attribute. A value changed on the Bold side,
  with no row added, removed or moved, stayed as it was in the dataset and in
  every control bound to it until something else refreshed it. The control
  packs create the followers of a row's cells only when a control asks for
  them, and the dataset never did, so nothing subscribed to the attributes.
  It now creates them for the rows it reads into its record buffers, and only
  for those, so a long list costs no more than the rows shown (#117)
- The Zeos adapter wrote a currency attribute to SQLite 10,000 times too
  large (120.50 as 1205000): Zeos binds a currency parameter for SQLite as its
  scaled integer, which suits a column declared CURRENCY or MONEY, and Bold's
  column is DOUBLE PRECISION. The adapter now binds it as a Double for SQLite,
  which stores the same value as FireDAC does under Delphi, also when a
  currency is copied from a field or another parameter, as DbCopy does (#117)
- On Delphi for Linux, a date and time that Bold wrote did not parse back with
  the US English locale: setting `AsString` of a `TBADateTime` or `TBATime`,
  and the OCL operations `strToDateTime` and `strToTime`, raised "is not a
  valid time". Delphi's RTL there takes its formats from ICU, whose locale
  data (CLDR 42 and later) puts U+202F NARROW NO-BREAK SPACE before AM/PM, and
  its `StrToTime` accepts only an ordinary space. Bold now changes U+202F and
  U+00A0 NO-BREAK SPACE to a space before it parses, through
  `BoldNoBreakSpacesToSpaces` in `BoldUtils` (#117)
- The FireDAC unit tests on SQLite use a temporary database file per run,
  deleted when the run ends, instead of the URI
  `file:memdb1?mode=memory&cache=shared`. FireDAC's SQLite on Windows does not
  read URIs, so that was a file named `file` next to `UnitTest.exe` (an NTFS
  stream) that kept its tables from one run to the next. The system SQLite on
  Linux does read them, and its in-memory database was gone whenever Bold
  closed its connection. The UniDAC tests keep the URI, which UniDAC's SQLite
  reads as an in-memory database. Two empty `file` blobs that a test run had
  left in the repository are removed (#120, #117)
- `TBoldDirectoryTraverser` missed files without an extension on Linux and macOS:
  its default `Mask` was `*.*`, which there matches only names with a dot. The
  default is now `*`, which matches every name on every platform, as `*.*` does
  on Windows (#117)
- `TBoldExternalObjectSpaceEventHandler` reported an access violation for an
  event about a class that the local model does not have, for example from a
  client with a newer model. It now raises `EOSS` "Cannot find the class ... in
  the system" for that event, as its own handlers already did (#117)
- `TBoldExternalObjectSpaceEventHandler` raised an access violation instead of
  the real error when an event in a message failed and `OnFailedMessage` was not
  assigned. Without the event, the error reaches the caller again, as it did
  before the per-event error handling came in 2024; with it, the handler reports
  the failing event and goes on with the next one (#117)
- `TExpressionSubscriber` could crash when another client changed a member that
  its expression does not use: `MemberChanged` ended by reading an
  uninitialized local variable. It also read the class and member names of the
  handler's events from the wrong `TVarRec` field, which worked on Delphi only
  because of the record layout and gave wrong names under Free Pascal (#117)
- `TBoldPersistenceNotifier` and `TBoldPersistenceProgressNotifier` received no
  persistence events. Since the 2024 merge,
  `TBoldPersistenceHandle.AddPersistenceSubscription` subscribed only the
  handle itself to the controller, never the caller. It subscribes the caller
  again, to all persistence events or only to those in its `Events` argument,
  which it ignored before. So the notifiers report fetches and updates, and
  the progress notifier moves its progress bar again (#117)
- The FireDAC adapter lowercased the connection's `Database` parameter on every
  `Open`. For a file database such as SQLite that is a path, so on Linux and
  macOS Bold worked on a second file while the application used the first one.
  `Open` now leaves the name as it is, like the UniDAC and Zeos adapters (#117)
- `TBoldDirectoryTraverser` never closed its directory and file searches,
  leaking a find handle on Windows and heap memory elsewhere for each search.
  It also did not compile for Delphi off Windows, because of a drive-letter
  check through `DiskSize`, which is now Windows-only (#117)
- The runtime core did not compile for Delphi's Linux 64-bit target.
  `BoldUnicodeCompareLen` called the Windows API on every Delphi target. Several
  methods were declared with `Longint` and implemented with `Integer`, which on
  64-bit POSIX Delphi are different types, because `Longint` is 64-bit there.
  The cross-platform units (the OCL parser, the database interfaces and their
  adapters, the default PMapper, the thread-safe log) use `Integer` and
  `Cardinal` now, so every platform has the Windows sizes; `IBoldParameter`'s
  `AsInteger`, `AsSmallInt` and `AsWord` are `Integer` (#117)
- When a PreUpdate subscriber deleted a never persisted object of the batch,
  `UpdateDatabase` read that object's locator after it had been freed. It
  worked only because the freed memory still held the old values. Object
  destruction now waits until the batch has been filtered again (#62)
- In the same case, `UpdateDatabase` still handed a list holding the freed
  locator to the undo handler and to PostUpdate (the `beEndUpdate` event and
  `OnPostUpdate`). With undo on and an undo block open, it raised an access
  violation. Both now get the batch that was saved instead of the list given to
  `UpdateDatabaseWithList`: without the objects the update left out, and with
  those it added to complete the batch. So a save now drops just the undo
  blocks that hold a change it wrote. Undo brings back a never persisted object
  that a PreUpdate subscriber deleted as a new unsaved object, as it does one
  the user deleted before saving (#158)
- A fetch with an OCL condition, which is how an expression is evaluated in the
  database, gave its query back to the pool with `ParamCheck` off, and the pool
  handed it out that way. Two fetches that bind their id lists as parameters,
  `TBoldObjectDefaultMapper.MakeIDsExactUsingTable` and
  `TBoldMemberDefaultMapper.PMFetch`, do not switch it on themselves. Zeos
  ignores the flag; FireDAC and UniDAC act on it. The FireDAC, UniDAC and Zeos
  adapters now switch it back on when a query returns to the pool, so every
  query from the pool starts with it on, as a new one does (#157)
- The system persistence mapper gives one exec query to all its users.
  `TBoldObjectDefaultMapper.PMUpdate`, on every update, and
  `TBoldSystemDefaultMapper.GetNewTimeStamp`, on a save of a model with
  timestamps that has no `NewTimeStampEvent` and writes no clock log, switched
  its `ParamCheck` off and left it so. `PMTemporalUpdate`, the update of
  versioned classes, assigned its SQL before switching `ParamCheck` on, a
  change FireDAC ignores once the SQL is assigned, so on FireDAC it could get
  no parameters for its `ParamByName` calls. `PMTemporalUpdate` now sets
  `ParamCheck` before the SQL, as `PMDelete` does, and `PMUpdate` and
  `GetNewTimeStamp` switch it back on before they release the query (#160)
- Since 26.8.0, a system handle that was deactivated and activated again lost
  the lookup of named OCL definitions (`%Name`, from a `TBoldOclRepository`)
  for type-level OCL, for example `TBoldExpressionHandle.StaticBoldType`: "Can
  not find OCL definition for %Name, no repository installed". Destroying a
  system frees the evaluator of its type info, and the new one did not get the
  lookup. `TBoldSystemTypeInfo` now keeps it (`OnLookupOclDefinition`) and
  gives it to every evaluator it creates (#156)
- `TBoldOclRepository` left its lookup of named OCL definitions (`%Name`) on
  its system handle when `SystemHandle` was set to nil or the repository was
  freed, and the handle went on asking it: a detached repository still
  answered, and after the repository was freed, `%Name` raised an access
  violation. The repository now takes its lookup off the handle in both cases,
  as long as the handle still asks it: a handle asks the repository attached
  last, and freeing an earlier one leaves that one in place. A system handle
  that is destroyed takes the lookup off its type info handle, which can
  outlive it. A type info handle shared by several system handles keeps the
  lookup installed last when another of them lets go of its own. Both handles
  show the installed lookup in a new read-only `OclDefinitionLookUp`.
  `BoldOclRepository` also compiles with Free Pascal now; it is in no Lazarus
  package yet (#161)
- `TBoldXMLDocument.LoadXML` raised its parse error without the parser's reason;
  the message now ends with it. Under Free Pascal, `TBoldXMLDocument.RootXML`
  started with a line break, and `LoadXML` leaked the partly read document of
  XML that did not parse (#117)
- `TBoldPersistenceOperation.RemoteExecute`, the SOAP client of the persistence
  operations, leaked the XML nodes of a reply that held a SOAP fault or no
  response. It now frees them on every path, and builds its request and reply
  through `TBoldXMLDocument` instead of MSXML directly (#117)
- Saving a form or data module in the IDE wrote an empty model and three default
  `Boldify` settings into the form file for a `TBoldModel` that holds no model,
  such as one whose model is loaded at run time. `TBoldModel` now stores its
  model and its `Boldify` settings only when they differ from the defaults; form
  files that contain them still load (#117)
- A subclass extent filled from an already loaded superclass extent came back
  empty: `TBoldClassListController.FillFromClassList` added through the list's
  `AddLocator`, which has been a no-op for class lists since 25.12.1. The fill
  now goes through the controller's internal add (#102)
- `TBoldSystem.DiscardPersistent` looped forever when an object was re-dirtied
  while it was being discarded. It now stops after three passes without the
  dirty count reaching a new low: once by escalating to a full discard, then by
  logging the remaining objects through `BoldLog` and giving up (#103)
- `objectTimeStamp` and `boldTime` applied behind a nil single-valued role
  raised an Access Violation instead of yielding null: both are OCL operations,
  so they bypass the nil handling that member navigation gets. `TBOS_ObjectTimeStamp`
  and `TBOS_BoldTime` now return null for a nil object. `boldTime` was also
  registered twice; the shadowed duplicate `TBOS_ObjectTime` is removed (#105)
- `PMCreate`, `PMUpdate` and `PMDelete` raise `EBold` when no database
  transaction is open. Before, every statement was committed by itself, so a
  failure half-way left part of a save in the database. A
  `StartTransaction` after which the database reports no transaction raises
  too (#106)
- The database validator: its threads could start before they were constructed
  and crash when they ended (#107), and an exception in one was lost while the
  run reported success. The errors are now in `Errors` and in the log, the
  validation goes on with the next class or table, and the message at the end
  says that the run failed (#108)
- Evolving an up-to-date database planned its indexes again, on SQLite because
  no primary key was reported (#110; with UniDAC #116) and on PostgreSQL
  because the table name was compared case-sensitively and a composite index
  was read as one column (#111). The PostgreSQL query needs PostgreSQL 9.5 or
  later
- The UniDAC adapter leaked the `TUniTable` of every table it opened (#116)
- String parameters of an SQL condition came back garbled from Bold's XML
  streaming (#121)
- `TBoldFilteredHandle`, and a `TBoldListHandle` with a filter, kept the last
  filtered list after the filter was destroyed (#42)
- SQL Server: a `FetchBlockSize` above 500 made a full block fetch use literal
  SQL instead of parameters. The parameter limit now follows
  `FetchBlockSize`, up to 2000 (#75)
- `TBoldWebConnection` cut pointers and handles to 32 bits, so about half of
  all 64-bit processes could not send a request
- Bold's HTTP transport sends and receives its payload as bytes rather than
  characters, so non-ASCII content survives the round trip (#99)
- An invalid `TBoldObjectList` cast in `cxGridBoldSupportUnit` that crashed any
  DevExpress grid bound to a list of types
- Conway no longer crashes on a board containing blank lines
- The ASP demo client's main form, which had been a byte-for-byte copy of the
  data module's form since the 2020 source release and could not open

---

## [26.9.0] - 2026-09-06

### Added
- **`collect(role)` evaluates in the persistence layer**: `TBSS_collect` is implemented and installed, so `self.child->collect(parent)` and the implicit `self.child.parent` translate to SQL instead of falling back to in-memory evaluation (#96)
- `IBoldDatabase.ReleaseAnotherDatabaseConnection` releases a connection obtained from `CreateAnotherDatabaseConnection` (#92)
- The UniDAC adapter tests compile through a stub-unit `DebugUniDAC` build configuration, so UniDAC is never required; they run on SQL Server and SQLite, against the vendored UniDAC 10.4 on Delphi 12 or UniDAC 11 on Delphi 13 (#89)
- Adapter-neutral persistence scenario tests run on every adapter (#88, #80, #89); end-to-end tests drive `TBoldDbCopy` and the database validator threads (#92, #93, #94)
- `BOLD_TEST_ENGINE` selects the test database engine without editing `UnitTest.ini`; `UnitTest\run_matrix.ps1` runs the adapter x engine matrix (FireDAC and UniDAC on SQLite and SQL Server) with one summary table
- `UnitTest\sync_gui_dpr.ps1` generates the GUI runner's unit list from the console runner, so TestInsight runs the whole suite (#84)
- DPM package specification, packed and published to the public feed at https://delphi.dev as `bero.BoldForDelphi` for Delphi 11, 12 and 13, plus a Boss manifest and a release checklist (#87)
- TMS Smart Setup definition (`tmsbuild.yaml`) and `version.txt`, so `tms install bero.boldfordelphi` builds and registers the design package for Delphi 11, 12 and 13; submitted to the community registry (#87)

### Fixed
- **Data corruption on FireDAC**: with `MultiRowInsertLimit = 1`, `PMCreate` wrote the second new object's attribute values into the third and later objects saved in one `UpdateDatabase`, because the per-row reset cleared a parameter snapshot instead of the query's real parameters (#88)
- `UseBatchQueries` was broken on both FireDAC and UniDAC (#80); it is now refused on engines where batching is unverified instead of failing at run time (#95)
- Undo: the redo value space was orphaned when undoing a block with no changes, and `DoUndoInTransaction` used a block after freeing it (#86)
- UniDAC: cached queries leaked when a connection wrapper was destroyed (#90); `CreateAnotherDatabaseConnection` created a `TUniConnection` nobody freed (#91); `GetDatabaseError` raised its own exception for providers without an error-code table, hiding the real database error (#98)
- `TBoldDbCopy` and the database validator dropped the extra connection wrappers they obtained (#92); validator worker threads were never freed (#93)
- `TBoldDbCopy` failed silently on FireDAC: `Prepare` ran before the parameter types were known, worker exceptions were swallowed, the row-count query leaked; failures are now logged and reported through `Errors` (#94)
- `FetchFromClassList` fetched every invalid single link of the other-end class one by one, one `SELECT` each, when deriving a multilink from a current class extent; it now falls back to the single database query and leaves invalid members alone (#97)
- The design packages could not be installed from the IDE after `LIBSUFFIX AUTO`: a leftover LIB version in the project files made the IDE look for `dclBold370.30.bpl` while the compiler produced `dclBold370.bpl` (#87)
- The two ignored `FetchRefetch` tests are rehabilitated and pin the classic `DbFetchOwningMember` path; the suite has no ignored tests (#83)
- Three `TestBoldOclEvaluation` tests assumed the creation order of unsaved objects in a class extent; they sort first
- The Delphi 11.3 design package was built without a version resource: its Debug/Win32 configuration overrode `VerInfo_IncludeVerInfo` to false
- The 26.8.1 Delphi 12.3 package had lost `NoObjectSpaceTransactions` again (the define restored for #85 was dropped by the version-stamping commit the same day); all three packages now declare it in the same project group (#85)

### Changed
- Design packages are named by compiler through `LIBSUFFIX AUTO` (`dclBold280.bpl`, `dclBold290.bpl`, `dclBold370.bpl`); the Delphi 12.1 CE package project is retired (#87)
- `CanEvaluateInPS` answers True for `collect(role)`, where it previously answered False on every engine (#43, #96)
- Test suite at 2182 tests (2182 passing, 0 ignored, 0 failed); code coverage 58.5%

---

## [26.8.1] - 2026-08-16

### Added
- **Parameterized ID-list SQL for SQL Server**: `MaxParamsInIdList` raised to 500 (#75), multilink fetch and `PMDelete` use parameterized lists with explicit `ParamCheck` (#76), and IN-lists are padded to fixed bucket sizes so the plan cache is reused (#77)
- Bound parameter values are now written with the SQL log, rendering NULL as `NULL` and blob payloads as a placeholder; an optional UnitLog-backed sink is selected by the new `BOLD_LegacyLog` / `BOLD_UnitLog` defines in `Bold.inc` (#82)
- `IBoldQuery` gains `ParamCount` and `Param[]` (#82)
- Unit-level helpers `GetSharedString` / `GetSharedAnsiString` in `BoldSharedStrings`, and `BoldNamesEqual` / `BoldAnsiEqual` / `BoldStrAnsiEqual` in `BoldUtils` (#82)
- Benchmarks for id-list SQL covering bucket collapse and the plan-cache bound (#79)
- First test coverage for `EmbeddedSingleLinks` stamping on the `DbFetchOwningMember` path (#83)
- `setup-tests.ps1` and `UnitTest/README.md` to make first-time setup work without hunting for dependencies

### Fixed
- **Orphaned read transactions on the shared connection**: `Clear` did not close, so releasing a query to the cache left its transaction open, and `ExecSQL` / `Open` discarded ownership of a transaction the query itself had started. Row locks then blocked other work until the connection was recycled. Fixed for both UniDAC and FireDAC (#81)
- `SetEmptyValue` left null non-nullable attributes null and raised on valuesets (#74)
- `SubscribeToHandle` no longer dereferences a variable list rebuilt during teardown (#61)
- The Delphi 12.3 design-time package had lost `NoObjectSpaceTransactions`, compiling a different `TBoldSystem` interface than the other three packages (#85)
- `UnitTestGUI` project could not build: missing `Code\Main` in the unit search path (#84)
- Documentation named Delphi 13 as Athens instead of Florence, pointed at package folders that never existed (`packages/Delphi30/`), and advertised a seven-month-old release as current

### Changed
- Release tags follow Year.Month.build with no zero padding, so they parse as semantic versions for dependency managers such as Boss
- Both test runners compile the default configuration; the `Attracs` define was removed from `UnitTestGUI.dproj` so console and GUI runs test the same code (#84)
- Version information normalized to 26.8.1.0 across all four design-time package projects, which had drifted to four different values
- Test suite at 2165 tests (2163 passing, 2 ignored)

---

## [26.8.0] - 2026-08-03

### Added
- 7 XML roundtrip tests for OLW node streaming (NodeList, Operation, TypeNode, ListCoercion, Member, Literals, OclCondition)
- 5 XML roundtrip tests for BoldCondition streaming (28.7% → 99.4% coverage)

### Fixed
- 4 memory leaks in OLW XML streamer `ReadObject` methods — `CreateObject` allocated internal lists that were orphaned when `ReadObject` overwrote field pointers (#34)
- Add try-finally blocks for Bindings cleanup in `TBoldXMLOCLConditionStreamer`
- Standardize Pascal casing and fix method name typo
- Correct field name casing from `flist` to `fList` in `TBoldOLWNodeList`

---

## [26.1.0] - 2026-01-06

### Added
- **Oracle Database Support**: Full Oracle support in Bold core persistence mappers (#10)
- `AsObjectList` helper for `TBoldAbstractListHandle` (#17)
- Codecov.io integration for code coverage tracking
- PowerShell scripts for unit tests and coverage

### Changed
- Refactored code to reduce duplication with extracted helper methods (#13, #15, #18, #19):
  - `IsValidIdentifier`, `SetPersistenceTaggedValue`, `EnsureConstraintListAndAdd`
  - `FreePublisherInstance`, `EnsurePublisher`, `BuildWCFOrQueryWithOperator`
  - `InitializeIndirectLinkFields`, `InitializeDirectLinkFields`, `InitializeTimestampFields`
  - `SystemHasDirtyObjects`, `DoPreChangeIfNeeded`
- Removed C++ support from `BoldUMLModelValidator` (#16)
- Refactored `TBANumeric.GetStringRepresentation` to extract common logic (#19)
- Refactored `TBABlob` validation (#14)
- Code coverage improved from 28% to 40%

### Fixed
- Missing `Result :=` in `TBABlobImageJPEG/BMP.GetStringRepresentation` (#20)
- String columns ignoring `AllowNull` when using `EmptyStringMarker` (#11)
- 64-bit `ACCESS_VIOLATION` in grid and edit controls (#9)

---

## [25.12.1] - 2025-12-30

### Added
- SQLite database support for MasterDetail demo
- Firebird database support for MasterDetail demo
- PostgreSQL database support for MasterDetail demo
- CHANGELOG.md with version history

### Changed
- Use `NativeInt` instead of `Integer` for TList-derived Items properties (fixes W1075 warnings)
- Simplified versioning: removed BoldVersionInfo.pas, version now in dproj only

### Fixed
- FireDAC SQLite catalog issue causing "near '.': syntax error"
- DateTime field handling for SQLite (stores as TEXT in ISO 8601 format)
- VendorHome changed to VendorLib for FireDAC connections

---

## [25.12.0] - 2025-12-22

### Added
- **Delphi 13 Support**: Full support for Delphi 13 (packages in `Delphi30` folder)
- **MasterDetail Demo**: Comprehensive example with configurable database persistence
- **Quick Start Guide**: New documentation at `quickstart.md`
- **Roadmap**: Project roadmap at `ROADMAP.md`
- **About Dialog**: Bold history and version info in IDE menu
- **Model Editor Enhancements**:
  - Save and Generate All plugin
  - Save prompt on close
  - TextHint support in TBoldEdit
- **Logging System**: Interface-based logging with pluggable sinks
- **LogBridge Example**: Demonstrates logging integration
- **XML Persistence**: Support for XML-based data storage
- **HTML Documentation**: Modern documentation for examples

### Changed
- Source files reorganized into categorized subfolders
- Use relative paths instead of environment variables
- Converted all source files to UTF-8
- Split `maan_UndoRedo.pas` into smaller unit files
- Removed CLX support from BoldEnvironment
- Simplified BoldGUIDUtils to use `TGUID.NewGuid.ToString`

### Removed
- Deprecated database adapters moved to `Source/Deprecated/` (ADO, BDE, DBExpress, Advantage, SQLDirect)
- C++Builder specific code
- Unused BoldMath unit (use `System.Math` instead)
- Duplicate functions from BoldUtils that exist in modern Delphi RTL
- Unused COM handles files
- Unused example projects (OLLE)

### Fixed
- Duplicate entries in `TBoldObjectList.InternalAddNew` (#33)
- Prevent manual modification of class lists (#33)
- Package compilation errors for Delphi 11.3, 12.1, 12.3
- Compiler warnings in various units
- Deprecated `TThread.Resume/Suspend` warnings
- Memory leak in test infrastructure

---

## [25.10.0] - 2025-11-01

### Added
- **DUnitX Test Framework**: Migration from legacy DUnit
- **Code Coverage**: DelphiCodeCoverage integration (28% coverage achieved)
- **Unit Tests**:
  - BoldSystem tests (creation, members, DefaultSystem)
  - BoldUtils tests
  - BoldGUIDUtils tests
  - FireDAC interface tests
  - Persistence tests
  - RTModel tests
- **Test Infrastructure**: Configurable database support for tests

### Changed
- Ported legacy DUnit tests to DUnitX
- Consolidated test code structure

### Removed
- Legacy test Framework folder

---

## [4.0.1.0] - 2004-04-01

### Notes
- Original release by Boldsoft AB
- Open-sourced by Embarcadero in 2020 under MIT license
- Base version for community development

---

## Version Numbering

- **Community versions**: `YY.MM.patch` (e.g., 25.12.0)
- **Original version**: 4.0.1.0 (Boldsoft release)

## Links

- [GitHub Repository](https://github.com/bero/BoldForDelphi)
- [Discord Community](https://discord.gg/C6frzsn)
- [Wiki](https://delphi.fandom.com/wiki/Bold_for_Delphi)
