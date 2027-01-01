# Bold for Delphi

[![FPC tests](https://github.com/bero/BoldForDelphi/actions/workflows/fpc-tests.yml/badge.svg?branch=develop)](https://github.com/bero/BoldForDelphi/actions/workflows/fpc-tests.yml)
[![FPC tests (Windows)](https://github.com/bero/BoldForDelphi/actions/workflows/fpc-tests-windows.yml/badge.svg?branch=develop)](https://github.com/bero/BoldForDelphi/actions/workflows/fpc-tests-windows.yml)
[![codecov](https://codecov.io/gh/bero/BoldForDelphi/branch/develop/graph/badge.svg)](https://codecov.io/gh/bero/BoldForDelphi)

<!-- --8<-- [start:intro] -->
Bold is a model-driven application framework and object-relational mapper for Object Pascal. You describe your
business domain once, as a UML class model. Bold generates the business classes from it, keeps the objects in an
in-memory object space, creates and evolves the database schema, and keeps every user interface that shows an
object up to date when that object changes. Bold works with **Delphi** and with **Lazarus / Free Pascal**, on
**Windows** and **Linux**.

Bold was created by Boldsoft (release 4.0, 2004) and open-sourced by Embarcadero in 2020 under the MIT license. This
repository is its community-maintained continuation.
<!-- --8<-- [end:intro] -->

## What Bold is used for

<!-- --8<-- [start:use] -->
Bold pays off in line-of-business applications with a rich domain: ERP-style systems, logistics and transport,
planning, finance, inventory, CRM. These are applications with dozens or hundreds of interrelated classes and many
screens that show the same data from different angles. Attracs, a transport management system with more than 200
classes, has run on Bold for two decades.

Your code works with `Customer.Invoices` and `Invoice.GrossTotal`, not with SQL, `TDataSet` code or field names. The
domain is written once, as a model, instead of three times: as tables, as datasets and as forms.

Bold is more machinery than you need for a small CRUD tool with a handful of tables, or for reporting over an
existing database that you do not own: Bold works best when it creates and owns the database schema.
<!-- --8<-- [end:use] -->

## Most useful features

<!-- --8<-- [start:features] -->
- **Model first, code generated.** Classes, attributes, associations, inheritance and constraints live in a UML
  model, edited in the Delphi IDE or in BoldDraft, the standalone model editor (`Tools/ModelEditor`). Bold generates typed Object Pascal classes
  from it, and the model is also available at run time.
- **Object-relational mapping with real navigation.** `Invoice.Customer.BillingAddress.City` just works. Objects
  are fetched lazily and cached in the object space. `UpdateDatabase` writes every changed object in one database
  transaction. Both ends of an association are kept consistent automatically.
- **OCL, a query language over objects.** `Customer.allInstances->select(invoices->size > 5)` is evaluated in
  memory or translated to SQL. The same expressions drive lists in the user interface, derived attributes,
  constraints and reports.
- **Derived attributes and associations that stay current.** A derived value is defined in OCL or in code. Bold
  subscribes to the values it depends on and recalculates it only when one of them changes.
- **Live user interface binding.** Controls bind to handles that hold an object, a list or an OCL expression. When
  an object changes anywhere in the application, every control that shows it refreshes, with no refresh code.
  On Windows there are Bold-aware VCL controls; FireMonkey (LiveBindings) and LCL (data-aware controls) bind through
  `TBoldDataSet`.
- **Schema creation and evolution.** Bold creates the database from the model, and generates the changes when the
  model changes.
- **Built in:** undo and redo, object-space transactions, optimistic and pessimistic locking, object versioning,
  and change propagation between clients.
- **Several databases.** SQLite, SQL Server, PostgreSQL, Firebird, Oracle and others through FireDAC, UniDAC or
  Zeos; XML file persistence for small programs and tests.
<!-- --8<-- [end:features] -->

## A short example

The business classes below are generated from the model of the Invoicing example
([`examples/Compound/Invoicing`](examples/Compound/Invoicing/Model/Invoicing.bld)), which has an FMX client, an LCL
client and console programs.

```pascal
var
  Customer: TCompany;
  Invoice: TInvoice;
  Balance: Currency;
  InvoiceCount: Integer;
begin
  Customer := TCompany.Create(BoldSystem);    // a new object in the object space
  Customer.Name := 'Acme Ltd';
  Invoice := TInvoice.Create(BoldSystem);
  Invoice.Customer := Customer;               // Customer.Invoices now holds the invoice too
  BoldSystem.UpdateDatabase;                  // all changes, in one database transaction

  // OpenBalance is derived in the model as invoices->select(isPosted).balance->sum,
  // and is recalculated when an invoice, line or payment it depends on changes.
  Balance := Customer.OpenBalance;
  InvoiceCount := Customer.EvaluateExpressionAsInteger('invoices->size');  // OCL at run time
end;
```

## Platforms

<!-- --8<-- [start:platforms] -->
| Toolchain | Versions | User interface | Windows | Linux |
|-----------|----------|----------------|---------|-------|
| Delphi | 11.3 Alexandria, 12.3 Athens, 13.1 Florence | VCL | Win64 | — |
| Delphi | same | FMX, console | Win64 | Linux64 (FMX through FmxLinux) |
| Lazarus / Free Pascal | Lazarus 4, Free Pascal 3.2.2 or later | LCL, console | 64-bit | 64-bit |

Programs (the examples, the tools and the test programs) are built and tested as 64-bit programs. Win32 still
compiles, but is no longer built or tested. The Delphi design-time package (`dclBold`) is built for the 32-bit IDE,
and for the 64-bit IDE of Delphi 12.3 and 13. macOS is planned
([#127](https://github.com/bero/BoldForDelphi/issues/127)).

VCL applications stay supported. Bold's core no longer depends on the VCL, which is what lets it run with FMX, the
LCL and on Linux, but the VCL support stays: the Bold-aware VCL controls, the VCL environment and the VCL parts of
the design-time package remain, and an existing VCL application keeps working with new releases. When a release
needs an edit in such an application, the
[changelog](https://github.com/bero/BoldForDelphi/blob/develop/CHANGELOG.md) marks it **Action needed**.
<!-- --8<-- [end:platforms] -->

[Installation](docs/getting-started/installation.md) has the details per toolchain, and
[what to change in an existing VCL application](docs/getting-started/installation.md#upgrading-an-existing-vcl-application)
when it moves to a newer Bold.

## Getting started

Install the Delphi design-time package with a package manager:

- [TMS Smart Setup](docs/getting-started/installation.md#tms-smart-setup), for the whole IDE
- [DPM](docs/getting-started/installation.md#dpm), for one project at a time (not with Delphi Community Edition)

[Installation](docs/getting-started/installation.md) has the steps for both, the manual route and the Lazarus packages. Then:

1. **[Quick Start](docs/quickstart.md)**: run a ready-made example in a few minutes.
2. **[Tutorial](examples/Tutorial/README.md)**: build an invoicing application in five steps, from an empty project
   to associations, OCL and inheritance (Delphi, VCL).
3. **[Examples](docs/examples/index.md)**: a catalogue of more than 40 example programs, one feature each.

## Documentation

The documentation site is **https://bero.github.io/BoldForDelphi/**. It holds:

- [Core concepts](docs/concepts/index.md): object space, OCL, derived attributes, persistence, subscriptions, logging
- [Class guides](docs/classes/index.md) for the classes you use most, and the
  [class reference](docs/reference/index.md) converted from the original Bold 4.0 help
- [FAQ](docs/faq.md), [Roadmap](ROADMAP.md) and [Changelog](CHANGELOG.md)
- [Development](docs/development/index.md): source layout, building, tests and code coverage

## Databases

| Toolchain | Adapter | Notes |
|-----------|---------|-------|
| Delphi | FireDAC | Recommended. Included with Delphi |
| Delphi | UniDAC | Optional. Needs a [UniDAC](https://www.devart.com/unidac/) license; set the `UniDAC` environment variable |
| Free Pascal | Zeos 8.0 | [ZeosLib](https://sourceforge.net/projects/zeoslib/), free; package `BoldZeos.lpk` |
| Both | XML file | No database server; `TBoldPersistenceHandleFileXML` |

The test suite runs on SQLite, SQL Server and PostgreSQL. Bold itself has **no runtime dependencies** beyond the
Delphi or Free Pascal runtime library and the database access library you choose.
[Persistence](docs/concepts/persistence.md) describes the adapters and the SQL dialect setting for each database.

## Tests and code coverage

Tests are in `UnitTest/`. Delphi runs them with DUnitX; Free Pascal runs the same test units with FPCUnit, and
GitHub Actions runs the Free Pascal suite on Linux and Windows on every push. Code coverage is tracked on
[Codecov.io](https://codecov.io/gh/bero/BoldForDelphi).

**Current Statistics** (as of 2026-12-26):
- **Tests**: 2797 total (2797 passing, 0 ignored, 0 failed)
- **Code Coverage**: 59.0% (45,245 / 76,676 lines covered, measured 2026-12-26). It was 62.3% of 63,143 lines on
  2026-11-14; more units are measured now, among them many of the VCL controls.

[UnitTest/README.md](UnitTest/README.md) says how to set up, build and run the tests, on Delphi and Free Pascal,
against several database engines and with code coverage.

## Progress since the Embarcadero release

Embarcadero's repository ([Embarcadero/BoldForDelphi](https://github.com/Embarcadero/BoldForDelphi), branch
`master`) holds the source as it was published in September 2020: Bold 4.0.1.0 from 2004. Its README says that this
source is not Unicode-compatible and is made for Delphi 7 or Delphi 2007. This repository continues from that
source. The figures in this section are from 2026-12-14.

| | Embarcadero `master` | This repository |
|---|---|---|
| Compilers | Delphi 7 and 2007, not Unicode | Delphi 11.3, 12.3 and 13.1; Free Pascal 3.2.2 with Lazarus 4 |
| Programs | Win32 | Win64 and Linux64 (Win32 still compiles) |
| User interface | VCL | VCL, FireMonkey, LCL |
| Database access | BDE, ADO, dbExpress, IBX, DOA, DBISAM, SQLDirect, Advantage | FireDAC, UniDAC, Zeos (most old adapters moved to `Source/Deprecated`) |
| Tests | not included; Boldsoft's own DUnit suite had more than 200 tests in 40 units | DUnitX and FPCUnit, see [Tests and code coverage](#tests-and-code-coverage) |
| Continuous integration | none | GitHub Actions on every push: Free Pascal on Linux and Windows, PostgreSQL |
| Installation | by hand | TMS Smart Setup, DPM, or by hand |
| Documentation | Boldsoft's PDF guides | documentation site, class reference, tutorial, more than 40 examples |

### Statistics

This repository has 1067 commits since the Embarcadero release: 106 in 2021, 2 in 2022 and 2023, 139 in 2024, 112
in 2025 and 708 in 2026. `Source/` went from 681 units with 253,166 lines to 765 units with 334,955 lines; 168,278
lines were added there and 73,382 removed. The tests are 228 units with 103,280 lines in `UnitTest/`. Boldsoft's
DUnit suite, which `master` does not include, came into this repository in 2024 and was ported to DUnitX in 2025.

The commits by their main purpose, judged from the commit message:

| Purpose | Commits |
|---|---:|
| Bug fixes | 221 |
| Tests and test tools | 216 |
| New features | 171 |
| Cleanup and refactoring | 146 |
| Porting to Free Pascal, Linux and 64-bit | 101 |
| Documentation | 97 |
| Build, packages and CI | 90 |
| Optimizations | 16 |
| Merges and other | 9 |

Each commit counts once. The merges of the Attracs branch in 2021 and 2024 are single commits that hold many fixes
and optimizations of their own (the 2021 merge changed 672 files), so the table understates both.

The [changelog](CHANGELOG.md) is kept from release 25.10.0 (November 2025) on. It has 87 entries under Fixed, 78
under Added, 45 under Changed and 9 under Removed.

### The most important changes

- **Unicode and current Delphi.** Bold compiles with Delphi 11.3, 12.3 and 13.1 and builds 64-bit programs. Much
  of the groundwork came from the Attracs branch, a Bold in production use for two decades, developed mostly by
  Daniel Mauric (see [Credits](#credits)). It was merged in 2021 and again in 2024: Unicode and years of fixes from
  a system with more than 200 classes.
- **Free Pascal, Lazarus and Linux** ([#117](https://github.com/bero/BoldForDelphi/issues/117)). Bold's core no
  longer depends on the VCL, and off Windows not on the Windows API, MSXML or COM. It compiles with Free Pascal
  3.2.2 on Linux and Windows, and with Delphi for Linux64. Lazarus has runtime and design-time packages, with
  Bold's non-visual components on its palette, and a Zeos database adapter.
- **FireMonkey and LCL clients.** `TBoldDataSet` is ported to the current `TDataSet` API and fixed, so
  LiveBindings and the LCL's data-aware controls show Bold objects. FireMonkey has a Bold-aware grid
  (`TBoldGridFMX`, [#140](https://github.com/bero/BoldForDelphi/issues/140)) and navigator (`TBoldNavigatorFMX`,
  [#146](https://github.com/bero/BoldForDelphi/issues/146)), and the OCL editor is an FMX and an LCL dialog too
  ([#124](https://github.com/bero/BoldForDelphi/issues/124)).
- **Current database access.** FireDAC and UniDAC adapters for Delphi, Zeos for Free Pascal. Bold creates, drops
  and checks for databases itself, and the test suite runs on SQLite, SQL Server and PostgreSQL.
- **Faster persistence.** Multi-row inserts (`MultiRowInsertLimit`); parameterized id lists, padded to fixed sizes
  so that the database reuses its query plans
  ([#75](https://github.com/bero/BoldForDelphi/issues/75)–[#77](https://github.com/bero/BoldForDelphi/issues/77));
  `collect(role)` evaluated in SQL ([#96](https://github.com/bero/BoldForDelphi/issues/96)); one query instead of
  one per object when a multilink is derived from a loaded class extent
  ([#97](https://github.com/bero/BoldForDelphi/issues/97)); and an object of a loaded class extent found there
  instead of in the database (`FetchFromClassList`).
- **Data integrity.** No partial commit when a lost connection destroys the transaction
  ([#38](https://github.com/bero/BoldForDelphi/issues/38)); a failed `UpdateDatabase` raises instead of seeming to
  succeed ([#66](https://github.com/bero/BoldForDelphi/issues/66)); read transactions no longer stay open and hold
  row locks ([#81](https://github.com/bero/BoldForDelphi/issues/81)); FireDAC no longer writes one new object's
  values into others saved with it ([#88](https://github.com/bero/BoldForDelphi/issues/88)); `UpdateDatabase` no
  longer reads an object that a PreUpdate subscriber freed ([#62](https://github.com/bero/BoldForDelphi/issues/62)).
- **BoldDraft**, a standalone model editor for Windows and Linux with an LCL and an FMX client
  ([#128](https://github.com/bero/BoldForDelphi/issues/128)): classes, attributes, associations, methods and
  derivations, the consistency check and code generation, without the Delphi IDE.
- **Database tools.** `TBoldDbCopy` copies a database, and `TBoldDbValidator` checks its structure and data in
  several threads.
- **Diagnostics.** A log with pluggable sinks, SQL logging with the parameter values, and an exception log that
  writes every exception with its call stack when one unit is in the uses clause
  ([#130](https://github.com/bero/BoldForDelphi/issues/130)).
- **Tests and tools.** Boldsoft's DUnit suite, ported to DUnitX, grew into the suites above; Free Pascal runs the
  shared test units with FPCUnit. There are memory checks (FastMM4, heaptrc), a matrix of database adapters and
  engines, and code coverage on Codecov.
- **Removed.** C++Builder and CLX support, and Bold's copies of functions that the Delphi RTL has.

## Contributing

Bug reports, pull requests, documentation, examples and reports of how Bold works with your database, Delphi or
Lazarus version are all welcome. [Contributing](docs/contributing.md) describes the workflow. Plans and open items are in
the [Roadmap](ROADMAP.md).

## Versioning

Releases are tagged `Year.Month.build`, unpadded and without a prefix (for example `27.1.0`). The tag is the release
identity: TMS Smart Setup and DPM install from it. Each release is described in the [Changelog](CHANGELOG.md);
[`packaging/release-checklist.md`](packaging/release-checklist.md) is the release procedure.

## Community and resources

- **Documentation**: https://bero.github.io/BoldForDelphi/
- **Issues**: https://github.com/bero/BoldForDelphi/issues
- **Discord**: https://discord.gg/C6frzsn
- **Blog**: http://boldfordelphi.blogspot.com/
- **Wiki**: https://delphi.fandom.com/wiki/Bold_for_Delphi and the [GitHub wiki](https://github.com/bero/BoldForDelphi/wiki)
- **Original PDF guides** from Boldsoft: the [`Doc`](Doc) folder

## Credits

- **Boldsoft** created Bold. The source published in 2020 is its release 4.0.1.0 from 2004.
- **Embarcadero** published the source under the MIT license in 2020.
- **Daniel Mauric** ([@MauricDaniel](https://github.com/MauricDaniel)) did most of the work on the Attracs branch
  of Bold, the Unicode version that Attracs runs in production. He wrote 586 of the 706 commits of Attracs' own Bold
  repository (private, 2018 to 2026) and 103 of the 124 commits of the
  [AttracsBold](https://github.com/Embarcadero/BoldForDelphi/tree/AttracsBold) branch at Embarcadero. Those 103
  commits from 2021 are part of this repository's history: the merge of the Attracs branch into the open source
  (672 files), the FireDAC and UniDAC adapters, creating, dropping and checking for databases from Bold, the Bold
  actions (create, evolve and validate the database, discard changes, autosubscription of codederived Boldmembers,
  the form saver's OK, Apply and Cancel), the constraint validator, a subscribable undo handler, JSON messages for
  the object space synchronization, one design package with everything, and the 64-bit platform flag on every component.
  The merges of 2024 brought in later work from the Attracs repository.
- **Stefan Westner**'s version of Bold was merged with the Attracs branch in 2024.

## License

MIT License. The source code was made available by Embarcadero. The original Boldsoft release is version 4.0.1.0
(Bold for Delphi 4.0, 2004-04-23).
