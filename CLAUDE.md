# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Delphi/Bold Framework Conventions
- This is a Delphi codebase using the Bold for Delphi framework. When editing Delphi code, always check that accessed properties/methods are public or published (not protected/private). Verify correct unit imports (e.g., System.SysUtils) before finishing edits.
- Bold OCL expressions have specific syntax — do not guess OCL chains. Ask the user or search the model files for the correct OCL path before making changes.

## Project Overview

Bold for Delphi is a Model-Driven Architecture (MDA) framework and Object-Relational Mapping (ORM) tool. It enables UML-based model development with OCL (Object Constraint Language) queries, automatic code generation, and sophisticated database persistence. Originally released by Boldsoft in 2004, it was open-sourced by Embarcadero in 2020 under MIT license.

**Current Release**: 26.9.1 (tags are `Year.Month.build`, see `packaging/release-checklist.md`); the original Boldsoft product version was 4.0.1.0 (2004), still cited in README
**Target Platforms**: Delphi 11.3 Alexandria, 12.3 Athens and 13.1 Florence, and Lazarus / Free Pascal. Programs (examples, tools, test programs) are built and tested for Win64 and Linux64; Win32 still compiles but is no longer built or tested. The design-time packages are built for Win32 and Win64. See README.md, Platforms.

## Claude Code Instructions

By default never guess to generate the answer. If information is missing ask for clarification. Only guess if the prompt actually tells you to.

### Important Paths (REMEMBER THESE!)

- **UnitTest.exe**: `C:\Attracs\BoldForDelphi\UnitTest\UnitTest.exe`
- **UnitTest project folder**: `C:\Attracs\BoldForDelphi\UnitTest`

### Testing Strategy for Bold Source Changes

When modifying any code in `Source/`, follow this workflow:

#### 1. Check Coverage First
Before making changes, check if the method(s) you're modifying have 100% test coverage.
- Look at `UnitTest/coverage_report/CodeCoverage_summary.html`
- If already 100% covered, proceed to step 4

#### 2. Write Test First (if not fully covered)
Create a unit test that covers the code you're about to change:
- For **refactoring**: Write a test that passes with current code
- For **bugfix**: Write a test that FAILS with current code (demonstrates the bug)
- For bugfixes, confirm the RED baseline with the user before editing production code

#### 3. Building Unit Tests (MANDATORY - USE EXACTLY)

**Use the build.ps1 script** - it properly sets DUnitX and DelphiMocks environment variables:

```powershell
powershell -ExecutionPolicy Bypass -File "C:\Attracs\BoldForDelphi\UnitTest\build.ps1"
```

**Why use build.ps1?**
- Sets `$env:DUnitX` and `$env:DelphiMocks` correctly
- Avoids "Unit 'DUnitX.Loggers.Console' not found" errors
- Works reliably from bash shell

**DO NOT use inline env var setting** - it fails due to bash-to-PowerShell transition issues:
```powershell
# WRONG - env vars get mangled
powershell -Command "& { $env:DUnitX = '...'; ... }"
```

### Choosing the database engine

`UnitTest.ini` `[Database] Engine=` selects the engine (SQLite by default, in a temporary file per run). The environment
variable `BOLD_TEST_ENGINE` overrides it without editing the file, which is how a script runs the same exe
against several engines:

```powershell
powershell -Command "$env:BOLD_TEST_ENGINE='SQLServer'; & '.\UnitTest\UnitTest.exe' --run:Test.BoldBatchQueries 2>&1"
```

### The adapter x engine matrix

Bold SQL generation depends on the engine, the adapter wrappers depend on the DAC, and only driver
quirks depend on the pair. `UnitTest\run_matrix.ps1` runs the combinations that matter: the FireDAC build on
SQLite, SQL Server and PostgreSQL, then the DebugUniDAC build on the same engines when the UniDAC installation
has a SQLite provider (UniDAC 11), on SQL Server only otherwise, plus PostgreSQL when it has that provider
(skipped when UniDAC is not installed at all). The PostgreSQL rows need the server of `[PostgreSQL]` in
`UnitTest.ini`, and FireDAC needs a 64-bit `libpq.dll` (the test exes are Win64): the script takes the first
on the PATH, else the one in the newest `C:\Program Files\PostgreSQL\<version>\bin`, and puts its folder first
on the PATH for those rows. A PostgreSQL row that cannot run is reported as skipped, not failed. The test
bases create the databases when the server does not have them.
Run it when `Source\Persistence` or `Source\PMapper` change; the SQLite run alone is the everyday gate.

```powershell
powershell -ExecutionPolicy Bypass -File "C:\Attracs\BoldForDelphi\UnitTest\run_matrix.ps1"            # full matrix
powershell -ExecutionPolicy Bypass -File "C:\Attracs\BoldForDelphi\UnitTest\run_matrix.ps1" -SkipBuild -Filter Test.BoldBatchQueries
```

Logs land in `UnitTest\matrix_<adapter>_<engine>.log`; the exit code is the number of failed runs.

### Running Specific Tests

The `--run` filter uses the full namespace path `UnitName.ClassName[.TestName]`.

**IMPORTANT**: On Windows PowerShell, use this exact syntax to capture all output:

```powershell
# From project root (C:\Attracs\BoldForDelphi)
powershell -Command "& '.\UnitTest\UnitTest.exe' --run:Test.BoldUndoHandler.TTestBoldUndoHandler --consolemode:Verbose 2>&1"

# Run ALL tests in a test class
powershell -Command "& '.\UnitTest\UnitTest.exe' --run:Test.BoldPMappersDefault.TTestBoldPMappersDefault 2>&1"

# Run ONE specific test
powershell -Command "& '.\UnitTest\UnitTest.exe' --run:Test.BoldPMappersDefault.TTestBoldPMappersDefault.TestMockQueryWithBoldDbTypeField 2>&1"

# Run with quiet output
powershell -Command "& '.\UnitTest\UnitTest.exe' --run:Test.BoldDBInterfacesMock.TTestBoldDBInterfacesMock --consolemode:Quiet 2>&1"

# Run with verbose output (recommended for debugging)
powershell -Command "& '.\UnitTest\UnitTest.exe' --run:Test.BoldUndoHandler.TTestBoldUndoHandler --consolemode:Verbose 2>&1"
```

**Why this syntax?**
- `powershell -Command "& '...' 2>&1"` ensures both stdout and stderr are captured
- Use single quotes around the exe path for paths with spaces
- Always run from project root with `.\UnitTest\UnitTest.exe` path

#### 4. Make the Source Change
Now implement your refactoring or bugfix in Bold source.

#### 5. Run Full Coverage
```powershell
powershell -ExecutionPolicy Bypass -File "C:\Attracs\BoldForDelphi\UnitTest\run_coverage.ps1"
```

#### 6. Verify
- All tests pass
- Changed code is now covered in the coverage report

#### 7. Upload Coverage to Codecov.io (optional)
Use the `/coverage-cycle` skill — it covers conversion, upload, and the README statistics update.

**Summary**: Test-first for bugfixes (test fails then passes), test-first for refactoring (test passes before and after).

### Review before push

Tests show that the paths someone thought of behave. A review asks about the paths nobody runs: an object freed while a call to it is already queued, a re-entrant event, a dialog's set of buttons. Most serious Bold bugs so far were teardown and re-entrancy bugs, and a green suite hides them. So a push waits for a code review as it waits for the builds:

- **Review** commits that change `Source/`, above all teardown order, timers, threads and queues, subscriptions, and the SQL of `Source/Persistence` and `Source/PMapper`.
- **Skip** commits that change only docs, README, CHANGELOG, tests or the UI of examples: their tests and self-tests do that job.
- **Effort:** `/code-review medium`; `high` for threads or persistence. Never `max` or `ultra` unless the user asks for it.
- **Range:** exactly the commits about to be pushed: `/code-review medium <base>..<head>`, both ends as SHAs. `<base>` is origin/develop as fetched just before, the base of the chain; `<head>` its last commit. The skill diffs the two ends and reads the files at `<head>`, so the chain must sit on the current origin/develop (else origin's newer commits show up reversed), and a SHA, unlike `origin/develop`, does not move with a later fetch.
- **Who:** a session that did not write the code. With the two machines, the one that builds the Delphi side runs it in its verify worktree while it builds, and sends the findings as text or as a diff. No `--fix` on a tree the other session owns; `--comment` does not apply, since develop has no pull requests.
- **Findings:** the author checks each one, fixes the real ones in the commit they belong to, and says why for the rest. A finding nobody agrees on goes to the user before the push.

### Git Commit Messages

Do not include Claude references in git commit messages. No "Generated with Claude", no "Co-Authored-By: Claude", and no similar attributions.

### File Encoding

- **New Delphi units**: Always use UTF-8 with BOM
- **Existing units**: Convert to UTF-8 with BOM when modifying the file

### Writing Unit Tests

When adding unit tests to improve code coverage:

1. **Focus on uncovered lines** - Check the coverage report first. If a unit has 85/100 lines covered, write tests targeting the remaining 15 uncovered lines, not the already-covered code.

2. **Minimal tests for coverage** - Write the minimum test code needed to exercise uncovered paths. Don't add redundant tests for code already covered by existing tests.

3. **Check what's already tested** - Before writing tests, understand why existing coverage exists. Often, internal functions are exercised indirectly through other code paths.

4. **Target exception paths** - Uncovered lines are often error handling or edge cases. These typically require specific test scenarios (invalid input, null values, etc.).

5. **One test per gap** - If only one function/path is uncovered, one focused test is sufficient.

Example: If `BoldFoo.pas` has 97% coverage with only an exception handler uncovered, write a single test that triggers that exception - don't write additional tests for the already-covered happy paths.

### Keeping README.md Updated

When adding or modifying unit tests, update README.md's test count and coverage statistics — the `/coverage-cycle` skill includes the full procedure.

## Project Structure

### Folders to Ignore

- **Source/Deprecated/** - Contains deprecated database adapters (ADO, BDE, Advantage, DBExpress). Not used, not maintained. Ignore when searching for cleanup opportunities.

## Build Commands for Delphi projects and packages

- PowerShell script `C:\Attracs\DelphiStandards\DelphiBuildDPROJ.ps1`
This script in Powershell detect latest Delphi version and use that.
-DelphiVersion override used Delphi.
Read comments in the script for all details.

Example: Build MasterDetail project With latest Delphi (Delphi 13) and when Current folder is `C:\Attracs\boldfordelphi`

`C:\Attracs\DelphiStandards\DelphiBuildDPROJ.ps1 -Projectfile "examples\Simple\ObjectSpace\MasterDetail\MasterDetail.dproj" -DelphiVersion "37.0" -VerboseOutPut`

Example: Build Bold package for Delphi 12.3

`C:\Attracs\DelphiStandards\DelphiBuildDPROJ.ps1 -Projectfile "packages\Delphi12.3\dclBold.dproj" -DelphiVersion "23.0" -VerboseOutPut`

## Environment Setup

Core Bold packages use **relative paths** and require no environment variable setup. Clone/copy the repository to any location and build.

**Optional**: For UniDAC support, set the `UniDAC` environment variable in Delphi (Tools > Options > Environment Variables) pointing to the UniDAC installation root.

### UniDAC tests (optional - UniDAC is commercial and never required)

The default `Debug`/`Release` test builds compile empty stub twins of the UniDAC test units
(`UnitTest\Code\Persistence\UniDACStubs`), found through the unit search path - the same idea as
`Source\Common\Stubs`. No `$IFDEF` is involved, neither in code nor in the dpr. The build
configuration `DebugUniDAC` puts the real units (`UnitTest\Code\Persistence\UniDAC`) and
`$(UniDAC)\Source` first on the path instead, and writes its exe to `UnitTest\UniDAC\`:

```powershell
# UniDAC 10.4 does not compile with Delphi 13 - pin Delphi 12
powershell -ExecutionPolicy Bypass -File "C:\Attracs\BoldForDelphi\UnitTest\build.ps1" -Config DebugUniDAC -DelphiVersion 23.0
# The vendored 10.4 copy ships no SQLite provider, so select SQL Server through the environment
# variable instead of editing UnitTest.ini
powershell -Command "$env:BOLD_TEST_ENGINE='SQLServer'; & '.\UnitTest\UniDAC\UnitTest.exe' --run:Test.PersistenceUniDAC 2>&1"
```

With the licensed **UniDAC 11.0.1** (installed for Delphi 13 only; full source copied to `C:\Attracs\UniDAC-11.0.1`)
the same configuration builds on Delphi 13 without a version pin and runs on SQLite as well:

```powershell
$env:UniDAC = 'C:\Attracs\UniDAC-11.0.1'
powershell -ExecutionPolicy Bypass -File "C:\Attracs\BoldForDelphi\UnitTest\build.ps1" -Config DebugUniDAC
powershell -Command "$env:BOLD_TEST_ENGINE='SQLite'; & '.\UnitTest\UniDAC\UnitTest.exe' --run:Test.PersistenceUniDAC 2>&1"
```

The `DebugUniDAC` search path adapts to the installation through an MSBuild `Exists()` condition in
`UnitTest.dproj`: with `$(UniDAC)\Source\Uni.pas` present it compiles UniDAC from source (plus the SQLite
provider folder); otherwise it uses the compiled units in `$(UniDAC)\Lib\Win32` only. The Devart installer's
own `Source` folder holds stubs that need the source archive, and MSBuild's `-B` recompiles any `.pas` it
finds, so that folder must stay off the path for a compiled-only installation.

`build.ps1` defaults `$env:UniDAC` to `C:\Attracs\Attracs-Common\components\UniDAC` when the variable
is not set. A new UniDAC-only test unit needs an empty twin with the same unit name in `UniDACStubs`.
`UnitTest\Code\Persistence\UniDACProviderStubs` holds an empty `SQLiteUniProvider` and is the LAST entry on the
source-branch search path, so the test base can import the SQLite provider unconditionally: a real provider
wins when the installation has one, the stub keeps the vendored 10.4 copy compiling when it has not.

Stock UniDAC 10.4 does not compile on Delphi 13. A separately patched copy lives outside both repos in
`C:\Attracs\UniDAC-10.4-D13` (three local patches, documented in its `PATCHES.md`); it documents what a future
Attracs move to Delphi 13 would need. Never apply those patches to the Attracs-Common copy, which Attracs links
statically with Delphi 12.

## Compiler Directives (bold.inc)

No build in this repository defines `Attracs`; an application can define it in its project options.
bold.inc ends with an `{$IFNDEF Attracs}` block, so in every build and test run here that block switches
these off, even where bold.inc defined them earlier:

```pascal
{$UNDEF SpanFetch}                 // Efficient batch fetching (also commented out earlier)
{$UNDEF CompareToOldValues}        // Skip unchanged values in updates
{$UNDEF IDServer}                  // External ID server (improves write perf)
{$UNDEF NoNegativeDates}           // Restrict date range validation
{$UNDEF ConvertZeroDateToDateNil}  // Read the zero date (1899) from the database as nil
{$DEFINE NoMayUpdate}              // No MayUpdate/MayCommit queries (defined earlier too)
```

Code under `{$IFDEF Attracs}` or one of these defines is therefore compiled by no build here, and no
test covers it.

Other notable defines:
```pascal
{$DEFINE BoldJson}           // JSON serialization support (Delphi only, not under FPC)
{$DEFINE BOLD_NO_QUERIES}    // Turns off query mechanism (always on)
{$DEFINE BOLD_XMLDOM}        // Delphi XML streaming on Xml.xmldom (OmniXML) instead of MSXML;
                             // set by bold.inc off Windows, define it to test it on Windows
{$DEFINE BOLD_VCL}           // The VCL parts of BoldControlPack, BoldStringControlPack and BoldGUI
                             // (canvas, font/colour events, popup menu, hosting form); set by
                             // bold.inc for Delphi on Windows unless the project defines BOLD_NO_VCL
```

## Key Concepts

### Subscription Pattern
Bold uses a sophisticated subscription system for automatic UI updates when objects change. Components subscribe to objects/attributes and receive notifications on changes.

## Resources

- Wiki: https://delphi.fandom.com/wiki/Bold_for_Delphi
- Blog: http://boldfordelphi.blogspot.com/
- Discord: https://discord.gg/C6frzsn
