# Installation

This page installs Bold in the Delphi IDE or in Lazarus. The quickest route in Delphi is a package manager; the
manual route builds the design-time package from source.

## Requirements

<!-- The platform table is maintained once, in README.md, and included here. Edit it there. -->

--8<-- "README.md:platforms"

- **Delphi**: one package folder per compiler. `packages\Delphi13` serves 13.0 and 13.1 (Community Edition
  included), `packages\Delphi12.3` serves every 12.x, and `packages\Delphi11.3` is for 11.3.
- **Lazarus**: Lazarus 4 with Free Pascal 3.2.2 or later. SQL databases are reached through
  [Zeos](https://sourceforge.net/projects/zeoslib/) 8.0.
- **A database**: SQLite needs no server and is the easiest start. The test suite also runs on SQL Server and
  PostgreSQL; Firebird, Oracle and MariaDB/MySQL have SQL dialects too, but less testing. See
  [Persistence](../concepts/persistence.md).
- **Git**, to clone the repository (or download the source as a ZIP from GitHub).

## Delphi: with a package manager (recommended)

Both package managers download Bold's source, build the design-time package `dclBold` for your Delphi version and
register it, so the manual steps below are not needed.

### TMS Smart Setup

Smart Setup is free and also works with Delphi Community Edition (see [the note](#delphi-community-edition) if the
build fails there).

1. **Install Git** from [git-scm.com](https://git-scm.com/downloads/win) if you do not have it. Smart Setup uses it to
   get Bold's source.
2. **Install Smart Setup:** download the installer from
   [doc.tmssoftware.com/smartsetup/download](https://doc.tmssoftware.com/smartsetup/download) and run it.
3. **Close Delphi.**
4. **Install Bold** in one of the three ways below; the first is the easiest. Bold is on TMS's *community* server,
   which is off until you enable it. Ask for a release by its number: without one, Smart Setup installs the newest
   commit of the `develop` branch, which is not a release.
5. **Start the 32-bit Delphi IDE**, open or make a VCL form, and search the Tool Palette for `TBoldModel`.

#### 1. TMS Smart Setup GUI (recommended)

Start **TMS Smart Setup** from the Start menu, or `tmsgui.exe`. The first time, it asks which servers to enable: choose
**community**. The **tms** server is for TMS's own products and asks for a TMS account; Bold does not need it. Type
`bold` in the search box, right-click `bero.boldfordelphi`, choose **Install version** and take the newest version
number.

#### 2. TMS Smart Setup Console

Start **TMS Smart Setup Console** from its icon, and run:

```shell
tms server-enable community
tms install bero.boldfordelphi:27.1.0
```

#### 3. PowerShell

The installer does not put `tms.exe` on the PATH, so name its folder:

```powershell
& "$env:LOCALAPPDATA\TMS Setup\tms.exe" server-enable community
& "$env:LOCALAPPDATA\TMS Setup\tms.exe" install bero.boldfordelphi:27.1.0
```

#### What Smart Setup does

Smart Setup keeps its settings and the products in a working folder. Use the same way, and in PowerShell the same
folder, when you update Bold later.

Smart Setup clones Bold from GitHub, builds `dclBold` for every installed Delphi version it supports (11, 12 and
13, for the 32-bit IDE), registers the package in the IDE and puts Bold's compiled units on the library path (the
sources go on the browsing path). These units are for 32-bit applications only; for a 64-bit application, see
[Step 3](#step-3-let-your-projects-find-bolds-source). To move to a newer release, install that version in the same way.

#### Delphi Community Edition

Smart Setup 4.0 stops with `Rad Studio CE detected` and then `One or more errors occurred` when the registry has no
`PlatformSDKs` key for Delphi. Make the empty key once in PowerShell, with Delphi closed, and install again. `37.0` is
Delphi 13.

```powershell
New-Item -Path "HKCU:\Software\Embarcadero\BDS\37.0\PlatformSDKs"
```

If PowerShell says that the key exists already, the cause is another one.

### DPM

!!! note "Not for Delphi Community Edition"
    DPM builds Bold with Delphi's command-line compiler, which Community Edition does not have ("This version of the
    product does not support command line compiling"). Use [TMS Smart Setup](#tms-smart-setup) or the
    [manual installation](#delphi-manual-installation).

DPM adds Bold to one project at a time, not to the whole IDE. These steps try it on a new, empty project with
Delphi 13. For a project of your own, start at step 3 and use its path.

1. **Install DPM** (free) from
   [github.com/DelphiPackageManager/DPM/releases](https://github.com/DelphiPackageManager/DPM/releases). The
   installer adds `dpm.exe` to the PATH and a plugin to the IDE.
2. **Make an empty project.** In Delphi, choose **File → New → Windows VCL Application**. Choose
   **File → Save All**, keep the name `Unit1.pas`, and save the project as `C:\Temp\DpmTest\DpmTest.dproj`. The
   project needs nothing from Bold. With another folder or name, use yours in step 4: the `.dproj` file, not the
   `.dpr`.
3. **Close Delphi**, because DPM changes the project file.
4. **Add Bold to the project.** Open a new PowerShell window and run this line. The quotes are needed: without them
   PowerShell splits `13.0` at the dot, and DPM stops with `Unknown option : .0`.

    ```powershell
    dpm install bero.BoldForDelphi "C:\Temp\DpmTest\DpmTest.dproj" "-compiler=13.0" "-platforms=Win32"
    ```

    For another Delphi, write `11.0` or `12.0` in place of `13.0`. The first time, DPM builds Bold's design-time
    package, which takes a while.
5. **Open the project again** in the 32-bit Delphi IDE. The Bold components are on the palette while it is open.
   This needs Bold 27.1.0 or later: with 26.9.0 the components do not appear.
6. **Check that it compiles.** Put a `TBoldModel`, a `TBoldSystemTypeInfoHandle` and a `TBoldSystemHandle` on the
   form, save, and press F9. An empty form opens. You can now delete the project.

Instead of steps 3 to 5 you can stay in the IDE: right-click the project in the Projects pane, choose
**Manage DPM Packages** and install `bero.BoldForDelphi`. Then choose **File → Save All** and **File → Close All**, and
open the project again. The Bold components are not on the palette until the project has been opened again.

Use either Smart Setup or DPM for Bold in one Delphi version, not both. Uninstall the one before you install with the
other, or a Debug build can use the wrong version of Bold without a warning.

The packages are Win32 for Delphi 11, and Win32 and Win64 for Delphi 12 and 13. They come from the public feed at
[delphi.dev](https://delphi.dev), so no source needs to be configured. DPM puts Bold's compiled units on the project's
search path (`$(DPMSearch)`).

## Delphi: manual installation

### Step 1: Get the source

```shell
git clone https://github.com/bero/BoldForDelphi.git
```

Or download the source as a ZIP from GitHub and extract it, for example to `C:\BoldForDelphi`.

### Step 2: Build and install the design-time package

1. Open the package project for your Delphi version with **File → Open Project**:

    | Delphi version | Package project |
    |----------------|-----------------|
    | Delphi 11.3 Alexandria | `packages\Delphi11.3\dclBold.dproj` |
    | Delphi 12.3 Athens | `packages\Delphi12.3\dclBold.dproj` |
    | Delphi 13 Florence | `packages\Delphi13\dclBold.dproj` |

2. Build it with **Project → Build** (Shift+F9). The BPL goes to `packages\Bin` (Win32) or `packages\Bin64`
   (Win64, for the 64-bit IDE of Delphi 12.3 and 13).
3. In the Projects pane, right-click the package and choose **Install**.
4. Check **Component → Install Packages...**: "Bold for Delphi" is in the list.

Each [GitHub release](https://github.com/bero/BoldForDelphi/releases/) also has the three Win32 BPLs
(`dclBold280.bpl` for 11.3, `dclBold290.bpl` for 12.x, `dclBold370.bpl` for 13). To use one, install it with
**Component → Install Packages... → Add**. You still need the source from Step 1, because your projects compile
Bold's units.

### Step 3: Let your projects find Bold's source

A Bold application compiles Bold's units from source, so the project's search path must name Bold's source folders
(**Project → Options → Building → Delphi Compiler → Search path**), including `Source\Common\Include` for
`bold.inc`. The easiest way is to copy the search path of an example project, such as
`examples\Tutorial\Step1_NewProject\Step1.dproj`, and adjust its relative paths to where your project is.

After an installation with a package manager you usually do not need all these folders:

- **Smart Setup** puts Bold's compiled units on the library path, but not `bold.inc`, which the code that Bold
  generates from your model includes. Add one folder to the project's search path: `Source\Common\Include` in
  Smart Setup's copy of Bold. That copy is `Products\bero.boldfordelphi\src` in the working folder, so for example
  `C:\Users\<you>\AppData\Local\TMS Setup\Products\bero.boldfordelphi\src\Source\Common\Include`.
  This is enough for a 32-bit application. A 64-bit application needs all of Bold's source folders, as above, from
  the same copy.
- **DPM** puts Bold's compiled units, with `bold.inc`, on the project's search path. You add nothing.

To avoid repeating this in every project, add the folders once to Delphi's own library path instead:
**Tools → Options → Language → Delphi → Library → Library path**. Choose the platform at the top first, because each
platform has its own list. The setting applies to all projects on that computer, but it is not saved in the project,
so another developer or a build server needs it too.

### A Delphi version that is not listed

1. Copy the folder of the closest supported version (for example `packages\Delphi13` for Delphi 14).
2. Name the copy after the new version (for example `packages\Delphi14`).
3. Build and install it. The package uses `LIBSUFFIX AUTO`, so the BPL is named after the compiler
   (`dclBold380.bpl` for Delphi 14) and no version setting needs editing.

!!! tip
    When it works, please send a pull request that adds the new package folder to the repository.

## Lazarus and Free Pascal

Bold's Lazarus packages are in `packages\Lazarus`; its
[README](https://github.com/bero/BoldForDelphi/blob/develop/packages/Lazarus/README.md) says what each package
holds. They need Lazarus 4 with Free Pascal 3.2.2 or later. The CI builds them with Lazarus 4.4 on Linux, and the
steps below install them in Lazarus 4.8 on 64-bit Windows. The design-time package puts Bold's non-visual components
on the palette and has the OCL editor. Bold's visual controls are VCL only; an LCL application shows Bold objects
through `TBoldDataSet` and the LCL's data-aware controls. Models are edited with the standalone model editor
(`Tools/ModelEditor`, which has an LCL client) or in Delphi, and loaded from their `.bld` file.

1. **Install Lazarus.** On Windows, the installer from
   [lazarus-ide.org](https://www.lazarus-ide.org/index.php?page=downloads) includes Free Pascal and the Lazarus
   source, which the rebuild in step 6 compiles. With winget:

    ```shell
    winget install --id Lazarus.Lazarus --exact
    ```

    Add `--version 4.4` for the version the CI uses. On Debian and Ubuntu, install `lazarus-src` as well: the
    design-time package needs the source of `BuildIntf`, which those distributions ship as source only.

2. **English menus (optional).** Lazarus starts in the language of the operating system. In
   **Tools → Options → Environment → General → Language**, choose **English [en]**, not
   **Automatic (or English)**, which follows the system, and restart Lazarus. The steps below use the English names.

3. **Get the source**, as in [Step 1](#step-1-get-the-source).

4. **Open the design-time package.** Choose **Package → Open Package File (.lpk) ...** and open
   `packages\Lazarus\dclBold.lpk`. Lazarus finds the two runtime packages it requires, `Bold.lpk` and
   `BoldLCL.lpk`, in the same folder.

5. **Linux only: choose the widget type.** The rebuild in the next step links Lazarus with a GUI library, GTK 2 unless
   you choose another, and stops with `Error while linking` when its development files are missing. Either install them
   (`libgtk2.0-dev` on Debian and Ubuntu), or use Qt 5: install `libqt5pas-dev`, choose
   **Tools → Configure "Build Lazarus"**, set the LCL widget type to `qt5` and save the settings.

6. **Install it.** In the package window, choose **Use → Install**. Lazarus asks three questions:

    1. **Automatically installed packages**: installing `dclBold` installs `Bold` and `BoldLCL` too. Choose **OK**.
    2. **Suspicious include path**: "The package Bold adds the path `..\..\Source\Common\Include` to the include
       path of the IDE". Choose **Continue**, or **Continue and do not ask again**. The path is intended: a project
       that requires Bold finds `bold.inc` through it, and the folder holds only Bold's include files. Lazarus asks
       this about every package that passes an include path on.
    3. **Rebuild Lazarus?**: choose **Yes**. Lazarus compiles itself with the three packages and restarts.

7. **Check the palette.** It has three new pages: **Bold Handles** (`TBoldModel`, `TBoldSystemHandle`, the list and
   expression handles and the others), **Bold Persistence** (`TBoldPersistenceHandleDB`,
   `TBoldPersistenceHandleFileXML`) and **Bold Misc** (`TBoldDataSet` among others). The "..." button of an
   `Expression` property in the Object Inspector opens the OCL editor.

A project requires `Bold`, or `BoldLCL` for an LCL application, and never `dclBold`, so it links no registration
code. The Zeos database adapter has its own design-time package, `dclBoldZeos.lpk`, which is installed the same way
once Lazarus knows Zeos's packages (see the
[Lazarus README](https://github.com/bero/BoldForDelphi/blob/develop/packages/Lazarus/README.md)).

The command-line builds in the repository (the `build.sh` scripts of the Free Pascal tests, of the Lazarus packages'
checks and of the Invoicing examples) also run in Git Bash on Windows. They find Lazarus in `C:\lazarus`, or in the
folder that `LAZARUS_DIR` names.

## Check the installation

After installing in Delphi, the Tool Palette has these pages:

- **Bold Handles**: `TBoldModel`, [TBoldSystemHandle](../classes/TBoldSystemHandle.md),
  `TBoldSystemTypeInfoHandle`, [TBoldListHandle](../classes/TBoldListHandle.md),
  [TBoldExpressionHandle](../classes/TBoldExpressionHandle.md) and more
- **Bold Controls**: `TBoldGrid`, `TBoldEdit`, `TBoldComboBox`, `TBoldNavigator` and more (VCL)
- **Bold Persistence**: `TBoldPersistenceHandleDB`, `TBoldDatabaseAdapterFireDAC`, `TBoldPersistenceHandleFileXML`
- **Bold Misc**: `TBoldDataSet` and other helpers

Bold's actions (`TBoldActivateSystemAction`, `TBoldUpdateDBAction`, `TBoldCreateDatabaseAction` and others) are not
on the palette: add them in the action list editor with **New Standard Action**, category **Bold Actions**.

## Upgrading an existing VCL application

Bold keeps supporting VCL applications, including applications written for an older Bold. To move one to a newer
release, install the new design-time package in place of the old one, check the project's search path
([Step 3](#step-3-let-your-projects-find-bolds-source)) and build. Most applications need no other change. The lists
below name the changes that can need an edit in the application, newest first. The
[changelog](https://github.com/bero/BoldForDelphi/blob/develop/CHANGELOG.md) marks each new one **Action needed**.

### From release 26.9.0

The changelog has the list: [Upgrading from 26.9.0](../changelog.md#upgrading-from-2690). Most VCL applications need
only its first three steps: the new design-time package, Bold's new and shorter list of folders on the search path
([Step 3](#step-3-let-your-projects-find-bolds-source)), and `BoldEnvironmentVCL` in one uses clause when the
application has no Bold-aware control.

### Before release 25.12, or from Bold 4

- **Delphi 11.3 or later.** There are packages for Delphi 11.3, 12.x and 13 (see [Requirements](#requirements)).
- **The search path.** The source moved into subfolders, and projects name them with relative paths instead of
  environment variables. Replace the Bold part of the search path as [Step 3](#step-3-let-your-projects-find-bolds-source)
  describes.
- **Database adapters.** The ADO, BDE, DBExpress, Advantage, IBX and SQLDirect adapters are in `Source\Deprecated`.
  They are not in the packages and are not maintained. Move the application to a supported adapter, such as FireDAC
  (see [Adapters](../concepts/persistence.md#adapters)).
- **CLX and C++Builder** support is removed.
- **Removed units.** `BoldMath`: its `Floor`, `MaxIntValue`, `MaxValue`, `MinValue` and `MinIntValue` are in
  `System.Math`. `BoldVersionInfo`: the version is in the package projects only.
- **Removed `BoldUtils` routines:**

    | Removed | Use instead |
    |---------|-------------|
    | `CharInSet`, `DirectoryExists`, `ForceDirectories` | The routines with the same names in `System.SysUtils` |
    | `BoldTrim` | `Trim` |
    | `BooleanToString(B)` | `BoolToStr(B, True)` |
    | `BoldIsPrefix(S, Prefix)` | `StartsStr(Prefix, S)` from `System.StrUtils`; both are case-sensitive |
    | `BoldParseFormattedDate`, `BoldParseFormattedDateList`, `BoldSeparatedAppend`, `BoldStrEqual`, `BoldStrStringEqual`, `CapitalisedToSpaced`, `SpacedToCapitalised`, `DateToStrFmt`, `EnsureTrailing`, `EnumToStrings`, `FileTimeToDateTime`, `GetComputerNameStr`, `IsLocalMachine` | Removed because Bold did not use them. An application that calls one keeps its own copy, taken from the earlier source |

## Troubleshooting

### "bold.inc not found"

The project's search path lacks `Source\Common\Include`. This also happens after an installation with Smart Setup,
which does not add that folder. See [Step 3](#step-3-let-your-projects-find-bolds-source).

### The components are not on the palette

- Check that the package is installed and enabled in **Component → Install Packages...**.
- Check that the packages it requires are loaded.

### Delphi reports a missing procedure in dclBoldFMX when it starts

The message ends in "could not be located in the dynamic link library ... `dclBoldFMX370.bpl`" (another number for
another Delphi version). The optional package `dclBoldFMX` uses `dclBold` and was built against an older one. After
every update of Bold, build both again: `dclBold` first, then `dclBoldFMX`.

### The package does not compile

- Make sure you opened the package for your Delphi version.
- Make sure no older Bold package is installed.
