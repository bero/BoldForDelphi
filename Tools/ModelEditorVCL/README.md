# BoldModelEditor

Bold's classic VCL model editor (`Source/UMLModel/Editor`) as an ordinary
Windows program. Use it to debug the model editor, its plugins and the database
evolutor without a second Delphi IDE.

It is a tool for working on Bold itself. To edit the model of an application
without the IDE, use [BoldDraft](../ModelEditor/README.md).

## Debug with it

1. Open `BoldModelEditor.dproj` in Delphi. It starts as Debug, Win64. You do not
   have to install a Bold package, and the search paths are relative to this
   repository.
2. Set a breakpoint, for example in `TBoldDataBaseEvolutor.CalculateScript`
   (`Source/PMapper/DBEvolutor/BoldDbEvolutor.pas`).
3. Press **F9** and choose **Tools > Evolve database** in the model editor.

The debugger also stops at database errors that Bold handles itself, such as
"no such table". Choose **Continue**.

## The model and the database

- Without a parameter the program opens `Model.bld` in this folder. To open
  another model, enter its path in **Run > Parameters**.
- The database is an SQLite file with the name of the model, in the model's
  folder: `Model.db`. To start again without tables, close the program and delete
  the file. **Tools > Generate Database** creates the tables.
- **File > Save and Generate All** saves the model and writes the business
  classes to the model's folder. Git ignores the classes and the database here,
  but not `Model.bld`: do not commit it by accident after a test.

## What differs from the IDE

- The define `NO_OTA` leaves out the parts of the plugins that need the IDE, such
  as adding the generated units to the project and saving the project first.
- The current folder is the model's folder. In the IDE it is the IDE's own `bin`
  folder.

## Files

| File | What it holds |
| --- | --- |
| `BoldModelEditor.dpr` | links the plugins and opens the editor as the main form |
| `ModelSource.pas` | what the data module of an application holds: the model, the link to its `.bld` file, and the SQLite connection |
| `Model.bld` | a small model: buildings, persons and ownerships |
