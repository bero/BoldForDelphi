# First Application

This guide builds a small Bold application from an empty Delphi VCL project: **persons** and the **buildings** they
own, stored in SQLite. It takes about half an hour and shows every piece a Bold application needs.

![The finished program: a grid with two persons, and below it a grid with the two buildings of the selected person](../images/first-application.png)

The upper grid shows all persons, the lower grid the buildings of the selected person.

!!! tip "Other routes"
    - To see a finished application first, run the [Quick Start](../quickstart.md) example.
    - For a longer guided course with explanations, follow the
      [Tutorial](https://github.com/bero/BoldForDelphi/tree/develop/examples/Tutorial), which builds an invoicing
      application in five steps.
    - For FireMonkey or Lazarus, start from the Invoicing example's
      [FMX](https://github.com/bero/BoldForDelphi/tree/develop/examples/Compound/Invoicing/FMX) or
      [LCL](https://github.com/bero/BoldForDelphi/tree/develop/examples/Compound/Invoicing/LCL) client: those
      frameworks bind through `TBoldDataSet` instead of the VCL controls used here.

The finished program is in Bold's source, in
[`examples/Simple/FirstApplication`](https://github.com/bero/BoldForDelphi/tree/develop/examples/Simple/FirstApplication). If a step does
not work, compare your project with it.

Before you start, [install](installation.md) the Bold package in Delphi.

## Step 1: Create the project

1. **File → New → Windows VCL Application** and save the project, for example as `Building.dproj`.
2. Put Bold's source folders on the project's search path, as
   [Installation, Step 3](installation.md#step-3-let-your-projects-find-bolds-source) describes. If you
   installed Bold with Smart Setup and build for Windows 32-bit, add only the folder `Source\Common\Include`; without it, the code generated in
   a later step does not compile (`File not found: 'bold.inc'`). If you used
   DPM, skip this.

## Step 2: Add a data module

**File → New → Other → Delphi Files → Data Module**. Make sure its **Name** is `DataModule1`, and save the unit as
`MainDataModule.pas`: the unit needs a name of its own, because a unit and a variable in it cannot both be called
`DataModule1`. The Bold components that are not visual live here, so every form can share them.

## Step 3: Add the Bold components

Drop these components on the data module:

| Component | Palette page | Purpose |
|-----------|--------------|---------|
| `TBoldModel` | Bold Handles | Holds the UML model |
| `TBoldSystemTypeInfoHandle` | Bold Handles | The run-time type information built from the model |
| [`TBoldSystemHandle`](../classes/TBoldSystemHandle.md) | Bold Handles | The object space at run time |
| `TBoldPersistenceHandleDB` | Bold Persistence | Loads and saves objects through a database adapter |

Connect them in the Object Inspector:

- `BoldSystemTypeInfoHandle1.BoldModel` → `BoldModel1`
- `BoldSystemHandle1.SystemTypeInfoHandle` → `BoldSystemTypeInfoHandle1`
- `BoldSystemHandle1.PersistenceHandle` → `BoldPersistenceHandleDB1`
- `BoldPersistenceHandleDB1.BoldModel` → `BoldModel1`

## Step 4: Connect the database

1. Drop a `TFDConnection` (FireDAC) on the data module. Set `DriverName` to `SQLite`, set `Params.Database` to a
   file name with its full path, such as `C:\Projects\Building\building.db`, and set `LoginPrompt` to `False`.
   FireDAC creates the file when it first connects, but not its folder. Without a path, Delphi looks for the file in
   its own program folder, where it may not create one.
2. Drop a `TBoldDatabaseAdapterFireDAC` (page Bold Persistence) and set:
    - `Connection` → `FDConnection1`
    - `DatabaseEngine` → `dbeGenericANSISQL92`, the SQL dialect Bold generates for SQLite
    - under `SQLDatabaseConfig`: `ColumnTypeForText`, `ColumnTypeForUnicodeText` and `ColumnTypeForAnsiText` →
      `TEXT`, and `ColumnTypeForInt64` → `INTEGER`, SQLite's own column types. This is the setup Bold's tests use.
3. Set `BoldPersistenceHandleDB1.DatabaseAdapter` → `BoldDatabaseAdapterFireDAC1`.

Another database needs another FireDAC driver and another `DatabaseEngine`;
[Persistence](../concepts/persistence.md#adapters) lists them. Every database except SQLite also needs its client
library; see [Troubleshooting](#database-client-libraries) below.

## Step 5: Create the model

1. Double-click `BoldModel1` to open the model editor.
2. Right-click in the tree and choose **New Class**. Bold adds a class called `NewClass`; change its **Name** to
   `Person`. Right-click the class and choose **New Attribute** for each attribute, and set its **Name** and
   **Type**:
    - `FirstName`: String
    - `LastName`: String
    - `Assets`: Currency
3. Add a second class, `Building`, with:
    - `Address`: String
    - `ZipCode`: Integer
4. Right-click the model's package and choose **New Association**. Name it `Ownership`. It has two ends,
   `AssociationEnd0` and `AssociationEnd1`; select each and set its **Name**, **Class** and **Multiplicity**. The
   class of an end is the class you reach through it:

    | End name | Class | Multiplicity |
    |----------|-------|--------------|
    | `OwnedBuildings` | Building | `0..*` |
    | `Owners` | Person | `0..*` |

    A person then has `OwnedBuildings` and a building has `Owners`. Leave **Embed** as it is, and do not make a class
    for the association: Bold adds one, `Ownership`, when it checks the model.

    !!! warning "Set both multiplicities before you check the model"
        **Tools → Consistency Check** and **Save and Generate All** first *boldify* the model: Bold fills in what is
        missing, such as an empty multiplicity (`0..1`) and the class of a many-to-many association. It does so only
        once, so an association that you add or change afterwards is not completed. Before you change associations
        later, open the **Tools** menu, and if it says **UnBoldify model**, choose that first. If you already see an
        error about the association, follow [these steps](#errors-about-an-association-in-the-model-editor).

5. Choose **File → Save and Generate All** in the model editor. If a file in Delphi is not saved, Bold asks to save
   all files first; choose **Yes**. Bold validates the model, saves it to a `.bld` file (the first time it
   asks for the file name), and generates the business classes next to the data module: `BusinessClasses.pas` with
   `BusinessClasses_Interface.inc`, and `BusinessClasses.inc` for the bodies of any methods you add to the model.
   When the model has a persistence handle, it then asks whether to check the database for schema changes. You
   can answer **No** now: [Step 8](#step-8-run-it) creates the tables. If you answer **Yes** and the database has no
   tables yet, Bold offers to create them. Later, answer **Yes** when you have changed the model.
   **Tools → Generate Code** generates the classes without saving a `.bld` file.

The unit is called `BusinessClasses` unless you set the model's **Unit name** (select the model, the top node of
the tree).

## Step 6: Use the business classes

Add `BusinessClasses.pas` to the project, so that it is in the `uses` clause of the `.dpr` (its initialization
section registers the classes with Bold), and to the `uses` clause of the data module:

```pascal
uses
  BusinessClasses;
```

The unit holds a Delphi class per model class, `TPerson` and `TBuilding`, with a property per attribute and per
association end.

## Step 7: Design the main form

Add `MainDataModule` to the main form's `uses` clause, then drop these components on the form.

**List handles**: two `TBoldListHandle` (page Bold Handles), one per list the form shows.

The first holds all persons. Set its `Name` to `blhAllPersons`, its `RootHandle` to `DataModule1.BoldSystemHandle1`
and its `Expression` to:

```
Person.allInstances
```

The second holds the buildings of the person selected in the first. Set its `Name` to `blhOwnedBuildings`, its
`RootHandle` to `blhAllPersons` and its `Expression` to:

```
ownedBuildings
```

A list handle that is the `RootHandle` of another handle passes on its current element, here the selected person. The
expression starts from that person, so the list changes when you select another one.

**Controls** (page Bold Controls):

- a `TBoldGrid` with `BoldHandle` = `blhAllPersons` and `BoldAutoColumns` = `True`
- a `TBoldNavigator` with `BoldHandle` = `blhAllPersons`, to add and delete persons
- a `TBoldGrid` with `BoldHandle` = `blhOwnedBuildings` and `BoldAutoColumns` = `True`
- a `TBoldNavigator` with `BoldHandle` = `blhOwnedBuildings`, to add buildings to the current person

The delete button of the second navigator removes the building from the person, but the building itself stays in the
database, as it can have other owners. To delete the building, set the navigator's `BoldDeleteMode` to
`dmUnlinkAllAndDelete`.

`BoldAutoColumns` gives the grid a column per attribute. Without it the grid has one column with an empty expression,
and typing in that fails. To choose the columns yourself, see [`TBoldGrid`](../classes/TBoldGrid.md).

**Actions**: drop a `TActionList`, and add with **New Standard Action** (category Bold Actions):

- `TBoldActivateSystemAction`, which opens and closes the system
- `TBoldUpdateDBAction`, which saves the changes
- `TBoldCreateDatabaseAction`, which creates the tables

Set the `BoldSystemHandle` property of each action to `DataModule1.BoldSystemHandle1`, and give each one a button.

**Closing the program**: select the form, go to the `OnCloseQuery` event in the Object Inspector and press
**Ctrl+Enter**. Fill in the event handler:

```pascal
procedure TForm1.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if DataModule1.BoldSystemHandle1.Active then
  begin
    BoldActivateSystemAction1.Execute;
    CanClose := not DataModule1.BoldSystemHandle1.Active;
  end;
end;
```

The activate action closes the system, and asks first whether to save if there are unsaved changes. Choose **Cancel**,
and the program stays open. Without this event handler, a program that is closed with unsaved changes loses them and
ends with an [error](#destroying-system-with-dirty-objects-when-the-program-closes).

## Step 8: Run it

1. Press **F9**.
2. The first time, click the button of the create database action: Bold creates a table for each class.
3. Click the button of the activate action to open the system.
4. Add persons with the first navigator and type in the grid. The grid shows each change at once.
5. Select a person and add buildings with the second navigator. Each new building belongs to that person. Select
   another person, and the second grid shows that person's buildings.
6. Click the button of the update action to save.
7. Change something and close the program without saving: it asks whether to save.

That is a working Bold application. To create the tables in code instead, call
`BoldPersistenceHandleDB1.CreateDataBaseSchema` before the system is opened, for example when the database file does
not exist yet.

## Working with objects in code

The generated classes are ordinary Delphi classes that live in the object space. The samples below run while the
system is open (step 8). A form that uses them needs three units in its `uses` clause: `MainDataModule`,
`BusinessClasses` for `TPerson` and `TBuilding`, and `BoldSystem` for `TBoldObjectList`.

### Create objects and links

```pascal
var
  Person: TPerson;
  Building: TBuilding;
begin
  Person := TPerson.Create(DataModule1.BoldSystemHandle1.System);
  Person.FirstName := 'John';
  Person.LastName := 'Doe';
  Person.Assets := 50000;

  Building := TBuilding.Create(DataModule1.BoldSystemHandle1.System);
  Building.Address := '123 Main Street';
  Building.ZipCode := 12345;

  Person.OwnedBuildings.Add(Building);   // Building.Owners now holds Person too
end;
```

### Query with OCL

```pascal
var
  RichPeople: TBoldObjectList;
  i: Integer;
begin
  RichPeople := DataModule1.BoldSystemHandle1.System.EvaluateExpressionAsNewElement(
    'Person.allInstances->select(assets > 100000)') as TBoldObjectList;
  try
    for i := 0 to RichPeople.Count - 1 do
      ShowMessage((RichPeople[i] as TPerson).FirstName);
  finally
    RichPeople.Free;   // AsNewElement: the caller owns the result
  end;
end;
```

### Save or discard changes

```pascal
DataModule1.BoldSystemHandle1.UpdateDatabase;   // write every change, in one database transaction
DataModule1.BoldSystemHandle1.System.Discard;   // or throw away the unsaved changes
```

## Troubleshooting

### "The database has no Bold tables yet", or errors about missing tables when the system opens

The database has no schema yet. Choose **Tools → Generate Database** in the model editor, run
`TBoldCreateDatabaseAction` once, or call `BoldPersistenceHandleDB1.CreateDataBaseSchema`.

### "SyncErr failed, no valid token" when the program starts

The `Expression` of a list handle is not valid OCL. Check that it holds only the expression, such as
`Person.allInstances`, and no text or tab copied along with it. The Object Inspector shows one line, so clear the
property and type the expression again.

### The second grid shows all buildings, not those of the selected person

Check `blhOwnedBuildings`: its `RootHandle` is `blhAllPersons`, and its `Expression` is `ownedBuildings`. With
`Building.allInstances` the list holds every building, whatever the `RootHandle` is. Buildings that were created
without an owner are not in any person's list.

### "Destroying system with dirty objects" when the program closes

The program was closed with the system open and changes that were not saved. Bold raises this error because those
changes are lost. The shutdown stops halfway, so `ReportMemoryLeaksOnShutdown` also shows a long list of objects. Add
the `OnCloseQuery` event handler from [Step 7](#step-7-design-the-main-form).

### "unable to open database file"

SQLite cannot open or create the file. Set `Params.Database` to a full path in a folder that exists and where you may
create files; see [Step 4](#step-4-connect-the-database).

### Errors about an association in the model editor

The consistency check shows one of these:

- `SingleLink between OwnedBuildings - Owners both ends have Embed=True ...`
- `Multi to multi association "Ownership" must have association class`

The model was boldified before both ends had the multiplicity `0..*` (see the warning in
[Step 5](#step-5-create-the-model)). Do not change **Embed** and do not add the class yourself:

1. Choose **Tools → UnBoldify model**. If the menu says **Boldify model**, skip this step.
2. Select each end of the association and set its **Multiplicity** to `0..*`, also if you did so before: UnBoldify
   can empty it.
3. Choose **Tools → Consistency Check**. The errors are gone, and the model has a class with the name of the
   association.

### Database client libraries

FireDAC loads each database's client library at run time. Put the library next to the executable or on the `PATH`,
or name it in the connection's `VendorLib` parameter. The library must match the program: 64-bit for a Win64
program.

| Database | Library | Where to get it |
|----------|---------|-----------------|
| SQLite | none on Windows: FireDAC links SQLite in | — |
| SQL Server | no DLL to copy: an ODBC driver installed in Windows, on each computer that runs the program | [Microsoft ODBC Driver for SQL Server](https://learn.microsoft.com/en-us/sql/connect/odbc/download-odbc-driver-for-sql-server), version 17 or 18. Version 18 encrypts the connection by default; for a test server without a trusted certificate, set `ODBCAdvanced` to `TrustServerCertificate=yes` |
| PostgreSQL | `libpq.dll` and the DLLs next to it | the `bin` folder of a PostgreSQL installation |
| Firebird | `fbclient.dll` | the Firebird installation folder |
| MariaDB | `libmariadb.dll` | [MariaDB Connector/C](https://mariadb.com/downloads/connectors/) (MariaDB Server does not include it) |
| MySQL | `libmysql.dll` | the MySQL installation |
| Oracle | `oci.dll` | [Oracle Instant Client](https://www.oracle.com/database/technologies/instant-client/downloads.html); the database is named in Easy Connect form, `//host:port/service_name` |

## Next steps

- [OCL](../concepts/ocl.md): the query language
- [Persistence](../concepts/persistence.md): how objects map to tables
- [Examples](../examples/index.md): one example program per feature
