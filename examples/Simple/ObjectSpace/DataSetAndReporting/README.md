# Bold Data Set and Reporting - VCL

This is a VCL example: a Delphi program with VCL forms, for Windows. For
FireMonkey (FMX) or Lazarus (LCL), see the Invoicing example's
[FMX](../../../Compound/Invoicing/FMX/README.md) and
[LCL](../../../Compound/Invoicing/LCL/README.md) clients.

`TBoldDataSet` presents a Bold list as an ordinary `TDataSet`. Anything that
consumes a dataset, a report writer above all, can then consume Bold objects
without knowing that Bold exists.

This demo pairs a small master-detail form over `Person` and `Building` with a
second form that shows the buildings and their residents through two of those
datasets, in two plain `TDBGrid` controls. The example used to feed a
QuickReport with them; QuickReport no longer comes with Delphi, and a report
writer of today binds to the datasets in the same way.

## Running it

Open `BE_DataSetAndReporting.dproj` (Win32 and Win64) and run it. Its unit
search path points at Bold's source folders in this repository, so it builds
as cloned.

The database is a SQLite file, `BE_DataSetAndReporting.db`, next to the
program, reached through FireDAC: `FDConnection1` and
`BoldDatabaseAdapterFireDAC1` on the data module. No database server is
needed. The data module creates the file and Bold's tables at the first start,
through `UseDemoDatabase` in `examples\Shared\DemoSQLite.pas`.

Startup runs `TfrmStart` modally before anything else. It has three buttons:
**Create schema** (`actCreateDB`, asks and then empties the database), **Open
system** (`BoldActivateSystemAction1`, `ModalResult` 1) and **Cancel**. The
main form is created only if the dialog returns `idOK`, so pressing Cancel
exits.

Add a few persons and buildings on the main form, then press **Show data
sets**.

## The one idea: OCL columns in a dataset

`TBoldDataSet` has a `FieldDescriptions` collection. Each item pairs an OCL
expression with a field name, and that is the whole mapping:

| Dataset | `BoldProperties.Expression` | `FieldName` |
| --- | --- | --- |
| `bdsBuilding` | `zipCode` | `Zip Code` |
| `bdsBuilding` | `address` | `Address` |
| `bdsResident` | `firstName` | `First Name` |
| `bdsResident` | `lastName` | `Last Name` |

Field names can contain spaces because they are dataset field names, not model
identifiers. A `TDBGrid` column, or a field of a report, binds to them by name,
exactly as it would to a table.

Each dataset takes its rows from a handle, not from a query:

```
blhBuildings : TBoldListHandle  root = dmMain.bshMain  Expression = 'Building.allInstances'
blhResidents : TBoldListHandle  root = blhBuildings    Expression = 'residents'
```

That is where the master-detail on the form comes from. `grdBuildings` shows
`bdsBuilding` and `grdResidents` shows `bdsResident`; because `blhResidents`
is rooted on `blhBuildings`, the detail follows the master cursor by itself.
No master-detail link between the datasets is configured.

Both datasets have `AutoOpen = False`, so `btnGenerateReportClick` opens them
before it shows the form:

```pascal
with TfrmReport.Create(Self) do
begin
  bdsBuilding.Active := True;
  bdsResident.Active := True;
  Show;
end;
```

## The main form

The same kind of handle chain drives the screen: `blhPersons`, `blhBuildings`,
`blhPersonHome` (a `TBoldExpressionHandle` over `home`) and `blhResidents`. The
list box renders residents with `firstName + ' ' + lastName`.

**Debug, SystemDebugger** opens `TBoldSystemDebuggerFrm` on the live system,
which is worth knowing about on its own: it shows every object, every member
and its dirty state.

## Files

| File | What it holds |
| --- | --- |
| `BE_DataSetAndReporting.dpr` / `.dproj` | data module, then the start dialog, then the main form |
| `fStart.pas` / `.dfm` | create schema / open system / cancel |
| `dMain.pas` / `.dfm` | system handle, model, persistence, the Bold actions |
| `fMain.pas` / `.dfm` | master-detail screen and the system debugger menu |
| `FfrmReport.pas` / `.dfm` | the two `TBoldDataSet`s and the two grids on them |
| `DataSetExampleClasses*.pas/.inc` | generated `Person` and `Building` |
