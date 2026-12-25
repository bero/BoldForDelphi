# External Persistence 2 - VCL

This is a VCL example: a Delphi program with VCL forms, for Windows. For
FireMonkey (FMX) or Lazarus (LCL), see the Invoicing example's
[FMX](../../Compound/Invoicing/FMX/README.md) and
[LCL](../../Compound/Invoicing/LCL/README.md) clients.

The same demo as `ExternalPersistence`, with the mapping code deleted.

`dMain.pas` here has no mapping code at all. A single
`TBoldExternalPersistenceHandleSQL` reads the legacy database directly, and
everything the previous demo wrote by hand (which table, which column, which
foreign key) is declared as tagged values in the model instead.

Read `ExternalPersistence` first for what partial external persistence is and
why it exists. This file covers what changes when the handle can speak SQL for
itself.

## What does not work today

The program builds, but the system does not open. What stops it is in Bold's
external persistence and in the generated code of the example, not in the
database: the example ran on InterBase with Borland's sample data until 2026,
so nobody saw it.

- **Open system** raises "Generated CRC differs from Model CRC ... Please
  regenerate code": `BusinessClasses.pas` no longer matches the model on the
  data module. Regenerating would not help as it is: the code generator's
  template calls `SetFromId` with one argument, which does not compile.
- Past that, reading the orders of a customer raises a SQL syntax error near
  "Order": the model does not name the legacy tables of `Order`, `Item`,
  `Part` and `Vendor` (`ExternalTableName`), so Bold asks for a table named
  after the class.
- Past that, it raises "Unknown vartype when loading an external ID".
- The objects of the legacy database arrive a few per start, as in
  `ExternalPersistence`.

The legacy database and the port itself were seen to work as far as they can
be reached (Delphi 13, 2026-12-25): both SQLite files are made at the first
start, and with the first points switched off at run time by a test program
the rows of `LegacyData.db` are read. Issue #172 tracks the rest, #173 the code generator.

The rest of this page describes how the example is meant to work.

## The projects

One project, in this folder.

| File | What it holds |
| --- | --- |
| `BE_ExternalPersistence2.dpr` / `.dproj` | creates the form, then the data module |
| `dMain.pas` | the components, and the few lines that point the two connections at their files |
| `fMainForm.pas` | identical in behaviour to the one in `ExternalPersistence` |
| `BusinessClasses*.pas` / `.inc` | generated classes |
| `BusinessClasses_PersistenceInterfaces.pas` | generated, and in this demo nothing calls it |
| `ExternalColorer.ebs` | Rose diagram colouring script, byte-identical to the one next door |

There is no `.mdl` here; the Rose model lives in the `ExternalPersistence`
folder.

## Running it

Open `BE_ExternalPersistence2.dproj` (Win32 and Win64) and run it. Its unit
search path points at Bold's source folders in this repository, so it builds
as cloned. No database server is needed; both databases are SQLite files next
to the program, reached through FireDAC.

1. `LegacyData.db` is the database Bold does not own. `UseLegacyDatabase` in
   `examples\Shared\DemoLegacyData.pas` creates it at the first start with the
   tables `Customer`, `Orders`, `Employee`, `Items`, `Parts` and `Vendors` and
   a few rows each. `FDEmployee` is its connection and `dbaEmployee` its
   adapter. It is the same file, with the same content, as in
   `ExternalPersistence`.
2. `BE_ExternalPersistence2.db` is Bold's own database: `FDBold` and
   `dbaBold`. The data module creates it with Bold's tables at the first
   start, through `UseDemoDatabase` in `examples\Shared\DemoSQLite.pas`.
   **Create DB** asks and then empties it; the legacy database is not touched.
3. Press **Open system**.
4. Closing the window runs **Update DB**.

## The main idea

### Two databases, two adapters, one chain

```
bshMain
  -> bephEmployee (TBoldExternalPersistenceHandleSQL)
       DatabaseAdapter = dbaEmployee -> FDEmployee  (LegacyData.db)
  -> bphBold (TBoldPersistenceHandleDB)
       DatabaseAdapter = dbaBold     -> FDBold      (BE_ExternalPersistence2.db)
```

`bephEmployee.NextPersistenceHandle` is `bphBold`. The external handle has its
own `TBoldDatabaseAdapterFireDAC` pointing at the legacy database, which is the whole
mechanism: it issues its own SQL against a connection Bold did not create the
schema for.

### ClassesToHandle replaces the Config collection

Where the event-driven demo has a `Config` collection with an item and a set of
event handlers per class, this one has a string list:

```
ClassesToHandle.Strings = (
  'Customer'
  'Employee'
  'Item'
  'Order'
  'Part'
  'Vendor')
```

`Contact` and the association class `bribesisBribedBy` are absent, so they fall
through to `bphBold`, exactly as in the other demo.

### The model carries the full column mapping

Both demos tag members `Bold.Storage=External`, `ExternalKey` or nothing, and
both tag the six classes `Bold.Storage=PartiallyExternal`. The difference is in
what else the model has to say.

| | `ExternalPersistence` | `ExternalPersistence2` |
| --- | --- | --- |
| `Bold.TableName` | `Order`, `Part`, `Item` | those three and `Vendor` |
| `Bold.ColumnName` tags in all | four | thirteen |
| on attributes | `Company` and `CustNo`, both on `Customer` | those two and `EmpNo` on `Employee.EmployeeNo` |
| on association roles | `OrderNo_` and `PartNo`, on one end each of two associations | **both ends of all five** external associations |

That last row is the substance. In `ExternalPersistence2` every role of every
external association names its foreign key column:

| Association | One end | Other end |
| --- | --- | --- |
| `Customerorders` | `@CustNo` | `@CustNo` |
| `Vendorparts` | `VendorNo` | `@VendorNo` |
| `Orderitems` | `@OrderNo` | `@OrderNo` |
| `Partitems` | `PartNo` | `@PartNo` |
| `responsibleorders` | `EmpNo` | `@EmpNo` |

The `@` prefix is not part of the column name. `RemovePreAt` in
`BoldExternalPersistenceControllerSQL.pas` strips a leading `@` or `_` before
use, so `@CustNo` and `CustNo` name the same physical column; the prefix only
keeps the two ends distinguishable in the model.
`TAbstractRoleFetchObject.PrepareSQL` then builds the join itself:

```
SELECT <external key columns of the other end>
FROM   <other end's table>
WHERE  (<other end's column> = :<this end's column>)
```

which is the generated equivalent of `ReadMultiLink` and `ReadSingleLink` in the
event-driven demo. The controller asserts `sRoleHasNoColumnNames` when a role is
left untagged, which is the error you get if you copy this pattern and forget one
of the two ends.

### The table name matters now

`Vendor` gained `Bold.TableName=Vendors` here and did not need it next door. The
SQL controller derives the table name from the model (`_GetTableName`, defaulting
to the class name), where the event-driven demo simply names a `TFDTable`
component in code. The same reason explains why this model's mapping is complete
and the other one's is not.

### What stayed the same

The form, the list handles, the derived members (`Item.totalCost`,
`Order.totalCost`, the derived role `Order.parts`) and the idle handler that
reports `HasNewObjects` and `HasDeletedObjects` are unchanged. Only the
persistence declaration differs, which is the point the pair of demos is making.
