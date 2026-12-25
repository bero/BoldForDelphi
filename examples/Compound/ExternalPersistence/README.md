# External Persistence - VCL

This is a VCL example: a Delphi program with VCL forms, for Windows. For
FireMonkey (FMX) or Lazarus (LCL), see the Invoicing example's
[FMX](../../Compound/Invoicing/FMX/README.md) and
[LCL](../../Compound/Invoicing/LCL/README.md) clients.

A Bold model whose objects are read out of a database Bold did not create and
does not own. The external source here is a small SQLite file with six plain
tables, read through `TFDTable` components, and the mapping between them and
the model is written by hand as event handlers. (The example used to read the
Borland DBDEMOS Paradox tables through the BDE; the tables here have the same
names and columns.)

The feature exists for the case where a legacy schema cannot be changed but you
want Bold objects, OCL, derived attributes and data-aware controls on top of it.
Crucially, it is *partial*: one object can have some members in the legacy source
and others in a Bold database, and neither side knows about the other.

Its twin, `ExternalPersistence2`, does the same job declaratively. See **How this
differs from ExternalPersistence2** at the end.

## What does not work today

The program builds, but the system does not open. What stops it is in Bold's
external persistence and in the generated code of the example, not in the
database: the example ran on the BDE until 2026, so nobody saw it.

- **Open system** raises "Generated CRC differs from Model CRC ... Please
  regenerate code": `BusinessClasses.pas` no longer matches the model on the
  data module. Regenerating would not help as it is: the code generator's
  template calls `SetFromId` with one argument, which does not compile.
- Past that, reading an order raises a SQL syntax error near "Order": Bold
  builds a condition for its own table `Orders` with the class name `Order`.
- Past that, the objects of the legacy database arrive a few per start: one
  customer of four at the first start, more at the second.

The legacy database and the port itself were seen to work as far as they can
be reached (Delphi 13, 2026-12-25): both SQLite files are made at the first
start, and with the first points switched off at run time by a test program
the rows of `LegacyData.db` are read. Issue #172 tracks the rest, #173 the code generator.

The rest of this page describes how the example is meant to work.

## The projects

One project, in this folder.

| File | What it holds |
| --- | --- |
| `BE_ExternalPersistence.dpr` / `.dproj` | creates the form, then the data module |
| `dMain.pas` | the whole demo. The external handle, the six tables of the legacy database, the Bold database, and about 400 lines of mapping code |
| `fMainForm.pas` | customers, their contacts, their orders and the items on an order. Three buttons wired to Bold actions |
| `BusinessClasses*.pas` / `.inc` | generated classes |
| `BusinessClasses_PersistenceInterfaces.pas` | generated `IPersistentXxx` interfaces, one per class. This is the file that makes the mapping code readable |
| `EmployeeModel.mdl` | the Rational Rose model the Bold model was imported from |
| `ExternalColorer.ebs` | a Rose Basic script, see the notes |

## Running it

Open `BE_ExternalPersistence.dproj` (Win32 and Win64) and run it. Its unit
search path points at Bold's source folders in this repository, so it builds
as cloned. No database server is needed; both databases are SQLite files next
to the program, reached through FireDAC.

1. `LegacyData.db` is the database Bold does not own. `UseLegacyDatabase` in
   `examples\Shared\DemoLegacyData.pas` creates it at the first start with the
   tables `Customer`, `Orders`, `Employee`, `Items`, `Parts` and `Vendors` and
   a few rows each. `FDLegacy` is its connection, and the six `TFDTable`
   components on the data module read it.
2. `BE_ExternalPersistence.db` is Bold's own database. The data module creates
   it with Bold's tables at the first start, through `UseDemoDatabase` in
   `examples\Shared\DemoSQLite.pas`. **Create DB** asks and then empties it;
   the legacy database is not touched.
3. Press **Open system**. `OnActivate` opens `FDLegacy` and all six tables, and
   the grid fills with customers read out of the legacy database.
4. Closing the window runs **Update DB**, so edits are written back.

## The main idea

### The chain

```
BoldSystemHandle1
  -> BoldExternalDataPersistenceHandle (TBoldExternalPersistenceHandleEventDriven)
       -> BoldPersistenceHandleDB1 -> BoldDatabaseAdapterFireDAC1 -> FDConnection1 (BE_ExternalPersistence.db)
```

The external handle is first in line. Whatever it claims it handles goes to the
legacy tables; everything else falls through to `NextPersistenceHandle`, the
ordinary Bold database.

### The model is the contract

Which member goes where is not in the code. It is a tagged value, and the model
editor shows it as a stereotype letter:

| Tag | Stereotype | Meaning |
| --- | --- | --- |
| `Bold.Storage=PartiallyExternal` | on the class | some of this class lives outside |
| `Bold.Storage=External` | `E` | this member comes from the external source |
| `Bold.Storage=ExternalKey` | `EK` | this member *is* the external primary key |
| none | `I` | ordinary Bold member, stored in Bold's own database |

Six classes are `PartiallyExternal`: `Customer`, `Order`, `Employee`, `Item`,
`Part` and `Vendor`. Two are not tagged at all and live wholly in Bold's own database:
`Contact`, and the association class `bribesisBribedBy`, which links an
`Employee` to a `Vendor`. So the demo also shows a Bold-owned association
between two external classes.

`Customer` is the sharpest illustration. `Name` maps to `CUSTOMER.Company`,
`CustomerID` is the external key `CustNo`, and `IsMarried` is stereotype `I`.
One object, two databases, no code aware of the seam.

### The Config collection

`TBoldExternalPersistenceHandleEventDriven.Config` holds one item per class, and
each item implements only the events that class needs:

| Class | Events supplied | Effect |
| --- | --- | --- |
| `Customer` | `GetKeyList`, `Exists`, `ReadObject`, `ReadMember`, `CreateObject`, `UpdateObject`, `DeleteObject` | full read and write, and `Customer.allInstances` works |
| `Order` | `ReadObject`, `ReadMember`, `CreateObject`, `UpdateObject`, `DeleteObject` | read and write, but no key list, so orders are only reachable by navigation |
| `Employee`, `Part`, `Vendor` | `ReadObject`, `ReadMember` | read only |
| `Item` | `ReadObject`, `GetKeyFromObject`, `AssignKeyToObject`, `GetInternalSQLForKeys` | compound key, see below |

`GetKeyList` is what makes `allInstances` possible, and only `Customer` has one.
That is a real design point rather than an omission: a legacy table with a
million rows should not be enumerable from OCL.

### Compound external keys

An `Item` is identified by `OrderNo` *and* `ItemNo`, so its external key cannot
be an integer. `ItemGetKeyFromObject` builds a `TBoldStringId` holding
`'orderno,itemno'` and `ItemAssignKeyToObject` takes it apart again. The third
handler is the one worth reading:

```pascal
result := result + format('(OrderNo = %s AND ItemNo = %s)', [KeyList[0], KeyList[1]]);
```

`OnGetInternalSQLForKeys` turns a list of those string keys into a single SQL
`WHERE` clause so the *internal* handle can find the matching rows for the same
objects in one query instead of one per object.

### Turning foreign keys into Bold links

Two helper routines carry all the navigation, and they are the calls to
remember:

- `ReadMultiLink` collects the primary keys of the rows whose foreign key
  matches, then calls `BoldExternalDataPersistenceHandle.SetMultiLink`.
- `ReadSingleLink` reads one foreign key field, or nil when it is null, then
  calls `SetSingleLink`.

Everything else in `dMain.pas` is `Table.Locate` followed by field-by-field
assignment through the generated `IPersistentXxx` interface.

### Derived members across the seam

Three model members are derived and computed in memory, which means they read
across both stores without either store knowing:

| Member | Derivation |
| --- | --- |
| `Item.totalCost` | `qty*part.listprice*((100-discount)/100)` |
| `Order.totalCost` | `items.totalcost->sum` |
| `Order.parts` (role) | `items.part` |

### Noticing changes made behind Bold's back

`ApplicationEvents1Idle` polls `HasNewObjects` and `HasDeletedObjects` on the
external handle and logs the counts into the memo. Rows that appear or vanish in
the legacy source are surfaced as Bold objects appearing and disappearing.

## How this differs from ExternalPersistence2

Same model, same form, same feature; a different way of specifying the mapping.

| | `ExternalPersistence` | `ExternalPersistence2` |
| --- | --- | --- |
| External source | `LegacyData.db` through six `TFDTable` components | the same file through a second database adapter |
| Handle | `TBoldExternalPersistenceHandleEventDriven` | `TBoldExternalPersistenceHandleSQL` |
| Mapping lives in | Delphi event handlers | model tagged values |
| Lines of code in `dMain.pas` | about 400 | none |

## Notes

- `VendorReadObject` writes `Preferred := 0` when the `Preferred` flag of the table
  is **True** and `1` when it is False. `Preferred` is Boolean in the model and
  integer at the persistence-value level, where 0 is false, so the flag arrives
  inverted.
- `OnBeforeUpdates` and `OnAfterUpdates` are wired up but their
  `StartTransaction` and `Commit` calls are commented out, so external writes are
  not transactional.
- `ExternalColorer.ebs` is a Rational Rose Basic script. It walks the diagram,
  reads each element's `Bold` / `Storage` property, and paints external elements
  grey with a red font. Useful only with Rose installed, and byte-identical to
  the copy in `ExternalPersistence2`.
