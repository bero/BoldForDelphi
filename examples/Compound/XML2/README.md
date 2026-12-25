# OrgChart over XML - VCL

This is a VCL example: its program with a window (`OrgChart`) is a Delphi
program with VCL forms, for Windows; `OrgChartISAPI` is a library (a DLL). For
FireMonkey (FMX) or Lazarus (LCL), see the Invoicing example's
[FMX](../../Compound/Invoicing/FMX/README.md) and
[LCL](../../Compound/Invoicing/LCL/README.md) clients.

The same shape as the sibling `XML` demo, but generic in two places where that
one is hand-written. The XML is produced by a reusable exporter that will walk
any object list, and the query is not fixed: the browser composes an OCL
expression in JavaScript and posts it, and the server evaluates whatever
arrives.

That makes it the better demo of the idea and a worse example of how to expose a
Bold system to the internet. Both halves are worth understanding.

## The projects

| Project | Kind | State |
| --- | --- | --- |
| `OrgChart.dproj` | VCL application | builds and runs as cloned: FireDAC on SQLite. Owns the model and the database, has the admin UI, and shows the XML export as a web page from two buttons |
| `OrgChartISAPI.dpr` | ISAPI library | **not ported.** HTTP in, XML request out over COM, HTML back. It needs a web server that hosts ISAPI, and Bold's COM layer, which is on its way out (issue #149) |

`OrgChart` used to be a COM server as well: `dmServer.pas` holds a
`TBoldXMLDispatcher` with three actions, and `ServerCode.pas` registers the
COM class the ISAPI library connects to. Those two units, `Webmodule.pas`,
`OrgChart.htm` and `LastPage.htm` belong to the web half. They are kept in the
folder as they were and are in no project that builds; the sections **The
three dispatcher actions** and **The OCL comes from the browser** describe
them.

## Running it

Open `OrgChart.dproj` (Win32 and Win64) and run it. Its unit search path
points at Bold's source folders in this repository, so it builds as cloned.

1. The database is a SQLite file, `OrgChart.db`, next to the program, reached
   through FireDAC: `FDConnection1` and `BoldDatabaseAdapterFireDAC1` on the
   data module. No database server is needed. The data module creates the file
   and Bold's tables at the first start, through `UseDemoDatabase` in
   `examples\Shared\DemoSQLite.pas`. **Create DB** asks and then empties the
   database.
2. Press **Open system**, then **Generate Data** (`dmMain.GenerateData`) to
   seed a company, an office, departments and people.
3. Press **Companies as HTML** or **Persons as HTML**. `OrgChartHTML.pas`
   exports the list with `TBoldXMLExporter`, transforms it with
   `XSL\Company.xslt` or `XSL\Person.xslt` (MSXML), writes the page to the
   temporary folder and opens it in the browser. The links and forms on the
   page were made for the web half and lead nowhere here.

## What does not work today

A company without a logo cannot be saved: **Update DB** raises "NOT NULL
constraint failed: Company.Logo". `Logo` does not allow null in the model, and
Bold's database adapters send the empty blob of a new company as NULL (seen
with Delphi 13 on 2026-12-25; the cause is in Bold, not in this example, and
not in SQLite; issue #174). **Generate Data** therefore draws a logo for its company. For a
company added by hand, load a logo with **Load from file** before saving.

## The model

| Class | Members |
| --- | --- |
| `Company` | `CompanyName: String`, `Logo: Blob` |
| `Office` | `Name`, `phone`, `fax`, `Email`, `EstablishedDate: Date` |
| `Department` | `Name: String` |
| `Address` | `street`, `city`, `country`, `postcode`, `zip`, `state` |
| `Description` | `Content: String` |
| `Person` | `FirstName`, `LastName`, and a derived `FullName` |
| `Employment` | link class: `Title`, `PhoneExt`, `Email` |
| `OfficesOrganization` | link class, no attributes |

| Association | Shape |
| --- | --- |
| `Person.employer` / `Company.employees` | many to many through `Employment` |
| `Employment.department` | 0..1 to `Department` |
| `Company.offices` / `Office.organization` | through `OfficesOrganization` |
| `Office.departments` | 1 to many |
| `Office.address`, `Office.description` | 0..1 each |

`Person.FullName` is derived in code, in `OrgChartClasses.inc`:

```pascal
Result := FirstName + ' ' + LastName;
M_FullName.AsString := Result;
```

Note that it places no subscription, so it will not be recalculated when the
names change. In the model that would have been one line of
`Bold.DerivationOCL`.

## The three dispatcher actions

This section is about the web half, which is not ported.

`dmServer.dfm` registers the COM object `Dispatcher` under server class
`OrgChart` with three actions:

| Action | Input | What it does |
| --- | --- | --- |
| `EvaluateOCL` (default) | an OCL string | evaluates it, exports the result, transforms by `XSL\<Class>.xslt` |
| `Fetch` | a Bold id | exports that one object, transforms by `XSL\Edit<Class>.xslt` |
| `Update` | id and value pairs | writes through the manipulator, saves, returns `LastPage.htm` |

`EvaluateOCL` is short enough to quote almost whole:

```pascal
dmMain.OrgChartSystem.System.EvaluateExpression(oclExpr, Elem, False);
ObjList := Elem.Value as TBoldObjectList;
if (ObjList is TPersonList) then
  XMLExporter.ExportObjects(ObjList, RootElement,
    ['Company', 'Office', 'Address', 'Employment', 'Department', 'Description'])
else if (Objlist is TCompanyList) then
  XMLExporter.ExportObjects(ObjList, RootElement,
    ['Person', 'Office', 'Address', 'Employment', 'Department', 'Description']);
```

The string array is the list of classes whose *referenced* objects should also
be exported, so a person comes out with the companies it is employed by attached
rather than as a dangling reference.

The stylesheet is then chosen from the result itself:

```pascal
response := XSLTransform(XMLDoc,
  Format('%s\XSL\%s.xslt', [p, ObjList.BoldObjects[0].BoldClassTypeInfo.ExpressionName]));
```

`XSLTransform` falls back to returning the raw XML when the stylesheet file does
not exist, which is a convenient way to see what the exporter produced.

`Fetch` does the same for a single object and picks `Edit<Class>.xslt`, so the
five shipped stylesheets divide into two display pages (`Person.xslt`,
`Company.xslt`) and three edit pages (`EditPerson.xslt`, `EditCompany.xslt`,
`EditDepartment.xslt`).

## The exporter

`XMLExporter\` holds three units that are **not** part of `Source\`:
`BoldXMLExporter`, `BoldXMLExportAdapters` and `BoldXMLExportInterfaces`. They
are compiled into this project directly, from a CVS path dated 2003. They use
Bold's import of the MSXML type library, `Bold_MSXML_TLB` in
`Source\Common\MSXML`.

`TBoldXMLExporter` walks an object or a list and emits an element per object and
per attribute, decorated with namespaced attributes such as `XML.boldID` and
`XML.idref`. It has three switches:

| Property | Effect |
| --- | --- |
| `BoldManipulator` | supplies the ids |
| `ExportLinks` | set True here, so link classes such as `Employment` come out as elements |
| `ExportDerivedAttributes` | left False |

The `idref` mechanism is what the stylesheets navigate. `Person.xslt` resolves a
person's employer by matching one against the other inside the same document:

```xml
<xsl:for-each select="../../../Company[@XML.boldID=..//@XML.idref]">
```

## The OCL comes from the browser

This section is about the web half, which is not ported.

`OrgChart.htm` has no server-side logic at all. Its JavaScript assembles an OCL
expression from what you typed and puts it in a hidden field:

```javascript
var c1=new String("firstName.sqlLIkeCaseInsensitive('%%s%')");
var c2=new String("lastName.sqlLIkeCaseInsensitive('%%s%')");
var cond = c1.replace(re, FirstName)+ " and " + c2.replace(re, LastName);
OCLExpr= AllInstances.replace(re, "Person") + Select.replace(re, cond);
```

which produces, for a search on Mary Ananian:

```
Person.allInstances->select(firstName.sqlLIkeCaseInsensitive('%Mary%') and lastName.sqlLIkeCaseInsensitive('%Ananian%'))
```

The admin form holds the same expression in `blhSearchPerson`, and a company
search on `companyName` in `blhFiltered`. That is a useful place to try an
expression before going through the web.

`sqlLikeCaseInsensitive` is the operation you want here: it is one of the
expressions Bold can translate into SQL, so the filtering happens in the
database rather than after fetching every person.

Be clear about what this costs. The server evaluates whatever expression the
request contains, against the whole object space. There is no whitelist and no
parsing of the client's intent. Treat it as a demonstration of
`EvaluateExpression` over a transport, not as a pattern to copy into a public
service.

## The admin form

`MainForm` is an ordinary Bold VCL form over the same system: grids of companies
and people, the offices of the current company, its departments and employees, a
`TBoldImage` on `logo` with a Load-from-file button, an address group box bound
through a `TBoldExpressionHandle` on `address`, and a **New Address** button
(`AddAddressAction`) that creates a `TAddress` when the current office has none.

Two of the columns are worth copying:

```
employment->first.title
employment.department->first.name
```

Both reach through a link class and take the first element, which is how you
render a many-to-many attribute in a single cell.

## Files

| File | What it holds |
| --- | --- |
| `OrgChart.dpr` / `.dproj` | the application: `dmMain`, `frmMain` |
| `OrgChartHTML.pas` | a list of objects as a web page: exporter, style sheet, browser |
| `MainDataModule.pas` / `.dfm` | the model, the system handle, the FireDAC connection, the manipulator, `GenerateData` |
| `dmServer.pas` / `.dfm` | not ported, in no project: the dispatcher, its three action handlers, the COM server handle, `XSLTransform` |
| `MainForm.pas` / `.dfm` | the administration UI |
| `ServerCode.pas` | not ported, in no project: registers the COM server factory |
| `OrgChartISAPI.dpr`, `Webmodule.pas` / `.dfm` | the ISAPI extension |
| `OrgChart.htm` | the search page, and the JavaScript that writes the OCL |
| `LastPage.htm` | the confirmation page, served through a `TPageProducer` |
| `XSL\*.xslt` | two display and three edit stylesheets |
| `XMLExporter\*.pas` | the local exporter, not part of `Source\` |
| `Model\OrgChart.mdl` | the original Rose model; the authoritative copy is in `MainDataModule.dfm` |
