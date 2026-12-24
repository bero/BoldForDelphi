# Default Bold Project - VCL

Not a demo of a feature, but the skeleton a new Bold application used to start
from: the model, the handles and the persistence components wired together, an
empty model waiting to be replaced, and a main form that contains its own
instructions. It is a VCL application for Delphi on Windows.

It is worth reading for one reason. Every other example in this repository
arrives with its model, its handles and its database already set up, so it never
shows you what the minimum is. This does.

## Running it

Open `BoldProject.dproj` (Win32 and Win64) and run it. Its unit search path
points at Bold's source folders in this repository, so it builds as cloned.

The database is a SQLite file, `BoldProject.db`, next to the program, reached
through FireDAC: `FDConnection1` and `BoldDatabaseAdapterFireDAC1` on `dmMain`.
No database server is needed. `dmMain` creates the file and Bold's tables at
the first start, through `UseDemoDatabase` in `examples\Shared\DemoSQLite.pas`.
**Create DB** asks and then empties the database; after a change of the model
it is what gives the database the tables of the new model.

Running it as it stands gets you a working application with nothing in it: the
model is called `EmptyModel` and contains a single class, `RootClass`, with no
attributes. `stiMain` has `UseGeneratedCode = False`, because the template has no
generated unit for that class yet; take the line out once you have generated
code for your own model. The instructions in `fMain` tell you the next steps - import a model
through `BoldUMLRoseLink1` or another model link, open the model editor by
double-clicking `bmoMain`, generate code, then press **Create DB**.

## The startup sequence

`BoldProject.dpr` does something no other example here does. It creates the data
module, then shows a dialog **before** the main form:

```pascal
Application.CreateForm(TdmMain, dmMain);
with TfrmStart.Create(application) do
try
  if ShowModal = idOK then
  begin
    Application.CreateForm(TfrmMain, frmMain);
    Application.Run;
  end;
finally
  Free;
end;
```

`TfrmStart` is three buttons and no code at all. Two of them borrow actions from
the data module, and the modal results do the rest:

| Button | Action | ModalResult |
| --- | --- | --- |
| `btnCreateSchema` | `dmMain.actCreateDB` | none |
| `btnOpenSystem` | `dmMain.BoldActivateSystemAction1` | 1 (`mrOk`) |
| `btnCancel` | | 2 (`mrCancel`) |

So the main form is only ever created after the system has been opened, and
cancelling ends the program without one. That sidesteps the usual awkwardness of
a main form whose controls have no live system behind them.

## The data module

`dMain` holds the chain every Bold application needs, and nothing else:

| Component | Class | Points at |
| --- | --- | --- |
| `bmoMain` | `TBoldModel` | the model, stored inline in the DFM |
| `stiMain` | `TBoldSystemTypeInfoHandle` | `bmoMain` |
| `bshMain` | `TBoldSystemHandle` | `stiMain` + `BoldPersistenceHandleDB1`, `IsDefault = True` |
| `BoldPersistenceHandleDB1` | `TBoldPersistenceHandleDB` | `BoldDatabaseAdapterFireDAC1` |
| `BoldDatabaseAdapterFireDAC1` | `TBoldDatabaseAdapterFireDAC` | `FDConnection1` |
| `FDConnection1` | `TFDConnection` | the SQLite file, set by `UseDemoDatabase` |
| `BoldUMLRoseLink1` | `TBoldUMLRoseLink` | `bmoMain`, for importing a model |

`ActionList1` carries two standard Bold actions, `BoldActivateSystemAction1`
(`SaveOnClose = saAsk`) and `BoldUpdateDBAction1`, and `actCreateDB`, a plain
action that calls `RecreateDemoDatabase`.

## The main form

`fMain` is a memo holding the instructions, plus a menu: **File, Update DB** is
`BoldUpdateDBAction1`; **Debug, SystemDebugger** opens

```pascal
TBoldSystemDebuggerFrm.CreateWithSystem(self, dmMain.bshMain.System).show;
```

which is the point of the template - before you have built any UI, the system
debugger already lets you browse classes, list instances and create objects.
`FormCloseQuery` offers to discard when `BoldDirty`.

## A stale leftover

`dMain.dti`, the data-module diagram, is annotated with explanations of each
component and is the nicest part of the template to look at - but it still names
`bphBDEMain`, a BDE persistence handle that no longer exists, and
`BoldIBAliasAction1` under its old name.
