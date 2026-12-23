unit BoldAppDataModUnit;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  BoldHandles, BoldSubscription, BoldSystemHandle, BoldHandle,
  BoldPersistenceHandle, BoldPersistenceHandleDB,
  BoldModel, BoldTypeNameHandle, Budgetclasses, BoldElements,
  BoldSortedHandle, BoldRootedHandles, BoldAbstractListHandle,
  BoldCursorHandle, BoldListHandle, BoldAbstractModel, DB,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client, FireDAC.DApt,
  FireDAC.Phys.SQLite,
  BoldAbstractDatabaseAdapter, BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB;

type
  EBudgetDatabase = class(Exception);

  TdmMain = class(TDataModule)
    BoldSystemHandle1: TBoldSystemHandle;
    BoldModel1: TBoldModel;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    BoldTypeNameHandle1: TBoldTypeNameHandle;
    blhAllBudget: TBoldListHandle;
    blhAllColumn: TBoldListHandle;
    bcColumn: TBoldComparer;
    blhAllRow: TBoldListHandle;
    bcRow: TBoldComparer;
    blhBudgetCells: TBoldListHandle;
    bcCells: TBoldComparer;
    blhAllCell: TBoldListHandle;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    function bcColumnCompare(Item1, Item2: TBoldElement): Integer;
    function bcRowCompare(Item1, Item2: TBoldElement): Integer;
    function bcCellsCompare(Item1, Item2: TBoldElement): Integer;
    procedure DataModuleCreate(Sender: TObject);
    procedure FDConnection1BeforeConnect(Sender: TObject);
  private
    FCreatingDatabase: Boolean;
  public
    function DatabaseFileName: string;
    function DatabaseExists: Boolean;
    procedure CreateDatabase;
    procedure EnsureDatabase;
    function getBudgetByName(const BudgetName: string): TBudget;
    function GetElementById(const Id: string): TBoldElement;
    function GetIdForElement(Element: TBoldElement): string;
  end;

var
  dmMain: TdmMain;

implementation
uses
  BoldSystem,
  BoldID,
  BoldDefaultID,
  BoldSQLDatabaseConfig,
  BoldUtils;
{$R *.DFM}

const
  cDatabaseFile = 'XMLDispatcher.db';

resourcestring
  sNoDatabase = 'There is no database yet (%s). Call EnsureDatabase before you open the system.';
  sCloseSystemFirst = 'Close the system before you create the database.';
  sCannotDelete = 'The database file %s cannot be deleted. Is another program using it?';

procedure TdmMain.DataModuleCreate(Sender: TObject);
begin
  // The engine is set here and not in the form file: an engine read from a form file does
  // not initialise the adapter's SQL settings. Of Bold's engines, InterBase dialect 3 has
  // the SQL closest to SQLite's.
  BoldDatabaseAdapterFireDAC1.DatabaseEngine := dbeInterbaseSQLDialect3;
  FDConnection1.Params.Database := DatabaseFileName;
end;

// The SQLite file sits next to the program, whatever the current folder is.
function TdmMain.DatabaseFileName: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + cDatabaseFile;
end;

function TdmMain.DatabaseExists: Boolean;
begin
  Result := FileExists(DatabaseFileName);
end;

// Creates an empty database, in place of one that exists: the caller asks the user first.
procedure TdmMain.CreateDatabase;
begin
  if BoldSystemHandle1.Active then
    raise EBudgetDatabase.Create(sCloseSystemFirst);
  FDConnection1.Close;
  if DatabaseExists and not SysUtils.DeleteFile(DatabaseFileName) then
    raise EBudgetDatabase.CreateFmt(sCannotDelete, [DatabaseFileName]);
  FCreatingDatabase := True;
  try
    // FireDAC creates the SQLite file when it connects; Bold then writes its tables into it.
    FDConnection1.Open;
    BoldPersistenceHandleDB1.CreateDataBaseSchema(True);
  finally
    FCreatingDatabase := False;
    FDConnection1.Close;
  end;
end;

// Called before the system is opened: the first time there is no database, so it is created.
// A database that exists is left as it is.
procedure TdmMain.EnsureDatabase;
begin
  if not DatabaseExists then
    CreateDatabase;
end;

// Connecting to a file that is not there would create an empty one, and opening the system
// would then fail on a missing table. EnsureDatabase prevents that; this is for code that
// opens the system without it.
procedure TdmMain.FDConnection1BeforeConnect(Sender: TObject);
begin
  if not FCreatingDatabase and not DatabaseExists then
    raise EBudgetDatabase.CreateFmt(sNoDatabase, [DatabaseFileName]);
end;

function TdmMain.getBudgetByName(const BudgetName: string): TBudget;
var
  i: integer;
begin
  Result := nil;
  blhAllBudget.First;
  for i:= 0 to blhAllbudget.Count - 1 do
    if ((blhAllBudget.List[i] as TBudget).aName = BudgetName) then
    begin
      Result := (blhAllBudget.List[i] as TBudget);
      Break;
    end
end;

function TdmMain.bcColumnCompare(Item1, Item2: TBoldElement): Integer;
var
  aCol1, aCol2: TCol;
begin
  Result := 0;
  if Assigned(item1) and Assigned(item2) then
  begin
    aCol1 := Item1 as TCol;
    aCol2 := Item2 as TCol;
    if (ACol1.aNumber = aCol2.aNumber) then
      Result := 0
    else if (ACol1.aNumber > aCol2.aNumber) then
      Result := 1
    else
      Result := -1;
  end;
end;

function TdmMain.bcRowCompare(Item1, Item2: TBoldElement): Integer;
var
  aRow1, aRow2: TRow;
begin
  Result := 0;
  if Assigned(item1) and Assigned(item2) then
  begin
    aRow1 := Item1 as TRow;
    aRow2 := Item2 as TRow;
    if (ARow1.aNumber = aRow2.aNumber) then
      Result := 0
    else if (ARow1.aNumber > aRow2.aNumber) then
      Result := 1
    else
      Result := -1;
  end;
end;

function TdmMain.bcCellsCompare(Item1, Item2: TBoldElement): Integer;
var
  acell1, acell2: TACell;
begin
  Result := 0;
  if Assigned(item1) and Assigned(item2) then
  begin
    aCell1 := Item1 as TACell;
    aCell2 := Item2 as TACell;
    if (aCell1.Row.aNumber < aCell2.Row.aNumber) then
      Result := -1
    else if (aCell1.Row.aNumber > aCell2.Row.aNumber) then
      Result := 1
    else if (aCell1.Col.aNumber < aCell2.Col.aNumber) then
      Result := -1
    else if (aCell1.Col.aNumber > aCell2.Col.aNumber) then
      Result := 1;
  end;
end;

function TdmMain.GetElementById(const Id: string): TBoldElement;
var
  ObjectId: string;
  AttrIndex: integer;
  p: integer;
  defaultId: TBoldDefaultID;
  obj: TBoldObject;
begin
  p:= Pos(':', Id);
  if (p = 0) then
  begin
    Result := nil;
    exit;
  end;
  ObjectId := Copy(id, 1, p-1);
  AttrIndex := StrToInt(Copy(id, p+1, length(id) - p));
  defaultID := TBoldDefaultId.CreateWithClassID(0, false);
  defaultID := TBoldDefaultId.CreateWithClassID(0, false);
  try
    defaultID.AsInteger := StrToInt(ObjectId);
    obj := BoldSystemHandle1.System.EnsuredLocatorByID[defaultId].EnsuredBoldObject;
    Result := obj.BoldMembers[AttrIndex];
  finally
    FreeAndNIl(defaultID);
  end;
end;

function TdmMain.GetIdForElement(Element: TBoldElement): string;
var
  attr: TBoldAttribute;
  obj: TBoldObject;
begin
  if (Element is TBoldAttribute) then
  begin
    attr := Element as TBoldAttribute;
    Result := Format('%s:%d', [attr.OwningObject.BoldObjectLocator.BoldObjectID.AsString, attr.BoldAttributeRTInfo.Index]);
  end
  else if (Element is TBoldObject) then
  begin
    obj := Element as TBoldObject;
    Result := Format('%s', [obj.BoldObjectLocator.BoldObjectID.AsString]);
  end
end;

end.
