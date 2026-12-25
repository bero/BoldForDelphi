unit DemoLegacyData;

{ A database that Bold does not own, for the examples about external
  persistence.

  Those examples read customers, orders and parts from a database that was
  there before the application, with its own tables and its own keys. They
  used to take Borland's sample data for it (the Paradox tables customer.db,
  orders.db and so on, or MASTSQL.GDB for InterBase), which no machine has
  any more. This unit makes a small database of the same shape: a SQLite file
  next to the program, with the six tables and a few rows, created at the
  first start.

  Nothing here knows Bold's model. The tables are plain SQL, as a legacy
  database would be:

    Customer (CustNo, Company)
    Employee (EmpNo, LastName, FirstName)
    Vendors  (VendorNo, VendorName, Address1, Address2, Preferred)
    Parts    (PartNo, VendorNo, Description, Cost, ListPrice)
    Orders   (OrderNo, CustNo, EmpNo, SaleDate, ShipDate, AmountPaid)
    Items    (OrderNo, ItemNo, PartNo, Qty, Discount)

  The key columns are declared INT, not INTEGER: an INTEGER PRIMARY KEY is
  SQLite's row id, which FireDAC reports as an auto-increment field. }

interface

uses
  FireDAC.Comp.Client;

const
  cLegacyDatabaseFile = 'LegacyData.db';

{ Call once, before the system is opened. Points the connection at the file
  (without a path: next to the program), opens it, and creates the tables and
  their rows when the file is new. The connection stays open. }
procedure UseLegacyDatabase(AConnection: TFDConnection; const AFileName: string = cLegacyDatabaseFile);

implementation

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  FireDAC.Stan.Intf,
  FireDAC.Stan.Option,
  FireDAC.Stan.Error,
  FireDAC.Stan.Def,
  FireDAC.Stan.Pool,
  FireDAC.Stan.Async,
  FireDAC.UI.Intf,
  FireDAC.Phys.Intf,
  FireDAC.Phys,
  FireDAC.Phys.SQLite,
  FireDAC.Phys.SQLiteDef,
  FireDAC.DApt;

const
  cTables: array[0..5] of string = (
    'CREATE TABLE Customer (CustNo INT NOT NULL PRIMARY KEY, Company VARCHAR(40))',
    'CREATE TABLE Employee (EmpNo INT NOT NULL PRIMARY KEY, LastName VARCHAR(20), FirstName VARCHAR(15))',
    'CREATE TABLE Vendors (VendorNo INT NOT NULL PRIMARY KEY, VendorName VARCHAR(30), ' +
      'Address1 VARCHAR(30), Address2 VARCHAR(30), Preferred BOOLEAN)',
    'CREATE TABLE Parts (PartNo INT NOT NULL PRIMARY KEY, VendorNo INT, Description VARCHAR(30), ' +
      'Cost CURRENCY, ListPrice CURRENCY)',
    'CREATE TABLE Orders (OrderNo INT NOT NULL PRIMARY KEY, CustNo INT, EmpNo INT, ' +
      'SaleDate DATE, ShipDate DATE, AmountPaid CURRENCY)',
    'CREATE TABLE Items (OrderNo INT NOT NULL, ItemNo INT NOT NULL, PartNo INT, Qty INT, Discount INT, ' +
      'PRIMARY KEY (OrderNo, ItemNo))');

  cRows: array[0..27] of string = (
    'INSERT INTO Customer VALUES (1221, ''Kauai Dive Shoppe'')',
    'INSERT INTO Customer VALUES (1231, ''Unisco'')',
    'INSERT INTO Customer VALUES (1351, ''Sight Diver'')',
    'INSERT INTO Customer VALUES (1354, ''Cayman Divers World Unlimited'')',

    'INSERT INTO Employee VALUES (2, ''Nelson'', ''Robert'')',
    'INSERT INTO Employee VALUES (4, ''Young'', ''Bruce'')',
    'INSERT INTO Employee VALUES (5, ''Lambert'', ''Kim'')',

    'INSERT INTO Vendors VALUES (2014, ''Cacor Corporation'', ''161 Southfield Rd'', ''Southfield'', 1)',
    'INSERT INTO Vendors VALUES (2641, ''Underwater'', ''50 N 3rd Street'', ''Indianapolis'', 1)',
    'INSERT INTO Vendors VALUES (2674, ''J.W. Luscher Mfg.'', ''65 Addams Street'', ''Berkely'', 0)',

    'INSERT INTO Parts VALUES (900, 2014, ''Dive kayak'', 1356.75, 3999.95)',
    'INSERT INTO Parts VALUES (912, 2641, ''Underwater Diver Vehicle'', 504, 1680)',
    'INSERT INTO Parts VALUES (1313, 2641, ''Regulator System'', 117.5, 250)',
    'INSERT INTO Parts VALUES (1314, 2674, ''Second Stage Regulator'', 124.1, 365)',
    'INSERT INTO Parts VALUES (1316, 2674, ''Regulator System'', 119.35, 341)',

    'INSERT INTO Orders VALUES (1003, 1351, 2, ''2024-04-12'', ''2024-05-03'', 0)',
    'INSERT INTO Orders VALUES (1004, 1221, 4, ''2024-04-17'', ''2024-04-18'', 3525)',
    'INSERT INTO Orders VALUES (1005, 1354, 5, ''2024-04-20'', ''2024-04-21'', 4807)',
    'INSERT INTO Orders VALUES (1006, 1231, 2, ''2024-11-06'', ''2024-11-07'', 0)',
    'INSERT INTO Orders VALUES (1007, 1221, 5, ''2025-01-10'', ''2025-01-12'', 250)',

    'INSERT INTO Items VALUES (1003, 1, 1313, 5, 0)',
    'INSERT INTO Items VALUES (1004, 1, 1313, 10, 50)',
    'INSERT INTO Items VALUES (1004, 2, 900, 1, 0)',
    'INSERT INTO Items VALUES (1005, 1, 1314, 2, 0)',
    'INSERT INTO Items VALUES (1005, 2, 912, 3, 10)',
    'INSERT INTO Items VALUES (1006, 1, 1316, 4, 0)',
    'INSERT INTO Items VALUES (1006, 2, 1314, 1, 0)',
    'INSERT INTO Items VALUES (1007, 1, 1313, 1, 0)');

function HasLegacyTables(AConnection: TFDConnection): Boolean;
var
  Names: TStringList;
  i: Integer;
begin
  Result := False;
  Names := TStringList.Create;
  try
    AConnection.GetTableNames('', '', '', Names);
    for i := 0 to Names.Count - 1 do
      if SameText(Names[i], 'Customer') then
        Exit(True);
  finally
    Names.Free;
  end;
end;

procedure UseLegacyDatabase(AConnection: TFDConnection; const AFileName: string);
var
  FileName, Statement: string;
begin
  FileName := AFileName;
  if not TPath.IsPathRooted(FileName) then
    FileName := TPath.Combine(ExtractFilePath(ParamStr(0)), FileName);

  AConnection.Close;
  AConnection.Params.Clear;
  AConnection.DriverName := 'SQLite';
  AConnection.Params.Values['Database'] := FileName;
  // With normal locking a second program can read the file while the example
  // runs, as in DemoSQLite
  AConnection.Params.Values['LockingMode'] := 'Normal';
  AConnection.LoginPrompt := False;

  // FireDAC creates the SQLite file when it connects
  AConnection.Open;
  if not HasLegacyTables(AConnection) then
  begin
    AConnection.StartTransaction;
    try
      for Statement in cTables do
        AConnection.ExecSQL(Statement);
      for Statement in cRows do
        AConnection.ExecSQL(Statement);
      AConnection.Commit;
    except
      AConnection.Rollback;
      raise;
    end;
  end;
end;

end.
