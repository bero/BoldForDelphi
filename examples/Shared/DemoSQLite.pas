unit DemoSQLite;

{ A SQLite file as the database of an example, through FireDAC.

  The example keeps its own components on its form or data module: a
  TFDConnection, a TBoldDatabaseAdapterFireDAC that points at it, and a
  TBoldPersistenceHandleDB that points at the adapter. This unit does what
  they need at run time and what is the same in every example:

    UseDemoDatabase     in OnCreate: the file next to the program, the SQL
                        settings for SQLite, and Bold's tables when the file
                        is new, so that Open system works at the first start.
    RecreateDemoDatabase  behind a "Create DB" button: asks, then empty
                        tables again.

  No database server and no client library are needed: FireDAC links SQLite
  into the program.

  FireDAC also wants one "wait" unit in every program. This unit names none,
  so that the program chooses: FireDAC.VCLUI.Wait in a program with windows
  (the IDE adds it to the unit that holds the TFDConnection),
  FireDAC.ConsoleUI.Wait in a library that runs inside a web server. }

interface

uses
  BoldPersistenceHandleDB;

{ Call once, before the system is opened. AFileName without a path is taken
  next to the program; empty means the program's own name with ".db". }
procedure UseDemoDatabase(APersistenceHandle: TBoldPersistenceHandleDB; const AFileName: string = '');

{ Asks the user, then drops Bold's tables and creates them again: every object
  is gone. False when the user said no. The system must be closed. }
function RecreateDemoDatabase(APersistenceHandle: TBoldPersistenceHandleDB): Boolean;

{ The file UseDemoDatabase gave the connection. }
function DemoDatabaseFileName(APersistenceHandle: TBoldPersistenceHandleDB): string;

implementation

uses
  System.SysUtils,
  System.IOUtils,
  Data.DB,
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
  FireDAC.DApt,
  FireDAC.Comp.Client,
  BoldDefs,
  BoldEnvironment,
  BoldPSDescriptionsSQL,
  BoldSQLDatabaseConfig,
  BoldDatabaseAdapterFireDAC;

const
  cSQLiteDriver = 'SQLite';
  cDatabaseParam = 'Database';
  cLockingModeParam = 'LockingMode';
  cLockingModeNormal = 'Normal';
  cDatabaseExt = '.db';
  // The first table Bold creates; a database without it has no Bold schema.
  cBoldTypeTableSuffix = '_TYPE';

resourcestring
  sEmptyDatabase = 'This empties %s: every object in it is gone. Continue?';
  sNoFireDACAdapter = '%s needs a TBoldDatabaseAdapterFireDAC with a connection as its DatabaseAdapter';

function FireDACAdapter(APersistenceHandle: TBoldPersistenceHandleDB): TBoldDatabaseAdapterFireDAC;
begin
  if not (APersistenceHandle.DatabaseAdapter is TBoldDatabaseAdapterFireDAC) or
    not Assigned(TBoldDatabaseAdapterFireDAC(APersistenceHandle.DatabaseAdapter).Connection) then
    raise EBold.CreateFmt(sNoFireDACAdapter, [APersistenceHandle.Name]);
  Result := TBoldDatabaseAdapterFireDAC(APersistenceHandle.DatabaseAdapter);
end;

function DemoDatabaseFileName(APersistenceHandle: TBoldPersistenceHandleDB): string;
begin
  Result := FireDACAdapter(APersistenceHandle).Connection.Params.Values[cDatabaseParam];
end;

function HasBoldSchema(APersistenceHandle: TBoldPersistenceHandleDB): Boolean;
var
  Adapter: TBoldDatabaseAdapterFireDAC;
begin
  Adapter := FireDACAdapter(APersistenceHandle);
  Result := APersistenceHandle.DatabaseInterface.TableExists(
    Adapter.SQLDatabaseConfig.SystemTablePrefix + cBoldTypeTableSuffix);
end;

procedure UseDemoDatabase(APersistenceHandle: TBoldPersistenceHandleDB; const AFileName: string);
var
  Adapter: TBoldDatabaseAdapterFireDAC;
  Connection: TFDConnection;
  FileName: string;
begin
  Adapter := FireDACAdapter(APersistenceHandle);
  Connection := Adapter.Connection;

  FileName := AFileName;
  if FileName = '' then
    FileName := ChangeFileExt(ExtractFileName(ParamStr(0)), cDatabaseExt);
  if not TPath.IsPathRooted(FileName) then
    FileName := TPath.Combine(ExtractFilePath(ParamStr(0)), FileName);

  Connection.Close;
  Connection.Params.Clear;
  Connection.DriverName := cSQLiteDriver;
  Connection.Params.Values[cDatabaseParam] := FileName;
  // FireDAC locks a SQLite file for the program that has it open unless told
  // otherwise. With normal locking a second program can read the file while
  // the example runs: another example, or a tool to look at the tables.
  Connection.Params.Values[cLockingModeParam] := cLockingModeNormal;
  Connection.LoginPrompt := False;

  // The engine is set here and not in the form file: an engine read from a
  // form file does not initialise the adapter's SQL settings. It is the setup
  // the Bold test suite runs on SQLite: generic SQL92 with SQLite's own
  // column types for text and 64-bit integers.
  Adapter.DatabaseEngine := dbeGenericANSISQL92;
  Adapter.SQLDatabaseConfig.ColumnTypeForText := 'TEXT';
  Adapter.SQLDatabaseConfig.ColumnTypeForUnicodeText := 'TEXT';
  Adapter.SQLDatabaseConfig.ColumnTypeForAnsiText := 'TEXT';
  Adapter.SQLDatabaseConfig.ColumnTypeForInt64 := 'INTEGER';

  // FireDAC creates the SQLite file when it connects.
  Connection.Open;
  try
    if not HasBoldSchema(APersistenceHandle) then
      APersistenceHandle.CreateDataBaseSchema(True);
  finally
    Connection.Close;
  end;
end;

function RecreateDemoDatabase(APersistenceHandle: TBoldPersistenceHandleDB): Boolean;
var
  Connection: TFDConnection;
  WasForced: Boolean;
begin
  Connection := FireDACAdapter(APersistenceHandle).Connection;
  Result := BoldEffectiveEnvironment.AskUser(sEmptyDatabase, [DemoDatabaseFileName(APersistenceHandle)]);
  if not Result then
    Exit;
  // The question above is the only one: without this Bold asks its own before
  // it drops tables, and an answer of No there comes back as an exception.
  WasForced := BoldCleanDatabaseForced;
  BoldCleanDatabaseForced := True;
  try
    Connection.Open;
    try
      APersistenceHandle.CreateDataBaseSchema(True);
    finally
      Connection.Close;
    end;
  finally
    BoldCleanDatabaseForced := WasForced;
  end;
end;

end.
