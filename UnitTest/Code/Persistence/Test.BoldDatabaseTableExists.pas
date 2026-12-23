unit Test.BoldDatabaseTableExists;

{ IBoldDatabase.TableExists against a live database: it must answer for the
  database as it is now, also for a table that was created or dropped after
  an earlier call on the same connection wrapper. An application that asks
  "is the schema there?", creates it, closes the system and opens it again in
  the same run depends on that: with a stale answer Bold creates the schema a
  second time, over the data. }

interface

uses
  SysUtils,
  BoldTestFramework,
  BoldDBInterfaces,
  maan_UndoRedoBase;

type
  {$IFNDEF FPC}
  [Category('Persistence')]
  {$ENDIF}
  TTestBoldDatabaseTableExists = class(TBoldTestCase)
  private
    function Database: IBoldDatabase;
    procedure DropProbeTable;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestSeesATableCreatedAfterAnEarlierCall;
    {$IFNDEF FPC}
    [Category('DB')]
    {$ENDIF}
    procedure TestForgetsATableDroppedAfterAnEarlierCall;
  end;

implementation

const
  cProbeTable = 'BoldTableExistsProbe';

function TTestBoldDatabaseTableExists.Database: IBoldDatabase;
begin
  Result := dmUndoRedo.BoldPersistenceHandleDB1.DatabaseInterface;
end;

procedure TTestBoldDatabaseTableExists.DropProbeTable;
begin
  try
    UndoRedoExecSQL('DROP TABLE ' + cProbeTable);
  except
    // not there: nothing to remove
  end;
end;

procedure TTestBoldDatabaseTableExists.SetUp;
begin
  inherited;
  EnsureDM;
  DropProbeTable;
end;

procedure TTestBoldDatabaseTableExists.TearDown;
begin
  if Assigned(dmUndoRedo) then
    DropProbeTable;
  // The next fixture gets a data module with a fresh connection wrapper
  FreeUndoRedoDM;
  inherited;
end;

procedure TTestBoldDatabaseTableExists.TestSeesATableCreatedAfterAnEarlierCall;
begin
  Assert.IsFalse(Database.TableExists(cProbeTable), 'the probe table is not there yet');
  UndoRedoExecSQL('CREATE TABLE ' + cProbeTable + ' (ID INT)');
  Assert.IsTrue(Database.TableExists(cProbeTable),
    'TableExists must see a table created after its first call');
end;

procedure TTestBoldDatabaseTableExists.TestForgetsATableDroppedAfterAnEarlierCall;
begin
  UndoRedoExecSQL('CREATE TABLE ' + cProbeTable + ' (ID INT)');
  Assert.IsTrue(Database.TableExists(cProbeTable), 'the probe table was just created');
  UndoRedoExecSQL('DROP TABLE ' + cProbeTable);
  Assert.IsFalse(Database.TableExists(cProbeTable),
    'TableExists must not report a table dropped after its first call');
end;

initialization
  BoldRegisterTest(TTestBoldDatabaseTableExists);

end.
