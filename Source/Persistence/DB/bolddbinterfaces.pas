{ Global compiler directives }
{$include bold.inc}
unit BoldDBInterfaces;

interface

uses
  Classes,
  Db,
  SysUtils,
  DateUtils,
  BoldBase,
  BoldSQLDatabaseConfig,
  BoldLogHandler,
{$IFDEF BOLD_UnitLog}
  UnitLog,
{$ENDIF}
  BoldDefs,
  Variants;

const
  cInitialBatchBufferSize = 1024*64; // 64 kb

{$M+}  // Enable RTTI for interfaces to allow mocking with Delphi-Mocks

type
  IBoldQuery = interface;
  IBoldDataBase = interface;
  IBoldTable = interface;
  IBoldField = interface;
  IBoldParameter = interface;
  IBoldParameterized = interface;
  TBoldDataSetWrapper = class;
  TBoldDatabaseWrapper = class;
  TBoldFieldWrapper = class;
  TBoldAbstractQueryWrapper = class;

  TBoldFieldWrapperClass = class of TBoldFieldWrapper;

  TBoldGetDatabaseEvent = function: IBoldDatabase of object;

  TBoldBlobData = AnsiString;

  TBoldIndexDescription = record
    IndexName: String;
    IndexedColumns: String; // separated by ;
    IsPrimary: Boolean;
    IsUnique: Boolean;
  end;

  TBoldIndexDescriptionArray = array of TBoldIndexDescription;

  IBoldField = interface
  ['{F4126F4C-F1B2-472B-B53F-2ECEC8EE9253}']
    function GetField: TField;
    function GetFieldName: String;
    function GetAsVariant: Variant;
    procedure SetAsVariant(const Value: Variant);
    function GetAsString: String;
    procedure SetAsString(const Value: string);
    function GetAsAnsiString: TBoldAnsiString;
    procedure SetAsAnsiString(const Value: TBoldAnsiString);
    function GetAsWideString: TBoldUnicodeString;
    procedure SetAsWideString(const Value: TBoldUnicodeString);
    function GetAsInteger: Integer;
    procedure SetAsInteger(const Value: Integer);
    function GetAsBoolean: Boolean;
    function GetAsCurrency: Currency;
    function GetAsDateTime: TDateTime;
    function GetAsFloat: Double;
    function GetIsNull: Boolean;
    procedure SetAsBoolean(const Value: Boolean);
    procedure SetAsCurrency(const Value: Currency);
    procedure SetAsDateTime(const Value: TDateTime);
    procedure SetAsFloat(const Value: Double);
    function GetAsDate: TDateTime;
    function GetAsTime: TDateTime;
    procedure SetAsTime(const Value: TDateTime);
    procedure SetAsDate(const Value: TDateTime);
    procedure SetAsBlob(const Value: TBoldAnsiString);
    function GetAsBlob: TBoldAnsiString;
    function GetAsInt64: Int64;
    procedure SetAsInt64(const Value: Int64);

    property Field: TField read GetField;
    property AsVariant: Variant read GetAsVariant write SetAsVariant;
    property Value: Variant read GetAsVariant write SetAsVariant;
    property AsString: String read GetAsString write SetAsString;
    property AsAnsiString: TBoldAnsiString read GetAsAnsiString write SetAsAnsiString;
    property AsWideString: TBoldUnicodeString read GetAsWideString write SetAsWideString;
    property AsInteger: Integer read GetAsInteger write SetAsInteger;
    property AsBoolean: Boolean read GetAsBoolean write SetAsBoolean;
    property AsCurrency: Currency read GetAsCurrency write SetAsCurrency;
    property AsDateTime: TDateTime read GetAsDateTime write SetAsDateTime;
    property AsFloat: Double read GetAsFloat write SetAsFloat;
    property AsDate: TDateTime read GetAsDate write SetAsDate;
    property AsTime: TDateTime read GetAsTime write SetAsTime;
    property AsBlob: TBoldAnsiString read GetAsBlob write SetAsBlob;
    property AsInt64: Int64 read GetAsInt64 write SetAsInt64;
    property IsNull: Boolean read GetIsNull;
    property FieldName: String read GetFieldName;
  end;

  IBoldDBParam = interface
    ['{FB3D383D-2F7E-49DC-9834-40ABDCAA3445}']
    // some libraries use non TParam descendant implementations, for those that use TParam, this interface can be implemented
    function GetParameter: TParam;
    property Parameter: TParam read GetParameter;
  end;

  IBoldParameter = interface
  ['{FFAD2670-423A-11D3-89F6-006008F62CFF}']
    function GetAsVariant: Variant;
    procedure SetAsVariant(const NewValue: Variant);
    function GetName: String;
    procedure Clear;
    function GetDataType: TFieldType;
    procedure SetDataType(Value: TFieldType);
    function GetAsBCD: Currency;
    function GetAsBlob: TBoldBlobData;
    function GetAsBoolean: Boolean;
    function GetAsDateTime: TDateTime;
    function GetAsCurrency: Currency;
    function GetAsFloat: Double;
    function GetAsInteger: Integer;
    function GetAsMemo: string;
    function GetAsString: string;
    function GetAsAnsiString: TBoldAnsiString;
    function GetAsInt64: Int64;
    function GetAsWideString: WideString;
    function GetIsNull: Boolean;
    procedure SetAsBCD(const Value: Currency);
    procedure SetAsBlob(const Value: TBoldBlobData);
    procedure SetAsBoolean(Value: Boolean);
    procedure SetAsCurrency(const Value: Currency);
    procedure SetAsDate(const Value: TDateTime);
    procedure SetAsDateTime(const Value: TDateTime);
    procedure SetAsFloat(const Value: Double);
    procedure SetAsInteger(Value: Integer);
    procedure SetAsMemo(const Value: string);
    procedure SetAsString(const Value: string);
    procedure SetAsAnsiString(const Value: TBoldAnsiString);
    procedure SetAsWideString(const Value: Widestring);
    procedure SetAsSmallInt(Value: Integer);
    procedure SetAsTime(const Value: TDateTime);
    procedure SetAsWord(Value: Integer);
    procedure SetAsInt64(const Value: Int64);
    procedure SetText(const Value: string);
    procedure AssignFieldValue(const source: IBoldField);
    procedure Assign(const source: IBoldParameter);
    property AsVariant: Variant read GetAsVariant write SetAsVariant;
    property Name: String read GetName;
    property DataType: TFieldType read GetDataType write SetDataType;
    property AsBCD: Currency read GetAsBCD write SetAsBCD;
    property AsBlob: TBoldBlobData read GetAsBlob write SetAsBlob;
    property AsBoolean: Boolean read GetAsBoolean write SetAsBoolean;
    property AsCurrency: Currency read GetAsCurrency write SetAsCurrency;
    property AsDate: TDateTime read GetAsDateTime write SetAsDate;
    property AsDateTime: TDateTime read GetAsDateTime write SetAsDateTime;
    property AsFloat: Double read GetAsFloat write SetAsFloat;
    property AsInteger: Integer read GetAsInteger write SetAsInteger;
    property AsInt64: Int64 read GetAsInt64 write SetAsInt64;
    property AsSmallInt: Integer read GetAsInteger write SetAsSmallInt;
    property AsMemo: string read GetAsMemo write SetAsMemo;
    property AsString: string read GetAsString write SetAsString;
    property AsAnsiString: TBoldAnsiString read GetAsAnsiString write SetAsAnsiString;
    property AsTime: TDateTime read GetAsDateTime write SetAsTime;
    property AsWord: Integer read GetAsInteger write SetAsWord;
    property AsWideString: WideString read GetAsWideString write SetAsWideString;
    property IsNull: Boolean read GetIsNull;
    property Text: string read GetAsString write SetText;
  end;

  IBoldDataSet = interface
  ['{D00CA0A0-41CE-11D3-89F5-006008F62CFF}']
    procedure Append;
    procedure Close;
    function FieldByUpperCaseName(const FieldName: string): IBoldField;
    function FieldByName(const FieldName: string): IBoldField;
    function FindField(const FieldName: string): IBoldField;
    procedure First;
    function GetDataSet: TDataSet;
    function GetEof: Boolean;
    function GetFieldDefs: TFieldDefs;
    function GetFields(Index: integer): IBoldField;
    function GetFieldCount: integer;
    function GetFieldValue(const FieldName: string): Variant;
    procedure Next;
    procedure Open;
    procedure Edit;
    procedure Delete;
    function MoveBy(Distance: integer): integer;
    function Locate(const KeyFields: string; const KeyValues: Variant; Options: TLocateOptions): Boolean;
    function GetImplementor: TObject;
    function GetState: TDataSetState;

    procedure Post;
    procedure SetFieldValue(const FieldName: string; const Value: Variant);
    property AsDataSet: TDataSet read GetDataSet;
    property Eof: Boolean read GetEof;
    property FieldDefs: TFieldDefs read GetFieldDefs;
    property Fields[Index: integer]: IBoldField read GetFields;
    property FieldCount: integer read GetFieldCount;
    property FieldValues[const FieldName: string]: Variant read GetFieldValue write SetFieldValue; default;
    property Implementor: TObject read GetImplementor;
    property State: TDataSetState read GetState;
  end;

  IBoldParameterized = interface
  ['{B9020CF8-0300-4476-9453-4A3760E13225}']
    function GetParamCheck: Boolean;
    procedure SetParamCheck(value: Boolean);
    procedure ClearParams;
    procedure AssignParams(Params: TParams);
    function ParamByName(const Value: string): IBoldParameter;
    function FindParam(const Value: string): IBoldParameter;
    function EnsureParamByName(const Value: string): IBoldParameter;
    function GetParamCount: integer;
    function GetParam(i:integer): IBoldParameter;
    function CreateParam(FldType: TFieldType; const ParamName: string): IBoldParameter; overload;
    function Createparam(FldType: TFieldType; const ParamName: string; ParamType: TParamType; Size: integer): IBoldParameter; overload;
    function GetParams: TParams;
    property Param[i: integer]: IBoldParameter read GetParam;
    property ParamCount: integer read GetParamCount;
    property ParamCheck: Boolean read GetParamCheck write SetParamCheck;
    property Params: TParams read GetParams;
  end;

  IBoldExecQuery = interface(IBoldParameterized)
  ['{219D1FF1-F509-42A3-96E9-D7F62C28C1EA}']
    function GetSQLText: String;
    procedure StartSQLBatch;
    procedure EndSQLBatch;
    procedure FailSQLBatch;
    procedure ExecSQL;
    procedure AssignSQL(SQL: TStrings);
    procedure AssignSQLText(const SQL: String);
    function GetRowsAffected: integer;
    function GetImplementor: TObject;
    function GetUseReadTransactions: boolean;
    procedure SetUseReadTransactions(value: boolean);
    function GetSQLStrings: TStrings;
    function GetBatchQueryParamCount: integer;
    procedure Prepare;
    property RowsAffected: integer read GetRowsAffected;
    property Implementor: TObject read GetImplementor;
    property SQLText: String read GetSQLText write AssignSQLText;
    property SQLStrings: TStrings read GetSQLStrings;
    property UseReadTransactions: boolean read GetUseReadTransactions write SetUseReadTransactions;
    property BatchQueryParamCount: integer read GetBatchQueryParamCount;
  end;

  IBoldQuery = interface(IBoldDataSet)
  ['{D00CA0A1-41CE-11D3-89F5-006008F62CFF}']
    function GetSQLText: String;
    function GetRequestLiveQuery: Boolean;
    procedure SetRequestLiveQuery(NewValue: Boolean);
    function GetRecordCount: integer;
    procedure AssignSQLText(const SQL: String);
    procedure AssignSQL(SQL: TStrings);
    procedure ClearParams;
    procedure AssignParams(Params: TParams);
    function ParamByName(const Value: string): IBoldParameter;
    function FindParam(const Value: string): IBoldParameter;
    function GetUseReadTransactions: boolean;
    procedure SetUseReadTransactions(value: boolean);
    function GetRecNo: integer;
    procedure Prepare;
    function GetParam(i:integer): IBoldParameter;
    function GetParamCount: integer;
    property RequestLiveQuery: Boolean read GetRequestLiveQuery write SetRequestLiveQuery;
    property RecordCount: integer read GetRecordCount;
    property SQLText: String read GetSQLText write AssignSQLText;
    property UseReadTransactions: boolean read GetUseReadTransactions write SetUseReadTransactions;
    property RecNo: integer read GetRecNo;
    property ParamCount: integer read GetParamCount;
    property Param[i: integer]: IBoldParameter read GetParam;
  end;

  IBoldTable = interface(IBoldDataSet)
  ['{D6698E80-41CE-11D3-89F5-006008F62CFF}']
    procedure AddIndex(const Name, Fields: string; Options: TIndexOptions; const DescFields: string = '');
    function GetIndexDefs: TIndexDefs;
    procedure SetTableName(const NewName: String);
    function GetTableName: String;
    procedure SetExclusive(NewValue: Boolean);
    function GetExclusive: Boolean;
    procedure CreateTable;
    procedure DeleteTable;
    function GetExists: Boolean;

    property IndexDefs: TIndexDefs read GetIndexDefs;
    property Tablename: String read GetTableName write SetTableName;
    property Exclusive: Boolean read GetExclusive write SetExclusive;
    property Exists: Boolean read GetExists;
  end;

  IBoldDataBase = interface
  ['{DF60BA20-41CE-11D3-89F5-006008F62CFF}']
    procedure StartTransaction;
    procedure Commit;
    procedure RollBack;
    procedure Open;
    procedure Close;
    procedure Reconnect;
    function GetInTransaction: Boolean;
    function GetIsSQLBased: Boolean;
    procedure AllTableNames(Pattern: String; SystemTables: Boolean; TableNameList: TStrings);
    procedure SetlogInPrompt(NewValue: Boolean);
    function GetLogInPrompt: Boolean;
    procedure SetKeepConnection(NewValue: Boolean);
    function GetKeepConnection: Boolean;
    function GetConnected: Boolean;
    function SupportsDefaultColumnValues: Boolean;
    property InTransaction: Boolean read GetInTransaction;
    property IsSqlBased: Boolean read GetIsSQLBased;
    property LogInPrompt: Boolean read GetLogInPrompt write SetLogInPrompt;
    property KeepConnection: Boolean read GetKeepConnection write SetKeepConnection;
    property Connected: Boolean read GetConnected;
    function GetQuery: IBoldQuery;
    procedure ReleaseQuery(var Query: IBoldQuery);
    function GetExecQuery: IBoldExecQuery;
    procedure ReleaseExecQuery(var Query: IBoldExecQuery);
    function GetTable: IBoldTable;
    procedure ReleaseTable(var Table: IBoldTable);
    function SupportsTableCreation: Boolean;
    procedure ReleaseCachedObjects;
    function TableExists(const TableName: String): Boolean;
    function GetIndexDescriptions(const TableName: String): TBoldIndexDescriptionArray;
    function GetSQLDatabaseConfig: TBoldSQLDatabaseConfig;
    property SQLDatabaseConfig: TBoldSQLDatabaseConfig read GetSQLDatabaseConfig;
    function GetIsExecutingQuery: Boolean;
    property IsExecutingQuery: Boolean read GetIsExecutingQuery;
    procedure CreateDatabase(DropExisting: boolean = true);
    procedure DropDatabase;
    function DatabaseExists: boolean;
    function CreateAnotherDatabaseConnection: IBoldDatabase;
    { Frees a connection obtained from CreateAnotherDatabaseConnection. The
      wrappers are not reference counted, so dropping the reference leaks. }
    procedure ReleaseAnotherDatabaseConnection(var ADatabase: IBoldDatabase);
    function GetImplementor: TObject;
    property Implementor: TObject read GetImplementor;
  end;

{$M-}  // Disable RTTI after interface declarations

  TBoldParameterWrapper = class(TBoldRefCountedObject)
  private
    fDatasetWrapper: TBoldAbstractQueryWrapper;
  protected
    property DatasetWrapper: TBoldAbstractQueryWrapper read fDatasetWrapper;
  public
    constructor Create(DatasetWrapper: TBoldAbstractQueryWrapper);
  end;

  TBoldDbParameter = class(TBoldParameterWrapper, IBoldParameter)
  private
    FParameter: TParam;
    function GetAsVariant: Variant;
    procedure SetAsVariant(const NewValue: Variant);
    function GetName: String;
    procedure Clear;
    function GetDataType: TFieldType;
    procedure SetDataType(Value: TFieldType);
    function GetAsBCD: Currency;
    function GetAsBlob: TBoldBlobData;
    function GetAsBoolean: Boolean;
    function GetAsCurrency: Currency;
    function GetAsFloat: Double;
    function GetAsInteger: Integer;
    function GetAsMemo: string;
    function GetAsString: string;
    function GetAsAnsiString: TBoldAnsiString;
    function GetAsWideString: WideString;
    function GetAsInt64: Int64;
    function GetIsNull: Boolean;
    procedure SetAsBCD(const Value: Currency);
    procedure SetAsBlob(const Value: TBoldBlobData);
    procedure SetAsBoolean(Value: Boolean);
    procedure SetAsCurrency(const Value: Currency);
    procedure SetAsDate(const Value: TDateTime);
    procedure SetAsFloat(const Value: Double);
    procedure SetAsInteger(Value: Integer);
    procedure SetAsMemo(const Value: string);
    procedure SetAsString(const Value: string);
    procedure SetAsAnsiString(const Value: TBoldAnsiString);
    procedure SetAsWideString(const Value: Widestring);
    procedure SetAsSmallInt(Value: Integer);
    procedure SetAsTime(const Value: TDateTime);
    procedure SetAsInt64(const Value: Int64);
    procedure SetAsWord(Value: Integer);
    procedure SetText(const Value: string);
    procedure AssignFieldValue(const source: IBoldField);
    procedure Assign(const source: IBoldParameter);
    function GetParameter: TParam;
  protected
    property Parameter: TParam read GetParameter;
    procedure SetAsDateTime(const Value: TDateTime); virtual;
    function GetAsDateTime: TDateTime; virtual;
  public
    constructor Create(DbParameter: TParam; DatasetWrapper: TBoldDatasetWrapper);
    destructor Destroy; override;
  end;

  TBoldAbstractQueryWrapper = class(TBoldNonRefCountedObject)
  private
    fDatabaseWrapper: TBoldDatabaseWrapper;
  protected
    function GetImplementor: TObject; virtual;
  public
    constructor Create(DatabaseWrapper: TBoldDatabaseWrapper); virtual;
    procedure Clear; virtual;
    property DatabaseWrapper: TBoldDatabaseWrapper read fDatabaseWrapper;
  end;

  TBoldDataSetWrapper = class(TBoldAbstractQueryWrapper)
  private
    fLastUsedFieldIndex: integer;
    // Names in uppercase. May differ from what is
    // in the dataset.
    fFieldNames: array of string;
    fNamesInited: Boolean;
    fWrapper1: TBoldFieldWrapper;
    fWrapper1AsInterface: IBoldField;
    fWrapper2: TBoldFieldWrapper;
    fWrapper2AsInterface: IBoldField;
    private function GetWrappedField(Field: TField): IBoldField;
  protected
    function GetFieldWrapperClass: TBoldFieldWrapperClass; virtual;
    function GetDataSet: TDataSet; virtual; abstract;
    function GetEof: Boolean;
    function GetFields(Index: integer): IBoldField;
    function GetFieldCount: integer;
    function GetFieldValue(const FieldName: string): Variant;
    procedure SetFieldValue(const FieldName: string; const Value: Variant);
    function GetFieldDefs: TFieldDefs;
    procedure Append;
    function ParamByName(const Value: string): IBoldParameter; virtual; abstract;
    function FindParam(const Value: string): IBoldParameter; virtual; abstract;
    function CreateParam(FldType: TFieldType; const ParamName: string): IBoldParameter; overload; virtual;
    function CreateParam(FldType: TFieldType; const ParamName: string; ParamType: TParamType; Size: integer): IBoldParameter; overload; virtual;
    function EnsureParamByName(const Value: string): IBoldParameter; virtual;
    procedure Close; virtual;
    function FieldByName(const FieldName: string): IBoldField; virtual;
    function FieldByUpperCaseName(const FieldNameUpper: string): IBoldField;
    function FindField(const FieldName: string): IBoldField;
    procedure First;
    procedure Delete;
    procedure Next;
    procedure Open; virtual;
    procedure Edit;
    function MoveBy(Distance: integer): integer;
    function Locate(const KeyFields: string; const KeyValues: Variant; Options: TLocateOptions): Boolean;
    procedure Post;
    function GetState: TDataSetState;
    function GetRecNo: integer; virtual;
    procedure Reconnect;
  public
    property DataSet: TDataSet read GetDataSet;
  end;

  TBoldBatchDataSetWrapper = class(TBoldDataSetWrapper)
  private
    fBatchQuery: IBoldExecQuery;
    FInBatch: Boolean;
    fAccumulatedSQLLength: integer;
    fBatchSQLInBeginUpdate: Boolean;
    SB: TBoldStringBuilder;
    function GetAccumulatedSQL: TStrings;
    function GetHasCachedStatements: boolean;
    procedure ReplaceParamMarkers(sql: TStrings; const Source, Dest: IBoldExecQuery);
    procedure SetInBatch(const Value: Boolean);
  protected
    procedure StartSQLBatch; virtual;
    procedure EndSQLBatch; virtual;
    procedure FailSQLBatch; virtual;
    procedure ExecSQL; virtual; abstract;
    function GetParams: TParams; virtual; abstract;
    function GetSqlText: string; virtual; abstract;
    procedure AssignSQLText(const SQL: string); virtual; abstract;
    function GetSQLStrings: TStrings; virtual; abstract;
    function GetSQLLength: integer;
    function ParamsContainBlob: Boolean;
    function GetBatchQueryParamCount: integer;
    procedure BatchExecSQL;
    procedure ExecuteBatch;
    property AccumulatedSQL: TStrings read GetAccumulatedSQL;
    property InBatch: Boolean read FInBatch write SetInBatch;
    property HasCachedStatements: boolean read GetHasCachedStatements;
    property BatchQuery: IBoldExecQuery read fBatchQuery;
  public
    constructor Create(DatabaseWrapper: TBoldDatabaseWrapper); override;
    destructor Destroy; override;
    property SQLText: string read GetSQLText write AssignSQLText;
    property SQLStrings: TStrings read GetSQLStrings;
    property Params: TParams read GetParams;
  end;

  TBoldDatabaseWrapper = class(TBoldNonRefCountedObject)
  strict private
    fSQLDataBaseConfig: TBoldSQLDatabaseConfig;
    function GetWindowsLoginName: string;
    function GetIndexDescriptionsViaTable( const TableName: String): TBoldIndexDescriptionArray;
    function GetIndexDescriptionsViaQuery( const TableName: String): TBoldIndexDescriptionArray;
  protected
    function SupportsDefaultColumnValues: Boolean; virtual;
    procedure AllTableNames(Pattern: String; SystemTables: Boolean; TableNameList: TStrings); virtual; abstract;
    function GetIndexDescriptions(const TableName: String): TBoldIndexDescriptionArray; virtual;
    // SQLite through its PRAGMA functions, for adapters whose datasets have no IndexDefs
    function GetSQLiteIndexDescriptions(const TableName: String): TBoldIndexDescriptionArray;
    function GetTable: IBoldTable; virtual; abstract;
    procedure ReleaseTable(var Table: IBoldTable); virtual; abstract;
    function TableExists(const TableName: String): Boolean; virtual;
    function GetQuery: IBoldQuery; virtual; abstract;
    procedure ReleaseQuery(var Query: IBoldQuery); virtual; abstract;
    function GetExecQuery: IBoldExecQuery; virtual;
    procedure ReleaseExecQuery(var Query: IBoldExecQuery); virtual;
    procedure ReleaseAnotherDatabaseConnection(var ADatabase: IBoldDatabase);
    function GetSQLDatabaseConfig: TBoldSQLDatabaseConfig;
    // sLibrarySetting: for bdetClientLibrary, the adapter's setting that names the
    // client library, such as BOLD_DATABASE_CLIENT_LIBRARY_FIREDAC
    function InternalGetDatabaseError(const aErrorType: TBoldDatabaseErrorType;
        const E: Exception; sSQL, sServer, sDatabase, sUserName: string;
        bUseWindowsAuth: Boolean; const sErrorDetail: string = '';
        const sLibrarySetting: string = ''): EBoldDatabaseError;
  public
    constructor Create(SQLDataBaseConfig: TBoldSQLDatabaseConfig);
    procedure CreateDatabase(DropExisting: boolean = true); virtual;
    procedure DropDatabase; virtual;
    function DatabaseExists: boolean; virtual;
    property SQLDatabaseConfig: TBoldSQLDatabaseConfig read GetSQLDatabaseConfig;
  end;

  TBoldFieldWrapper = class(TBoldRefcountedObject, IBoldField)
  private
    fSavedValue: Variant;
    fField: TField;
    fDatasetWrapper: TBoldDataSetWrapper;
    function GetField: TField;
    function GetAsVariant: Variant;
    procedure SetAsVariant(const Value: Variant);
    procedure SetAsString(const Value: String);
    function GetAsAnsiString: TBoldAnsiString;
    procedure SetAsAnsiString(const Value: TBoldAnsiString);
    function GetAsWideString: TBoldUnicodeString;
    procedure SetAsWideString(const Value: TBoldUnicodeString);
    function GetAsInteger: Integer;
    procedure SetAsInteger(const Value: Integer);
    function GetAsBoolean: Boolean;
    function GetAsCurrency: Currency;
    function GetAsDateTime: TDateTime;
    function GetAsFloat: Double;
    function GetIsNull: Boolean;
    procedure SetAsBoolean(const Value: Boolean);
    procedure SetAsCurrency(const Value: Currency);
    procedure SetAsDateTime(const Value: TDateTime);
    procedure SetAsFloat(const Value: Double);
    function GetFieldName: String;
    function GetAsDate: TDateTime;
    function GetAsTime: TDateTime;
    procedure SetAsTime(const Value: TDateTime);
    procedure SetAsDate(const Value: TDateTime);
    procedure SetAsBlob(const Value: TBoldAnsiString);
    function GetAsBlob: TBoldAnsiString;
    function GetAsInt64: Int64;
    procedure SetAsInt64(const Value: Int64);
  protected
    function GetAsString: String; virtual;
    property DataSetWrapper: TBoldDatasetWrapper read fDatasetWrapper;
  public
    constructor Create(Field: TField; DatasetWrapper: TBoldDatasetWrapper);
    procedure ReTarget(Field: TField);
    property Field: TField read GetField;
    property FieldName: String read GetFieldName;
  end;

// The message of EBoldDatabaseClientLibraryError (#133): what failed (Detail),
// the bitness the library needs, where this platform's loader looks for it, and
// LibrarySetting, the setting that can name it with its full path (such as
// BOLD_DATABASE_CLIENT_LIBRARY_FIREDAC; '' gives a general wording).
function BoldClientLibraryErrorText(const LibrarySetting, Detail: string): string;
// Loads LibraryName (a file name or a full path, as the driver is given it) the
// way a database driver does and unloads it again. Returns '' when it loads,
// otherwise BoldClientLibraryErrorText for it. Opens no connection, so a program
// can call it before connecting and show the text as it likes, for example with
// BoldEffectiveEnvironment.InformUser.
function BoldCheckClientLibrary(const LibraryName, LibrarySetting: string): string;

procedure BoldLogSQL(const sql: TStrings); overload;
procedure BoldLogSQL(const AQuery: IBoldQuery); overload;
procedure BoldLogSQL(const AQuery: IBoldExecQuery); overload;
procedure BoldLogSQLWithParams(const sql: TStrings; const Params: IBoldParameterized);
function BoldParamsAsLogString(const AQuery: IBoldQuery): string; overload;
function BoldParamsAsLogString(const AParams: IBoldParameterized): string; overload;
function BoldQueryAsString(const sql: TStrings; const Params: IBoldParameterized): string;
procedure kiCLogSQL(const s: String);
procedure kiCLogSQLException(const s: String);

{$IFDEF BOLD_UnitLog}
function BoldDBUnitLog: IUnitLog;
{$ENDIF}

var
  BoldSQLLogHandler: TBoldLogHandler = nil;
  BoldSQLLogCount: int64 = 0;
  BoldSQLMessage: string = '';
  kiCSQLLogHandler: TBoldLogHandler = nil;
  kiCSQLExceptionLogHandler: TBoldLogHandler = nil;

implementation

uses
  TypInfo,

  BoldCoreConsts,
  BoldSharedStrings,
{$IFDEF BOLD_UnitLog}
  BoldUnitLog,
{$ENDIF}
  BoldPlatform,
  BoldIsoDateTime,
  BoldRegEx;

const
  BlobFieldTypes = [{$IFDEF BOLD_DELPHI15_OR_LATER}db.ftStream,{$ENDIF} db.ftBlob, db.ftGraphic..db.ftTypedBinary, db.ftOraBlob, db.ftOraClob];
  cBlobParamLogText = '<blob>';

{$IFDEF BOLD_UnitLog}
var
  UL: IBoldSQLUnitLog;

function BoldDBUnitLog: IUnitLog;
begin
  Result := UL;
end;
{$ENDIF}

function BoldParamAsLogString(const AParam: IBoldParameter): string;
begin
  if not Assigned(AParam) then
    Result := ''
  else if AParam.IsNull then
    Result := Format('  [%s]:NULL', [AParam.Name])
  else if AParam.DataType in BlobFieldTypes then
    Result := Format('  [%s]:%s', [AParam.Name, cBlobParamLogText])
  else
    Result := Format('  [%s]:%s', [AParam.Name, AParam.AsString]);
end;

function BoldParamsAsLogString(const AQuery: IBoldQuery): string;
var
  i: integer;
begin
  Result := '';
  if not Assigned(AQuery) then
    Exit;
  for i := 0 to AQuery.ParamCount - 1 do
    Result := Result + BoldParamAsLogString(AQuery.Param[i]);
end;

function BoldParamsAsLogString(const AParams: IBoldParameterized): string;
var
  i: integer;
begin
  Result := '';
  if not Assigned(AParams) then
    Exit;
  for i := 0 to AParams.ParamCount - 1 do
    Result := Result + BoldParamAsLogString(AParams.Param[i]);
end;

procedure BoldLogSQL(const AQuery: IBoldQuery);
begin
  {$IFDEF BOLD_LegacyLog}
    if Assigned(BoldSQLLogHandler) then
      BoldSQLLogHandler.Log(AQuery.SQLText + BoldParamsAsLogString(AQuery));
  {$ENDIF}
  {$IFDEF BOLD_UnitLog}
    UL.LogSQL(AQuery);
  {$ENDIF}
end;

procedure BoldLogSQL(const AQuery: IBoldExecQuery);
begin
  {$IFDEF BOLD_LegacyLog}
    if Assigned(BoldSQLLogHandler) then
      BoldSQLLogHandler.Log(AQuery.SQLText + BoldParamsAsLogString(AQuery));
  {$ENDIF}
  {$IFDEF BOLD_UnitLog}
    UL.LogSQL(AQuery);
  {$ENDIF}
end;

procedure BoldLogSQL(const sql: TStrings);
var
  i: integer;
begin
  Inc(BoldSQLLogCount);
  if assigned(BoldSQLLogHandler) then
  begin
    if BoldSQLMessage <> '' then
        BoldSQLLogHandler.Log(BoldSQLMessage);
    BoldSQLLogHandler.Log(
      AsIsoDateTimeMs(now) +':'+
      format('SQL %3d- %s', [BoldSQLLogCount, trim(SQL[0])]));
    for i := 1 to SQL.Count - 1 do
    begin
      if trim(SQL[i]) <> '' then
        BoldSQLLogHandler.Log('                                                    '  +
                              Trim(SQL[i]));
    end;
  end;
end;

function BoldQueryAsString(const sql: TStrings; const Params: IBoldParameterized): string;
var
  i: integer;
begin
  result := '';
  for i := 0 to SQL.Count - 1 do
  begin
    if trim(SQL[i]) <> '' then
      result := result + Trim(SQL[i]);
  end;
  if Params <> nil then
    for I := 0 to Params.ParamCount - 1 do
    begin
      result := result + Format('  [%s]:%s', [Params.Param[i].Name, Params.Param[i].AsString]);
    end;
end;

procedure BoldLogSQLWithParams(const sql: TStrings; const Params: IBoldParameterized);
var
  i: integer;
begin
  Inc(BoldSQLLogCount);
  if assigned(BoldSQLLogHandler) then
  begin
    if BoldSQLMessage <> '' then
      BoldSQLLogHandler.Log(BoldSQLMessage);
    BoldSQLLogHandler.Log(
      AsIsoDateTimeMs(now) +':'+
      format('SQL %3d- %s', [BoldSQLLogCount, trim(SQL[0])]));
    for i := 1 to SQL.Count - 1 do
    begin
      if trim(SQL[i]) <> '' then
        BoldSQLLogHandler.Log('                                                    '  +
                              Trim(SQL[i]));
    end;
    if Params <> nil then
      for I := 0 to Params.ParamCount - 1 do
      begin
      BoldSQLLogHandler.Log(
        '                                                    ' +
        Format('  [%s]:%s', [Params.Param[i].Name, Params.Param[i].AsString])
      );
      end;
  end;
end;

procedure kiCLogSQL(const s: String);
begin
  if assigned(kiCSQLLogHandler) then begin
    kiCSQLLogHandler.Log(s);
  end;
end;

procedure kiCLogSQLException(const s: String);
begin
  if assigned(kiCSQLExceptionLogHandler) then
  begin
    kiCSQLExceptionLogHandler.Log(s);
  end;
end;

{ TBoldDbParameter }

procedure TBoldDbParameter.Assign(const source: IBoldParameter);
begin
  Parameter.Value := Source.AsVariant;
end;

procedure TBoldDbParameter.AssignFieldValue(const source: IBoldField);
begin
  Parameter.AssignFieldValue(Source.Field, Source.AsVariant);
end;

procedure TBoldDbParameter.Clear;
begin
  Parameter.Clear;
end;

constructor TBoldDbParameter.Create(DbParameter: TParam; DatasetWrapper: TBoldDatasetWrapper);
begin
  inherited Create(DatasetWrapper);
  fParameter := DbParameter;
end;

destructor TBoldDbParameter.Destroy;
begin
  inherited;
end;

function TBoldDbParameter.GetAsBCD: Currency;
begin
  result := Parameter.AsBCD;
end;

function TBoldDbParameter.GetAsBlob: TBoldBlobData;
begin
  result := TBoldBlobData(Parameter.AsBlob);
end;

function TBoldDbParameter.GetAsBoolean: Boolean;
begin
  result := Parameter.AsBoolean
end;

function TBoldDbParameter.GetAsCurrency: Currency;
begin
  result := Parameter.AsCurrency;
end;

function TBoldDbParameter.GetAsDateTime: TDateTime;
begin
  result := Parameter.AsDateTime
end;

function TBoldDbParameter.GetAsFloat: Double;
begin
  result := Parameter.AsFloat;
end;

function TBoldDbParameter.GetAsInteger: Integer;
begin
  result := Parameter.AsInteger
end;

function TBoldDBParameter.GetAsInt64: Int64;
begin
  result := parameter.AsLargeInt;
end;

function TBoldDbParameter.GetAsMemo: string;
begin
  result := Parameter.AsMemo;
end;

function TBoldDbParameter.GetAsString: string;
begin
  result := Parameter.AsString;
  if result = DatasetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker then
    result := '';
end;

function TBoldDbParameter.GetAsAnsiString: TBoldAnsiString;
begin
  result := Parameter.AsAnsiString;
  if string(result) = DatasetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker then
    result := '';
end;

function TBoldDbParameter.GetAsWideString: WideString;
begin
  result := Parameter.AsWideString;
  if string(result) = DatasetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker then
    result := '';
end;

function TBoldDbParameter.GetAsVariant: Variant;
begin
  result := Parameter.Value;
end;

function TBoldDbParameter.GetDataType: TFieldType;
begin
  Result := Parameter.DataType;
end;

function TBoldDbParameter.GetIsNull: Boolean;
begin
  result := Parameter.IsNull;
end;

function TBoldDbParameter.GetName: String;
begin
  result := Parameter.Name;
end;

function TBoldDbParameter.GetParameter: TParam;
begin
  result := fParameter;
end;

procedure TBoldDbParameter.SetAsBCD(const Value: Currency);
begin
  Parameter.AsBCD := Value;
end;

procedure TBoldDbParameter.SetAsBlob(const Value: TBoldBlobData);
begin
  Parameter.AsBlob := BytesOf(Value);
end;

procedure TBoldDbParameter.SetAsBoolean(Value: Boolean);
begin
  Parameter.AsBoolean := Value;
end;

procedure TBoldDbParameter.SetAsCurrency(const Value: Currency);
begin
  Parameter.AsCurrency := Value;
end;

procedure TBoldDbParameter.SetAsDate(const Value: TDateTime);
begin
  Parameter.AsDate := Value;
end;

procedure TBoldDbParameter.SetAsDateTime(const Value: TDateTime);
begin
  Parameter.AsDateTime := Value;
end;

procedure TBoldDbParameter.SetAsFloat(const Value: Double);
begin
  Parameter.AsFloat := Value;
end;

procedure TBoldDbParameter.SetAsInteger(Value: Integer);
begin
  Parameter.AsInteger := Value;
end;

procedure TBoldDBParameter.SetAsInt64(const Value: Int64);
begin
  Parameter.AsLargeInt := Value;
end;


procedure TBoldDbParameter.SetAsMemo(const Value: string);
begin
  Parameter.AsMemo := Value;
end;

procedure TBoldDbParameter.SetAsSmallInt(Value: Integer);
begin
  Parameter.AsSmallInt := Value;
end;

procedure TBoldDbParameter.SetAsString(const Value: string);
begin
  if value = '' then
    Parameter.Value := DatasetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker
  else
    Parameter.Value := Value
end;

procedure TBoldDbParameter.SetAsAnsiString(const Value: TBoldAnsiString);
begin
  if value = '' then
    Parameter.Value := DatasetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker
  else
    Parameter.AsAnsiString := Value;
end;

procedure TBoldDbParameter.SetAsWideString(const Value: Widestring);
begin
  if value = '' then
    Parameter.Value := DatasetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker
  else
    Parameter.AsWideString := Value
end;

procedure TBoldDbParameter.SetAsTime(const Value: TDateTime);
begin
  Parameter.AsTime := Value;
end;

procedure TBoldDbParameter.SetAsVariant(const NewValue: Variant);
begin
  Parameter.Value := NewValue;
end;

procedure TBoldDbParameter.SetAsWord(Value: Integer);
begin
  Parameter.AsWord := Value;
end;

procedure TBoldDbParameter.SetDataType(Value: TFieldType);
begin
  Parameter.DataType := Value;
end;

procedure TBoldDbParameter.SetText(const Value: string);
begin
  Parameter.AsString := Value;
end;

{ TBoldDataSetWrapper }

procedure TBoldDataSetWrapper.Append;
begin
  DataSet.Append;
end;

procedure TBoldDataSetWrapper.Close;
begin
  if Assigned(DataSet) then  // some subclasses perform tricks here
     DataSet.Close;
end;

function TBoldDataSetWrapper.CreateParam(FldType: TFieldType;
  const ParamName: string; ParamType: TParamType;
  Size: integer): IBoldParameter;
begin
  raise EBold.CreateFmt(sCreateParamNotImplemented, [classname]);
end;

function TBoldDataSetWrapper.CreateParam(FldType: TFieldType; const ParamName: string): IBoldParameter;
begin
  result := Createparam(FldType, Paramname, ptUnknown, 0);
end;

procedure TBoldDataSetWrapper.Delete;
begin
  Dataset.Delete;
end;

procedure TBoldDataSetWrapper.Edit;
begin
  DataSet.Edit;
end;

function TBoldDataSetWrapper.EnsureParamByName(
  const Value: string): IBoldParameter;
begin
  result := FindParam(Value);
  if not Assigned(result) then
    result := CreateParam(db.ftUnknown, Value);
end;

function TBoldDataSetWrapper.FieldByName(const FieldName: string): IBoldField;
begin
   Result := FieldByUpperCaseName(AnsiUpperCase(FieldName));
end;

function TBoldDataSetWrapper.FieldByUpperCaseName(const FieldNameUpper: string): IBoldField;
var
  DataSetFieldList: {$IFDEF FPC}TFields{$ELSE}TFieldList{$ENDIF};

  procedure FoundIndex(Index: Integer);
  begin
      fLastUsedFieldIndex := Index;
      fFieldNames[Index] := FieldNameUpper;
  end;

  function TryIndex(Index: Integer): Boolean;
  begin
    Result :=
      (Index >= 0) and
      (Index < Length(fFieldNames)) and
      (FieldNameUpper = fFieldNames[Index]);
    if Result then
      FoundIndex(Index);
  end;

  function SearchIndex: Boolean;
  var
    I: Integer;
  begin
    result := false;
    for I := 0 to DataSet.FieldCount - 1 do
      if FieldNameUpper = fFieldNames[I] then
        begin
          FoundIndex(I);
          Result := true;
          break;
        end;
  end;

  procedure InitNames;
  var
    F: integer;
  begin
    {$IFNDEF FPC}
    DataSetFieldList.Update;
    {$ENDIF}
    SetLength(fFieldNames, DataSet.FieldCount);
    for F := 0 to DataSet.FieldCount - 1 do
      fFieldNames[F] := AnsiUpperCase(DataSetFieldList.Fields[F].FieldName);
    fNamesInited  := true;
  end;

begin
  DataSetFieldList := DataSet.{$IFDEF FPC}Fields{$ELSE}FieldList{$ENDIF};
  if not fNamesInited  then
    InitNames;
  if not TryIndex(fLastUsedFieldIndex+1) then
    if not TryIndex(fLastUsedFieldIndex-1) then
      if not TryIndex(fLastUsedFieldIndex) then
        if not SearchIndex then
          fLastUsedFieldIndex := -1;
  if fLastUsedFieldIndex = -1 then
    Result := nil
  else
    Result := GetWrappedField(DataSetFieldList.Fields[fLastUsedFieldIndex]);
end;

function TBoldDataSetWrapper.FindField(const FieldName: string): IBoldField;
var
  Field: TField;
begin
  Field := DataSet.FindField(FieldName);
  if assigned(field) then
    Result := GetWrappedField(Field)
  else
    result := nil;
end;

procedure TBoldDataSetWrapper.First;
begin
  DataSet.First;
end;

function TBoldDataSetWrapper.GetEof: Boolean;
begin
  result := DataSet.eof;
end;

function TBoldDataSetWrapper.GetFieldCount: integer;
begin
  result := DataSet.FieldCount;
end;

function TBoldDataSetWrapper.GetFieldDefs: TFieldDefs;
begin
  result := DataSet.FieldDefs;
end;

function TBoldDataSetWrapper.GetFields(Index: integer): IBoldField;
begin
  Result := GetWrappedField(DataSet.Fields[Index]);
end;

function TBoldDataSetWrapper.GetFieldValue(const FieldName: string): Variant;
begin
  result := DataSet.FieldValues[FieldName];
end;

function TBoldDataSetWrapper.GetFieldWrapperClass: TBoldFieldWrapperClass;
begin
  result := TBoldFieldWrapper;
end;

function TBoldDataSetWrapper.GetRecNo: integer;
begin
  result := Dataset.RecNo;
end;

function TBoldDataSetWrapper.GetState: TDataSetState;
begin
  result := DataSet.State;
end;

function TBoldDataSetWrapper.GetWrappedField(Field: TField): IBoldField;
begin
  // Reuse wrapper if we hold only reference
  if Assigned(fWrapper1) and (fWrapper1.RefCount =1) then
  begin
    fWrapper1.Retarget(Field);
    Result := fWrapper1AsInterface;
  end
  else if Assigned(fWrapper2) and (fWrapper2.RefCount =1) then
  begin
    fWrapper2.Retarget(Field);
    Result := fWrapper2AsInterface;
  end
  else if not Assigned(fWrapper1) then
  begin
    fWrapper1 := GetFieldWrapperClass.Create(Field, self);
    fWrapper1.GetInterface(IBoldField, fWrapper1AsInterface);
     Result := fWrapper1AsInterface;
  end
  else
  begin
    fWrapper2 := GetFieldWrapperClass.Create(Field, self);
    fWrapper2.GetInterface(IBoldField, fWrapper2AsInterface);
    Result := fWrapper2AsInterface;
  end;
end;

function TBoldDataSetWrapper.Locate(const KeyFields: string;
  const KeyValues: Variant; Options: TLocateOptions): Boolean;
begin
  result := Dataset.Locate(KeyFields, KeyValues, Options);
end;

function TBoldDataSetWrapper.MoveBy(Distance: integer): integer;
begin
  result := DataSet.MoveBy(Distance);
end;

procedure TBoldDataSetWrapper.Next;
begin
  DataSet.Next;
end;

procedure TBoldDataSetWrapper.Open;
begin
  Dataset.Open;
  fLastUsedFieldIndex := -1;
  fNamesInited := false;
end;

procedure TBoldDataSetWrapper.Post;
begin
  DataSet.Post;
end;

procedure TBoldDataSetWrapper.Reconnect;
begin
  if DatabaseWrapper.SupportsInterface(IBoldDataBase) then begin
    (DatabaseWrapper as IBoldDataBase).Reconnect;
  end;
end;

procedure TBoldDataSetWrapper.SetFieldValue(const FieldName: string;
  const Value: Variant);
begin
  DataSet.FieldValues[FieldName] := value;
end;

{ TBoldFieldWrapper }

procedure TBoldFieldWrapper.SetAsBlob(const Value: TBoldAnsiString);
begin
  Field.AsVariant := Value;
end;

constructor TBoldFieldWrapper.Create(Field: TField; DatasetWrapper: TBoldDatasetWrapper);
begin
  inherited create;
  fField := Field;
  fSavedValue := Field.Value;
  fDatasetWrapper := DatasetWrapper;
end;

function TBoldFieldWrapper.GetAsBlob: TBoldAnsiString;
begin
  Result := Field.AsAnsiString;
end;

function TBoldFieldWrapper.GetAsBoolean: Boolean;
begin
  result := Field.AsBoolean;
end;

function TBoldFieldWrapper.GetAsCurrency: Currency;
begin
  result := Field.AsCurrency;
end;

function TBoldFieldWrapper.GetAsDate: TDateTime;
begin
  Result := Trunc(GetAsDateTime);
end;

function TBoldFieldWrapper.GetAsDateTime: TDateTime;
var
  s: string;
begin
  // SQLite stores DateTime as TEXT in ISO 8601 format 'YYYY-MM-DD HH:MM:SS'
  if Field.DataType in [ftString, ftWideString, ftMemo, ftWideMemo] then
  begin
    s := Trim(Field.AsString);
    if s = '' then
      Result := 0
    else
      Result := ISO8601ToDate(s, False);  // False = return local time
  end
  else
    Result := Field.AsDateTime;
end;

function TBoldFieldWrapper.GetAsFloat: Double;
begin
  result := Field.AsFloat;
end;

function TBoldFieldWrapper.GetAsInteger: Integer;
begin
  result := Field.AsInteger;
end;

function TBoldFieldWrapper.GetAsString: String;
begin
  result := BoldSharedStringManager.GetSharedString(Field.AsString);
  if result = DatasetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker then
    result := '';
end;

function TBoldFieldWrapper.GetAsAnsiString: TBoldAnsiString;
begin
  result := BoldSharedStringManager.GetSharedAnsiString(Field.AsAnsiString);
  if String(result) = DatasetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker then
    result := '';
end;

function TBoldFieldWrapper.GetAsWideString: TBoldUnicodeString;
begin
  result := GetAsString;
end;

function TBoldFieldWrapper.GetAsTime: TDateTime;
begin
  Result := Frac(GetAsDateTime);
end;

function TBoldFieldWrapper.GetAsInt64;
begin
  Result := fField.AsLargeInt;
end;

function TBoldFieldWrapper.GetAsVariant: Variant;
begin
  result := fSavedValue;
end;

function TBoldFieldWrapper.GetField: TField;
begin
  result := fField;
end;

function TBoldFieldWrapper.GetFieldName: String;
begin
  result := Field.Fieldname;
end;

function TBoldFieldWrapper.GetIsNull: Boolean;
begin
  result := VarType(fSavedValue) = varNull;
end;

procedure TBoldFieldWrapper.ReTarget(Field: TField);
begin
  fField := Field;
  fSavedValue := Field.Value;
end;

procedure TBoldFieldWrapper.SetAsInt64(const Value: Int64);
begin
  Field.AsLargeInt := Value;
end;

procedure TBoldFieldWrapper.SetAsBoolean(const Value: Boolean);
begin
  Field.AsBoolean := Value;
end;

procedure TBoldFieldWrapper.SetAsCurrency(const Value: Currency);
begin
  Field.AsCurrency := Value;
end;

procedure TBoldFieldWrapper.SetAsDateTime(const Value: TDateTime);
begin
  // SQLite stores DateTime as TEXT in format 'YYYY-MM-DD HH:MM:SS'
  // This format is compatible with SQLite date/time functions
  if Field.DataType in [ftString, ftWideString, ftMemo, ftWideMemo] then
    Field.AsString := FormatDateTime('yyyy-mm-dd hh:nn:ss', Value)
  else
    Field.AsDateTime := Value;
end;

procedure TBoldFieldWrapper.SetAsFloat(const Value: Double);
begin
  Field.AsFloat := Value;
end;

procedure TBoldFieldWrapper.SetAsInteger(const Value: Integer);
begin
  Field.AsInteger := value;
end;

procedure TBoldFieldWrapper.SetAsString(const Value: String);
begin
  if value = '' then
    Field.AsString := DataSetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker
  else
    Field.AsString := Value;
end;

procedure TBoldFieldWrapper.SetAsAnsiString(const Value: TBoldAnsiString);
begin
  if value = '' then
    Field.AsAnsiString := TBoldAnsiString(
        DataSetWrapper.DatabaseWrapper.SQLDatabaseConfig.EmptyStringMarker)
  else
    Field.AsAnsiString := Value;
end;

procedure TBoldFieldWrapper.SetAsWideString(const Value: TBoldUnicodeString);
begin
  SetAsString(Value);
end;

procedure TBoldFieldWrapper.SetAsVariant(const Value: Variant);
begin
  Field.AsVariant := value;
  fSavedValue := Value;
end;

procedure TBoldFieldWrapper.SetAsDate(const Value: TDateTime);
begin
  // SQLite stores dates as TEXT in ISO format 'YYYY-MM-DD'
  if Field.DataType in [ftString, ftWideString, ftMemo, ftWideMemo] then
    Field.AsString := FormatDateTime('yyyy-mm-dd', Value)
  else
    Field.AsDateTime := Value;
end;

procedure TBoldFieldWrapper.SetAsTime(const Value: TDateTime);
begin
  // SQLite stores times as TEXT in ISO format 'HH:MM:SS'
  if Field.DataType in [ftString, ftWideString, ftMemo, ftWideMemo] then
    Field.AsString := FormatDateTime('hh:nn:ss', Value)
  else
    Field.AsDateTime := Value;
end;

{ TBoldDatabaseWrapper }

constructor TBoldDatabaseWrapper.Create(SQLDatabaseConfig: TBoldSQLDatabaseConfig);
begin
  inherited Create;
  fSQLDatabaseConfig := SQLDatabaseConfig;
end;

procedure TBoldDatabaseWrapper.CreateDatabase(DropExisting: boolean);
begin
// override in subclass
end;

function TBoldDatabaseWrapper.DatabaseExists: boolean;
begin
  result := false;
// override in subclass
end;

procedure TBoldDatabaseWrapper.DropDatabase;
begin
// override in subclass
end;

function TBoldDatabaseWrapper.GetExecQuery: IBoldExecQuery;
var
  aQuery: IBoldQuery;
  QueryClassName: String;
begin
  aQuery := GetQuery;
  if aQuery.QueryInterface(IBoldExecQuery, result) <> S_OK then
  begin
    QueryClassName := aQuery.Implementor.ClassName;
    ReleaseQuery(aQuery);
    raise EBoldInternal.CreateFmt('%s.GetExecQuery: %s does not implement IBoldExecQuery', [QueryClassName, classname]);
  end;
end;

function TBoldDatabaseWrapper.GetIndexDescriptions(
  const TableName: String): TBoldIndexDescriptionArray;
begin
  if SQLDatabaseConfig.IndexInfoTemplate = '' then
    Result := GetIndexDescriptionsViaTable(TableName)
  else
    Result := GetIndexDescriptionsViaQuery(TableName);
end;

function TBoldDatabaseWrapper.GetIndexDescriptionsViaQuery(
  const TableName: String): TBoldIndexDescriptionArray;
var
  DbQuery: IBoldQuery;
  CurrentIndex: integer;
  LastIndexName: string;
  SQL: string;
  vIndexField: IBoldField;
  vColumnField: IBoldField;
  vIsPrimaryField: IBoldField;
  vIsUniqueField: IBoldField;
const
  cIndexName = 'indexName';
  cColumnName = 'columnName';
  cIsPrimary = 'isPrimary';
  cisUnique = 'isUnique';
  cFieldNotFoundMessage = 'Field %s not found in IndexInfoQuery result set.';
begin
  Result := nil;
  DbQuery := GetQuery;
  lastIndexName := '';
  try
    SQL := SQLDatabaseConfig.GetIndexInfoQuery(TableName);
    DbQuery.AssignSQLText(SQL);
    DbQuery.Open;
    Assert(Assigned(DbQuery.FindField(cIndexName)), Format(cFieldNotFoundMessage, [cIndexName]));
    Assert(Assigned(DbQuery.FindField(cColumnName)), Format(cFieldNotFoundMessage, [cColumnName]));
    Assert(Assigned(DbQuery.FindField(cIsPrimary)), Format(cFieldNotFoundMessage, [cIsPrimary]));
    Assert(Assigned(DbQuery.FindField(cIsUnique)), Format(cFieldNotFoundMessage, [cIsUnique]));
    vIndexField := DbQuery.FieldByName(cIndexName);
    vColumnField := DbQuery.FieldByName(cColumnName);
    vIsPrimaryField := DbQuery.FieldByName(cIsPrimary);
    vIsUniqueField := DbQuery.FieldByName(cIsUnique);
    CurrentIndex := -1;
    // IndexName, IsPrimary, IsUnique, ColumnName
    while not DbQuery.Eof do
    begin
      if vIndexField.AsString <> LastIndexName then  // new Index
      begin
        INC(CurrentIndex);
        SetLength(Result, CurrentIndex+1);
        LastIndexName := vIndexField.AsString;
        Result[CurrentIndex].IndexName := LastIndexName;
        Result[CurrentIndex].IsPrimary := vIsPrimaryField.AsBoolean;
        Result[CurrentIndex].IsUnique := vIsUniqueField.AsBoolean;
      end;
      if Result[CurrentIndex].IndexedColumns = '' then
        Result[CurrentIndex].IndexedColumns := vColumnField.AsString
      else
        Result[CurrentIndex].IndexedColumns := Result[CurrentIndex].IndexedColumns + ';' + vColumnField.AsString;
      DbQuery.Next;
    end;
  finally
    DbQuery.Close;
    releaseQuery(DbQuery);
  end;
end;

// One row per indexed column, grouped by index and in index order. SQLite makes
// a single INTEGER PRIMARY KEY column an alias of the rowid and keeps no index
// for it, so that key is added from table_info, under the name Bold gave it in
// CREATE TABLE - as TBoldFireDACConnection does. Uses only IBoldQuery, so every
// adapter on SQLite can call it (UniDAC, Zeos).
function TBoldDatabaseWrapper.GetSQLiteIndexDescriptions(const TableName: String): TBoldIndexDescriptionArray;
const
  cIndexColumnsSQL =
    'SELECT il.name AS indexName, ii.name AS columnName, il.origin = ''pk'' AS isPrimary, il."unique" AS isUnique ' +
    'FROM pragma_index_list(:TableName) il JOIN pragma_index_info(il.name) ii ' +
    'ORDER BY il.seq, ii.seqno';
  cKeyColumnsSQL = 'SELECT name FROM pragma_table_info(:TableName) WHERE pk > 0 ORDER BY pk';
  cCreateTableSQL = 'SELECT sql FROM sqlite_master WHERE type = ''table'' AND name = :TableName COLLATE NOCASE';
  cTableName = 'TableName';
var
  Query: IBoldQuery;
  Current: integer;
  KeyColumns: string;
  ConstraintName: string;
begin
  Result := nil;
  KeyColumns := '';
  Query := GetQuery;
  try
    Query.AssignSQLText(cIndexColumnsSQL);
    Query.ParamByName(cTableName).AsString := TableName;
    Query.Open;
    Current := -1;
    while not Query.Eof do
    begin
      if (Current < 0) or (Result[Current].IndexName <> Query.FieldByName('indexName').AsString) then
      begin
        Inc(Current);
        SetLength(Result, Current + 1);
        Result[Current].IndexName := Query.FieldByName('indexName').AsString;
        Result[Current].IndexedColumns := Query.FieldByName('columnName').AsString;
        Result[Current].IsPrimary := Query.FieldByName('isPrimary').AsInteger <> 0;
        Result[Current].IsUnique := Query.FieldByName('isUnique').AsInteger <> 0;
      end
      else
        Result[Current].IndexedColumns := Result[Current].IndexedColumns + ';' + Query.FieldByName('columnName').AsString;
      Query.Next;
    end;
    Query.Close;
    for Current := 0 to High(Result) do
      if Result[Current].IsPrimary then
        Exit;

    Query.AssignSQLText(cKeyColumnsSQL);
    Query.ParamByName(cTableName).AsString := TableName;
    Query.Open;
    while not Query.Eof do
    begin
      if KeyColumns <> '' then
        KeyColumns := KeyColumns + ';';
      KeyColumns := KeyColumns + Query.FieldByName('name').AsString;
      Query.Next;
    end;
    Query.Close;
    if KeyColumns = '' then
      Exit;

    Query.AssignSQLText(cCreateTableSQL);
    Query.ParamByName(cTableName).AsString := TableName;
    Query.Open;
    // ConstraintName stays '' when CREATE TABLE names no constraint
    BoldRegExCapture(Query.FieldByName('sql').AsString, 'CONSTRAINT\s+"?(\w+)"?\s+PRIMARY\s+KEY', True, ConstraintName);
    Query.Close;
    SetLength(Result, Length(Result) + 1);
    if ConstraintName <> '' then
      Result[High(Result)].IndexName := ConstraintName
    else
      Result[High(Result)].IndexName := 'PRIMARY';
    Result[High(Result)].IndexedColumns := KeyColumns;
    Result[High(Result)].IsPrimary := True;
    Result[High(Result)].IsUnique := True;
  finally
    ReleaseQuery(Query);
  end;
end;

function TBoldDatabaseWrapper.GetIndexDescriptionsViaTable(
  const TableName: String): TBoldIndexDescriptionArray;
var
  DbTable: IBoldTable;
  I: integer;
  IndexDef: TIndexDef;
begin
  Result := nil;
  DbTable := GetTable;
  try
    DbTable.Tablename := TableName;
    DbTable.Open;
    SetLength(Result, DbTable.IndexDefs.Count);
    for I := 0 to DbTable.IndexDefs.Count - 1 do
    begin
      IndexDef := DbTable.IndexDefs[i];
      result[i].IndexName := IndexDef.Name;
      Result[i].IndexedColumns := IndexDef.Fields;
      result[i].IsPrimary := ixPrimary in IndexDef.Options;
      result[i].IsUnique := ixUnique in IndexDef.Options;
    end;
  finally
    DbTable.Close;
    releaseTable(DbTable);
  end;

end;

procedure TBoldDatabaseWrapper.ReleaseAnotherDatabaseConnection(var ADatabase: IBoldDatabase);
var
  Wrapper: TObject;
begin
  if not Assigned(ADatabase) then
    Exit;
  // The wrapper object itself - Implementor is the DAC component, which the
  // wrapper frees in its destructor when it owns it.
  Wrapper := ADatabase as TObject;
  // Nil before Free: the wrapper is not reference counted, but assigning nil
  // still calls _Release on the old pointer.
  ADatabase := nil;
  Wrapper.Free;
end;

function TBoldDatabaseWrapper.GetSQLDatabaseConfig: TBoldSQLDatabaseConfig;
begin
  result := fSQLDataBaseConfig;
end;

function TBoldDatabaseWrapper.GetWindowsLoginName: string;
begin
  Result := BoldLoginName;
end;


function BoldClientLibraryErrorText(const LibrarySetting, Detail: string): string;
var
  Setting: string;
begin
  Setting := LibrarySetting;
  if Setting = '' then
    Setting := BOLD_DATABASE_CLIENT_LIBRARY_SETTING;
  Result := Format(BOLD_DATABASE_ERROR_CLIENT_LIBRARY,
    [Format(BOLD_DATABASE_CLIENT_LIBRARY_ADVICE, [SizeOf(Pointer) * 8, Setting]), Detail]);
end;

{$IFDEF MSWINDOWS}
// The bitness of a Windows library from its PE header: 32, 64, or 0 when the
// file cannot be read as one. Loading a library of the other bitness fails with
// "not a valid Win32 application", which does not say what is wrong.
function LibraryBitness(const FileName: string): Integer;
const
  cMachineI386 = $014C;
  cMachineAMD64 = $8664;
  cPESignature = $00004550; // 'PE'#0#0
var
  Stream: TFileStream;
  PEOffset: Cardinal;
  Signature: Cardinal;
  Machine: Word;
begin
  Result := 0;
  if not FileExists(FileName) then
    Exit;
  try
    Stream := TFileStream.Create(FileName, fmOpenRead or fmShareDenyNone);
    try
      if Stream.Size < $40 then
        Exit;
      // e_lfanew, the offset of the PE header, is at $3C in the DOS header
      Stream.Position := $3C;
      Stream.ReadBuffer(PEOffset, SizeOf(PEOffset));
      if Int64(PEOffset) + 6 > Stream.Size then
        Exit;
      Stream.Position := PEOffset;
      Stream.ReadBuffer(Signature, SizeOf(Signature));
      if Signature <> cPESignature then
        Exit;
      Stream.ReadBuffer(Machine, SizeOf(Machine));
      case Machine of
        cMachineI386: Result := 32;
        cMachineAMD64: Result := 64;
      end;
    finally
      Stream.Free;
    end;
  except
    // An unreadable file has no bitness to report; the loader's reason stands
    on EStreamError do
      Result := 0;
    on EOSError do
      Result := 0;
  end;
end;
{$ENDIF}

function BoldCheckClientLibrary(const LibraryName, LibrarySetting: string): string;
var
  Reason: string;
  Detail: string;
  {$IFDEF MSWINDOWS}
  Bitness: Integer;
  {$ENDIF}
begin
  Result := '';
  if BoldTryLoadLibrary(LibraryName, Reason) then
    Exit;
  Reason := Trim(Reason);
  // dlerror names the library itself; the Windows error text does not
  if Pos(LibraryName, Reason) > 0 then
    Detail := Reason
  else
    Detail := LibraryName + ': ' + Reason;
  {$IFDEF MSWINDOWS}
  Bitness := LibraryBitness(LibraryName);
  if (Bitness <> 0) and (Bitness <> SizeOf(Pointer) * 8) then
    Detail := Detail + '; ' + Format(BOLD_DATABASE_CLIENT_LIBRARY_BITNESS,
      [LibraryName, Bitness, SizeOf(Pointer) * 8]);
  {$ENDIF}
  Result := BoldClientLibraryErrorText(LibrarySetting, Detail);
end;

function TBoldDatabaseWrapper.InternalGetDatabaseError(const aErrorType:
    TBoldDatabaseErrorType; const E: Exception; sSQL, sServer, sDatabase,
    sUserName: string; bUseWindowsAuth: Boolean;
    const sErrorDetail: string; const sLibrarySetting: string): EBoldDatabaseError;
var
  sMsg,
  sWindowsAuth,
  sDetail: string;
begin
  if sErrorDetail <> '' then
    sDetail := sErrorDetail
  else
    sDetail := Format('%s: %s', [E.ClassName, E.Message]);
  case aErrorType of
    bdetConnection: begin
      sMsg := Format(BOLD_DATABASE_ERROR_CONNECTION, [sServer]) + '(' + sDetail + ')';
      Result := EBoldDatabaseConnectionError.Create(sMsg);
    end;
    bdetSQL: begin
      sMsg := Format(BOLD_DATABASE_ERROR_SQL, [sSQL, E.Message]);
      Result := EBoldDatabaseSQLError.Create(sMsg);
    end;
    bdetUpdate: begin
      Result := EBoldDatabaseSQLError.Create(BOLD_DATABASE_ERROR_UPDATE);
    end;
    bdetDeadlock: begin
      sMsg := Format(BOLD_DATABASE_ERROR_DEADLOCK, [E.Message]);
      Result := EBoldDatabaseDeadlockError.Create(sMsg);
    end;
    bdetLogin: begin
      if bUseWindowsAuth then begin
        sWindowsAuth := BOLD_DATABASE_ERROR_LOGIN_WINDOWS_AUTH;
        sUserName := GetWindowsLoginName;
      end else begin
        sWindowsAuth := '';
      end;
      sMsg := Format(BOLD_DATABASE_ERROR_LOGIN, [sUserName, sDatabase, sServer]);
      Result := EBoldDatabaseLoginError.Create(sMsg);
    end;
    bdetClientLibrary: begin
      sMsg := BoldClientLibraryErrorText(sLibrarySetting, sDetail);
      Result := EBoldDatabaseClientLibraryError.Create(sMsg);
    end;
//    bdetError: begin
    else begin
      sMsg := Format(BOLD_DATABASE_ERROR_UNKNOWN, [sDetail]);
      Result := EBoldDatabaseError.Create(sMsg);
    end;
  end;
  result.OriginalExceptionClass := E.ClassName;
  result.OriginalExceptionMessage := E.Message;
end;

procedure TBoldDatabaseWrapper.ReleaseExecQuery(var Query: IBoldExecQuery);
var
  Query2: IBoldQuery;
begin
  if Query.QueryInterface(IBoldQuery, Query2) <> S_OK then
    raise EBoldInternal.CreateFmt('%s.ReleaseExecQuery: %s queries does not implement IBoldExecQuery', [Query.Implementor.ClassName, classname]);

  Query2 := Query as IBoldQuery;
  Query := nil;
  ReleaseQuery(Query2);
end;

function TBoldDatabaseWrapper.SupportsDefaultColumnValues: Boolean;
begin
  result := true;
end;

// Reads the table names on every call. A list kept from an earlier call
// answered False for a table created since, and a caller that then created
// the schema again was asked whether to destroy the database it had just made.
function TBoldDatabaseWrapper.TableExists(const TableName: String): Boolean;
var
  TableNames: TStringList;
begin
  TableNames := TStringList.Create;
  try
    AllTableNames('*', true, TableNames);
    result := TableNames.IndexOf(TableName) <> -1;
  finally
    TableNames.Free;
  end;
end;

{ TBoldParameterWrapper }

constructor TBoldParameterWrapper.Create(DatasetWrapper: TBoldAbstractQueryWrapper);
begin
  inherited create;
  fDatasetWrapper := DatasetWrapper;
end;

{ TBoldAbstractQueryWrapper }

procedure TBoldAbstractQueryWrapper.Clear;
begin
// to be override
end;

constructor TBoldAbstractQueryWrapper.Create(
  DatabaseWrapper: TBoldDatabaseWrapper);
begin
  inherited Create;
  fDatabaseWrapper := DatabaseWrapper;
end;

function TBoldAbstractQueryWrapper.GetImplementor: TObject;
begin
  result := self;
end;

{ TBoldBatchDataSetWrapper }

function TBoldBatchDataSetWrapper.ParamsContainBlob: Boolean;
var
  i: integer;
  Parameterized: IBoldParameterized;
begin
  result := false;
  Parameterized := self as IBoldParameterized;
  for i := 0 to Parameterized.ParamCount - 1 do
    if (Parameterized.Param[i].DataType in BlobFieldTypes) then
    begin
      result := true;
      exit;
    end;
end;

procedure TBoldBatchDataSetWrapper.ReplaceParamMarkers(sql: TStrings;
  const Source, Dest: IBoldExecQuery);
const
  Literals = ['''', '"', '`'];
var
  Name: String;
  Prefix: String;
  NewParamName: String;
  CurPos, StartPos: integer;
  PrevPos: integer;
  i: integer;
  ParamIndex, FirstParam: integer;
  Line: String;
  oldParam: IBoldParameter;
  Literal: Boolean;

  function NameDelimiter: Boolean;
  begin
    Result := CharInSet(line[CurPos], [' ', ',', ';', ')', #13, #10]);
  end;

  function IsLiteral: Boolean;
  begin
    Result := CharInSet(line[CurPos], Literals);
  end;

  function CurrentChar: Char;
  begin
    result := line[CurPos];
  end;

  procedure AddLine(const s: string);
  begin
    sb.Append(StringReplace(s, BOLDCRLF, ' ', [rfReplaceAll]));
  end;

begin
  { Parameters are copied through IBoldParameterized/IBoldParameter, never
    through the TParams view: on FireDAC IBoldParameterized.Params is a
    detached snapshot (TFDAdaptedDataSet.PSGetParams), so anything written
    into it never reaches the query that executes the batch. }
    if Source.ParamCount = 0 then
    begin
      for i := 0 to Sql.Count - 1 do
      begin
        Line := sql[i];
        AddLine(Line);
      end;
    end
    else
    begin
      if Dest.ParamCount = 0 then
      begin
        // First parameterized statement of the batch: the markers keep their
        // names, the parameters are copied as they are.
        for i := 0 to Source.ParamCount - 1 do
        begin
          OldParam := Source.Param[i];
          Dest.CreateParam(OldParam.DataType, OldParam.Name).Assign(OldParam);
        end;
        for i := 0 to Sql.Count - 1 do
        begin
          Line := sql[i];
          AddLine(Line);
        end;
      end
      else
      begin
        // Later statements: every marker is renamed P<n> with n running over
        // the whole batch, so names stay unique across the concatenated text.
        FirstParam := Dest.ParamCount;
        ParamIndex := Dest.ParamCount;
        for i := 0 to Sql.Count - 1 do
        begin
          Line := Sql[i];
          if line = '' then
            continue;
          CurPos := 1;
          PrevPos := CurPos;
          Literal := False;
          repeat
          while CharInSet(CurrentChar, LeadBytes) do Inc(CurPos, 2);
            if (CurrentChar = ':') and not Literal and (Line[CurPos+1] <> ':') then
            begin
              StartPos := CurPos;
              while (CurrentChar <> #0) and (Literal or not NameDelimiter) do
              begin
                Inc(CurPos);
                if Curpos > Length(Line) then
                  break;
              while CharInSet(CurrentChar, LeadBytes) do Inc(CurPos, 2);
                if IsLiteral then
                begin
                  Literal := not Literal;
                end;
              end;
              Name := copy(Line, StartPos+1, CurPos-(StartPos+1));
              OldParam := Source.Param[ParamIndex-FirstParam];
              Assert(OldParam.Name = Name);
              Prefix := 'P'+IntToStr(ParamIndex);
              NewParamName := prefix {+ Name};
              Dest.CreateParam(OldParam.DataType, NewParamName).Assign(OldParam);
              AddLine(Copy(Line, PrevPos, StartPos-PrevPos+1));
              PrevPos := CurPos;
              SB.Append(NewParamName);
              inc(ParamIndex);
            end
            else
              if IsLiteral then
                Literal := not Literal;
            Inc(CurPos);
          until CurPos > Length(Line);
          if PrevPos <= Length(Line) then
            AddLine(Copy(Line, PrevPos, MaxInt));
        end;
      end;
    end;
    SB.Append(DatabaseWrapper.SQLDatabaseConfig.BatchQuerySeparator);
    Dest.SQLStrings.Add(sb.ToString);
    Inc(fAccumulatedSQLLength, SB.Length + Length(Dest.SQLStrings.LineBreak));
  SB.Clear;
end;

function TBoldBatchDataSetWrapper.GetHasCachedStatements: boolean;
begin
  result := fAccumulatedSQLLength > 0;
end;

function TBoldBatchDataSetWrapper.GetSqlLength: integer;
var
  i: Integer;
  LB: string;
begin
  result := 0;
  LB := SQLStrings.LineBreak;
  for I := 0 to SQLStrings.Count - 1 do
    Inc(result, Length(SQLStrings[I]) + Length(LB));
end;

function TBoldBatchDataSetWrapper.GetAccumulatedSQL: TStrings;
begin
  result := BatchQuery.SQLStrings;
end;

function TBoldBatchDataSetWrapper.GetBatchQueryParamCount: integer;
begin
  result := 0;
  if Assigned(BatchQuery) then
    result := BatchQuery.ParamCount;
end;

procedure TBoldBatchDataSetWrapper.SetInBatch(const Value: Boolean);
begin
  if Value and not DatabaseWrapper.SQLDatabaseConfig.UseBatchQueries then
    exit;
  if FInBatch <> Value then
  begin
    FInBatch := Value;
    if Value then
    begin
      fBatchQuery := DatabaseWrapper.GetExecQuery;
      fBatchQuery.SQLStrings.BeginUpdate;
      fBatchSQLInBeginUpdate := true;
      // The batch query receives its parameters from ReplaceParamMarkers;
      // the adapter must not create or drop parameters from the SQL text.
      fBatchQuery.ParamCheck := false;
    end
    else
    begin
      if fBatchSQLInBeginUpdate then
      begin
        fBatchQuery.SQLStrings.EndUpdate;
        fBatchSQLInBeginUpdate := false;
      end;
      // The query goes back to the pool: hand it over in the state a fresh
      // query has, since TBoldMemberSQLMapper.ValueToQuery names its
      // parameters differently depending on ParamCheck.
      fBatchQuery.ClearParams;
      fBatchQuery.ParamCheck := true;
      DatabaseWrapper.ReleaseExecQuery(fBatchQuery);
    end;
  end;
end;

procedure TBoldBatchDataSetWrapper.StartSQLBatch;
begin
  // Fail before anything is accumulated: on an engine the batch code has not
  // been verified on, a concatenated command may be rejected by the server
  // or partially applied, and the error would point at SQL rather than at
  // the setting.
  if DatabaseWrapper.SQLDatabaseConfig.UseBatchQueries and
     not DatabaseWrapper.SQLDatabaseConfig.BatchQueriesVerified then
    raise EBold.CreateFmt(sBatchQueriesNotVerified,
      [GetEnumName(TypeInfo(TBoldDatabaseEngine), Ord(DatabaseWrapper.SQLDatabaseConfig.Engine))]);
  InBatch := DatabaseWrapper.SQLDatabaseConfig.UseBatchQueries;
end;

procedure TBoldBatchDataSetWrapper.BatchExecSQL;
var
  SQLDatabaseConfig: TBoldSQLDatabaseConfig;
begin
  if inBatch then
  begin
    SQLDatabaseConfig := DatabaseWrapper.SQLDatabaseConfig;
    if ParamsContainBlob
      or (fAccumulatedSQLLength + GetSqlLength +
         Length(SQLDatabaseConfig.BatchQueryBegin) + Length(SQLDatabaseConfig.BatchQueryEnd)
         >= SQLDatabaseConfig.MaxBatchQueryLength)
      or (BatchQuery.ParamCount + ParamCount >= SQLDatabaseConfig.MaxBatchQueryParams) then
      ExecuteBatch;
    ReplaceParamMarkers(SQLStrings, self as IBoldExecQuery, BatchQuery);
  end;
end;

constructor TBoldBatchDataSetWrapper.Create(
  DatabaseWrapper: TBoldDatabaseWrapper);
begin
  inherited Create(DatabaseWrapper);
  SB := TBoldStringBuilder.Create(cInitialBatchBufferSize);
end;

destructor TBoldBatchDataSetWrapper.Destroy;
begin
  if Assigned(DatabaseWrapper) and Assigned(fBatchQuery) then
    DatabaseWrapper.ReleaseExecQuery(fBatchQuery);
  FreeAndNil(SB);
  inherited;
end;

procedure TBoldBatchDataSetWrapper.EndSQLBatch;
begin
  if InBatch and HasCachedStatements then
    ExecuteBatch;
  InBatch := false;
end;

procedure TBoldBatchDataSetWrapper.FailSQLBatch;
begin
  if InBatch then
  begin
    AccumulatedSQL.Clear;
    fAccumulatedSQLLength := 0;
    // End the batch like EndSQLBatch does, so the batch query goes back to
    // the pool now instead of staying checked out - with the parameters of
    // the failed statements still attached - until the next successful save.
    InBatch := false;
  end;
end;

procedure TBoldBatchDataSetWrapper.ExecuteBatch;
begin
  if HasCachedStatements then
  begin
    fInBatch := false;
    try
      if fBatchSQLInBeginUpdate then
      begin
        if DatabaseWrapper.SQLDatabaseConfig.BatchQueryBegin <> '' then
          fBatchQuery.SQLStrings.Insert(0, DatabaseWrapper.SQLDatabaseConfig.BatchQueryBegin);
        if DatabaseWrapper.SQLDatabaseConfig.BatchQueryEnd <> '' then
          fBatchQuery.SQLStrings.Append(DatabaseWrapper.SQLDatabaseConfig.BatchQueryEnd);
        fBatchQuery.SQLStrings.EndUpdate;
        fBatchSQLInBeginUpdate := false;
        // UniDAC only binds markers it has parsed, and parses on this
        // transition; FireDAC binds the existing parameters by name and
        // ignores the flag once the SQL is assigned.
        fBatchQuery.ParamCheck := true;
      end;
      fBatchQuery.ExecSql;
    finally
      fInBatch := true;
      AccumulatedSQL.Clear;
      fAccumulatedSQLLength := 0;
      fBatchQuery.SQLStrings.BeginUpdate;
      fBatchQuery.ClearParams;
      fBatchSQLInBeginUpdate := true;
      fBatchQuery.ParamCheck := false;
    end;
  end;
end;

{$IFDEF BOLD_UnitLog}
type
  TBoldDBInterfacesUnitLog = class(TBoldBaseSqlUnitLog) end;

initialization
  UL := TBoldDBInterfacesUnitLog.Create;
{$ENDIF}

end.
