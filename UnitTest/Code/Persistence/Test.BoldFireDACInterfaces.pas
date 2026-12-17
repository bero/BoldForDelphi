unit Test.BoldFireDACInterfaces;

{ The FireDAC adapter's error mapping (BoldFireDACInterfaces). Delphi only, like
  the FireDAC adapter. No database: the FireDAC exception is made here and
  passed through TBoldFireDACConnection.GetDatabaseError. }

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  [Category('Persistence')]
  TTestBoldFireDACInterfaces = class
  public
    // A vendor library FireDAC cannot load was reported as "Unknown Error" (#133)
    [Test]
    procedure TestLibraryLoadFailureIsAClientLibraryError;
    // The unknown-error message kept the text but not the class of the error (#39)
    [Test]
    procedure TestUnknownErrorNamesTheOriginalClass;
    // ... and an engine error's message did not name its error code (#39)
    [Test]
    procedure TestEngineErrorNamesItsErrorCode;
  end;

implementation

uses
  SysUtils,
  BoldDefs,
  BoldFireDACInterfaces,
  BoldSQLDatabaseConfig,
  FireDAC.Comp.Client,
  FireDAC.Stan.Consts,
  FireDAC.Stan.Error;

procedure TTestBoldFireDACInterfaces.TestLibraryLoadFailureIsAClientLibraryError;
var
  FDConnection: TFDConnection;
  Config: TBoldSQLDataBaseConfig;
  BoldConnection: TBoldFireDACConnection;
  LoadError: EFDException;
  Mapped: EBoldDatabaseError;
begin
  Config := TBoldSQLDataBaseConfig.Create;
  FDConnection := TFDConnection.Create(nil);
  BoldConnection := TBoldFireDACConnection.Create(FDConnection, Config);
  LoadError := EFDException.Create(er_FD_AccCantLoadLibrary,
    'Cannot load vendor library [boldmissingclientlibrary.dll]');
  Mapped := nil;
  try
    Mapped := BoldConnection.GetDatabaseError(LoadError);
    Assert.IsTrue(Mapped is EBoldDatabaseClientLibraryError, 'mapped to ' + Mapped.ClassName);
    Assert.IsTrue(Pos(BOLD_DATABASE_CLIENT_LIBRARY_FIREDAC, Mapped.Message) > 0,
      'names the setting that can give the full path: ' + Mapped.Message);
    Assert.IsTrue(Pos(LoadError.Message, Mapped.Message) > 0, 'keeps FireDAC''s text: ' + Mapped.Message);
    Assert.AreEqual(LoadError.Message, Mapped.OriginalExceptionMessage);
  finally
    Mapped.Free;
    LoadError.Free;
    BoldConnection.Free;
    FDConnection.Free;
    Config.Free;
  end;
end;

procedure TTestBoldFireDACInterfaces.TestUnknownErrorNamesTheOriginalClass;
var
  FDConnection: TFDConnection;
  Config: TBoldSQLDataBaseConfig;
  BoldConnection: TBoldFireDACConnection;
  PlainError: Exception;
  Mapped: EBoldDatabaseError;
begin
  Config := TBoldSQLDataBaseConfig.Create;
  FDConnection := TFDConnection.Create(nil);
  BoldConnection := TBoldFireDACConnection.Create(FDConnection, Config);
  PlainError := EConvertError.Create('not a number');
  Mapped := nil;
  try
    Mapped := BoldConnection.GetDatabaseError(PlainError);
    Assert.AreEqual(EBoldDatabaseError.ClassName, Mapped.ClassName, 'an error FireDAC does not classify');
    Assert.AreEqual(Format(BOLD_DATABASE_ERROR_UNKNOWN, ['EConvertError: not a number']), Mapped.Message,
      'the message names the class of the original error');
    Assert.AreEqual('EConvertError', Mapped.OriginalExceptionClass);
  finally
    Mapped.Free;
    PlainError.Free;
    BoldConnection.Free;
    FDConnection.Free;
    Config.Free;
  end;
end;

procedure TTestBoldFireDACInterfaces.TestEngineErrorNamesItsErrorCode;
var
  FDConnection: TFDConnection;
  Config: TBoldSQLDataBaseConfig;
  BoldConnection: TBoldFireDACConnection;
  EngineError: EFDDBEngineException;
  Mapped: EBoldDatabaseError;
begin
  Config := TBoldSQLDataBaseConfig.Create;
  FDConnection := TFDConnection.Create(nil);
  BoldConnection := TBoldFireDACConnection.Create(FDConnection, Config);
  // Not er_FD_AccCantLoadLibrary: GetDatabaseError maps that one to a client
  // library error (#133). The appended error carries the engine's own code,
  // which ErrorCode reports; the exception owns it.
  EngineError := EFDDBEngineException.Create(er_FD_SQLiteGeneral, 'disk I/O error');
  EngineError.AppendError(1, 42, 'disk I/O error', '', ekOther, -1, -1);
  Mapped := nil;
  try
    Mapped := BoldConnection.GetDatabaseError(EngineError);
    Assert.AreEqual(EBoldDatabaseError.ClassName, Mapped.ClassName, 'an engine error FireDAC does not classify');
    Assert.AreEqual(Format(BOLD_DATABASE_ERROR_UNKNOWN, ['EFDDBEngineException 42: disk I/O error']), Mapped.Message,
      'the message names the class and the error code of the engine error');
  finally
    Mapped.Free;
    EngineError.Free;
    BoldConnection.Free;
    FDConnection.Free;
    Config.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestBoldFireDACInterfaces);

end.
