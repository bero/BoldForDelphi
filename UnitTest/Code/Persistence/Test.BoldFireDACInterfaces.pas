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

initialization
  TDUnitX.RegisterTestFixture(TTestBoldFireDACInterfaces);

end.
