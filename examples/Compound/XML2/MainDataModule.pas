unit MainDataModule;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Forms,
  BoldHandles,
  BoldSystemHandle,
  BoldAbstractModel,
  BoldModel,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldSubscription,
  BoldHandle,
  BoldElements,
  BoldManipulators,
  BoldAbstractDatabaseAdapter,
  BoldAbstractPersistenceHandleDB, DB, BoldDatabaseAdapterFireDAC,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TdmMain = class(TDataModule)
    OrgChartSystem: TBoldSystemHandle;
    SystemTypeInfo: TBoldSystemTypeInfoHandle;
    BoldManipulator1: TBoldManipulator;
    OrgchartModel: TBoldModel;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    procedure DataModuleCreate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
    procedure GenerateData;
  end;

var
  dmMain: TdmMain;

implementation

uses
  Types,
  Graphics,
  OrgChartClasses,
  BoldAttributes,
  BoldUtils,
  DemoSQLite;

{$R *.DFM}

{ TdmMain }

procedure TdmMain.GenerateData;
var
  aCompany: TCompany;
  anOffice: TOffice;
  aDepartment: TDepartment;
  aPerson: TPerson;

  procedure DrawLogo(theCompany: TCompany);
  var
    Bitmap: TBitmap;
    Stream: TMemoryStream;
  begin
    Bitmap := TBitmap.Create;
    Stream := TMemoryStream.Create;
    try
      Bitmap.SetSize(120, 110);
      Bitmap.Canvas.Brush.Color := clNavy;
      Bitmap.Canvas.FillRect(Rect(0, 0, 120, 110));
      Bitmap.Canvas.Font.Color := clWhite;
      Bitmap.Canvas.Font.Size := 24;
      Bitmap.Canvas.Font.Style := [fsBold];
      Bitmap.Canvas.TextOut(20, 35, 'Bold');
      Bitmap.SaveToStream(Stream);
      Stream.Position := 0;
      theCompany.M_Logo.LoadFromStream(Stream);
    finally
      Stream.Free;
      Bitmap.Free;
    end;
  end;

  function CreateDepartment(theName: string): TDepartment;
  begin
    Result := TDepartment.Create(OrgChartSystem.System);
    Result.Name := theName;
    Result.Office := anOffice;
  end;

  function CreatePerson(theFirstName, theLastName: string): TPerson;
  begin
    Result := TPerson.Create(OrgChartSystem.System);
    Result.FirstName := theFirstName;
    Result.LastName := theLastName;
    Result.Employer.Add(aCompany);
  end;

begin
  if not (OrgChartSystem.Active) then
    Exit;
  aCompany := TCompany.Create(OrgChartSystem.System);
  aCompany.CompanyName := 'BoldSoft MDE';
  // The logo does not allow null in the model, and a company without one
  // cannot be saved (see the README), so the example draws one
  if FileExists('Bold.bmp') then
    aCompany.M_Logo.LoadFromFile('bold.bmp')
  else
    DrawLogo(aCompany);
  anOffice := TOffice.Create(OrgChartSystem.System);
  aCompany.Offices.Add(anOffice);
  anOffice.Name := 'BoldSoft Sweden';
  anOffice.EstablishedDate := EncodeDate(1998, 04, 08);
  anOffice.phone := '+46-(0)8-545 182 40';
  anOffice.fax := '+46-(0)8-545 182 41';
  anOffice.Email := 'info@borland.com';
  anOffice.address := TAddress.Create(OrgChartSystem.System);
  anOffice.address.street := 'Drakens Gränd 8';
  anOffice.address.city := 'Stockholm';
  anOffice.address.country := 'Sweden';
  anOffice.address.postcode := '111 30';

  aDepartment := CreateDepartment('R&D');
  aPerson := CreatePerson('Mary', 'Ananian');
  aPerson.Employment[0].Department := aDepartment;
  aPerson.Employment[0].Title := 'Developer';

  aPerson := CreatePerson('Isabel', 'Jemio');
  aPerson.Employment[0].Department := aDepartment;
  aPerson.Employment[0].Title := 'Developer';

  aDepartment := CreateDepartment('Sales');
  aPerson := CreatePerson('Dan', 'Nygren');
  aPerson.Employment[0].Department := aDepartment;
  aPerson.Employment[0].Title := 'Account Manager';

  aDepartment := CreateDepartment('Management');
  aPerson := CreatePerson('Henrik', 'Jondell');
  aPerson.Employment[0].Department := aDepartment;
  aPerson.Employment[0].Title := 'CEO';
end;

// The database is a SQLite file next to the program, named after it. It gets
// Bold's tables here when it is new, so Open system works at the first start.
procedure TdmMain.DataModuleCreate(Sender: TObject);
begin
  UseDemoDatabase(BoldPersistenceHandleDB1);
end;

end.
