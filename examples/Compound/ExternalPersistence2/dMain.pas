
/////////////////////////////////////////////////////////
//                                                     //
//              Bold for Delphi                        //
//          This source code is distributed            //
//              as part of the examples.               //
//    Copyright (c) 2002 BoldSoft AB, Sweden           //
//                                                     //
/////////////////////////////////////////////////////////

unit dMain;

{$Include bold.inc}

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  ActnList,
  Db,
  BoldId,
  BoldDefs,
  BoldMeta,
  BoldDefaultId,
  BoldUtils,
  BoldStringId,
  BoldActions,
  BoldHandleAction,
  BoldDBActions,
  BoldSubscription,
  BoldHandles,
  BoldHandle,
  BoldAbstractModel,
  BoldModel,
  BoldSystemHandle,
  BoldValueInterfaces,
  BoldValueSpaceInterfaces,
  BoldPersistenceHandle,
  BoldPersistenceHandlePassthrough,
  BoldPersistenceHandlePTWithModel,
  BoldAbstractExternalPersistenceHandle,
  BoldAbstractPartiallyExternalPH,
  BoldExternalPersistenceSupport,
  BoldPersistenceHandleDB,
  BoldAFPPluggable,
  BoldAbstractDatabaseAdapter,
  BoldDatabaseAdapterFireDAC,
  BoldAbstractPersistenceHandleDB, BoldExternalPersistenceHandleSQL,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TdmMain = class(TDataModule)
    bstiMain: TBoldSystemTypeInfoHandle;
    bshMain: TBoldSystemHandle;
    bmMain: TBoldModel;
    BoldPlaceableAFP1: TBoldPlaceableAFP;
    ActionList1: TActionList;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    BoldUpdateDBAction1: TBoldUpdateDBAction;
    bephEmployee: TBoldExternalPersistenceHandleSQL;
    bphBold: TBoldPersistenceHandleDB;
    dbaBold: TBoldDatabaseAdapterFireDAC;
    FDBold: TFDConnection;
    FDEmployee: TFDConnection;
    dbaEmployee: TBoldDatabaseAdapterFireDAC;
    actCreateDB: TAction;
    procedure DataModuleCreate(Sender: TObject);
    procedure actCreateDBExecute(Sender: TObject);
    procedure actCreateDBUpdate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  dmMain: TdmMain;

implementation

uses
  {$IFDEF BOLD_DELPHI6_OR_LATER}
  Variants,
  {$ENDIF}
  BoldSQLDatabaseConfig,
  DemoSQLite,
  DemoLegacyData,
  BusinessClasses_PersistenceInterfaces;

{$R *.DFM}

{ TdMain }

// Two SQLite files next to the program. LegacyData.db is the database Bold
// does not own: six plain tables with a few rows, made by DemoLegacyData at
// the first start. The other one, named after the program, is Bold's own and
// gets Bold's tables here when it is new.
procedure TdmMain.DataModuleCreate(Sender: TObject);
begin
  UseLegacyDatabase(FDEmployee);
  // The engine is set here and not in the form file, as in DemoSQLite
  dbaEmployee.DatabaseEngine := dbeGenericANSISQL92;
  UseDemoDatabase(bphBold);
end;

// Create DB: asks, then empties Bold's own database. The legacy database is
// not touched.
procedure TdmMain.actCreateDBExecute(Sender: TObject);
begin
  RecreateDemoDatabase(bphBold);
end;

procedure TdmMain.actCreateDBUpdate(Sender: TObject);
begin
  actCreateDB.Enabled := not bshMain.Active;
end;



end.
