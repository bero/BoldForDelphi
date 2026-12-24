program DBGen;

uses
  Forms,
  BoldEnvironmentVCL,
  dmCoreUnit in 'Common\dmCoreUnit.pas' {dmCore: TDataModule},
  dmPersistenceUnit in 'Common\dmPersistenceUnit.pas' {dmPersistence: TDataModule},
  dbGenForm in 'DBGenerator\dbGenForm.pas' {frmMainForm},
  DemoSQLite in '..\..\Shared\DemoSQLite.pas';

{$R *.RES}

begin
  Application.Initialize;
  Application.CreateForm(TdmCore, dmCore);
  Application.CreateForm(TdmPersistence, dmPersistence);
  Application.CreateForm(TfrmMainForm, frmMainForm);
  Application.Run;
end.
