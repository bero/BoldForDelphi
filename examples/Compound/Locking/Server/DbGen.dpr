program DbGen;

uses
  Forms,
  BoldEnvironmentVCL,
  DbGenForm in 'DbGenForm.pas' {frmDBGen},
  ModelDM in '..\Common\ModelDM.pas' {dmModel: TDataModule},
  DemoSQLite in '..\..\..\Shared\DemoSQLite.pas';

{$R *.RES}

begin
  Application.Initialize;
  Application.CreateForm(TdmModel, dmModel);
  Application.CreateForm(TfrmDBGen, frmDBGen);
  Application.Run;
end.
