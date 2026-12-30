program FirstApplication;

uses
  Vcl.Forms,
  MainDataModule in 'MainDataModule.pas' {DataModule1: TDataModule},
  uMain in 'uMain.pas' {Form1},
  BusinessClasses in 'BusinessClasses.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TDataModule1, DataModule1);
  Application.CreateForm(TForm1, Form1);
  Application.Run;
end.
