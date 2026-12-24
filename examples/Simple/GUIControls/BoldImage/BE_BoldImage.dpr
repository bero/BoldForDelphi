program BE_BoldImage;

{%File 'ImageDemoClasses_Interface.inc'}

uses
  Forms,
  fMain in 'fMain.pas' {frmMain},
  fViewStretch in 'fViewStretch.pas' {frmStretch},
  fViewClipboardFmt in 'fViewClipboardFmt.pas' {frmViewClipboardFmt},
  fViewAutoSize in 'fViewAutoSize.pas' {frmImageViewer},
  ImageDemoClasses in 'ImageDemoClasses.pas',
  DemoSQLite in '..\..\..\Shared\DemoSQLite.pas';

{$R *.RES}

begin
  Application.Initialize;
  Application.Title := 'Bold Image Viewer Demo - VCL';
  Application.CreateForm(TfrmMain, frmMain);
  Application.Run;
end.
