program OrgChart;

{%File 'OrgChartClasses.inc'}

uses
  Forms,
  MainForm in 'MainForm.pas' {frmMain},
  OrgChartClasses in 'OrgChartClasses.pas',
  MainDataModule in 'MainDataModule.pas' {dmMain: TDataModule},
  BoldXMLExportInterfaces in 'XMLExporter\BoldXMLExportInterfaces.pas',
  BoldXMLExporter in 'XMLExporter\BoldXMLExporter.pas',
  BoldXMLExportAdapters in 'XMLExporter\BoldXMLExportAdapters.pas',
  OrgChartHTML in 'OrgChartHTML.pas',
  DemoSQLite in '..\..\Shared\DemoSQLite.pas';

{$R *.RES}

begin
  Application.Initialize;
  Application.CreateForm(TdmMain, dmMain);
  Application.CreateForm(TfrmMain, frmMain);
  Application.Run;
end.
