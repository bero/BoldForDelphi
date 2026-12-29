program BoldModelEditor;

{ Bold's VCL model editor (TBoldModelEditFrm) as an ordinary program, to debug the
  editor, its plugins and the database evolutor without the Delphi IDE.

  Usage: BoldModelEditor [model.bld]
  Without a file it opens Model.bld next to the project. The database is an SQLite
  file with the model's name, in the model's folder.

  The define NO_OTA leaves out the parts of the plugins that need the IDE. }

uses
  Vcl.Forms,
  BoldCodePlugins,
  BoldModelOCLValidatorPlugIn,
  BoldDbPlugins,
  BoldSaveAndGeneratePlugin,
  BoldGeneratorTemplatesDelphi, // the templates the code generators use
  ModelSource in 'ModelSource.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  // The first form the application creates is its main form: the model editor
  OpenModelEditor(Application, ModelFileFromCommandLine);
  Application.Run;
end.
