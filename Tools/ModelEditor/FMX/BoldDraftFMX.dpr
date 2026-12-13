program BoldDraftFMX;

{ BoldDraft, Bold's standalone model editor (#128), its FMX client: open a Bold model
  (.bld), edit its classes and their attributes, save it and generate the
  business classes. The FireMonkey twin of ../LCL/BoldDraftLCL.lpr; both
  are built on the data module in ../Core. See ../README.md.

  Usage: BoldDraftFMX [--typenames=form] [model.bld]
  Opens the model file when one is named; without one, the favorite model
  of File > Settings when it is to be opened at start. --typenames: generate
  code with the type names of the TBoldTypeNameHandle on that form (.dfm,
  .lfm, .fmx), as File > Type names from form does.

  Usage: BoldDraftFMX --selftest --typenames=form model.bld
  The self-test expects the form of the CustomAttributes example
  (examples/Simple/ObjectSpace/CustomAttributes/MainForm.dfm) and the
  Invoicing model. Shows no window. Opens the model, checks that the grids show the classes
  and the attributes of the selected class, that the commands add, delete,
  save and generate and that the consistency check lists a finding that
  selects its class, writes the checks to BoldDraftFMX.selftest.txt
  next to the program and exits with the number of failed checks. The model
  file itself is not changed: the self-test saves and generates into a
  temporary folder. }

uses
  {$IFDEF BOLD_STACKER}
  Stacker, // the optional stack-trace provider (#130), first so that its hooks are in place
  {$ENDIF}
  System.StartUpCopy,
  BoldExceptionLogFMX, // exceptions to BoldDraftFMX.log with their call stacks (#130)
  BoldStyleFMX, // on Linux FmxLinux's GNOME style, with a blue selection as on Windows
  System.SysUtils,
  FMX.Forms,
  BoldModelDocument in '..\Core\BoldModelDocument.pas',
  BoldModelEditorData in '..\Core\BoldModelEditorData.pas' {dmModelEditor: TDataModule},
  BoldModelEditorSettings in '..\Core\BoldModelEditorSettings.pas',
  BoldModelEditorCommands in '..\Core\BoldModelEditorCommands.pas',
  BoldModelEditorDialogModels in '..\Core\BoldModelEditorDialogModels.pas',
  BoldModelEditorDialogBinding in '..\Core\BoldModelEditorDialogBinding.pas',
  BoldModelEditorClient in '..\Core\BoldModelEditorClient.pas',
  BoldModelEditorStyleColors in '..\Core\BoldModelEditorStyleColors.pas',
  BoldModelEditorIcons in '..\Core\BoldModelEditorIcons.pas',
  fModelEditorMain in 'fModelEditorMain.pas' {frmModelEditorMain},
  fModelEditorClass in 'fModelEditorClass.pas' {frmModelEditorClass},
  fModelEditorAttribute in 'fModelEditorAttribute.pas' {frmModelEditorAttribute},
  fModelEditorAssociation in 'fModelEditorAssociation.pas' {frmModelEditorAssociation},
  fModelEditorMethod in 'fModelEditorMethod.pas' {frmModelEditorMethod},
  ModelEditorAutoCompleteFMX in 'ModelEditorAutoCompleteFMX.pas',
  ModelEditorControlsFMX in 'ModelEditorControlsFMX.pas',
  ModelEditorStyleFMX in 'ModelEditorStyleFMX.pas',
  ModelEditorSidebarFMX in 'ModelEditorSidebarFMX.pas',
  fModelEditorSettings in 'fModelEditorSettings.pas' {frmModelEditorSettings};

// The resource file the build makes from the project: on Windows it holds
// the manifest, whose dependency on the common controls version 6 the hints
// need (FMX shows them as native tooltips there)
{$R *.res}
// The resources of the project's RcItems: the dark style, AquaGraphite from
// the builder's Delphi (#147, ModelEditorStyleFMX). Without this line the
// build still succeeds, with a program that has no dark style
{$R *.dres}

begin
  Application.Initialize;
  Application.CreateForm(TfrmModelEditorMain, frmModelEditorMain);
  if IsSelfTestRun then
  begin
    StartSelfTestLog;
    try
      // FMX creates the forms in Run; the self-test creates them without it
      Application.RealCreateForms;
      ExitCode := frmModelEditorMain.RunSelfTest;
    except
      // Raised outside FMX's message handling, so Application.OnException
      // never sees it: without this the RTL reports it and exits with 1
      on E: Exception do
      begin
        SelfTestTrace('EXCEPTION ' + E.ClassName + ': ' + E.Message);
        ExitCode := 100;
      end;
    end;
    // Application.Run registers the exit procedure that frees the forms
    // before the units are finalized. Without Run, FMX frees them in its own
    // finalization, after Bold's units, and the shutdown crashes; so now
    FreeAndNil(frmModelEditorMain);
  end
  else
    Application.Run;
end.
