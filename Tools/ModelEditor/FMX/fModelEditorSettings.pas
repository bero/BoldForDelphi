unit fModelEditorSettings;

{ The settings dialog of the standalone model editor's FMX client (#128),
  the FireMonkey twin of ../LCL/fModelEditorSettings.pas, opened by
  File > Settings: the favorite model, a model file by its full path, typed
  or chosen with the button next to it, whether BoldDraft opens it when it
  starts, and the style, light or dark (#147; the LCL client has no dark
  style yet). It edits the settings the clients share
  (../Core/BoldModelEditorSettings.pas); the client saves them to
  BoldDraft.ini after OK.
  What it does with them comes from TModelEditorSettingsDialogModel
  (../Core/BoldModelEditorDialogModels.pas), and
  TModelEditorSettingsDialogBinder (../Core/BoldModelEditorDialogBinding.pas)
  copies between it and the controls; the LCL client's dialog shares both
  (#144). The form keeps its file dialog. The client applies the style
  after OK (ModelEditorStyleFMX). }

interface

uses
  System.SysUtils,
  System.Classes,
  System.UITypes,
  FMX.Types,
  FMX.Controls,
  FMX.Forms,
  FMX.StdCtrls,
  FMX.Edit,
  FMX.Dialogs,
  FMX.Controls.Presentation,
  BoldModelEditorSettings,
  BoldModelEditorDialogBinding;

type
  TfrmModelEditorSettings = class(TForm)
    lblFavorite: TLabel;
    edtFavorite: TEdit;
    btnBrowse: TButton;
    chkOpenAtStart: TCheckBox;
    lblStyle: TLabel;
    rbStyleLight: TRadioButton;
    rbStyleDark: TRadioButton;
    btnOK: TButton;
    btnCancel: TButton;
    dlgFavorite: TOpenDialog;
    procedure btnBrowseClick(Sender: TObject);
  private
    FBinder: TModelEditorSettingsDialogBinder;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { The button's file dialog starts at the folder or the file in the box,
      typed or pasted, or at ACurrentModel, the model file that is open
      (empty for none), while the box is empty (ModelEditorBrowseStart) }
    procedure LoadSettings(ASettings: TModelEditorSettings; const ACurrentModel: string);
    { The favorite model as a full path, empty for none }
    procedure SaveSettings(ASettings: TModelEditorSettings);
  end;

{ Shows the dialog with ASettings; True with the changed settings when the
  user presses OK. The caller saves them. }
function EditModelEditorSettings(ASettings: TModelEditorSettings; const ACurrentModel: string): Boolean;

implementation

{$R *.fmx}

uses
  ModelEditorControlsFMX;

constructor TfrmModelEditorSettings.Create(AOwner: TComponent);
var
  Parts: TModelEditorSettingsDialogControls;
begin
  inherited Create(AOwner);
  Parts.FavoriteModel := TModelEditorFMXText.Create(edtFavorite);
  Parts.OpenAtStart := TModelEditorFMXCheckBox.Create(chkOpenAtStart);
  // One button per style, in the order of TModelEditorStyle
  Parts.Style := TModelEditorFMXRadioButtons.Create([rbStyleLight, rbStyleDark]);
  FBinder := TModelEditorSettingsDialogBinder.Create(Parts);
end;

destructor TfrmModelEditorSettings.Destroy;
begin
  FreeAndNil(FBinder);
  inherited;
end;

procedure TfrmModelEditorSettings.LoadSettings(ASettings: TModelEditorSettings; const ACurrentModel: string);
begin
  FBinder.Load(ASettings, ACurrentModel);
end;

procedure TfrmModelEditorSettings.SaveSettings(ASettings: TModelEditorSettings);
begin
  FBinder.SaveTo(ASettings);
end;

procedure TfrmModelEditorSettings.btnBrowseClick(Sender: TObject);
var
  Folder, FileName: string;
begin
  FBinder.BrowseStart(Folder, FileName);
  dlgFavorite.InitialDir := Folder;
  dlgFavorite.FileName := FileName;
  if dlgFavorite.Execute then
    edtFavorite.Text := dlgFavorite.FileName;
end;

function EditModelEditorSettings(ASettings: TModelEditorSettings; const ACurrentModel: string): Boolean;
var
  Dialog: TfrmModelEditorSettings;
begin
  Dialog := TfrmModelEditorSettings.Create(nil);
  try
    Dialog.LoadSettings(ASettings, ACurrentModel);
    Result := Dialog.ShowModal = mrOk;
    if Result then
      Dialog.SaveSettings(ASettings);
  finally
    Dialog.Free;
  end;
end;

end.
