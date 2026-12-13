{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit fModelEditorSettings;

{ The settings dialog of the standalone model editor's LCL client (#128),
  opened by File > Settings: the favorite model, a model file by its full
  path, typed or chosen with the button next to it, and whether BoldDraft
  opens it when it starts. It edits the settings the clients share
  (../Core/BoldModelEditorSettings.pas); the client saves them to
  BoldDraft.ini after OK.
  What it does with them comes from TModelEditorSettingsDialogModel
  (../Core/BoldModelEditorDialogModels.pas), and
  TModelEditorSettingsDialogBinder (../Core/BoldModelEditorDialogBinding.pas)
  copies between it and the controls; the FMX client's dialog shares both
  (#144). The form keeps its file dialog. }

interface

uses
  SysUtils,
  Classes,
  Forms,
  Controls,
  StdCtrls,
  Dialogs,
  BoldModelEditorSettings,
  BoldModelEditorDialogBinding;

type
  TfrmModelEditorSettings = class(TForm)
    lblFavorite: TLabel;
    edtFavorite: TEdit;
    btnBrowse: TButton;
    chkOpenAtStart: TCheckBox;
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

uses
  ModelEditorControlsLCL;

{$R *.lfm}

constructor TfrmModelEditorSettings.Create(AOwner: TComponent);
var
  Parts: TModelEditorSettingsDialogControls;
begin
  inherited Create(AOwner);
  Parts.FavoriteModel := TModelEditorLCLText.Create(edtFavorite);
  Parts.OpenAtStart := TModelEditorLCLCheckBox.Create(chkOpenAtStart);
  // No dark style in the LCL client yet (#147): the style stays as it is
  Parts.Style := nil;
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
    Result := Dialog.ShowModal = mrOK;
    if Result then
      Dialog.SaveSettings(ASettings);
  finally
    Dialog.Free;
  end;
end;

end.
