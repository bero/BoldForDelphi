{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit fModelEditorSettings;

{ The settings dialog of the standalone model editor's LCL client (#128),
  opened by File > Settings: the favorite model, a model file by its full
  path, typed or chosen with the button next to it, and whether BoldDraft
  opens it when it starts. It edits the settings the clients share
  (../Core/BoldModelEditorSettings.pas); the client saves them to
  BoldDraft.ini after OK. }

interface

uses
  SysUtils,
  Classes,
  Forms,
  Controls,
  StdCtrls,
  Dialogs,
  BoldModelEditorSettings;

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
    FCurrentModel: string;
  public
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

{$R *.lfm}

procedure TfrmModelEditorSettings.LoadSettings(ASettings: TModelEditorSettings; const ACurrentModel: string);
begin
  FCurrentModel := ACurrentModel;
  edtFavorite.Text := ASettings.FavoriteModel;
  chkOpenAtStart.Checked := ASettings.OpenFavoriteAtStart;
end;

procedure TfrmModelEditorSettings.SaveSettings(ASettings: TModelEditorSettings);
var
  FileName: string;
begin
  FileName := Trim(edtFavorite.Text);
  if FileName <> '' then
    FileName := ExpandFileName(FileName);
  ASettings.FavoriteModel := FileName;
  ASettings.OpenFavoriteAtStart := chkOpenAtStart.Checked;
end;

procedure TfrmModelEditorSettings.btnBrowseClick(Sender: TObject);
var
  Folder, FileName: string;
begin
  // A folder pasted into the box is where the dialog starts
  ModelEditorBrowseStart(edtFavorite.Text, FCurrentModel, Folder, FileName);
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
