{ Global compiler directives }
{$include bold.inc}
unit BoldNavigatorFMX;

{ A Bold navigator for FireMonkey (#146): buttons that move through the
  elements of a list handle, insert, delete and move them, as the VCL
  TBoldNavigator does. Which buttons can be clicked and what a click does
  come from a TBoldNavigatorCore, the part of a Bold navigator that does not
  depend on a GUI framework, shared with the LCL navigator of #141. This
  unit only shows the buttons and passes their clicks on.

  The buttons are FMX corner buttons, drawn by the form's style as FMX's own
  TBindNavigator draws its buttons, each with a glyph in the colour of the
  style's button text. VisibleButtons says which of them show; they share
  the navigator's width. A button is enabled while the core says it can be
  clicked, and the core says when to ask again.

  With Grid set to a TBoldGridFMX on the same handle, Insert goes through
  the grid, so that the new row stays in place, also in a sorted or filtered
  grid.

  Before Delete, with ConfirmDelete, the core's question is asked through
  OnConfirmDelete when a form gives one, otherwise with FMX's dialog
  service. OnClick comes after a button has done what it does. }

interface

uses
  System.Classes,
  FMX.Types,
  FMX.Controls,
  FMX.Layouts,
  FMX.StdCtrls,
  FMX.Objects,
  BoldAbstractListHandle,
  BoldNavigatorCore,
  BoldGridFMX;

type
  TBoldNavigatorFMX = class;

  TBoldNavigatorClickEvent = procedure(Sender: TObject; Button: TBoldNavigatorButton) of object;
  { AConfirmed starts False: only a handler that sets it lets the delete go on }
  TBoldNavigatorConfirmDeleteEvent = procedure(Sender: TObject; const AQuestion: string;
    var AConfirmed: Boolean) of object;

  { A button of the navigator. The navigator makes them; they are not stored
    in a form file. }
  TBoldNavigatorButtonFMX = class(TCornerButton)
  private
    fKind: TBoldNavigatorButton;
    fGlyph: TPath;
  protected
    procedure ApplyStyle; override;
    function GetDefaultStyleLookupName: string; override;
  public
    constructor CreateKind(AOwner: TComponent; AKind: TBoldNavigatorButton);
    property Kind: TBoldNavigatorButton read fKind;
    property Glyph: TPath read fGlyph;
  end;

  TBoldNavigatorFMX = class(TLayout)
  private
    fCore: TBoldNavigatorCore;
    fButtons: array[TBoldNavigatorButton] of TBoldNavigatorButtonFMX;
    fVisibleButtons: TBoldNavigatorButtons;
    fGrid: TBoldGridFMX;
    fOnClick: TBoldNavigatorClickEvent;
    fOnConfirmDelete: TBoldNavigatorConfirmDeleteEvent;
    function GetBoldHandle: TBoldAbstractListHandle;
    procedure SetBoldHandle(Value: TBoldAbstractListHandle);
    procedure SetGrid(Value: TBoldGridFMX);
    procedure SetVisibleButtons(Value: TBoldNavigatorButtons);
    function GetButton(AKind: TBoldNavigatorButton): TBoldNavigatorButtonFMX;
    function GetBoldDeleteMode: TBoldNavigatorDeleteMode;
    procedure SetBoldDeleteMode(Value: TBoldNavigatorDeleteMode);
    function GetConfirmDelete: Boolean;
    procedure SetConfirmDelete(Value: Boolean);
    function GetDeleteQuestion: string;
    procedure SetDeleteQuestion(const Value: string);
    function GetUnlinkQuestion: string;
    procedure SetUnlinkQuestion(const Value: string);
    function GetRemoveQuestion: string;
    procedure SetRemoveQuestion(const Value: string);
    function IsDeleteQuestionStored: Boolean;
    function IsUnlinkQuestionStored: Boolean;
    function IsRemoveQuestionStored: Boolean;
    procedure CoreChanged(Sender: TObject);
    procedure CoreConfirm(Sender: TBoldNavigatorCore; const AQuestion: string; var AConfirmed: Boolean);
    procedure ButtonClicked(Sender: TObject);
    procedure Arrange;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure Resize; override;
    procedure Loaded; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    { Does what the button does, as a click on it; nothing when it cannot be
      clicked }
    procedure BtnClick(AButton: TBoldNavigatorButton);
    { Enables each visible button when the core says it can be clicked }
    procedure UpdateButtons;
    property Buttons[AKind: TBoldNavigatorButton]: TBoldNavigatorButtonFMX read GetButton;
    property Core: TBoldNavigatorCore read fCore;
  published
    property BoldHandle: TBoldAbstractListHandle read GetBoldHandle write SetBoldHandle;
    property Grid: TBoldGridFMX read fGrid write SetGrid;
    property VisibleButtons: TBoldNavigatorButtons read fVisibleButtons write SetVisibleButtons
      default [nbFirst, nbPrior, nbNext, nbLast, nbInsert, nbDelete];
    property BoldDeleteMode: TBoldNavigatorDeleteMode read GetBoldDeleteMode write SetBoldDeleteMode default dmDefault;
    property ConfirmDelete: Boolean read GetConfirmDelete write SetConfirmDelete default True;
    property DeleteQuestion: string read GetDeleteQuestion write SetDeleteQuestion stored IsDeleteQuestionStored;
    property UnlinkQuestion: string read GetUnlinkQuestion write SetUnlinkQuestion stored IsUnlinkQuestionStored;
    property RemoveQuestion: string read GetRemoveQuestion write SetRemoveQuestion stored IsRemoveQuestionStored;
    property OnClick: TBoldNavigatorClickEvent read fOnClick write fOnClick;
    property OnConfirmDelete: TBoldNavigatorConfirmDeleteEvent read fOnConfirmDelete write fOnConfirmDelete;
  end;

implementation

uses
  System.SysUtils,
  System.UITypes,
  FMX.Graphics,
  FMX.DialogService.Sync;

const
  { The glyphs, in a box of 20 by 20; each is scaled to fit its button's
    glyph }
  cGlyphs: array[TBoldNavigatorButton] of string = (
    'M 2,2 L 5,2 L 5,18 L 2,18 Z M 18,2 L 18,18 L 6,10 Z',      // first: a bar and a triangle to the left
    'M 16,2 L 16,18 L 4,10 Z',                                  // prior: a triangle to the left
    'M 4,2 L 4,18 L 16,10 Z',                                   // next: a triangle to the right
    'M 2,2 L 2,18 L 14,10 Z M 15,2 L 18,2 L 18,18 L 15,18 Z',   // last: a triangle to the right and a bar
    'M 8,2 L 12,2 L 12,8 L 18,8 L 18,12 L 12,12 L 12,18 L 8,18 L 8,12 L 2,12 L 2,8 L 8,8 Z', // insert: a plus
    'M 2,8 L 18,8 L 18,12 L 2,12 Z',                            // delete: a minus
    'M 2,15 L 18,15 L 10,4 Z',                                  // move up: a triangle up
    'M 2,5 L 18,5 L 10,16 Z');                                  // move down: a triangle down

  cGlyphSize = 16;

{ TBoldNavigatorButtonFMX }

constructor TBoldNavigatorButtonFMX.CreateKind(AOwner: TComponent; AKind: TBoldNavigatorButton);
begin
  inherited Create(AOwner);
  fKind := AKind;
  CanFocus := False;
  Locked := True;
  Stored := False;
  Hint := TBoldNavigatorCore.ButtonHint(AKind);
  ShowHint := True;
  fGlyph := TPath.Create(Self);
  fGlyph.Parent := Self;
  fGlyph.Width := cGlyphSize;
  fGlyph.Height := cGlyphSize;
  fGlyph.Align := TAlignLayout.Center;
  fGlyph.HitTest := False;
  fGlyph.Locked := True;
  fGlyph.Stored := False;
  fGlyph.WrapMode := TPathWrapMode.Fit;
  fGlyph.Stroke.Kind := TBrushKind.None;
  fGlyph.Data.Data := cGlyphs[AKind];
end;

function TBoldNavigatorButtonFMX.GetDefaultStyleLookupName: string;
begin
  Result := 'cornerbuttonstyle';
end;

procedure TBoldNavigatorButtonFMX.ApplyStyle;
begin
  inherited;
  // The glyph in the colour the style gives a button's text
  fGlyph.Fill.Color := ResultingTextSettings.FontColor;
end;

{ TBoldNavigatorFMX }

constructor TBoldNavigatorFMX.Create(AOwner: TComponent);
var
  Kind: TBoldNavigatorButton;
begin
  inherited Create(AOwner);
  fCore := TBoldNavigatorCore.Create(Self);
  fCore.OnChanged := CoreChanged;
  fCore.OnConfirm := CoreConfirm;
  fVisibleButtons := cBoldNavigatorDefaultButtons;
  for Kind := Low(TBoldNavigatorButton) to High(TBoldNavigatorButton) do
  begin
    fButtons[Kind] := TBoldNavigatorButtonFMX.CreateKind(Self, Kind);
    fButtons[Kind].Parent := Self;
    fButtons[Kind].OnClick := ButtonClicked;
  end;
  SetBounds(Position.X, Position.Y, 240, 25);
  Arrange;
  UpdateButtons;
end;

destructor TBoldNavigatorFMX.Destroy;
begin
  // The core's follower goes before the buttons it would update
  FreeAndNil(fCore);
  inherited;
end;

function TBoldNavigatorFMX.GetBoldHandle: TBoldAbstractListHandle;
begin
  Result := fCore.BoldHandle;
end;

procedure TBoldNavigatorFMX.SetBoldHandle(Value: TBoldAbstractListHandle);
begin
  fCore.BoldHandle := Value;
end;

procedure TBoldNavigatorFMX.SetGrid(Value: TBoldGridFMX);
begin
  if Value = fGrid then
    Exit;
  if Assigned(fGrid) then
    fGrid.RemoveFreeNotification(Self);
  fGrid := Value;
  if Assigned(fGrid) then
  begin
    fGrid.FreeNotification(Self);
    fCore.Grid := fGrid.Core;
  end
  else
    fCore.Grid := nil;
end;

procedure TBoldNavigatorFMX.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if (Operation = opRemove) and (AComponent = fGrid) then
  begin
    fGrid := nil;
    if Assigned(fCore) then
      fCore.Grid := nil;
  end;
end;

procedure TBoldNavigatorFMX.SetVisibleButtons(Value: TBoldNavigatorButtons);
begin
  if Value = fVisibleButtons then
    Exit;
  fVisibleButtons := Value;
  Arrange;
  UpdateButtons;
end;

function TBoldNavigatorFMX.GetButton(AKind: TBoldNavigatorButton): TBoldNavigatorButtonFMX;
begin
  Result := fButtons[AKind];
end;

function TBoldNavigatorFMX.GetBoldDeleteMode: TBoldNavigatorDeleteMode;
begin
  Result := fCore.BoldDeleteMode;
end;

procedure TBoldNavigatorFMX.SetBoldDeleteMode(Value: TBoldNavigatorDeleteMode);
begin
  fCore.BoldDeleteMode := Value;
end;

function TBoldNavigatorFMX.GetConfirmDelete: Boolean;
begin
  Result := fCore.ConfirmDelete;
end;

procedure TBoldNavigatorFMX.SetConfirmDelete(Value: Boolean);
begin
  fCore.ConfirmDelete := Value;
end;

function TBoldNavigatorFMX.GetDeleteQuestion: string;
begin
  Result := fCore.DeleteQuestion;
end;

procedure TBoldNavigatorFMX.SetDeleteQuestion(const Value: string);
begin
  fCore.DeleteQuestion := Value;
end;

function TBoldNavigatorFMX.GetUnlinkQuestion: string;
begin
  Result := fCore.UnlinkQuestion;
end;

procedure TBoldNavigatorFMX.SetUnlinkQuestion(const Value: string);
begin
  fCore.UnlinkQuestion := Value;
end;

function TBoldNavigatorFMX.GetRemoveQuestion: string;
begin
  Result := fCore.RemoveQuestion;
end;

procedure TBoldNavigatorFMX.SetRemoveQuestion(const Value: string);
begin
  fCore.RemoveQuestion := Value;
end;

function TBoldNavigatorFMX.IsDeleteQuestionStored: Boolean;
begin
  Result := fCore.DeleteQuestion <> sBoldNavigatorDeleteQuestion;
end;

function TBoldNavigatorFMX.IsUnlinkQuestionStored: Boolean;
begin
  Result := fCore.UnlinkQuestion <> sBoldNavigatorUnlinkQuestion;
end;

function TBoldNavigatorFMX.IsRemoveQuestionStored: Boolean;
begin
  Result := fCore.RemoveQuestion <> sBoldNavigatorRemoveQuestion;
end;

procedure TBoldNavigatorFMX.CoreChanged(Sender: TObject);
begin
  UpdateButtons;
end;

procedure TBoldNavigatorFMX.CoreConfirm(Sender: TBoldNavigatorCore; const AQuestion: string;
  var AConfirmed: Boolean);
begin
  if Assigned(fOnConfirmDelete) then
    fOnConfirmDelete(Self, AQuestion, AConfirmed)
  else
    AConfirmed := TDialogServiceSync.MessageDialog(AQuestion, TMsgDlgType.mtConfirmation,
      [TMsgDlgBtn.mbOK, TMsgDlgBtn.mbCancel], TMsgDlgBtn.mbOK, 0) = mrOk;
end;

procedure TBoldNavigatorFMX.ButtonClicked(Sender: TObject);
begin
  BtnClick((Sender as TBoldNavigatorButtonFMX).Kind);
end;

procedure TBoldNavigatorFMX.BtnClick(AButton: TBoldNavigatorButton);
begin
  if not fCore.Click(AButton) then
    Exit;
  UpdateButtons;
  if Assigned(fOnClick) then
    fOnClick(Self, AButton);
end;

procedure TBoldNavigatorFMX.UpdateButtons;
var
  Kind: TBoldNavigatorButton;
begin
  if not Assigned(fCore) then
    Exit;
  for Kind := Low(TBoldNavigatorButton) to High(TBoldNavigatorButton) do
    // At design time the buttons show as they look, without data
    fButtons[Kind].Enabled := (csDesigning in ComponentState) or
      ((Kind in fVisibleButtons) and fCore.CanClick(Kind));
end;

{ The visible buttons share the width, in the order of TBoldNavigatorButton }
procedure TBoldNavigatorFMX.Arrange;
var
  Kind: TBoldNavigatorButton;
  Count: Integer;
  ButtonWidth: Single;
  X: Single;
begin
  // Resize comes already from the inherited constructor
  if not Assigned(fButtons[High(TBoldNavigatorButton)]) then
    Exit;
  Count := 0;
  for Kind := Low(TBoldNavigatorButton) to High(TBoldNavigatorButton) do
    if Kind in fVisibleButtons then
      Inc(Count);
  if Count > 0 then
    ButtonWidth := Width / Count
  else
    ButtonWidth := 0;
  X := 0;
  for Kind := Low(TBoldNavigatorButton) to High(TBoldNavigatorButton) do
  begin
    fButtons[Kind].Visible := Kind in fVisibleButtons;
    if fButtons[Kind].Visible then
    begin
      fButtons[Kind].SetBounds(X, 0, ButtonWidth, Height);
      X := X + ButtonWidth;
    end;
  end;
end;

procedure TBoldNavigatorFMX.Resize;
begin
  inherited;
  Arrange;
end;

procedure TBoldNavigatorFMX.Loaded;
begin
  inherited;
  Arrange;
  UpdateButtons;
end;

end.
