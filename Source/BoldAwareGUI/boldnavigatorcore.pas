unit BoldNavigatorCore;

{ The part of a Bold navigator that does not depend on a GUI framework
  (#146): on a list handle, which of its buttons can be clicked and what a
  click does, as in the VCL TBoldNavigator. A navigator of a framework only
  shows the buttons and passes their clicks on: TBoldNavigatorFMX an FMX one,
  a later LCL navigator (#141) an LCL one. No VCL, FMX or LCL unit is used,
  so it is in Bold.lpk and both test suites test it without a form.

  The buttons are those of the VCL navigator, with the same names, in an
  enumeration of their own: the VCL one is in a VCL unit (BoldNavigatorDefs).

  The navigator follows its handle through a list follower, as the VCL one
  does. OnChanged tells the GUI part that the handle's list or its current
  element changed, so that it asks again which buttons can be clicked
  (CanClick).

  - Insert adds a new element to the handle's MutableList and makes it the
    current one. With a Grid that shows the same handle it goes through the
    grid's Append instead, so the new row stays in place and visible until it
    is left, also when the grid sorts or filters (#140).
  - Delete does what the delete mode says, as in the VCL navigator. dmDefault
    deletes the object when the list is the system's (an allInstances), and
    removes it from the list otherwise; removing from a link role's list
    deletes the link object, removing from another role's list unlinks the
    object. dmRemoveFromList, dmDelete and dmUnlinkAllAndDelete force one way.
    When the object is to be deleted (dmDelete, by choice or by default), the
    button can only be clicked when the object can be deleted (CanDelete).
    The list that decides is the one before the handle's comparer and filter,
    so a grid that sorts or filters through the handle changes nothing.
  - Move up and Move down move the current element in the handle's list, and
    it stays the current one.
  - With ConfirmDelete, Delete asks first, through OnConfirm, with the
    question for what it is going to do: DeleteQuestion, UnlinkQuestion or
    RemoveQuestion, formatted with the element's type (%0:s), the element
    (%1:s) and the role (%2:s). Without OnConfirm nothing is asked. }

interface

uses
  Classes,
  BoldElements,
  BoldSystem,
  BoldSystemRT,
  BoldControlPack,
  BoldStringControlPack,
  BoldListListControlPack,
  BoldListHandleFollower,
  BoldAbstractListHandle,
  BoldGridCore;

type
  TBoldNavigatorCore = class;

  TBoldNavigatorButton = (nbFirst, nbPrior, nbNext, nbLast, nbInsert, nbDelete, nbMoveUp, nbMoveDown);
  TBoldNavigatorButtons = set of TBoldNavigatorButton;
  TBoldNavigatorDeleteMode = (dmDefault, dmRemoveFromList, dmDelete, dmUnlinkAllAndDelete);

  { AConfirmed starts False: only a handler that sets it lets the delete go on }
  TBoldNavigatorConfirmEvent = procedure(Sender: TBoldNavigatorCore; const AQuestion: string;
    var AConfirmed: Boolean) of object;

  TBoldNavigatorCore = class
  private
    fElementController: TBoldStringFollowerController;
    fListController: TBoldListAsFollowerListController;
    fHandleFollower: TBoldListHandleFollower;
    fGrid: TBoldGridCore;
    fDeleteMode: TBoldNavigatorDeleteMode;
    fConfirmDelete: Boolean;
    fDeleteQuestion: string;
    fUnlinkQuestion: string;
    fRemoveQuestion: string;
    fOnChanged: TNotifyEvent;
    fOnConfirm: TBoldNavigatorConfirmEvent;
    function GetBoldHandle: TBoldAbstractListHandle;
    procedure SetBoldHandle(Value: TBoldAbstractListHandle);
    procedure SetGrid(Value: TBoldGridCore);
    procedure SetDeleteMode(Value: TBoldNavigatorDeleteMode);
    procedure _BeforeMakeUptoDate(Follower: TBoldFollower);
    procedure _AfterMakeUptoDate(Follower: TBoldFollower);
    procedure Changed;
    function CurrentObject: TBoldObject;
    function DecidingList: TBoldObjectList;
    function RoleOfList: TBoldRoleRTInfo;
    function InsertsThroughGrid: Boolean;
    function Confirmed: Boolean;
    procedure Insert;
    procedure Delete;
    procedure MoveCurrent(ADelta: Integer);
  public
    constructor Create(AOwningComponent: TComponent);
    destructor Destroy; override;
    function CanClick(AButton: TBoldNavigatorButton): Boolean;
    { Does what the button does; False when it cannot be clicked or the delete
      was not confirmed }
    function Click(AButton: TBoldNavigatorButton): Boolean;
    { What Delete does with the current element }
    function EffectiveDeleteMode: TBoldNavigatorDeleteMode;
    { The question Delete asks for the current element; '' without one }
    function DeleteQuestionText: string;
    class function ButtonHint(AButton: TBoldNavigatorButton): string;
    property BoldHandle: TBoldAbstractListHandle read GetBoldHandle write SetBoldHandle;
    { Not owned. The framework's navigator takes it away when the grid goes. }
    property Grid: TBoldGridCore read fGrid write SetGrid;
    property BoldDeleteMode: TBoldNavigatorDeleteMode read fDeleteMode write SetDeleteMode;
    property ConfirmDelete: Boolean read fConfirmDelete write fConfirmDelete;
    property DeleteQuestion: string read fDeleteQuestion write fDeleteQuestion;
    property UnlinkQuestion: string read fUnlinkQuestion write fUnlinkQuestion;
    property RemoveQuestion: string read fRemoveQuestion write fRemoveQuestion;
    property OnChanged: TNotifyEvent read fOnChanged write fOnChanged;
    property OnConfirm: TBoldNavigatorConfirmEvent read fOnConfirm write fOnConfirm;
  end;

const
  cBoldNavigatorDefaultButtons = [nbFirst, nbPrior, nbNext, nbLast, nbInsert, nbDelete];

resourcestring
  sBoldNavigatorDeleteQuestion = 'Delete "%1:s"?';
  sBoldNavigatorUnlinkQuestion = 'Unlink "%1:s" from "%2:s"?';
  sBoldNavigatorRemoveQuestion = 'Remove "%1:s" from the list?';

implementation

uses
  SysUtils,
  BoldDefs,
  BoldGuiResourceStrings;

{ TBoldNavigatorCore }

constructor TBoldNavigatorCore.Create(AOwningComponent: TComponent);
begin
  inherited Create;
  fElementController := TBoldStringFollowerController.Create(AOwningComponent);
  fListController := TBoldListAsFollowerListController.Create(AOwningComponent, fElementController);
  fListController.BeforeMakeUptoDate := _BeforeMakeUptoDate;
  fListController.AfterMakeUptoDate := _AfterMakeUptoDate;
  fHandleFollower := TBoldListHandleFollower.Create(AOwningComponent, fListController);
  fConfirmDelete := True;
  fDeleteQuestion := sBoldNavigatorDeleteQuestion;
  fUnlinkQuestion := sBoldNavigatorUnlinkQuestion;
  fRemoveQuestion := sBoldNavigatorRemoveQuestion;
end;

destructor TBoldNavigatorCore.Destroy;
begin
  FreeAndNil(fHandleFollower);
  FreeAndNil(fListController);
  FreeAndNil(fElementController);
  inherited;
end;

function TBoldNavigatorCore.GetBoldHandle: TBoldAbstractListHandle;
begin
  Result := fHandleFollower.BoldHandle;
end;

procedure TBoldNavigatorCore.SetBoldHandle(Value: TBoldAbstractListHandle);
begin
  if Value = BoldHandle then
    Exit;
  fHandleFollower.BoldHandle := Value;
  Changed;
end;

procedure TBoldNavigatorCore.SetGrid(Value: TBoldGridCore);
begin
  if Value = fGrid then
    Exit;
  fGrid := Value;
  Changed;
end;

procedure TBoldNavigatorCore.SetDeleteMode(Value: TBoldNavigatorDeleteMode);
begin
  if Value = fDeleteMode then
    Exit;
  fDeleteMode := Value;
  Changed;
end;

procedure TBoldNavigatorCore._BeforeMakeUptoDate(Follower: TBoldFollower);
begin
  // Only the current element's row is followed, as in the VCL navigator
  if Assigned(BoldHandle) then
    fListController.SetActiveRange(Follower, BoldHandle.CurrentIndex, BoldHandle.CurrentIndex);
end;

procedure TBoldNavigatorCore._AfterMakeUptoDate(Follower: TBoldFollower);
begin
  Changed;
end;

procedure TBoldNavigatorCore.Changed;
begin
  if Assigned(fOnChanged) then
    fOnChanged(Self);
end;

function TBoldNavigatorCore.CurrentObject: TBoldObject;
var
  Element: TBoldElement;
begin
  Result := nil;
  if not Assigned(BoldHandle) then
    Exit;
  Element := BoldHandle.CurrentElement;
  if Element is TBoldObject then
    Result := TBoldObject(Element);
end;

{ The list that decides the delete mode: before the handle's comparer and
  filter, which make a copy that belongs to neither the system nor a role }
function TBoldNavigatorCore.DecidingList: TBoldObjectList;
begin
  Result := nil;
  if not Assigned(BoldHandle) then
    Exit;
  Result := BoldHandle.MutableObjectList;
  if not Assigned(Result) then
    Result := BoldHandle.ObjectList;
end;

function TBoldNavigatorCore.RoleOfList: TBoldRoleRTInfo;
var
  List: TBoldObjectList;
begin
  Result := nil;
  List := DecidingList;
  if Assigned(List) and (List.BoldMemberRTInfo is TBoldRoleRTInfo) then
    Result := TBoldRoleRTInfo(List.BoldMemberRTInfo);
end;

function TBoldNavigatorCore.EffectiveDeleteMode: TBoldNavigatorDeleteMode;
var
  List: TBoldObjectList;
  Role: TBoldRoleRTInfo;
begin
  Result := fDeleteMode;
  if Result = dmDefault then
  begin
    List := DecidingList;
    if Assigned(List) and (List.OwningElement is TBoldSystem) then
      Result := dmDelete
    else
      Result := dmRemoveFromList;
  end;
  if Result = dmRemoveFromList then
  begin
    Role := RoleOfList;
    if Assigned(Role) and (Role.RoleType = rtLinkRole) then
      Result := dmDelete;
  end;
end;

function TBoldNavigatorCore.DeleteQuestionText: string;
var
  Element: TBoldElement;
  Role: TBoldRoleRTInfo;
  TypeName: string;
  RoleName: string;
  Pattern: string;
begin
  Result := '';
  if not Assigned(BoldHandle) then
    Exit;
  Element := BoldHandle.CurrentElement;
  if not Assigned(Element) then
    Exit;
  if Assigned(Element.BoldType) then
    TypeName := Element.BoldType.ExpressionName
  else
    TypeName := Element.ClassName;
  Role := RoleOfList;
  if Assigned(Role) then
    RoleName := Role.ExpressionName
  else
    RoleName := '';
  if EffectiveDeleteMode <> dmRemoveFromList then
    Pattern := fDeleteQuestion
  else if Assigned(Role) then
    Pattern := fUnlinkQuestion
  else
    Pattern := fRemoveQuestion;
  Result := Format(Pattern, [TypeName, Element.AsString, RoleName]);
end;

function TBoldNavigatorCore.InsertsThroughGrid: Boolean;
begin
  Result := Assigned(fGrid) and (fGrid.BoldHandle = BoldHandle);
end;

function TBoldNavigatorCore.CanClick(AButton: TBoldNavigatorButton): Boolean;
var
  Handle: TBoldAbstractListHandle;
  Mutable: TBoldList;
  Obj: TBoldObject;
begin
  Result := False;
  Handle := BoldHandle;
  if not Assigned(Handle) then
    Exit;
  case AButton of
    nbFirst, nbPrior:
      Result := Handle.HasPrior;
    nbNext, nbLast:
      Result := Handle.HasNext;
    nbInsert:
      if InsertsThroughGrid then
        Result := fGrid.CanAppend
      else
      begin
        Mutable := Handle.MutableList;
        Result := Assigned(Mutable) and Mutable.CanCreateNew;
      end;
    nbDelete:
    begin
      Obj := CurrentObject;
      Result := Assigned(Obj) and ((EffectiveDeleteMode <> dmDelete) or Obj.CanDelete);
    end;
    nbMoveUp:
      Result := (CurrentObject <> nil) and Handle.List.CanMove(Handle.CurrentIndex, Handle.CurrentIndex - 1);
    nbMoveDown:
      Result := (CurrentObject <> nil) and Handle.List.CanMove(Handle.CurrentIndex, Handle.CurrentIndex + 1);
  end;
end;

function TBoldNavigatorCore.Click(AButton: TBoldNavigatorButton): Boolean;
begin
  Result := CanClick(AButton);
  if not Result then
    Exit;
  case AButton of
    nbFirst:
      BoldHandle.First;
    nbPrior:
      BoldHandle.Prior;
    nbNext:
      BoldHandle.Next;
    nbLast:
      BoldHandle.Last;
    nbInsert:
      Insert;
    nbDelete:
    begin
      Result := Confirmed;
      if Result then
        Delete;
    end;
    nbMoveUp:
      MoveCurrent(-1);
    nbMoveDown:
      MoveCurrent(1);
  end;
end;

function TBoldNavigatorCore.Confirmed: Boolean;
begin
  Result := True;
  if fConfirmDelete and Assigned(fOnConfirm) then
  begin
    Result := False;
    fOnConfirm(Self, DeleteQuestionText, Result);
  end;
end;

procedure TBoldNavigatorCore.Insert;
var
  NewElement: TBoldElement;
begin
  if InsertsThroughGrid then
    fGrid.Append
  else
  begin
    NewElement := BoldHandle.MutableList.AddNew;
    BoldHandle.CurrentIndex := BoldHandle.List.IndexOf(NewElement);
  end;
end;

procedure TBoldNavigatorCore.Delete;
var
  Mode: TBoldNavigatorDeleteMode;
  Obj: TBoldObject;
begin
  Mode := EffectiveDeleteMode;
  if Mode = dmRemoveFromList then
    BoldHandle.RemoveCurrentElement
  else
  begin
    Obj := CurrentObject;
    Obj.BoldSystem.StartTransaction;
    try
      if Mode = dmUnlinkAllAndDelete then
        Obj.UnLinkAll;
      Obj.Delete;
      Obj.BoldSystem.CommitTransaction;
    except
      Obj.BoldSystem.RollBackTransaction;
      raise;
    end;
  end;
end;

procedure TBoldNavigatorCore.MoveCurrent(ADelta: Integer);
var
  Element: TBoldElement;
  Index: Integer;
begin
  Element := BoldHandle.CurrentElement;
  Index := BoldHandle.CurrentIndex;
  BoldHandle.List.Move(Index, Index + ADelta);
  BoldHandle.CurrentIndex := BoldHandle.List.IndexOf(Element);
end;

class function TBoldNavigatorCore.ButtonHint(AButton: TBoldNavigatorButton): string;
begin
  case AButton of
    nbFirst: Result := SNavHintFirst;
    nbPrior: Result := SNavHintPrior;
    nbNext: Result := SNavHintNext;
    nbLast: Result := SNavHintLast;
    nbInsert: Result := SNavHintNew;
    nbDelete: Result := SNavHintDelete;
    nbMoveUp: Result := SNavHintMoveUp;
    nbMoveDown: Result := SNavHintMoveDown;
  else
    Result := '';
  end;
end;

end.
