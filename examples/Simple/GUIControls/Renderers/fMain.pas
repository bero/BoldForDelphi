unit fMain;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Graphics,
  Forms,
  Dialogs,
  StdCtrls,
  ExtCtrls,
  ActnList,
  Grids,
  BoldElements,
  BoldHandle,
  BoldHandles,
  BoldSystemHandle,
  BoldRootedHandles,
  BoldAbstractListHandle,
  BoldCursorHandle,
  BoldListHandle,
  BoldPersistenceHandle,
  BoldPersistenceHandleDB,
  BoldModel,
  BoldControlPack,
  BoldStringControlPack,
  BoldSubscription,
  BoldGrid,
  BoldNavigator,
  BoldEdit,
  BoldHandleAction,
  BoldActions,
  BoldDBActions,
  BoldAbstractModel,
  BoldNavigatorDefs, DB, BoldAbstractDatabaseAdapter,
  BoldDatabaseAdapterFireDAC, BoldAbstractPersistenceHandleDB,
  ComCtrls, BoldTrackBar, BoldExpressionHandle,
  BoldLabel, BoldReferenceHandle,
  FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Error, FireDAC.UI.Intf,
  FireDAC.Phys.Intf, FireDAC.Stan.Def, FireDAC.Stan.Pool, FireDAC.Stan.Async,
  FireDAC.Phys, FireDAC.VCLUI.Wait, FireDAC.Comp.Client;

type
  TForm1 = class(TForm)
    BoldModel1: TBoldModel;
    BoldSystemHandle1: TBoldSystemHandle;
    BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle;
    blhPerson: TBoldListHandle;
    BoldGrid1: TBoldGrid;
    bsrSalaryLevel: TBoldAsStringRenderer;
    BoldNavigator1: TBoldNavigator;
    bsrFullName: TBoldAsStringRenderer;
    lblSalaryBreakPoint: TLabel;
    ActionList1: TActionList;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    actCreateDB: TAction;
    Button1: TButton;
    Button2: TButton;
    BoldPersistenceHandleDB1: TBoldPersistenceHandleDB;
    BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC;
    FDConnection1: TFDConnection;
    BoldTrackBar1: TBoldTrackBar;
    Label1: TLabel;
    BoldTrackBar2: TBoldTrackBar;
    BoldLabel1: TBoldLabel;
    brhGlobals: TBoldReferenceHandle;
    procedure bsrSalaryLevelSetColor(aFollower: TBoldFollower;
      var AColor: TColor);
    procedure bsrSalaryLevelSubscribe(aFollower: TBoldFollower;
      Subscriber: TBoldSubscriber);
    function bsrFullNameGetAsString(aFollower: TBoldFollower): String;
    procedure bsrFullNameSetAsString(aFollower: TBoldFollower;
      const NewValue: String);
    procedure bsrFullNameSubscribe(aFollower: TBoldFollower;
      Subscriber: TBoldSubscriber);
    function bsrFullNameMayModify(aFollower: TBoldFollower): Boolean;
    procedure FormCreate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure BoldActivateSystemAction1SystemOpened(Sender: TObject);
    procedure actCreateDBExecute(Sender: TObject);
    procedure actCreateDBUpdate(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  Form1: TForm1;

implementation

uses
  DemoSQLite,
  RendererExampleClasses;

{$R *.DFM}

// If Salary is less than BreakPoint, set color to silver.
procedure TForm1.bsrSalaryLevelSetColor(aFollower: TBoldFollower;
  var AColor: TColor);
begin
  if assigned(aFollower.Element) then
    if (aFollower.Element as TPerson).Salary < (brhGlobals.value as TGlobals).SalaryBreakPoint then
      aColor := clSilver;
end;

procedure TForm1.bsrSalaryLevelSubscribe(aFollower: TBoldFollower;
  Subscriber: TBoldSubscriber);
begin
  // subscribe to changes in the salary
  aFollower.Element.SubscribeToExpression('salary', Subscriber, False);
  // Subscribe to changes in BreakPoint value.
  BoldSystemHandle1.System.SubscribeToExpression('Globals.allInstances->first.salaryBreakPoint', Subscriber, False);
end;

// Assemble a FullName from First and Last.
function TForm1.bsrFullNameGetAsString(aFollower: TBoldFollower): String;
begin
  Result := '';
  if Assigned(aFollower.Element) then
  begin
    with aFollower.Element as TPerson do
    begin
      if FirstName <> '' then
        Result := FirstName
      else
        Result := '<FirstName>';
      if LastName <> '' then
        Result := Result + ' ' + LastName
      else
        Result := Result + ' <LastName>';
    end;
  end;
end;

// Break the FullName at the space and set Firstname and LastName.
procedure TForm1.bsrFullNameSetAsString(aFollower: TBoldFollower;
  const NewValue: String);
begin
  with aFollower.Element as TPerson do
  begin
    FirstName := Copy(NewValue, 0, (Pos(' ', NewValue) -1));
    LastName  := Copy(NewValue, Pos(' ', NewValue), (Length(NewValue) -
                     Pos(' ', NewValue) +1));
  end;
end;

// Subscribe to changes in FirstName and LastName values.
procedure TForm1.bsrFullNameSubscribe(aFollower: TBoldFollower;
  Subscriber: TBoldSubscriber);
begin
  with aFollower.Element as TPerson do
  begin
    SubscribeToExpression('firstName', Subscriber, False);
    SubscribeToExpression('lastName', Subscriber, False);
  end;
end;

// Check if its OK to change FirstName and LastName.
function TForm1.bsrFullNameMayModify(aFollower: TBoldFollower): Boolean;
begin
  with aFollower.Element as TPerson do
  begin
    result := EvaluateExpressionAsDirectElement('firstName').ObserverMayModify(aFollower.Subscriber);
    result := result and EvaluateExpressionAsDirectElement('lastName').ObserverMayModify(aFollower.Subscriber);
  end;
end;

// Set size of form before show.
procedure TForm1.FormCreate(Sender: TObject);
begin
  // A SQLite file next to the program, with Bold's tables when it is new.
  UseDemoDatabase(BoldPersistenceHandleDB1);
  // The controls end at 582 x 289; 10 pixels more to the right and bottom
  // border. AutoSize would leave none.
  ClientWidth := 592;
  ClientHeight := 299;
end;

// Give the user the opportunity to save changes before close.
procedure TForm1.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := True;
  if BoldSystemHandle1.Active then
    if BoldSystemHandle1.System.DirtyObjects.Count > 0 then
      case MessageDlg( 'There are dirty objects. save them before exit?', mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
        mrYes: BoldSystemHandle1.System.UpdateDatabase;
        mrNo: BoldSystemHandle1.System.Discard;
        mrCancel: CanClose := False;
      end;
end;

procedure TForm1.BoldActivateSystemAction1SystemOpened(Sender: TObject);
var
  Globals: TGlobals;
begin
  if BoldSystemhandle1.System.ClassByExpressionName['Globals'].Count > 0 then
    Globals :=BoldSystemhandle1.System.ClassByExpressionName['Globals'][0] as TGlobals
  else
    Globals := TGlobals.Create(BoldSystemHandle1.System);
  brhGlobals.Value := Globals;
end;

// Create DB: asks, then empty tables again.
procedure TForm1.actCreateDBExecute(Sender: TObject);
begin
  RecreateDemoDatabase(BoldPersistenceHandleDB1);
end;

procedure TForm1.actCreateDBUpdate(Sender: TObject);
begin
  actCreateDB.Enabled := not BoldSystemHandle1.Active;
end;

end.


