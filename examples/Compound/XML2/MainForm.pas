unit MainForm;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  BoldSubscription, BoldHandles, BoldRootedHandles, BoldAbstractListHandle,
  BoldCursorHandle, BoldListHandle, ExtCtrls, BoldNavigatorDefs,
  BoldNavigator, StdCtrls, Grids, BoldGrid, BoldActions, ActnList,
  BoldHandleAction, BoldEdit,
  BoldExpressionHandle,
  BoldDerivedHandle,
  BoldElements,
  BoldReferenceHandle,
  BoldCheckBox,
  BoldAFPPluggable,
  BoldImage,
  BoldDBActions;

type
  TfrmMain = class(TForm)
    blhAllCompany: TBoldListHandle;
    blhAllPerson: TBoldListHandle;
    grdCompany: TBoldGrid;
    grdPerson: TBoldGrid;
    Label1: TLabel;
    Label2: TLabel;
    BoldNavigator1: TBoldNavigator;
    BoldNavigator2: TBoldNavigator;
    ActionList1: TActionList;
    Button1: TButton;
    Button2: TButton;
    BoldActivateSystemAction1: TBoldActivateSystemAction;
    BoldUpdateDBAction1: TBoldUpdateDBAction;
    blhCompanyOffices: TBoldListHandle;
    BoldGrid1: TBoldGrid;
    BoldNavigator3: TBoldNavigator;
    Label3: TLabel;
    GroupBox1: TGroupBox;
    BoldEdit1: TBoldEdit;
    BoldEdit2: TBoldEdit;
    BoldEdit3: TBoldEdit;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    btnAddAddress: TButton;
    AddAddressAction: TAction;
    BoldEdit4: TBoldEdit;
    Label7: TLabel;
    BoldEdit5: TBoldEdit;
    BoldEdit6: TBoldEdit;
    Label8: TLabel;
    Label9: TLabel;
    behAddress: TBoldExpressionHandle;
    Label10: TLabel;
    blhDepartments: TBoldListHandle;
    BoldGrid2: TBoldGrid;
    BoldNavigator4: TBoldNavigator;
    Label11: TLabel;
    blhEmployees: TBoldListHandle;
    grdEmployees: TBoldGrid;
    BoldPlaceableAFP1: TBoldPlaceableAFP;
    biLogo: TBoldImage;
    Label12: TLabel;
    Button3: TButton;
    LoadLogFromFile: TAction;
    dlgSelectFile: TOpenDialog;
    Button5: TButton;
    Button6: TButton;
    blhFiltered: TBoldListHandle;
    BoldGrid3: TBoldGrid;
    blhSearchPerson: TBoldListHandle;
    BoldGrid4: TBoldGrid;
    actCreateDB: TAction;
    actCompaniesAsHTML: TAction;
    actPersonsAsHTML: TAction;
    btnCompaniesAsHTML: TButton;
    btnPersonsAsHTML: TButton;
    procedure actCreateDBExecute(Sender: TObject);
    procedure actCreateDBUpdate(Sender: TObject);
    procedure actCompaniesAsHTMLExecute(Sender: TObject);
    procedure actPersonsAsHTMLExecute(Sender: TObject);
    procedure actAsHTMLUpdate(Sender: TObject);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure AddAddressActionExecute(Sender: TObject);
    procedure AddAddressActionUpdate(Sender: TObject);
    procedure LoadLogFromFileExecute(Sender: TObject);
    procedure Button6Click(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  frmMain: TfrmMain;

implementation

uses
  MainDataModule,
  OrgChartClasses,
  OrgChartHTML,
  DemoSQLite;

{$R *.DFM}

procedure TfrmMain.AddAddressActionExecute(Sender: TObject);
var
  CurOffice: TOffice;
begin
  CurOffice := blhCompanyOffices.CurrentBoldObject as TOffice;
  if Assigned(CurOffice) and not Assigned(CurOffice.address) then
    CurOffice.address := TAddress.Create(dmMain.OrgChartSystem.System);
end;

procedure TfrmMain.AddAddressActionUpdate(Sender: TObject);
begin
  AddAddressAction.Enabled := dmMain.OrgChartSystem.Active;
end;

procedure TfrmMain.LoadLogFromFileExecute(Sender: TObject);
begin
  if Assigned(blhAllCompany.CurrentBoldObject) then
  begin
    dlgSelectFile.Execute;
    biLogo.LoadFromFile(dlgSelectFile.FileName);
  end;
end;

procedure TfrmMain.Button6Click(Sender: TObject);
begin
  dmMain.GenerateData;
end;

// Create DB: asks, then empty tables again.
procedure TfrmMain.actCreateDBExecute(Sender: TObject);
begin
  RecreateDemoDatabase(dmMain.BoldPersistenceHandleDB1);
end;

procedure TfrmMain.actCreateDBUpdate(Sender: TObject);
begin
  actCreateDB.Enabled := not dmMain.OrgChartSystem.Active;
end;

// The two lists as the web page of the example showed them: exported to XML
// by TBoldXMLExporter, turned into HTML by the style sheets in the XSL
// folder, and opened in the browser.
procedure TfrmMain.actCompaniesAsHTMLExecute(Sender: TObject);
begin
  ShowObjectsAsHTML(dmMain.BoldManipulator1, blhAllCompany.ObjectList, 'Company',
    ['Person', 'Office', 'Address', 'Employment', 'Department', 'Description']);
end;

procedure TfrmMain.actPersonsAsHTMLExecute(Sender: TObject);
begin
  ShowObjectsAsHTML(dmMain.BoldManipulator1, blhAllPerson.ObjectList, 'Person',
    ['Company', 'Office', 'Address', 'Employment', 'Department', 'Description']);
end;

procedure TfrmMain.actAsHTMLUpdate(Sender: TObject);
begin
  (Sender as TAction).Enabled := dmMain.OrgChartSystem.Active;
end;

// Closing a system that holds unsaved objects raises, so ask first
procedure TfrmMain.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  CanClose := True;
  if dmMain.OrgChartSystem.Active and dmMain.OrgChartSystem.System.BoldDirty then
    case MessageDlg('There are unsaved objects. Save them before closing?',
      mtConfirmation, [mbYes, mbNo, mbCancel], 0) of
      mrYes: dmMain.OrgChartSystem.UpdateDatabase;
      mrNo: dmMain.OrgChartSystem.System.Discard;
    else
      CanClose := False;
    end;
end;

end.
