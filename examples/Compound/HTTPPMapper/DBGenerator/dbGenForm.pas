unit dbGenForm;

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls,
  FireDAC.VCLUI.Wait; // the wait cursor of a program with windows

type
  TfrmMainForm = class(TForm)
    Button1: TButton;
    procedure Button1Click(Sender: TObject);
  private
    { Private declarations }
  public
    { Public declarations }
  end;

var
  frmMainForm: TfrmMainForm;

implementation

uses dmCoreUnit, dmPersistenceUnit, DemoSQLite;

{$R *.DFM}

procedure TfrmMainForm.Button1Click(Sender: TObject);
begin
  // Asks, then empty tables again.
  if RecreateDemoDatabase(dmPersistence.BoldPersistenceHandleDB1) then
    showmessage('OK');
end;

end.
