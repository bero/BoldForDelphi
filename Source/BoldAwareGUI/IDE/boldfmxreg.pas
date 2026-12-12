{ Global compiler directives }
{$include bold.inc}
unit BoldFMXReg;

{ Registers Bold's FMX components in the Delphi IDE; the design package
  dclBoldFMX contains it (#140 step 6). TBoldGridFMX and TBoldNavigatorFMX
  (#146) go on the Bold Controls page for FMX forms only, and the grid's
  Items Editor adds Bold columns (TBoldGridColumnFMX). The editors of the
  columns' BoldProperties are dclBold's, which are registered for every
  follower controller. }

interface

procedure Register;

implementation

uses
  System.Classes,
  DesignIntf,
  FMX.Types,
  FMX.Design.Items,
  FMX.Editor.Items,
  BoldIDEConsts,
  BoldGridFMX,
  BoldNavigatorFMX;

type
  { The Items Editor of TBoldGridFMX: FMX's TGridEditor offers every column
    class registered with TColumnClasses, this one Bold columns only }
  TBoldGridFMXEditor = class(TItemsEditor)
  protected
    function CanShow: Boolean; override;
  public
    constructor Create(AComponent: TComponent; ADesigner: IDesigner); override;
  end;

constructor TBoldGridFMXEditor.Create(AComponent: TComponent; ADesigner: IDesigner);
begin
  inherited;
  // A column holds no columns
  FAllowChild := False;
  SetLength(FItemsClasses, 1);
  FItemsClasses[0] := TItemClassDesc.Create(TBoldGridColumnFMX);
end;

{ As TGridEditor: not when every column is locked, as in an inherited form }
function TBoldGridFMXEditor.CanShow: Boolean;
var
  Grid: TBoldGridFMX;
  i: Integer;
begin
  Result := inherited CanShow and (Component is TBoldGridFMX);
  if not Result then
    Exit;
  Grid := TBoldGridFMX(Component);
  if Grid.ColumnCount = 0 then
    Exit;
  for i := 0 to Grid.ColumnCount - 1 do
    if not Grid.Columns[i].Locked then
      Exit;
  Result := False;
end;

procedure Register;
begin
  // On FMX forms only; a VCL form has TBoldGrid and TBoldNavigator
  GroupDescendentsWith(TBoldGridFMX, TFmxObject);
  GroupDescendentsWith(TBoldNavigatorFMX, TFmxObject);
  RegisterComponents(BOLDPAGENAME_CONTROLS, [TBoldGridFMX, TBoldNavigatorFMX]);
  RegisterComponentEditor(TBoldGridFMX, TBoldGridFMXEditor);
end;

end.
