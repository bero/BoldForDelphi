{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit Test.BoldModelEditorStyleColors;

{ Tests of the mild blue of BoldDraft's dark style (#147): which colours
  change and to what, and the colours of a style text. The expected colours
  are what Delphi's System.UIConsts gives (RGBtoHSL, HSLtoRGB) for the blues
  of AquaGraphite, as the VM measured them. The same source for the Delphi
  (DUnitX) and the Free Pascal (FPCUnit) test programs. }

interface

uses
  BoldTestFramework;

type
  TTestBoldModelEditorStyleColors = class(TBoldTestCase)
  published
    // The blues of AquaGraphite, alpha kept
    procedure TestTheBluesOfAquaGraphiteGetMild;
    // Greys, other hues and a pale blue stay
    procedure TestOtherColoursStay;
    // In a style text only the colours change, in place
    procedure TestTheColoursOfAStyleTextGetMild;
  end;

implementation

uses
  SysUtils,
  BoldModelEditorStyleColors;

procedure TTestBoldModelEditorStyleColors.TestTheBluesOfAquaGraphiteGetMild;
const
  cBlues: array[0..17, 0..1] of Cardinal = (
    ($FF009DFA, $FF8BADC1), ($0000A3FF, $008EB0C2), ($FF0097F5, $FF88AABF), ($700AA1F5, $7090AFC0),
    ($FF0886CB, $FF749BB0), ($FF00A3FF, $FF8EB0C2), ($FF008DE5, $FF7DA2B9), ($FF006BBB, $FF628CAB),
    ($FF0067B3, $FF5D88A8), ($FF044164, $FF436476), ($FF4DC7F6, $FFBCD1D9), ($FF0065B1, $FF5C87A7),
    ($FF0AA1F5, $FF90AFC0), ($FF0C91DF, $FF84A5B8), ($200AA1F5, $2090AFC0), ($00009DFA, $008BADC1),
    ($FF018AD4, $FF739DB3), ($FF1283C6, $FF7A9CAF));
var
  i: Integer;
begin
  for i := Low(cBlues) to High(cBlues) do
    Assert.AreEqual(IntToHex(cBlues[i, 1], 8), IntToHex(ModelEditorMildBlue(cBlues[i, 0]), 8),
      IntToHex(cBlues[i, 0], 8));
end;

procedure TTestBoldModelEditorStyleColors.TestOtherColoursStay;
const
  cOthers: array[0..6] of Cardinal = (
    $FF252525, // AquaGraphite's background, grey
    $FFFFFFFF, $FF000000, $FFFF0000,
    $002828F5, // a blue of hue 240 in AquaGraphite
    $FF5A7A8A, // a pale blue, saturation 0.21
    $FF00FF00);
var
  i: Integer;
begin
  for i := Low(cOthers) to High(cOthers) do
    Assert.AreEqual(IntToHex(cOthers[i], 8), IntToHex(ModelEditorMildBlue(cOthers[i]), 8), 'stays');
end;

procedure TTestBoldModelEditorStyleColors.TestTheColoursOfAStyleTextGetMild;
const
  cBefore =
    'object TRectangle'#13#10 +
    '  Fill.Color = xFF009DFA'#13#10 +
    '  Stroke.Color = claBlack'#13#10 +
    '  Color = xFF252525'#13#10 +
    '  Tag = x12'#13#10 +
    '  Name = xFF009DFAB'#13#10 +
    '  StopValue = x700AA1F5';
  cAfter =
    'object TRectangle'#13#10 +
    '  Fill.Color = xFF8BADC1'#13#10 +
    '  Stroke.Color = claBlack'#13#10 +
    '  Color = xFF252525'#13#10 +
    '  Tag = x12'#13#10 +
    '  Name = xFF009DFAB'#13#10 +
    '  StopValue = x7090AFC0';
var
  Style: TBytes;
begin
  Style := TEncoding.ASCII.GetBytes(cBefore);
  ModelEditorMildBlueStyle(Style);
  Assert.AreEqual(cAfter, TEncoding.ASCII.GetString(Style));
end;

initialization
  BoldRegisterTest(TTestBoldModelEditorStyleColors);

end.
