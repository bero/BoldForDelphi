{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
unit BoldModelEditorStyleColors;

{ The mild blue of BoldDraft's dark style (#147). The FMX client's dark
  style is Delphi's AquaGraphite, whose blue Roland found too strong; he
  chose a lighter, less saturated blue among the VM's previews. So the
  client gives every blue of the style 0.30 of its saturation and 0.16 more
  lightness before it loads the style. A blue is a colour with a hue from
  190 to 215 degrees and a saturation above 0.35; every other colour, the
  greys of the background among them, stays as it is, and so does alpha.
  The colours are FMX's TAlphaColor, $AARRGGBB, in HSL as System.UIConsts
  computes it (RGBtoHSL, HSLtoRGB): the tests hold the colours Delphi gives.

  The change is made in memory, on the style text the program carries: the
  program still ships Delphi's file as it is (ModelEditorStyleFMX). Framework
  neutral, so that both test programs test it. }

interface

uses
  SysUtils;

{ AColor in mild blue, when it is a blue; else AColor }
function ModelEditorMildBlue(AColor: Cardinal): Cardinal;

{ Every colour of AStyle, the text of a .style file as FMX writes it, in
  mild blue. FMX writes a colour as '= x' and eight hex digits; the digits
  change in place, so the length stays. }
procedure ModelEditorMildBlueStyle(var AStyle: TBytes);

implementation

const
  cBlueHueFrom = 190 / 360;
  cBlueHueTo = 215 / 360;
  cBlueSaturation = 0.35;
  cMildSaturation = 0.30;
  cMildLightness = 0.16;
  cHexDigits: array[0..15] of Byte = (Ord('0'), Ord('1'), Ord('2'), Ord('3'), Ord('4'), Ord('5'), Ord('6'),
    Ord('7'), Ord('8'), Ord('9'), Ord('A'), Ord('B'), Ord('C'), Ord('D'), Ord('E'), Ord('F'));

procedure ColorToHSL(AColor: Cardinal; out H, S, L: Double);
var
  R, G, B, MaxValue, MinValue, D: Double;
begin
  R := ((AColor shr 16) and $FF) / $FF;
  G := ((AColor shr 8) and $FF) / $FF;
  B := (AColor and $FF) / $FF;
  MaxValue := R;
  if G > MaxValue then
    MaxValue := G;
  if B > MaxValue then
    MaxValue := B;
  MinValue := R;
  if G < MinValue then
    MinValue := G;
  if B < MinValue then
    MinValue := B;
  L := (MaxValue + MinValue) / 2;
  if MaxValue = MinValue then
  begin
    H := 0;
    S := 0;
    Exit;
  end;
  D := MaxValue - MinValue;
  if L < 0.5 then
    S := D / (MaxValue + MinValue)
  else
    S := D / (2 - MaxValue - MinValue);
  if R = MaxValue then
    H := (G - B) / D
  else if G = MaxValue then
    H := 2 + (B - R) / D
  else
    H := 4 + (R - G) / D;
  H := H / 6;
  if H < 0 then
    H := H + 1;
end;

function HueToValue(M1, M2, H: Double): Double;
begin
  if H < 0 then
    H := H + 1;
  if H > 1 then
    H := H - 1;
  if 6 * H < 1 then
    Result := M1 + (M2 - M1) * H * 6
  else if 2 * H < 1 then
    Result := M2
  else if 3 * H < 2 then
    Result := M1 + (M2 - M1) * (2 / 3 - H) * 6
  else
    Result := M1;
end;

{ The colour of H, S, L without alpha }
function HSLToColor(H, S, L: Double): Cardinal;
var
  R, G, B, M1, M2: Double;
begin
  if S = 0 then
  begin
    R := L;
    G := L;
    B := L;
  end
  else
  begin
    if L <= 0.5 then
      M2 := L * (1 + S)
    else
      M2 := L + S - L * S;
    M1 := 2 * L - M2;
    R := HueToValue(M1, M2, H + 1 / 3);
    G := HueToValue(M1, M2, H);
    B := HueToValue(M1, M2, H - 1 / 3);
  end;
  Result := (Cardinal(Round(R * $FF)) shl 16) or (Cardinal(Round(G * $FF)) shl 8) or Cardinal(Round(B * $FF));
end;

function ModelEditorMildBlue(AColor: Cardinal): Cardinal;
var
  H, S, L: Double;
begin
  ColorToHSL(AColor, H, S, L);
  if (S > cBlueSaturation) and (H >= cBlueHueFrom) and (H <= cBlueHueTo) then
  begin
    L := L + cMildLightness;
    if L > 1 then
      L := 1;
    Result := (AColor and $FF000000) or HSLToColor(H, S * cMildSaturation, L);
  end
  else
    Result := AColor;
end;

{ The value of a hex digit, -1 for another character }
function HexValue(AChar: Byte): Integer;
begin
  case AChar of
    Ord('0')..Ord('9'): Result := AChar - Ord('0');
    Ord('A')..Ord('F'): Result := AChar - Ord('A') + 10;
    Ord('a')..Ord('f'): Result := AChar - Ord('a') + 10;
  else
    Result := -1;
  end;
end;

{ Whether AChar can go on a name or a number }
function IsNameChar(AChar: Byte): Boolean;
begin
  Result := (HexValue(AChar) >= 0) or (AChar = Ord('_')) or ((AChar >= Ord('A')) and (AChar <= Ord('Z'))) or
    ((AChar >= Ord('a')) and (AChar <= Ord('z')));
end;

procedure ModelEditorMildBlueStyle(var AStyle: TBytes);
const
  cPrefixLength = 3; // '= x'
  cDigitCount = 8;
var
  i, Digit, Value: Integer;
  Color: Cardinal;
  IsColor: Boolean;
begin
  i := 0;
  while i + cPrefixLength + cDigitCount <= Length(AStyle) do
  begin
    IsColor := (AStyle[i] = Ord('=')) and (AStyle[i + 1] = Ord(' ')) and (AStyle[i + 2] = Ord('x')) and
      ((i + cPrefixLength + cDigitCount = Length(AStyle)) or
       not IsNameChar(AStyle[i + cPrefixLength + cDigitCount]));
    Color := 0;
    Digit := 0;
    while IsColor and (Digit < cDigitCount) do
    begin
      Value := HexValue(AStyle[i + cPrefixLength + Digit]);
      IsColor := Value >= 0;
      Color := (Color shl 4) or Cardinal(Value and $F);
      Inc(Digit);
    end;
    if IsColor then
    begin
      Color := ModelEditorMildBlue(Color);
      for Digit := cDigitCount - 1 downto 0 do
      begin
        AStyle[i + cPrefixLength + Digit] := cHexDigits[Color and $F];
        Color := Color shr 4;
      end;
      Inc(i, cPrefixLength + cDigitCount);
    end
    else
      Inc(i);
  end;
end;

end.
