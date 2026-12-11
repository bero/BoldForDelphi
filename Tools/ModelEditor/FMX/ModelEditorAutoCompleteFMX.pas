unit ModelEditorAutoCompleteFMX;

{ Completion that ignores case for the FMX client's boxes that take a typed
  text (#143): a type, a multiplicity. TComboEdit completes a typed
  beginning from its list by itself, but only an item that begins with it in
  the same case (TStyledComboEdit.DoTyping): Boo finds Boolean, boo does
  not. LCL's AutoComplete ignores case, and the two clients work alike.

  A dialog sets a box's OnTyping to a handler that calls
  ModelEditorCompleteIgnoringCase. TComboEdit calls OnTyping after a typed
  key changed the text and before it looks for its own completion, so when
  the text begins an item only if case is ignored, this gives the text the
  case of that item (ModelEditorCompletion), and TComboEdit's completion
  then finds it and selects the rest: boo becomes Boo|lean, as in LCL. The
  text keeps its length, so the caret stays where it is. Nothing happens
  while the caret is not at the end of the text. }

interface

uses
  FMX.ComboEdit;

procedure ModelEditorCompleteIgnoringCase(ACombo: TComboEdit);

implementation

uses
  System.SysUtils,
  BoldModelEditorData;

procedure ModelEditorCompleteIgnoringCase(ACombo: TComboEdit);
var
  Typed, Candidate: string;
  Caret: Integer;
begin
  Typed := ACombo.Text;
  Caret := ACombo.CaretPosition;
  if (Typed = '') or (Caret <> Length(Typed)) then
    Exit;
  Candidate := ModelEditorCompletion(Typed, ACombo.Items);
  if (Candidate = '') or Candidate.StartsWith(Typed) then
    Exit;
  ACombo.Text := Copy(Candidate, 1, Length(Typed));
  ACombo.CaretPosition := Caret;
end;

end.
