{$IFDEF FPC}{$mode delphiunicode}{$ENDIF}
{$INCLUDE bold.inc}
unit BoldModelDocument;

{ The part of the standalone model editor (#128) that has no user interface:
  a model read from a .bld file, written back to one, and the business
  classes generated from it, as the Delphi IDE's Save and Generate does.
  The LCL and the FMX clients show and edit Model.EnsuredUMLModel; this unit
  knows nothing of either framework.

  Open reads the file into a TBoldModel of its own (TMoldBLDRW, then the
  model's UML model from it on first use). Save converts the UML model back
  (TBoldModelConverter.UMLModelToMold) and writes it as the .bld link of the
  IDE does, with CRLF line breaks on every platform, so that a file saved on
  Linux and on Windows is the same. GenerateCode runs TBoldGenerator with
  the Delphi templates into a folder of the caller's choice.

  A model is written in the encoding it was read in (FileEncoding), so that
  a file comes back byte for byte also with non-ASCII characters: UTF-8 with
  its BOM, UTF-8 without one when the bytes are valid UTF-8, and ANSI
  otherwise, which is the system's code page on Windows, as the IDE reads
  and writes a .bld file there, and Windows-1252 elsewhere. A new model is
  UTF-8 with a BOM, which the IDE reads as UTF-8 (without one it reads ANSI).

  Modified follows every change of the UML model, through the broadcast of
  member events of its object space (TBoldUMLSupport.SubscribeToEntireModel),
  so a change made in a client's grid counts as one made in code.

  The type names (the model's attribute types to Delphi classes, units and
  mappers) are Bold's own, or those of the TBoldTypeNameHandle of a form
  (LoadTypeNames): in the IDE a project gives its TBoldModel such a handle
  for its own attribute types, and the .bld file does not hold them.

  Validate checks the model as the IDE's Tools > Consistency Check and Save
  and Generate do, with Bold's TBoldUMLModelValidator; its findings are objects of the UML
  model's own object space (UMLModel.Validator.Violation).
  SystemTypeInfo is the model as Bold's object space sees it, the context in
  which Bold's OCL editor checks a derivation or a constraint. }

interface

uses
  SysUtils,
  Classes,
  BoldSubscription,
  BoldMeta,
  BoldModel,
  BoldSystemRT,
  BoldTypeNameHandle,
  BoldUMLAttributes,
  BoldUMLModel;

type
  EBoldModelDocument = class(Exception);

  { How a model file is encoded; see FileEncoding }
  TBoldModelFileEncoding = (mfeUTF8, mfeUTF8WithBOM, mfeANSI);

  { What the model was before TBoldModelDocument prepared it for a check }
  TBoldModelPreparation = record
    WasFlattened: Boolean;
    WasBoldified: Boolean;
    // The text of the model, when the preparation changes it
    Before: string;
  end;

  TBoldModelDocument = class
  private
    FModel: TBoldModel;
    FFileName: string;
    FFileEncoding: TBoldModelFileEncoding;
    FModified: Boolean;
    // nil for Bold's own type names
    FTypeNameHandle: TBoldTypeNameHandle;
    FTypeNamesFile: string;
    FChangeSubscriber: TBoldPassthroughSubscriber;
    // Above zero while the document changes the model for itself
    FIgnoreChanges: Integer;
    FSystemTypeInfo: TBoldSystemTypeInfo;
    // The model FSystemTypeInfo was made from, which it refers to
    FSystemTypeInfoModel: TMoldModel;
    // No change of the model since FSystemTypeInfo was made
    FSystemTypeInfoCurrent: Boolean;
    function GetUMLModel: TUMLModel;
    procedure ReplaceModel(AMoldModel: TMoldModel);
    procedure ReceiveChange(Originator: TObject; OriginalEvent: TBoldEvent;
      RequestedEvent: TBoldRequestedEvent);
    procedure DropSystemTypeInfo;
    { Flattens and boldifies the model for a check that needs it, as
      TBoldModel.EnsureMoldModelCurrent does, and UnprepareModel gives it
      back. In between the changes do not count, and after it Modified is set
      when the text of the model is not what it was. }
    procedure PrepareModel(out APreparation: TBoldModelPreparation);
    procedure UnprepareModel(const APreparation: TBoldModelPreparation);
  public
    constructor Create;
    destructor Destroy; override;
    { An empty model with no file name, written as UTF-8 with a BOM; the
      model before is dropped }
    procedure NewModel;
    { Reads a .bld file in the encoding it has; the model read before is
      dropped }
    procedure Open(const AFileName: string);
    { Writes the model to the file it was read from, or to AFileName }
    procedure Save;
    procedure SaveAs(const AFileName: string);
    { The model as the text of a .bld file, CRLF line breaks }
    function AsText: string;
    { Writes the business classes of the model into AFolder: the unit
      named by the model's tagged value Bold.UnitName, its _Interface.inc,
      and an include file per class with method stubs, which is only
      written where it does not exist yet, so implemented methods are kept }
    procedure GenerateCode(const AFolder: string);
    { Reads the type names from the TBoldTypeNameHandle of a text form
      (.dfm, .lfm, .fmx), as the IDE takes them from the handle its
      TBoldModel names. Code generation and validation use them until
      another form is read; New and Open keep them. A form that has no such
      handle, or more than one, is refused with EBoldModelDocument, and the
      type names read before stay. }
    procedure LoadTypeNames(const AFormFile: string);
    { Checks the model with Bold's TBoldUMLModelValidator and the type
      names above: as the Delphi IDE's Tools > Consistency Check does, with
      the database names of the model's mapper, and with the checks of the
      Delphi names that the IDE's Save and Generate adds, as the code
      generated from the model is Delphi code. The findings
      replace those of the check before in UMLModel.Validator.Violation,
      each with its severity, description and model element. Returns the
      highest severity, sNone when nothing was found. The validator needs a
      flattened, boldified model, as one read from a file the IDE saved is.
      A model that is not, as a new one, is flattened and boldified for the
      check and unflattened and unboldified after, as TBoldModel does it;
      boldifying gives classes Bold's tagged values, which unboldifying
      keeps (the root class of a new model gets persistence=persistent).
      That is a change of the model and sets Modified; the check itself is
      not. }
    function Validate: TSeverity;
    { The model as Bold's object space sees it: the type info of its classes
      and members and of the type names above, without generated code, as the
      IDE's OCL editor checks an expression in. It is made from the model as
      it is on first use, and made again after the model or the type names
      changed, so a caller keeps nothing of it across a change. It belongs to
      the document. Like Validate, a model that is not flattened and
      boldified is so only while it is made. Raises when the model cannot be
      made into one. }
    function SystemTypeInfo: TBoldSystemTypeInfo;
    { The form the type names are from; empty for Bold's own }
    property TypeNamesFile: string read FTypeNamesFile;
    property Model: TBoldModel read FModel;
    property UMLModel: TUMLModel read GetUMLModel;
    { Empty for a new model that was not saved yet }
    property FileName: string read FFileName;
    { The encoding Open found, which Save and SaveAs write with }
    property FileEncoding: TBoldModelFileEncoding read FFileEncoding;
    { The model was changed since it was opened, made or saved }
    property Modified: Boolean read FModified;
  end;

implementation

uses
  BoldBld,
  BoldUMLModelConverter,
  BoldUMLModelSupport,
  BoldUMLAbstractModelValidator,
  BoldUMLModelValidator,
  BoldUMLUtils,
  BoldGen,
  BoldGeneratorTemplatesDelphi; // registers the Delphi templates TBoldGenerator uses

const
  cBldLineBreak = #13#10;

{$IFNDEF MSWINDOWS}
var
  G_Windows1252: TEncoding = nil;
{$ENDIF}

{ The encoding of a model file that is not UTF-8: the system's code page on
  Windows, where the IDE reads and writes .bld files with it, and
  Windows-1252 elsewhere, where the system's code page is UTF-8 }
function AnsiEncoding: TEncoding;
begin
  {$IFDEF MSWINDOWS}
  Result := TEncoding.ANSI;
  {$ELSE}
  if not Assigned(G_Windows1252) then
    G_Windows1252 := TEncoding.GetEncoding(1252);
  Result := G_Windows1252;
  {$ENDIF}
end;

{ True when the bytes are UTF-8: each lead byte followed by its continuation
  bytes (as BoldFileHandler reads generated files) }
function IsUTF8(const ABytes: TBytes): Boolean;
var
  i, Continuations: Integer;
begin
  Result := False;
  i := 0;
  while i < Length(ABytes) do
  begin
    case ABytes[i] of
      $00..$7F: Continuations := 0;
      $C2..$DF: Continuations := 1;
      $E0..$EF: Continuations := 2;
      $F0..$F4: Continuations := 3;
    else
      Exit;
    end;
    Inc(i);
    while Continuations > 0 do
    begin
      if (i >= Length(ABytes)) or ((ABytes[i] and $C0) <> $80) then
        Exit;
      Inc(i);
      Dec(Continuations);
    end;
  end;
  Result := True;
end;

{ The text of a model file and its encoding }
function ReadModelFile(const AFileName: string; out AEncoding: TBoldModelFileEncoding): string;
var
  Stream: TFileStream;
  Bytes, BOM: TBytes;
begin
  Stream := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Bytes, Stream.Size);
    if Length(Bytes) > 0 then
      Stream.ReadBuffer(Bytes[0], Length(Bytes));
  finally
    Stream.Free;
  end;
  BOM := TEncoding.UTF8.GetPreamble;
  if (Length(Bytes) >= Length(BOM)) and CompareMem(@Bytes[0], @BOM[0], Length(BOM)) then
  begin
    AEncoding := mfeUTF8WithBOM;
    Result := TEncoding.UTF8.GetString(Bytes, Length(BOM), Length(Bytes) - Length(BOM));
  end
  else if IsUTF8(Bytes) then
  begin
    AEncoding := mfeUTF8;
    Result := TEncoding.UTF8.GetString(Bytes);
  end
  else
  begin
    AEncoding := mfeANSI;
    Result := AnsiEncoding.GetString(Bytes);
  end;
end;

resourcestring
  sNoFileName = 'The model has no file name yet; use SaveAs';
  sNoFolder = 'The folder for the generated code does not exist: %s';
  sNoTypeNameHandle = 'The form %s has no TBoldTypeNameHandle';
  sSeveralTypeNameHandles = 'The form %s has more than one TBoldTypeNameHandle: %s';

{ The name of the component that a line of a text form starts, as
  "object BoldTypeNameHandle1: TBoldTypeNameHandle" (also "inherited" and
  "inline"), when the component is a TBoldTypeNameHandle; empty otherwise }
function TypeNameHandleOfLine(const ALine: string): string;
const
  cKeywords: array[0..2] of string = ('object ', 'inherited ', 'inline ');
var
  Line: string;
  Colon, i: Integer;
begin
  Result := '';
  Line := Trim(ALine);
  Colon := Pos(':', Line);
  if (Colon = 0) or not SameText(Trim(Copy(Line, Colon + 1, MaxInt)), TBoldTypeNameHandle.ClassName) then
    Exit;
  for i := Low(cKeywords) to High(cKeywords) do
    if SameText(Copy(Line, 1, Length(cKeywords[i])), cKeywords[i]) then
      Exit(Trim(Copy(Line, Length(cKeywords[i]) + 1, Colon - Length(cKeywords[i]) - 1)));
end;

function IndentOf(const ALine: string): Integer;
begin
  Result := 0;
  while (Result < Length(ALine)) and (ALine[Result + 1] = ' ') do
    Inc(Result);
end;

{ The text of the one TBoldTypeNameHandle of a text form: its lines up to the
  "end" with the indent of its first line }
function TypeNameHandleText(const AFormFile: string): string;
var
  Lines, Handle, Names: TStringList;
  First, Indent, i: Integer;
begin
  Lines := TStringList.Create;
  Handle := TStringList.Create;
  Names := TStringList.Create;
  try
    Lines.LoadFromFile(AFormFile);
    First := -1;
    for i := 0 to Lines.Count - 1 do
      if TypeNameHandleOfLine(Lines[i]) <> '' then
      begin
        if First < 0 then
          First := i;
        Names.Add(TypeNameHandleOfLine(Lines[i]));
      end;
    if Names.Count = 0 then
      raise EBoldModelDocument.CreateFmt(sNoTypeNameHandle, [AFormFile]);
    if Names.Count > 1 then
      raise EBoldModelDocument.CreateFmt(sSeveralTypeNameHandles, [AFormFile, Names.CommaText]);
    Indent := IndentOf(Lines[First]);
    Handle.Add(Lines[First]);
    for i := First + 1 to Lines.Count - 1 do
    begin
      Handle.Add(Lines[i]);
      if (IndentOf(Lines[i]) = Indent) and SameText(Trim(Lines[i]), 'end') then
        Break;
    end;
    Result := Handle.Text;
  finally
    Names.Free;
    Handle.Free;
    Lines.Free;
  end;
end;

{ Reads the text of a TBoldTypeNameHandle into AHandle, as a form is read }
procedure ReadTypeNameHandle(const AText: string; AHandle: TBoldTypeNameHandle);
var
  Text: TBytesStream;
  Binary: TMemoryStream;
begin
  Text := TBytesStream.Create(TEncoding.UTF8.GetBytes(AText));
  Binary := TMemoryStream.Create;
  try
    ObjectTextToBinary(Text, Binary);
    Binary.Position := 0;
    Binary.ReadComponent(AHandle);
  finally
    Binary.Free;
    Text.Free;
  end;
end;

{ TBoldModelDocument }

constructor TBoldModelDocument.Create;
begin
  inherited Create;
  FChangeSubscriber := TBoldPassthroughSubscriber.Create(ReceiveChange);
  NewModel;
end;

destructor TBoldModelDocument.Destroy;
begin
  DropSystemTypeInfo;
  FreeAndNil(FChangeSubscriber);
  FreeAndNil(FModel);
  FreeAndNil(FTypeNameHandle);
  inherited;
end;

procedure TBoldModelDocument.ReplaceModel(AMoldModel: TMoldModel);
begin
  // A TBoldModel of its own for each model: the UML model of a TBoldModel is
  // made once, from the model it has then
  FChangeSubscriber.CancelAllSubscriptions;
  DropSystemTypeInfo;
  FreeAndNil(FModel);
  FModel := TBoldModel.Create(nil);
  FModel.TypeNameHandle := FTypeNameHandle;
  if Assigned(AMoldModel) then
    FModel.SetFromModel(AMoldModel);
  TBoldUMLSupport.SubscribeToEntireModel(FModel.EnsuredUMLModel, FChangeSubscriber);
  FModified := False;
end;

procedure TBoldModelDocument.ReceiveChange(Originator: TObject;
  OriginalEvent: TBoldEvent; RequestedEvent: TBoldRequestedEvent);
begin
  // Also a change the document makes for itself: the type info is of the
  // model as it was
  FSystemTypeInfoCurrent := False;
  if FIgnoreChanges = 0 then
    FModified := True;
end;

procedure TBoldModelDocument.DropSystemTypeInfo;
begin
  FreeAndNil(FSystemTypeInfo);
  FreeAndNil(FSystemTypeInfoModel);
  FSystemTypeInfoCurrent := False;
end;

procedure TBoldModelDocument.PrepareModel(out APreparation: TBoldModelPreparation);
var
  Model: TUMLModel;
begin
  Model := UMLModel;
  APreparation.WasFlattened := TBoldUMLSupport.IsFlattened(Model);
  APreparation.WasBoldified := FModel.Boldify.IsBoldified(Model);
  APreparation.Before := '';
  if not (APreparation.WasFlattened and APreparation.WasBoldified) then
    APreparation.Before := AsText;
  // The round trip sends events whether or not it changes the model:
  // Modified is decided by comparing the text after
  Inc(FIgnoreChanges);
  try
    if not APreparation.WasFlattened then
      TBoldUMLSupport.Flatten(Model);
    if not APreparation.WasBoldified then
      FModel.Boldify.Boldify(Model);
  except
    Dec(FIgnoreChanges);
    raise;
  end;
end;

procedure TBoldModelDocument.UnprepareModel(const APreparation: TBoldModelPreparation);
var
  Model: TUMLModel;
begin
  Model := UMLModel;
  try
    if not APreparation.WasFlattened then
      TBoldUMLSupport.UnFlatten(Model);
    if not APreparation.WasBoldified then
      FModel.Boldify.UnBoldify(Model);
  finally
    Dec(FIgnoreChanges);
  end;
  if not (APreparation.WasFlattened and APreparation.WasBoldified) and (AsText <> APreparation.Before) then
    FModified := True;
end;

function TBoldModelDocument.GetUMLModel: TUMLModel;
begin
  Result := FModel.EnsuredUMLModel;
end;

procedure TBoldModelDocument.NewModel;
begin
  ReplaceModel(nil);
  FFileName := '';
  // The IDE reads a .bld file with a BOM as UTF-8, one without as ANSI
  FFileEncoding := mfeUTF8WithBOM;
end;

procedure TBoldModelDocument.Open(const AFileName: string);
var
  Lines: TStringList;
  Encoding: TBoldModelFileEncoding;
begin
  // Not TMoldBLDRW.ModelFromFile: its LoadFromFile reads a file without a
  // BOM in the system's code page, so a UTF-8 model came back double encoded
  Lines := TStringList.Create;
  try
    Lines.Text := ReadModelFile(AFileName, Encoding);
    ReplaceModel(TMoldBLDRW.StringsToModel(Lines));
  finally
    Lines.Free;
  end;
  FFileName := AFileName;
  FFileEncoding := Encoding;
end;

function TBoldModelDocument.AsText: string;
var
  MoldModel: TMoldModel;
  Lines: TStringList;
begin
  Lines := TStringList.Create;
  MoldModel := TBoldModelConverter.UMLModelToMold(UMLModel);
  try
    TMoldBLDRW.ModelToStrings(MoldModel, Lines);
    Lines.LineBreak := cBldLineBreak;
    Result := Lines.Text;
  finally
    MoldModel.Free;
    Lines.Free;
  end;
end;

procedure TBoldModelDocument.Save;
begin
  if FFileName = '' then
    raise EBoldModelDocument.Create(sNoFileName);
  SaveAs(FFileName);
end;

procedure TBoldModelDocument.SaveAs(const AFileName: string);
var
  Stream: TFileStream;
  Bytes, BOM: TBytes;
begin
  // In the encoding the model was read in
  if FFileEncoding = mfeANSI then
    Bytes := AnsiEncoding.GetBytes(AsText)
  else
    Bytes := TEncoding.UTF8.GetBytes(AsText);
  if FFileEncoding = mfeUTF8WithBOM then
    BOM := TEncoding.UTF8.GetPreamble
  else
    SetLength(BOM, 0);
  Stream := TFileStream.Create(AFileName, fmCreate);
  try
    if Length(BOM) > 0 then
      Stream.WriteBuffer(BOM[0], Length(BOM));
    if Length(Bytes) > 0 then
      Stream.WriteBuffer(Bytes[0], Length(Bytes));
  finally
    Stream.Free;
  end;
  FFileName := AFileName;
  FModified := False;
end;

procedure TBoldModelDocument.GenerateCode(const AFolder: string);
var
  Generator: TBoldGenerator;
begin
  if not DirectoryExists(AFolder) then
    raise EBoldModelDocument.CreateFmt(sNoFolder, [AFolder]);
  // TBoldModel makes its stored model from the UML model when that changed:
  // it flattens and boldifies the UML model for that and undoes it after,
  // which is no change of the document
  Inc(FIgnoreChanges);
  try
    Generator := TBoldGenerator.Create(FModel.TypeNameDictionary);
    try
      Generator.BaseFilePath := IncludeTrailingPathDelimiter(AFolder);
      Generator.UseTypedLists := True;
      Generator.MoldModel := FModel.MoldModel;
      Generator.GenerateBusinessObjectCode;
      Generator.EnsureMethodImplementations;
    finally
      // The generator writes its files when it is freed
      Generator.Free;
    end;
  finally
    Dec(FIgnoreChanges);
  end;
end;

function TBoldModelDocument.Validate: TSeverity;
var
  Preparation: TBoldModelPreparation;
  Validator: TBoldUMLModelValidator;
begin
  // The violations are objects of the model's object space too: they are
  // made while the model is prepared, so they are no change either
  PrepareModel(Preparation);
  try
    Validator := TBoldUMLModelValidator.Create(FModel, SQLDataBaseConfigforModel(FModel),
      BoldDefaultValidatorSourceLanguage);
    try
      Validator.Validate(FModel.TypeNameDictionary);
      Result := Validator.HighestSeverity;
    finally
      Validator.Free;
    end;
  finally
    UnprepareModel(Preparation);
  end;
end;

procedure TBoldModelDocument.LoadTypeNames(const AFormFile: string);
var
  Handle: TBoldTypeNameHandle;
begin
  // Read into a handle of its own, so that a form that cannot be read leaves
  // the type names as they were
  Handle := TBoldTypeNameHandle.Create(nil);
  try
    ReadTypeNameHandle(TypeNameHandleText(AFormFile), Handle);
  except
    Handle.Free;
    raise;
  end;
  // The type info knows the attribute types by the type names before
  DropSystemTypeInfo;
  FModel.TypeNameHandle := Handle;
  FTypeNameHandle.Free;
  FTypeNameHandle := Handle;
  FTypeNamesFile := AFormFile;
end;

function TBoldModelDocument.SystemTypeInfo: TBoldSystemTypeInfo;
var
  Preparation: TBoldModelPreparation;
begin
  if not (Assigned(FSystemTypeInfo) and FSystemTypeInfoCurrent) then
  begin
    DropSystemTypeInfo;
    PrepareModel(Preparation);
    try
      FSystemTypeInfoModel := TBoldModelConverter.UMLModelToMold(UMLModel);
      FSystemTypeInfo := TBoldSystemTypeInfo.Create(FSystemTypeInfoModel, False, False,
        FModel.TypeNameDictionary);
    finally
      UnprepareModel(Preparation);
    end;
    // After the round trip, whose events count as changes
    FSystemTypeInfoCurrent := True;
  end;
  Result := FSystemTypeInfo;
end;

{$IFNDEF MSWINDOWS}
initialization

finalization
  FreeAndNil(G_Windows1252);
{$ENDIF}

end.
