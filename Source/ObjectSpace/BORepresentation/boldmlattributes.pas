{ Global compiler directives }
{$include bold.inc}
unit BoldMLAttributes;

interface

uses
  Classes,
  BoldDefs,
  BoldElements,
  BoldSystem,
  BoldSubscription,
  BoldDerivedValueSet,
  BoldDomainElement,
  BoldValueInterfaces,
  BoldAttributes;

const
  brMLString = 0;
  // The representation brMLString, and the stored form of a multi-language
  // string: the unit separator, the name of a language, the unit separator,
  // the text, for each language. Stored as UTF-8; in a string column
  // (FieldTypeForBlob = ftString) as the same bytes.
  MLSeparator: Char = #31;
  // Before 27.1 the form was name, character 255, text, character 255, as
  // an ANSI string. It is still read.
  MLFormerSeparator: Char = Char($FF);

type
  {--- Forward declarations ---}
  TBAMLValueSetValue = class;
  TBAMLValueSetValueList = class;
  TBAMLValueSet = class;
  TBALanguage = class;
  TBAMLString = class;
  TBAMLSubString = class;

  TBAStringClass = class of TBAString;

  {--- TBAMLValueSetValue ---}
  TBAMLValueSetValue = class(TBAValueSetValue)
  private
    FStringRepresentations: TBoldMemberList;
  protected
    function GetStringRepresentationCount: Integer; override;
    function GetStringRepresentation(Representation: TBoldRepresentation): string; override;
    procedure SetStringRepresentation(Representation: TBoldRepresentation; const Value: string); override;
    procedure AddMLString(Value: TBAMLString);
    function GetMLString(Representation: integer): TBAMLString;
  public
    constructor Create(List: TBAValueSetValueList);
    procedure SubscribeToStringRepresentation(Representation: TBoldRepresentation; Subscriber: TBoldSubscriber; RequestedEvent: TBoldEvent = breReEvaluate); override;
    destructor Destroy; override;
  end;

  {--- TBAMLValueSetValueList ---}
  TBAMLValueSetValueList = class(TBADerivedValueSetValueList)
  protected
    function FindByStringAndLanguage(Representation: integer; Value, Language: String): TBAValueSetValue;
    procedure AddMembers(Int: Integer; Members: Array of TBoldMember); override;
  public
  end;

  {--- TBAMLValueSet ---}
  TBAMLValueSet = class(TBAValueSet)
  protected
    function GetStringRepresentationByLanguage(Representation: integer; Languagename: String): String;
    procedure SetStringRepresentationByLanguage(Representation: integer; Languagename: String; NewValue: String);
    function GetStringBylanguage(representation: integer; LanguageName: String): TBAString;
    procedure Initialize; override;
  public
//    class function Getvalues: TBAValueSetValueList; override;  
    procedure DefaultSubscribe(Subscriber: TBoldSubscriber; requestedEvent: TBoldEvent = breReEvaluate); override;
    procedure SubscribeToStringRepresentation(Representation: TBoldRepresentation; Subscriber: TBoldSubscriber; RequestedEvent: TBoldEvent = breReEvaluate); override;
    procedure SubscribeToLanguage(representation: integer; Language: String; Subscriber: TBoldSubscriber; requestedEvent: TBoldEvent);
    function CompareToEnumLiteral(const str: String): Boolean; override;
    property StringRepresentationByLanguage [representation: integer; Language: String]: String read GetStringRepresentationByLanguage write SetStringRepresentationByLanguage;
  end;

  {--- TBALanguage ---}
  TBALanguage = class(TBAValueSet)
  protected
    procedure Initialize; override;
  public
    class function GetValues: TBAValueSetValueList; override;
  end;

  {--- TBAMLString ---}
  TBAMLString = class(TBAString)
  private
    fMLStrings: TStringList;
    procedure InternalSetDataValue(Representation:TBoldRepresentation; Value: String);
    function GetContentAsBlob: TBoldAnsiString;
    procedure SetContentAsBlob(const NewValue: TBoldAnsiString);
    function GetStorableString: string;
    function GetContentAsStoredString: string;
    function GetStringBylanguage(LanguageName: String): TBAString;
  protected
    procedure AssignContentValue(const Source: IBoldValue); override;
    procedure AssignCloneValue(AClone: TBoldMember); override;
    function GetProxy(Mode: TBoldDomainElementProxyMode): TBoldMember_Proxy; override;
    function GetStringRepresentation(Representation: TBoldRepresentation): string; override;
    procedure SetStringRepresentation(Representation: TBoldRepresentation; const Value: string); override;
    procedure ReceiveEventFromOwned(originator: TObject; originalEvent: TBoldEvent; const Args: array of const); override;
    function ReceiveQueryFromOwned(Originator: TObject; OriginalEvent: TBoldEvent; const Args: array of const; Subscriber: TBoldSubscriber): Boolean; override;
    function StringClass: TBAStringClass; virtual;
    procedure Initialize; override;
  public
    destructor Destroy; override;
    function GetStreamName: string; override;
    function ValidateString(const Value: string; Representation: TBoldRepresentation): Boolean; override;
    function ValidateCharacter(C: Char; Representation: TBoldRepresentation): Boolean; override;
    procedure Assign(Source: TBoldElement); override;
    procedure DefaultSubscribe(Subscriber: TBoldSubscriber; requestedEvent: TBoldEvent = breReEvaluate); override;
    procedure SubscribeToStringRepresentation(Representation: TBoldRepresentation; Subscriber: TBoldSubscriber; RequestedEvent: TBoldEvent = breReEvaluate); override;
    procedure SubscribeToLanguage(Language: String; Subscriber: TBoldSubscriber; requestedEvent: TBoldEvent);
    function ProxyInterface(const IId: TGUID; Mode: TBoldDomainElementProxyMode; out Obj): Boolean; override;
    property AsStringByLanguage[Language: String]: TBAString read GetStringByLanguage;
  end;

  { TBAMLString_Proxy }
  // The value of a multi-language string, as the object contents hand it to
  // the persistence mapper. The model maps the type to the blob mapper, which
  // asks for IBoldBlobContent, and for IBoldBlobStreamContent when it reads.
  TBAMLString_Proxy = class(TBAString_Proxy, IBoldBlobContent, IBoldBlobStreamContent)
  private
    class var fLastUsed: array[TBoldDomainElementProxyMode] of TBoldMember_Proxy;
    class var fLastUsedAsInterface: array[TBoldDomainElementProxyMode] of IBoldValue;
    function GetProxedMLString: TBAMLString;
    function GetContentAsBlob: TBoldAnsiString;
    procedure SetContentAsBlob(const NewValue: TBoldAnsiString);
    function GetBlobAsStream: TStream;
    procedure BeginSupressEvents;
    procedure EndSupressEvents;
  protected
    function GetContentAsString: String; override;
    // asString of the blob content is what the blob mapper writes when the
    // column of a blob is a string. asString of the string content stays the
    // inherited method: it fills the copy of the rollback area and must not
    // refuse a text in the middle of an edit.
    function GetStoredContentAsString: String;
    function IBoldBlobContent.GetContentAsString = GetStoredContentAsString;
    function IBoldBlobStreamContent.GetContentAsString = GetStoredContentAsString;
    property ProxedMLString: TBAMLString read GetProxedMLString;
  public
    class function MakeProxy(ProxedMember: TBoldMember; Mode: TBoldDomainElementProxyMode): TBoldMember_Proxy; override;
  end;

  { TBAMLSubString }
  TBAMLSubString = class(TBAString)
  protected
    function StartModify: Boolean; override;
  end;

function BoldPrimaryLanguage(BoldSystem: TBoldSystem): TBALanguage;
procedure BoldSetPrimaryLanguageByName(BoldSystem: TBoldSystem; LanguageName: String);

function BoldSecondaryLanguage(BoldSystem: TBoldSystem): TBALanguage;
procedure BoldSetSecondaryLanguageByName(BoldSystem: TBoldSystem; LanguageName: String);
function BoldLanguageList: TBAValueSetValueList;

var
  BoldMLStringSecondaryFallBack: string = '< %s: %s >';
  BoldMLStringUnknownFallback: string = '<< %s: %s >>';

  BoldMLLanguageClassName: String = 'LanguageClass';
  BoldMLLanguageNameAttributeName: String = 'LanguageName';
  BoldMLLanguageNumberAttributeName: String = 'LanguageNumber';

implementation

uses
  SysUtils,
  BoldCoreConsts,
  BoldNameExpander,
  BoldTaggedValueSupport,
  BoldSystemRT,
  BoldMemberTypeDictionary,
  BoldDefaultStreamNames;

var
  _BoldLanguageList: TBADerivedValueSetValueList;
  _Systems,
  _SecondaryLanguages,
  _PrimaryLanguages: TList;

  LoadingOfLanguages: Boolean = false;

{--- global functions ---}

procedure EnsureLanguageList;
var
  LanguageTypeInfo: TBoldClassTypeINfo;
  MemberRTInfo: TBoldMemberRTInfo;
begin
  if loadingOfLanguages then
    raise EBold.create(sBootStrapProblem);

  if not assigned(_BoldLanguageList) then
  begin
    LoadingOfLanguages := true;
    LanguageTypeInfo := TBoldSystem.DefaultSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName[BoldMLLanguageClassName];
    if not assigned(LanguageTypeInfo) then
      raise EBold.CreateFmt(sNeedClassCalledX, [BoldMLLanguageClassName]);
    MemberRTinfo := LanguageTypeInfo.MemberRTInfoByExpressionName[BoldMLLanguageNameAttributeName];
    if not assigned(memberRTInfo) then
      raise EBold.CreateFmt(sNeedMemberCalledX, [BoldMLLanguageClassName, BoldMLLanguageNameAttributeName]);
    if not memberRTInfo.MemberClass.InheritsFrom(TBAString) then
      raise EBold.CreateFmt(sMustBeTBAString, [BoldMLLanguageNameAttributeName, memberRTInfo.MemberClass.ClassName]);
    memberRTInfo := LanguageTypeInfo.MemberRTInfoByExpressionName[BoldMLLanguageNumberAttributeName];
    if not assigned(memberRTInfo) then
      raise EBold.CreateFmt(sNeedIntegerMemberX, [BoldMLLanguageClassName, BoldMLLanguageNumberAttributeName]);
    if not memberRTInfo.MemberClass.InheritsFrom(TBAInteger) then
      raise EBold.CreateFmt(sMemberXMustBeInteger, [BoldMLLanguageNumberAttributeName, memberRTInfo.MemberClass.ClassName]);

    _BoldLanguageList := TBADerivedValueSetValueList.Create(TBoldSystem.DefaultSystem, BoldMLLanguageClassName, BoldMLLanguageNumberAttributeName, [BoldMLLanguageNameAttributeName]);
    LoadingOfLanguages := false;
  end;
end;

function BoldLanguageList: TBAValueSetValueList;
begin
  EnsureLanguageList;
  result := _BoldLanguageList;
end;

procedure ValidateLanguage(LanguageName, Location: String);
begin
  EnsureLanguageList;
  if (Languagename <> '') and
     not loadingOfLanguages and
     not assigned(_BoldLanguageList.FindByText(brDefault, LanguageName)) then
    raise EBold.CreateFmt(sInvalidLanguageName, [Location, languagename])
end;

function EnsureValuesForElement(BoldSystem: TBoldSystem): TBoldSystem;
begin
  if Assigned(BoldSystem) then
    result := BoldSystem
  else
    result := TBoldSystem.DefaultSystem;

  if not assigned(_Systems) then
  begin
    _Systems := TList.create;
    _PrimaryLanguages := TList.Create;
    _SecondaryLanguages := TList.Create;
  end;
  if _Systems.IndexOf(Result) = -1 then
  begin
    _Systems.Add(result);
    _PrimaryLanguages.Add(TBoldMemberfactory.CreateMemberFromBoldType(result.BoldSystemTypeInfo.AttributeTypeInfoByDelphiName['TBALanguage']));
    _SecondaryLanguages.Add(TBoldMemberfactory.CreateMemberFromBoldType(result.BoldSystemTypeInfo.AttributeTypeInfoByDelphiName['TBALanguage']));
  end;
end;

function BoldPrimaryLanguage(BoldSystem: tBoldSystem): TBALanguage;
begin
  Boldsystem := EnsureValuesForElement(BoldSystem);
  result := TBALanguage(_PrimaryLanguages[_Systems.IndexOf(BoldSystem)])
end;

function BoldSecondaryLanguage(BoldSystem: TBoldSystem): TBALanguage;
begin
  Boldsystem := EnsureValuesForElement(BoldSystem);
  result := TBALanguage(_SecondaryLanguages[_Systems.IndexOf(BoldSystem)])
end;

procedure BoldSetPrimaryLanguageByName(BoldSystem: TBoldSystem; LanguageName: String);
begin
  ValidateLanguage(LanguageName, 'BoldSetPrimaryLanguageByName');
  BoldPrimaryLanguage(BoldSystem).AsString := LanguageName;
end;

procedure BoldSetSecondaryLanguageByName(BoldSystem: TBoldSystem; LanguageName: String);
begin
  ValidateLanguage(LanguageName, 'BoldSetSecondaryLanguageByName');
  BoldSecondaryLanguage(BoldSystem).AsString := LanguageName;
end;

{--- TBAMLValueSetValue ---}

constructor TBAMLValueSetValue.Create(List: TBAValueSetValueList);
begin
  inherited Create;
  fStringRepresentations := TBoldMemberList.Create;
  list.AddValue(self);
end;

destructor TBAMLValueSetValue.Destroy;
begin
  FreeAndNil(fStringRepresentations);
  inherited;
end;

function TBAMLValueSetValue.GetStringRepresentationCount: Integer;
begin
  // As TBAValueSetValue counts: the texts are representations 1..n, and
  // representation 0 is an empty slot that is counted too. FindByString and
  // FindByText of the value list go through 0..Count - 1.
  result := FStringRepresentations.Count + 1;
end;

function TBAMLValueSetValue.GetStringRepresentation(Representation: TBoldRepresentation): string;
begin
  if representation = 0 then
    result := ''
  else if representation in [1..FStringRepresentations.Count] then
    result := fStringRepresentations[Representation - 1].AsString
  else
    raise EBold.CreateFmt('%s: representation not supported %d', [ClassName, representation]);
end;

procedure TBAMLValueSetValue.SetStringRepresentation(Representation: TBoldRepresentation; const Value: string);
begin
  if representation in [1..FStringRepresentations.Count] then
    fStringRepresentations[Representation - 1].AsString := Value
  else
    raise EBold.CreateFmt('%s: Representation not supported %d', [ClassName, representation]);
end;

function TBAMLValueSetValue.GetMLString(Representation: integer): TBAMLString;
begin
  if representation in [1..FStringRepresentations.Count] then
    result := FStringRepresentations[Representation - 1] as TBAMLString
  else
    raise EBold.CreateFmt('%s: Representation not supported %d', [ClassName, representation]);
end;

procedure TBAMLValueSetValue.AddMLString(Value: TBAMLString);
begin
  fStringRepresentations.Add(Value);
end;

{--- TBAMLValueSetValueList ---}

procedure TBAMLValueSetValueList.AddMembers(Int: Integer; Members: Array of TBoldMember);
var
  i: integer;
begin
  with TBAMLValueSetValue.Create(self) do
  begin
    AsInteger := Int;
    for i := 0 to High(Members) do
    begin
      if not (members[i] is TBAMLString) then
        raise EBold.CreateFmt(sMLValueSetsRequireMLStrings, [Members[i].Classname]);
      AddMLString(Members[i] as TBAMLString);
    end;
  end;
end;

function TBAMLValueSetValueList.FindByStringAndLanguage(Representation: integer; Value, Language: String): TBAValueSetValue;
var
  i: integer;
begin
  result := nil;
  for i := 0 to FValueList.count - 1 do
  begin
    if (TObject(FValueList[i]) as TBAMLValueSetValue).GetMLString(representation).GetStringBylanguage(Language).AsString = Value then
    begin
      result := TBAMLValueSetValue(FValueList[i]);
      break;
    end;
  end;
end;

{--- TBAMLValueSet ---}

procedure TBAMLValueSet.DefaultSubscribe(Subscriber: TBoldSubscriber; requestedEvent: TBoldEvent = breReEvaluate);
begin
  inherited;
  BoldPrimaryLanguage(BoldSystem).DefaultSubscribe(Subscriber, requestedEvent);
end;

procedure TBAMLValueSet.SubscribeToLanguage(representation: integer; Language: String; Subscriber: TBoldSubscriber; requestedEvent: TBoldEvent);
begin
  ValidateLanguage(Language, ClassName + '.SubscribeToLanguage');
  GetStringBylanguage(Representation, Language).DefaultSubscribe(Subscriber, requestedEvent);
end;

function TBAMLValueSet.GetStringBylanguage(representation: integer; LanguageName: String): TBAString;
var
  temp: TBAValueSetValue;
  TempML: TBAMLString;
begin
  Result := nil;
  ValidateLanguage(LanguageName, ClassName + '.GetStringByLanguage');

  temp := Values.FindByInteger(AsInteger);
  if temp is TBAMLValueSetValue then
  begin
    tempML := (Temp as TBAMLvalueSetValue).GetMLString(Representation);
    result := TempMl.AsStringByLanguage[LanguageName];
  end;
end;

procedure TBAMLValueSet.Initialize;
var
  x: TBAvalueSetValue;
begin
  inherited;

  if assigned(Values) then
  begin
    x := Values.GetFirstvalue;
    if assigned(x) then
      ContentAsInteger := x.AsInteger
    else
      SetContentToNull;
  end
  else
    SetContentToNull;
end;

function TBAMLValueSet.GetStringRepresentationByLanguage(Representation: integer; LAnguagename: String): String;
begin
  if IsNull then {IsNull ensures current}
    Result := ''
  else
    Result := GetStringbylanguage(Representation, LanguageName).AsString;
end;

procedure TBAMLValueSet.SetStringRepresentationByLanguage(Representation: integer; LAnguagename: String; NewValue: String);
var
  MLValueSetValueList: TBAMLValueSetValueList;
  MLValue: TBAValueSetValue;
begin
  MLValueSetValueList := Values as TBAMLValueSetValueList;
  MLValue := MLValueSetValueList.FindByStringAndLanguage(Representation, NewValue, LanguageName);
  if assigned(MLValue) then
    AsInteger := MLValue.AsInteger
  else
    raise EBold.CreateFmt(sInvalidValue, [ClassName, NewValue]);
end;

{--- TBALanguage ---}

class function TBALanguage.GetValues: TBAValueSetValueList;
begin
  result := nil;
  if TBoldSystem.DefaultSystem <> nil then
  if TBoldSystem.DefaultSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName[BoldMLLanguageClassName] <> nil then
  begin
    EnsureLanguageList;
    result := _BoldLanguageList;
  end;
end;
{--- TBAMLString ---}

destructor TBAMLString.Destroy;
begin
  PrepareToDestroy;
  inherited;
  while fMLStrings.count > 0 do
  begin
    fMLStrings.Objects[0].Free;
    fMlStrings.Delete(0);
  end;
  fMlStrings.Free;
end;

procedure TBAMLString.AssignCloneValue(AClone: TBoldMember);
var
  i: integer;
  Twin: TBAMLString;
begin
  // The inherited method copies the null flag and the plain value. The texts
  // are in the string of each language, so they are copied one by one, each
  // the way a string is cloned: its null flag and its value, with no event.
  inherited;
  Twin := AClone as TBAMLString;
  for i := 0 to fMLStrings.Count - 1 do
    TBAMLSubString(fMLStrings.Objects[i]).AssignCloneValue(Twin.GetStringByLanguage(fMLStrings[i]));
end;

procedure TBAMLString.Assign(Source: TBoldElement);
begin
  if (source is TBAMLString) then
    StringRepresentation[brMLString] := Source.StringRepresentation[brMLString]
  else
    AsString := Source.AsString;
end;

function TBAMLString.GetStorableString: string;
var
  i, Separators: integer;
begin
  Result := StringRepresentation[brMLString];
  Separators := 0;
  for i := 1 to Length(Result) do
    if Result[i] = MLSeparator then
      Inc(Separators);
  // A separator in a name or a text would cut it in two when it is read
  if Separators <> 2 * fMLStrings.Count then
    raise EBold.CreateFmt(sMLStringHoldsSeparator, [ClassName]);
end;

function TBAMLString.GetContentAsBlob: TBoldAnsiString;
var
  Encoded: UTF8String;
begin
  // The bytes of the UTF-8 form, moved and not assigned: an assignment
  // would convert them to the code page of the machine
  Encoded := UTF8Encode(GetStorableString);
  SetLength(Result, Length(Encoded));
  if Length(Encoded) > 0 then
    Move(Encoded[1], Result[1], Length(Encoded));
end;

function TBAMLString.GetContentAsStoredString: string;
var
  Stored: TBoldAnsiString;
begin
  // The bytes of asBlob as an ANSI string: what a free-standing blob value
  // gives the mapper for a string column too, so that there is one form
  Stored := GetContentAsBlob;
  Result := string(Stored);
  // The mapper reads a string column back as an ANSI string
  if TBoldAnsiString(Result) <> Stored then
    raise EBold.CreateFmt(sMLStringNotInCodePage, [ClassName]);
end;

procedure TBAMLString.SetContentAsBlob(const NewValue: TBoldAnsiString);
var
  Encoded: UTF8String;
  Value: string;
  i, PartStart: integer;
begin
  if NewValue = '' then
    Value := ''
  else if NewValue[1] = AnsiChar(MLSeparator) then
  begin
    // UTF-8, from a blob column or, as the same bytes, from a string column
    SetLength(Encoded, Length(NewValue));
    Move(NewValue[1], Encoded[1], Length(NewValue));
    Value := UTF8ToString(Encoded);
  end
  else
  begin
    // The former form: name, byte 255, text, byte 255 for each language, in
    // the code page of the machine. Cut at the bytes, so that it is read
    // where that code page has no character 255 too.
    Value := '';
    PartStart := 1;
    for i := 1 to Length(NewValue) do
      if NewValue[i] = AnsiChar($FF) then
      begin
        Value := Value + MLSeparator + string(Copy(NewValue, PartStart, i - PartStart));
        PartStart := i + 1;
      end;
    // No byte 255: written where the code page is UTF-8, or no stored form
    // at all. As a string it is cut at character 255, or refused.
    if Value = '' then
      Value := string(NewValue);
  end;
  StringRepresentation[brMLString] := Value;
end;


procedure TBAMLString.ReceiveEventFromOwned(originator: TObject; originalEvent: TBoldEvent; const Args: array of const);
begin
  if originalEvent in beValueEvents then
    SendEvent(OriginalEvent);

  if OriginalEvent = bePrepareModify then
  begin
    StartModify;
    PreChange;
  end;

  if OriginalEvent = beCompleteModify then
    EndModify;
end;

function TBAMLString.GetStringBylanguage(LanguageName: String): TBAString;
var
  StrPos: integer;
  BoldString: TBAString;
begin
  ValidateLanguage(LanguageName, ClassName + '.GetStringByLanguage');
  if LanguageName = '' then
    LanguageName := BoldPrimaryLanguage(BoldSystem).AsString;
  StrPos := fMLStrings.IndexOf(LanguageName);
  if StrPos = -1 then
  begin
    BoldString := TBoldDomainElementClass(StringClass).CreateWithOwner(self) as TBAString;
    StrPos := fMLStrings.AddObject(languagename, BoldString);
  end;
  Result := TBAString(fMLStrings.Objects[StrPos])
end;

function TBAMLString.GetStringRepresentation(Representation: TBoldRepresentation): string;
var
  i: integer;
  DisplayLanguage: TBALanguage;
begin
  case Representation of
    brMLString: begin
      Result := '';
      for i := 0 to fMLStrings.count - 1 do
        result := result + MLSeparator + fMLStrings[i] + MLSeparator + TBAString(fMLStrings.Objects[i]).AsString;
    end;

    brDefault: begin
      if IsNull then
        result := ''
      else
      begin
        DisplayLanguage := BoldPrimaryLanguage(BoldSystem);
        result := GetStringByLanguage(DisplayLanguage.AsString).AsString;
        if result = '' then
        begin
          DisplayLanguage := BoldSecondaryLanguage(BoldSystem);
          result := GetStringByLanguage(DisplayLanguage.AsString).AsString;
          if result <> '' then
            result := format(BoldMLStringSecondaryFallBack, [DisplayLanguage.AsString, Result])
          else
          begin
            for i := 0 to BoldLanguageList.count - 1 do
            begin
              result := GetStringByLAnguage(BoldLanguageList[i].AsString).AsString;
              if result <> '' then
              begin
                result := format(BoldMLStringUnknownFallback, [BoldLanguageList[i].AsString, result]);
                break;
              end;
            end;
          end;
        end;
      end;
    end;

    else
      result := inherited GetStringRepresentation(Representation);
  end;
end;

// The position of the next separator from Start on, or one past the end
function NextMLSeparator(const Value: string; Start: integer): integer;
begin
  Result := Start;
  while (Result <= Length(Value)) and (Value[Result] <> MLSeparator) do
    Inc(Result);
end;

procedure TBAMLString.InternalSetDataValue(Representation:TBoldRepresentation; Value: String);
var
  Lang, LangValue, Former: String;
  StringContent: IBoldStringContent;
  i, PartStart, TextStart: integer;
begin
  SetToNonNull;
  case Representation of
    brMLString: begin
      if not assigned(fMLStrings) then
        fMLStrings := TStringList.create;

      while fMLStrings.Count > 0 do
      begin
        fMLStrings.Objects[0].Free;
        fMLStrings.Delete(0);
      end;

      // The former form of this representation had character 255 after
      // each part
      if (Value <> '') and (Value[1] <> MLSeparator) then
      begin
        Former := Value;
        Value := '';
        PartStart := 1;
        for i := 1 to Length(Former) do
          if Former[i] = MLFormerSeparator then
          begin
            Value := Value + MLSeparator + Copy(Former, PartStart, i - PartStart);
            PartStart := i + 1;
          end;
        // Without any separator it would be taken for a string without
        // languages
        if Value = '' then
          raise EBold.CreateFmt(sMLStringNotStoredForm, [ClassName]);
      end;
      // separator, name, separator, text for each language
      i := 1;
      while i <= Length(Value) do
      begin
        TextStart := NextMLSeparator(Value, i + 1);
        if TextStart > Length(Value) then
          raise EBold.CreateFmt(sMLStringNotStoredForm, [ClassName]);
        Lang := Copy(Value, i + 1, TextStart - i - 1);
        PartStart := NextMLSeparator(Value, TextStart + 1);
        LangValue := Copy(Value, TextStart + 1, PartStart - TextStart - 1);
        GetStringBylanguage(Lang).ProxyInterface(IBoldStringContent, bdepContents, StringContent);
        StringContent.asString := LangValue;
        i := PartStart;
      end;
      Changed(beValueChanged, []);
    end;
    brDefault:
      GetStringByLanguage(BoldPrimaryLanguage(BoldSystem).AsString).AsString := Value
  end;
end;

procedure TBAMLString.SetStringRepresentation(Representation: TBoldRepresentation; const Value: string);
begin
  if representation in [brMLString, brDefault] then
    InternalSetDataValue(representation, Value)
  else
    inherited;
end;

procedure TBAMLString.DefaultSubscribe(Subscriber: TBoldSubscriber; requestedEvent: TBoldEvent = breReEvaluate);
begin
  inherited;
  BoldPrimaryLanguage(BoldSystem).DefaultSubscribe(Subscriber, requestedEvent);
  BoldSecondaryLanguage(BoldSystem).DefaultSubscribe(Subscriber, requestedEvent);
end;

procedure TBAMLString.SubscribeToLanguage(Language: String; Subscriber: TBoldSubscriber; requestedEvent: TBoldEvent);
begin
  ValidateLanguage(Language, ClassName + '.SubscribeToLanguage');
  GetStringBylanguage(Language).DefaultSubscribe(Subscriber, requestedEvent);
end;

function TBAMLString.GetStreamName: string;
begin
  Result := BoldContentName_Blob;
end;

procedure TBAMLString.SubscribeToStringRepresentation(
  Representation: TBoldRepresentation; Subscriber: TBoldSubscriber;
  RequestedEvent: TBoldEvent = breReEvaluate);
var
  Language: TBALanguage;
function SubscribeAndTestEmpty: Boolean;
var
  temp: TBAString;
begin
  temp := GetStringByLanguage(Language.AsString);
  temp.DefaultSubscribe(subscriber, requestedEvent);
  Language.DefaultSubscribe(subscriber, requestedEvent);
  result := temp.AsString = '';
end;

begin
  case Representation of
    brDefault: begin
      DefaultSubscribe(Subscriber, RequestedEvent);
      Language := BoldPrimaryLanguage(self.BoldSystem);
      if subscribeandTestEmpty then
      begin
        Language := BoldSecondaryLanguage(self.BoldSystem);
        SubscribeAndTestEmpty;
      end;
    end
    else
      inherited;
  end;
end;

function TBAMLString.StringClass: TBAStringClass;
begin
  result := TBAMLSubString;
end;

function TBAMLString.ValidateCharacter(C: Char; Representation: TBoldRepresentation): Boolean;
begin
  if fMLStrings.count > 0 then
    result := (fMlStrings.Objects[0] as TBAString).ValidateCharacter(c, representation)
  else
    result := inherited ValidateCharacter(c, representation);
end;

function TBAMLString.ValidateString(const Value: string;
  Representation: TBoldRepresentation): Boolean;
begin
  if fMLStrings.count > 0 then
    result := (fMlStrings.Objects[0] as TBAString).ValidateString(Value, representation)
  else
    result := inherited ValidateString(value, representation);
end;

procedure TBALanguage.Initialize;
var
  y: TBAvalueSetValueList;
  x: TBAvalueSetValue;
begin
  inherited;
  y := Values;

  if assigned(y) then
  begin
    x := y.FindByInteger(0);
    if not assigned(x) then
      x := y.GetFirstvalue;
    if assigned(x) then
      ContentAsInteger := x.AsInteger
    else
      SetContentToNull;
  end else
    SetContentToNull;
end;

procedure TBAMLString.Initialize;
begin
  inherited;
  fMlStrings := TStringList.create;
end;

procedure TBAMLValueSetValue.SubscribeToStringRepresentation(
  Representation: TBoldRepresentation; Subscriber: TBoldSubscriber;
  RequestedEvent: TBoldEvent);
begin
  if representation in [1..FStringRepresentations.Count] then
    fStringRepresentations[Representation - 1].SubscribeToStringRepresentation(brDefault, subscriber, requestedEvent)
  else
    raise EBold.CreateFmt('%s: Representation not supported %d', [ClassName, representation]);
end;

procedure TBAMLValueSet.SubscribeToStringRepresentation(
  Representation: TBoldRepresentation; Subscriber: TBoldSubscriber;
  RequestedEvent: TBoldEvent);
begin
  Values[AsInteger].SubscribeToStringRepresentation(Representation, subscriber, requestedEvent);
end;

function TBAMLString.ReceiveQueryFromOwned(Originator: TObject;
  OriginalEvent: TBoldEvent; const Args: array of const;
  Subscriber: TBoldSubscriber): Boolean;
begin
  result := true;
  if OriginalEvent = bqMayModify then
    result := CanModify;
end;

procedure TBAMLString.AssignContentValue(const Source: IBoldValue);
var
  s: IBoldBlobContent;
begin
  if source.QueryInterface(IBoldBlobContent, S) = S_OK then
  begin
    if s.IsNull then
      SetContentToNull
    else
      SetContentAsBlob(s.asBlob);
  end
  else
    raise EBold.CreateFmt(sUnknownTypeOfSource, [classname, 'AssignContentValue']); // do not localize
end;

{ TBoldMLString_Proxy }

function TBAMLString_Proxy.GetContentAsBlob: TBoldAnsiString;
begin
  Result := ProxedMLString.GetContentAsBlob;
end;

procedure TBAMLString_Proxy.SetContentAsBlob(const NewValue: TBoldAnsiString);
begin
  ProxedMLString.SetContentAsBlob(NewValue);
end;

function TBAMLString_Proxy.GetStoredContentAsString: String;
begin
  Result := ProxedMLString.GetContentAsStoredString;
end;

function TBAMLString_Proxy.GetContentAsString: String;
begin
  // The inherited method answers the plain value of the string, which a
  // multi-language string never fills
  Result := ProxedMLString.StringRepresentation[brMLString];
end;

procedure TBAMLString_Proxy.BeginSupressEvents;
begin
  // A blob holds back the events of its stream while the mapper writes to
  // it. A multi-language string has no stream.
end;

procedure TBAMLString_Proxy.EndSupressEvents;
begin
end;

function TBAMLString_Proxy.GetBlobAsStream: TStream;
begin
  raise EBold.CreateFmt('%s: a multi-language string has no stream', [ClassName]);
end;

function TBAMLString_Proxy.GetProxedMLString: TBAMLString;
begin
  result := ProxedMember as TBAMLString;
end;

// Same per-class proxy cache pattern as TBAString_Proxy/TBAUnicodeString_Proxy:
// the inherited MakeProxy uses the PARENT's class-var cache and would hand out
// a recycled TBAString_Proxy, which does not implement IBoldBlobContent.
class function TBAMLString_Proxy.MakeProxy(ProxedMember: TBoldMember;
  Mode: TBoldDomainElementProxyMode): TBoldMember_Proxy;
begin
  Result := fLastUsed[Mode];
  // Reuse proxy if we hold the only reference
  if Assigned(Result) and (Result.RefCount = 1) then
  begin
    Result.Retarget(ProxedMember, Mode);
  end
  else
  begin
    Result := Create(ProxedMember, Mode);
    fLastUsed[Mode] := Result;
    fLastUsedAsInterface[Mode] := Result;  // Inc refcount
  end;
end;

function TBAMLString.GetProxy(Mode: TBoldDomainElementProxyMode): TBoldMember_Proxy;
begin
  // The inherited method makes the proxy of a plain string, which has no
  // blob content: the blob mapper could neither save nor read the string
  result := TBAMLString_Proxy.MakeProxy(self, Mode);
end;

function TBAMLString.ProxyInterface(const IId: TGUID; Mode: TBoldDomainElementProxyMode; out Obj): Boolean;
begin
  if IsEqualGuid(IID, IBoldBlobContent) then
  begin
    // Merge 92196d9 hardcoded TBAString_Proxy here, which does not implement
    // IBoldBlobContent - the request then ALWAYS raised. TBAMLString_Proxy
    // delegates the interface to the proxied ML string.
    result := TBAMLString_Proxy.MakeProxy(self, Mode).GetInterface(IID, obj);
    if not result then
      raise EBoldInternal.CreateFmt(sProxyClassDidntImplementInterface, [ClassName]);
  end
  else
    result := inherited ProxyInterface(IID, Mode, Obj);
end;

{ TBAMLSubString }

function TBAMLSubString.StartModify: Boolean;
var
  OwningMember: TBoldMember;
begin
  if (OwningElement is TBoldMember) then
  begin
    if not (BoldPersistenceState in [bvpsCurrent, bvpsModified, bvpsTransient, bvpsInvalid]) then
      StateError('StartModify');
    result := CanModify;
    OwningMember := (OwningElement as TBoldMember);
    if result and assigned(OwningMember.BoldSystem) and assigned(OwningMember.OwningObject) and
       assigned(OwningMember.BoldSystem.PessimisticLockHandler) and
       not OwningMember.BoldMemberRTInfo.IsDerived then
      result := OwningMember.BoldSystem.PessimisticLockHandler.LockElement(OwningMember);
    if result then
    begin
      if assigned(OwningMember.OwningObject) and not OwningMember.BoldSystem.InTransaction and StoreInUndo then
        OwningMember.BoldSystem.UndoHandler.HandleMember(OwningMember.OwningObject.AsIBoldObjectContents[bdepContents],
                                                                        OwningMember.BoldMemberRTInfo.Index, OwningMember.AsIBoldValue[bdepContents]);
      DoStartModify;
    end;
  end
  else
    result := inherited StartModify;
end;

function TBAMLValueSet.CompareToEnumLiteral(const str: String): Boolean;
var
  i: integer;
  LangRepr: String;
begin
  result := false;
  for i := 0 to BoldLanguageList.Count-1 do
  begin
    LangRepr := StringRepresentationByLanguage[brDefault, BoldLanguageList[i].AsString];
    LangRepr := BoldExpandName(LangRepr, '', xtExpression, -1, nccTrue);
    result := result or SameText(LangRepr, Str);
    if Result then
      exit;
  end;
end;

initialization
  with BoldMemberTypes do
  begin
    AddMemberTypeDescriptor(TBALanguage, alConcrete);
    AddMemberTypeDescriptor(TBAMLValueSet, alConcrete);
    AddMemberTypeDescriptor(TBAMLString, alConcrete);
    AddMemberTypeDescriptor(TBAMLSubString, alConcrete);
  end;

finalization
  if BoldMemberTypesAssigned then
    with BoldMemberTypes do
    begin
      RemoveDescriptorByClass(TBALanguage);
      RemoveDescriptorByClass(TBAMLValueSet);
      RemoveDescriptorByClass(TBAMLString);
      RemoveDescriptorByClass(TBAMLSubString);
    end;
  _Systems.Free;
  if assigned(_PrimaryLanguages) then
    while _PrimaryLanguages.Count > 0 do
    begin
      TObject(_PrimaryLanguages[0]).Free;
      _PrimaryLanguages.Delete(0);
    end;
  _PrimaryLanguages.Free;

  if assigned(_SecondaryLanguages) then
    while _SecondaryLanguages.Count > 0 do
    begin
      TObject(_SecondaryLanguages[0]).Free;
      _SecondaryLanguages.Delete(0);
    end;
  _SecondaryLanguages.Free;
  FreeAndNil(_BoldLanguageList);

end.
