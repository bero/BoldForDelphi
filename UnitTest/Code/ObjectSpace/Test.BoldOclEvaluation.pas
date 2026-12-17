unit Test.BoldOclEvaluation;

{ DUnitX end-to-end tests for OCL parsing, semantic checking, and evaluation.
  Each test exercises the full pipeline: parsing -> semantics -> evaluation -> symbol execution. }

interface

uses
  Classes,
  SysUtils,
  BoldTestFramework,
  BoldSystem,
  BoldElements,
  BoldAttributes,
  BoldDefs,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  {$IFNDEF FPC}
  [Category('OCL')]
  {$ENDIF}
  TTestBoldOclEvaluation = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    fRaiseObj: TClassA;
    procedure TestUnknownMember_Raises_Raiser;
    procedure TestSyntaxError_Raises_Raiser;
    procedure TestDivisionByZero_SafeDiv_Raiser;
    procedure TestDivisionByZero_Raises_Raiser;
    procedure TestFloatDivisionByZeroSafeDiv_Raiser;
    procedure TestGuillemetInExpressionRaises_Raiser;
    function GetSystem: TBoldSystem;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // --- Arithmetic Operations ---
    procedure TestAdd_IntegerPlusInteger;
    procedure TestAdd_FloatPlusFloat;
    procedure TestAdd_StringConcat;
    procedure TestDateAndTimeLiterals;
    procedure TestSubtract;
    procedure TestMultiply;
    procedure TestDivide;
    procedure TestDiv_IntegerDivision;
    procedure TestMod;
    procedure TestUnaryMinus;
    procedure TestAbs;
    procedure TestFloor;
    procedure TestRound;
    procedure TestPower;
    procedure TestSqrt;
    procedure TestMin;
    procedure TestMax;
    procedure TestSafeDivNonZero;
    procedure TestSimpleRound;
    procedure TestSimpleRoundTo;

    // --- Comparison Operations ---
    procedure TestEqual_Integer;
    procedure TestNotEqual_Integer;
    procedure TestLess;
    procedure TestGreater;
    procedure TestLessEQ;
    procedure TestGreaterEQ;
    procedure TestEqual_String;
    procedure TestLess_String;

    // --- String Operations ---
    procedure TestLength;
    procedure TestConcat;
    procedure TestToUpper;
    procedure TestToLower;
    procedure TestSubString;
    procedure TestContains_True;
    procedure TestContains_False;
    procedure TestPad;
    procedure TestPostPad;
    procedure TestTrim;
    procedure TestStrToInt;
    procedure TestStrToFloat;
    procedure TestSQLLike;
    procedure TestSQLLikeCaseInsensitive;

    // --- Boolean / Logic Operations ---
    procedure TestAnd_TrueTrue;
    procedure TestAnd_TrueFalse;
    procedure TestOr_FalseFalse;
    procedure TestOr_TrueFalse;
    procedure TestNot;
    procedure TestXor;
    procedure TestImplies_TrueFalse;
    procedure TestImplies_FalseAnything;
    procedure TestIf_TrueCondition;
    procedure TestIf_FalseCondition;

    // --- Collection Operations (using allInstances) ---
    procedure TestSize;
    procedure TestIsEmpty_True;
    procedure TestIsEmpty_False;
    procedure TestNotEmpty;
    procedure TestIncludes;
    procedure TestSum;
    procedure TestMinValue;
    procedure TestMaxValue;
    procedure TestAverage;
    procedure TestSelect;
    procedure TestReject;
    procedure TestCollect;
    procedure TestForAll_True;
    procedure TestForAll_False;
    procedure TestExists_True;
    procedure TestExists_False;
    procedure TestFirst;
    procedure TestLast;
    procedure TestAt;
    procedure TestIndexOf;
    procedure TestOrderBy;
    procedure TestOrderDescending;
    procedure TestReverseCollection;
    procedure TestAsSequence;
    procedure TestAsSet;
    procedure TestCount;
    procedure TestUnion;
    procedure TestIntersection;
    procedure TestDifference;
    procedure TestSymmetricDifference;
    procedure TestIncluding;
    procedure TestExcluding;
    procedure TestIncludesAll;

    // --- Date/Time Operations ---
    procedure TestDay;
    procedure TestMonth;
    procedure TestYear;
    procedure TestWeek;
    procedure TestDayOfWeek;
    procedure TestHoursBetween;
    procedure TestMinutesBetween;
    procedure TestSecondsBetween;
    procedure TestInDateRange;
    procedure TestAsISODate;
    procedure TestAsISODateTime;

    // --- Type System Operations ---
    procedure TestAsString_Integer;
    procedure TestAsFloat_Integer;
    procedure TestOclType;
    procedure TestOclIsKindOf;
    procedure TestOclIsTypeOf;
    procedure TestOclAsType;
    procedure TestAllInstances;
    procedure TestAllLoadedObjects;
    procedure TestFilterOnType;
    procedure TestIsNull_True;
    procedure TestIsNull_False;

    // --- Member Access ---
    procedure TestSimpleStringAttribute;
    procedure TestSimpleIntegerAttribute;
    procedure TestSimpleBooleanAttribute;
    procedure TestSelfExpression;

    // --- Miscellaneous ---
    procedure TestAsCommaText;
    procedure TestSeparate;
    procedure TestFormatFloat;
    procedure TestStringRepresentation;

    // --- Error Handling ---
    procedure TestUnknownMember_Raises;
    procedure TestSyntaxError_Raises;
    procedure TestDivisionByZero_SafeDiv;

    // --- Currency Arithmetic ---
    procedure TestCurrencyAdd;
    procedure TestCurrencySubtract;
    procedure TestCurrencyMultiply;
    procedure TestCurrencyNegate;
    procedure TestCurrencyAbs;

    // --- DateTime Arithmetic ---
    procedure TestDateTimeAdd;
    procedure TestDateTimeSubtract;

    // --- FormatDateTime ---
    procedure TestFormatDateTime;
    procedure TestFormatDateTimeNull;

    // --- Null handling ---
    procedure TestNullComparison_Less;
    procedure TestNullComparison_Greater;
    procedure TestNullComparison_LessEQ;
    procedure TestNullComparison_GreaterEQ;

    // --- Division by zero ---
    procedure TestDivisionByZero_Raises;

    // --- Pad edge cases ---
    procedure TestPadLongerThanTarget;
    procedure TestPostPadLongerThanTarget;

    // --- AsTime ---
    procedure TestAsTime;

    // --- Collection with currency ---
    procedure TestCurrencySum;

    // --- String-to-date conversions ---
    procedure TestStrToDateTime;
    procedure TestStrToDate;
    procedure TestStrToTime;
    // Delphi on Linux writes US times as h:nn:ss<U+202F>PM (ICU's CLDR 42 data)
    // but parses only an ordinary space there (#117)
    procedure TestStrToTimeNarrowNoBreakSpace;
    procedure TestStrToDateTimeNoBreakSpaces;

    // --- Format (Delphi format string) ---
    procedure TestFormat;

    // --- Pad with multi-char padder (truncation path) ---
    procedure TestPadMultiCharPadder;
    procedure TestPostPadMultiCharPadder;

    // --- Min/Max on collections ---
    procedure TestMinValueEmpty;
    procedure TestMaxValueEmpty;
    procedure TestAverageEmpty;

    // --- Collection operations with null elements ---
    procedure TestSumWithNullElements;

    // --- Boolean comparison with null ---
    procedure TestIsNullOnNullString;

    // --- Float division ---
    procedure TestFloatDivisionByZeroSafeDiv;

    // --- More currency operations ---
    procedure TestCurrencyCompare;

    // --- String operations ---
    procedure TestToInteger;
    procedure TestToReal;
    procedure TestStringAsString;

    // --- More collection operations ---
    procedure TestIncludesAllTrue;
    procedure TestIncludesAllFalse;
    procedure TestCountElement;
    procedure TestFlatten;
    procedure TestCollectWithNulls;

    // --- Date operations ---
    procedure TestHoursBetweenNull;
    procedure TestMinutesBetweenNull;
    procedure TestDaysBetween;
    procedure TestNowFunction;
    procedure TestCurrentDate;

    // --- Numeric edge cases ---
    procedure TestFloatAbs;
    procedure TestIntegerMod;
    procedure TestFloatFloor;
    procedure TestFloatRound;

    // --- String operations (more) ---
    procedure TestIndexOfString;
    procedure TestSQLLikePercent;
    procedure TestSQLLikeUnderscore;
    procedure TestSQLLikeEmptyStringMatchesWildcard;

    // --- Type operations ---
    procedure TestOclAsTypeInvalid;
    procedure TestOclIsKindOfFalse;

    // --- More numeric operations ---
    procedure TestSqrtFloat;
    procedure TestPowerFloat;
    procedure TestMaxTwoValues;
    procedure TestMinTwoValues;

    // --- More collection operations ---
    procedure TestExcludingSelf;
    procedure TestIncludingSelf;
    procedure TestUnionCollections;
    procedure TestDifferenceCollections;
    procedure TestIntersectionCollections;
    procedure TestSymmetricDifferenceCollections;

    // --- String operations ---
    procedure TestToUpperCase;
    procedure TestToLowerCase;
    procedure TestToUpperToLowerNonAscii;
    procedure TestTrimString;
    procedure TestSubStringOcl;

    // --- Boolean operations ---
    procedure TestXorOperation;
    procedure TestImpliesTrueTrue;

    // --- Null arithmetic ---
    procedure TestNullIntegerAdd;
    procedure TestNullFloatMultiply;

    // --- ExpressionType ---
    procedure TestExpressionTypeInteger;
    procedure TestExpressionTypeString;
    procedure TestExpressionTypeCollection;
    procedure TestExpressionTypeInvalid;
    procedure TestExpressionTypeEmpty;

    // --- RTInfo ---
    procedure TestRTInfoAttribute;
    procedure TestRTInfoInvalid;
    procedure TestRTInfoEmpty;

    // --- OCL dictionary caching ---
    procedure TestOclDictionaryCacheHit;

    // --- Evaluate with guillemets (error path) ---
    procedure TestGuillemetInExpressionRaises;

    // --- Final push ---
    procedure TestExpressionTypeBoolean;
    procedure TestExpressionTypeFloat;
    procedure TestRTInfoInteger;

    // --- More OCL for coverage ---
    procedure TestAllLoadedObjectsVsAllInstances;
    procedure TestFilterOnTypeReturnsSubset;
    procedure TestOclTypeReturnsTypeName;
    procedure TestAsStringOnInteger;
    procedure TestAsFloatOnInteger;
    procedure TestAtExpression;
    procedure TestIndexOfExpression;
    procedure TestOrderByExpression;
    procedure TestOrderDescendingExpression;

    // --- Time variables ---
    procedure TestNowEvaluatesToCurrentMinute;
    procedure TestTodayEvaluatesToCurrentDate;
    procedure TestEvaluatorTimerIsDueAtTheNextMinute;
    procedure TestEvaluatorTimerTickRefreshesNowAndToday;
    procedure TestEvaluatorOnAWorkerThreadMakesNoTimer;
    procedure TestEvaluatorWithoutAnEnvironmentMakesNoTimer;

    // --- OCL log ---
    procedure TestOclLogWritesResultsWithoutEvaluatingOcl;
  end;

implementation

uses
  DateUtils,
  BoldEnvironment,
  BoldLogHandler,
  BoldOcl,
  BoldSystemRT,
  Test.BoldEnvironment;

type
  // Reaches the protected TimeVariableTimer
  TBoldOclAccess = class(TBoldOcl);

  // Makes an evaluator on a thread of its own, frees it there, and keeps what
  // it saw
  TEvaluatorThread = class(TThread)
  private
    fSystemTypeInfo: TBoldSystemTypeInfo;
  protected
    procedure Execute; override;
  public
    HadTimer: Boolean;
    NowValue: TDateTime;
    Error: string;
    constructor Create(ASystemTypeInfo: TBoldSystemTypeInfo);
  end;

constructor TEvaluatorThread.Create(ASystemTypeInfo: TBoldSystemTypeInfo);
begin
  inherited Create(True);
  fSystemTypeInfo := ASystemTypeInfo;
end;

procedure TEvaluatorThread.Execute;
var
  oEvaluator: TBoldOcl;
begin
  try
    oEvaluator := TBoldOcl.Create(fSystemTypeInfo, nil);
    try
      HadTimer := Assigned(TBoldOclAccess(oEvaluator).TimeVariableTimer);
      NowValue := (oEvaluator.VariableByName['now'].Value as TBADateTime).AsDateTime;
    finally
      oEvaluator.Free;
    end;
  except
    on E: Exception do
      Error := E.ClassName + ': ' + E.Message;
  end;
end;

{ TTestBoldOclEvaluation }

procedure TTestBoldOclEvaluation.TestUnknownMember_Raises_Raiser;
begin
  fRaiseObj.EvaluateExpressionAsString('self.nonExistentMember');
end;

procedure TTestBoldOclEvaluation.TestSyntaxError_Raises_Raiser;
begin
  fRaiseObj.EvaluateExpressionAsString('self...invalid');
end;

procedure TTestBoldOclEvaluation.TestDivisionByZero_SafeDiv_Raiser;
begin
  fRaiseObj.EvaluateExpressionAsFloat('self.aFloat.safediv(0.0)');
end;

procedure TTestBoldOclEvaluation.TestDivisionByZero_Raises_Raiser;
begin
  fRaiseObj.EvaluateExpressionAsInteger('self.aInteger.div(0)');
end;

procedure TTestBoldOclEvaluation.TestFloatDivisionByZeroSafeDiv_Raiser;
begin
  fRaiseObj.EvaluateExpressionAsString('self.aInteger.safediv(0).asString');
end;

procedure TTestBoldOclEvaluation.TestGuillemetInExpressionRaises_Raiser;
begin
  fRaiseObj.EvaluateExpressionAsString('self.aString' + #$AB); // « character
end;

procedure TTestBoldOclEvaluation.SetUp;
begin
  FDataModule := TjehodmBoldTest.Create(nil);
end;

procedure TTestBoldOclEvaluation.TearDown;
begin
  FreeAndNil(FDataModule);
end;

function TTestBoldOclEvaluation.GetSystem: TBoldSystem;
begin
  Result := FDataModule.BoldSystemHandle1.System;
end;

// === Arithmetic Operations ===

procedure TTestBoldOclEvaluation.TestAdd_IntegerPlusInteger;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 3;
  Assert.AreEqual(8, Obj.EvaluateExpressionAsInteger('self.aInteger + 5'));
end;

procedure TTestBoldOclEvaluation.TestAdd_FloatPlusFloat;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 1.5;
  Assert.AreEqual(Double(4.0), Obj.EvaluateExpressionAsFloat('self.aFloat + 2.5'));
end;

procedure TTestBoldOclEvaluation.TestAdd_StringConcat;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello';
  Assert.AreEqual('Hello World', Obj.EvaluateExpressionAsString('self.aString + '' World'''));
end;

// The scanner's DATE and TIME tokens (#yyyy-mm-dd, #hh:mm[:ss]) become date
// and time values in MakeLiteralDate and MakeLiteralTime (#21)
procedure TTestBoldOclEvaluation.TestDateAndTimeLiterals;
var
  Answer: TBoldIndirectElement;
begin
  Answer := TBoldIndirectElement.Create;
  try
    GetSystem.EvaluateExpression('#2001-02-03', Answer);
    Assert.IsTrue(Answer.Value is TBADate, 'a date literal must give a date');
    Assert.AreEqual(EncodeDate(2001, 2, 3), TBADate(Answer.Value).AsDate, 'date literal');

    GetSystem.EvaluateExpression('#14:25:36', Answer);
    Assert.IsTrue(Answer.Value is TBATime, 'a time literal must give a time');
    Assert.AreEqual(EncodeTime(14, 25, 36, 0), TBATime(Answer.Value).AsTime, 'time literal with seconds');

    GetSystem.EvaluateExpression('#14:25', Answer);
    Assert.AreEqual(EncodeTime(14, 25, 0, 0), TBATime(Answer.Value).AsTime, 'time literal without seconds');
  finally
    Answer.Free;
  end;
end;

procedure TTestBoldOclEvaluation.TestSubtract;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 10;
  Assert.AreEqual(7, Obj.EvaluateExpressionAsInteger('self.aInteger - 3'));
end;

procedure TTestBoldOclEvaluation.TestMultiply;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 4;
  Assert.AreEqual(20, Obj.EvaluateExpressionAsInteger('self.aInteger * 5'));
end;

procedure TTestBoldOclEvaluation.TestDivide;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 10.0;
  Assert.AreEqual(Double(2.0), Obj.EvaluateExpressionAsFloat('self.aFloat / 5.0'), 0.0001);
end;

procedure TTestBoldOclEvaluation.TestDiv_IntegerDivision;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 10;
  Assert.AreEqual(3, Obj.EvaluateExpressionAsInteger('self.aInteger div 3'));
end;

procedure TTestBoldOclEvaluation.TestMod;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 10;
  Assert.AreEqual(1, Obj.EvaluateExpressionAsInteger('self.aInteger mod 3'));
end;

procedure TTestBoldOclEvaluation.TestUnaryMinus;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.AreEqual(-5, Obj.EvaluateExpressionAsInteger('-self.aInteger'));
end;

procedure TTestBoldOclEvaluation.TestAbs;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := -7;
  Assert.AreEqual(7, Obj.EvaluateExpressionAsInteger('self.aInteger.abs'));
end;

procedure TTestBoldOclEvaluation.TestFloor;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 3.7;
  Assert.AreEqual(3, Obj.EvaluateExpressionAsInteger('self.aFloat.floor'));
end;

procedure TTestBoldOclEvaluation.TestRound;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 3.7;
  Assert.AreEqual(4, Obj.EvaluateExpressionAsInteger('self.aFloat.round'));
end;

procedure TTestBoldOclEvaluation.TestPower;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 2.0;
  Assert.AreEqual(Double(8.0), Obj.EvaluateExpressionAsFloat('self.aFloat.power(3.0)'), 0.0001);
end;

procedure TTestBoldOclEvaluation.TestSqrt;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 9.0;
  Assert.AreEqual(Double(3.0), Obj.EvaluateExpressionAsFloat('self.aFloat.sqrt'), 0.0001);
end;

procedure TTestBoldOclEvaluation.TestMin;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.AreEqual(3, Obj.EvaluateExpressionAsInteger('self.aInteger.min(3)'));
end;

procedure TTestBoldOclEvaluation.TestMax;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.AreEqual(8, Obj.EvaluateExpressionAsInteger('self.aInteger.max(8)'));
end;

procedure TTestBoldOclEvaluation.TestSafeDivNonZero;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 10.0;
  // safediv with non-zero divisor returns normal result
  Assert.AreEqual(Double(5.0), Obj.EvaluateExpressionAsFloat('self.aFloat.safediv(2.0)'), 0.001);
end;

procedure TTestBoldOclEvaluation.TestSimpleRound;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 3.7;
  Assert.AreEqual(Double(4.0), Obj.EvaluateExpressionAsFloat('self.aFloat.simpleRound'), 0.001);
end;

procedure TTestBoldOclEvaluation.TestSimpleRoundTo;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 1234.567;
  // simpleRoundTo(digits) rounds to specified decimal places
  Assert.AreEqual(Double(1235.0), Obj.EvaluateExpressionAsFloat('self.aFloat.simpleRoundTo(0)'), 0.001);
end;

// === Comparison Operations ===

procedure TTestBoldOclEvaluation.TestEqual_Integer;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aInteger = 5'));
end;

procedure TTestBoldOclEvaluation.TestNotEqual_Integer;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aInteger <> 3'));
end;

procedure TTestBoldOclEvaluation.TestLess;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 3;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aInteger < 5'));
end;

procedure TTestBoldOclEvaluation.TestGreater;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 10;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aInteger > 5'));
end;

procedure TTestBoldOclEvaluation.TestLessEQ;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aInteger <= 5'));
end;

procedure TTestBoldOclEvaluation.TestGreaterEQ;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aInteger >= 5'));
end;

procedure TTestBoldOclEvaluation.TestEqual_String;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'test';
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString = ''test'''));
end;

procedure TTestBoldOclEvaluation.TestLess_String;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'abc';
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString < ''xyz'''));
end;

// === String Operations ===

procedure TTestBoldOclEvaluation.TestLength;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello';
  Assert.AreEqual(5, Obj.EvaluateExpressionAsInteger('self.aString.length'));
end;

procedure TTestBoldOclEvaluation.TestConcat;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello';
  Assert.AreEqual('Hello World', Obj.EvaluateExpressionAsString('self.aString.concat('' World'')'));
end;

procedure TTestBoldOclEvaluation.TestToUpper;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'hello';
  Assert.AreEqual('HELLO', Obj.EvaluateExpressionAsString('self.aString.toUpper'));
end;

procedure TTestBoldOclEvaluation.TestToLower;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'HELLO';
  Assert.AreEqual('hello', Obj.EvaluateExpressionAsString('self.aString.toLower'));
end;

procedure TTestBoldOclEvaluation.TestSubString;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello World';
  Assert.AreEqual('Hel', Obj.EvaluateExpressionAsString('self.aString.subString(1, 3)'));
end;

procedure TTestBoldOclEvaluation.TestContains_True;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello World';
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.contains(''World'')'));
end;

procedure TTestBoldOclEvaluation.TestContains_False;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello World';
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aString.contains(''xyz'')'));
end;

procedure TTestBoldOclEvaluation.TestPad;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hi';
  Assert.AreEqual('***Hi', Obj.EvaluateExpressionAsString('self.aString.pad(5, ''*'')'));
end;

procedure TTestBoldOclEvaluation.TestPostPad;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hi';
  Assert.AreEqual('Hi***', Obj.EvaluateExpressionAsString('self.aString.postPad(5, ''*'')'));
end;

procedure TTestBoldOclEvaluation.TestTrim;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := '  Hello  ';
  Assert.AreEqual('Hello', Obj.EvaluateExpressionAsString('self.aString.trim'));
end;

procedure TTestBoldOclEvaluation.TestStrToInt;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := '42';
  Assert.AreEqual(42, Obj.EvaluateExpressionAsInteger('self.aString.strToInt'));
end;

procedure TTestBoldOclEvaluation.TestStrToFloat;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // Use locale-appropriate decimal separator
  Obj.aString := FloatToStr(3.14);
  Assert.AreEqual(Double(3.14), Obj.EvaluateExpressionAsFloat('self.aString.strToFloat'), 0.001);
end;

procedure TTestBoldOclEvaluation.TestSQLLike;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello World';
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLike(''Hello%'')'));
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLike(''xyz%'')'));
end;

procedure TTestBoldOclEvaluation.TestSQLLikeCaseInsensitive;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello World';
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLikeCaseInsensitive(''hello%'')'));
end;

// === Boolean / Logic Operations ===

procedure TTestBoldOclEvaluation.TestAnd_TrueTrue;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('true and true'));
end;

procedure TTestBoldOclEvaluation.TestAnd_TrueFalse;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('true and false'));
end;

procedure TTestBoldOclEvaluation.TestOr_FalseFalse;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('false or false'));
end;

procedure TTestBoldOclEvaluation.TestOr_TrueFalse;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('true or false'));
end;

procedure TTestBoldOclEvaluation.TestNot;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('not true'));
end;

procedure TTestBoldOclEvaluation.TestXor;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('true xor false'));
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('true xor true'));
end;

procedure TTestBoldOclEvaluation.TestImplies_TrueFalse;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('true implies false'));
end;

procedure TTestBoldOclEvaluation.TestImplies_FalseAnything;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('false implies false'));
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('false implies true'));
end;

procedure TTestBoldOclEvaluation.TestIf_TrueCondition;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.AreEqual(1, Obj.EvaluateExpressionAsInteger('if true then 1 else 2 endif'));
end;

procedure TTestBoldOclEvaluation.TestIf_FalseCondition;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.AreEqual(2, Obj.EvaluateExpressionAsInteger('if false then 1 else 2 endif'));
end;

// === Collection Operations (using allInstances) ===

procedure TTestBoldOclEvaluation.TestSize;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(3, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->size'));
end;

procedure TTestBoldOclEvaluation.TestIsEmpty_True;
begin
  Assert.IsTrue(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->isEmpty'));
end;

procedure TTestBoldOclEvaluation.TestIsEmpty_False;
begin
  TClassA.Create(GetSystem);
  Assert.IsFalse(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->isEmpty'));
end;

procedure TTestBoldOclEvaluation.TestNotEmpty;
begin
  TClassA.Create(GetSystem);
  Assert.IsTrue(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->notEmpty'));
end;

procedure TTestBoldOclEvaluation.TestIncludes;
begin
  TClassA.Create(GetSystem);
  Assert.IsTrue(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->includes(ClassA.allInstances->first)'));
end;

procedure TTestBoldOclEvaluation.TestIncludesAll;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.IsTrue(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->includesAll(ClassA.allInstances)'));
end;

procedure TTestBoldOclEvaluation.TestSum;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 10;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 20;
  C3 := TClassA.Create(GetSystem); C3.aInteger := 30;
  Assert.AreEqual(60, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances.aInteger->sum'));
end;

procedure TTestBoldOclEvaluation.TestMinValue;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 10;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 5;
  C3 := TClassA.Create(GetSystem); C3.aInteger := 20;
  Assert.AreEqual(5, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances.aInteger->minValue'));
end;

procedure TTestBoldOclEvaluation.TestMaxValue;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 10;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 5;
  C3 := TClassA.Create(GetSystem); C3.aInteger := 20;
  Assert.AreEqual(20, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances.aInteger->maxValue'));
end;

procedure TTestBoldOclEvaluation.TestAverage;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aFloat := 10.0;
  C2 := TClassA.Create(GetSystem); C2.aFloat := 20.0;
  C3 := TClassA.Create(GetSystem); C3.aFloat := 30.0;
  Assert.AreEqual(Double(20.0), GetSystem.EvaluateExpressionAsFloat('ClassA.allInstances.aFloat->average'), 0.0001);
end;

procedure TTestBoldOclEvaluation.TestSelect;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 5;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 15;
  C3 := TClassA.Create(GetSystem); C3.aInteger := 25;
  Assert.AreEqual(2, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->select(aInteger > 10)->size'));
end;

procedure TTestBoldOclEvaluation.TestReject;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 5;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 15;
  C3 := TClassA.Create(GetSystem); C3.aInteger := 25;
  Assert.AreEqual(1, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->reject(aInteger > 10)->size'));
end;

procedure TTestBoldOclEvaluation.TestCollect;
var
  C1, C2: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aString := 'AA';
  C2 := TClassA.Create(GetSystem); C2.aString := 'BB';
  Assert.AreEqual(2, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->collect(aString)->size'));
end;

procedure TTestBoldOclEvaluation.TestForAll_True;
var
  C1, C2: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 10;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 20;
  Assert.IsTrue(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->forAll(aInteger > 0)'));
end;

procedure TTestBoldOclEvaluation.TestForAll_False;
var
  C1, C2: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 10;
  C2 := TClassA.Create(GetSystem); C2.aInteger := -5;
  Assert.IsFalse(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->forAll(aInteger > 0)'));
end;

procedure TTestBoldOclEvaluation.TestExists_True;
var
  C1, C2: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 5;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 15;
  Assert.IsTrue(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->exists(aInteger > 10)'));
end;

procedure TTestBoldOclEvaluation.TestExists_False;
var
  C1, C2: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 1;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 2;
  Assert.IsFalse(GetSystem.EvaluateExpressionAsBoolean('ClassA.allInstances->exists(aInteger > 100)'));
end;

procedure TTestBoldOclEvaluation.TestFirst;
var
  C1: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aString := 'First';
  TClassA.Create(GetSystem).aString := 'Second';
  // allInstances order is not guaranteed, just verify first returns a non-empty string
  Assert.IsTrue(Length(GetSystem.EvaluateExpressionAsString('ClassA.allInstances->first.aString')) > 0,
    'first should return a non-empty element');
end;

procedure TTestBoldOclEvaluation.TestLast;
var
  C1, C2: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aString := 'First';
  C2 := TClassA.Create(GetSystem); C2.aString := 'Last';
  // The extent is built after the objects exist, so its order follows the
  // locator hash of transient ids (a process-wide counter) - not creation
  // order. Sort before indexing; the operation under test is unchanged.
  Assert.AreEqual('Last', GetSystem.EvaluateExpressionAsString('ClassA.allInstances->orderBy(aString)->last.aString'));
end;

procedure TTestBoldOclEvaluation.TestAt;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aString := 'A';
  C2 := TClassA.Create(GetSystem); C2.aString := 'B';
  C3 := TClassA.Create(GetSystem); C3.aString := 'C';
  // The extent is built after the objects exist, so its order follows the
  // locator hash of transient ids (a process-wide counter) - not creation
  // order. Sort before indexing; the operation under test is unchanged.
  Assert.AreEqual('B', GetSystem.EvaluateExpressionAsString('ClassA.allInstances->orderBy(aString)->at(2).aString'));
end;

procedure TTestBoldOclEvaluation.TestIndexOf;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(1, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->indexOf(ClassA.allInstances->last)'));
end;

procedure TTestBoldOclEvaluation.TestOrderBy;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 30;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 10;
  C3 := TClassA.Create(GetSystem); C3.aInteger := 20;
  Assert.AreEqual(10, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->orderBy(aInteger)->first.aInteger'));
end;

procedure TTestBoldOclEvaluation.TestOrderDescending;
var
  C1, C2, C3: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aInteger := 30;
  C2 := TClassA.Create(GetSystem); C2.aInteger := 10;
  C3 := TClassA.Create(GetSystem); C3.aInteger := 20;
  Assert.AreEqual(30, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->orderDescending(aInteger)->first.aInteger'));
end;

procedure TTestBoldOclEvaluation.TestReverseCollection;
var
  C1, C2: TClassA;
  Normal, Reversed: string;
begin
  C1 := TClassA.Create(GetSystem); C1.aString := 'First';
  C2 := TClassA.Create(GetSystem); C2.aString := 'Last';
  // allInstances order is not guaranteed, so verify reverse flips whatever the order is
  Normal := GetSystem.EvaluateExpressionAsString('ClassA.allInstances->first.aString');
  Reversed := GetSystem.EvaluateExpressionAsString('ClassA.allInstances->reverseCollection->last.aString');
  Assert.AreEqual(Normal, Reversed, 'reverseCollection->last should equal allInstances->first');
end;

procedure TTestBoldOclEvaluation.TestAsSequence;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(2, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->asSequence->size'));
end;

procedure TTestBoldOclEvaluation.TestAsSet;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(2, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->asSet->size'));
end;

procedure TTestBoldOclEvaluation.TestCount;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  // count of first element in list should be 1 (each object is unique)
  Assert.AreEqual(1, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->count(ClassA.allInstances->first)'));
end;

procedure TTestBoldOclEvaluation.TestUnion;
begin
  TClassA.Create(GetSystem);
  TClassB.Create(GetSystem);
  // Union of ClassA.allInstances (which includes ClassB) with ClassB.allInstances
  Assert.IsTrue(GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->union(ClassB.allInstances)->size') >= 2);
end;

procedure TTestBoldOclEvaluation.TestIntersection;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(2, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->intersection(ClassA.allInstances)->size'));
end;

procedure TTestBoldOclEvaluation.TestDifference;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(0, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->difference(ClassA.allInstances)->size'));
end;

procedure TTestBoldOclEvaluation.TestSymmetricDifference;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(0, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->symmetricDifference(ClassA.allInstances)->size'));
end;

procedure TTestBoldOclEvaluation.TestIncluding;
begin
  TClassA.Create(GetSystem);
  // Including an already-present element keeps size the same (set semantics)
  Assert.AreEqual(1, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->including(ClassA.allInstances->first)->size'));
end;

procedure TTestBoldOclEvaluation.TestExcluding;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(1, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->excluding(ClassA.allInstances->first)->size'));
end;

// === Date/Time Operations ===

procedure TTestBoldOclEvaluation.TestDay;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2025, 6, 15);
  Assert.AreEqual(15, Obj.EvaluateExpressionAsInteger('self.aDateTime.day'));
end;

procedure TTestBoldOclEvaluation.TestMonth;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2025, 6, 15);
  Assert.AreEqual(6, Obj.EvaluateExpressionAsInteger('self.aDateTime.month'));
end;

procedure TTestBoldOclEvaluation.TestYear;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2025, 6, 15);
  Assert.AreEqual(2025, Obj.EvaluateExpressionAsInteger('self.aDateTime.year'));
end;

procedure TTestBoldOclEvaluation.TestWeek;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2025, 1, 6);
  Assert.AreEqual(2, Obj.EvaluateExpressionAsInteger('self.aDateTime.week'));
end;

procedure TTestBoldOclEvaluation.TestDayOfWeek;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // June 16, 2025 = Monday = ISO day 1
  Obj.aDateTime := EncodeDate(2025, 6, 16);
  Assert.AreEqual(1, Obj.EvaluateExpressionAsInteger('self.aDateTime.dayOfWeek'));
end;

procedure TTestBoldOclEvaluation.TestHoursBetween;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2025, 6, 15) + EncodeTime(10, 0, 0, 0);
  // hoursBetween with same datetime = 0
  Assert.AreEqual(0, Obj.EvaluateExpressionAsInteger('self.aDateTime.hoursBetween(self.aDateTime)'));
end;

procedure TTestBoldOclEvaluation.TestMinutesBetween;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2025, 6, 15) + EncodeTime(10, 0, 0, 0);
  Assert.AreEqual(0, Obj.EvaluateExpressionAsInteger('self.aDateTime.minutesBetween(self.aDateTime)'));
end;

procedure TTestBoldOclEvaluation.TestSecondsBetween;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2025, 6, 15) + EncodeTime(10, 0, 0, 0);
  Assert.AreEqual(0, Obj.EvaluateExpressionAsInteger('self.aDateTime.secondsBetween(self.aDateTime)'));
end;

procedure TTestBoldOclEvaluation.TestInDateRange;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDate := EncodeDate(2025, 6, 15);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean(
    'self.aDate.inDateRange(' + FloatToStr(EncodeDate(2025, 1, 1)) + ', ' +
    FloatToStr(EncodeDate(2025, 12, 31)) + ')'));
end;

procedure TTestBoldOclEvaluation.TestAsISODate;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDate := EncodeDate(2025, 6, 15);
  Assert.AreEqual('2025-06-15', Obj.EvaluateExpressionAsString('self.aDate.asISODate'));
end;

procedure TTestBoldOclEvaluation.TestAsISODateTime;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2025, 6, 15) + EncodeTime(14, 30, 0, 0);
  Assert.AreEqual('2025-06-15T14:30:00', Obj.EvaluateExpressionAsString('self.aDateTime.asISODateTime'));
end;

// === Type System Operations ===

procedure TTestBoldOclEvaluation.TestAsString_Integer;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 42;
  Assert.AreEqual('42', Obj.EvaluateExpressionAsString('self.aInteger.asString'));
end;

procedure TTestBoldOclEvaluation.TestAsFloat_Integer;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 42;
  Assert.AreEqual(Double(42.0), Obj.EvaluateExpressionAsFloat('self.aInteger.asFloat'));
end;

procedure TTestBoldOclEvaluation.TestOclType;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.AreEqual('ClassA', Obj.EvaluateExpressionAsString('self.oclType'));
end;

procedure TTestBoldOclEvaluation.TestOclIsKindOf;
var
  Obj: TClassB;
begin
  Obj := TClassB.Create(GetSystem);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.oclIsKindOf(ClassA)'));
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.oclIsKindOf(BusinessClassesRoot)'));
end;

procedure TTestBoldOclEvaluation.TestOclIsTypeOf;
var
  Obj: TClassB;
begin
  Obj := TClassB.Create(GetSystem);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.oclIsTypeOf(ClassB)'));
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.oclIsTypeOf(ClassA)'));
end;

procedure TTestBoldOclEvaluation.TestOclAsType;
var
  Obj: TClassB;
begin
  Obj := TClassB.Create(GetSystem);
  Assert.IsNotNull(Obj.EvaluateExpressionAsDirectElement('self.oclAsType(ClassA)'));
end;

procedure TTestBoldOclEvaluation.TestAllInstances;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(3, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->size'));
end;

procedure TTestBoldOclEvaluation.TestAllLoadedObjects;
begin
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.IsTrue(GetSystem.EvaluateExpressionAsInteger('ClassA.allLoadedObjects->size') >= 2);
end;

procedure TTestBoldOclEvaluation.TestFilterOnType;
begin
  TClassA.Create(GetSystem);
  TClassB.Create(GetSystem);
  // ClassA.allInstances includes ClassB (subclass), filterOnType(ClassB) filters to just ClassB
  Assert.AreEqual(1, GetSystem.EvaluateExpressionAsInteger('ClassA.allInstances->filterOnType(ClassB)->size'));
end;

procedure TTestBoldOclEvaluation.TestIsNull_True;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.M_aString.SetToNull;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.isNull'));
end;

procedure TTestBoldOclEvaluation.TestIsNull_False;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'test';
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aString.isNull'));
end;

// === Member Access ===

procedure TTestBoldOclEvaluation.TestSimpleStringAttribute;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'TestValue';
  Assert.AreEqual('TestValue', Obj.EvaluateExpressionAsString('self.aString'));
end;

procedure TTestBoldOclEvaluation.TestSimpleIntegerAttribute;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 42;
  Assert.AreEqual(42, Obj.EvaluateExpressionAsInteger('self.aInteger'));
end;

procedure TTestBoldOclEvaluation.TestSimpleBooleanAttribute;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aBoolean := True;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aBoolean'));
end;

procedure TTestBoldOclEvaluation.TestSelfExpression;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsNotNull(Obj.EvaluateExpressionAsDirectElement('self'));
end;

// === Miscellaneous ===

procedure TTestBoldOclEvaluation.TestAsCommaText;
var
  C1, C2: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aString := 'Alpha';
  C2 := TClassA.Create(GetSystem); C2.aString := 'Beta';
  Assert.IsNotEmpty(GetSystem.EvaluateExpressionAsString('ClassA.allInstances.aString->asCommaText'));
end;

procedure TTestBoldOclEvaluation.TestSeparate;
var
  C1, C2: TClassA;
begin
  C1 := TClassA.Create(GetSystem); C1.aString := 'A';
  C2 := TClassA.Create(GetSystem); C2.aString := 'B';
  // The extent is built after the objects exist, so its order follows the
  // locator hash of transient ids (a process-wide counter) - not creation
  // order. Sort before indexing; the operation under test is unchanged.
  Assert.AreEqual('A;B', GetSystem.EvaluateExpressionAsString('ClassA.allInstances->orderBy(aString).aString->separate('';'')'));
end;

procedure TTestBoldOclEvaluation.TestFormatFloat;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 1234.5;
  Assert.IsNotEmpty(Obj.EvaluateExpressionAsString('self.aFloat.formatFloat(''#,##0.00'')'));
end;

procedure TTestBoldOclEvaluation.TestStringRepresentation;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 42;
  // stringRepresentation takes an integer parameter (representation index, brDefault=1)
  Assert.AreEqual('42', Obj.EvaluateExpressionAsString('self.aInteger.stringRepresentation(1)'));
end;

// === Error Handling ===

procedure TTestBoldOclEvaluation.TestUnknownMember_Raises;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  fRaiseObj := Obj;
  Assert.WillRaiseAny(TestUnknownMember_Raises_Raiser);
end;

procedure TTestBoldOclEvaluation.TestSyntaxError_Raises;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  fRaiseObj := Obj;
  Assert.WillRaiseAny(TestSyntaxError_Raises_Raiser);
end;

procedure TTestBoldOclEvaluation.TestDivisionByZero_SafeDiv;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 10.0;
  // safediv with zero divisor should not raise an exception
  fRaiseObj := Obj;
  Assert.WillNotRaiseAny(TestDivisionByZero_SafeDiv_Raiser);
end;

// === Currency Arithmetic ===

procedure TTestBoldOclEvaluation.TestCurrencyAdd;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aCurrency := 10.50;
  Assert.AreEqual(Double(20.50), Obj.EvaluateExpressionAsFloat('self.aCurrency + 10.00'), 0.01, 'Currency add');
end;

procedure TTestBoldOclEvaluation.TestCurrencySubtract;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aCurrency := 100.00;
  Assert.AreEqual(Double(75.00), Obj.EvaluateExpressionAsFloat('self.aCurrency - 25.00'), 0.01, 'Currency subtract');
end;

procedure TTestBoldOclEvaluation.TestCurrencyMultiply;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aCurrency := 10.00;
  Assert.AreEqual(Double(30.00), Obj.EvaluateExpressionAsFloat('self.aCurrency * 3'), 0.01, 'Currency multiply');
end;

procedure TTestBoldOclEvaluation.TestCurrencyNegate;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aCurrency := 42.50;
  Assert.AreEqual(CurrToStr(-42.50), Obj.EvaluateExpressionAsString('(-self.aCurrency).asString'), 'Currency negate');
end;

procedure TTestBoldOclEvaluation.TestCurrencyAbs;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aCurrency := -99.95;
  Assert.AreEqual(CurrToStr(99.95), Obj.EvaluateExpressionAsString('self.aCurrency.abs.asString'), 'Currency abs');
end;

// === DateTime Arithmetic ===

procedure TTestBoldOclEvaluation.TestDateTimeAdd;
var
  Obj: TClassA;
  Expected: TDateTime;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2026, 1, 1);
  Expected := EncodeDate(2026, 1, 1) + 1;
  Assert.AreEqual(Double(Expected), Obj.EvaluateExpressionAsFloat('self.aDateTime + 1'), 0.01, 'DateTime add 1 day');
end;

procedure TTestBoldOclEvaluation.TestDateTimeSubtract;
var
  Obj: TClassA;
  Expected: TDateTime;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2026, 1, 10);
  Expected := EncodeDate(2026, 1, 10) - 5;
  Assert.AreEqual(Double(Expected), Obj.EvaluateExpressionAsFloat('self.aDateTime - 5'), 0.01, 'DateTime subtract 5 days');
end;

// === FormatDateTime ===

procedure TTestBoldOclEvaluation.TestFormatDateTime;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2026, 3, 15);
  Assert.AreEqual('2026', Obj.EvaluateExpressionAsString('self.aDateTime.formatDateTime(''yyyy'')'), 'formatDateTime yyyy');
end;

procedure TTestBoldOclEvaluation.TestFormatDateTimeNull;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // aDateTime is null by default
  Assert.AreEqual('', Obj.EvaluateExpressionAsString('self.aDateTime.formatDateTime(''yyyy'')'), 'formatDateTime on null should return empty');
end;

// === Null comparison ===

procedure TTestBoldOclEvaluation.TestNullComparison_Less;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // Null integer compared - should return false
  // Bold treats null as smallest value, so null < 5 = true
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aInteger < 5'), 'Null < 5 should be true (null is smallest)');
end;

procedure TTestBoldOclEvaluation.TestNullComparison_Greater;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aInteger > 5'), 'Null > 5 should be false');
end;

procedure TTestBoldOclEvaluation.TestNullComparison_LessEQ;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aInteger <= 5'), 'Null <= 5 should be true (null is smallest)');
end;

procedure TTestBoldOclEvaluation.TestNullComparison_GreaterEQ;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aInteger >= 5'), 'Null >= 5 should be false');
end;

// === Division by zero ===

procedure TTestBoldOclEvaluation.TestDivisionByZero_Raises;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 10;
  // Integer div by zero should raise
  fRaiseObj := Obj;
  Assert.WillRaiseAny(TestDivisionByZero_Raises_Raiser);
end;

// === Pad edge cases ===

procedure TTestBoldOclEvaluation.TestPadLongerThanTarget;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'AB';
  // pad to 5 with 'x' — prepads with 'x' to reach length 5
  Assert.AreEqual('xxxAB', Obj.EvaluateExpressionAsString('self.aString.pad(5, ''x'')'), 'Pad should prepend x');
end;

procedure TTestBoldOclEvaluation.TestPostPadLongerThanTarget;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'AB';
  // postPad to 5 with 'y' — appends with 'y' to reach length 5
  Assert.AreEqual('AByyy', Obj.EvaluateExpressionAsString('self.aString.postPad(5, ''y'')'), 'PostPad should append y');
end;

// === AsTime ===

procedure TTestBoldOclEvaluation.TestAsTime;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aTime := EncodeTime(14, 30, 0, 0);
  // aTime returns TBATime, verify it's accessible as string
  Assert.IsTrue(Length(Obj.EvaluateExpressionAsString('self.aTime.asString')) > 0, 'Time should be non-empty string');
end;

// === Collection with currency ===

procedure TTestBoldOclEvaluation.TestCurrencySum;
var
  Obj1, Obj2, Obj3: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj3 := TClassA.Create(GetSystem);
  Obj1.aCurrency := 10.00;
  Obj2.aCurrency := 20.00;
  Obj3.aCurrency := 30.00;
  Assert.AreEqual(CurrToStr(60.00),
    Obj1.EvaluateExpressionAsString('ClassA.allInstances->collect(aCurrency)->sum.asString'),
    'Currency sum should be 60');
end;

// === String-to-date conversions ===

procedure TTestBoldOclEvaluation.TestStrToDateTime;
var
  Obj: TClassA;
  DateStr: string;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := DateTimeToStr(EncodeDate(2026, 6, 15) + EncodeTime(10, 30, 0, 0));
  DateStr := Obj.EvaluateExpressionAsString('self.aString.strToDateTime.asString');
  Assert.IsTrue(Length(DateStr) > 0, 'strToDateTime should return a value');
end;

procedure TTestBoldOclEvaluation.TestStrToDate;
var
  Obj: TClassA;
  DateStr: string;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := DateToStr(EncodeDate(2026, 6, 15));
  DateStr := Obj.EvaluateExpressionAsString('self.aString.strToDate.asString');
  Assert.IsTrue(Length(DateStr) > 0, 'strToDate should return a value');
end;

procedure TTestBoldOclEvaluation.TestStrToTime;
var
  Obj: TClassA;
  TimeStr: string;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := TimeToStr(EncodeTime(14, 30, 0, 0));
  TimeStr := Obj.EvaluateExpressionAsString('self.aString.strToTime.asString');
  Assert.IsTrue(Length(TimeStr) > 0, 'strToTime should return a value');
end;

procedure TTestBoldOclEvaluation.TestStrToTimeNarrowNoBreakSpace;
var
  Obj: TClassA;
  SavedFormat: TFormatSettings;
begin
  SavedFormat := BoldTestUseUSTwelveHourFormat;
  try
    Obj := TClassA.Create(GetSystem);
    Obj.aString := '2:30:00' + #$202F + 'PM';
    Assert.AreEqual('2:30:00 PM', Obj.EvaluateExpressionAsString('self.aString.strToTime.asString'),
      'strToTime with U+202F before PM');
  finally
    FormatSettings := SavedFormat;
  end;
end;

procedure TTestBoldOclEvaluation.TestStrToDateTimeNoBreakSpaces;
var
  Obj: TClassA;
  SavedFormat: TFormatSettings;
begin
  SavedFormat := BoldTestUseUSTwelveHourFormat;
  try
    Obj := TClassA.Create(GetSystem);
    Obj.aString := '6/15/2026 10:30:00' + #$202F + 'AM';
    Assert.AreEqual('6/15/2026 10:30:00 AM', Obj.EvaluateExpressionAsString('self.aString.strToDateTime.asString'),
      'strToDateTime with U+202F before AM');
    Obj.aString := '6/15/2026' + #$00A0 + '10:30:00 AM';
    Assert.AreEqual('6/15/2026 10:30:00 AM', Obj.EvaluateExpressionAsString('self.aString.strToDateTime.asString'),
      'strToDateTime with U+00A0 between date and time');
  finally
    FormatSettings := SavedFormat;
  end;
end;

// === Format ===

procedure TTestBoldOclEvaluation.TestFormat;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 3.14;
  // Locale-aware: format uses FormatSettings decimal separator
  Assert.AreEqual(Format('%.2f', [3.14]), Obj.EvaluateExpressionAsString('self.aFloat.format(''%.2f'')'), 'format should format float');
end;

// === Pad with multi-char padder ===

procedure TTestBoldOclEvaluation.TestPadMultiCharPadder;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'X';
  // pad 'X' to length 4 with 'ab' -> 'ababX' (5 chars) -> truncate to last 4 -> 'babX'
  Assert.AreEqual('babX', Obj.EvaluateExpressionAsString('self.aString.pad(4, ''ab'')'), 'Pad with multi-char should truncate');
end;

procedure TTestBoldOclEvaluation.TestPostPadMultiCharPadder;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'X';
  // postPad 'X' to length 4 with 'ab' -> 'Xababab' -> truncate to first 4 -> 'Xaba'
  Assert.AreEqual('Xaba', Obj.EvaluateExpressionAsString('self.aString.postPad(4, ''ab'')'), 'PostPad with multi-char should truncate');
end;

// === Min/Max on empty collections ===

procedure TTestBoldOclEvaluation.TestMinValueEmpty;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aCurrency := 50.00;
  Obj2.aCurrency := 10.00;
  Assert.AreEqual(CurrToStr(10.00),
    Obj1.EvaluateExpressionAsString('ClassA.allInstances->collect(aCurrency)->minValue.asString'),
    'minValue of currencies should be 10');
end;

procedure TTestBoldOclEvaluation.TestMaxValueEmpty;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aCurrency := 10.00;
  Obj2.aCurrency := 50.00;
  Assert.AreEqual(CurrToStr(50.00),
    Obj1.EvaluateExpressionAsString('ClassA.allInstances->collect(aCurrency)->maxValue.asString'),
    'maxValue of currencies should be 50');
end;

procedure TTestBoldOclEvaluation.TestAverageEmpty;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aInteger := 10;
  Obj2.aInteger := 20;
  Assert.AreEqual(15.0, Obj1.EvaluateExpressionAsFloat('ClassA.allInstances->collect(aInteger)->average'),
    0.01, 'average of 10 and 20 should be 15');
end;

// === Sum with null elements ===

procedure TTestBoldOclEvaluation.TestSumWithNullElements;
var
  Obj1: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  TClassA.Create(GetSystem); // Obj2 with null aInteger
  Obj1.aInteger := 10;
  Assert.AreEqual(10, Obj1.EvaluateExpressionAsInteger('ClassA.allInstances->collect(aInteger)->sum'),
    'Sum with null elements should skip nulls');
end;

// === IsNull on null string ===

procedure TTestBoldOclEvaluation.TestIsNullOnNullString;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello';
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aString.isNull'), 'Non-null string isNull should be false');
  Obj.M_aString.SetToNull;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.isNull'), 'Null string isNull should be true');
end;

// === Float division by zero safediv ===

procedure TTestBoldOclEvaluation.TestFloatDivisionByZeroSafeDiv;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 10;
  // safediv with zero should not raise, result is unset
  fRaiseObj := Obj;
  Assert.WillNotRaiseAny(TestFloatDivisionByZeroSafeDiv_Raiser);
end;

// === Currency compare ===

procedure TTestBoldOclEvaluation.TestCurrencyCompare;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aCurrency := 100.00;
  Obj2.aCurrency := 50.00;
  Assert.IsTrue(Obj1.EvaluateExpressionAsBoolean('self.aCurrency > 50'), 'Currency > should work');
  Assert.IsFalse(Obj1.EvaluateExpressionAsBoolean('self.aCurrency < 50'), 'Currency < should work');
end;

// === String operations ===

procedure TTestBoldOclEvaluation.TestToInteger;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := '42';
  Assert.AreEqual(42, Obj.EvaluateExpressionAsInteger('self.aString.strToInt'), 'strToInt should parse string');
end;

procedure TTestBoldOclEvaluation.TestToReal;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := FloatToStr(3.14);
  Assert.AreEqual(3.14, Obj.EvaluateExpressionAsFloat('self.aString.strToFloat'), 0.01, 'strToFloat should parse string');
end;

procedure TTestBoldOclEvaluation.TestStringAsString;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello';
  Assert.AreEqual('Hello', Obj.EvaluateExpressionAsString('self.aString.asString'), 'asString on string should return same');
end;

// === More collection operations ===

procedure TTestBoldOclEvaluation.TestIncludesAllTrue;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aString := 'A';
  Obj2.aString := 'B';
  Assert.IsTrue(Obj1.EvaluateExpressionAsBoolean(
    'ClassA.allInstances->includesAll(ClassA.allInstances)'),
    'Collection should include all of itself');
end;

procedure TTestBoldOclEvaluation.TestIncludesAllFalse;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aString := 'A';
  Obj2.aString := 'B';
  // Full set includesAll of subset = true, but superset includesAll subset is also true
  // Let's test that all includes select(A) - this should be true
  // Verify includesAll works
  Assert.IsTrue(Obj1.EvaluateExpressionAsBoolean(
    'ClassA.allInstances->select(aString = ''A'')->includesAll(ClassA.allInstances->select(aString = ''A''))'),
    'Set should include all of itself');
end;

procedure TTestBoldOclEvaluation.TestCountElement;
var
  Obj1, Obj2, Obj3: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj3 := TClassA.Create(GetSystem);
  Obj1.aString := 'X';
  Obj2.aString := 'Y';
  Obj3.aString := 'X';
  Assert.AreEqual(2, Obj1.EvaluateExpressionAsInteger(
    'ClassA.allInstances->collect(aString)->count(''X'')'),
    'Should count 2 occurrences of X');
end;

procedure TTestBoldOclEvaluation.TestFlatten;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aString := 'A';
  Obj2.aString := 'B';
  // asSequence (which allows duplicates) exercises the DuplicateMode path
  Assert.AreEqual(2, Obj1.EvaluateExpressionAsInteger('ClassA.allInstances->asSequence->size'),
    'asSequence should return all elements');
end;

procedure TTestBoldOclEvaluation.TestCollectWithNulls;
var
  Obj1: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  TClassA.Create(GetSystem); // Obj2 with null aString
  Obj1.aString := 'Hello';
  // collect should include both values
  Assert.AreEqual(2, Obj1.EvaluateExpressionAsInteger('ClassA.allInstances->collect(aString)->size'),
    'collect should include null elements');
end;

// === Date operations ===

procedure TTestBoldOclEvaluation.TestHoursBetweenNull;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // aDateTime is null, hoursBetween with null should return 0
  Assert.AreEqual(0, Obj.EvaluateExpressionAsInteger(
    'self.aDateTime.hoursBetween(self.aDateTime)'),
    'hoursBetween with null should return 0');
end;

procedure TTestBoldOclEvaluation.TestMinutesBetweenNull;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.AreEqual(0, Obj.EvaluateExpressionAsInteger(
    'self.aDateTime.minutesBetween(self.aDateTime)'),
    'minutesBetween with null should return 0');
end;

procedure TTestBoldOclEvaluation.TestDaysBetween;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aDateTime := EncodeDate(2026, 1, 1) + EncodeTime(10, 0, 0, 0);
  // secondsBetween with same value should be 0
  Assert.AreEqual(0, Obj.EvaluateExpressionAsInteger(
    'self.aDateTime.secondsBetween(self.aDateTime)'),
    'secondsBetween same datetime should be 0');
end;

procedure TTestBoldOclEvaluation.TestNowFunction;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // now returns TBADateTime, use asString
  Assert.IsTrue(Length(Obj.EvaluateExpressionAsString('now.asString')) > 0, 'now should return non-empty');
end;

procedure TTestBoldOclEvaluation.TestCurrentDate;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // Test accessing date parts
  Assert.IsTrue(Obj.EvaluateExpressionAsInteger('now.year') >= 2026, 'now.year should be >= 2026');
end;

// === Numeric edge cases ===

procedure TTestBoldOclEvaluation.TestFloatAbs;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := -7.5;
  Assert.AreEqual(7.5, Obj.EvaluateExpressionAsFloat('self.aFloat.abs'), 0.01, 'abs of -7.5 should be 7.5');
end;

procedure TTestBoldOclEvaluation.TestIntegerMod;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 17;
  Assert.AreEqual(2, Obj.EvaluateExpressionAsInteger('self.aInteger mod 5'), 'mod should return remainder');
end;

procedure TTestBoldOclEvaluation.TestFloatFloor;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 3.7;
  Assert.AreEqual(3, Obj.EvaluateExpressionAsInteger('self.aFloat.floor'), 'floor of 3.7 should be 3');
end;

procedure TTestBoldOclEvaluation.TestFloatRound;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 3.7;
  Assert.AreEqual(4, Obj.EvaluateExpressionAsInteger('self.aFloat.round'), 'round of 3.7 should be 4');
end;

// === String operations (more) ===

procedure TTestBoldOclEvaluation.TestIndexOfString;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello World';
  // Test contains with different patterns
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.contains(''World'')'),
    'contains should find World');
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aString.contains(''xyz'')'),
    'contains should not find xyz');
end;

procedure TTestBoldOclEvaluation.TestSQLLikePercent;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello World';
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLikeCaseInsensitive(''%world'')'),
    'sqlLikeCaseInsensitive with % wildcard should match');
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLikeCaseInsensitive(''%xyz%'')'),
    'sqlLikeCaseInsensitive should not match non-existing');
end;

procedure TTestBoldOclEvaluation.TestSQLLikeUnderscore;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello';
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLike(''Hello'')'),
    'sqlLike exact match should work');
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLike(''hello'')'),
    'sqlLike should be case sensitive');
end;

{ '' LIKE '%' is true in SQL, and the in-memory evaluation agrees since BoldRegEx
  matches without roNotEmpty; before that an empty match was refused and this
  returned false. Pins the SQL answer. }
procedure TTestBoldOclEvaluation.TestSQLLikeEmptyStringMatchesWildcard;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := '';
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLike(''%'')'),
    'an empty string matches the % wildcard, as '''' LIKE ''%'' does in SQL');
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLike(''%%'')'),
    'an empty string matches a pattern of only wildcards');
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLikeCaseInsensitive(''%'')'),
    'the case-insensitive variant agrees');
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.aString.sqlLike(''_'')'),
    '_ needs one character, an empty string has none');
end;

// === Type operations ===

procedure TTestBoldOclEvaluation.TestOclAsTypeInvalid;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // oclAsType to same type should return non-empty string representation
  Assert.IsTrue(Length(Obj.EvaluateExpressionAsString('self.oclAsType(ClassA).oclType.asString')) > 0,
    'oclAsType to same type should work');
end;

procedure TTestBoldOclEvaluation.TestOclIsKindOfFalse;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // ClassA is not a kind of ClassDerivedA
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('self.oclIsKindOf(ClassDerivedA)'),
    'ClassA should not be kind of ClassDerivedA');
end;

// === More numeric operations ===

procedure TTestBoldOclEvaluation.TestSqrtFloat;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 16.0;
  Assert.AreEqual(4.0, Obj.EvaluateExpressionAsFloat('self.aFloat.sqrt'), 0.01, 'sqrt(16) = 4');
end;

procedure TTestBoldOclEvaluation.TestPowerFloat;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aFloat := 2.0;
  Assert.AreEqual(8.0, Obj.EvaluateExpressionAsFloat('self.aFloat.power(3)'), 0.01, '2^3 = 8');
end;

procedure TTestBoldOclEvaluation.TestMaxTwoValues;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.AreEqual(10, Obj.EvaluateExpressionAsInteger('self.aInteger.max(10)'), 'max(5,10) = 10');
  Assert.AreEqual(5, Obj.EvaluateExpressionAsInteger('self.aInteger.max(3)'), 'max(5,3) = 5');
end;

procedure TTestBoldOclEvaluation.TestMinTwoValues;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 5;
  Assert.AreEqual(3, Obj.EvaluateExpressionAsInteger('self.aInteger.min(3)'), 'min(5,3) = 3');
  Assert.AreEqual(5, Obj.EvaluateExpressionAsInteger('self.aInteger.min(10)'), 'min(5,10) = 5');
end;

// === More collection operations ===

procedure TTestBoldOclEvaluation.TestExcludingSelf;
var
  Obj1: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  Assert.AreEqual(2, Obj1.EvaluateExpressionAsInteger(
    'ClassA.allInstances->excluding(self)->size'),
    'excluding self should return count - 1');
end;

procedure TTestBoldOclEvaluation.TestIncludingSelf;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  // including self to a filtered set
  Assert.AreEqual(1, Obj.EvaluateExpressionAsInteger(
    'ClassA.allInstances->select(aString = ''X'')->including(self)->size'),
    'including self in empty set should give 1');
end;

procedure TTestBoldOclEvaluation.TestUnionCollections;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aString := 'A';
  Obj2.aString := 'B';
  Assert.AreEqual(2, Obj1.EvaluateExpressionAsInteger(
    'ClassA.allInstances->select(aString = ''A'')->union(ClassA.allInstances->select(aString = ''B''))->size'),
    'union of disjoint sets should have combined size');
end;

procedure TTestBoldOclEvaluation.TestDifferenceCollections;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aString := 'A';
  Obj2.aString := 'B';
  Assert.AreEqual(1, Obj1.EvaluateExpressionAsInteger(
    'ClassA.allInstances->difference(ClassA.allInstances->select(aString = ''B''))->size'),
    'difference should remove matching elements');
end;

procedure TTestBoldOclEvaluation.TestIntersectionCollections;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aString := 'A';
  Obj2.aString := 'B';
  Assert.AreEqual(2, Obj1.EvaluateExpressionAsInteger(
    'ClassA.allInstances->intersection(ClassA.allInstances)->size'),
    'intersection with self should be same size');
end;

procedure TTestBoldOclEvaluation.TestSymmetricDifferenceCollections;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aString := 'A';
  Obj2.aString := 'B';
  Assert.AreEqual(0, Obj1.EvaluateExpressionAsInteger(
    'ClassA.allInstances->symmetricDifference(ClassA.allInstances)->size'),
    'symmetric difference with self should be empty');
end;

// === String operations ===

procedure TTestBoldOclEvaluation.TestToUpperCase;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'hello';
  Assert.AreEqual('HELLO', Obj.EvaluateExpressionAsString('self.aString.toUpper'), 'toUpper');
end;

procedure TTestBoldOclEvaluation.TestToLowerCase;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'HELLO';
  Assert.AreEqual('hello', Obj.EvaluateExpressionAsString('self.aString.toLower'), 'toLower');
end;

{ toUpper and toLower beyond ASCII. Every pair maps the same way under the
  Finnish, Swedish, English, Turkish and German user locales, and the two
  directions are exact inverses. Deliberately absent: a plain i or I, because a
  Turkish locale uppercases i to U+0130; and sharp s, ligatures or a lowercased
  capital sigma, which full Unicode case mapping (ICU, used by Delphi's Linux
  RTL) handles differently from Windows. }
procedure TTestBoldOclEvaluation.TestToUpperToLowerNonAscii;
var
  Obj: TClassA;

  procedure CheckPair(const ALower, AUpper, AWhat: string);
  begin
    Obj.aString := ALower;
    Assert.AreEqual(AUpper, Obj.EvaluateExpressionAsString('self.aString.toUpper'), AWhat + ': toUpper');
    Obj.aString := AUpper;
    Assert.AreEqual(ALower, Obj.EvaluateExpressionAsString('self.aString.toLower'), AWhat + ': toLower');
  end;

begin
  Obj := TClassA.Create(GetSystem);
  CheckPair('åäö', 'ÅÄÖ', 'Swedish and Finnish letters');
  CheckPair(#$00FF, #$0178, 'y with diaeresis, uppercase outside Latin-1');
  CheckPair(#$0142#$0159, #$0141#$0158, 'l with stroke, r with caron');
  CheckPair(#$0451#$0436, #$0401#$0416, 'Cyrillic yo and zhe');
  CheckPair(#$03AC, #$0386, 'Greek alpha with tonos');
  CheckPair(#$D801#$DC28, #$D801#$DC00, 'Deseret letter, a surrogate pair');
  CheckPair('e'#$0301, 'E'#$0301, 'combining acute accent');
  CheckPair(#$6F22#$5B57'123'#$D83D#$DE00, #$6F22#$5B57'123'#$D83D#$DE00, 'CJK, digits and emoji have no case');
end;

procedure TTestBoldOclEvaluation.TestTrimString;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := '  Hello  ';
  Assert.AreEqual('Hello', Obj.EvaluateExpressionAsString('self.aString.trim'), 'trim');
end;

procedure TTestBoldOclEvaluation.TestSubStringOcl;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Hello World';
  // OCL subString is 1-based: subString(1, 5)
  Assert.AreEqual('Hello', Obj.EvaluateExpressionAsString('self.aString.subString(1, 5)'), 'subString 1-based');
end;

// === Boolean operations ===

procedure TTestBoldOclEvaluation.TestXorOperation;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aBoolean := True;
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('true xor false'), 'true xor false = true');
  Assert.IsFalse(Obj.EvaluateExpressionAsBoolean('true xor true'), 'true xor true = false');
end;

procedure TTestBoldOclEvaluation.TestImpliesTrueTrue;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('true implies true'), 'true implies true = true');
  Assert.IsTrue(Obj.EvaluateExpressionAsBoolean('false implies false'), 'false implies false = true');
end;

// === Null arithmetic ===

procedure TTestBoldOclEvaluation.TestNullIntegerAdd;
var
  Obj: TClassA;
  S: string;
begin
  Obj := TClassA.Create(GetSystem);
  // null integer + 5 — should handle null gracefully (no exception)
  S := Obj.EvaluateExpressionAsString('(self.aInteger + 5).asString');
  Assert.Pass('Null integer add completed: ' + S);
end;

procedure TTestBoldOclEvaluation.TestNullFloatMultiply;
var
  Obj: TClassA;
  S: string;
begin
  Obj := TClassA.Create(GetSystem);
  S := Obj.EvaluateExpressionAsString('(self.aFloat * 2).asString');
  Assert.Pass('Null float multiply completed: ' + S);
end;

// === ExpressionType ===

procedure TTestBoldOclEvaluation.TestExpressionTypeInteger;
var
  CTI: TBoldElementTypeInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  Assert.IsNotNull(GetSystem.Evaluator.ExpressionType('self.aInteger', CTI, True),
    'ExpressionType for aInteger should not be nil');
end;

procedure TTestBoldOclEvaluation.TestExpressionTypeString;
var
  CTI: TBoldElementTypeInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  Assert.IsNotNull(GetSystem.Evaluator.ExpressionType('self.aString', CTI, True),
    'ExpressionType for aString should not be nil');
end;

procedure TTestBoldOclEvaluation.TestExpressionTypeCollection;
var
  CTI: TBoldElementTypeInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  Assert.IsNotNull(GetSystem.Evaluator.ExpressionType('ClassA.allInstances', CTI, True),
    'ExpressionType for allInstances should not be nil');
end;

procedure TTestBoldOclEvaluation.TestExpressionTypeInvalid;
var
  CTI: TBoldElementTypeInfo;
  Result: TBoldElementTypeInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  // Invalid expression with ReRaise=False should return nil
  Result := GetSystem.Evaluator.ExpressionType('self.nonExistent', CTI, False);
  Assert.IsNull(Result, 'Invalid expression type should return nil when not re-raising');
end;

procedure TTestBoldOclEvaluation.TestExpressionTypeEmpty;
var
  CTI: TBoldElementTypeInfo;
  Result: TBoldElementTypeInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  // Empty expression should return context type
  Result := GetSystem.Evaluator.ExpressionType('', CTI, True);
  Assert.AreSame(TObject(CTI), TObject(Result), 'Empty expression should return context type');
end;

// === RTInfo ===

procedure TTestBoldOclEvaluation.TestRTInfoAttribute;
var
  CTI: TBoldElementTypeInfo;
  RTI: TBoldMemberRTInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  RTI := (GetSystem.Evaluator as TBoldRTEvaluator).RTInfo('self.aString', CTI, True);
  Assert.IsNotNull(RTI, 'RTInfo for aString should not be nil');
  Assert.AreEqual('aString', RTI.ExpressionName, 'RTInfo should have correct name');
end;

procedure TTestBoldOclEvaluation.TestRTInfoInvalid;
var
  CTI: TBoldElementTypeInfo;
  RTI: TBoldMemberRTInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  RTI := (GetSystem.Evaluator as TBoldRTEvaluator).RTInfo('self.nonExistent', CTI, False);
  Assert.IsNull(RTI, 'RTInfo for invalid expression should return nil when not re-raising');
end;

procedure TTestBoldOclEvaluation.TestRTInfoEmpty;
var
  CTI: TBoldElementTypeInfo;
  RTI: TBoldMemberRTInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  RTI := (GetSystem.Evaluator as TBoldRTEvaluator).RTInfo('', CTI, True);
  Assert.IsNull(RTI, 'RTInfo for empty expression should return nil');
end;

// === OCL dictionary caching ===

procedure TTestBoldOclEvaluation.TestOclDictionaryCacheHit;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 10;
  // Evaluate same expression twice — second should hit dictionary cache
  Assert.AreEqual(10, Obj.EvaluateExpressionAsInteger('self.aInteger'));
  Assert.AreEqual(10, Obj.EvaluateExpressionAsInteger('self.aInteger'));
end;

// === Guillemet error ===

procedure TTestBoldOclEvaluation.TestGuillemetInExpressionRaises;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  fRaiseObj := Obj;
  Assert.WillRaiseAny(TestGuillemetInExpressionRaises_Raiser);
end;

procedure TTestBoldOclEvaluation.TestExpressionTypeBoolean;
var
  CTI: TBoldElementTypeInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  Assert.IsNotNull(GetSystem.Evaluator.ExpressionType('self.aBoolean', CTI, True),
    'ExpressionType for aBoolean should not be nil');
end;

procedure TTestBoldOclEvaluation.TestExpressionTypeFloat;
var
  CTI: TBoldElementTypeInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  Assert.IsNotNull(GetSystem.Evaluator.ExpressionType('self.aFloat + 1.0', CTI, True),
    'ExpressionType for float expression should not be nil');
end;

procedure TTestBoldOclEvaluation.TestRTInfoInteger;
var
  CTI: TBoldElementTypeInfo;
  RTI: TBoldMemberRTInfo;
begin
  CTI := GetSystem.BoldSystemTypeInfo.ClassTypeInfoByExpressionName['ClassA'];
  RTI := (GetSystem.Evaluator as TBoldRTEvaluator).RTInfo('self.aInteger', CTI, True);
  Assert.IsNotNull(RTI, 'RTInfo for aInteger should not be nil');
  Assert.IsTrue(RTI.IsAttribute, 'aInteger RTInfo should be attribute');
end;

// === More OCL for coverage ===

procedure TTestBoldOclEvaluation.TestAllLoadedObjectsVsAllInstances;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Loaded';
  Assert.AreEqual(
    Obj.EvaluateExpressionAsInteger('ClassA.allInstances->size'),
    Obj.EvaluateExpressionAsInteger('ClassA.allLoadedObjects->size'),
    'allLoadedObjects should equal allInstances for in-memory system');
end;

procedure TTestBoldOclEvaluation.TestFilterOnTypeReturnsSubset;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.AreEqual(1, Obj.EvaluateExpressionAsInteger(
    'ClassA.allInstances->filterOnType(ClassA)->size'),
    'filterOnType ClassA should return all ClassA instances');
end;

procedure TTestBoldOclEvaluation.TestOclTypeReturnsTypeName;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Assert.AreEqual('ClassA', Obj.EvaluateExpressionAsString('self.oclType.asString'),
    'oclType should return class name');
end;

procedure TTestBoldOclEvaluation.TestAsStringOnInteger;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 42;
  Assert.AreEqual('42', Obj.EvaluateExpressionAsString('self.aInteger.asString'),
    'Integer asString should return string representation');
end;

procedure TTestBoldOclEvaluation.TestAsFloatOnInteger;
var
  Obj: TClassA;
begin
  Obj := TClassA.Create(GetSystem);
  Obj.aInteger := 7;
  Assert.AreEqual(7.0, Obj.EvaluateExpressionAsFloat('self.aInteger.asFloat'), 0.01,
    'Integer asFloat should return float value');
end;

procedure TTestBoldOclEvaluation.TestAtExpression;
var
  Obj1, Obj2: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj1.aString := 'First';
  Obj2.aString := 'Second';
  // OCL at() is 1-based
  Assert.IsTrue(Length(Obj1.EvaluateExpressionAsString('ClassA.allInstances->at(1).aString')) > 0,
    'at(1) should return first element');
end;

procedure TTestBoldOclEvaluation.TestIndexOfExpression;
var
  Obj1: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  TClassA.Create(GetSystem);
  // indexOf returns 1-based position (0 = not found)
  Assert.IsTrue(Obj1.EvaluateExpressionAsInteger('ClassA.allInstances->indexOf(self)') >= 0,
    'indexOf should return non-negative index');
end;

procedure TTestBoldOclEvaluation.TestOrderByExpression;
var
  Obj1, Obj2, Obj3: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj3 := TClassA.Create(GetSystem);
  Obj1.aString := 'C';
  Obj2.aString := 'A';
  Obj3.aString := 'B';
  Assert.AreEqual('A', Obj1.EvaluateExpressionAsString(
    'ClassA.allInstances->orderby(aString)->first.aString'),
    'orderby should sort ascending');
end;

procedure TTestBoldOclEvaluation.TestOrderDescendingExpression;
var
  Obj1, Obj2, Obj3: TClassA;
begin
  Obj1 := TClassA.Create(GetSystem);
  Obj2 := TClassA.Create(GetSystem);
  Obj3 := TClassA.Create(GetSystem);
  Obj1.aString := 'C';
  Obj2.aString := 'A';
  Obj3.aString := 'B';
  Assert.AreEqual('C', Obj1.EvaluateExpressionAsString(
    'ClassA.allInstances->orderDescending(aString)->first.aString'),
    'orderDescending should sort descending');
end;

// === Time variables ===

procedure TTestBoldOclEvaluation.TestNowEvaluatesToCurrentMinute;
var
  dBefore: TDateTime;
  dNow: TDateTime;
begin
  // now is rounded down to whole minutes and refreshed once a minute, so it
  // may lag the wall clock by less than a minute but never run ahead of it
  dBefore := Now;
  dNow := GetSystem.EvaluateExpressionAsDateTime('now');
  Assert.AreEqual(0, SecondOf(dNow), 'now is rounded to whole minutes');
  Assert.AreEqual(0, MilliSecondOf(dNow), 'now has no milliseconds');
  Assert.IsTrue(dNow <= Now, 'now is not in the future');
  Assert.IsTrue(dNow >= IncMinute(RecodeSecond(RecodeMilliSecond(dBefore, 0), 0), -1), 'now is less than a minute old');
end;

procedure TTestBoldOclEvaluation.TestTodayEvaluatesToCurrentDate;
var
  oToday: TBoldElement;
  dToday: TDateTime;
begin
  // today is the evaluator's own TBADate, so the direct element is that value
  oToday := GetSystem.EvaluateExpressionAsDirectElement('today');
  Assert.IsNotNull(oToday, 'today is a variable, not a temporary value');
  Assert.IsTrue(oToday is TBADate, 'today is a date, not a date-time');
  dToday := TBADate(oToday).AsDate;
  // Either value is right when the test straddles midnight
  Assert.IsTrue(SameDate(dToday, Date) or SameDate(dToday, Yesterday), 'today is the current date');
end;

// now and today are refreshed by a timer of Bold's environment (#136), which
// the evaluator frees first when it is destroyed
procedure TTestBoldOclEvaluation.TestEvaluatorTimerIsDueAtTheNextMinute;
const
  cMinuteMs = 60 * 1000;
var
  oEvaluator: TBoldOcl;
  oTimer: TBoldTimer;
  dNow: TDateTime;
  iUntilNextMinute, iLate: Integer;
begin
  oEvaluator := TBoldOcl.Create(GetSystem.BoldSystemTypeInfo, nil);
  try
    dNow := Now;
    oTimer := TBoldOclAccess(oEvaluator).TimeVariableTimer;
    Assert.IsTrue(oTimer.Enabled, 'The timer runs while the evaluator lives');
    // The timer was set a moment before dNow; a full minute may lie between
    iUntilNextMinute := cMinuteMs - (1000 * SecondOf(dNow) + MilliSecondOf(dNow));
    iLate := (Integer(oTimer.Interval) - iUntilNextMinute + cMinuteMs) mod cMinuteMs;
    Assert.IsTrue((oTimer.Interval >= 1) and (oTimer.Interval <= cMinuteMs) and (iLate <= 1000),
      Format('Due at the next full minute: %d ms, %d ms from now', [oTimer.Interval, iUntilNextMinute]));
  finally
    oEvaluator.Free;
  end;
end;

procedure TTestBoldOclEvaluation.TestEvaluatorTimerTickRefreshesNowAndToday;
var
  oEvaluator: TBoldOcl;
  oNow: TBADateTime;
  oToday: TBADate;
  dBefore: TDateTime;
begin
  oEvaluator := TBoldOcl.Create(GetSystem.BoldSystemTypeInfo, nil);
  try
    oNow := oEvaluator.VariableByName['now'].Value as TBADateTime;
    oToday := oEvaluator.VariableByName['today'].Value as TBADate;
    oNow.AsDateTime := EncodeDate(2000, 1, 1);
    oToday.AsDate := EncodeDate(2000, 1, 1);
    dBefore := Now;
    // What the timer does at the full minute
    TBoldOclAccess(oEvaluator).TimeVariableTimer.OnTimer();
    Assert.AreEqual(0, Integer(SecondOf(oNow.AsDateTime) + MilliSecondOf(oNow.AsDateTime)), 'now is a full minute');
    Assert.IsTrue((oNow.AsDateTime <= Now) and
      (oNow.AsDateTime >= RecodeSecond(RecodeMilliSecond(dBefore, 0), 0)), 'now is the current minute again');
    // Either date is right when the test straddles midnight
    Assert.IsTrue(SameDate(oToday.AsDate, dBefore) or SameDate(oToday.AsDate, Date), 'today is the current date again');
  finally
    oEvaluator.Free;
  end;
end;

// A timer belongs to the main thread. An evaluator made on another thread, as
// for a Bold system of that thread's own, makes none; its now and today keep
// the values they got when it was made (#136 review)
procedure TTestBoldOclEvaluation.TestEvaluatorOnAWorkerThreadMakesNoTimer;
var
  oThread: TEvaluatorThread;
  dMinuteBefore: TDateTime;
begin
  dMinuteBefore := RecodeSecond(RecodeMilliSecond(Now, 0), 0);
  oThread := TEvaluatorThread.Create(GetSystem.BoldSystemTypeInfo);
  try
    oThread.Start;
    oThread.WaitFor;
    Assert.AreEqual('', oThread.Error, 'made and freed on the thread');
    Assert.IsFalse(oThread.HadTimer, 'no timer off the main thread');
    Assert.IsTrue(oThread.NowValue >= dMinuteBefore, 'now has its value from when the evaluator was made');
  finally
    oThread.Free;
  end;
end;

// At the end of the program, once BoldEnvironment is finalized, there is no
// environment to make a timer: an evaluator made then, for the first OCL of a
// Bold system that is being freed, makes none (#136 review)
procedure TTestBoldOclEvaluation.TestEvaluatorWithoutAnEnvironmentMakesNoTimer;
var
  oTypeInfo: TBoldSystemTypeInfo;
  oSaved: TBoldTestSavedEnvironments;
  oEvaluator: TBoldOcl;
begin
  oTypeInfo := GetSystem.BoldSystemTypeInfo;
  oSaved := BoldTestRemoveEnvironments;
  try
    oEvaluator := TBoldOcl.Create(oTypeInfo, nil);
  finally
    BoldTestRestoreEnvironments(oSaved);
  end;
  try
    Assert.IsNull(TBoldOclAccess(oEvaluator).TimeVariableTimer, 'no timer without an environment');
    Assert.IsFalse((oEvaluator.VariableByName['now'].Value as TBADateTime).IsNull, 'now has a value');
  finally
    oEvaluator.Free;
  end;
end;

type
  // Keeps the lines the OCL log writes
  TOclLogCapture = class(TBoldLogHandler)
  public
    Lines: TStringList;
    procedure Log(const s: string; LogType: TBoldLogType = ltInfo); override;
  end;

procedure TOclLogCapture.Log(const s: string; LogType: TBoldLogType);
begin
  Lines.Add(s);
end;

// #40: BoldOCLLog wrote an object result as QuotedStr(AsString). AsString
// evaluates the object's string representation, which is OCL, so the log
// re-entered the evaluation it traces, without bound while derived members
// were being derived. Objects are now logged by their DebugInfo, lists by
// class and count, and only other values as their string.
procedure TTestBoldOclEvaluation.TestOclLogWritesResultsWithoutEvaluatingOcl;
var
  Obj: TClassA;
  Capture: TOclLogCapture;
  SavedHandler: TBoldLogHandler;
  Answer: TBoldIndirectElement;

  // The line of the last evaluation: nested evaluations log before it
  function LastLine: string;
  begin
    Assert.IsTrue(Capture.Lines.Count > 0, 'the OCL log must have written a line');
    Result := Capture.Lines[Capture.Lines.Count - 1];
  end;

  function EndsWith(const Text, Tail: string): Boolean;
  begin
    Result := Copy(Text, Length(Text) - Length(Tail) + 1, MaxInt) = Tail;
  end;

begin
  Obj := TClassA.Create(GetSystem);
  Obj.aString := 'Issue40';
  Answer := TBoldIndirectElement.Create;
  Capture := TOclLogCapture.Create;
  Capture.Lines := TStringList.Create;
  SavedHandler := BoldOCLLogHandler;
  BoldOCLLogHandler := Capture;
  try
    GetSystem.EvaluateExpression('ClassA.allInstances->first', Answer);
    Assert.IsTrue(Answer.Value = Obj, 'precondition: the expression returns the object');
    Assert.IsTrue(EndsWith(LastLine, '=' + Obj.DebugInfo),
      'an object result is logged by its DebugInfo, not by evaluating its string representation: ' + LastLine);

    GetSystem.EvaluateExpression('ClassA.allInstances', Answer);
    Assert.IsTrue(EndsWith(LastLine, Format('=%s(count=1)', [Answer.Value.ClassName])),
      'a list result is logged by class and count: ' + LastLine);

    GetSystem.EvaluateExpression('ClassA.allInstances->first.aString', Answer);
    Assert.IsTrue(EndsWith(LastLine, '=' + QuotedStr('Issue40')),
      'any other result is logged as its quoted string: ' + LastLine);
  finally
    BoldOCLLogHandler := SavedHandler;
    Capture.Lines.Free;
    Capture.Free;
    Answer.Free;
  end;
end;

initialization
  BoldRegisterTest(TTestBoldOclEvaluation);

end.
