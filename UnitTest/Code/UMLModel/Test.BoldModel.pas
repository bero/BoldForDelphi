unit Test.BoldModel;

{ How a TBoldModel streams into a form file. The designer writes every stored
  property when it saves a form or data module, so a model that only holds the
  empty default model, and Boldify settings at their defaults, must not be
  stored: otherwise saving a data module that loads its model at run time (such
  as the Invoicing example's dmInvoicing) adds an empty model to its form file. }

interface

uses
  BoldModel,
  BoldSubscription,
  BoldTestFramework;

type
  {$IFNDEF FPC}
  [Category('UMLModel')]
  {$ENDIF}
  TTestBoldModelStreaming = class(TBoldTestCase)
  published
    procedure TestEmptyModelIsNotStreamed;
    procedure TestModelWithContentIsStreamed;
    procedure TestModelSurvivesStreaming;
    procedure TestDefaultBoldifyIsNotStreamed;
    procedure TestChangedBoldifyIsStreamed;
    procedure TestChangedBoldifySurvivesStreaming;
  end;

  { The model tells the designer about its changes, so that the IDE knows that
    the form or data module needs to be saved }
  {$IFNDEF FPC}
  [Category('UMLModel')]
  {$ENDIF}
  TTestBoldModelChanges = class(TBoldTestCase)
  private
    fChanges: Integer;
    fModel: TBoldModel;
    fSubscriber: TBoldPassthroughSubscriber;
    procedure ModelChanged(Originator: TObject; OriginalEvent: TBoldEvent; RequestedEvent: TBoldRequestedEvent);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEnsureTypesIsNoChange;
    procedure TestChangeAfterEnsureTypesIsReported;
  end;

implementation

uses
  Classes,
  SysUtils,
  BoldAbstractModel,
  BoldMeta;

const
  cModelProperty = 'Model = (';
  cModelName = 'StreamedModel';

// The component as the text a form file stores it in.
function StreamAsText(Component: TComponent): string;
var
  Binary, Text: TMemoryStream;
  Bytes: AnsiString;
begin
  Binary := TMemoryStream.Create;
  Text := TMemoryStream.Create;
  try
    Binary.WriteComponent(Component);
    Binary.Position := 0;
    ObjectBinaryToText(Binary, Text);
    SetLength(Bytes, Text.Size);
    if Text.Size > 0 then
      Move(Text.Memory^, Bytes[1], Text.Size);
    Result := string(Bytes);
  finally
    Text.Free;
    Binary.Free;
  end;
end;

// Streams Source out and into Target, as saving and loading a form file does.
procedure CopyByStreaming(Source, Target: TComponent);
var
  Binary: TMemoryStream;
begin
  Binary := TMemoryStream.Create;
  try
    Binary.WriteComponent(Source);
    Binary.Position := 0;
    Binary.ReadComponent(Target);
  finally
    Binary.Free;
  end;
end;

procedure TTestBoldModelStreaming.TestEmptyModelIsNotStreamed;
var
  Model: TBoldModel;
  Text: string;
begin
  Model := TBoldModel.Create(nil);
  try
    Text := StreamAsText(Model);
    Assert.IsFalse(Pos(cModelProperty, Text) > 0, Text);
  finally
    Model.Free;
  end;
end;

procedure TTestBoldModelStreaming.TestModelWithContentIsStreamed;
var
  Model: TBoldModel;
  Text: string;
begin
  Model := TBoldModel.Create(nil);
  try
    Model.SetFromModel(TMoldModel.Create(nil, cModelName));
    Text := StreamAsText(Model);
    Assert.IsTrue(Pos(cModelProperty, Text) > 0, Text);
    Assert.IsTrue(Pos(cModelName, Text) > 0, Text);
  finally
    Model.Free;
  end;
end;

procedure TTestBoldModelStreaming.TestModelSurvivesStreaming;
var
  Source, Target: TBoldModel;
begin
  Source := TBoldModel.Create(nil);
  Target := TBoldModel.Create(nil);
  try
    Source.SetFromModel(TMoldModel.Create(nil, cModelName));
    CopyByStreaming(Source, Target);
    Assert.AreEqual(cModelName, Target.MoldModel.Name);
  finally
    Target.Free;
    Source.Free;
  end;
end;

procedure TTestBoldModelStreaming.TestDefaultBoldifyIsNotStreamed;
var
  Model: TBoldModel;
  Text: string;
begin
  Model := TBoldModel.Create(nil);
  try
    Text := StreamAsText(Model);
    Assert.IsFalse(Pos('Boldify.', Text) > 0, Text);
  finally
    Model.Free;
  end;
end;

procedure TTestBoldModelStreaming.TestChangedBoldifyIsStreamed;
var
  Model: TBoldModel;
  Text: string;
begin
  Model := TBoldModel.Create(nil);
  try
    Model.Boldify.DefaultNavigableMultiplicity := '1';
    Model.Boldify.DefaultNonNavigableMultiplicity := '1..*';
    Model.Boldify.EnforceDefaultUMLCase := True;
    Text := StreamAsText(Model);
    Assert.IsTrue(Pos('Boldify.DefaultNavigableMultiplicity', Text) > 0, Text);
    Assert.IsTrue(Pos('Boldify.DefaultNonNavigableMultiplicity', Text) > 0, Text);
    Assert.IsTrue(Pos('Boldify.EnforceDefaultUMLCase', Text) > 0, Text);
  finally
    Model.Free;
  end;
end;

procedure TTestBoldModelStreaming.TestChangedBoldifySurvivesStreaming;
var
  Source, Target: TBoldModel;
begin
  Source := TBoldModel.Create(nil);
  Target := TBoldModel.Create(nil);
  try
    Source.Boldify.DefaultNavigableMultiplicity := '1';
    Source.Boldify.DefaultNonNavigableMultiplicity := '1..*';
    Source.Boldify.EnforceDefaultUMLCase := True;
    CopyByStreaming(Source, Target);
    Assert.AreEqual('1', Target.Boldify.DefaultNavigableMultiplicity);
    Assert.AreEqual('1..*', Target.Boldify.DefaultNonNavigableMultiplicity);
    Assert.IsTrue(Target.Boldify.EnforceDefaultUMLCase);
  finally
    Target.Free;
    Source.Free;
  end;
end;

{ TTestBoldModelChanges }

procedure TTestBoldModelChanges.SetUp;
begin
  inherited;
  fChanges := 0;
  fModel := TBoldModel.Create(nil);
  fModel.EnsuredUMLModel;
  fSubscriber := TBoldPassthroughSubscriber.Create(ModelChanged);
  fModel.AddSubscription(fSubscriber, beModelChanged);
end;

procedure TTestBoldModelChanges.TearDown;
begin
  FreeAndNil(fSubscriber);
  FreeAndNil(fModel);
  inherited;
end;

procedure TTestBoldModelChanges.ModelChanged(Originator: TObject; OriginalEvent: TBoldEvent; RequestedEvent: TBoldRequestedEvent);
begin
  Inc(fChanges);
end;

// The model editor calls EnsureTypes each time it opens
procedure TTestBoldModelChanges.TestEnsureTypesIsNoChange;
begin
  fModel.EnsureTypes;
  Assert.IsTrue(fModel.DataTypes.Count > 0, 'No data types');
  Assert.AreEqual(0, fChanges);
end;

procedure TTestBoldModelChanges.TestChangeAfterEnsureTypesIsReported;
begin
  fModel.EnsureTypes;
  fChanges := 0;
  fModel.EnsuredUMLModel.Name := 'Changed';
  Assert.AreEqual(1, fChanges);
end;

initialization
  BoldRegisterTest(TTestBoldModelStreaming);
  BoldRegisterTest(TTestBoldModelChanges);

end.
