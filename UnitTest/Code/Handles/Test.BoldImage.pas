unit Test.BoldImage;

{ Tests for the VCL TBoldImage (#162): the control shows the picture that a
  blob attribute holds, and writes a picture that is loaded into the control
  back to the object. The picture is held by a view adapter
  (TBoldImage.Viewer); only the bitmap adapter is used here.

  Not covered yet: showing the same attribute a second time, after a change of
  it or after a file was loaded into the control. The control then reads the
  stream of the blob from where the last read or write left it, and shows an
  empty picture or fails. The tests for that come with the fix.

  The control sits on a form that is created and never shown; Bold's display
  queue is run with TBoldQueueable.DisplayAll. The model is the one of
  Test.BoldGridCore (jehoBCBoldTest, in memory): a ClassA has the blob
  attribute aBlob.

  The clipboard is not touched, so cut, copy and paste are not covered: they
  would replace what the user of the machine has on the clipboard. Not
  covered either, as for every headless test of a control: painting and focus.

  Windows only: TBoldImage is a VCL control. On other platforms the unit is
  empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldReferenceHandle,
  BoldImage,
  jehoBCBoldTest,
  jehoBoldTestDataModule;

type
  [Category('Handles')]
  TTestBoldImage = class(TBoldTestCase)
  private
    FDataModule: TjehodmBoldTest;
    FHandle: TBoldReferenceHandle;
    FForm: TForm;
    FImage: TBoldImage;
    FObject: TClassA;
    FFileName: string;
    procedure PutABitmapIntoTheObject(AWidth, AHeight: Integer);
    function WidthOfTheBitmapInTheObject: Integer;
    function ABitmapFile(AWidth, AHeight: Integer): string;
    procedure LoadATextFile;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAnEmptyAttributeHasNoViewer;
    procedure TestShowsTheBitmapOfTheAttribute;
    // ApplyPolicy bapExit, the default: a control without the focus writes at once
    procedure TestAFileThatIsLoadedIsWrittenToTheObject;
    procedure TestWithApplyPolicyChangeAFileIsWrittenAtOnce;
    procedure TestWithApplyPolicyDemandEscapeTakesBackAFile;
    procedure TestAFileOfAnUnknownFormatIsRefused;
    procedure TestAReadOnlyControlLoadsNothing;
    procedure TestAutoSizeGivesTheControlTheSizeOfTheScaledPicture;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Classes,
  System.IOUtils,
  Vcl.Graphics,
  BoldDefs,
  BoldSystem,
  BoldQueue,
  BoldControlPackDefs;

type
  // Reaches the protected KeyPress
  TBoldImageAccess = class(TBoldImage);

{ TTestBoldImage }

procedure TTestBoldImage.SetUp;
begin
  inherited;
  FFileName := '';
  FDataModule := TjehodmBoldTest.Create(nil);
  FObject := TClassA.Create(FDataModule.BoldSystemHandle1.System);

  FHandle := TBoldReferenceHandle.Create(nil);
  FHandle.StaticSystemHandle := FDataModule.BoldSystemHandle1;
  FHandle.StaticValueTypeName := 'ClassA';
  FHandle.Value := FObject;

  FForm := TForm.CreateNew(nil);
  FImage := TBoldImage.Create(FForm);
  FImage.Parent := FForm;
  FImage.BoldProperties.Expression := 'aBlob';
  FImage.BoldHandle := FHandle;
end;

procedure TTestBoldImage.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FHandle);
  FreeAndNil(FDataModule);
  // A freed follower leaves an empty place in the display queue; displaying
  // clears them, so that the next test starts with an empty queue
  TBoldQueueable.DisplayAll;
  if (FFileName <> '') and FileExists(FFileName) then
    DeleteFile(FFileName);
  inherited;
end;

procedure TTestBoldImage.PutABitmapIntoTheObject(AWidth, AHeight: Integer);
var
  Bitmap: TBitmap;
  Stream: TMemoryStream;
begin
  Bitmap := TBitmap.Create;
  Stream := TMemoryStream.Create;
  try
    Bitmap.SetSize(AWidth, AHeight);
    Bitmap.SaveToStream(Stream);
    Stream.Position := 0;
    FObject.M_aBlob.LoadFromStream(Stream);
  finally
    Stream.Free;
    Bitmap.Free;
  end;
end;

function TTestBoldImage.WidthOfTheBitmapInTheObject: Integer;
var
  Bitmap: TBitmap;
  Stream: TMemoryStream;
begin
  Bitmap := TBitmap.Create;
  Stream := TMemoryStream.Create;
  try
    FObject.M_aBlob.SaveToStream(Stream);
    Stream.Position := 0;
    Bitmap.LoadFromStream(Stream);
    Result := Bitmap.Width;
  finally
    Stream.Free;
    Bitmap.Free;
  end;
end;

function TTestBoldImage.ABitmapFile(AWidth, AHeight: Integer): string;
var
  Bitmap: TBitmap;
begin
  FFileName := TPath.Combine(TPath.GetTempPath,
    'Test.BoldImage.' + TPath.GetGUIDFileName + '.bmp');
  Bitmap := TBitmap.Create;
  try
    Bitmap.SetSize(AWidth, AHeight);
    Bitmap.SaveToFile(FFileName);
  finally
    Bitmap.Free;
  end;
  Result := FFileName;
end;

procedure TTestBoldImage.LoadATextFile;
begin
  // The format is told by the extension; the file is never opened
  FImage.LoadFromFile('no such file.txt');
end;

procedure TTestBoldImage.TestAnEmptyAttributeHasNoViewer;
begin
  TBoldQueueable.DisplayAll;
  Assert.IsTrue(FObject.M_aBlob.IsNull, 'the attribute of a new object');
  Assert.IsNull(FImage.Viewer);
end;

procedure TTestBoldImage.TestShowsTheBitmapOfTheAttribute;
begin
  PutABitmapIntoTheObject(3, 2);
  TBoldQueueable.DisplayAll;
  Assert.IsNotNull(FImage.Viewer, 'a viewer for the picture');
  Assert.IsFalse(FImage.Viewer.Empty);
  Assert.AreEqual(3, FImage.Viewer.Width);
  Assert.AreEqual(2, FImage.Viewer.Height);
  Assert.AreEqual('image/bitmap', FImage.Viewer.ContentType, False);
end;

procedure TTestBoldImage.TestAFileThatIsLoadedIsWrittenToTheObject;
begin
  TBoldQueueable.DisplayAll;
  FImage.LoadFromFile(ABitmapFile(5, 4));
  Assert.IsFalse(FObject.M_aBlob.IsNull, 'written at once: the control does not have the focus');
  Assert.AreEqual(5, WidthOfTheBitmapInTheObject, 'the bitmap of the file');
end;

procedure TTestBoldImage.TestWithApplyPolicyChangeAFileIsWrittenAtOnce;
begin
  FImage.BoldProperties.ApplyPolicy := bapChange;
  TBoldQueueable.DisplayAll;
  FImage.LoadFromFile(ABitmapFile(5, 4));
  Assert.IsFalse(FObject.M_aBlob.IsNull);
  Assert.AreEqual(5, WidthOfTheBitmapInTheObject);
end;

procedure TTestBoldImage.TestWithApplyPolicyDemandEscapeTakesBackAFile;
var
  Key: Char;
begin
  FImage.BoldProperties.ApplyPolicy := bapDemand;
  TBoldQueueable.DisplayAll;
  FImage.LoadFromFile(ABitmapFile(5, 4));
  Assert.IsNotNull(FImage.Viewer, 'the control has the picture');
  Assert.AreEqual(5, FImage.Viewer.Width);
  Assert.IsTrue(FObject.M_aBlob.IsNull, 'not written: nobody has asked for it');
  Key := #27;
  TBoldImageAccess(FImage).KeyPress(Key);
  TBoldQueueable.DisplayAll;
  Assert.IsNull(FImage.Viewer, 'the control shows the empty attribute again');
  Assert.IsTrue(FObject.M_aBlob.IsNull);
end;

procedure TTestBoldImage.TestAFileOfAnUnknownFormatIsRefused;
begin
  TBoldQueueable.DisplayAll;
  Assert.WillRaise(LoadATextFile, EBold);
  Assert.IsTrue(FObject.M_aBlob.IsNull);
end;

procedure TTestBoldImage.TestAReadOnlyControlLoadsNothing;
begin
  FImage.ReadOnly := True;
  TBoldQueueable.DisplayAll;
  FImage.LoadFromFile(ABitmapFile(5, 4));
  Assert.IsNull(FImage.Viewer, 'no picture in the control');
  Assert.IsTrue(FObject.M_aBlob.IsNull, 'and none in the object');
end;

procedure TTestBoldImage.TestAutoSizeGivesTheControlTheSizeOfTheScaledPicture;
begin
  PutABitmapIntoTheObject(5, 4);
  TBoldQueueable.DisplayAll;
  FImage.AutoSize := True;
  FImage.Scale := 200;
  // What Paint does before it draws
  FImage.CalcDisplayRect;
  Assert.AreEqual(200, FImage.Scale);
  Assert.AreEqual(10, FImage.Width, 'twice the width of the picture');
  Assert.AreEqual(8, FImage.Height, 'twice its height');
end;

initialization
  BoldRegisterTest(TTestBoldImage);

{$ENDIF}

end.
