unit Test.BoldXCVTreeView;

{ Tests for the VCL TBoldXCVTreeView (#162): a TBoldTreeView that turns the
  clipboard messages of Windows (WM_CUT, WM_COPY, WM_PASTE) into the events
  OnCut, OnCopy and OnPaste. What a cut, a copy or a paste of a node means is
  left to the application, so the events are all there is to test; the tree
  itself is covered by Test.BoldTreeView.

  The tree sits on a form that is created and never shown, and is bound to
  nothing. The clipboard is not touched: the control does not read or write
  it.

  Not covered: a label that is being edited, where the control passes the
  message on to the edit window of the label instead. That needs the focus.

  Windows only: TBoldXCVTreeView is a VCL control. On other platforms the
  unit is empty. }

interface

{$IFDEF MSWINDOWS}
uses
  Vcl.Forms,
  BoldTestFramework,
  BoldXCVTreeView;

type
  [Category('Handles')]
  TTestBoldXCVTreeView = class(TBoldTestCase)
  private
    FForm: TForm;
    FTree: TBoldXCVTreeView;
    FCuts: Integer;
    FCopies: Integer;
    FPastes: Integer;
    FSender: TObject;
    procedure TreeCut(Sender: TObject);
    procedure TreeCopy(Sender: TObject);
    procedure TreePaste(Sender: TObject);
    procedure ListenToTheTree;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestACopyMessageCallsOnCopy;
    procedure TestACutMessageCallsOnCut;
    procedure TestAPasteMessageCallsOnPaste;
    procedure TestWithoutEventsTheMessagesDoNothing;
  end;
{$ENDIF}

implementation

{$IFDEF MSWINDOWS}

uses
  SysUtils,
  Winapi.Messages,
  BoldQueue;

{ TTestBoldXCVTreeView }

procedure TTestBoldXCVTreeView.SetUp;
begin
  inherited;
  FForm := TForm.CreateNew(nil);
  FTree := TBoldXCVTreeView.Create(FForm);
  FTree.Parent := FForm;
  FTree.HandleNeeded;
  FCuts := 0;
  FCopies := 0;
  FPastes := 0;
  FSender := nil;
end;

procedure TTestBoldXCVTreeView.TearDown;
begin
  FreeAndNil(FForm);
  // A freed follower leaves an empty place in the display queue; displaying
  // clears them, so that the next test starts with an empty queue
  TBoldQueueable.DisplayAll;
  inherited;
end;

procedure TTestBoldXCVTreeView.TreeCut(Sender: TObject);
begin
  Inc(FCuts);
  FSender := Sender;
end;

procedure TTestBoldXCVTreeView.TreeCopy(Sender: TObject);
begin
  Inc(FCopies);
  FSender := Sender;
end;

procedure TTestBoldXCVTreeView.TreePaste(Sender: TObject);
begin
  Inc(FPastes);
  FSender := Sender;
end;

procedure TTestBoldXCVTreeView.ListenToTheTree;
begin
  FTree.OnCut := TreeCut;
  FTree.OnCopy := TreeCopy;
  FTree.OnPaste := TreePaste;
end;

procedure TTestBoldXCVTreeView.TestACopyMessageCallsOnCopy;
begin
  ListenToTheTree;
  FTree.Perform(WM_COPY, 0, 0);
  Assert.AreEqual(1, FCopies, 'OnCopy');
  Assert.AreEqual(0, FCuts + FPastes, 'and no other event');
  Assert.AreSame(FTree, FSender, 'the tree is the sender');
end;

procedure TTestBoldXCVTreeView.TestACutMessageCallsOnCut;
begin
  ListenToTheTree;
  FTree.Perform(WM_CUT, 0, 0);
  Assert.AreEqual(1, FCuts, 'OnCut');
  Assert.AreEqual(0, FCopies + FPastes, 'and no other event');
  Assert.AreSame(FTree, FSender, 'the tree is the sender');
end;

procedure TTestBoldXCVTreeView.TestAPasteMessageCallsOnPaste;
begin
  ListenToTheTree;
  FTree.Perform(WM_PASTE, 0, 0);
  Assert.AreEqual(1, FPastes, 'OnPaste');
  Assert.AreEqual(0, FCuts + FCopies, 'and no other event');
  Assert.AreSame(FTree, FSender, 'the tree is the sender');
end;

procedure TTestBoldXCVTreeView.TestWithoutEventsTheMessagesDoNothing;
begin
  FTree.Perform(WM_CUT, 0, 0);
  FTree.Perform(WM_COPY, 0, 0);
  FTree.Perform(WM_PASTE, 0, 0);
  Assert.AreEqual(0, FCuts + FCopies + FPastes);
  Assert.AreEqual(0, FTree.Items.Count, 'the empty tree stays empty');
end;

initialization
  BoldRegisterTest(TTestBoldXCVTreeView);

{$ENDIF}

end.
