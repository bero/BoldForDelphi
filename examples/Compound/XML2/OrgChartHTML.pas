unit OrgChartHTML;

{ A list of Bold objects as a web page.

  TBoldXMLExporter (in the XMLExporter folder) writes the objects and the
  objects they refer to into an XML document; a style sheet from the XSL
  folder turns that document into HTML. This is what the EvaluateOCL action of
  dmServer does for the web client of this example, here without the COM
  server and the web server between the program and the browser. }

interface

uses
  BoldSystem,
  BoldManipulators;

{ The XML of the list, transformed by XSL\<AClassName>.xslt.
  AReferencedClasses names the classes whose objects are exported too when an
  object of the list refers to them. }
function ObjectsAsHTML(AManipulator: TBoldManipulator; AList: TBoldObjectList;
  const AClassName: string; const AReferencedClasses: array of string): string;

{ Writes that page to a file in the temporary folder and opens it. }
procedure ShowObjectsAsHTML(AManipulator: TBoldManipulator; AList: TBoldObjectList;
  const AClassName: string; const AReferencedClasses: array of string);

implementation

uses
  Winapi.Windows,
  Winapi.ShellAPI,
  System.SysUtils,
  System.IOUtils,
  Bold_MSXML_TLB,
  BoldDefs,
  BoldXMLExporter;

resourcestring
  sNoStyleSheet = 'The style sheet %s was not found next to the program or in a folder above it';
  sEmptyList = 'There is nothing to show: the list is empty';

// The XSL folder is part of the example, next to the project. The program
// may have been built into a folder below it.
function StyleSheetFileName(const AClassName: string): string;
var
  Folder: string;
  Level: Integer;
begin
  Folder := ExcludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0)));
  for Level := 0 to 3 do
  begin
    Result := TPath.Combine(TPath.Combine(Folder, 'XSL'), AClassName + '.xslt');
    if FileExists(Result) then
      Exit;
    Folder := ExtractFileDir(Folder);
  end;
  raise EBold.CreateFmt(sNoStyleSheet, ['XSL\' + AClassName + '.xslt']);
end;

function ObjectsAsHTML(AManipulator: TBoldManipulator; AList: TBoldObjectList;
  const AClassName: string; const AReferencedClasses: array of string): string;
var
  Exporter: TBoldXMLExporter;
  XMLDoc, XSLDoc: IXMLDOMDocument;
  RootElement: IXMLDOMElement;
begin
  if (AList = nil) or (AList.Count = 0) then
    raise EBold.Create(sEmptyList);
  XMLDoc := CoDOMDocument.Create;
  RootElement := XMLDoc.createElement(AList.BoldSystem.BoldSystemTypeInfo.ModelName);
  XMLDoc.documentElement := RootElement;
  Exporter := TBoldXMLExporter.Create;
  try
    Exporter.BoldManipulator := AManipulator;
    Exporter.ExportLinks := True;
    Exporter.ExportObjects(AList, RootElement, AReferencedClasses);
  finally
    Exporter.Free;
  end;
  XSLDoc := CoDOMDocument.Create;
  XSLDoc.load(StyleSheetFileName(AClassName));
  Result := string(XMLDoc.transformNode(XSLDoc));
end;

procedure ShowObjectsAsHTML(AManipulator: TBoldManipulator; AList: TBoldObjectList;
  const AClassName: string; const AReferencedClasses: array of string);
var
  FileName: string;
begin
  FileName := TPath.Combine(TPath.GetTempPath, 'OrgChart_' + AClassName + '.htm');
  TFile.WriteAllText(FileName, ObjectsAsHTML(AManipulator, AList, AClassName, AReferencedClasses),
    TEncoding.Unicode);
  ShellExecute(0, 'open', PChar(FileName), nil, nil, SW_SHOWNORMAL);
end;

end.
