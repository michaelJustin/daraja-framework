{***

    Daraja HTTP Framework
    Copyright (c) 2016 Michael Justin

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU Affero General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU Affero General Public License for more details.

    You should have received a copy of the GNU Affero General Public License
    along with this program. If not, see <http://www.gnu.org/licenses/>.


    You can be released from the requirements of the license by purchasing
    a commercial license. Buying such a license is mandatory as soon as you
    develop commercial activities involving the Daraja framework without
    disclosing the source code of your own applications. These activities
    include: offering paid services to customers as an ASP, shipping Daraja
    with a closed source product.

***}

unit djFileUploadHelperTests;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  {$IFDEF FPC}fpcunit,testregistry{$ELSE}TestFramework{$ENDIF},
  djFileUploadHelper, djTypes,
  Classes;

type
  {*
   * Tests of the multipart/form-data parser with a stream, without a server.
   *
   * Request bodies and part contents are strings with one character per byte.
   *}
  TdjFileUploadHelperTests = class(TTestCase)
  private
    // one line per part: FieldName|FileName|ContentType
    FNames: TStringList;
    // the content as bytes, and as text
    FContents: array of string;
    FTexts: array of string;
    FIsFile: array of Boolean;
    procedure HandlePart(const Part: TdjUploadPart; const Response: TdjResponse);
    procedure Parse(const Body: string;
      const ContentType: string = 'multipart/form-data; boundary=XyZ');
    procedure CheckMalformed(const Body: string; const Msg: string;
      const ContentType: string = 'multipart/form-data; boundary=XyZ');
    procedure CheckContent(const Content: string);
    procedure CheckFileName(const Expected, HeaderValue: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // content
    procedure TestMultipleFiles;
    procedure TestLinesWithDots;
    procedure TestBinaryContent;
    procedure TestLineBreaksAreKept;
    procedure TestContentLargerThanReadBuffer;
    procedure TestDelimiterAcrossReadBuffers;
    procedure TestEmptyContent;

    // names and headers
    procedure TestFieldAndFile;
    procedure TestNoFileSelected;
    procedure TestUTF8Names;
    procedure TestNamesNotUTF8;
    procedure TestEncodedWordNames;
    procedure TestQuotedNames;
    procedure TestFileNameHasNoPath;
    procedure TestFileNameInvalidCharacters;
    procedure TestFoldedHeader;
    procedure TestFieldCharset;

    // boundary
    procedure TestQuotedBoundary;
    procedure TestBoundaryIsCaseSensitive;
    procedure TestBoundaryPrefixIsContent;
    procedure TestWhiteSpaceAfterBoundary;
    procedure TestPreambleAndEpilogue;
    procedure TestNoLineBreakAfterLastBoundary;
    procedure TestNoParts;

    // transfer encodings
    procedure TestIdentityTransferEncodings;
    procedure TestQuotedPrintable;
    procedure TestBase64;
    procedure TestInvalidBase64;
    procedure TestUnknownTransferEncoding;

    // malformed requests
    procedure TestTruncated;
    procedure TestInvalidContentType;
    procedure TestNoContent;
    procedure TestInvalidPartHeaders;

    // Indy's client
    procedure TestIndyClientStream;
  end;

  {*
   * Tests of HandleMultipartUpload with a real server on 127.0.0.1:8080.
   *}
  TdjFileUploadServerTests = class(TTestCase)
  private
    procedure Post(const Body: string; out Status: Integer;
      out Content: string);
  published
    procedure TestUpload;
    procedure TestMalformedRequest;
  end;

implementation

uses
  djServer, djWebAppContext, djWebComponent,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdHTTP, IdMultipartFormData,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  SysUtils;

const
  CRLF = #13#10;
  LAST = '--XyZ--' + CRLF;

  // e with acute accent, as bytes
  E_UTF8 = #$C3#$A9;
  E_LATIN1 = #$E9;
  // and as text
  E_TEXT = {$IFDEF FPC}#$C3#$A9{$ELSE}#$E9{$ENDIF};

{ helpers }

function PartWithHeaders(const Headers, Content: string): string;
begin
  Result := '--XyZ' + CRLF + Headers + CRLF + CRLF + Content + CRLF;
end;

function FilePart(const FileName, Content: string): string;
begin
  Result := PartWithHeaders('Content-Disposition: form-data; name="f"; filename="'
    + FileName + '"' + CRLF + 'Content-Type: application/octet-stream', Content);
end;

function FieldPart(const Name, Content: string; const MoreHeaders: string = ''): string;
begin
  Result := PartWithHeaders('Content-Disposition: form-data; name="' + Name + '"'
    + MoreHeaders, Content);
end;

function EncodedPart(const Encoding, Content: string): string;
begin
  Result := FieldPart('a', Content,
    CRLF + 'Content-Transfer-Encoding: ' + Encoding);
end;

function AllBytes: string;
var
  I: Integer;
begin
  SetLength(Result, 256);
  for I := 0 to 255 do
    Result[I + 1] := Char(I);
end;

function ToStream(const S: string): TMemoryStream;
var
  I: Integer;
  B: array of Byte;
begin
  SetLength(B, Length(S));
  for I := 1 to Length(S) do
    B[I - 1] := Ord(S[I]);
  Result := TMemoryStream.Create;
  if Length(B) > 0 then
    Result.WriteBuffer(B[0], Length(B));
  Result.Position := 0;
end;

function ReadAll(Stream: TStream): string;
var
  I: Integer;
  B: array of Byte;
begin
  SetLength(B, Stream.Size - Stream.Position);
  if Length(B) > 0 then
    Stream.ReadBuffer(B[0], Length(B));
  SetLength(Result, Length(B));
  for I := 1 to Length(Result) do
    Result[I] := Char(B[I - 1]);
end;

{ TdjFileUploadHelperTests }

procedure TdjFileUploadHelperTests.SetUp;
begin
  inherited;
  FNames := TStringList.Create;
end;

procedure TdjFileUploadHelperTests.TearDown;
begin
  FNames.Free;
  inherited;
end;

procedure TdjFileUploadHelperTests.HandlePart(const Part: TdjUploadPart;
  const Response: TdjResponse);
var
  I: Integer;
begin
  I := FNames.Add(Part.FieldName + '|' + Part.FileName + '|' + Part.ContentType);
  SetLength(FContents, I + 1);
  SetLength(FTexts, I + 1);
  SetLength(FIsFile, I + 1);
  FTexts[I] := Part.AsString;
  FContents[I] := ReadAll(Part.Stream);
  FIsFile[I] := Part.IsFile;
end;

procedure TdjFileUploadHelperTests.Parse(const Body, ContentType: string);
var
  Source: TStream;
begin
  FNames.Clear;
  FContents := nil;
  FTexts := nil;
  FIsFile := nil;
  Source := ToStream(Body);
  try
    ParseMultipartFormData(Source, ContentType, nil, HandlePart);
  finally
    Source.Free;
  end;
end;

procedure TdjFileUploadHelperTests.CheckMalformed(const Body, Msg,
  ContentType: string);
var
  Raised: Boolean;
begin
  Raised := False;
  try
    Parse(Body, ContentType);
  except
    on E: EdjFileUploadException do
      Raised := True;
  end;
  CheckTrue(Raised, Msg);
end;

// uploads the content between two other files, and checks all three
procedure TdjFileUploadHelperTests.CheckContent(const Content: string);
begin
  Parse(FilePart('1', 'first') + FilePart('2', Content)
    + FilePart('3', 'last') + LAST);
  CheckEquals(3, FNames.Count);
  CheckEquals('first', FContents[0]);
  CheckEquals(Length(Content), Length(FContents[1]));
  CheckTrue(Content = FContents[1], 'content');
  CheckEquals('last', FContents[2]);
end;

procedure TdjFileUploadHelperTests.CheckFileName(const Expected,
  HeaderValue: string);
begin
  Parse(FilePart(HeaderValue, 'x') + LAST);
  CheckEquals('f|' + Expected + '|application/octet-stream', FNames[0]);
  CheckTrue(FIsFile[0]);
end;

procedure TdjFileUploadHelperTests.TestMultipleFiles;
begin
  Parse(FilePart('a.txt', 'one') + FilePart('b.txt', 'two') + LAST);
  CheckEquals(2, FNames.Count);
  CheckEquals('f|a.txt|application/octet-stream', FNames[0]);
  CheckEquals('one', FContents[0]);
  CheckEquals('f|b.txt|application/octet-stream', FNames[1]);
  CheckEquals('two', FContents[1]);
end;

// issue #578
procedure TdjFileUploadHelperTests.TestLinesWithDots;
begin
  CheckContent('one' + CRLF + '.' + CRLF + 'two' + CRLF);
  CheckContent('..a' + CRLF + '...b' + CRLF + '..');
  CheckContent('.');
end;

procedure TdjFileUploadHelperTests.TestBinaryContent;
begin
  CheckContent(AllBytes + AllBytes);
end;

procedure TdjFileUploadHelperTests.TestLineBreaksAreKept;
begin
  CheckContent(#10'a'#10#13'b'#13#13#10#10);
  CheckContent(CRLF);
  CheckContent(CRLF + CRLF + '--' + CRLF + '--Xy' + CRLF);
end;

procedure TdjFileUploadHelperTests.TestContentLargerThanReadBuffer;
var
  S: string;
  I: Integer;
begin
  S := '';
  for I := 1 to 1200 do
    S := S + AllBytes;
  CheckContent(S);
end;

// the reads are 512 bytes, 1024 bytes, ... long
procedure TdjFileUploadHelperTests.TestDelimiterAcrossReadBuffers;
var
  I: Integer;
begin
  for I := 380 to 520 do
    CheckContent(StringOfChar(#13, I));
end;

procedure TdjFileUploadHelperTests.TestEmptyContent;
begin
  CheckContent('');

  // the line break after the headers also starts the delimiter
  Parse('--XyZ' + CRLF + 'Content-Disposition: form-data; name="a"' + CRLF
    + CRLF + FieldPart('b', 'x') + LAST);
  CheckEquals(2, FNames.Count);
  CheckEquals('a||', FNames[0]);
  CheckEquals('', FContents[0]);
  CheckEquals('x', FContents[1]);
end;

procedure TdjFileUploadHelperTests.TestFieldAndFile;
begin
  Parse(FieldPart('a', 'value ' + E_UTF8) + FilePart('b.txt', 'x') + LAST);
  CheckEquals(2, FNames.Count);
  CheckEquals('a||', FNames[0]);
  CheckFalse(FIsFile[0]);
  CheckEquals('value ' + E_TEXT, FTexts[0]);
  CheckTrue(FIsFile[1]);
end;

procedure TdjFileUploadHelperTests.TestNoFileSelected;
begin
  CheckFileName('', '');
end;

procedure TdjFileUploadHelperTests.TestUTF8Names;
begin
  CheckFileName(E_TEXT + '.txt', E_UTF8 + '.txt');

  Parse(FieldPart(E_UTF8, 'x') + LAST);
  CheckEquals(E_TEXT + '||', FNames[0]);
end;

procedure TdjFileUploadHelperTests.TestNamesNotUTF8;
begin
  CheckFileName(E_TEXT + '.txt', E_LATIN1 + '.txt');
end;

procedure TdjFileUploadHelperTests.TestEncodedWordNames;
begin
  CheckFileName(E_TEXT + '.txt', '=?UTF-8?B?w6kudHh0?=');
  CheckFileName(E_TEXT + '.txt', '=?ISO-8859-1?Q?=E9.txt?=');
end;

procedure TdjFileUploadHelperTests.TestQuotedNames;
begin
  Parse(PartWithHeaders(
    'content-disposition:FORM-DATA; filename=b.txt ;NAME="a;\"b\"=c"', 'x')
    + LAST);
  CheckEquals('a;"b"=c|b.txt|', FNames[0]);
end;

procedure TdjFileUploadHelperTests.TestFileNameHasNoPath;
begin
  CheckFileName('a.txt', '../../a.txt');
  CheckFileName('a.txt', '..\..\a.txt');
  CheckFileName('a.txt', 'C:\temp\a.txt');
  CheckFileName('a.txt', '/etc/a.txt');
  CheckFileName('', '..');
  CheckFileName('', '../..');
  CheckFileName('', 'dir/');

  // ..\a.txt and ../a.txt
  CheckFileName('a.txt', '=?UTF-8?B?Li5cYS50eHQ=?=');
  CheckFileName('a.txt', '=?UTF-8?Q?..=2Fa.txt?=');
end;

procedure TdjFileUploadHelperTests.TestFileNameInvalidCharacters;
begin
  CheckFileName('a.txt__$DATA', 'a.txt::$DATA');
  CheckFileName('_______', '*?<>|:'#1);
  CheckFileName('_a_', '\"a\"');
end;

procedure TdjFileUploadHelperTests.TestFoldedHeader;
begin
  Parse(PartWithHeaders('Content-Disposition: form-data;' + CRLF
    + ' name="a";' + CRLF + #9'filename="b.txt"', 'x') + LAST);
  CheckEquals('a|b.txt|', FNames[0]);
end;

procedure TdjFileUploadHelperTests.TestFieldCharset;
begin
  Parse(FieldPart('a', E_LATIN1,
    CRLF + 'Content-Type: text/plain; charset=ISO-8859-1') + LAST);
  CheckEquals(E_TEXT, FTexts[0]);
  CheckEquals(E_LATIN1, FContents[0]);
end;

procedure TdjFileUploadHelperTests.TestQuotedBoundary;
begin
  Parse('--a b:c' + CRLF + 'Content-Disposition: form-data; name="a"' + CRLF
    + CRLF + 'x' + CRLF + '--a b:c--',
    'Multipart/Form-Data; charset=utf-8; Boundary="a b:c"');
  CheckEquals(1, FNames.Count);
  CheckEquals('x', FContents[0]);
end;

procedure TdjFileUploadHelperTests.TestBoundaryIsCaseSensitive;
begin
  CheckContent('a' + CRLF + '--xyz' + CRLF + '--XYZ--' + CRLF + 'b');
end;

procedure TdjFileUploadHelperTests.TestBoundaryPrefixIsContent;
begin
  CheckContent('a' + CRLF + '--XyZabc' + CRLF + '--XyZ-' + CRLF + 'b--XyZ--');
end;

procedure TdjFileUploadHelperTests.TestWhiteSpaceAfterBoundary;
begin
  Parse('--XyZ '#9 + CRLF + 'Content-Disposition: form-data; name="a"' + CRLF
    + CRLF + 'x' + CRLF + LAST);
  CheckEquals(1, FNames.Count);
  CheckEquals('x', FContents[0]);
end;

procedure TdjFileUploadHelperTests.TestPreambleAndEpilogue;
begin
  Parse('preamble --XyZ' + CRLF + FieldPart('a', 'x') + LAST
    + FieldPart('b', 'y'));
  CheckEquals(1, FNames.Count);
  CheckEquals('x', FContents[0]);
end;

procedure TdjFileUploadHelperTests.TestNoLineBreakAfterLastBoundary;
begin
  Parse(FieldPart('a', 'x') + '--XyZ--');
  CheckEquals(1, FNames.Count);
  CheckEquals('x', FContents[0]);
end;

procedure TdjFileUploadHelperTests.TestNoParts;
begin
  Parse(LAST);
  CheckEquals(0, FNames.Count);
end;

procedure TdjFileUploadHelperTests.TestIdentityTransferEncodings;
begin
  Parse(EncodedPart('binary', '=41') + EncodedPart('8BIT', '=41')
    + EncodedPart('7bit', '=41') + LAST);
  CheckEquals(3, FNames.Count);
  CheckEquals('=41', FContents[0]);
  CheckEquals('=41', FContents[1]);
  CheckEquals('=41', FContents[2]);
end;

procedure TdjFileUploadHelperTests.TestQuotedPrintable;
begin
  Parse(EncodedPart('Quoted-Printable', 'a=3Db =C3=A9=' + CRLF + 'c' + CRLF + 'd')
    + EncodedPart('quoted-printable', '') + LAST);
  CheckEquals(2, FNames.Count);
  CheckEquals('a=b ' + E_TEXT + 'c' + CRLF + 'd', FTexts[0]);
  CheckEquals('', FTexts[1]);
end;

procedure TdjFileUploadHelperTests.TestBase64;
begin
  // the bytes 0, 255, 13, 10
  Parse(EncodedPart('base64', 'AP8N' + CRLF + 'Cg==' + CRLF)
    + EncodedPart('BASE64', '') + LAST);
  CheckEquals(2, FNames.Count);
  CheckTrue(FContents[0] = Char(0) + Char(255) + #13#10, 'content');
  CheckEquals('', FContents[1]);
end;

procedure TdjFileUploadHelperTests.TestInvalidBase64;
begin
  CheckMalformed(EncodedPart('base64', 'QUJD!A==') + LAST, 'invalid character');
  CheckMalformed(EncodedPart('base64', 'QUJDR') + LAST, 'invalid length');
end;

procedure TdjFileUploadHelperTests.TestUnknownTransferEncoding;
begin
  CheckMalformed(EncodedPart('x-unknown', 'x') + LAST, 'x-unknown');
end;

procedure TdjFileUploadHelperTests.TestTruncated;
var
  Body: string;
  I: Integer;
begin
  // cut off at every position before the end of the last boundary
  Body := FieldPart('a', 'x') + FilePart('b.txt', 'yy') + '--XyZ--';
  for I := 0 to Length(Body) - 1 do
    CheckMalformed(Copy(Body, 1, I), IntToStr(I));
  Parse(Body);
  CheckEquals(2, FNames.Count);
end;

procedure TdjFileUploadHelperTests.TestInvalidContentType;
begin
  CheckMalformed(LAST, 'empty', '');
  CheckMalformed(LAST, 'type', 'application/x-www-form-urlencoded; boundary=XyZ');
  CheckMalformed(LAST, 'no boundary', 'multipart/form-data');
  CheckMalformed('----' + CRLF, 'empty boundary', 'multipart/form-data; boundary=""');
  CheckMalformed('--' + StringOfChar('a', 71) + '--', 'boundary too long',
    'multipart/form-data; boundary=' + StringOfChar('a', 71));
end;

// Indy's server does not create a PostStream for a request without content
procedure TdjFileUploadHelperTests.TestNoContent;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    ParseMultipartFormData(nil, 'multipart/form-data; boundary=XyZ', nil,
      HandlePart);
  except
    on E: EdjFileUploadException do
      Raised := True;
  end;
  CheckTrue(Raised);
end;

procedure TdjFileUploadHelperTests.TestInvalidPartHeaders;
begin
  CheckMalformed('--XyZ' + CRLF + CRLF + 'x' + CRLF + LAST, 'no headers');
  CheckMalformed('--XyZ' + CRLF + LAST, 'empty part');
  CheckMalformed(PartWithHeaders('Content-Disposition: form-data', 'x') + LAST,
    'no name');
  CheckMalformed(PartWithHeaders('Content-Disposition: attachment; name="a"', 'x')
    + LAST, 'not form-data');
  CheckMalformed(PartWithHeaders('X-Test: ' + StringOfChar('a', 20000) + CRLF
    + 'Content-Disposition: form-data; name="a"', 'x') + LAST, 'too long');
end;

procedure TdjFileUploadHelperTests.TestIndyClientStream;
var
  Form: TIdMultiPartFormDataStream;
  Content, Source: TStream;
begin
  Content := ToStream(AllBytes);
  try
    Form := TIdMultiPartFormDataStream.Create;
    try
      // sent as quoted-printable, with the file name as an encoded word
      Form.AddFormField('a', 'x = ' + E_TEXT, 'utf-8');
      Form.AddFormField('f', 'application/octet-stream', '', Content, 'b.bin');
      Form.AddFormField('last', 'y', 'utf-8').ContentTransfer := 'base64';

      // Form can only seek to its start, so copy it like a server does
      Source := TMemoryStream.Create;
      try
        Source.CopyFrom(Form, 0);
        Source.Position := 0;
        ParseMultipartFormData(Source, Form.RequestContentType, nil, HandlePart);
      finally
        Source.Free;
      end;
    finally
      Form.Free;
    end;
  finally
    Content.Free;
  end;

  CheckEquals(3, FNames.Count);
  // the encoder of Indy's client ends the text with a line break
  CheckEquals('x = ' + E_TEXT, TrimRight(FTexts[0]));
  CheckEquals('f|b.bin|application/octet-stream', FNames[1]);
  CheckTrue(FContents[1] = AllBytes, 'content');
  CheckEquals('y', FTexts[2]);
end;

{ TdjFileUploadServerTests }

type
  TUploadComponent = class(TdjWebComponent)
  private
    procedure HandlePart(const Part: TdjUploadPart; const Response: TdjResponse);
  public
    procedure OnPost(Request: TdjRequest; Response: TdjResponse); override;
  end;

procedure TUploadComponent.HandlePart(const Part: TdjUploadPart;
  const Response: TdjResponse);
begin
  Response.ContentText := Response.ContentText + Part.FieldName + ','
    + Part.FileName + ',' + IntToStr(Part.Stream.Size) + ';';
end;

procedure TUploadComponent.OnPost(Request: TdjRequest; Response: TdjResponse);
begin
  try
    HandleMultipartUpload(Request, Response, HandlePart);
  except
    on E: EdjFileUploadException do
    begin
      Response.ResponseNo := 400;
      Response.ContentText := 'malformed';
    end;
  end;
end;

procedure TdjFileUploadServerTests.Post(const Body: string;
  out Status: Integer; out Content: string);
var
  Server: TdjServer;
  Context: TdjWebAppContext;
  Client: TIdHTTP;
  Source: TStream;
begin
  Server := TdjServer.Create(8080);
  try
    Context := TdjWebAppContext.Create('');
    Context.Add(TUploadComponent, '/upload');
    Server.Add(Context);
    Server.Start;

    Source := ToStream(Body);
    try
      Client := TIdHTTP.Create(nil);
      try
        Client.HTTPOptions := Client.HTTPOptions
          + [hoNoProtocolErrorException, hoWantProtocolErrorContent];
        Client.ReadTimeout := 10000;
        Client.Request.ContentType := 'multipart/form-data; boundary=XyZ';
        Content := Client.Post('http://127.0.0.1:8080/upload', Source);
        Status := Client.ResponseCode;
      finally
        Client.Free;
      end;
    finally
      Source.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TdjFileUploadServerTests.TestUpload;
var
  Status: Integer;
  Content: string;
begin
  Post(FieldPart('a', 'x') + FilePart('all.bin', AllBytes)
    + FilePart('dot.txt', CRLF + '.' + CRLF) + LAST, Status, Content);
  CheckEquals(200, Status);
  CheckEquals('a,,1;f,all.bin,256;f,dot.txt,5;', Content);
end;

// issue #578: a truncated request caused an endless loop
procedure TdjFileUploadServerTests.TestMalformedRequest;
var
  Status: Integer;
  Content: string;
begin
  Post(FilePart('a.txt', 'x'), Status, Content);
  CheckEquals(400, Status);
  CheckEquals('malformed', Content);
end;

end.
