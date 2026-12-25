(*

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

*)
unit MalformedRequestTests;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  {$IFDEF FPC}fpcunit,testregistry{$ELSE}TestFramework{$ENDIF},
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdContext, IdHeaderList,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  djServer, djHTTPConnector;

type
  {*
   * Sends malformed requests to a server on 127.0.0.1:8080.
   *
   * Indy parses the requests. Its versions differ in what they reject, so
   * some tests accept more than one result. After every request, the tests
   * check that the server
   * - has sent a response, or has closed the connection
   * - still answers a valid request
   * - has no connection left, so that no thread is blocked
   *}
  TMalformedRequestTests = class(TTestCase)
  private
    FServer: TdjServer;
    FConnector: TdjHTTPConnector;
    // the status codes of the responses, for example '200 400'
    FStatus: string;
    FResponse: string;
    procedure Transmit(Data: string; Disconnect: Boolean);
    procedure CheckServerIsReady(const Msg: string);
    // sends the data, and waits until the server closes the connection
    procedure Send(const Data: string; const Msg: string = '');
    // sends the data, and closes the connection
    procedure SendAndDisconnect(const Data: string; const Msg: string = '');
    procedure CheckStatus(const Expected: string; const Msg: string = '');
    // one response with status 4xx, and no component has been called
    procedure CheckRejected(const Msg: string);
    // no component has been called; the connection may be closed at once
    procedure CheckNotHandled(const Msg: string);
    procedure BlockHeaders(AContext: TIdContext; const AUri: string;
      AHeaders: TIdHeaderList; var VContinueProcessing: Boolean);
    procedure SetBlockedResponse(AContext: TIdContext; AHeaders: TIdHeaderList;
      var VResponseNo: Integer; var VResponseText, VContentText: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestValidRequests;

    procedure TestContentLengthMissing;
    procedure TestContentLengthInvalid;
    procedure TestContentLengthRepeated;
    procedure TestContentLengthLargerThanBody;
    procedure TestContentLengthSmallerThanBody;

    procedure TestChunkSizeInvalid;
    procedure TestChunkSizeSmallerThanChunk;
    procedure TestLastChunkMissing;
    procedure TestTransferEncodingUnknown;
    procedure TestContentLengthAndTransferEncoding;
    procedure TestInvalidHeaderNames;
    procedure TestHeaderEventsOfApplication;

    procedure TestControlCharactersInTarget;
    procedure TestInvalidPercentEncoding;
    procedure TestEncodedPathTraversal;
    procedure TestLongTarget;

    procedure TestManyHeaders;
    procedure TestLongHeader;
    procedure TestMalformedRequestLine;
    procedure TestMissingHost;

    procedure TestDisconnectInHeaders;
  end;

implementation

uses
  djWebAppContext, djWebComponent, djDefaultWebComponent, djTypes,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdTCPClient, IdException, IdStack, IdGlobal,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  Classes, SysUtils;

const
  TIMEOUT = 10000;
  HOST = 'Host: 127.0.0.1:8080'#13#10;
  CLOSE = 'Connection: close'#13#10;
  CHUNKED = 'Transfer-Encoding: chunked'#13#10;
  GET_NEXT = 'GET /echo HTTP/1.1'#13#10 + HOST + CLOSE + #13#10;
  POST_ECHO = 'POST /echo HTTP/1.1'#13#10 + HOST;

type
  // answers with the size of the request body
  TEchoComponent = class(TdjWebComponent)
  public
    procedure OnGet(Request: TdjRequest; Response: TdjResponse); override;
    procedure OnPost(Request: TdjRequest; Response: TdjResponse); override;
  end;

var
  // written by the server thread before it responds or disconnects, and read
  // by the test after that
  EchoCalls: Integer;

procedure TEchoComponent.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Inc(EchoCalls);
  Response.ContentText := 'get';
end;

procedure TEchoComponent.OnPost(Request: TdjRequest; Response: TdjResponse);
begin
  Inc(EchoCalls);
  if Request.PostStream = nil then
    Response.ContentText := 'size=none'
  else
    Response.ContentText := 'size=' + IntToStr(Request.PostStream.Size);
end;

// a GET request for the target
function Get(const Target: string): string;
begin
  Result := 'GET ' + Target + ' HTTP/1.1'#13#10 + HOST + CLOSE + #13#10;
end;

{ TMalformedRequestTests }

procedure TMalformedRequestTests.SetUp;
var
  Context: TdjWebAppContext;
begin
  inherited;

  FServer := TdjServer.Create;
  FConnector := TdjHTTPConnector.Create(FServer.Handler);
  FConnector.Host := '127.0.0.1';
  FConnector.Port := 8080;
  FServer.AddConnector(FConnector);

  Context := TdjWebAppContext.Create('');
  Context.Add(TEchoComponent, '/echo/*');
  FServer.Add(Context);

  // serves the files in webapps\test
  Context := TdjWebAppContext.Create('test');
  Context.Add(TdjDefaultWebComponent, '/');
  FServer.Add(Context);

  FServer.Start;
end;

procedure TMalformedRequestTests.TearDown;
begin
  FServer.Free;
  inherited;
end;

procedure TMalformedRequestTests.Transmit(Data: string;
  Disconnect: Boolean);
var
  Client: TIdTCPClient;
  P: Integer;
  TimedOut: Boolean;
begin
  FStatus := '';
  FResponse := '';
  EchoCalls := 0;
  TimedOut := False;

  Client := TIdTCPClient.Create(nil);
  try
    Client.Host := '127.0.0.1';
    Client.Port := 8080;
    Client.ReadTimeout := TIMEOUT;
    Client.Connect;
    try
      Client.IOHandler.Write(Data);
      if not Disconnect then
      begin
        repeat
          FResponse := FResponse + Client.IOHandler.ReadLn + #10;
          TimedOut := Client.IOHandler.ReadLnTimedout;
        until TimedOut;
      end;
    except
      // the server has closed the connection, maybe before it has read all
      on E: EIdConnClosedGracefully do ;
      on E: EIdSocketError do ;
    end;
    // the last line has no line break
    if Assigned(Client.IOHandler) then
      FResponse := FResponse + Client.IOHandler.InputBufferAsString;
    Client.Disconnect;
  finally
    Client.Free;
  end;

  CheckFalse(TimedOut, 'no response and no disconnect');

  // collect the status codes
  P := Pos('HTTP/1.1 ', FResponse);
  Data := FResponse;
  while P > 0 do
  begin
    Delete(Data, 1, P + 8);
    FStatus := Trim(FStatus + ' ' + Copy(Data, 1, 3));
    P := Pos('HTTP/1.1 ', Data);
  end;
end;

procedure TMalformedRequestTests.CheckServerIsReady(const Msg: string);
var
  I: Integer;
  SavedStatus, SavedResponse: string;
  SavedCalls: Integer;
begin
  // the server removes a connection shortly after it is closed
  I := 0;
  while (FConnector.HTTPServer.Contexts.Count > 0) and (I < TIMEOUT div 10) do
  begin
    Sleep(10);
    Inc(I);
  end;
  CheckEquals(0, FConnector.HTTPServer.Contexts.Count,
    Msg + ': connections left');

  SavedStatus := FStatus;
  SavedResponse := FResponse;
  SavedCalls := EchoCalls;
  Transmit(GET_NEXT, False);
  CheckEquals('200', FStatus, Msg + ': next request');
  FStatus := SavedStatus;
  FResponse := SavedResponse;
  EchoCalls := SavedCalls;
end;

procedure TMalformedRequestTests.Send(const Data, Msg: string);
begin
  Transmit(Data, False);
  CheckServerIsReady(Msg);
end;

procedure TMalformedRequestTests.SendAndDisconnect(const Data, Msg: string);
begin
  Transmit(Data, True);
  CheckServerIsReady(Msg);
end;

procedure TMalformedRequestTests.CheckStatus(const Expected, Msg: string);
begin
  CheckEquals(Expected, FStatus, Msg);
end;

procedure TMalformedRequestTests.CheckRejected(const Msg: string);
begin
  CheckTrue((Length(FStatus) = 3) and (FStatus[1] = '4'),
    Msg + ': status ' + FStatus);
  CheckNotHandled(Msg);
end;

procedure TMalformedRequestTests.CheckNotHandled(const Msg: string);
begin
  CheckEquals(0, EchoCalls, Msg + ': component called');
  CheckEquals(0, Pos('200', FStatus), Msg + ': status ' + FStatus);
end;

// The other tests are only meaningful if these requests work.
procedure TMalformedRequestTests.TestValidRequests;
begin
  Send(Get('/echo'));
  CheckStatus('200');
  Send(POST_ECHO + CLOSE + 'Content-Length: 3'#13#10#13#10'abc');
  CheckStatus('200');
  CheckTrue(Pos('size=3', FResponse) > 0, FResponse);
  Send(POST_ECHO + CLOSE + CHUNKED + #13#10'3'#13#10'abc'#13#10'0'#13#10#13#10);
  CheckStatus('200');
  CheckTrue(Pos('size=3', FResponse) > 0, FResponse);
  Send(POST_ECHO + CLOSE + 'transfer-encoding:Chunked '#13#10
    + #13#10'3'#13#10'abc'#13#10'0'#13#10#13#10);
  CheckStatus('200');
  Send(POST_ECHO + CLOSE + 'content-length:0'#13#10#13#10);
  CheckStatus('200');
  Send(Get('/test/static.html'));
  CheckStatus('200');
end;

procedure TMalformedRequestTests.TestContentLengthMissing;
begin
  Send(POST_ECHO + CLOSE + #13#10'abc', 'with body');
  CheckStatus('411');
  CheckNotHandled('with body');

  Send(POST_ECHO + CLOSE + #13#10, 'without body');
  CheckStatus('200');
  CheckTrue(Pos('size=none', FResponse) > 0, FResponse);
end;

procedure TMalformedRequestTests.TestContentLengthInvalid;
const
  VALUES: array[0..10] of string = ('-5', 'abc', '3x', '3,3',
    '99999999999999999999', '+3', '$3', '0x3', '3 3', '', #11'3');
var
  I: Integer;
begin
  for I := Low(VALUES) to High(VALUES) do
  begin
    Send(POST_ECHO + CLOSE + 'Content-Length: ' + VALUES[I]
      + #13#10#13#10'abc', VALUES[I]);
    CheckStatus('400', VALUES[I]);
    CheckNotHandled(VALUES[I]);
    CheckTrue(Pos('<h1>400 Bad Request</h1>', FResponse) > 0, FResponse);
  end;
end;

procedure TMalformedRequestTests.TestContentLengthRepeated;
begin
  Send(POST_ECHO + CLOSE + 'Content-Length: 3'#13#10'Content-Length: 4'#13#10
    + #13#10'abcd', 'different');
  CheckStatus('400', 'different');
  CheckNotHandled('different');

  Send(POST_ECHO + CLOSE + 'Content-Length: 3'#13#10'Content-Length: 3'#13#10
    + #13#10'abc', 'same');
  CheckStatus('400', 'same');
  CheckNotHandled('same');
end;

procedure TMalformedRequestTests.TestContentLengthLargerThanBody;
begin
  SendAndDisconnect(POST_ECHO + 'Content-Length: 10'#13#10#13#10'abc');
  CheckNotHandled('');
end;

procedure TMalformedRequestTests.TestContentLengthSmallerThanBody;
begin
  // the rest is read as the next request line, which is not valid
  Send(POST_ECHO + 'Content-Length: 3'#13#10#13#10'abcdef'#13#10#13#10);
  CheckEquals('200', Copy(FStatus, 1, 3));
  CheckTrue(Pos('size=3', FResponse) > 0, FResponse);
  CheckEquals(1, EchoCalls);
end;

// Older versions of Indy read an invalid size as 0, which ends the body.
procedure TMalformedRequestTests.TestChunkSizeInvalid;
const
  SIZES: array[0..3] of string = ('zz', '', '3 3', '0x3');
var
  I: Integer;
begin
  for I := Low(SIZES) to High(SIZES) do
  begin
    Send(POST_ECHO + CLOSE + CHUNKED + #13#10 + SIZES[I]
      + #13#10'abc'#13#10'0'#13#10#13#10, SIZES[I]);
    if FStatus <> '400' then
    begin
      CheckStatus('200', SIZES[I]);
      CheckTrue(Pos('size=0', FResponse) > 0, SIZES[I] + ': ' + FResponse);
    end;
  end;
end;

procedure TMalformedRequestTests.TestChunkSizeSmallerThanChunk;
begin
  Send(POST_ECHO + CLOSE + CHUNKED + #13#10'2'#13#10'abcd'#13#10'0'#13#10#13#10);
  if FStatus <> '400' then
  begin
    CheckStatus('200');
    CheckTrue(Pos('size=2', FResponse) > 0, FResponse);
  end;
end;

procedure TMalformedRequestTests.TestLastChunkMissing;
begin
  SendAndDisconnect(POST_ECHO + CHUNKED + #13#10'3'#13#10'abc'#13#10,
    'after a chunk');
  CheckNotHandled('after a chunk');
  SendAndDisconnect(POST_ECHO + CHUNKED + #13#10'9'#13#10'abc',
    'in a chunk');
  CheckNotHandled('in a chunk');
  SendAndDisconnect(POST_ECHO + CHUNKED + #13#10, 'no chunk');
  CheckNotHandled('no chunk');
end;

procedure TMalformedRequestTests.TestTransferEncodingUnknown;
const
  VALUES: array[0..6] of string = ('gzip', 'xchunked', 'gzip, chunked',
    'chunked, chunked', 'identity', '', #11'chunked');
var
  I: Integer;
begin
  for I := Low(VALUES) to High(VALUES) do
  begin
    Send(POST_ECHO + CLOSE + 'Transfer-Encoding: ' + VALUES[I] + #13#10#13#10
      + '3'#13#10'abc'#13#10'0'#13#10#13#10, VALUES[I]);
    CheckStatus('400', VALUES[I]);
    CheckNotHandled(VALUES[I]);
  end;
end;

// Two servers which use different headers disagree where the request ends
// (request smuggling). The second request must not be handled.
procedure TMalformedRequestTests.TestContentLengthAndTransferEncoding;
begin
  Send(POST_ECHO + CHUNKED + 'Content-Length: 3'#13#10#13#10
    + '0'#13#10#13#10 + GET_NEXT, 'chunked first');
  CheckStatus('400', 'chunked first');
  CheckNotHandled('chunked first');

  Send(POST_ECHO + 'Content-Length: 3'#13#10 + CHUNKED + #13#10
    + '0'#13#10#13#10 + GET_NEXT, 'chunked last');
  CheckStatus('400', 'chunked last');
  CheckNotHandled('chunked last');
end;

// Indy does not find these headers, so the body would be read as the next
// request.
procedure TMalformedRequestTests.TestInvalidHeaderNames;
const
  HEADERS: array[0..3] of string = ('Content-Length : 3',
    'Content-Length'#9': 3', 'Transfer-Encoding : chunked',
    'X-Test: a'#13#10' Content-Length: 3');
var
  I: Integer;
begin
  for I := Low(HEADERS) to High(HEADERS) do
  begin
    Send('GET /echo HTTP/1.1'#13#10 + HOST + HEADERS[I] + #13#10#13#10
      + GET_NEXT, HEADERS[I]);
    CheckStatus('400', HEADERS[I]);
    CheckNotHandled(HEADERS[I]);
  end;
end;

procedure TMalformedRequestTests.BlockHeaders(AContext: TIdContext;
  const AUri: string; AHeaders: TIdHeaderList; var VContinueProcessing: Boolean);
begin
  VContinueProcessing := AHeaders.Values['Content-Length'] <> '5';
end;

procedure TMalformedRequestTests.SetBlockedResponse(AContext: TIdContext;
  AHeaders: TIdHeaderList; var VResponseNo: Integer;
  var VResponseText, VContentText: string);
begin
  VResponseNo := 413;
end;

// The check of the body length does not replace these events.
procedure TMalformedRequestTests.TestHeaderEventsOfApplication;
begin
  FConnector.HTTPServer.OnHeadersAvailable := BlockHeaders;
  FConnector.HTTPServer.OnHeadersBlocked := SetBlockedResponse;

  Send(POST_ECHO + CLOSE + 'Content-Length: 5'#13#10#13#10'abcde', 'blocked');
  CheckStatus('413', 'blocked');
  Send(POST_ECHO + CLOSE + 'Content-Length: 3'#13#10#13#10'abc', 'allowed');
  CheckStatus('200', 'allowed');
  Send(POST_ECHO + CLOSE + 'Content-Length: abc'#13#10#13#10'abc', 'invalid');
  CheckStatus('400', 'invalid');
end;

procedure TMalformedRequestTests.TestControlCharactersInTarget;
const
  TARGETS: array[0..6] of string = ('/echo/a'#0'b', '/echo/a%00b',
    '/echo/a'#13'b', '/echo/a%0Db', '/echo/a%0ab',
    '/echo/a%0d%0aX-Injected:%20yes', '/test/static.html%00.txt');
var
  I: Integer;
begin
  for I := Low(TARGETS) to High(TARGETS) do
  begin
    Send(Get(TARGETS[I]), 'target ' + IntToStr(I));
    CheckStatus('400', 'target ' + IntToStr(I));
    CheckNotHandled('target ' + IntToStr(I));
    CheckEquals(0, Pos('X-Injected', FResponse), FResponse);
  end;

  // a line feed ends the request line
  Send(Get('/echo/a'#10'b'), 'LF');
  CheckRejected('LF');
end;

procedure TMalformedRequestTests.TestInvalidPercentEncoding;
const
  TARGETS: array[0..3] of string = ('/echo/%zz', '/echo/%', '/echo/%4',
    '/echo/%u0041');
var
  I: Integer;
begin
  for I := Low(TARGETS) to High(TARGETS) do
  begin
    Send(Get(TARGETS[I]), TARGETS[I]);
    CheckTrue((FStatus = '200') or (FStatus = '400'),
      TARGETS[I] + ': status ' + FStatus);
  end;
end;

procedure TMalformedRequestTests.TestEncodedPathTraversal;
const
  // files outside webapps\test, which exist
  TARGETS: array[0..7] of string = (
    '/test/%2e%2e%2fROOT%2fstatic.html',
    '/test/%2e%2e/ROOT/static.html',
    '/test/%2e%2e%2f%2e%2e%2fUnittests.lpr',
    '/test/private%2f%2e%2e%2f%2e%2e%2f%2e%2e%2fUnittests.lpr',
    '/%2e%2e%2f%2e%2e%2fUnittests.lpr',
    '/test/..%5cROOT%5cstatic.html',
    '/test/%2e%2e%5c%2e%2e%5cUnittests.lpr',
    '/test/%252e%252e%252fROOT/static.html');
var
  I: Integer;
begin
  for I := Low(TARGETS) to High(TARGETS) do
  begin
    Send(Get(TARGETS[I]), TARGETS[I]);
    CheckRejected(TARGETS[I]);
  end;

  // routing uses the decoded and normalized path
  Send(Get('/test/%2e%2e%2fecho'));
  CheckStatus('200');
  CheckEquals(1, EchoCalls);
end;

procedure TMalformedRequestTests.TestLongTarget;
begin
  Send(Get('/echo/' + StringOfChar('a', 8000)), '8000');
  CheckStatus('200', '8000');
  Send(Get('/echo/' + StringOfChar('a', 100000)), '100000');
  CheckNotHandled('100000');
end;

procedure TMalformedRequestTests.TestManyHeaders;

  function Headers(Count: Integer): string;
  var
    I: Integer;
  begin
    Result := '';
    for I := 1 to Count do
      Result := Result + 'X-Test-' + IntToStr(I) + ': a'#13#10;
  end;

begin
  Send('GET /echo HTTP/1.1'#13#10 + HOST + CLOSE + Headers(500) + #13#10, '500');
  CheckStatus('200', '500');
  Send('GET /echo HTTP/1.1'#13#10 + HOST + CLOSE + Headers(5000) + #13#10, '5000');
  CheckNotHandled('5000');
end;

procedure TMalformedRequestTests.TestLongHeader;
begin
  Send('GET /echo HTTP/1.1'#13#10 + HOST + CLOSE + 'X-Test: '
    + StringOfChar('a', 8000) + #13#10#13#10, '8000');
  CheckStatus('200', '8000');
  Send('GET /echo HTTP/1.1'#13#10 + HOST + CLOSE + 'X-Test: '
    + StringOfChar('a', 100000) + #13#10#13#10, '100000');
  CheckNotHandled('100000');
end;

procedure TMalformedRequestTests.TestMalformedRequestLine;
begin
  Send('garbage'#13#10#13#10, 'garbage');
  CheckNotHandled('garbage');
  Send(#13#10#13#10, 'empty line');
  CheckNotHandled('empty line');
  Send('GET /echo'#13#10 + HOST + #13#10, 'no version');
  CheckNotHandled('no version');
  Send(#1#2#3' '#127#0#13#10#13#10, 'control characters');
  CheckNotHandled('control characters');
end;

// Indy sends the status, but still processes the request.
procedure TMalformedRequestTests.TestMissingHost;
begin
  Send('GET /echo HTTP/1.1'#13#10#13#10 + GET_NEXT, 'GET');
  CheckStatus('400', 'GET');
  CheckNotHandled('GET');
  CheckTrue(Pos('400 Bad Request</B>', FResponse) > 0, FResponse);

  Send('POST /echo HTTP/1.1'#13#10'Content-Length: 3'#13#10#13#10'abc', 'POST');
  CheckStatus('400', 'POST');
  CheckNotHandled('POST');

  Send('PUT /echo HTTP/1.1'#13#10'Host:'#13#10'Content-Length: 3'#13#10#13#10
    + 'abc', 'empty');
  CheckStatus('400', 'empty');
  CheckNotHandled('empty');

  // not required for HTTP/1.0
  Send('GET /echo HTTP/1.0'#13#10#13#10, 'HTTP/1.0');
  CheckStatus('200', 'HTTP/1.0');
end;

procedure TMalformedRequestTests.TestDisconnectInHeaders;
const
  REQUESTS: array[0..4] of string = (
    '',
    'GET /ec',
    'GET /echo HTTP/1.1'#13#10,
    'GET /echo HTTP/1.1'#13#10'Host: 127.0.0.1:8080'#13#10'X-Te',
    'GET /echo HTTP/1.1'#13#10'Host: 127.0.0.1:8080'#13#10);
var
  I: Integer;
begin
  for I := Low(REQUESTS) to High(REQUESTS) do
  begin
    SendAndDisconnect(REQUESTS[I], 'request ' + IntToStr(I));
    CheckNotHandled('request ' + IntToStr(I));
  end;
end;

end.
