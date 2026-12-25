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
unit ServerLimitTests;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  djServer, djHTTPConnector,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdContext, IdHeaderList, IdTCPClient,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  Classes,
  {$IFDEF FPC}fpcunit, testregistry{$ELSE}TestFramework{$ENDIF};

type
  {*
   * Tests for the opt-in limits of TdjHTTPServer: MaxConnections, ReadTimeout
   * and MaxRequestBodySize. The limits are off unless a test sets them.
   *}
  TServerLimitTests = class(TTestCase)
  private
    FServer: TdjServer;
    FConnector: TdjHTTPConnector;
    FEvents: string;
    function Connect: TIdTCPClient;
    // reads until the server closes the connection, 'timeout' if it does not
    function ReadAll(Client: TIdTCPClient): string;
    // sends the data on a new connection, returns the response
    function Send(const Data: string): string;
    procedure CheckStatus(const Expected, Response: string);
    procedure CheckNoConnectionsLeft;
    procedure HandleConnect(AContext: TIdContext);
    procedure SetLongTimeout(AContext: TIdContext);
    procedure HandleHeaders(AContext: TIdContext; const AUri: string;
      AHeaders: TIdHeaderList; var VContinueProcessing: Boolean);
    procedure HandleBlocked(AContext: TIdContext; AHeaders: TIdHeaderList;
      var VResponseNo: Integer; var VResponseText, VContentText: string);
    procedure HandlePostStream(AContext: TIdContext; AHeaders: TIdHeaderList;
      var VPostStream: TStream);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestNoLimitsByDefault;

    procedure TestMaxConnections;

    procedure TestReadTimeoutNoData;
    procedure TestReadTimeoutInHeaders;
    procedure TestReadTimeoutInBody;
    procedure TestReadTimeoutKeepAlive;
    procedure TestReadTimeoutAndOnConnect;

    procedure TestBodySizeContentLength;
    procedure TestBodySizeChunked;
    procedure TestBodySizeChunkedHugeChunk;
    procedure TestBodySizeAndHeaderEvents;
    procedure TestBodySizeAndOwnPostStream;
  end;

implementation

uses
  djWebAppContext, djWebComponent, djHTTPServer, djTypes,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdException, IdStack, IdGlobal,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  SysUtils;

const
  HOST = 'Host: 127.0.0.1:8080'#13#10;
  CLOSE = 'Connection: close'#13#10;
  POST_BODY = 'POST /body HTTP/1.1'#13#10 + HOST + CLOSE;
  POST_CHUNKED = POST_BODY + 'Transfer-Encoding: chunked'#13#10#13#10;

type
  // answers with the size of the request body
  TBodyComponent = class(TdjWebComponent)
  public
    procedure OnGet({%H-}Request: TdjRequest; Response: TdjResponse); override;
    procedure OnPost(Request: TdjRequest; Response: TdjResponse); override;
  end;

type
  // OnCreatePostStream is protected
  TServerAccess = class(TdjHTTPServer);

procedure TBodyComponent.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText := 'get';
end;

procedure TBodyComponent.OnPost(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText := 'size=' + IntToStr(Request.PostStream.Size);
end;

{ TServerLimitTests }

procedure TServerLimitTests.SetUp;
var
  Context: TdjWebAppContext;
begin
  inherited;

  FEvents := '';
  FServer := TdjServer.Create;
  FConnector := TdjHTTPConnector.Create(FServer.Handler);
  FConnector.Host := '127.0.0.1';
  FConnector.Port := 8080;
  FServer.AddConnector(FConnector);

  Context := TdjWebAppContext.Create('');
  Context.Add(TBodyComponent, '/body');
  FServer.Add(Context);

  FServer.Start;
end;

procedure TServerLimitTests.TearDown;
begin
  FServer.Free;
  inherited;
end;

function TServerLimitTests.Connect: TIdTCPClient;
begin
  Result := TIdTCPClient.Create(nil);
  Result.Host := '127.0.0.1';
  Result.Port := 8080;
  Result.ReadTimeout := 10000;
  Result.Connect;
end;

function TServerLimitTests.ReadAll(Client: TIdTCPClient): string;
begin
  Result := '';
  try
    repeat
      Result := Result + Client.IOHandler.ReadLn + #10;
    until Client.IOHandler.ReadLnTimedout;
    Result := 'timeout';
    Exit;
  except
    // the server has closed the connection
    on E: EIdConnClosedGracefully do ;
    on E: EIdSocketError do ;
  end;
  // the last line has no line break
  if Assigned(Client.IOHandler) then
    Result := Result + Client.IOHandler.InputBufferAsString;
end;

function TServerLimitTests.Send(const Data: string): string;
var
  Client: TIdTCPClient;
begin
  Client := Connect;
  try
    Client.IOHandler.Write(Data);
    Result := ReadAll(Client);
  finally
    Client.Free;
  end;
end;

procedure TServerLimitTests.CheckStatus(const Expected, Response: string);
begin
  CheckEquals('HTTP/1.1 ' + Expected, Copy(Response, 1, 9 + Length(Expected)),
    Response);
end;

procedure TServerLimitTests.CheckNoConnectionsLeft;
var
  I: Integer;
begin
  // the server removes a connection shortly after it is closed
  I := 0;
  while (FConnector.HTTPServer.Contexts.Count > 0) and (I < 500) do
  begin
    Sleep(10);
    Inc(I);
  end;
  CheckEquals(0, FConnector.HTTPServer.Contexts.Count, 'connections left');
end;

procedure TServerLimitTests.HandleConnect(AContext: TIdContext);
begin
  FEvents := FEvents + 'connect '
    + IntToStr(AContext.Connection.IOHandler.ReadTimeout) + ' ';
end;

procedure TServerLimitTests.SetLongTimeout(AContext: TIdContext);
begin
  AContext.Connection.IOHandler.ReadTimeout := 9000;
end;

procedure TServerLimitTests.HandleHeaders(AContext: TIdContext;
  const AUri: string; AHeaders: TIdHeaderList;
  var VContinueProcessing: Boolean);
begin
  FEvents := FEvents + 'headers ';
  VContinueProcessing := AHeaders.Values['X-Block'] = '';
end;

procedure TServerLimitTests.HandleBlocked(AContext: TIdContext;
  AHeaders: TIdHeaderList; var VResponseNo: Integer;
  var VResponseText, VContentText: string);
begin
  FEvents := FEvents + 'blocked ';
  VResponseNo := 403;
  VContentText := 'blocked';
end;

procedure TServerLimitTests.HandlePostStream(AContext: TIdContext;
  AHeaders: TIdHeaderList; var VPostStream: TStream);
begin
  FEvents := FEvents + 'stream ';
  VPostStream := TMemoryStream.Create;
end;

procedure TServerLimitTests.TestNoLimitsByDefault;
var
  Client: TIdTCPClient;
  Response: string;
begin
  CheckEquals(0, FConnector.HTTPServer.MaxConnections, 'MaxConnections');
  CheckEquals(0, FConnector.HTTPServer.ReadTimeout, 'ReadTimeout');
  CheckTrue(FConnector.HTTPServer.MaxRequestBodySize = 0, 'MaxRequestBodySize');

  Response := Send(POST_BODY + 'Content-Length: 200000'#13#10#13#10
    + StringOfChar('x', 200000));
  CheckStatus('200', Response);
  CheckTrue(Pos('size=200000', Response) > 0, Response);

  Response := Send(POST_CHUNKED + '30D40'#13#10 + StringOfChar('x', 200000)
    + #13#10'0'#13#10#13#10);
  CheckStatus('200', Response);
  CheckTrue(Pos('size=200000', Response) > 0, Response);

  // a slow client
  Client := Connect;
  try
    Client.IOHandler.Write('GET /body HTTP/1.1'#13#10);
    Sleep(1000);
    Client.IOHandler.Write(HOST + CLOSE + #13#10);
    CheckStatus('200', ReadAll(Client));
  finally
    Client.Free;
  end;
end;

procedure TServerLimitTests.TestMaxConnections;
var
  First, Second: TIdTCPClient;
begin
  FConnector.HTTPServer.MaxConnections := 1;

  First := Connect;
  try
    // a response shows that the server has registered the connection
    First.IOHandler.Write('GET /body HTTP/1.1'#13#10 + HOST + #13#10);
    CheckEquals('HTTP/1.1 200 OK', First.IOHandler.ReadLn);

    Second := Connect;
    try
      CheckEquals('', ReadAll(Second), 'second connection');
    finally
      Second.Free;
    end;
  finally
    First.Free;
  end;

  CheckNoConnectionsLeft;
  CheckStatus('200', Send('GET /body HTTP/1.1'#13#10 + HOST + CLOSE + #13#10));
end;

procedure TServerLimitTests.TestReadTimeoutNoData;
begin
  FConnector.HTTPServer.ReadTimeout := 300;
  CheckEquals('', Send(''));
  CheckNoConnectionsLeft;
end;

procedure TServerLimitTests.TestReadTimeoutInHeaders;
begin
  FConnector.HTTPServer.ReadTimeout := 300;
  CheckEquals('', Send('GET /body HTTP/1.1'#13#10'Host: 127'), 'in a line');
  // a complete Host header: must not be processed as a complete request
  CheckEquals('', Send('GET /body HTTP/1.1'#13#10 + HOST), 'after a line');
  CheckEquals('', Send('GET /body HTTP/1.1'#13#10 + HOST + 'Conn'),
    'in the next line');
  CheckNoConnectionsLeft;
end;

procedure TServerLimitTests.TestReadTimeoutInBody;
begin
  FConnector.HTTPServer.ReadTimeout := 300;
  CheckEquals('', Send(POST_BODY + 'Content-Length: 10'#13#10#13#10'abc'),
    'Content-Length');
  CheckEquals('', Send(POST_CHUNKED + '5'#13#10'abc'), 'chunked');
  CheckNoConnectionsLeft;
end;

procedure TServerLimitTests.TestReadTimeoutKeepAlive;
begin
  // no Connection: close, so the server waits for the next request
  FConnector.HTTPServer.ReadTimeout := 300;
  CheckStatus('200', Send('GET /body HTTP/1.1'#13#10 + HOST + #13#10));
  CheckNoConnectionsLeft;
end;

procedure TServerLimitTests.TestReadTimeoutAndOnConnect;
var
  Client: TIdTCPClient;
begin
  FConnector.HTTPServer.ReadTimeout := 300;
  FConnector.HTTPServer.OnConnect := HandleConnect;
  CheckStatus('200', Send('GET /body HTTP/1.1'#13#10 + HOST + CLOSE + #13#10));
  CheckEquals('connect 300 ', FEvents);

  // the event handler can set another value
  FConnector.HTTPServer.OnConnect := SetLongTimeout;
  Client := Connect;
  try
    Sleep(1000);
    Client.IOHandler.Write('GET /body HTTP/1.1'#13#10 + HOST + CLOSE + #13#10);
    CheckStatus('200', ReadAll(Client));
  finally
    Client.Free;
  end;
end;

procedure TServerLimitTests.TestBodySizeContentLength;
var
  Response: string;
begin
  FConnector.HTTPServer.MaxRequestBodySize := 10;

  Response := Send(POST_BODY + 'Content-Length: 10'#13#10#13#10'0123456789');
  CheckStatus('200', Response);
  CheckTrue(Pos('size=10', Response) > 0, Response);

  // the body is not sent, so the response does not depend on it
  Response := Send(POST_BODY + 'Content-Length: 11'#13#10#13#10);
  CheckStatus('413 Content Too Large', Response);
  CheckTrue(Pos('<h1>413 Content Too Large</h1>', Response) > 0, Response);

  CheckStatus('413', Send(POST_BODY + 'Content-Length: 9999999999'#13#10#13#10));
  CheckStatus('413', Send(POST_BODY
    + 'Content-Length: 11'#13#10'Expect: 100-continue'#13#10#13#10));
  CheckNoConnectionsLeft;
end;

procedure TServerLimitTests.TestBodySizeChunked;
var
  Response: string;
begin
  FConnector.HTTPServer.MaxRequestBodySize := 10;

  Response := Send(POST_CHUNKED
    + '6'#13#10'012345'#13#10'4'#13#10'6789'#13#10'0'#13#10#13#10);
  CheckStatus('200', Response);
  CheckTrue(Pos('size=10', Response) > 0, Response);

  // the second chunk exceeds the limit
  Response := Send(POST_CHUNKED + '6'#13#10'012345'#13#10'5'#13#10);
  CheckStatus('413 Content Too Large', Response);
  CheckTrue(Pos('<h1>413 Content Too Large</h1>', Response) > 0, Response);
  CheckNoConnectionsLeft;
end;

procedure TServerLimitTests.TestBodySizeChunkedHugeChunk;
begin
  FConnector.HTTPServer.MaxRequestBodySize := 10;
  CheckStatus('413', Send(POST_CHUNKED + '7FFFFFFF'#13#10));
  CheckStatus('413', Send(POST_CHUNKED + 'FFFFFFFFFF'#13#10));
  CheckNoConnectionsLeft;
end;

procedure TServerLimitTests.TestBodySizeAndHeaderEvents;
begin
  FConnector.HTTPServer.MaxRequestBodySize := 10;
  FConnector.HTTPServer.OnHeadersAvailable := HandleHeaders;
  FConnector.HTTPServer.OnHeadersBlocked := HandleBlocked;

  CheckStatus('200', Send(POST_BODY + 'Content-Length: 3'#13#10#13#10'abc'));
  CheckEquals('headers ', FEvents, 'accepted');

  FEvents := '';
  CheckStatus('403', Send(POST_BODY
    + 'X-Block: 1'#13#10'Content-Length: 0'#13#10#13#10));
  CheckEquals('headers blocked ', FEvents, 'blocked by the application');

  FEvents := '';
  CheckStatus('413', Send(POST_BODY + 'Content-Length: 11'#13#10#13#10));
  CheckEquals('', FEvents, 'blocked by the limit');
end;

procedure TServerLimitTests.TestBodySizeAndOwnPostStream;
var
  Response: string;
begin
  FConnector.HTTPServer.MaxRequestBodySize := 10;
  TServerAccess(FConnector.HTTPServer).OnCreatePostStream := HandlePostStream;

  // as documented, the size of a chunked body is up to the application
  Response := Send(POST_CHUNKED
    + 'C'#13#10'0123456789ab'#13#10'0'#13#10#13#10);
  CheckStatus('200', Response);
  CheckTrue(Pos('size=12', Response) > 0, Response);
  CheckEquals('stream ', FEvents);

  CheckStatus('413', Send(POST_BODY + 'Content-Length: 11'#13#10#13#10));
end;

end.
