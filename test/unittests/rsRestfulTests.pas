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

unit rsRestfulTests;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  {$IFDEF FPC}fpcunit,testregistry{$ELSE}TestFramework{$ENDIF},
  djTypes,
  Classes;

type
  {*
   * Tests of the RESTful units (rs*.pas in source/optional) that need no
   * server: Accept parsing, path templates and route resolution.
   *}
  TrsRestfulUnitTests = class(TTestCase)
  private
    procedure DummyHandler(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
  published
    // media types
    procedure TestMediaTypeOf;
    procedure TestParseAccept;
    procedure TestParseAcceptIgnoresMalformedElements;
    procedure TestAcceptQualityMissingHeaderAcceptsAll;
    procedure TestAcceptQualityAnyMediaType;
    procedure TestAcceptQualityMostSpecificRangeWins;
    procedure TestAcceptQualityZeroIsNotAcceptable;
    procedure TestMediaTypeMatches;

    // routes
    procedure TestRoutePathParams;
    procedure TestRouteIgnoresSlashes;
    procedure TestRouteLiteralSegmentsAreCaseSensitive;
    procedure TestRouteInvalidTemplatesRaise;
    procedure TestDuplicateRouteRaises;
    procedure TestSameTemplateWithOtherProducesIsNoDuplicate;

    // resolution
    procedure TestResolveStatuses;
    procedure TestResolveLiteralBeforeTemplate;
    procedure TestResolveAcceptQuality;
  end;

  {*
   * Tests of TdjRestfulComponent with a real server on 127.0.0.1:8080,
   * sending raw requests so that the method, the Accept header (or its
   * absence) and the request target are exactly as given.
   *
   * Each regression test names the bug of the archived daraja-restful
   * project it covers.
   *}
  TrsRestfulServerTests = class(TTestCase)
  published
    // Bug: Produces() routes answered 404 to Accept */*, to a missing
    // Accept header, and ignored q= weights (substring matching).
    procedure TestAcceptAnyMediaType;
    procedure TestNoAcceptHeader;
    procedure TestAcceptWildcardSubtype;
    procedure TestAcceptQualityWeights;
    procedure TestNotAcceptable;

    // Bug: query parameters replaced path parameters of the same name.
    procedure TestQueryDoesNotOverridePathParam;

    // Bug: exception class and message went to the client.
    procedure TestExceptionDetailsNotLeaked;
    procedure TestExceptionReachesErrorHandler;

    // Bug: unknown methods crashed with 500.
    procedure TestUnknownMethodIs501;
    procedure TestTraceIs405;

    // Bug: 404 or 405 depending on Accept, and no Allow header.
    procedure TestMethodNotAllowedDoesNotDependOnAccept;
    procedure TestUnknownPathIs404ForEveryMethod;

    // Bug: context stripped by character count; trailing slash gave 404.
    procedure TestTrailingSlash;
    procedure TestDotSegments;
    procedure TestNonRootContext;
    procedure TestPathOutsideContextIsNotRouted;

    // Bug: error pages were always HTML.
    procedure TestJsonErrorBody;
    procedure TestHtmlErrorBodyForBrowsers;

    // behaviour carried over from daraja-restful, and new behaviour
    procedure TestGET;
    procedure TestPATCH;
    procedure TestDELETE;
    procedure TestOPTIONSHandler;
    procedure TestOPTIONSDefault;
    procedure TestHEADFallsBackToGET;
    procedure TestUnsupportedMediaType;
    procedure TestLiteralRouteBeforeTemplate;
  end;

implementation

uses
  rsRestfulComponent, rsRoute, rsConfiguration, rsMediaTypes,
  djInterfaces, djServer, djWebAppContext, djAbstractHandler,
  djServerContext,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdTCPClient, IdGlobal,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  SysUtils;

const
  SECRET = 'password=secret123 at C:\data\app.db';

  ALLOW_ORDERS = 'GET, HEAD, POST, OPTIONS';

  BROWSER_ACCEPT =
    'text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8';

type
  {*
   * The test API: mapped to /api/* in its context.
   *}
  TOrdersResource = class(TdjRestfulComponent)
  private
    procedure ListOrders(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure CreateOrder(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure NewOrderForm(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure GetOrderJson(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure GetOrderHtml(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure DeleteOrder(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure Fail(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure PatchFile(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure CustomOptions(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
  public
    procedure Init(const Config: IWebComponentConfig); override;
  end;

  TTestErrorHandler = class(TdjAbstractHandler)
  protected
    procedure Handle(const Target: string; Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse); override;
  end;

  TRawResponse = record
    Status: Integer;
    Headers: TStrings;
    Body: string;
  end;

{ TOrdersResource }

procedure TOrdersResource.Init(const Config: IWebComponentConfig);
begin
  inherited;

  &Path('/api/orders');
  Produces('application/json');
  GET(ListOrders);

  Consumes('application/json');
  Produces('application/json');
  POST(CreateOrder);

  &Path('new');
  Produces('text/plain');
  GET(NewOrderForm);

  &Path('{orderId}');
  Produces('application/json');
  GET(GetOrderJson);

  &Path('{orderId}');
  Produces('text/html');
  GET(GetOrderHtml);

  &Path('{orderId}');
  DELETE(DeleteOrder);

  &Path('/api/fail');
  GET(Fail);

  &Path('/api/files/{name}');
  PATCH(PatchFile);

  &Path('/api/testoptions');
  OPTIONS(CustomOptions);
end;

procedure TOrdersResource.ListOrders(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  Response.ContentText := '[]';
end;

procedure TOrdersResource.CreateOrder(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  Response.ResponseNo := 201;
  Response.ContentText := '{"id":1}';
end;

procedure TOrdersResource.NewOrderForm(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  Response.ContentText := 'form';
end;

procedure TOrdersResource.GetOrderJson(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  Response.ContentText := Format('{"path":"%s","query":"%s"}',
    [PathParams.Values['orderId'], Request.Params.Values['orderId']]);
end;

procedure TOrdersResource.GetOrderHtml(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  Response.ContentText := '<p>' + PathParams.Values['orderId'] + '</p>';
end;

procedure TOrdersResource.DeleteOrder(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  Response.ResponseNo := 204;
end;

procedure TOrdersResource.Fail(Request: TdjRequest; Response: TdjResponse;
  PathParams: TStrings);
begin
  raise Exception.Create('Cannot connect: ' + SECRET);
end;

procedure TOrdersResource.PatchFile(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  // see http://tools.ietf.org/html/rfc5789#section-2.1
  Response.ResponseNo := 204;
  Response.Location := Request.Document;
  Response.ETag := 'e0023aa4f';
end;

procedure TOrdersResource.CustomOptions(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  Response.CustomHeaders.Values['Allow'] := 'OPTIONS';
  Response.ContentLength := 0;
end;

{ TTestErrorHandler }

procedure TTestErrorHandler.Handle(const Target: string;
  Context: TdjServerContext; Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentType := 'application/json';
  Response.ContentText := '{"status":500,"error":"Internal Server Error"}';
end;

{ helpers }

// Sends one request with the request line and headers exactly as given.
function SendRaw(const Method, Target: string;
  const Headers: array of string; const Body: string = ''): TRawResponse;
var
  Client: TIdTCPClient;
  Request, StatusLine, Line: string;
  I: Integer;
begin
  Request := Method + ' ' + Target + ' HTTP/1.1' + EOL
    + 'Host: 127.0.0.1:8080' + EOL
    + 'Connection: close' + EOL;
  for I := Low(Headers) to High(Headers) do
    Request := Request + Headers[I] + EOL;
  if Body <> '' then
    Request := Request + 'Content-Length: ' + IntToStr(Length(Body)) + EOL;
  Request := Request + EOL + Body;

  Result.Headers := TStringList.Create;
  Result.Headers.NameValueSeparator := ':';

  Client := TIdTCPClient.Create(nil);
  try
    Client.Host := '127.0.0.1';
    Client.Port := 8080;
    Client.Connect;
    try
      Client.IOHandler.Write(Request);

      // 'HTTP/1.1 200 OK'
      StatusLine := Client.IOHandler.ReadLn;
      Result.Status := StrToIntDef(
        Copy(StatusLine, Pos(' ', StatusLine) + 1, 3), -1);

      repeat
        Line := Client.IOHandler.ReadLn;
        if Line <> '' then
          Result.Headers.Add(Line);
      until Line = '';

      // the server closes the connection after the response
      Result.Body := Client.IOHandler.AllData;
    finally
      Client.Disconnect;
    end;
  finally
    Client.Free;
  end;
end;

function HeaderValue(const Response: TRawResponse; const Name: string): string;
begin
  Result := Trim(Response.Headers.Values[Name]);
end;

function StartServer(const ContextPath: string;
  WithErrorHandler: Boolean = False): TdjServer;
var
  Context: TdjWebAppContext;
begin
  Result := TdjServer.Create(8080);
  try
    Context := TdjWebAppContext.Create(ContextPath);
    Context.Add(TOrdersResource, '/api/*');
    if WithErrorHandler then
      Context.ErrorHandler := TTestErrorHandler.Create;
    Result.Add(Context);
    Result.Start;
  except
    Result.Free;
    raise;
  end;
end;

{ TrsRestfulUnitTests }

procedure TrsRestfulUnitTests.DummyHandler(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  // not called
end;

procedure TrsRestfulUnitTests.TestMediaTypeOf;
begin
  CheckEquals('application/json', MediaTypeOf('Application/JSON; charset=utf-8'));
  CheckEquals('text/plain', MediaTypeOf(' text/plain '));
  CheckEquals('', MediaTypeOf(''));
end;

procedure TrsRestfulUnitTests.TestParseAccept;
var
  Ranges: TrsMediaRanges;
begin
  Ranges := ParseAccept('text/html, application/json;q=0.5, */*;q=0.1');

  CheckEquals(3, Length(Ranges));
  CheckEquals('text', Ranges[0].MainType);
  CheckEquals('html', Ranges[0].SubType);
  CheckEquals(1000, Ranges[0].Quality);
  CheckEquals('json', Ranges[1].SubType);
  CheckEquals(500, Ranges[1].Quality);
  CheckEquals('*', Ranges[2].MainType);
  CheckEquals(100, Ranges[2].Quality);

  // a bare '*', parameters before q, and q=1.000
  Ranges := ParseAccept('*, text/html;level=1;q=1.000');
  CheckEquals(2, Length(Ranges));
  CheckEquals('*', Ranges[0].SubType);
  CheckEquals(1000, Ranges[1].Quality);
end;

procedure TrsRestfulUnitTests.TestParseAcceptIgnoresMalformedElements;
begin
  // no slash, a malformed q, q above 1, '*/json'
  CheckEquals(0, Length(ParseAccept('html, text/html;q=x, text/plain;q=1.5, */json')));
  CheckEquals(0, Length(ParseAccept('')));
  CheckEquals(1, Length(ParseAccept(' , application/json , ')));
end;

procedure TrsRestfulUnitTests.TestAcceptQualityMissingHeaderAcceptsAll;
begin
  CheckEquals(1000, AcceptQuality('', 'application/json'));
  CheckEquals(1000, AcceptQuality('', 'text/html'));
end;

procedure TrsRestfulUnitTests.TestAcceptQualityAnyMediaType;
begin
  CheckEquals(1000, AcceptQuality('*/*', 'application/json'));
  CheckEquals(1000, AcceptQuality('application/*', 'application/json'));
  CheckEquals(0, AcceptQuality('text/*', 'application/json'));
  CheckEquals(1000, AcceptQuality('APPLICATION/JSON', 'application/json; charset=utf-8'));
end;

procedure TrsRestfulUnitTests.TestAcceptQualityMostSpecificRangeWins;
const
  ACCEPT = 'text/*;q=0.3, text/html;q=0.7, */*;q=0.5';
begin
  // RFC 7231 Section 5.3.2 example
  CheckEquals(700, AcceptQuality(ACCEPT, 'text/html'));
  CheckEquals(300, AcceptQuality(ACCEPT, 'text/plain'));
  CheckEquals(500, AcceptQuality(ACCEPT, 'image/jpeg'));
end;

procedure TrsRestfulUnitTests.TestAcceptQualityZeroIsNotAcceptable;
begin
  CheckEquals(0, AcceptQuality('application/json;q=0, */*', 'application/json'));
  CheckEquals(1000, AcceptQuality('application/json;q=0, */*', 'text/html'));
  // a substring is not a match
  CheckEquals(0, AcceptQuality('application/json-seq', 'application/json'));
end;

procedure TrsRestfulUnitTests.TestMediaTypeMatches;
begin
  CheckTrue(MediaTypeMatches('application/json', 'application/json; charset=utf-8'));
  CheckTrue(MediaTypeMatches('text/*', 'text/plain'));
  CheckTrue(MediaTypeMatches('*/*', 'image/png'));
  CheckFalse(MediaTypeMatches('application/json', ''));
  CheckFalse(MediaTypeMatches('application/json', 'application/jsonx'));
end;

procedure TrsRestfulUnitTests.TestRoutePathParams;
var
  Route: TrsRoute;
  Params: TStrings;
begin
  Params := TStringList.Create;
  Route := TrsRoute.Create('GET', 'api/orders/{orderId}/items/{itemId}',
    '', '', DummyHandler);
  try
    CheckTrue(Route.MatchesPath('/api/orders/42/items/7', Params));
    CheckEquals('42', Params.Values['orderId']);
    CheckEquals('7', Params.Values['itemId']);
    CheckEquals(3, Route.LiteralCount);
    CheckEquals('/api/orders/{}/items/{}', Route.Shape);

    CheckFalse(Route.MatchesPath('/api/orders/42/items'));
    CheckFalse(Route.MatchesPath('/api/orders/42/items/7/x'));
    CheckFalse(Route.MatchesPath('/api/carts/42/items/7'));
  finally
    Route.Free;
    Params.Free;
  end;
end;

procedure TrsRestfulUnitTests.TestRouteIgnoresSlashes;
var
  Route: TrsRoute;
begin
  Route := TrsRoute.Create('GET', '/api//orders/', '', '', DummyHandler);
  try
    CheckTrue(Route.MatchesPath('/api/orders'));
    CheckTrue(Route.MatchesPath('/api/orders/'));
    CheckEquals('/api/orders', Route.Shape);
  finally
    Route.Free;
  end;
end;

procedure TrsRestfulUnitTests.TestRouteLiteralSegmentsAreCaseSensitive;
var
  Route: TrsRoute;
begin
  Route := TrsRoute.Create('GET', 'api/orders', '', '', DummyHandler);
  try
    CheckFalse(Route.MatchesPath('/API/orders'));
  finally
    Route.Free;
  end;
end;

procedure TrsRestfulUnitTests.TestRouteInvalidTemplatesRaise;

  procedure CheckRaises(const Template: string);
  var
    Raised: Boolean;
  begin
    Raised := False;
    try
      TrsRoute.Create('GET', Template, '', '', DummyHandler).Free;
    except
      on E: EDarajaMappingException do
        Raised := True;
    end;
    CheckTrue(Raised, Template);
  end;

begin
  CheckRaises('files/{}');
  CheckRaises('files/{id');
  CheckRaises('files/file-{id}.txt');
  CheckRaises('files/{id}/{id}');
  CheckRaises('files/{a=b}');
end;

procedure TrsRestfulUnitTests.TestDuplicateRouteRaises;
var
  Config: TrsConfiguration;
  Raised: Boolean;
begin
  Config := TrsConfiguration.Create;
  try
    Config.SetPath('/api/orders');
    Config.SetPath('{id}');
    Config.AddRoute('GET', DummyHandler);

    // the same shape with another parameter name is a duplicate
    Config.SetPath('{orderId}');
    Raised := False;
    try
      Config.AddRoute('GET', DummyHandler);
    except
      on E: EDarajaMappingException do
        Raised := True;
    end;
    CheckTrue(Raised);
    CheckEquals(1, Config.RouteCount);
  finally
    Config.Free;
  end;
end;

procedure TrsRestfulUnitTests.TestSameTemplateWithOtherProducesIsNoDuplicate;
var
  Config: TrsConfiguration;
begin
  Config := TrsConfiguration.Create;
  try
    Config.SetPath('/api/orders');
    Config.NextProduces := 'application/json';
    Config.AddRoute('GET', DummyHandler);
    Config.NextProduces := 'text/html';
    Config.AddRoute('GET', DummyHandler);
    Config.AddRoute('POST', DummyHandler);

    CheckEquals(3, Config.RouteCount);
    // produces and consumes apply to one route only
    CheckEquals('', Config.Routes[2].Produces);
    CheckTrue(Config.HasJsonRoute);
  finally
    Config.Free;
  end;
end;

procedure TrsRestfulUnitTests.TestResolveStatuses;
var
  Config: TrsConfiguration;
  Params: TStrings;
  R: TrsResolution;
begin
  Params := TStringList.Create;
  Config := TrsConfiguration.Create;
  try
    Config.SetPath('/api/orders');
    Config.NextConsumes := 'application/json';
    Config.NextProduces := 'application/json';
    Config.AddRoute('POST', DummyHandler);
    Config.NextProduces := 'application/json';
    Config.AddRoute('GET', DummyHandler);

    R := Config.Resolve('GET', '/api/orders', '', '*/*', Params);
    CheckEquals(RS_ROUTE_FOUND, R.Status);
    CheckEquals('GET', R.Route.Method);

    R := Config.Resolve('GET', '/api/other', '', '', Params);
    CheckEquals(404, R.Status);
    CheckEquals('', R.Allow);

    R := Config.Resolve('DELETE', '/api/orders', '', 'text/html', Params);
    CheckEquals(405, R.Status);
    CheckEquals('GET, HEAD, POST, OPTIONS', R.Allow);

    R := Config.Resolve('FOO', '/api/orders', '', '', Params);
    CheckEquals(501, R.Status);

    R := Config.Resolve('POST', '/api/orders', 'text/plain', '', Params);
    CheckEquals(415, R.Status);

    R := Config.Resolve('POST', '/api/orders', '', '', Params);
    CheckEquals(415, R.Status, 'no Content-Type');

    R := Config.Resolve('GET', '/api/orders', '', 'text/html', Params);
    CheckEquals(406, R.Status);

    R := Config.Resolve('OPTIONS', '/api/orders', '', '', Params);
    CheckEquals(200, R.Status);
    CheckEquals('GET, HEAD, POST, OPTIONS', R.Allow);

    R := Config.Resolve('HEAD', '/api/orders', '', '', Params);
    CheckEquals(RS_ROUTE_FOUND, R.Status);
    CheckTrue(R.HeadFallback);
  finally
    Config.Free;
    Params.Free;
  end;
end;

procedure TrsRestfulUnitTests.TestResolveLiteralBeforeTemplate;
var
  Config: TrsConfiguration;
  Params: TStrings;
  R: TrsResolution;
begin
  Params := TStringList.Create;
  Config := TrsConfiguration.Create;
  try
    // the template route is registered first
    Config.SetPath('/orders');
    Config.SetPath('{id}');
    Config.AddRoute('GET', DummyHandler);
    Config.SetPath('new');
    Config.AddRoute('GET', DummyHandler);

    R := Config.Resolve('GET', '/orders/new', '', '', Params);
    CheckEquals('orders/new', R.Route.Path);
    CheckEquals(0, Params.Count);

    R := Config.Resolve('GET', '/orders/5', '', '', Params);
    CheckEquals('orders/{id}', R.Route.Path);
    CheckEquals('5', Params.Values['id']);
  finally
    Config.Free;
    Params.Free;
  end;
end;

procedure TrsRestfulUnitTests.TestResolveAcceptQuality;
var
  Config: TrsConfiguration;
  Params: TStrings;
  R: TrsResolution;
begin
  Params := TStringList.Create;
  Config := TrsConfiguration.Create;
  try
    Config.SetPath('/doc');
    Config.NextProduces := 'text/html';
    Config.AddRoute('GET', DummyHandler);
    Config.NextProduces := 'application/json';
    Config.AddRoute('GET', DummyHandler);

    R := Config.Resolve('GET', '/doc', '', 'text/html;q=0.5, application/json', Params);
    CheckEquals('application/json', R.Route.Produces);

    R := Config.Resolve('GET', '/doc', '', 'application/json;q=0.5, text/*', Params);
    CheckEquals('text/html', R.Route.Produces);

    // equal quality: the route added first
    R := Config.Resolve('GET', '/doc', '', '*/*', Params);
    CheckEquals('text/html', R.Route.Produces);
  finally
    Config.Free;
    Params.Free;
  end;
end;

{ TrsRestfulServerTests }

procedure TrsRestfulServerTests.TestAcceptAnyMediaType;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    // curl's default
    R := SendRaw('GET', '/api/orders', ['Accept: */*']);
    try
      CheckEquals(200, R.Status);
      CheckEquals('[]', R.Body);
      CheckEquals('application/json', MediaTypeOf(HeaderValue(R, 'Content-Type')));
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestNoAcceptHeader;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/orders', []);
    try
      CheckEquals(200, R.Status);
      CheckEquals('[]', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestAcceptWildcardSubtype;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/orders', ['Accept: application/*']);
    try
      CheckEquals(200, R.Status);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestAcceptQualityWeights;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/orders/42',
      ['Accept: text/html;q=0.5, application/json']);
    try
      CheckEquals(200, R.Status);
      CheckEquals('{"path":"42","query":""}', R.Body);
    finally
      R.Headers.Free;
    end;

    R := SendRaw('GET', '/api/orders/42',
      ['Accept: application/json;q=0.4, text/html']);
    try
      CheckEquals(200, R.Status);
      CheckEquals('<p>42</p>', R.Body);
      CheckEquals('text/html', MediaTypeOf(HeaderValue(R, 'Content-Type')));
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestNotAcceptable;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/orders', ['Accept: image/png']);
    try
      CheckEquals(406, R.Status);
    finally
      R.Headers.Free;
    end;

    R := SendRaw('GET', '/api/orders', ['Accept: application/json;q=0, text/html']);
    try
      CheckEquals(406, R.Status);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestQueryDoesNotOverridePathParam;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/orders/42?orderId=999', ['Accept: application/json']);
    try
      CheckEquals(200, R.Status);
      // the handler sees the path value, and the query value only in
      // Request.Params
      CheckEquals('{"path":"42","query":"999"}', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestExceptionDetailsNotLeaked;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/fail', []);
    try
      CheckEquals(500, R.Status);
      CheckEquals(0, Pos('secret123', R.Body), 'exception message leaked');
      CheckEquals(0, Pos('app.db', R.Body), 'exception message leaked');
      CheckEquals(0, Pos('Exception', R.Body), 'exception class leaked');
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestExceptionReachesErrorHandler;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('', True);
  try
    R := SendRaw('GET', '/api/fail', ['Accept: application/json']);
    try
      CheckEquals(500, R.Status);
      CheckEquals('{"status":500,"error":"Internal Server Error"}', R.Body);
      CheckEquals('application/json', MediaTypeOf(HeaderValue(R, 'Content-Type')));
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestUnknownMethodIs501;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('FOO', '/api/orders', []);
    try
      CheckEquals(501, R.Status);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestTraceIs405;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('TRACE', '/api/orders', []);
    try
      CheckEquals(405, R.Status);
      CheckEquals(ALLOW_ORDERS, HeaderValue(R, 'Allow'));
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestMethodNotAllowedDoesNotDependOnAccept;
var
  Server: TdjServer;
  R: TRawResponse;

  procedure CheckPut405(const Headers: array of string);
  begin
    R := SendRaw('PUT', '/api/orders', Headers, '{}');
    try
      CheckEquals(405, R.Status);
      CheckEquals(ALLOW_ORDERS, HeaderValue(R, 'Allow'));
    finally
      R.Headers.Free;
    end;
  end;

begin
  Server := StartServer('');
  try
    CheckPut405([]);
    CheckPut405(['Accept: application/json']);
    CheckPut405(['Accept: text/html']);
    CheckPut405(['Accept: image/png']);
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestUnknownPathIs404ForEveryMethod;
var
  Server: TdjServer;
  R: TRawResponse;

  procedure Check404(const Method: string);
  begin
    R := SendRaw(Method, '/api/nothing', []);
    try
      CheckEquals(404, R.Status, Method);
      CheckEquals('', HeaderValue(R, 'Allow'), Method);
    finally
      R.Headers.Free;
    end;
  end;

begin
  Server := StartServer('');
  try
    Check404('GET');
    Check404('DELETE');
    Check404('POST');
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestTrailingSlash;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/orders/', []);
    try
      CheckEquals(200, R.Status);
      CheckEquals('[]', R.Body);
    finally
      R.Headers.Free;
    end;

    R := SendRaw('GET', '/api/orders/42/', ['Accept: application/json']);
    try
      CheckEquals(200, R.Status);
      CheckEquals('{"path":"42","query":""}', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestDotSegments;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/x/../orders//42;jsessionid=1', ['Accept: application/json']);
    try
      CheckEquals(200, R.Status);
      CheckEquals('{"path":"42","query":""}', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestNonRootContext;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('shop');
  try
    R := SendRaw('GET', '/shop/api/orders/42', ['Accept: application/json']);
    try
      CheckEquals(200, R.Status);
      CheckEquals('{"path":"42","query":""}', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestPathOutsideContextIsNotRouted;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('shop');
  try
    // leaves the context: daraja-restful cut a fixed number of characters
    // off this and routed whatever was left
    R := SendRaw('GET', '/shop/../xxxx/api/orders', []);
    try
      CheckEquals(404, R.Status);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestJsonErrorBody;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/nothing', ['Accept: application/json']);
    try
      CheckEquals(404, R.Status);
      CheckEquals('application/json', MediaTypeOf(HeaderValue(R, 'Content-Type')));
      CheckEquals('{"status":404,"error":"Not Found"}', R.Body);
    finally
      R.Headers.Free;
    end;

    // curl: */* accepts both, and the component produces JSON
    R := SendRaw('DELETE', '/api/orders', ['Accept: */*']);
    try
      CheckEquals(405, R.Status);
      CheckEquals('{"status":405,"error":"Method Not Allowed"}', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestHtmlErrorBodyForBrowsers;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/nothing', ['Accept: ' + BROWSER_ACCEPT]);
    try
      CheckEquals(404, R.Status);
      CheckEquals('text/html', MediaTypeOf(HeaderValue(R, 'Content-Type')));
      CheckTrue(Pos('<h1>404 Not Found</h1>', R.Body) > 0, R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestGET;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/orders', ['Accept: application/json']);
    try
      CheckEquals(200, R.Status);
      CheckEquals('[]', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestPATCH;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('PATCH', '/api/files/file.txt',
      ['Content-Type: text/plain'], '<patch>example patch content</patch>');
    try
      // see http://tools.ietf.org/html/rfc5789#section-2.1
      CheckEquals(204, R.Status);
      CheckEquals('/api/files/file.txt', HeaderValue(R, 'Location'));
      CheckEquals('e0023aa4f', HeaderValue(R, 'ETag'));
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestDELETE;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('DELETE', '/api/orders/7', []);
    try
      CheckEquals(204, R.Status);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestOPTIONSHandler;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('OPTIONS', '/api/testoptions', []);
    try
      CheckEquals(200, R.Status);
      CheckEquals('OPTIONS', HeaderValue(R, 'Allow'));
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestOPTIONSDefault;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('OPTIONS', '/api/orders', []);
    try
      CheckEquals(200, R.Status);
      CheckEquals(ALLOW_ORDERS, HeaderValue(R, 'Allow'));
      CheckEquals('', R.Body);
    finally
      R.Headers.Free;
    end;

    R := SendRaw('OPTIONS', '/api/orders/42', []);
    try
      CheckEquals(200, R.Status);
      CheckEquals('GET, HEAD, DELETE, OPTIONS', HeaderValue(R, 'Allow'));
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestHEADFallsBackToGET;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('HEAD', '/api/orders', []);
    try
      CheckEquals(200, R.Status);
      CheckEquals('2', HeaderValue(R, 'Content-Length'));
      CheckEquals('application/json', MediaTypeOf(HeaderValue(R, 'Content-Type')));
      CheckEquals('', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestUnsupportedMediaType;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('POST', '/api/orders', ['Content-Type: text/plain'], 'x');
    try
      CheckEquals(415, R.Status);
    finally
      R.Headers.Free;
    end;

    R := SendRaw('POST', '/api/orders',
      ['Content-Type: application/json; charset=utf-8'], '{}');
    try
      CheckEquals(201, R.Status);
      CheckEquals('{"id":1}', R.Body);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TrsRestfulServerTests.TestLiteralRouteBeforeTemplate;
var
  Server: TdjServer;
  R: TRawResponse;
begin
  Server := StartServer('');
  try
    R := SendRaw('GET', '/api/orders/new', ['Accept: */*']);
    try
      CheckEquals(200, R.Status);
      CheckEquals('form', R.Body);
    finally
      R.Headers.Free;
    end;

    // DELETE has no literal route, so the template route answers
    R := SendRaw('DELETE', '/api/orders/new', []);
    try
      CheckEquals(204, R.Status);
    finally
      R.Headers.Free;
    end;
  finally
    Server.Free;
  end;
end;

end.
