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

unit djCorsFilterTests;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  {$IFDEF FPC}fpcunit,testregistry{$ELSE}TestFramework{$ENDIF},
  djWebAppContext,
  Classes;

type
  {*
   * Tests of the configuration of TdjCorsFilter, without a server.
   *}
  TdjCorsFilterConfigTests = class(TTestCase)
  private
    function Starts(const Names, Values: array of string): Boolean;
    function StartsWithOrigins(const Origins: string): Boolean;
  published
    procedure TestValidOrigins;
    procedure TestInvalidOrigins;
    procedure TestInvalidCredentialsValue;
    procedure TestWildcardWithCredentials;
    procedure TestInvalidMaxAge;
  end;

  {*
   * Tests of TdjCorsFilter with a real server on 127.0.0.1:8080, sending raw
   * requests.
   *}
  TdjCorsFilterServerTests = class(TTestCase)
  private
    FHeaders: TStringList;
    FStatus: Integer;
    FNames: array of string;
    FValues: array of string;
    procedure Config(const Name, Value: string);
    procedure Send(const Method, Path: string; const Headers: array of string;
      WithErrorHandler: Boolean = False);
    procedure Preflight(const Origin: string);
    function Header(const Name: string): string;
    procedure CheckNoCorsHeaders;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // actual requests
    procedure TestAllowedOrigin;
    procedure TestSecondAllowedOrigin;
    procedure TestOriginNotAllowed;
    procedure TestSimilarOriginsNotAllowed;
    procedure TestNoOriginAllowedByDefault;
    procedure TestNoOriginHeader;
    procedure TestAnyOrigin;
    procedure TestCredentials;
    procedure TestExposedHeaders;
    procedure TestVaryIsMerged;

    // preflight requests
    procedure TestPreflight;
    procedure TestPreflightDefaults;
    procedure TestPreflightOriginNotAllowed;
    procedure TestPreflightBeforeAuthenticationFilter;
    procedure TestLongHeaderListIsNotFolded;
    procedure TestOptionsWithoutPreflightHeaders;

    // error responses
    procedure TestExceptionKeepsCorsHeaders;
    procedure TestExceptionWithErrorHandlerKeepsCorsHeaders;
  end;

implementation

uses
  djCorsFilter, djInterfaces, djServer, djWebComponent, djWebFilter,
  djWebFilterHolder, djServerContext, djAbstractHandler, djTypes,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdTCPClient, IdGlobal,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  SysUtils;

const
  APP = 'https://app.example.com';
  LOCAL = 'http://localhost:3000';

type
  TOkComponent = class(TdjWebComponent)
  public
    procedure OnGet(Request: TdjRequest; Response: TdjResponse); override;
  end;

  TVaryComponent = class(TdjWebComponent)
  public
    procedure OnGet(Request: TdjRequest; Response: TdjResponse); override;
  end;

  TFailingComponent = class(TdjWebComponent)
  public
    procedure OnGet(Request: TdjRequest; Response: TdjResponse); override;
  end;

  // rejects all requests which reach it
  TNoAccessFilter = class(TdjWebFilter)
  public
    procedure DoFilter(Context: TdjServerContext; Request: TdjRequest;
      Response: TdjResponse; const Chain: IWebFilterChain); override;
  end;

  TJsonErrorHandler = class(TdjAbstractHandler)
  protected
    procedure Handle(const Target: string; Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse); override;
  end;

procedure TOkComponent.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText := 'ok';
end;

procedure TVaryComponent.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.CustomHeaders.Values['Vary'] := 'Accept';
  Response.ContentText := 'ok';
end;

procedure TFailingComponent.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.CustomHeaders.Values['X-Leaked'] := 'yes';
  raise Exception.Create('test');
end;

procedure TNoAccessFilter.DoFilter(Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse; const Chain: IWebFilterChain);
begin
  Response.ResponseNo := 401;
end;

procedure TJsonErrorHandler.Handle(const Target: string;
  Context: TdjServerContext; Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentType := 'application/json';
  Response.ContentText := '{}';
end;

{ TdjCorsFilterConfigTests }

function TdjCorsFilterConfigTests.Starts(const Names,
  Values: array of string): Boolean;
var
  Context: TdjWebAppContext;
  Holder: TdjWebFilterHolder;
  I: Integer;
begin
  Context := TdjWebAppContext.Create('ctx');
  try
    Holder := Context.AddWebFilter(TdjCorsFilter, '/*');
    for I := Low(Names) to High(Names) do
      Holder.SetInitParameter(Names[I], Values[I]);
    Result := True;
    try
      Context.Start;
    except
      on E: EDarajaConfigException do
        Result := False;
    end;
    if Result then
      Context.Stop;
  finally
    Context.Free;
  end;
end;

function TdjCorsFilterConfigTests.StartsWithOrigins(const Origins: string): Boolean;
begin
  Result := Starts([CORS_ALLOWED_ORIGINS], [Origins]);
end;

procedure TdjCorsFilterConfigTests.TestValidOrigins;
begin
  CheckTrue(StartsWithOrigins(''), 'none');
  CheckTrue(StartsWithOrigins('*'), 'any');
  CheckTrue(StartsWithOrigins(APP + ', ' + LOCAL), 'list');
  CheckTrue(StartsWithOrigins('http://[::1]:8080'), 'IPv6');
end;

procedure TdjCorsFilterConfigTests.TestInvalidOrigins;
begin
  CheckFalse(StartsWithOrigins('app.example.com'), 'no scheme');
  CheckFalse(StartsWithOrigins(APP + '/'), 'slash');
  CheckFalse(StartsWithOrigins(APP + '/path'), 'path');
  CheckFalse(StartsWithOrigins('https://'), 'no host');
  CheckFalse(StartsWithOrigins('https://*.example.com'), 'pattern');
  CheckFalse(StartsWithOrigins('null'), 'null');
  CheckFalse(StartsWithOrigins('*, ' + APP), '* and origin');
end;

procedure TdjCorsFilterConfigTests.TestInvalidCredentialsValue;
begin
  CheckTrue(Starts([CORS_SUPPORT_CREDENTIALS], ['False']), 'False');
  CheckFalse(Starts([CORS_SUPPORT_CREDENTIALS], ['yes']), 'yes');
end;

procedure TdjCorsFilterConfigTests.TestWildcardWithCredentials;
begin
  CheckFalse(Starts([CORS_ALLOWED_ORIGINS, CORS_SUPPORT_CREDENTIALS],
    ['*', 'true']), 'origins');
  CheckFalse(Starts([CORS_ALLOWED_ORIGINS, CORS_SUPPORT_CREDENTIALS,
    CORS_ALLOWED_HEADERS], [APP, 'true', 'X-Test, *']), 'headers');
  CheckTrue(Starts([CORS_ALLOWED_ORIGINS, CORS_SUPPORT_CREDENTIALS],
    [APP, 'true']), 'origin');
end;

procedure TdjCorsFilterConfigTests.TestInvalidMaxAge;
begin
  CheckTrue(Starts([CORS_PREFLIGHT_MAXAGE], ['0']), '0');
  CheckFalse(Starts([CORS_PREFLIGHT_MAXAGE], ['-1']), '-1');
  CheckFalse(Starts([CORS_PREFLIGHT_MAXAGE], ['1h']), '1h');
end;

{ TdjCorsFilterServerTests }

procedure TdjCorsFilterServerTests.SetUp;
begin
  inherited;
  FHeaders := TStringList.Create;
  FHeaders.NameValueSeparator := ':';
  FNames := nil;
  FValues := nil;
end;

procedure TdjCorsFilterServerTests.TearDown;
begin
  FHeaders.Free;
  inherited;
end;

procedure TdjCorsFilterServerTests.Config(const Name, Value: string);
begin
  SetLength(FNames, Length(FNames) + 1);
  FNames[High(FNames)] := Name;
  SetLength(FValues, Length(FValues) + 1);
  FValues[High(FValues)] := Value;
end;

// Starts a server with the configured filter, and sends one request.
procedure TdjCorsFilterServerTests.Send(const Method, Path: string;
  const Headers: array of string; WithErrorHandler: Boolean);
var
  Server: TdjServer;
  Context: TdjWebAppContext;
  Holder: TdjWebFilterHolder;
  Client: TIdTCPClient;
  Request, Line: string;
  I: Integer;
begin
  FHeaders.Clear;

  Server := TdjServer.Create(8080);
  try
    Context := TdjWebAppContext.Create('');
    Context.Add(TOkComponent, '/ok');
    Context.Add(TOkComponent, '/secure');
    Context.Add(TVaryComponent, '/vary');
    Context.Add(TFailingComponent, '/fail');
    // the filter which was added last runs first
    Context.Add(TNoAccessFilter, '/secure');
    Holder := Context.AddWebFilter(TdjCorsFilter, '/*');
    for I := 0 to High(FNames) do
      Holder.SetInitParameter(FNames[I], FValues[I]);
    if WithErrorHandler then
      Context.ErrorHandler := TJsonErrorHandler.Create;
    Server.Add(Context);
    Server.Start;

    Request := Method + ' ' + Path + ' HTTP/1.1' + EOL
      + 'Host: 127.0.0.1:8080' + EOL + 'Connection: close' + EOL;
    for I := Low(Headers) to High(Headers) do
      Request := Request + Headers[I] + EOL;

    Client := TIdTCPClient.Create(nil);
    try
      Client.Host := '127.0.0.1';
      Client.Port := 8080;
      Client.ReadTimeout := 10000;
      Client.Connect;
      Client.IOHandler.Write(Request + EOL);
      Line := Client.IOHandler.ReadLn;
      FStatus := StrToIntDef(Copy(Line, Pos(' ', Line) + 1, 3), -1);
      repeat
        Line := Client.IOHandler.ReadLn;
        if Line <> '' then
          FHeaders.Add(Line);
      until Line = '';
      Client.Disconnect;
    finally
      Client.Free;
    end;
  finally
    Server.Free;
  end;
end;

procedure TdjCorsFilterServerTests.Preflight(const Origin: string);
begin
  Send('OPTIONS', '/ok', ['Origin: ' + Origin,
    'Access-Control-Request-Method: PUT',
    'Access-Control-Request-Headers: content-type']);
end;

function TdjCorsFilterServerTests.Header(const Name: string): string;
begin
  Result := Trim(FHeaders.Values[Name]);
end;

procedure TdjCorsFilterServerTests.CheckNoCorsHeaders;
begin
  CheckEquals(0, Pos('access-control-', LowerCase(FHeaders.Text)), FHeaders.Text);
end;

procedure TdjCorsFilterServerTests.TestAllowedOrigin;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Send('GET', '/ok', ['Origin: ' + APP]);
  CheckEquals(200, FStatus);
  CheckEquals(APP, Header('Access-Control-Allow-Origin'));
  CheckEquals('Origin', Header('Vary'));
  CheckEquals('', Header('Access-Control-Allow-Credentials'));
  CheckEquals('', Header('Access-Control-Allow-Methods'));
end;

procedure TdjCorsFilterServerTests.TestSecondAllowedOrigin;
begin
  Config(CORS_ALLOWED_ORIGINS, 'https://APP.example.com , ' + LOCAL);
  Send('GET', '/ok', ['Origin: ' + LOCAL]);
  CheckEquals(LOCAL, Header('Access-Control-Allow-Origin'));
  Send('GET', '/ok', ['Origin: ' + APP]);
  CheckEquals(APP, Header('Access-Control-Allow-Origin'));
end;

procedure TdjCorsFilterServerTests.TestOriginNotAllowed;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Send('GET', '/ok', ['Origin: https://evil.example']);
  CheckEquals(200, FStatus);
  CheckNoCorsHeaders;
  CheckEquals('Origin', Header('Vary'));
end;

procedure TdjCorsFilterServerTests.TestSimilarOriginsNotAllowed;
const
  ORIGINS: array[0..5] of string = (
    'https://app.example.com.evil.example', 'https://evil-app.example.com',
    'http://app.example.com', 'https://app.example.com:8443',
    'https://example.com', 'null');
var
  I: Integer;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  for I := Low(ORIGINS) to High(ORIGINS) do
  begin
    Send('GET', '/ok', ['Origin: ' + ORIGINS[I]]);
    CheckNoCorsHeaders;
  end;
end;

procedure TdjCorsFilterServerTests.TestNoOriginAllowedByDefault;
begin
  Send('GET', '/ok', ['Origin: ' + APP]);
  CheckEquals(200, FStatus);
  CheckNoCorsHeaders;
end;

procedure TdjCorsFilterServerTests.TestNoOriginHeader;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Send('GET', '/ok', []);
  CheckEquals(200, FStatus);
  CheckNoCorsHeaders;
  CheckEquals('Origin', Header('Vary'));
end;

procedure TdjCorsFilterServerTests.TestAnyOrigin;
begin
  Config(CORS_ALLOWED_ORIGINS, '*');
  Send('GET', '/ok', ['Origin: ' + APP]);
  CheckEquals('*', Header('Access-Control-Allow-Origin'));
  CheckEquals('', Header('Vary'));
end;

procedure TdjCorsFilterServerTests.TestCredentials;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Config(CORS_SUPPORT_CREDENTIALS, 'true');
  Send('GET', '/ok', ['Origin: ' + APP]);
  CheckEquals(APP, Header('Access-Control-Allow-Origin'));
  CheckEquals('true', Header('Access-Control-Allow-Credentials'));
  Preflight(APP);
  CheckEquals('true', Header('Access-Control-Allow-Credentials'));
  Send('GET', '/ok', ['Origin: ' + LOCAL]);
  CheckNoCorsHeaders;
end;

procedure TdjCorsFilterServerTests.TestExposedHeaders;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Config(CORS_EXPOSED_HEADERS, 'ETag, X-Total');
  Send('GET', '/ok', ['Origin: ' + APP]);
  CheckEquals('ETag, X-Total', Header('Access-Control-Expose-Headers'));
end;

procedure TdjCorsFilterServerTests.TestVaryIsMerged;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Send('GET', '/vary', ['Origin: ' + APP]);
  CheckEquals('Accept, Origin', Header('Vary'));
end;

procedure TdjCorsFilterServerTests.TestPreflight;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Config(CORS_ALLOWED_METHODS, 'GET, PUT');
  Config(CORS_ALLOWED_HEADERS, 'Content-Type');
  Config(CORS_EXPOSED_HEADERS, 'ETag');
  Config(CORS_PREFLIGHT_MAXAGE, '600');
  Preflight(APP);
  CheckEquals(204, FStatus);
  CheckEquals(APP, Header('Access-Control-Allow-Origin'));
  CheckEquals('GET, PUT', Header('Access-Control-Allow-Methods'));
  CheckEquals('Content-Type', Header('Access-Control-Allow-Headers'));
  CheckEquals('600', Header('Access-Control-Max-Age'));
  CheckEquals('', Header('Access-Control-Expose-Headers'));
  CheckEquals('Origin', Header('Vary'));
  CheckEquals('', Header('Allow'), 'answered by the component');
end;

procedure TdjCorsFilterServerTests.TestPreflightDefaults;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Preflight(APP);
  CheckEquals(204, FStatus);
  CheckEquals('GET, HEAD, POST', Header('Access-Control-Allow-Methods'));
  CheckEquals('', Header('Access-Control-Allow-Headers'));
  CheckEquals('', Header('Access-Control-Max-Age'));
end;

procedure TdjCorsFilterServerTests.TestPreflightOriginNotAllowed;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Preflight(LOCAL);
  CheckEquals(403, FStatus);
  CheckNoCorsHeaders;
end;

procedure TdjCorsFilterServerTests.TestPreflightBeforeAuthenticationFilter;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Send('OPTIONS', '/secure', ['Origin: ' + APP,
    'Access-Control-Request-Method: GET']);
  CheckEquals(204, FStatus);

  // a script can read the 401 response
  Send('GET', '/secure', ['Origin: ' + APP]);
  CheckEquals(401, FStatus);
  CheckEquals(APP, Header('Access-Control-Allow-Origin'));
end;

procedure TdjCorsFilterServerTests.TestLongHeaderListIsNotFolded;
var
  S: string;
  I: Integer;
begin
  S := 'X-Header-0';
  for I := 1 to 30 do
    S := S + ', X-Header-' + IntToStr(I);
  Config(CORS_ALLOWED_ORIGINS, APP);
  Config(CORS_ALLOWED_HEADERS, S);
  Preflight(APP);
  CheckEquals(S, Header('Access-Control-Allow-Headers'));
end;

procedure TdjCorsFilterServerTests.TestOptionsWithoutPreflightHeaders;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Send('OPTIONS', '/ok', ['Origin: ' + APP]);
  CheckEquals(200, FStatus);
  CheckEquals('GET, HEAD, OPTIONS', Header('Allow'));
  CheckEquals(APP, Header('Access-Control-Allow-Origin'));
end;

procedure TdjCorsFilterServerTests.TestExceptionKeepsCorsHeaders;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Config(CORS_SUPPORT_CREDENTIALS, 'true');
  Send('GET', '/fail', ['Origin: ' + APP]);
  CheckEquals(500, FStatus);
  CheckEquals(APP, Header('Access-Control-Allow-Origin'));
  CheckEquals('true', Header('Access-Control-Allow-Credentials'));
  CheckEquals('Origin', Header('Vary'));
  CheckEquals('', Header('X-Leaked'));
end;

procedure TdjCorsFilterServerTests.TestExceptionWithErrorHandlerKeepsCorsHeaders;
begin
  Config(CORS_ALLOWED_ORIGINS, APP);
  Send('GET', '/fail', ['Origin: ' + APP], True);
  CheckEquals(500, FStatus);
  CheckEquals('application/json', Copy(Header('Content-Type'), 1, 16));
  CheckEquals(APP, Header('Access-Control-Allow-Origin'));
  CheckEquals('', Header('X-Leaked'));
end;

end.
