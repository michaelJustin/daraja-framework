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
unit djCorsFilter;

// note: this is unsupported example code

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  djWebFilter, djServerContext, djTypes, djInterfaces,
  Classes;

const
  {* Init parameter: the allowed origins, separated by commas, or `*` *}
  CORS_ALLOWED_ORIGINS = 'cors.allowed.origins';
  {* Init parameter: the allowed methods; default is `GET, HEAD, POST` *}
  CORS_ALLOWED_METHODS = 'cors.allowed.methods';
  {* Init parameter: the request headers a client may send; default is none *}
  CORS_ALLOWED_HEADERS = 'cors.allowed.headers';
  {* Init parameter: the response headers a script may read; default is none *}
  CORS_EXPOSED_HEADERS = 'cors.exposed.headers';
  {* Init parameter: `true` to allow cookies and other credentials *}
  CORS_SUPPORT_CREDENTIALS = 'cors.support.credentials';
  {* Init parameter: how long a browser may cache a preflight result, in
   * seconds; by default, the browser decides *}
  CORS_PREFLIGHT_MAXAGE = 'cors.preflight.maxage';

type
  {*
   * Implements Cross-Origin Resource Sharing (CORS), so that scripts of web
   * pages from other origins can use the resources behind this filter.
   *
   * The filter is configured with the init parameters declared in this unit.
   * No origin is allowed by default. An origin is a scheme, a host, and a
   * port if it is not the default port, such as `https://app.example.com` or
   * `http://localhost:3000`, without a path or a slash at the end.
   *
   * A preflight request is answered by the filter: with 204 if its origin is
   * allowed, or else with 403. All other requests are passed on. Requests
   * without an allowed origin are passed on too, but their responses have no
   * CORS headers, so that the browser does not let the script read them.
   *
   * @note CORS is no access control: it does not keep any client from
   * sending requests.
   *
   * @note Browsers send preflight requests without credentials, and an
   * authentication filter would reject them. Add this filter after the
   * authentication filter: the filter which was added last runs first.
   *
   * @note Web filters only run for paths which are mapped to a Web Component,
   * so the 404 response for other paths has no CORS headers.
   *
   * @note This class is unsupported demonstration code.
   *
   * @sa https://fetch.spec.whatwg.org/#http-cors-protocol
   *}
  TdjCorsFilter = class(TdjWebFilter)
  strict private
    FAllowedOrigins: TStringList;
    FAllowAnyOrigin: Boolean;
    FAllowedMethods: string;
    FAllowedHeaders: string;
    FExposedHeaders: string;
    FSupportCredentials: Boolean;
    FPreflightMaxAge: string;
    function GetParameter(const Name: string; const Default: string = ''): string;
    procedure ReadOrigins(const Value: string);
    function IsAllowed(const Origin: string): Boolean;
    procedure AddOriginHeaders(const Origin: string; Response: TdjResponse);
    procedure AddVaryOrigin(Response: TdjResponse);
    procedure HandlePreflight(const Origin: string; Response: TdjResponse);
  public
    destructor Destroy; override;

    {*
     * Reads and checks the init parameters.
     *
     * @throws EDarajaConfigException if a parameter is invalid, or if
     *         credentials are allowed together with the wildcard `*`
     *}
    procedure Init; override;

    procedure DoFilter(Context: TdjServerContext; Request: TdjRequest;
      Response: TdjResponse; const Chain: IWebFilterChain); override;
  end;

implementation

uses
  SysUtils;

const
  HTTP_NO_CONTENT = 204;
  HTTP_FORBIDDEN = 403;

// Splits a comma-separated list, and drops empty elements.
procedure SplitList(const Value: string; Items: TStrings);
var
  P: Integer;
  Rest, Item: string;
begin
  Rest := Value;
  while Rest <> '' do
  begin
    P := Pos(',', Rest);
    if P = 0 then
      P := Length(Rest) + 1;
    Item := Trim(Copy(Rest, 1, P - 1));
    if Item <> '' then
      Items.Add(Item);
    Delete(Rest, 1, P);
  end;
end;

function ContainsItem(const List, Item: string): Boolean;
var
  Items: TStringList;
begin
  Items := TStringList.Create; // not case-sensitive
  try
    SplitList(List, Items);
    Result := Items.IndexOf(Item) >= 0;
  finally
    Items.Free;
  end;
end;

{ TdjCorsFilter }

destructor TdjCorsFilter.Destroy;
begin
  FAllowedOrigins.Free;
  inherited;
end;

procedure TdjCorsFilter.Init;
var
  Credentials: string;
begin
  // not in a constructor: the framework creates filters by class reference, and
  // the constructor is not virtual
  FAllowedOrigins := TStringList.Create;
  FAllowedOrigins.CaseSensitive := True;

  ReadOrigins(GetParameter(CORS_ALLOWED_ORIGINS));
  FAllowedMethods := GetParameter(CORS_ALLOWED_METHODS, 'GET, HEAD, POST');
  FAllowedHeaders := GetParameter(CORS_ALLOWED_HEADERS);
  FExposedHeaders := GetParameter(CORS_EXPOSED_HEADERS);

  Credentials := GetParameter(CORS_SUPPORT_CREDENTIALS, 'false');
  FSupportCredentials := SameText(Credentials, 'true');
  if not FSupportCredentials and not SameText(Credentials, 'false') then
    raise EDarajaConfigException.CreateFmt('Invalid value "%s" for %s',
      [Credentials, CORS_SUPPORT_CREDENTIALS]);

  FPreflightMaxAge := GetParameter(CORS_PREFLIGHT_MAXAGE);
  if (FPreflightMaxAge <> '') and (StrToIntDef(FPreflightMaxAge, -1) < 0) then
    raise EDarajaConfigException.CreateFmt('Invalid value "%s" for %s',
      [FPreflightMaxAge, CORS_PREFLIGHT_MAXAGE]);

  // With credentials, browsers reject * as origin, and do not read it as a
  // wildcard in the other headers.
  if FSupportCredentials and (FAllowAnyOrigin
    or ContainsItem(FAllowedMethods, '*') or ContainsItem(FAllowedHeaders, '*')
    or ContainsItem(FExposedHeaders, '*')) then
    raise EDarajaConfigException.CreateFmt(
      'The wildcard * can not be used together with %s',
      [CORS_SUPPORT_CREDENTIALS]);
end;

function TdjCorsFilter.GetParameter(const Name, Default: string): string;
begin
  Result := Trim(Config.GetInitParameter(Name));
  if Result = '' then
    Result := Default;
end;

procedure TdjCorsFilter.ReadOrigins(const Value: string);
var
  I, P: Integer;
  Origin, Host: string;
begin
  SplitList(Value, FAllowedOrigins);

  FAllowAnyOrigin := FAllowedOrigins.IndexOf('*') >= 0;
  if FAllowAnyOrigin then
  begin
    if FAllowedOrigins.Count > 1 then
      raise EDarajaConfigException.CreateFmt(
        '%s contains both * and other origins', [CORS_ALLOWED_ORIGINS]);
    Exit;
  end;

  for I := 0 to FAllowedOrigins.Count - 1 do
  begin
    // Browsers send scheme and host in lower case. An origin which can never
    // match is reported. This includes "null", which is not safe to allow,
    // because any page can send it from a sandboxed frame.
    Origin := LowerCase(FAllowedOrigins[I]);
    P := Pos('://', Origin);
    Host := Copy(Origin, P + 3, MaxInt);
    if (P < 2) or (Host = '') or (Pos('/', Host) > 0) or (Pos('*', Host) > 0) then
      raise EDarajaConfigException.CreateFmt('Invalid origin "%s" in %s',
        [FAllowedOrigins[I], CORS_ALLOWED_ORIGINS]);
    FAllowedOrigins[I] := Origin;
  end;
end;

function TdjCorsFilter.IsAllowed(const Origin: string): Boolean;
begin
  Result := (Origin <> '')
    and (FAllowAnyOrigin or (FAllowedOrigins.IndexOf(Origin) >= 0));
end;

procedure TdjCorsFilter.AddOriginHeaders(const Origin: string;
  Response: TdjResponse);
begin
  if FAllowAnyOrigin then
    Response.CustomHeaders.Values['Access-Control-Allow-Origin'] := '*'
  else
    Response.CustomHeaders.Values['Access-Control-Allow-Origin'] := Origin;

  if FSupportCredentials then
    Response.CustomHeaders.Values['Access-Control-Allow-Credentials'] := 'true';
end;

// Tells caches that the response depends on the origin, also if the current
// request has none. Not needed if the response is the same for all origins.
procedure TdjCorsFilter.AddVaryOrigin(Response: TdjResponse);
var
  Vary: string;
begin
  if FAllowAnyOrigin or Response.HeaderHasBeenWritten then Exit;

  Vary := Response.CustomHeaders.Values['Vary'];
  if Vary = '' then
    Response.CustomHeaders.Values['Vary'] := 'Origin'
  else if not ContainsItem(Vary, 'Origin') and not ContainsItem(Vary, '*') then
    Response.CustomHeaders.Values['Vary'] := Vary + ', Origin';
end;

procedure TdjCorsFilter.HandlePreflight(const Origin: string;
  Response: TdjResponse);
begin
  if not IsAllowed(Origin) then
  begin
    Response.ResponseNo := HTTP_FORBIDDEN;
    Exit;
  end;

  // The browser compares the requested method and headers with these lists.
  AddOriginHeaders(Origin, Response);
  Response.CustomHeaders.Values['Access-Control-Allow-Methods'] := FAllowedMethods;
  if FAllowedHeaders <> '' then
    Response.CustomHeaders.Values['Access-Control-Allow-Headers'] := FAllowedHeaders;
  if FPreflightMaxAge <> '' then
    Response.CustomHeaders.Values['Access-Control-Max-Age'] := FPreflightMaxAge;
  Response.ResponseNo := HTTP_NO_CONTENT;
end;

procedure TdjCorsFilter.DoFilter(Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse; const Chain: IWebFilterChain);
var
  Origin: string;
begin
  Origin := Request.RawHeaders.Values['Origin'];

  // Set the headers first: a component can send its headers itself.
  AddVaryOrigin(Response);

  if (Origin <> '') and SameText(Request.Command, 'OPTIONS')
    and (Request.RawHeaders.Values['Access-Control-Request-Method'] <> '') then
  begin
    HandlePreflight(Origin, Response);
    Exit;
  end;

  if IsAllowed(Origin) then
  begin
    AddOriginHeaders(Origin, Response);
    if FExposedHeaders <> '' then
      Response.CustomHeaders.Values['Access-Control-Expose-Headers'] := FExposedHeaders;
  end;

  try
    Chain.DoFilter(Context, Request, Response);
  finally
    // the component may have replaced the Vary header
    AddVaryOrigin(Response);
  end;
end;

end.
