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

unit rsConfiguration;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  rsRoute,
  Classes, Contnrs;

const
  {* Resolve found a route *}
  RS_ROUTE_FOUND = 0;

type
  {*
   * The outcome of TrsConfiguration.Resolve.
   *}
  TrsResolution = record
    {*
     * RS_ROUTE_FOUND if Route is set. Otherwise the HTTP status for the
     * response: 200 (OPTIONS without an OPTIONS route), 404, 405, 406, 415
     * or 501.
     *}
    Status: Integer;
    {* The route to invoke, if Status is RS_ROUTE_FOUND *}
    Route: TrsRoute;
    {*
     * The methods the request path supports, for the Allow header of a 405
     * or OPTIONS response, such as `GET, HEAD, OPTIONS`. Empty for 404 and
     * 501.
     *}
    Allow: string;
    {* True if a HEAD request is answered by a GET route *}
    HeadFallback: Boolean;
  end;

  {*
   * The routes of a RESTful web component, and the request-to-route
   * resolution.
   *
   * Routes are added while the component is initialized (one thread) and
   * only read afterwards, so Resolve can run on many threads at once.
   *}
  TrsConfiguration = class(TObject)
  strict private
    FRoutes: TObjectList;
    FBasePath: string;
    FNextPath: string;
    FNextConsumes: string;
    FNextProduces: string;
    FHasJsonRoute: Boolean;
    function GetCurrentPath: string;
    function GetRoute(Index: Integer): TrsRoute;
    function GetRouteCount: Integer;
    function AllowedMethods(PathRoutes: TList): string;
  public
    constructor Create;
    destructor Destroy; override;

    {*
     * Sets the path for the next routes.
     *
     * A path that starts with `/` sets the base path, which stays until
     * the next base path. Any other path is appended to the base path for
     * the next route only.
     *}
    procedure SetPath(const APath: string);

    {*
     * Adds a route with the current path, consumes and produces, then
     * resets the next path, consumes and produces.
     *
     * @throws EDarajaMappingException if an equal route exists or the path
     *         template is invalid
     *}
    function AddRoute(const AMethod: string; AHandler: TRouteProc): TrsRoute;

    (**
     * Finds the route for a request.
     *
     * Steps, in order:
     * @li a method that is not a standard HTTP method gives 501
     * @li no route matches the path: 404
     * @li routes match the path, but none for the method: 405, with Allow.
     *     HEAD is answered by a GET route if there is no HEAD route, and
     *     OPTIONS without an OPTIONS route gives 200 with Allow
     * @li none of those routes consumes the request's Content-Type: 415
     * @li none of those routes produces a media type the Accept header
     *     accepts: 406
     *
     * Among the remaining routes the one with the most literal path
     * segments wins (`orders/new` before `orders/{id}`), then the highest
     * Accept quality, then a route with a declared Produces, then the route
     * added first.
     *
     * @param Method the request method, such as GET
     * @param Path the normalized path inside the context
     * @param ContentType the request's Content-Type header; may be empty
     * @param Accept the request's Accept header; empty accepts anything
     * @param PathParams receives the chosen route's path parameters
     *)
    function Resolve(const Method, Path, ContentType, Accept: string;
      PathParams: TStrings): TrsResolution;

    {* The path the next route gets: base path plus next path *}
    property CurrentPath: string read GetCurrentPath;
    {* The media type the next route consumes *}
    property NextConsumes: string read FNextConsumes write FNextConsumes;
    {* The media type the next route produces *}
    property NextProduces: string read FNextProduces write FNextProduces;
    {* True if any route produces JSON *}
    property HasJsonRoute: Boolean read FHasJsonRoute;
    {* The number of routes *}
    property RouteCount: Integer read GetRouteCount;
    {* The routes, in registration order *}
    property Routes[Index: Integer]: TrsRoute read GetRoute;
  end;

{*
 * Checks whether a media type is JSON: `application/json` or any
 * `+json` structured syntax suffix type, such as `application/problem+json`.
 *}
function IsJsonMediaType(const MediaType: string): Boolean;

implementation /// \cond

uses
  rsMediaTypes, djTypes,
  SysUtils;

const
  // the standard methods (RFC 7231, RFC 5789); anything else gives 501
  KNOWN_METHODS: array[0..8] of string = ('GET', 'HEAD', 'POST', 'PUT',
    'DELETE', 'PATCH', 'OPTIONS', 'TRACE', 'CONNECT');

  // order of the methods in an Allow header
  ALLOW_ORDER: array[0..6] of string = ('GET', 'HEAD', 'POST', 'PUT',
    'DELETE', 'PATCH', 'OPTIONS');

function IsJsonMediaType(const MediaType: string): Boolean;
var
  S: string;
begin
  S := MediaTypeOf(MediaType);
  Result := (S = 'application/json')
    or ((Length(S) > 5) and (Copy(S, Length(S) - 4, 5) = '+json'));
end;

function IsKnownMethod(const Method: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := Low(KNOWN_METHODS) to High(KNOWN_METHODS) do
  begin
    if KNOWN_METHODS[I] = Method then
    begin
      Result := True;
      Exit;
    end;
  end;
end;

{ TrsConfiguration }

constructor TrsConfiguration.Create;
begin
  inherited Create;

  FRoutes := TObjectList.Create(True);
end;

destructor TrsConfiguration.Destroy;
begin
  FRoutes.Free;

  inherited;
end;

function TrsConfiguration.GetCurrentPath: string;
begin
  Result := FBasePath;
  if (Result <> '') and (FNextPath <> '') then
    Result := Result + '/';
  Result := Result + FNextPath;
end;

function TrsConfiguration.GetRoute(Index: Integer): TrsRoute;
begin
  Result := TrsRoute(FRoutes[Index]);
end;

function TrsConfiguration.GetRouteCount: Integer;
begin
  Result := FRoutes.Count;
end;

procedure TrsConfiguration.SetPath(const APath: string);
begin
  if (APath <> '') and (APath[1] = '/') then
    FBasePath := Copy(APath, 2, MaxInt)
  else
    FNextPath := APath;
end;

function TrsConfiguration.AddRoute(const AMethod: string;
  AHandler: TRouteProc): TrsRoute;
var
  I: Integer;
begin
  Result := TrsRoute.Create(AMethod, CurrentPath, FNextConsumes,
    FNextProduces, AHandler, FRoutes.Count);
  try
    for I := 0 to FRoutes.Count - 1 do
    begin
      if Routes[I].SameMapping(Result) then
      begin
        raise EDarajaMappingException.CreateFmt(
          'Duplicate route: %s %s', [Result.Method, Result.Path]);
      end;
    end;
  except
    Result.Free;
    raise;
  end;

  FRoutes.Add(Result);

  if IsJsonMediaType(Result.Produces) then
    FHasJsonRoute := True;

  FNextPath := '';
  FNextConsumes := '';
  FNextProduces := '';
end;

function TrsConfiguration.AllowedMethods(PathRoutes: TList): string;
var
  I, J: Integer;
  Present: Boolean;
begin
  Result := '';
  for I := Low(ALLOW_ORDER) to High(ALLOW_ORDER) do
  begin
    // OPTIONS is always answered, HEAD whenever GET is
    Present := (ALLOW_ORDER[I] = 'OPTIONS');
    for J := 0 to PathRoutes.Count - 1 do
    begin
      if (TrsRoute(PathRoutes[J]).Method = ALLOW_ORDER[I])
        or ((ALLOW_ORDER[I] = 'HEAD')
          and (TrsRoute(PathRoutes[J]).Method = 'GET')) then
      begin
        Present := True;
        Break;
      end;
    end;

    if Present then
    begin
      if Result <> '' then
        Result := Result + ', ';
      Result := Result + ALLOW_ORDER[I];
    end;
  end;
end;

function TrsConfiguration.Resolve(const Method, Path, ContentType,
  Accept: string; PathParams: TStrings): TrsResolution;
var
  PathRoutes, Candidates: TList;
  Ranges: TrsMediaRanges;
  RequestMediaType: string;
  Route, Best: TrsRoute;
  I, Quality, BestQuality: Integer;
  Better: Boolean;

  procedure CollectForMethod(const AMethod: string);
  var
    J: Integer;
  begin
    for J := 0 to PathRoutes.Count - 1 do
    begin
      if TrsRoute(PathRoutes[J]).Method = AMethod then
        Candidates.Add(PathRoutes[J]);
    end;
  end;

begin
  Result.Status := RS_ROUTE_FOUND;
  Result.Route := nil;
  Result.Allow := '';
  Result.HeadFallback := False;

  if not IsKnownMethod(Method) then
  begin
    Result.Status := 501;
    Exit;
  end;

  PathRoutes := TList.Create;
  Candidates := TList.Create;
  try
    for I := 0 to FRoutes.Count - 1 do
    begin
      if Routes[I].MatchesPath(Path) then
        PathRoutes.Add(Routes[I]);
    end;

    if PathRoutes.Count = 0 then
    begin
      Result.Status := 404;
      Exit;
    end;

    Result.Allow := AllowedMethods(PathRoutes);

    CollectForMethod(Method);

    if (Candidates.Count = 0) and (Method = 'HEAD') then
    begin
      CollectForMethod('GET');
      Result.HeadFallback := Candidates.Count > 0;
    end;

    if Candidates.Count = 0 then
    begin
      if Method = 'OPTIONS' then
        Result.Status := 200
      else
        Result.Status := 405;
      Exit;
    end;

    // Content-Type: drop routes that do not consume it
    RequestMediaType := MediaTypeOf(ContentType);
    for I := Candidates.Count - 1 downto 0 do
    begin
      Route := TrsRoute(Candidates[I]);
      if (Route.Consumes <> '')
        and not MediaTypeMatches(Route.Consumes, RequestMediaType) then
      begin
        Candidates.Delete(I);
      end;
    end;

    if Candidates.Count = 0 then
    begin
      Result.Status := 415;
      Exit;
    end;

    // Accept: pick the best acceptable route
    Ranges := ParseAccept(Accept);
    Best := nil;
    BestQuality := 0;
    for I := 0 to Candidates.Count - 1 do
    begin
      Route := TrsRoute(Candidates[I]);

      if Route.Produces = '' then
        Quality := RS_QUALITY_MAX
      else
        Quality := AcceptQuality(Ranges, Route.Produces);

      if Quality = 0 then
        Continue;

      if Best = nil then
        Better := True
      else if Route.LiteralCount <> Best.LiteralCount then
        Better := Route.LiteralCount > Best.LiteralCount
      else if Quality <> BestQuality then
        Better := Quality > BestQuality
      else if (Route.Produces <> '') <> (Best.Produces <> '') then
        Better := Route.Produces <> ''
      else
        Better := Route.Order < Best.Order;

      if Better then
      begin
        Best := Route;
        BestQuality := Quality;
      end;
    end;

    if Best = nil then
    begin
      Result.Status := 406;
      Exit;
    end;

    Result.Route := Best;
    Best.MatchesPath(Path, PathParams);
  finally
    Candidates.Free;
    PathRoutes.Free;
  end;
end;

end. /// \endcond
