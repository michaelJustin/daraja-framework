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

unit rsRestfulComponent;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  rsRoute, rsConfiguration,
  djWebComponent, djServerContext, djInterfaces, djTypes,
  {$IFDEF DARAJA_LOGGING}
  djLogAPI, djLoggerFactory,
  {$ENDIF DARAJA_LOGGING}
  Classes;

type
  (**
   * A web component that dispatches requests to route handlers by path
   * template, HTTP method, request Content-Type and Accept header.
   *
   * Subclass it, override Init, call inherited first, then register the
   * routes:
   *
   * @code
   * procedure TOrdersResource.Init(const Config: IWebComponentConfig);
   * begin
   *   inherited;
   *
   *   &Path('/api/orders');           // base path for the following routes
   *   Produces('application/json');
   *   GET(ListOrders);                // GET  /api/orders
   *
   *   Consumes('application/json');
   *   Produces('application/json');
   *   POST(CreateOrder);              // POST /api/orders
   *
   *   &Path('{id}');                  // for the next route only
   *   Produces('application/json');
   *   GET(GetOrder);                  // GET  /api/orders/42
   * end;
   * @endcode
   *
   * and add the component to a context with a mapping that covers the
   * routes, for example `Context.Add(TOrdersResource, '/api/*')`.
   *
   * Paths: route paths are paths inside the context, including the part
   * the component is mapped to (`/api/orders`, not `/orders`, for the
   * mapping `/api/*`). They are matched against the normalized path inside
   * the context (TdjServerContext.PathInContext), so `.`/`..` segments,
   * repeated slashes, `;` path parameters and a trailing slash make no
   * difference.
   *
   * Responses the component builds itself:
   * @li no route for the path: 404
   * @li routes for the path, but not for the method: 405 with an Allow
   *     header; HEAD runs the GET route if there is no HEAD route, OPTIONS
   *     without an OPTIONS route answers 200 with an Allow header
   * @li a method that is not a standard HTTP method: 501
   * @li no route for the request's Content-Type: 415
   * @li no route that produces a media type the Accept header accepts: 406
   *
   * Their bodies are JSON (`{"status":404,"error":"Not Found"}`) if the
   * client accepts JSON better than HTML, or as well as HTML and the
   * component has a route that produces JSON; otherwise a short HTML page.
   * Override SendError to change that.
   *
   * Exceptions in a route handler are not caught here: they propagate to
   * the framework, which logs them, sends its generic 500 page (no
   * exception detail unless DARAJA_PROJECT_STAGE_DEVELOPMENT is defined)
   * and calls the context's ErrorHandler, if one is set.
   *
   * @note Routes must be registered in Init. Like every web component, one
   * instance serves all requests concurrently; route handlers must not
   * keep per-request state in fields.
   *
   * @note This class is unsupported example code.
   *)
  TdjRestfulComponent = class(TdjWebComponent)
  strict private
    {$IFDEF DARAJA_LOGGING}
    Logger: ILogger;
    {$ENDIF DARAJA_LOGGING}
    FContextPath: string;
    FRestConfig: TrsConfiguration;
    procedure AddRoute(const AMethod: string; Handler: TRouteProc);
    procedure SetHeadContentLength(Response: TdjResponse);
  protected
    {*
     * Gets the normalized path inside the context for the request.
     *
     * @return Context.PathInContext, or the path computed from the
     *         request if no server context is given
     *}
    function GetRequestPath(Context: TdjServerContext;
      Request: TdjRequest): string;

    {*
     * Checks whether an error response should be JSON rather than HTML.
     *
     * @sa TdjRestfulComponent
     *}
    function PrefersJson(Request: TdjRequest): Boolean; virtual;

    {*
     * Fills in a response that the component builds itself (404, 405,
     * 406, 415, 501).
     *
     * The body never contains request data. Override this method to send
     * a different format, such as RFC 7807 problem details.
     *
     * @param Request the request
     * @param Response the response; ResponseNo, and for 405 the Allow
     *        header, are already set
     * @param Status the HTTP status code
     *}
    procedure SendError(Request: TdjRequest; Response: TdjResponse;
      Status: Integer); virtual;

    {* The routes of this component *}
    property RestConfig: TrsConfiguration read FRestConfig;
  public
    destructor Destroy; override;

    {*
     * Initializes the route configuration.
     *
     * Override this method to register the routes, and call inherited
     * first.
     *}
    procedure Init(const Config: IWebComponentConfig); override;

    (**
     * Sets the path for the next routes.
     *
     * A path that starts with `/` is the base path: a path inside the
     * context, kept for all following routes until the next base path.
     * Any other path is added to the base path for the next route only;
     * it can contain path parameters, such as `{id}`.
     *)
    procedure &Path(const APath: string);

    {*
     * Sets the media type the next route produces, such as
     * `application/json`. It becomes the response's Content-Type (the
     * handler can change it) and takes part in Accept negotiation.
     *}
    procedure Produces(const MediaType: string);

    {*
     * Sets the media type of request bodies the next route consumes, such
     * as `application/json`. A media range such as `text/*` is allowed.
     * Without it the route accepts any Content-Type.
     *}
    procedure Consumes(const MediaType: string);

    {* Registers a route handler for GET *}
    procedure GET(Handler: TRouteProc);
    {* Registers a route handler for POST *}
    procedure POST(Handler: TRouteProc);
    {* Registers a route handler for PUT *}
    procedure PUT(Handler: TRouteProc);
    {* Registers a route handler for DELETE *}
    procedure DELETE(Handler: TRouteProc);
    {* Registers a route handler for PATCH *}
    procedure PATCH(Handler: TRouteProc);
    {*
     * Registers a route handler for HEAD. Without one, HEAD requests run
     * the GET route and the body is not sent.
     *}
    procedure HEAD(Handler: TRouteProc);
    {*
     * Registers a route handler for OPTIONS. Without one, OPTIONS requests
     * get 200 and an Allow header listing the methods of the path.
     *}
    procedure OPTIONS(Handler: TRouteProc);

    {*
     * Dispatches the request to a route handler.
     *}
    procedure Service(Context: TdjServerContext; Request: TdjRequest;
      Response: TdjResponse); override;
  end;

implementation /// \cond

uses
  rsMediaTypes, djPathMap,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdGlobalProtocols,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  SysUtils;

function ReasonPhrase(Status: Integer): string;
begin
  case Status of
    404: Result := 'Not Found';
    405: Result := 'Method Not Allowed';
    406: Result := 'Not Acceptable';
    415: Result := 'Unsupported Media Type';
    501: Result := 'Not Implemented';
  else
    Result := 'Error';
  end;
end;

{ TdjRestfulComponent }

destructor TdjRestfulComponent.Destroy;
begin
  FRestConfig.Free;

  inherited;
end;

procedure TdjRestfulComponent.Init(const Config: IWebComponentConfig);
begin
  inherited;

  {$IFDEF DARAJA_LOGGING}
  Logger := TdjLoggerFactory.GetLogger(ClassType);
  {$ENDIF DARAJA_LOGGING}

  FContextPath := Config.GetContext.GetContextPath;

  // a fresh configuration, so a repeated Init does not see the routes of
  // an earlier attempt as duplicates
  FRestConfig.Free;
  FRestConfig := TrsConfiguration.Create;
end;

procedure TdjRestfulComponent.&Path(const APath: string);
begin
  FRestConfig.SetPath(APath);
end;

procedure TdjRestfulComponent.Produces(const MediaType: string);
begin
  FRestConfig.NextProduces := MediaType;
end;

procedure TdjRestfulComponent.Consumes(const MediaType: string);
begin
  FRestConfig.NextConsumes := MediaType;
end;

procedure TdjRestfulComponent.AddRoute(const AMethod: string;
  Handler: TRouteProc);
{$IFDEF DARAJA_LOGGING}
var
  Route: TrsRoute;
{$ENDIF DARAJA_LOGGING}
begin
  {$IFDEF DARAJA_LOGGING}
  Route := FRestConfig.AddRoute(AMethod, Handler);
  Logger.Debug('Route %s /%s (consumes "%s", produces "%s")',
    [Route.Method, Route.Path, Route.Consumes, Route.Produces]);
  {$ELSE}
  FRestConfig.AddRoute(AMethod, Handler);
  {$ENDIF DARAJA_LOGGING}
end;

procedure TdjRestfulComponent.GET(Handler: TRouteProc);
begin
  AddRoute('GET', Handler);
end;

procedure TdjRestfulComponent.POST(Handler: TRouteProc);
begin
  AddRoute('POST', Handler);
end;

procedure TdjRestfulComponent.PUT(Handler: TRouteProc);
begin
  AddRoute('PUT', Handler);
end;

procedure TdjRestfulComponent.DELETE(Handler: TRouteProc);
begin
  AddRoute('DELETE', Handler);
end;

procedure TdjRestfulComponent.PATCH(Handler: TRouteProc);
begin
  AddRoute('PATCH', Handler);
end;

procedure TdjRestfulComponent.HEAD(Handler: TRouteProc);
begin
  AddRoute('HEAD', Handler);
end;

procedure TdjRestfulComponent.OPTIONS(Handler: TRouteProc);
begin
  AddRoute('OPTIONS', Handler);
end;

function TdjRestfulComponent.GetRequestPath(Context: TdjServerContext;
  Request: TdjRequest): string;
var
  Normalized: string;
begin
  if (Context <> nil) and (Context.PathInContext <> '') then
  begin
    Result := Context.PathInContext;
  end
  else if not (TdjPathMap.Normalize(Request.Document, Normalized)
    and TdjPathMap.GetPathInContext(Normalized, FContextPath, Result)) then
  begin
    Result := '';
  end;
end;

function TdjRestfulComponent.PrefersJson(Request: TdjRequest): Boolean;
var
  Ranges: TrsMediaRanges;
  JsonQuality, HtmlQuality: Integer;
begin
  Ranges := ParseAccept(Request.RawHeaders.Values['Accept']);
  JsonQuality := AcceptQuality(Ranges, 'application/json');
  HtmlQuality := AcceptQuality(Ranges, 'text/html');

  Result := (JsonQuality > HtmlQuality)
    or ((JsonQuality = HtmlQuality) and (JsonQuality > 0)
      and FRestConfig.HasJsonRoute);
end;

procedure TdjRestfulComponent.SendError(Request: TdjRequest;
  Response: TdjResponse; Status: Integer);
begin
  if PrefersJson(Request) then
  begin
    Response.ContentType := 'application/json';
    Response.CharSet := 'utf-8';
    Response.ContentText := Format('{"status":%d,"error":"%s"}',
      [Status, ReasonPhrase(Status)]);
  end
  else
  begin
    Response.ContentType := 'text/html';
    Response.CharSet := 'utf-8';
    Response.ContentText := Format('<!DOCTYPE html>' + #10
      + '<html><head><title>%0:d %1:s</title></head>' + #10
      + '<body><h1>%0:d %1:s</h1></body></html>' + #10,
      [Status, ReasonPhrase(Status)]);
  end;
end;

procedure TdjRestfulComponent.SetHeadContentLength(Response: TdjResponse);
var
  LCharSet: string;
begin
  // same rules as TdjWebComponent: send the Content-Length the GET
  // response would have had
  if Response.ContentLength <> -1 then Exit;

  if (Response.TransferEncoding <> '')
    and not SameText(Response.TransferEncoding, 'identity') then Exit;

  if ((Response.ResponseNo div 100) = 1)
    or (Response.ResponseNo = 204)
    or (Response.ResponseNo = 304) then Exit;

  if Response.ContentText <> '' then
  begin
    LCharSet := Response.CharSet;
    if LCharSet = '' then
    begin
      if SizeOf(Char) > 1 then
        LCharSet := 'utf-8'
      else
        LCharSet := 'ISO-8859-1';
    end;
    Response.ContentLength :=
      CharsetToEncoding(LCharSet).GetByteCount(Response.ContentText);
  end
  else if Assigned(Response.ContentStream) then
  begin
    Response.ContentLength := Response.ContentStream.Size;
  end;
end;

procedure TdjRestfulComponent.Service(Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse);
var
  RequestPath: string;
  PathParams: TStrings;
  Resolution: TrsResolution;
  Handler: TRouteProc;
begin
  RequestPath := GetRequestPath(Context, Request);

  PathParams := TStringList.Create;
  try
    Resolution := FRestConfig.Resolve(Request.Command, RequestPath,
      Request.ContentType, Request.RawHeaders.Values['Accept'], PathParams);

    {$IFDEF DARAJA_LOGGING}
    if Resolution.Route <> nil then
      Logger.Trace('%s %s matches route %s /%s',
        [Request.Command, RequestPath, Resolution.Route.Method,
        Resolution.Route.Path])
    else
      Logger.Trace('%s %s: status %d',
        [Request.Command, RequestPath, Resolution.Status]);
    {$ENDIF DARAJA_LOGGING}

    if Resolution.Status = RS_ROUTE_FOUND then
    begin
      Response.ResponseNo := 200;
      if Resolution.Route.Produces <> '' then
        Response.ContentType := Resolution.Route.Produces;

      // exceptions propagate to the framework's error handling
      Handler := Resolution.Route.Handler;
      Handler(Request, Response, PathParams);

      if Resolution.HeadFallback then
        SetHeadContentLength(Response);
    end
    else if Resolution.Status = 200 then
    begin
      // OPTIONS without an OPTIONS route
      Response.ResponseNo := 200;
      Response.CustomHeaders.Values['Allow'] := Resolution.Allow;
      Response.ContentLength := 0;
    end
    else
    begin
      Response.ResponseNo := Resolution.Status;
      if Resolution.Status = 405 then
        Response.CustomHeaders.Values['Allow'] := Resolution.Allow;
      SendError(Request, Response, Resolution.Status);
    end;
  finally
    PathParams.Free;
  end;
end;

end. /// \endcond
