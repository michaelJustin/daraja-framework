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

unit djWebComponentContextHandler;

interface



uses
  djContextHandler, djWebComponentHandler, djServerContext,
  djWebComponentHolder, djWebComponent, djWebFilterHolder, djWebFilter,
  djInterfaces,
  {$IFDEF DARAJA_LOGGING}
  djLogAPI, djLoggerFactory,
  {$ENDIF DARAJA_LOGGING}
  djTypes;

type
  { TdjWebComponentContextHandler }

  {*
   * Context Handler for Web Components (and Web Filters).
   *}
  TdjWebComponentContextHandler = class(TdjContextHandler, IStrictStartable)
  strict private
    {$IFDEF DARAJA_LOGGING}
    Logger: ILogger;
    {$ENDIF DARAJA_LOGGING}
    FWebComponentHandler: TdjWebComponentHandler;
    FAutoStartSession: Boolean;
  protected
    // IHandler interface
    procedure Handle(const Target: string; Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse); override;
  protected
    // IStrictStartable interface
    procedure SetStrictStart(const Value: Boolean);
  protected
    {*
     * @param Target Request target
     * @param Context HTTP server context
     * @param Request HTTP request
     * @param Response HTTP response
     *}
    procedure DoHandle(const Target: string; Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse);
  public
    {*
     * Constructor.
     *
     * @param ContextPath the context path
     * @param Sessions enable HTTP sessions
     *}
    constructor Create(const ContextPath: string; Sessions: Boolean = False); overload;

    {*
     * Destructor.
     *}
    destructor Destroy; override;

    {*
     * Add a Web Component.
     *
     * Ownership: the returned holder belongs to the context. Use it only for
     * further configuration (init parameters etc.); do not free it or keep it
     * past the lifetime of the context.
     *
     * @param ComponentClass WebComponent class
     * @param UrlPattern path specification
     * @return the Web Component holder, which can be used for further configuration.
     * @throws EDarajaMappingException if the Web Component can not be added
     *}
    function AddWebComponent(ComponentClass: TdjWebComponentClass;
      const UrlPattern: string): TdjWebComponentHolder; overload;

    {*
     * Add a Web Component.
     *
     * @param ComponentClass WebComponent class
     * @param UrlPattern path specification
     * @return the Web Component holder, which can be used for further configuration.
     * @throws EDarajaMappingException if the Web Component can not be added
     *}
    function Add(ComponentClass: TdjWebComponentClass;
      const UrlPattern: string): TdjWebComponentHolder; overload;

    {*
     * Add a Web Filter, specifying a WebFilter class
     *
     * Ownership: the returned holder belongs to the context. Use it only for
     * further configuration; do not free it or keep it past the lifetime of the
     * context. If the filter cannot be added the holder is freed before the
     * exception propagates.
     *
     * @param FilterClass WebFilter class
     * @param UrlPattern path specification
     * @return the Web Filter holder, which can be used for further configuration.
     * @throws Exception if the WebFilter can not be added
     *}
    function AddWebFilter(FilterClass: TdjWebFilterClass;
      const UrlPattern: string): TdjWebFilterHolder; overload;

    {*
     * Add a Web Filter, specifying a WebFilter class
     *
     * @param FilterClass WebFilter class
     * @param UrlPattern path specification
     * @return the Web Filter holder, which can be used for further configuration.
     * @throws Exception if the WebFilter can not be added
     *}
    function Add(FilterClass: TdjWebFilterClass;
      const UrlPattern: string): TdjWebFilterHolder; overload;
  end;

implementation /// \cond

uses
  djErrorResponse,
  Classes, SysUtils;

{ TdjWebComponentContextHandler }

constructor TdjWebComponentContextHandler.Create(const ContextPath: string;
  Sessions: Boolean);
begin
  inherited Create(ContextPath);

  // logging -----------------------------------------------------------------
  {$IFDEF DARAJA_LOGGING}
  Logger := TdjLoggerFactory.GetLogger(TdjWebComponentContextHandler);
  {$ENDIF DARAJA_LOGGING}

  Self.FAutoStartSession := Sessions;

  FWebComponentHandler := TdjWebComponentHandler.Create;

  FWebComponentHandler.SetContext(Self.GetCurrentContext);

  inherited AddHandler(FWebComponentHandler);

  {$IFDEF LOG_CREATE}
  Logger.Trace('Created');
  {$ENDIF}
end;

procedure TdjWebComponentContextHandler.SetStrictStart(const Value: Boolean);
begin
  FWebComponentHandler.StrictStart := Value;
end;

destructor TdjWebComponentContextHandler.Destroy;
begin
  {$IFDEF LOG_DESTROY}
  Logger.Trace('Destroy');
  {$ENDIF}

  inherited;
end;

function TdjWebComponentContextHandler.AddWebComponent(ComponentClass: TdjWebComponentClass;
  const UrlPattern: string): TdjWebComponentHolder;
var
  Holder: TdjWebComponentHolder;
begin
  Holder := FWebComponentHandler.FindHolder(ComponentClass);

  if Holder = nil then
  begin
    // create new holder
    {$IFDEF DARAJA_LOGGING}
    Logger.Trace('Add new holder for Web Component %s',
      [ComponentClass.ClassName]);
    {$ENDIF DARAJA_LOGGING}

    Holder := FWebComponentHandler.AddWebComponent(ComponentClass, UrlPattern);
    // set context of Holder to propagate it to WebComponentConfig
    Holder.SetContext(GetCurrentContext);
  end
  else
  begin
    // add the URL pattern
    {$IFDEF DARAJA_LOGGING}
    Logger.Trace('Holder found for Web Component %s, add URL pattern %s',
      [ComponentClass.ClassName, UrlPattern]);
    {$ENDIF DARAJA_LOGGING}

    FWebComponentHandler.AddWithMapping(Holder, UrlPattern);
  end;

  Result := Holder;
end;

function TdjWebComponentContextHandler.Add(ComponentClass: TdjWebComponentClass;
  const UrlPattern: string): TdjWebComponentHolder;
begin
  Result := AddWebComponent(ComponentClass, UrlPattern);
end;

function TdjWebComponentContextHandler.AddWebFilter(
  FilterClass: TdjWebFilterClass; const UrlPattern: string): TdjWebFilterHolder;
var
  Holder: TdjWebFilterHolder;
begin
  Holder := TdjWebFilterHolder.Create(FilterClass);
  try
    FWebComponentHandler.AddWebFilter(Holder, UrlPattern);
  except
    Holder.Free;
    raise;
  end;
  Result := Holder;
end;

function TdjWebComponentContextHandler.Add(FilterClass: TdjWebFilterClass;
  const UrlPattern: string): TdjWebFilterHolder;
begin
  Result := AddWebFilter(FilterClass, UrlPattern);
end;

procedure TdjWebComponentContextHandler.DoHandle(const Target: string;
  Context: TdjServerContext; Request: TdjRequest; Response: TdjResponse);
begin
  {$IFDEF DARAJA_LOGGING}
  Logger.Trace('Context %s handles %s', [ContextPath, Target]);
  {$ENDIF DARAJA_LOGGING}

  try
    // No session for a request which no component handles, for example of a
    // client which probes for known paths.
    if FAutoStartSession and not Assigned(Request.Session)
      and Assigned(FWebComponentHandler.FindComponent(Target)) then
    begin
      GetSession(Context, Request, Response, True);
    end;

    (FWebComponentHandler as IHandler).Handle(Target, Context, Request, Response);
  except
    on E: Exception do
    begin
      // TdjWebComponentHandler.Handle has normally replaced the response
      // with the framework's error page already -- or, if the headers were
      // already sent, abandoned it (see SetErrorResponse). Once the headers
      // are out, neither the status nor the body can change any more, so
      // the ErrorHandler is not invoked either.
      if not Response.HeaderHasBeenWritten then
      begin
        if Assigned(ErrorHandler) then
        begin
          // the ErrorHandler starts from a clean response with the status of
          // the exception (500, or 503 if there are too many sessions)
          ResetResponse(Response);
          Response.ResponseNo := GetErrorStatusCode(E);

          Context.LastErrorStatusCode := GetErrorStatusCode(E);
          Context.LastErrorExceptionClass := E.ClassName;
          Context.LastErrorExceptionMessage := E.Message;
          try
            ErrorHandler.Handle(Target, Context, Request, Response);
          except
            on E2: Exception do
            begin
              {$IFDEF DARAJA_LOGGING}
              Logger.Error('ErrorHandler raised %s while handling %s;'
                + ' falling back to the default error response',
                [E2.ClassName, E.ClassName], E2);
              {$ENDIF DARAJA_LOGGING}
              // discard whatever the ErrorHandler wrote before it failed
              SetErrorResponse(Response, E);
            end;
          end;
        end
        else if Response.ResponseNo <> GetErrorStatusCode(E) then
        begin
          // raised before Handle reached the component dispatch
          SetErrorResponse(Response, E);
        end;
      end;

      {$IFDEF DARAJA_LOGGING}
      if E is EDarajaSessionLimitException then
        Logger.Debug('No session for target %s: %s', [Target, E.Message])
      else
        Logger.Warn('Unhandled exception for target %s: %s (%s)',
          [Target, E.ClassName, E.Message]);
      {$ENDIF DARAJA_LOGGING}
    end;
  end;
end;

procedure TdjWebComponentContextHandler.Handle(const Target: string;
  Context: TdjServerContext; Request: TdjRequest; Response: TdjResponse);
begin
  if not ContextMatches(ToConnectorName(Context), Target) then
  begin
    Exit;
  end;

  DoHandle(Target, Context, Request, Response);
end;


end. /// \endcond

