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

unit djContextHandler;

interface



uses
  djInterfaces, djServerContext, djContextConfig, djHandlerWrapper,
  {$IFDEF DARAJA_LOGGING}
  djLogAPI, djLoggerFactory,
  {$ENDIF DARAJA_LOGGING}
  djTypes,
  Classes;

const
  ROOT_CONTEXT = '';
  WEBAPPS = 'webapps';

type
  { TdjContext }

  {*
   * Handles requests within a specific context path.
   * Manages initialization parameters and context configuration.
   * @implements IContext
   * @implements IWriteableConfig
   *}
  TdjContext = class(TInterfacedObject, IContext, IWriteableConfig)
  strict private
    {$IFDEF DARAJA_LOGGING}
    ContextLogger: ILogger;
    {$ENDIF DARAJA_LOGGING}
    FConfig: IContextConfig;
    FContextPath: string;

    {*
     * a-z A-Z 0-9 . - _ ~ ! $ & ' ( ) * + , ; = : @
     * and percent-encoded characters
     *}
    procedure ValidateContextPath(const ContextPath: string);
  protected
    // IWriteableConfig interface
    procedure Add(const Key: string; const Value: string);
    procedure SetContext(const Context: IContext);
    procedure SetName(const AName: string);
  protected
    // IContext interface
    function GetContextConfig: IContextConfig;
    function GetContextPath: string;
    function GetInitParameter(const Key: string): string;
    function GetInitParameterNames: TdjStringArray;
    procedure Log(const Msg: string);
  public
    {*
     * Initializes a new context with the specified path.
     *
     * @param ContextPath The path for this context.
     * @throws EDarajaConfigException If the context path contains invalid characters.
     *}
    constructor Create(const ContextPath: string);
  end;

  { TdjContextHandler }

  {*
   * Context handler.
   *}
  TdjContextHandler = class(TdjHandlerWrapper)
  strict private
    {$IFDEF DARAJA_LOGGING}
    Logger: ILogger;
    {$ENDIF DARAJA_LOGGING}
    FContext: IContext;
    FConnectorNames: TStrings;
    FErrorHandler: IHandler;
    function GetContextPath: string;
    procedure SetErrorHandler(const Value: IHandler);
  protected
    // TdjLifeCycle overrides
    {*
     * Start the handler.
     * @sa TdjLifeCycle
     *}
    procedure DoStart; override;
    {*
     * Stop the handler.
     * @sa TdjLifeCycle
     *}
    procedure DoStop; override;
  protected
    // IHandler interface
    procedure Handle(const Target: string; Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse); override;
  protected
    {*
     * Check if the Document matches this context.
     *
     * A named context matches both its bare path (no trailing slash, e.g.
     * "/app" for a context registered as "app") and any path below it
     * ("/app/...") -- the same exact-match-or-prefix-plus-slash rule used
     * by the Servlet spec for request path matching, and already mirrored
     * by TdjPathMap for "/foo/*" patterns matching bare "/foo". See #544.
     *
     * The target is normalized with TdjPathMap.Normalize before matching,
     * so `.` and `..` segments, repeated slashes and `;` path parameters
     * cannot make a request select a context it does not address.
     *
     * @param ConnectorName the connector name (like 'host:port'
     * @param Target the target URL document
     *
     * @return True if the context matches the connector name and target URL document
     *}
    function ContextMatches(const ConnectorName, Target: string): Boolean;

    {*
     * Creates connector name in the form 'host:port'
     *
     * @returns connector name
     *}
    function ToConnectorName(Context: TdjServerContext): string;
  public
    {*
     * Create a ContextHandler.
     *}
    constructor Create(const ContextPath: string); reintroduce;
    {*
     * Destructor.
     *}
    destructor Destroy; override;

    {*
     * The internal IContext field.
     *}
    function GetCurrentContext: IContext;

    {*
     * Set initialization parameter.
     *
     * @param Key init parameter name (case-sensitive)
     * @param Value init parameter value
     * @throws EDarajaConfigException if the key is already set
     *}
    procedure SetInitParameter(const Key: string; const Value: string);

    // properties
    property ConnectorNames: TStrings read FConnectorNames;
    property ContextPath: string read GetContextPath;

    {*
     * Optional handler invoked, in place of the framework's default generic
     * 500 response, when a Web Component or Web Filter registered in this
     * context raises an unhandled exception.
     *
     * The handler receives the same (Target, Context, Request, Response) as
     * any other IHandler; before it is called, Context (a TdjServerContext)
     * carries LastErrorStatusCode/LastErrorExceptionClass/
     * LastErrorExceptionMessage describing the failure, so the handler can
     * tailor its response. It is fully responsible for the response --
     * Response.ResponseNo already defaults to 500, but the handler may
     * change it.
     *
     * If the handler itself raises, or none is set, the framework's default
     * generic 500 response (introduced in #520/#523) is used instead.
     *
     * @sa TdjServerContext.LastErrorStatusCode
     *}
    property ErrorHandler: IHandler read FErrorHandler write SetErrorHandler;
  end;

implementation /// \cond

uses
  djPathMap,
  SysUtils;

{ TdjContext }

constructor TdjContext.Create(const ContextPath: string);
begin
  inherited Create;

  // logging -----------------------------------------------------------------
  {$IFDEF DARAJA_LOGGING}
  ContextLogger := TdjLoggerFactory.GetLogger(ContextPath);
  {$ENDIF DARAJA_LOGGING}

  ValidateContextPath(ContextPath);

  // FConfig must exist before the first GetContextConfig / Add call, which run
  // at configuration time (adding a component or an init parameter). A context
  // has no separate init step, so the constructor is the only place for this.
  FConfig := TdjContextConfig.Create;
  FContextPath := ContextPath;
end;

function TdjContext.GetContextConfig: IContextConfig;
begin
  Result := FConfig;
end;

function TdjContext.GetContextPath: string;
begin
  Result := FContextPath;
end;

function TdjContext.GetInitParameter(const Key: string): string;
begin
  Result := FConfig.GetInitParameter(Key);
end;

function TdjContext.GetInitParameterNames: TdjStringArray;
begin
  Result := FConfig.GetInitParameterNames;
end;

procedure TdjContext.ValidateContextPath(const ContextPath: string);
var
  Ch: Char;
begin
  // '/' and '\' are not in the whitelist below, so the case statement rejects
  // them with EDarajaConfigException like any other invalid character.
  for Ch in ContextPath do
  begin
    case Ch of
      'a'..'z': ;
      'A'..'Z': ;
      '0'..'9': ;
      '.': ;
      '-': ;
      '_': ;
      '~': ;
      '!': ;
      '$': ;
      '&': ;
      '''': ;
      '(': ;
      ')': ;
      '*': ;
      '+': ;
      ',': ;
      ';': ;
      '=': ;
      ':': ;
      '@': ;
      '%': ;
    else
      raise EDarajaConfigException.CreateFmt('Invalid context name "%s"',
        [ContextPath]);
    end;
  end;
end;

procedure TdjContext.Add(const Key, Value: string);
begin
  (GetContextConfig as IWriteableConfig).Add(Key, Value);
end;

procedure TdjContext.SetContext(const Context: IContext);
begin
  // do nothing, we are in the context
end;

procedure TdjContext.SetName(const AName: string);
begin
  // do nothing, a context has no filter name
end;

procedure TdjContext.Log(const Msg: string);
begin
  {$IFDEF DARAJA_LOGGING}
  ContextLogger.Info(Msg);
  {$ELSE}
  if System.IsConsole then
  begin
    WriteLn(Msg);
  end;
  {$ENDIF DARAJA_LOGGING}
end;

{ TdjContextHandler }

constructor TdjContextHandler.Create(const ContextPath: string);
begin
  inherited Create;

  // logging -----------------------------------------------------------------
  {$IFDEF DARAJA_LOGGING}
  Logger := TdjLoggerFactory.GetLogger(TdjContextHandler);
  {$ENDIF DARAJA_LOGGING}

  FContext := TdjContext.Create(ContextPath);
  FConnectorNames := TStringList.Create;
end;

destructor TdjContextHandler.Destroy;
begin
  FConnectorNames.Free;

  inherited;
end;

function TdjContextHandler.GetContextPath: string;
begin
  Result := GetCurrentContext.GetContextPath;
end;

function TdjContextHandler.GetCurrentContext: IContext;
begin
  Assert(FContext <> nil);
  Result := FContext;
end;

function TdjContextHandler.ToConnectorName(Context: TdjServerContext): string;
begin
  Result := Context.Binding.IP + ':' + IntToStr(Context.Binding.Port);
end;

function TdjContextHandler.ContextMatches(const ConnectorName, Target: string): Boolean;
var
  NormalizedTarget: string;
  PathInContext: string;
begin
  if TdjPathMap.Normalize(Target, NormalizedTarget) then
  begin
    // Pick the context from the normalized target, the same path the web
    // component handler later strips the context from. Matching the raw
    // target let '/admin/../other/x' select the 'admin' context although
    // it addresses '/other/x', bypassing the filters of 'admin'.
    Result := TdjPathMap.GetPathInContext(NormalizedTarget, ContextPath,
      PathInContext);
  end
  else
  begin
    // Not valid path input (raw control character): match the raw target,
    // so that the context it names can reject it with 400 Bad Request.
    Result := (Pos('/' + ContextPath + '/', Target) = 1)
      or (Target = '/' + ContextPath)
      or ((ContextPath = ROOT_CONTEXT) and (Pos('/', Target) = 1));
  end;

  if Result and (ConnectorNames.Count > 0) then
  begin
    Result := ConnectorNames.IndexOf(ConnectorName) > -1;
  end;
end;

procedure TdjContextHandler.SetErrorHandler(const Value: IHandler);
begin
  FErrorHandler := Value;

  if Started then
  begin
    FErrorHandler.Start;
  end;
end;

procedure TdjContextHandler.SetInitParameter(const Key, Value: string);
begin
  CheckNotStarted;
  (FContext as IWriteableConfig).Add(Key, Value);
end;

procedure TdjContextHandler.DoStart;
begin
  inherited;

  // SetErrorHandler only starts it if the context is already running; the
  // normal configure-then-start order (ErrorHandler set before Start) would
  // otherwise leave it never started.
  if Assigned(FErrorHandler) then
  begin
    FErrorHandler.Start;
  end;

  {$IFDEF DARAJA_LOGGING}
  Logger.Info('Starting context %s', [ContextPath]);
  {$ENDIF DARAJA_LOGGING}
end;

procedure TdjContextHandler.DoStop;
begin
  {$IFDEF DARAJA_LOGGING}
  Logger.Info('Stopping context %s', [ContextPath]);
  {$ENDIF DARAJA_LOGGING}

  if Assigned(FErrorHandler) then
  begin
    FErrorHandler.Stop;
  end;

  inherited;
end;

procedure TdjContextHandler.Handle(const Target: string; Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse);
begin
  {$IFDEF DARAJA_LOGGING}
  Logger.Trace('Handle %s', [Target]);
  {$ENDIF DARAJA_LOGGING}
end;

end. /// \endcond

