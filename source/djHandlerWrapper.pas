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

unit djHandlerWrapper;

interface

uses
  djAbstractHandlerContainer, djServerContext, djInterfaces,
  {$IFDEF DARAJA_LOGGING}
  djLogAPI, djLoggerFactory,
  {$ENDIF DARAJA_LOGGING}
  djTypes,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdCustomHTTPServer;
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}

type
  { TdjHandlerWrapper }

  {*
   * A HandlerWrapper acts as a IHandler but delegates the handle method
   * and life cycle events to a delegate.
   * This is primarily used to implement the Decorator pattern.
   *}
  TdjHandlerWrapper = class(TdjAbstractHandlerContainer)
  strict private
    {$IFDEF DARAJA_LOGGING}
    Logger: ILogger;
    {$ENDIF DARAJA_LOGGING}
    FHandler: IHandler;
    // getter / setter
    function GetHandler: IHandler;
    procedure SetHandler(const Value: IHandler);
  protected
    {*
     * Get a HTTP session.
     *}
    function GetSession(Context: TdjServerContext; Request: TdjRequest;
      Response: TdjResponse; const Create: Boolean): TIdHTTPSession;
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
  public
    // IHandlerContainer interface
    {*
     * Add a handler to the container.
     * This implementation of AddHandler calls SetHandler with the passed
     * handler. If this HandlerWrapper had a previous wrapped handler, then
     * it is passed to a call to AddHandler on the passed handler.
     *
     * @param Handler the handler to be added
     *}
    procedure AddHandler(const Handler: IHandler); override;
    procedure RemoveHandler(const Handler: IHandler); override;
  public
    constructor Create; override;

    // properties
    property Handler: IHandler read GetHandler write SetHandler;
  end;

implementation /// \cond

uses
  djHTTPServer,
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdCustomTCPServer,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  SysUtils;

{ TdjHandlerWrapper }

// getter / setter

function TdjHandlerWrapper.GetHandler: IHandler;
begin
  Result := FHandler;
end;

function TdjHandlerWrapper.GetSession(Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse;
  const Create: Boolean): TIdHTTPSession;
var
  C: TIdServerContext;
  S: TIdCustomHTTPServer;
begin
  Result := Request.Session;

  if not Assigned(Result) and Create then
  begin
    C := Context as TIdServerContext;
    S := C.Server as TIdCustomHTTPServer;

    if S is TdjHTTPServer then
    begin
      // also sets the session cookie attributes (HttpOnly, SameSite, Secure)
      Result := TdjHTTPServer(S).CreateSession(Context, Response, Request);
    end
    else
    begin
      Result := S.CreateSession(Context, Response, Request);
    end;

    {$IFDEF DARAJA_LOGGING}
    Logger.Trace('New session created.');
    {$ENDIF DARAJA_LOGGING}
  end;
end;

procedure TdjHandlerWrapper.SetHandler(const Value: IHandler);
begin
  FHandler := Value;
end;

// IHandlerContainer

procedure TdjHandlerWrapper.AddHandler(const Handler: IHandler);
var
  Old: IHandler;
  C: IHandlerContainer;
begin
  Old := FHandler;

  if Assigned(Old) then
  begin
    Supports(Handler, IHandlerContainer, C);
    if not Assigned(C) then
    begin
     raise Exception.Create('Can not add handler');
    end;
  end;

  SetHandler(Handler);

  if Assigned(C) then
  begin
    C.AddHandler(Old);
  end;
end;

procedure TdjHandlerWrapper.RemoveHandler(const Handler: IHandler);
var
  C: IHandlerContainer;
begin
  if not Assigned(FHandler) then
  begin
    raise Exception.Create('Can not remove handler');
  end;

  if Handler = FHandler then
  begin
    SetHandler(nil);
  end
  else if Supports(FHandler, IHandlerContainer, C) then
  begin
    // the wrapped handler is a container: delegate inward
    C.RemoveHandler(Handler);
  end
  else
  begin
    raise Exception.Create('Can not remove handler');
  end;
end;

// IHandler

procedure TdjHandlerWrapper.Handle(const Target: string; Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse);
begin
  if (Assigned(Handler)) and Handler.IsStarted then
  begin
    Handler.Handle(Target, Context, Request, Response);
  end;
end;

constructor TdjHandlerWrapper.Create;
begin
  inherited Create;

  // logging -----------------------------------------------------------------
  {$IFDEF DARAJA_LOGGING}
  Logger := TdjLoggerFactory.GetLogger(TdjHandlerWrapper);
  {$ENDIF DARAJA_LOGGING}
end;

procedure TdjHandlerWrapper.DoStart;
begin
  if Assigned(FHandler) then
  begin
    FHandler.Start;
  end;

  inherited;
end;

procedure TdjHandlerWrapper.DoStop;
begin
  inherited;

  if Assigned(Handler) then
  begin
    Handler.Stop;
  end;
end;

end. /// \endcond

