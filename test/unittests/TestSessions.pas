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

unit TestSessions;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  HTTPTestCase,
  {$IFDEF FPC}testregistry{$ELSE}TestFramework{$ENDIF};

type
  TSessionTests = class(THTTPTestCase)
  published
    procedure TestCreateSession;

    // with web context -------------------------------------------------------
    procedure TestAutoCreateHandlerFirst;

    procedure TestAutoCreateContextFirst;

    // no web context ---------------------------------------------------------
    procedure TestAutoCreateNoContextHandlerFirst;

    // procedure TestAutoCreateNoContextConnectorFirst;

    // check POST has session -------------------------------------------------
    procedure TestPostHasSession;

    // session ID and cookie hardening ----------------------------------------
    procedure TestSessionIDIsLongRandomHex;
    procedure TestSessionCookieAttributesOnDemand;
    procedure TestSessionCookieAttributesAutoSessionContext;
    procedure TestSessionCookieAttributesIndyAutoStart;
    procedure TestSessionCookieSecureAndStrict;
    procedure TestSessionCookieHttpOnlyCanBeDisabled;

    // maximum number of sessions ---------------------------------------------
    procedure TestMaxSessionsDefaultIsUnlimited;
    procedure TestMaxSessionsList;
    procedure TestMaxSessionsConcurrent;
    procedure TestMaxSessionsAutoSessionContext;
    procedure TestMaxSessionsOnDemand;
    procedure TestMaxSessionsIndyAutoStart;
    procedure TestMaxSessionsErrorHandler;
    procedure TestNoSessionForUnknownPath;

  end;

implementation

uses
  djWebAppContext, djServerContext, djInterfaces, djWebComponent, djServer,
  djHandlerWrapper, djHTTPConnector, djHTTPServer, djTypes,
  IdHTTP, IdCustomHTTPServer,
  Dialogs, SysUtils, Classes;

{*
 * GET the URL and return the Set-Cookie header of the response ('' if none).
 *}
function GetSetCookie(const URL: string): string;
var
  HTTP: TIdHTTP;
begin
  HTTP := TIdHTTP.Create(nil);
  try
    HTTP.Get('http://127.0.0.1:8080' + URL);
    Result := HTTP.Response.RawHeaders.Values['Set-Cookie'];
  finally
    HTTP.Free;
  end;
end;

function IsLowerHex(const S: string): Boolean;
var
  I: Integer;
begin
  Result := S <> '';
  for I := 1 to Length(S) do
  begin
    if not CharInSet(S[I], ['0'..'9', 'a'..'f']) then
    begin
      Result := False;
      Exit;
    end;
  end;
end;

{*
 * The cookie value: the text between the first '=' and the first ';'.
 *}
function CookieValue(const SetCookie: string): string;
var
  P: Integer;
begin
  Result := Copy(SetCookie, Pos('=', SetCookie) + 1, MaxInt);
  P := Pos(';', Result);
  if P > 0 then
    Result := Copy(Result, 1, P - 1);
end;

{*
 * True if the Set-Cookie header has the attribute (case-insensitive), for
 * example 'HttpOnly' or 'SameSite=Lax'.
 *}
function HasAttribute(const SetCookie, Attribute: string): Boolean;
var
  Parts: TStrings;
  I: Integer;
begin
  Result := False;
  Parts := TStringList.Create;
  try
    Parts.Delimiter := ';';
    Parts.StrictDelimiter := True;
    Parts.DelimitedText := SetCookie;
    // skip the name=value pair
    for I := 1 to Parts.Count - 1 do
    begin
      if SameText(Trim(Parts[I]), Attribute) then
      begin
        Result := True;
        Exit;
      end;
    end;
  finally
    Parts.Free;
  end;
end;

type
  TExamplePage = class(TdjWebComponent)
  public
    procedure OnGet({%H-}Request: TdjRequest; Response: TdjResponse); override;
  end;

  TSessionDetector = class(TdjHandlerWrapper)
  public
    procedure Handle(const Target: string; Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse); override;
  end;

  TSessionComponent = class(TdjWebComponent)
  public
    procedure Service(Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse); override;
  end;

  TSessionPOSTComponent = class(TdjWebComponent)
  public
    procedure OnPost(Request: TdjRequest; Response: TdjResponse); override;
  end;

{ TExamplePage }

procedure TExamplePage.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText := 'example';
end;

{ TSessionDetector }

procedure TSessionDetector.Handle(const Target: string; Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse);
begin
  inherited; // required to get a session (in "with context" mode)

  if Assigned(Request.Session) then
  begin
    Response.ContentText := 'success';
  end else
  begin
    Response.ContentText := 'no session';
  end;

  Response.ResponseNo := 200;
end;

{ TSessionTests }

 procedure TSessionTests.TestAutoCreateHandlerFirst;
var
  Server: TdjServer;
  Handler: IHandler;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    // Handler
    Handler := TSessionDetector.Create;
    Server.AddHandler(Handler);

    // create component and register it
    Context := TdjWebAppContext.Create('session', True);
    Context.Add(TExamplePage, '/example');
    Server.Add(Context);

    Server.Start;

    CheckGETResponseEquals('success', '/session/example');

  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestAutoCreateContextFirst;
var
  Server: TdjServer;
  Handler: IHandler;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    // create component and register it
    Context := TdjWebAppContext.Create('session', True);
    Context.Add(TExamplePage, '/example');
    Server.Add(Context);

    // Handler
    Handler := TSessionDetector.Create;
    Server.AddHandler(Handler);

    Server.Start;

    CheckGETResponseEquals('success', '/session/example');

  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestAutoCreateNoContextHandlerFirst;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
begin
  Server := TdjServer.Create;
  try
    // add test handler first!
    // TODO support AutoStartSession when Handler is added after connector
    Server.AddHandler(TSessionDetector.Create);

    // add a configured connector TODO DOC not (Server)!
    Connector := TdjHTTPConnector.Create(Server.Handler);
    Connector.Host := '127.0.0.1';
    Connector.Port := 8080;
    Connector.HTTPServer.AutoStartSession := True;
    Server.AddConnector(Connector);

    Server.Start;

    CheckGETResponseEquals('success', '/test');

  finally
    Server.Free;
  end;
end;

(*
procedure TSessionTests.TestAutoCreateNoContextConnectorFirst;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
begin
  Server := TdjServer.Create;

  try
    // add a configured connector TODO DOC not (Server)!
    Connector := TdjHTTPConnector.Create(Server.Handler);
    Connector.Host := '127.0.0.1';
    Connector.Port := 80;
    Connector.HTTPServer.AutoStartSession := True;
    Server.AddConnector(Connector);

    // add test handler
    // TODO support AutoStartSession when Handler is added after connector
    Server.AddHandler(TSessionDetector.Create);

    Server.Start;

    CheckEquals('success', Get('/test'));

  finally
    Server.Free;
  end;

end;
*)

procedure TSessionTests.TestCreateSession;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    // create component and register it
    Context := TdjWebAppContext.Create('get');
    Context.Add(TSessionComponent, '/hello');

    Server.Add(Context);
    Server.Start;

    CheckGETResponseContains('200 OK', '/get/hello')

  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestPostHasSession;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    // create component and register it
    Context := TdjWebAppContext.Create('post', True);
    Context.Add(TSessionPOSTComponent, '/hello');

    Server.Add(Context);
    Server.Start;

    CheckPOSTResponseEquals('success', '/post/hello');

  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestSessionIDIsLongRandomHex;
var
  IDs: TStringList;
  ID: string;
  I: Integer;
begin
  // Indy's default IDs are 15 characters from Random, reseeded from the
  // clock on every call; Daraja's come from the OS CSPRNG (256 bits).
  IDs := TStringList.Create;
  try
    IDs.Sorted := True;
    IDs.Duplicates := dupError;
    for I := 1 to 1000 do
    begin
      ID := TdjHTTPSessionList.NewSessionID;
      CheckEquals(64, Length(ID), 'length');
      CheckTrue(IsLowerHex(ID), 'hex: ' + ID);
      IDs.Add(ID); // raises EStringListError on a duplicate
    end;
  finally
    IDs.Free;
  end;
end;

procedure TSessionTests.TestSessionCookieAttributesOnDemand;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
  SetCookie: string;
begin
  // a session created by GetSession in a web component
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('get');
    Context.Add(TSessionComponent, '/hello');
    Server.Add(Context);
    Server.Start;

    SetCookie := GetSetCookie('/get/hello');

    CheckTrue(IsLowerHex(CookieValue(SetCookie)), 'random hex ID: ' + SetCookie);
    CheckEquals(64, Length(CookieValue(SetCookie)), 'ID length: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'HttpOnly'), 'HttpOnly: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'SameSite=Lax'), 'SameSite: ' + SetCookie);
    CheckFalse(HasAttribute(SetCookie, 'Secure'), 'not Secure over HTTP: ' + SetCookie);
  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestSessionCookieAttributesAutoSessionContext;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
  SetCookie: string;
begin
  // a session started by a context created with Sessions = True
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('session', True);
    Context.Add(TExamplePage, '/example');
    Server.Add(Context);
    Server.Start;

    SetCookie := GetSetCookie('/session/example');

    CheckEquals(64, Length(CookieValue(SetCookie)), 'ID length: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'HttpOnly'), 'HttpOnly: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'SameSite=Lax'), 'SameSite: ' + SetCookie);
  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestSessionCookieAttributesIndyAutoStart;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
  SetCookie: string;
begin
  // a session that Indy starts itself, before Daraja sees the request
  Server := TdjServer.Create;
  try
    Server.AddHandler(TSessionDetector.Create);

    Connector := TdjHTTPConnector.Create(Server.Handler);
    Connector.Host := '127.0.0.1';
    Connector.Port := 8080;
    Connector.HTTPServer.AutoStartSession := True;
    Server.AddConnector(Connector);

    Server.Start;

    SetCookie := GetSetCookie('/test');

    CheckEquals(64, Length(CookieValue(SetCookie)), 'ID length: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'HttpOnly'), 'HttpOnly: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'SameSite=Lax'), 'SameSite: ' + SetCookie);
  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestSessionCookieSecureAndStrict;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
  Context: TdjWebAppContext;
  SetCookie: string;
begin
  // behind a TLS-terminating proxy the cookie must be Secure although the
  // request reaches Daraja over plain HTTP
  Server := TdjServer.Create;
  try
    Connector := TdjHTTPConnector.Create(Server.Handler);
    Connector.Host := '127.0.0.1';
    Connector.Port := 8080;
    Connector.HTTPServer.SessionCookieSecure := True;
    Connector.HTTPServer.SessionCookieSameSite := 'Strict';
    Server.AddConnector(Connector);

    Context := TdjWebAppContext.Create('get');
    Context.Add(TSessionComponent, '/hello');
    Server.Add(Context);
    Server.Start;

    SetCookie := GetSetCookie('/get/hello');

    CheckTrue(HasAttribute(SetCookie, 'Secure'), 'Secure: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'SameSite=Strict'), 'SameSite: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'HttpOnly'), 'HttpOnly: ' + SetCookie);
  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestSessionCookieHttpOnlyCanBeDisabled;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
  Context: TdjWebAppContext;
  SetCookie: string;
begin
  Server := TdjServer.Create;
  try
    Connector := TdjHTTPConnector.Create(Server.Handler);
    Connector.Host := '127.0.0.1';
    Connector.Port := 8080;
    Connector.HTTPServer.SessionCookieHttpOnly := False;
    Server.AddConnector(Connector);

    Context := TdjWebAppContext.Create('get');
    Context.Add(TSessionComponent, '/hello');
    Server.Add(Context);
    Server.Start;

    SetCookie := GetSetCookie('/get/hello');

    CheckFalse(HasAttribute(SetCookie, 'HttpOnly'), 'HttpOnly: ' + SetCookie);
    CheckTrue(HasAttribute(SetCookie, 'SameSite=Lax'), 'SameSite: ' + SetCookie);
  finally
    Server.Free;
  end;
end;

{ maximum number of sessions }

type
  // creates sessions in a list which has a limit
  TSessionCreator = class(TThread)
  private
    FList: TdjHTTPSessionList;
    FCreated: Integer;
    FRefused: Integer;
    FOther: string;
  protected
    procedure Execute; override;
  end;

  TSessionLimitErrorHandler = class(TdjHandlerWrapper)
  public
    procedure Handle(const Target: string; Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse); override;
  end;

procedure TSessionCreator.Execute;
var
  I: Integer;
begin
  for I := 1 to 100 do
  begin
    try
      FList.CreateUniqueSession('127.0.0.1');
      Inc(FCreated);
    except
      on EDarajaSessionLimitException do
        Inc(FRefused);
      on E: Exception do
        FOther := E.ClassName + ': ' + E.Message;
    end;
  end;
end;

procedure TSessionLimitErrorHandler.Handle(const Target: string;
  Context: TdjServerContext; Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText := Format('custom %d %s',
    [Context.LastErrorStatusCode, Context.LastErrorExceptionClass]);
end;

{*
 * GET the URL and return the status code, a space and the content. Sends no
 * cookie unless one is given.
 *}
function GetStatusAndContent(const URL: string; const Cookie: string = ''): string;
var
  HTTP: TIdHTTP;
begin
  HTTP := TIdHTTP.Create(nil);
  try
    HTTP.HTTPOptions := HTTP.HTTPOptions
      + [hoNoProtocolErrorException, hoWantProtocolErrorContent];
    if Cookie <> '' then
      HTTP.Request.CustomHeaders.Values['Cookie'] := Cookie;
    Result := HTTP.Get('http://127.0.0.1:8080' + URL);
    Result := IntToStr(HTTP.ResponseCode) + ' ' + Result;
  finally
    HTTP.Free;
  end;
end;

function NewConnector(Server: TdjServer; MaxSessions: Integer): TdjHTTPConnector;
begin
  Result := TdjHTTPConnector.Create(Server.Handler);
  Result.Host := '127.0.0.1';
  Result.Port := 8080;
  Result.HTTPServer.MaxSessions := MaxSessions;
  Server.AddConnector(Result);
end;

function SessionCount(Connector: TdjHTTPConnector): Integer;
var
  List: TIdHTTPDefaultSessionList;
begin
  List := Connector.HTTPServer.SessionList as TIdHTTPDefaultSessionList;
  Result := List.SessionList.LockList.Count;
  List.SessionList.UnlockList;
end;

procedure TSessionTests.TestMaxSessionsDefaultIsUnlimited;
var
  Server: TdjHTTPServer;
  List: TdjHTTPSessionList;
  I: Integer;
begin
  Server := TdjHTTPServer.Create;
  try
    CheckEquals(0, Server.MaxSessions, 'default');
    Server.MaxSessions := 5;
    List := Server.SessionList as TdjHTTPSessionList;
    CheckEquals(5, List.MaxSessions, 'limit of the list');
  finally
    Server.Free;
  end;

  List := TdjHTTPSessionList.Create(nil);
  try
    for I := 1 to 200 do
      CheckTrue(Assigned(List.CreateUniqueSession('127.0.0.1')));
  finally
    List.Free;
  end;
end;

procedure TSessionTests.TestMaxSessionsList;
var
  List: TdjHTTPSessionList;
  First: string;
  I: Integer;
  Refused: Boolean;
begin
  List := TdjHTTPSessionList.Create(nil);
  try
    List.MaxSessions := 3;
    First := List.CreateUniqueSession('127.0.0.1').SessionID;
    List.CreateUniqueSession('127.0.0.1');
    List.CreateUniqueSession('127.0.0.1');

    for I := 1 to 2 do
    begin
      Refused := False;
      try
        List.CreateUniqueSession('127.0.0.1');
      except
        on EDarajaSessionLimitException do
          Refused := True;
      end;
      CheckTrue(Refused, 'above the limit');
    end;
    CheckTrue(Assigned(List.GetSession(First, '127.0.0.1')), 'first session');

    // room for a new session
    List.MaxSessions := 4;
    CheckTrue(Assigned(List.CreateUniqueSession('127.0.0.1')), 'higher limit');
    List.Clear;
    CheckTrue(Assigned(List.CreateUniqueSession('127.0.0.1')), 'after Clear');
  finally
    List.Free;
  end;
end;

procedure TSessionTests.TestMaxSessionsConcurrent;
const
  THREADS = 8;
  LIMIT = 250;
var
  List: TdjHTTPSessionList;
  Creators: array[1..THREADS] of TSessionCreator;
  I, Created, Refused: Integer;
begin
  List := TdjHTTPSessionList.Create(nil);
  try
    List.MaxSessions := LIMIT;
    for I := 1 to THREADS do
    begin
      Creators[I] := TSessionCreator.Create(True);
      Creators[I].FList := List;
    end;
    for I := 1 to THREADS do
      {$IFDEF FPC}Creators[I].Start;{$ELSE}Creators[I].Resume;{$ENDIF}

    Created := 0;
    Refused := 0;
    for I := 1 to THREADS do
    begin
      Creators[I].WaitFor;
      Inc(Created, Creators[I].FCreated);
      Inc(Refused, Creators[I].FRefused);
    end;
    for I := 1 to THREADS do
    begin
      CheckEquals('', Creators[I].FOther, 'other exception');
      Creators[I].Free;
    end;

    CheckEquals(LIMIT, Created, 'created');
    CheckEquals(THREADS * 100 - LIMIT, Refused, 'refused');
  finally
    List.Free;
  end;
end;

procedure TSessionTests.TestMaxSessionsAutoSessionContext;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
  Context: TdjWebAppContext;
  SetCookie: string;
  Content: string;
begin
  Server := TdjServer.Create;
  try
    Connector := NewConnector(Server, 2);
    Context := TdjWebAppContext.Create('session', True);
    Context.Add(TExamplePage, '/example');
    Server.Add(Context);
    Context := TdjWebAppContext.Create('nosession');
    Context.Add(TExamplePage, '/example');
    Server.Add(Context);
    Server.Start;

    SetCookie := GetSetCookie('/session/example');
    CheckEquals('200 example', GetStatusAndContent('/session/example'));

    Content := GetStatusAndContent('/session/example');
    CheckEquals('503 ', Copy(Content, 1, 4), Content);
    CheckTrue(Pos('503 Service Unavailable', Content) > 0, Content);
    CheckEquals(2, SessionCount(Connector), 'sessions');

    // not affected
    CheckEquals('200 example', GetStatusAndContent('/session/example',
      Copy(SetCookie, 1, Pos(';', SetCookie) - 1)), 'existing session');
    CheckEquals('200 example', GetStatusAndContent('/nosession/example'),
      'context without sessions');
  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestMaxSessionsOnDemand;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  // GetSession in a web component
  Server := TdjServer.Create;
  try
    NewConnector(Server, 1);
    Context := TdjWebAppContext.Create('get');
    Context.Add(TSessionComponent, '/hello');
    Server.Add(Context);
    Server.Start;

    CheckEquals('200 ', Copy(GetStatusAndContent('/get/hello'), 1, 4));
    CheckEquals('503 ', Copy(GetStatusAndContent('/get/hello'), 1, 4));
  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestMaxSessionsIndyAutoStart;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
  Content: string;
begin
  // Indy starts the session, before Daraja sees the request
  Server := TdjServer.Create;
  try
    Server.AddHandler(TSessionDetector.Create);
    Connector := NewConnector(Server, 1);
    Connector.HTTPServer.AutoStartSession := True;
    Server.Start;

    CheckEquals('200 success', GetStatusAndContent('/test'));
    Content := GetStatusAndContent('/test');
    CheckEquals('503 ', Copy(Content, 1, 4), Content);
    CheckTrue(Pos('503 Service Unavailable', Content) > 0, Content);
  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestMaxSessionsErrorHandler;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    NewConnector(Server, 1);
    Context := TdjWebAppContext.Create('session', True);
    Context.Add(TExamplePage, '/example');
    Context.ErrorHandler := TSessionLimitErrorHandler.Create;
    Server.Add(Context);
    Server.Start;

    CheckEquals('200 example', GetStatusAndContent('/session/example'));
    CheckEquals('503 custom 503 EDarajaSessionLimitException',
      GetStatusAndContent('/session/example'));
  finally
    Server.Free;
  end;
end;

procedure TSessionTests.TestNoSessionForUnknownPath;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    Connector := NewConnector(Server, 0);
    Context := TdjWebAppContext.Create('session', True);
    Context.Add(TExamplePage, '/example');
    Server.Add(Context);
    Server.Start;

    CheckEquals('404 ', Copy(GetStatusAndContent('/session/unknown'), 1, 4));
    CheckEquals(0, SessionCount(Connector), 'unknown path');
    CheckEquals('200 example', GetStatusAndContent('/session/example'));
    CheckEquals(1, SessionCount(Connector), 'known path');
  finally
    Server.Free;
  end;
end;

{ TSessionComponent }

procedure TSessionComponent.Service(Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse);
begin
  Assert(not Assigned(Request.Session));

  GetSession(Context, Request, Response);

  Assert(Assigned(Request.Session));

  Config.GetContext.Log('SessionID: ' + Request.Session.SessionID);
end;

{ TSessionPOSTComponent }

procedure TSessionPOSTComponent.OnPost(Request: TdjRequest; Response: TdjResponse);
begin
  if Assigned(Request.Session) then
  begin
    Response.ContentText := 'success';
  end else
  begin
    Response.ContentText := 'no session';
  end;

  Response.ResponseNo := 200;
end;

end.
