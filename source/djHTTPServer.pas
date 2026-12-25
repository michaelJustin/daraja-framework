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

unit djHTTPServer;

interface



uses
  {$IFDEF DARAJA_LOGGING}
  djLogAPI, djLoggerFactory,
  {$ENDIF DARAJA_LOGGING}
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdCustomHTTPServer, IdCustomTCPServer, IdIOHandler, IdContext,
  IdHeaderList, IdGlobal,
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}
  SysUtils, Classes;

const
  DEFAULT_SESSION_TIMEOUT = 10 * 60 * 1000;

  {*
   * Default SameSite attribute of the session cookie.
   *}
  DEFAULT_SESSION_COOKIE_SAMESITE = 'Lax';

type
  { TdjHTTPSessionList }

  {*
   * Session list that creates session IDs from the operating system's
   * cryptographically secure random number generator.
   *
   * Indy's default session list builds its IDs with Random after calling
   * Randomize, which seeds the generator from the clock on every call, so
   * the IDs can be guessed by anyone who knows roughly when a session was
   * created.
   *
   * The number of sessions can be limited with MaxSessions.
   *}
  TdjHTTPSessionList = class(TIdHTTPDefaultSessionList)
  strict private
    FMaxSessions: Integer;
    {$IFDEF DARAJA_LOGGING}
    // time of the last warning, protected by the lock of the list
    FWarned: Boolean;
    FWarnedAt: TIdTicks;
    {$ENDIF DARAJA_LOGGING}
  public
    {*
     * Returns a new session ID: 32 random bytes (256 bits) from the
     * operating system (RtlGenRandom on Windows, /dev/urandom elsewhere),
     * as 64 lower-case hexadecimal characters.
     *
     * @throws Exception if the operating system cannot provide random bytes
     *}
    class function NewSessionID: string;

    {*
     * Creates a session with a new ID.
     *
     * @param RemoteIP the IP address of the client
     * @return the session
     * @throws EDarajaSessionLimitException if the list already has MaxSessions
     *         sessions
     *}
    function CreateUniqueSession(const RemoteIP: string): TIdHTTPSession; override;

    {*
     * Maximum number of sessions. The default is 0, which means no limit.
     * CreateUniqueSession checks it; CreateSession, which gets the session ID
     * from the caller, does not.
     *}
    property MaxSessions: Integer read FMaxSessions write FMaxSessions;
  end;

  { TdjHTTPServer }

  {*
   * HTTP Server.
   *
   * Inherits from Indy HTTP Server.
   *}
  TdjHTTPServer = class(TIdCustomHTTPServer)
  strict private
    {$IFDEF DARAJA_LOGGING}
    Logger: ILogger;
    {$ENDIF DARAJA_LOGGING}
    FSessionCookieHttpOnly: Boolean;
    FSessionCookieSameSite: string;
    FSessionCookieSecure: Boolean;
    // Exceptions
    procedure MyOnException(AContext: TIdContext; AException: Exception);
    procedure MyOnListenException(AThread: TIdListenerThread; AException: Exception);
    // Sessions
    procedure MySessionStart(Sender: TIdHTTPSession);
    procedure MySessionEnd(Sender: TIdHTTPSession);
    function GetMaxSessions: Integer;
    procedure SetMaxSessions(const Value: Integer);
  protected
    {*
     * Answers a request with 503 if Indy could not start a session for it
     * (AutoStartSession), because the server has MaxSessions sessions.
     *}
    procedure DoCommandError(AContext: TIdContext;
      ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo;
      AException: Exception); override;

    {*
     * If the server has a connection limit (MaxConnections) set,
     * and a new request exceeds this limit, log as a warning message.
     *}
    procedure DoMaxConnectionsExceeded(AIOHandler: TIdIOHandler); override;

    {*
     * Blocks a request if the length of its body is ambiguous, before the
     * body is read. Other requests are passed to OnHeadersAvailable.
     *}
    function DoHeadersAvailable(ASender: TIdContext; const AUri: string;
      AHeaders: TIdHeaderList): Boolean; override;

    {*
     * Answers a request with 400 if the length of its body is ambiguous. For
     * other blocked requests, OnHeadersBlocked sets the response.
     *}
    procedure DoHeadersBlocked(ASender: TIdContext; AHeaders: TIdHeaderList;
      var VResponseNo: Integer; var VResponseText, VContentText: string); override;

  public
    {*
     * Create a HTTP Server.
     *}
    constructor Create;

    {*
     * Creates a HTTP session and its session cookie.
     *
     * Hides TIdCustomHTTPServer.CreateSession: after Indy has added the
     * session cookie to the response, sets its HttpOnly, SameSite and Secure
     * attributes as configured by SessionCookieHttpOnly,
     * SessionCookieSameSite and SessionCookieSecure. Daraja's GetSession
     * methods call this method.
     *
     * @throws EDarajaSessionLimitException if the server already has
     *         MaxSessions sessions
     *}
    function CreateSession(AContext: TIdContext;
      HTTPResponse: TIdHTTPResponseInfo;
      HTTPRequest: TIdHTTPRequestInfo): TIdHTTPSession; reintroduce;

    {*
     * Sets the HttpOnly, SameSite and Secure attributes of a session cookie
     * in the response, as configured by SessionCookieHttpOnly,
     * SessionCookieSameSite and SessionCookieSecure. Does nothing if the
     * response has no session cookie.
     *
     * CreateSession calls it, and so does TdjHTTPConnector before it
     * dispatches a request, which covers the cookie of a session that Indy
     * started itself (AutoStartSession).
     *}
    procedure HardenSessionCookie(AContext: TIdContext;
      HTTPResponse: TIdHTTPResponseInfo);

    {*
     * Handler for HTTP requests.
     *}
    property OnCommandGet;

    {*
     * Maximum number of sessions. The default is 0, which means no limit.
     *
     * While the server has this number of sessions, a request which needs a
     * new session is answered with 503, and a warning is logged at most once
     * per minute. Existing sessions are not affected. New sessions can be
     * created again when others have expired (SessionTimeOut).
     *
     * Sessions which an OnCreateSession event handler creates are not limited.
     *
     * @throws EDarajaConfigException if SessionList has been replaced with a
     *         list which is not a TdjHTTPSessionList
     *}
    property MaxSessions: Integer read GetMaxSessions write SetMaxSessions;

    {*
     * If True (the default), the session cookie has the HttpOnly attribute,
     * so scripts in the page cannot read it.
     *}
    property SessionCookieHttpOnly: Boolean
      read FSessionCookieHttpOnly write FSessionCookieHttpOnly;

    {*
     * The SameSite attribute of the session cookie: 'Lax' (the default),
     * 'Strict', or 'None'.
     *
     * Browsers reject 'None' unless the cookie is also Secure, so Indy
     * leaves the attribute out for a 'None' cookie that is not Secure.
     *}
    property SessionCookieSameSite: string
      read FSessionCookieSameSite write FSessionCookieSameSite;

    {*
     * If True, the session cookie always has the Secure attribute, so the
     * browser sends it only over HTTPS. Set it when the server runs behind
     * a proxy that terminates TLS.
     *
     * If False (the default), the session cookie is Secure only when the
     * request that created it came in over TLS.
     *}
    property SessionCookieSecure: Boolean
      read FSessionCookieSecure write FSessionCookieSecure;
  end;

implementation /// \cond

uses
  djServerContext, djHTTPConstants, djErrorResponse, djTypes,
  {$IFDEF MSWINDOWS}
  Windows,
  {$ENDIF MSWINDOWS}
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdException, IdExceptionCore, IdCookie, IdSSL;
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}

{$WARNINGS ON}

const
  SESSION_ID_BYTES = 32;
  {$IFDEF DARAJA_LOGGING}
  SESSION_WARNING_INTERVAL = 60 * 1000;
  {$ENDIF DARAJA_LOGGING}

// Not directly after $WARNINGS ON, which FPC only applies after the next
// declaration.
{$IF (gsIdVersionMajor < 10)
  or ((gsIdVersionMajor = 10) and (gsIdVersionMinor < 6))
  or ((gsIdVersionMajor = 10) and (gsIdVersionMinor = 6)
    and (gsIdVersionRelease < 3))
  or ((gsIdVersionMajor = 10) and (gsIdVersionMinor = 6)
    and (gsIdVersionRelease = 3) and (gsIdVersionBuild < 15))}
  {$MESSAGE WARN 'Indy 10.6.3.15 or newer is recommended'}
{$IFEND}

{$IFDEF MSWINDOWS}
// RtlGenRandom, exported by advapi32 as SystemFunction036 (Windows XP and
// later): the CSPRNG behind CryptGenRandom, without a provider handle.
function RtlGenRandom(RandomBuffer: Pointer; RandomBufferLength: ULONG): BOOLEAN;
  stdcall; external 'advapi32.dll' name 'SystemFunction036';
{$ENDIF MSWINDOWS}

procedure GetSecureRandomBytes(var Buffer; Count: Integer);
{$IFNDEF MSWINDOWS}
var
  Stream: TFileStream;
{$ENDIF MSWINDOWS}
begin
  {$IFDEF MSWINDOWS}
  if not RtlGenRandom(@Buffer, Count) then
  begin
    raise Exception.Create('RtlGenRandom failed');
  end;
  {$ELSE}
  Stream := TFileStream.Create('/dev/urandom', fmOpenRead or fmShareDenyNone);
  try
    Stream.ReadBuffer(Buffer, Count);
  finally
    Stream.Free;
  end;
  {$ENDIF MSWINDOWS}
end;

{ TdjHTTPSessionList }

class function TdjHTTPSessionList.NewSessionID: string;
const
  HexDigits: array[0..15] of Char = '0123456789abcdef';
var
  Bytes: array[0..SESSION_ID_BYTES - 1] of Byte;
  I: Integer;
begin
  GetSecureRandomBytes(Bytes, SizeOf(Bytes));
  SetLength(Result, 2 * SizeOf(Bytes));
  for I := 0 to High(Bytes) do
  begin
    Result[2 * I + 1] := HexDigits[Bytes[I] shr 4];
    Result[2 * I + 2] := HexDigits[Bytes[I] and $0F];
  end;
end;

function TdjHTTPSessionList.CreateUniqueSession(
  const RemoteIP: string): TIdHTTPSession;
var
  SessionID: string;
  Limit: Integer;
  Count: Integer;
  {$IFDEF DARAJA_LOGGING}
  Warn: Boolean;
  {$ENDIF DARAJA_LOGGING}
begin
  Result := nil;
  {$IFDEF DARAJA_LOGGING}
  Warn := False;
  {$ENDIF DARAJA_LOGGING}

  Limit := MaxSessions;
  if Limit <= 0 then
  begin
    Limit := MaxInt;
  end;

  // one lock for the check and the creation, or concurrent requests could
  // exceed the limit
  Count := SessionList.LockList.Count;
  try
    if Count < Limit then
    begin
      // a collision of 256-bit random IDs is not going to happen, but checking
      // costs little and keeps Indy's contract
      repeat
        SessionID := NewSessionID;
      until GetSession(SessionID, RemoteIP) = nil;

      Result := CreateSession(RemoteIP, SessionID);
    end;

    {$IFDEF DARAJA_LOGGING}
    if (Result = nil) and (not FWarned
      or (GetElapsedTicks(FWarnedAt) >= SESSION_WARNING_INTERVAL)) then
    begin
      Warn := True;
      FWarned := True;
      FWarnedAt := Ticks64;
    end;
    {$ENDIF DARAJA_LOGGING}
  finally
    SessionList.UnlockList;
  end;

  if Result = nil then
  begin
    // A client can cause this with every request, so it is not logged each
    // time.
    {$IFDEF DARAJA_LOGGING}
    if Warn then
    begin
      TdjLoggerFactory.GetLogger(TdjHTTPSessionList).Warn(
        'MaxSessions (%d) reached, new sessions are refused', [Limit]);
    end;
    {$ENDIF DARAJA_LOGGING}

    raise EDarajaSessionLimitException.CreateFmt(
      'The maximum number of sessions (%d) has been reached', [Limit]);
  end;
end;

{ TdjHTTPServer }

constructor TdjHTTPServer.Create;
begin
  inherited Create;

  // logging -----------------------------------------------------------------
  {$IFDEF DARAJA_LOGGING}
  Logger := TdjLoggerFactory.GetLogger(TdjHTTPServer);
  {$ENDIF DARAJA_LOGGING}

  {$IFDEF DARAJA_LOGGING}
  Logger.Info('Indy version: %s', [GetIndyVersion]);
  {$ENDIF DARAJA_LOGGING}

  // use HTTP 1.1 keep-alive by default
  KeepAlive := True;

  // session management
  // workaround for AV on port already open
  SessionList := TdjHTTPSessionList.Create(Self);
  SessionState := True;
  SessionTimeOut := DEFAULT_SESSION_TIMEOUT; // 10 minutes

  FSessionCookieHttpOnly := True;
  FSessionCookieSameSite := DEFAULT_SESSION_COOKIE_SAMESITE;
  FSessionCookieSecure := False;

  {$IFDEF DARAJA_LOGGING}
  Logger.Trace('On-demand HTTP sessions enabled.');
  {$ENDIF DARAJA_LOGGING}

  OnException := MyOnException;
  OnListenException:= MyOnListenException;

  OnSessionStart := MySessionStart;
  OnSessionEnd := MySessionEnd;

  // register context class
  ContextClass := TdjServerContext;
end;

procedure TdjHTTPServer.MyOnException(AContext: TIdContext;
  AException: Exception);
begin
  if AException is EIdSilentException then Exit;
  if AException is EIdNotConnected then Exit;

  {$IFDEF DARAJA_LOGGING}
  // A client sending a malformed request line, or dribbling/never finishing
  // one (Slowloris-style), is expected adversarial input, not a server-side
  // fault. Logging it at Warn costs nothing to trigger and scales with
  // however many malformed requests an attacker cares to send -- a
  // disk-space / log-pipeline DoS vector. Keep Warn for exceptions that
  // indicate an actual problem on our side.
  if (AException is EIdHTTPErrorParsingCommand) or (AException is EIdReadTimeout) then
  begin
    Logger.Debug('%s (OnException): %s %s',
      [ClassName, AException.ClassName, AException.Message]);
    Exit;
  end;

  Logger.Warn('%s (OnException): %s %s',
    [ClassName, AException.ClassName, AException.Message]);
  {$ENDIF DARAJA_LOGGING}
end;

procedure TdjHTTPServer.MyOnListenException(AThread: TIdListenerThread;
  AException: Exception);
begin
  {$IFDEF DARAJA_LOGGING}
  Logger.Warn('%s (OnListenException): %s %s',
    [ClassName, AException.ClassName, AException.Message]);
  {$ENDIF DARAJA_LOGGING}
end;

procedure TdjHTTPServer.MySessionStart(Sender: TIdHTTPSession);
begin
end;

procedure TdjHTTPServer.MySessionEnd(Sender: TIdHTTPSession);
begin
end;

function TdjHTTPServer.CreateSession(AContext: TIdContext;
  HTTPResponse: TIdHTTPResponseInfo;
  HTTPRequest: TIdHTTPRequestInfo): TIdHTTPSession;
begin
  Result := inherited CreateSession(AContext, HTTPResponse, HTTPRequest);

  if Assigned(Result) then
  begin
    HardenSessionCookie(AContext, HTTPResponse);
  end;
end;

procedure TdjHTTPServer.HardenSessionCookie(AContext: TIdContext;
  HTTPResponse: TIdHTTPResponseInfo);
var
  I: Integer;
  Cookie: TIdCookie;
  IsTLS: Boolean;
begin
  IsTLS := Assigned(AContext) and Assigned(AContext.Connection)
    and (AContext.Connection.IOHandler is TIdSSLIOHandlerSocketBase)
    and not TIdSSLIOHandlerSocketBase(AContext.Connection.IOHandler).PassThrough;

  for I := 0 to HTTPResponse.Cookies.Count - 1 do
  begin
    Cookie := HTTPResponse.Cookies[I];
    if TextIsSame(Cookie.CookieName, SessionIDCookieName) then
    begin
      Cookie.HttpOnly := SessionCookieHttpOnly;
      Cookie.Secure := SessionCookieSecure or IsTLS;
      Cookie.SameSite := SessionCookieSameSite;
    end;
  end;
end;

procedure TdjHTTPServer.DoCommandError(AContext: TIdContext;
  ARequestInfo: TIdHTTPRequestInfo; AResponseInfo: TIdHTTPResponseInfo;
  AException: Exception);
begin
  if AException is EDarajaSessionLimitException then
  begin
    SetErrorResponse(AResponseInfo, AException);
  end;

  inherited;
end;

function TdjHTTPServer.GetMaxSessions: Integer;
begin
  if SessionList is TdjHTTPSessionList then
    Result := TdjHTTPSessionList(SessionList).MaxSessions
  else
    Result := 0;
end;

procedure TdjHTTPServer.SetMaxSessions(const Value: Integer);
begin
  if not (SessionList is TdjHTTPSessionList) then
  begin
    raise EDarajaConfigException.Create(
      'MaxSessions requires a TdjHTTPSessionList');
  end;

  TdjHTTPSessionList(SessionList).MaxSessions := Value;
end;

procedure TdjHTTPServer.DoMaxConnectionsExceeded(AIOHandler: TIdIOHandler);
begin
  {$IFDEF DARAJA_LOGGING}
  Logger.Warn('%s: MaxConnections exceeded', [ClassName]);
  {$ENDIF DARAJA_LOGGING}
end;

// Checks the headers which define the length of the body. If a proxy and this
// server read them in different ways, they disagree where the next request
// begins (request smuggling, RFC 9112, 11.2). So everything is refused that is
// not exactly one Content-Length with a decimal number, or exactly one
// Transfer-Encoding with the value chunked, or neither of them.
function IsBodyLengthValid(Headers: TIdHeaderList): Boolean;
var
  I, J, P: Integer;
  Line, Name, Value: string;
  IsLength: Boolean;
  Found: Boolean;
begin
  Result := False;
  Found := False;

  for I := 0 to Headers.Count - 1 do
  begin
    Line := Headers[I];
    P := Pos(':', Line);
    Name := Copy(Line, 1, P - 1);

    IsLength := SameText(Trim(Name), 'Content-Length');
    if IsLength or SameText(Trim(Name), 'Transfer-Encoding') then
    begin
      // both headers, a repeated header, or white space around the name
      if Found or (Name <> Trim(Name)) then Exit;
      Found := True;

      // not Trim, which also removes control characters
      Value := Copy(Line, P + 1, MaxInt);
      while (Value <> '') and ((Value[1] = ' ') or (Value[1] = #9)) do
        Delete(Value, 1, 1);
      while (Value <> '') and ((Value[Length(Value)] = ' ')
        or (Value[Length(Value)] = #9)) do
        Delete(Value, Length(Value), 1);

      if IsLength then
      begin
        for J := 1 to Length(Value) do
          if (Value[J] < '0') or (Value[J] > '9') then Exit;
        // also False for an empty value, and for a number which is too large
        if StrToInt64Def(Value, -1) < 0 then Exit;
      end
      else if not SameText(Value, 'chunked') then
        Exit;
    end;
  end;

  Result := True;
end;

function TdjHTTPServer.DoHeadersAvailable(ASender: TIdContext;
  const AUri: string; AHeaders: TIdHeaderList): Boolean;
begin
  Result := IsBodyLengthValid(AHeaders)
    and inherited DoHeadersAvailable(ASender, AUri, AHeaders);
end;

procedure TdjHTTPServer.DoHeadersBlocked(ASender: TIdContext;
  AHeaders: TIdHeaderList; var VResponseNo: Integer;
  var VResponseText, VContentText: string);
begin
  if IsBodyLengthValid(AHeaders) then
  begin
    inherited DoHeadersBlocked(ASender, AHeaders, VResponseNo, VResponseText,
      VContentText);
  end else begin
    {$IFDEF DARAJA_LOGGING}
    // expected adversarial input, see MyOnException
    Logger.Debug('%s: request with invalid body length', [ClassName]);
    {$ENDIF DARAJA_LOGGING}

    VResponseNo := HTTP_BAD_REQUEST;
    VResponseText := '';
    // Without a content, Indy sends the Content-Length of a default page, but
    // not the page.
    VContentText := '<!DOCTYPE html>' + #10
      + '<html><head><title>400 Bad Request</title></head>'
      + '<body><h1>400 Bad Request</h1></body></html>';
  end;
end;

end. /// \endcond

