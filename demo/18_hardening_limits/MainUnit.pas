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

unit MainUnit;

interface

procedure Demo;

implementation

uses
  djServer, djHTTPConnector, djWebComponent, djWebAppContext, djTypes,
  SysUtils;

const
  // Everything below is a starting point, not a recommendation for any
  // specific production value -- pick numbers that fit your deployment.
  MAX_CONNECTIONS = 200;
  LISTEN_QUEUE = 64;
  IDLE_READ_TIMEOUT_MS = 10 * 1000;      // Slowloris: a connection that sends
                                          // nothing for this long is dropped
  MAX_REQUEST_BODY_BYTES = 1 * 1024 * 1024; // a larger body is refused (413)
  MAX_SESSIONS = 1000;                      // more sessions are refused (503)
  SHORT_SESSION_TIMEOUT_MS = 2 * 60 * 1000; // unused sessions expire sooner

type
  TEchoResource = class(TdjWebComponent)
  public
    procedure OnGet(Request: TdjRequest; Response: TdjResponse); override;
    procedure OnPost(Request: TdjRequest; Response: TdjResponse); override;
  end;

procedure TEchoResource.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText := 'This request made it past the connection, header, and body limits.';
  Response.ContentType := 'text/plain';
end;

procedure TEchoResource.OnPost(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText := 'Body accepted, ' + IntToStr(Request.ContentLength) + ' bytes.';
  Response.ContentType := 'text/plain';
end;

procedure Demo;
var
  Server: TdjServer;
  Connector: TdjHTTPConnector;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    // Build the connector explicitly (rather than the Server.Create(Port)
    // shortcut) so it exists, and can be configured, before Server.Start
    // ever accepts a connection.
    Connector := TdjHTTPConnector.Create(Server.Handler);
    Connector.Host := '127.0.0.1';
    Connector.Port := 8080;

    // All limits are off by default. ListenQueue and MaxConnections are
    // properties of the Indy server, the others belong to TdjHTTPServer.
    Connector.HTTPServer.MaxConnections := MAX_CONNECTIONS;
    Connector.HTTPServer.ListenQueue := LISTEN_QUEUE;
    Connector.HTTPServer.MaxSessions := MAX_SESSIONS;
    Connector.HTTPServer.SessionTimeOut := SHORT_SESSION_TIMEOUT_MS;
    Connector.HTTPServer.ReadTimeout := IDLE_READ_TIMEOUT_MS;
    Connector.HTTPServer.MaxRequestBodySize := MAX_REQUEST_BODY_BYTES;

    Server.AddConnector(Connector);

    Context := TdjWebAppContext.Create('demo');
    Context.Add(TEchoResource, '/echo');
    Server.Add(Context);

    Server.Start;
    WriteLn('Server is running, please open http://127.0.0.1:8080/demo/echo');
    WriteLn('Try: curl -X POST --data-binary @/some/2MB/file http://127.0.0.1:8080/demo/echo  (expect 413)');
    WriteLn('Hit enter to terminate.');
    ReadLn;
  finally
    Server.Free;
  end;
end;

end.
