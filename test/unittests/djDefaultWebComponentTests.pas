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

unit djDefaultWebComponentTests;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  HTTPTestCase,
  {$IFDEF FPC}testregistry{$ELSE}TestFramework{$ENDIF};

type
  { TdjDefaultWebComponentTests }

  TdjDefaultWebComponentTests = class(THTTPTestCase)
  published
    procedure TestDefaultWebComponent;
    procedure TestDefaultWebComponentInRootContext;
    procedure TestMissingFolderDetectedInInit;
    procedure TestPathTraversalIsRejected;
    // a static file must not be reachable around the context's filters
    procedure TestDotDotSemicolonDoesNotBypassContextFilter;
    procedure TestDotDotSemicolonIntoOtherContext;
    procedure TestWindowsPathSpellingsDoNotBypassFilter;
    procedure TestOtherCaseDoesNotBypassFilter;
    procedure TestHtmlServedInline;
    procedure TestNonHtmlServedInline;
    procedure TestStaticFileSupportsConditionalGet;

    // other
    procedure TestUpload;
  end;

implementation

uses
  djWebAppContext, djServer, djTypes, djWebComponent,
  djDefaultWebComponent, djWebFilter, djServerContext, djInterfaces,
  IdHTTP, IdGlobal,
  SysUtils, Classes;

type
  { TUploadResource }

  TUploadResource = class(TdjWebComponent)
  public
    procedure OnPost(Request: TdjRequest; Response: TdjResponse); override;
  end;

{ TUploadResource }

procedure TUploadResource.OnPost(Request: TdjRequest; Response: TdjResponse);
var
  MS: TMemoryStream;
begin
  MS := TMemoryStream.Create;
  try
    MS.LoadFromStream(Request.PostStream);
    MS.SaveToFile('resources/upload_received.txt');
  finally
    MS.Free;
  end;
end;

type
  { TExamplePage }

  TExamplePage = class(TdjWebComponent)
  public
    procedure OnGet(Request: TdjRequest; Response: TdjResponse); override;
  end;

{ TExamplePage }

procedure TExamplePage.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText := 'example';
end;

type
  { TDenyFilter }

  TDenyFilter = class(TdjWebFilter)
  public
    procedure DoFilter({%H-}Context: TdjServerContext; {%H-}Request: TdjRequest;
      Response: TdjResponse; const {%H-}Chain: IWebFilterChain); override;
  end;

{ TDenyFilter }

procedure TDenyFilter.DoFilter(Context: TdjServerContext; Request: TdjRequest;
  Response: TdjResponse; const Chain: IWebFilterChain);
begin
  // never calls the chain
  Response.ResponseNo := 403;
end;

{ TdjDefaultWebComponentTests }

procedure TdjDefaultWebComponentTests.TestDefaultWebComponent;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    // create 'test' context
    Context := TdjWebAppContext.Create('test');
    // register TExamplePage at /index.html
    Context.Add(TExamplePage, '/index.html');

    Server.Add(Context);
    Server.Start;

    // GET /index.html should return the String 'example'
    CheckGETResponseEquals('example', '/test/index.html');
    // GET /test/static.html should return 404
    CheckGETResponse404('/test/static.html');

    // now register TdjDefaultWebComponent to fix it
    Context.Add(TdjDefaultWebComponent, '/');

    // GET /test/static.html should now return the String 'staticcontent'
    CheckGETResponseEquals('staticcontent', '/test/static.html');
    // GET /index.html should still return the String 'example'
    CheckGETResponseEquals('example', '/test/index.html');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestDefaultWebComponentInRootContext;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    // create ROOT context
    Context := TdjWebAppContext.Create('');
    // register TExamplePage at /index.html
    Context.Add(TExamplePage, '/index.html');

    Server.Add(Context);
    Server.Start;

    // GET /index.html should return the String 'example'
    CheckGETResponseEquals('example', '/index.html', '/index.html');
    // GET /static.html should return 404
    CheckGETResponse404('/static.html');

    // register TdjDefaultWebComponent to fix it
    Context.Add(TdjDefaultWebComponent, '/');

    // GET /test/static.html should now return the String 'staticcontent'
    CheckGETResponseEquals('staticcontent', '/static.html', '/static.html');
    // GET /index.html should still return the String 'example'
    CheckGETResponseEquals('example', '/index.html', '/index.html');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestMissingFolderDetectedInInit;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('folder_missing');
    Context.Add(TdjDefaultWebComponent, '/');
    Server.Add(Context);
    // ExpectedException := EDarajaConfigException; there is none
    Server.Start;
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestPathTraversalIsRejected;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('test');
    Context.Add(TdjDefaultWebComponent, '/');
    Server.Add(Context);
    Server.Start;

    // %2e%2e decodes to '..' on the server but the client does not collapse it.
    // resources\upload.txt exists two levels above webapps\test - the request
    // must NOT be served.
    CheckGETResponse404('/test/%2e%2e/%2e%2e/resources/upload.txt');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestDotDotSemicolonDoesNotBypassContextFilter;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  // Regression test for the static-file variant of the context-strip
  // bypass: the 'test' context was picked from the raw target, its '/*'
  // filter was matched against a mangled path, and the file name was built
  // from the raw Request.Document, where '..;' is an ordinary directory name
  // that ExpandFileName then cancels with the following '..'. So
  // GET /test/..;/../static.html served webapps/test/static.html without
  // running the filter. Its normalized path is /static.html, which is not
  // inside 'test'.
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('test');
    Context.Add(TdjDefaultWebComponent, '/');
    Context.Add(TDenyFilter, '/*');
    Server.Add(Context);
    Server.Start;

    CheckRawGETResponseCode(403, '/test/static.html', 'direct request');
    CheckRawGETResponseCode(403, '/test/sub/..;/static.html', 'stays inside the context');

    CheckRawGETResponseCode(404, '/test/..;/../static.html', 'dot-dot with path parameter');
    CheckRawGETResponseCode(404, '/test/..;/static.html', 'dot-dot with path parameter, once');
    CheckRawGETResponseCode(404, '/test/..;a=b/../static.html', 'dot-dot with parameter value');
    CheckRawGETResponseCode(404, '/test/%2e%2e;/../static.html', 'encoded dot-dot with path parameter');
    CheckRawGETResponseCode(403, '/test/../test;/static.html', 'context name with path parameter');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestDotDotSemicolonIntoOtherContext;
var
  Server: TdjServer;
  Context, RootContext: TdjWebAppContext;
begin
  // A request that leaves the protected context is served by the context
  // its normalized path names (here ROOT), from that context's folder.
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('test');
    Context.Add(TdjDefaultWebComponent, '/');
    Context.Add(TDenyFilter, '/*');
    Server.Add(Context);

    RootContext := TdjWebAppContext.Create('');
    RootContext.Add(TdjDefaultWebComponent, '/');
    Server.Add(RootContext);

    Server.Start;

    // webapps/ROOT/static.html exists
    CheckRawGETResponseCode(200, '/test/..;/../static.html', 'root file');
    // webapps/ROOT/data.txt does not; webapps/test/data.txt must not leak
    CheckRawGETResponseCode(404, '/test/..;/../data.txt', 'protected file');
    CheckRawGETResponseCode(403, '/..;/test/data.txt', 'into protected context');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestWindowsPathSpellingsDoNotBypassFilter;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  // The filter path and the file name must name the same file. Windows
  // also treats '\' as a separator and drops trailing dots and spaces from
  // a name, and ':' starts an NTFS stream name, so these spellings reached
  // webapps/test/private/secret.txt while the '/private/*' filter saw a
  // different path. They are rejected on every platform.
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('test');
    Context.Add(TdjDefaultWebComponent, '/');
    Context.Add(TDenyFilter, '/private/*');
    Server.Add(Context);
    Server.Start;

    CheckRawGETResponseCode(200, '/test/static.html', 'public file');
    CheckRawGETResponseCode(403, '/test/private/secret.txt', 'direct request');

    // Indy turns a literal '\' in the request line into '/' before Daraja
    // sees it, so the filter does match these
    CheckRawGETResponseCode(403, '/test/x\..\private\secret.txt', 'backslash');
    CheckRawGETResponseCode(403, '/test/private\secret.txt', 'backslash as separator');
    // but an encoded '\' is decoded after that
    CheckRawGETResponseCode(404, '/test/x%5C..%5Cprivate%5Csecret.txt', 'encoded backslash');
    CheckRawGETResponseCode(404, '/test/private%5Csecret.txt', 'encoded backslash as separator');
    CheckRawGETResponseCode(404, '/test/private./secret.txt', 'trailing dot');
    CheckRawGETResponseCode(404, '/test/private%20/secret.txt', 'trailing space');
    CheckRawGETResponseCode(404, '/test/private::$INDEX_ALLOCATION/secret.txt', 'NTFS stream syntax');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestOtherCaseDoesNotBypassFilter;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  // Filters match case-sensitively, but Windows opens files
  // case-insensitively and also by 8.3 short name, so /test/PRIVATE/...
  // served webapps/test/private/secret.txt past the '/private/*' filter.
  // As in Tomcat and Jetty, only the stored name is served.
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('test');
    Context.Add(TdjDefaultWebComponent, '/');
    Context.Add(TDenyFilter, '/private/*');
    Server.Add(Context);
    Server.Start;

    CheckRawGETResponseCode(200, '/test/static.html', 'public file');
    CheckRawGETResponseCode(403, '/test/private/secret.txt', 'direct request');
    CheckRawGETResponseCode(403, '/test/private/SECRET.TXT', 'filtered before the file lookup');

    CheckRawGETResponseCode(404, '/test/PRIVATE/secret.txt', 'upper-case directory');
    CheckRawGETResponseCode(404, '/test/Private/secret.txt', 'mixed-case directory');
    CheckRawGETResponseCode(404, '/test/PRIVAT~1/secret.txt', '8.3 short name');
    CheckRawGETResponseCode(404, '/test/priv*/secret.txt', 'wildcard');
    CheckRawGETResponseCode(404, '/test/STATIC.HTML', 'public file in other case');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestHtmlServedInline;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('test');
    Context.Add(TdjDefaultWebComponent, '/');
    Server.Add(Context);
    Server.Start;

    // HTML must render in the browser, not download: Content-Disposition
    // is "inline", never "attachment; filename=...".
    CheckGETResponseHeaderEquals('Content-Disposition', 'inline',
      '/test/static.html');
    CheckGETResponseEquals('staticcontent', '/test/static.html');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestNonHtmlServedInline;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('test');
    Context.Add(TdjDefaultWebComponent, '/');
    Server.Add(Context);
    Server.Start;

    CheckContentTypeEquals('text/plain', '/test/data.txt');
    CheckGETResponseHeaderEquals('Content-Disposition', 'inline',
      '/test/data.txt');
    CheckGETResponseEquals('plain text payload', '/test/data.txt');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestStaticFileSupportsConditionalGet;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('test');
    Context.Add(TdjDefaultWebComponent, '/');
    Server.Add(Context);
    Server.Start;

    // a repeat request with If-Modified-Since gets 304 Not Modified
    CheckConditionalGETIs304('/test/static.html');
  finally
    Server.Free;
  end;
end;

procedure TdjDefaultWebComponentTests.TestUpload;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create;
  try
    Context := TdjWebAppContext.Create('');
    Context.Add(TUploadResource, '/upload');
    Server.Add(Context);
    Server.Start;
    Upload('/upload', 'resources/upload.txt');
  finally
    Server.Free;
  end;
end;

end.

