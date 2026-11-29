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

unit djDefaultWebComponent;

interface

uses
  djWebComponent, djInterfaces, djServerContext,
  {$IFDEF DARAJA_LOGGING}
  djLogAPI, djLoggerFactory,
  {$ENDIF DARAJA_LOGGING}
  djTypes;

type
  { TdjDefaultWebComponent }
  
  {*
   * Web Component for static content.
   *
   * After registration in a context, this web component will serve
   * requests for resources which have not been resolved by any other
   * registered web component, but exists in the file system.
   *
   * For a request to a resource
   *   http://host:port/<context-root>/path/to/file.ext
   * the static file must exist at
   *   <server-root>/webapps/<context-root>/path/to/file.ext
   *
   * If the file does not exist, a HTTP 404 error will be returned.
   *
   * Requests that would resolve outside the static content directory (path
   * traversal, e.g. "../") are rejected with HTTP 404, and so are names that
   * Windows would read differently from the path that web filters matched
   * (a '\' or ':' in the path, or a segment ending with '.' or ' '). On
   * Windows, a file is served only if the request names it exactly as
   * stored, including case (not by 8.3 short name), because web filters
   * match paths case-sensitively.
   *
   * @note This class is unsupported demonstration code. Review it carefully
   *       before serving untrusted content from disk.
   *
   * See TdjDefaultWebComponentTests for usage examples.
   *}
  TdjDefaultWebComponent = class(TdjWebComponent)
  strict private
    {$IFDEF DARAJA_LOGGING}
    Logger: ILogger;
    {$ENDIF DARAJA_LOGGING}
    FContextPath: string;
    FStaticResourcePath: string;
    function BuildAbsolutePath: string;
    procedure Validate;
    {*
     * Called in Init to set the path to static content.
     *}
    procedure SetStaticResourcePath;
    {*
     * Remove the context from the resource URL.
     *
     * @return the normalized path inside the context (starting with '/'),
     *         or an empty string if Doc does not lie inside the context
     *}
    function StripContext(const Doc: string): string;
  public
    procedure Init(const Config: IWebComponentConfig); override;
    // IHandler interface
    procedure Service(Context: TdjServerContext; Request: TdjRequest; Response: TdjResponse); override;
  end;

implementation

uses
  djContextHandler, // to access ROOT_CONTEXT
  djHTTPConstants, djPathMap,
  StrUtils, SysUtils;

{*
 * Checks that a normalized path names the same file on every platform as
 * the path that web filters were matched against.
 *
 * Windows also accepts '\' as a separator, drops trailing dots and spaces
 * from a name, and reads ':' as the start of an alternate data stream. So
 * on Windows '/x\..\private\a.txt' or '/private./a.txt' would open
 * private/a.txt although a '/private/*' filter did not match the path.
 * Such names are rejected on every platform, so a site behaves the same
 * wherever it runs.
 *
 * @param Path normalized path inside the context, starting with '/'
 * @return False if any segment contains '\' or ':', or ends with '.' or ' '
 *}
function IsUnambiguousFilePath(const Path: string): Boolean;
var
  I: Integer;
  C: Char;
  Next: Char;
begin
  Result := False;
  for I := 1 to Length(Path) do
  begin
    C := Path[I];
    if (C = '\') or (C = ':') then
      Exit;
    if (C = '.') or (C = ' ') then
    begin
      if I = Length(Path) then
        Next := '/'
      else
        Next := Path[I + 1];
      // last character of a segment
      if Next = '/' then
        Exit;
    end;
  end;
  Result := True;
end;

{*
 * Checks that every segment of a path inside BaseDir has exactly the name,
 * including case, that the file system stores for it.
 *
 * Web filters match paths case-sensitively (as the Servlet specification
 * requires), but Windows opens files case-insensitively and also accepts
 * 8.3 short names. Without this check, '/PRIVATE/a.txt' or '/PRIVAT~1/a.txt'
 * would open private/a.txt although a '/private/*' filter did not match.
 * Like the case check of Tomcat and the alias check of Jetty, a request
 * whose path differs from the stored name is answered as if the file did
 * not exist.
 *
 * On other platforms the file system itself compares names exactly, so
 * the function returns True without looking at the disk.
 *
 * @param BaseDir the static content directory, with a trailing delimiter
 * @param Path normalized path inside the context, starting with '/', that
 *        IsUnambiguousFilePath accepted
 * @return True if each segment matches the stored name exactly
 *}
function HasStoredNames(const BaseDir, Path: string): Boolean;
{$IFDEF MSWINDOWS}
var
  Current: string;
  Segment: string;
  Rest: string;
  P: Integer;
  SR: TSearchRec;
{$ENDIF MSWINDOWS}
begin
  {$IFDEF MSWINDOWS}
  Result := False;
  Current := ExcludeTrailingPathDelimiter(BaseDir);
  Rest := Copy(Path, 2, MaxInt);
  while Rest <> '' do
  begin
    P := Pos('/', Rest);
    if P = 0 then
    begin
      Segment := Rest;
      Rest := '';
    end
    else
    begin
      Segment := Copy(Rest, 1, P - 1);
      Rest := Copy(Rest, P + 1, MaxInt);
    end;

    if Segment = '' then
      Continue;

    // FindFirst reports the stored long name; a wildcard in the segment
    // finds some other name and fails the comparison as well
    if FindFirst(Current + PathDelim + Segment, faAnyFile, SR) <> 0 then
      Exit;
    try
      if SR.Name <> Segment then
        Exit;
    finally
      FindClose(SR);
    end;

    Current := Current + PathDelim + Segment;
  end;
  Result := True;
  {$ELSE}
  Result := True;
  {$ENDIF MSWINDOWS}
end;

{ TdjDefaultWebComponent }

procedure TdjDefaultWebComponent.Init(const Config: IWebComponentConfig);
begin
  inherited;

  {$IFDEF DARAJA_LOGGING}
  Logger := TdjLoggerFactory.GetLogger(TdjDefaultWebComponent);
  {$ENDIF DARAJA_LOGGING}

  // copy the context path
  FContextPath := Config.GetContext.GetContextPath;

  // calculate the static resource path
  SetStaticResourcePath;

  // raises EDarajaConfigException if static webapp folder is missing
  Validate;
end;

procedure TdjDefaultWebComponent.Validate;
begin
  if DirectoryExists(BuildAbsolutePath) then
  begin
    {$IFDEF DARAJA_LOGGING}
    Logger.Trace('Static content directory found: %s', [FStaticResourcePath]);
    {$ENDIF DARAJA_LOGGING}
  end
  else
  begin
    {$IFDEF DARAJA_LOGGING}
    Logger.Warn('Static content directory not found: %s', [FStaticResourcePath]);
    {$ENDIF DARAJA_LOGGING}

    raise EDarajaConfigException.CreateFmt(
      'Static resource path not found (%s)',
      [FStaticResourcePath]);
  end;
end;

function TdjDefaultWebComponent.StripContext(const Doc: string): string;
var
  NormalizedDoc: string;
begin
  // Normalize first, and strip the context only if the document still lies
  // inside it (never by character count on the raw document).
  if not (TdjPathMap.Normalize(Doc, NormalizedDoc)
    and TdjPathMap.GetPathInContext(NormalizedDoc, FContextPath, Result)) then
  begin
    Result := '';
  end;
end;

procedure TdjDefaultWebComponent.SetStaticResourcePath;
begin
  if FContextPath = ROOT_CONTEXT then
  begin
    FStaticResourcePath := WEBAPPS + '/ROOT';
  end
  else
  begin
    FStaticResourcePath := WEBAPPS + '/' + FContextPath;
  end;
end;

procedure TdjDefaultWebComponent.Service(Context: TdjServerContext;
  Request: TdjRequest; Response: TdjResponse);
var
  RelFileName: string;
  FileName: string;
  BaseDir: string;
  InsideBase: Boolean;
begin
  RelFileName := StripContext(Request.Document);

  if (RelFileName = '') or not IsUnambiguousFilePath(RelFileName) then
  begin
    // not a valid path inside this context
    Response.ResponseNo := 404;
    Exit;
  end;

  FileName := BuildAbsolutePath + RelFileName;

  if PathDelim = '\' then
  begin
    // on Winoid systems replace slash with backslash
    FileName := StringReplace(FileName, '/', PathDelim, [rfReplaceAll]);
  end;

  // resolve '..' / '.' and make sure the request cannot escape the static
  // content directory (path traversal protection)
  FileName := ExpandFileName(FileName);
  BaseDir := IncludeTrailingPathDelimiter(ExpandFileName(BuildAbsolutePath));
  {$IFDEF MSWINDOWS}
  InsideBase := StartsText(BaseDir, FileName);
  {$ELSE}
  InsideBase := StartsStr(BaseDir, FileName);
  {$ENDIF}
  if not InsideBase then
  begin
    Response.ResponseNo := 404;

    {$IFDEF DARAJA_LOGGING}
    Logger.Warn('Rejected path outside static content directory: %s',
      [Request.Document]);
    {$ENDIF DARAJA_LOGGING}

    Exit;
  end;

  // the filters saw RelFileName, so serve only the file stored under
  // exactly that name (no other case, no 8.3 short name)
  if not HasStoredNames(BaseDir, RelFileName) then
  begin
    Response.ResponseNo := 404;

    {$IFDEF DARAJA_LOGGING}
    Logger.Warn('Resource not found (name differs from stored name): %s',
      [RelFileName]);
    {$ENDIF DARAJA_LOGGING}

    Exit;
  end;

  if FileExists(FileName) then
  begin
    Response.ResponseNo := HTTP_OK;
    Response.ContentType :=
      Response.HTTPServer.MIMETable.GetFileMIMEType(FileName);

    // Serve every file type the same way. SmartServeFile adds conditional GET
    // (304 Not Modified via If-Modified-Since), sets Last-Modified, and uses
    // the operating system file transfer fast path. Set an explicit "inline"
    // Content-Disposition first: otherwise SmartServeFile falls back to
    // "attachment; filename=..." and the browser downloads index.html instead
    // of rendering it.
    Response.ContentDisposition := 'inline';
    Response.SmartServeFile(Context, Request, FileName);

    {$IFDEF DARAJA_LOGGING}
    Logger.Trace('Resource found: %s', [RelFileName]);
    {$ENDIF DARAJA_LOGGING}
  end
  else
  begin
    Response.ResponseNo := 404;

    {$IFDEF DARAJA_LOGGING}
    Logger.Warn('Resource not found: %s', [RelFileName]);
    {$ENDIF DARAJA_LOGGING}
  end;
end;

function TdjDefaultWebComponent.BuildAbsolutePath: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + FStaticResourcePath;
end;

end.
