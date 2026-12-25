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
  djServer, djWebAppContext, djWebComponent, djTypes, djInterfaces,
  djNCSALogFilter, djFileUploadHelper, djGlobal, djHTTPConstants,
  Classes, SysUtils;

type
  THomePage = class(TdjWebComponent)
  public
    procedure OnGet(Request: TdjRequest; Response: TdjResponse); override;
  end;

procedure THomePage.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentText :=
      '<!DOCTYPE html>'
    + '<html>'
    + '<body>'
    + '<form action="upload" method="post" enctype="multipart/form-data">'
    + '  Text (with non-ASCII characters):'
    + '  <input type="text" name="comment" value="Gr&uuml;&szlig;e, caf&eacute;"><br>'
    + '  Select file(s) to upload:'
    + '  <input type="file" multiple name="fileToUpload" id="fileToUpload">'
    + '  <input type="submit" value="Upload File(s)" name="submit">'
    + '</form>'
    + '</body>'
    + '</html>';
  Response.ContentType := 'text/html';
  Response.CharSet := 'utf-8';
end;

type
  TUploadPage = class(TdjWebComponent)
  private
    procedure HandlePart(const Part: TdjUploadPart; const Response: TdjResponse);
  public
    procedure OnPost(Request: TdjRequest; Response: TdjResponse); override;
  end;

procedure TUploadPage.OnPost(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentType := 'text/html';
  Response.CharSet := 'utf-8';

  try
    HandleMultipartUpload(Request, Response, HandlePart);
  except
    on E: EdjFileUploadException do
    begin
      Response.ResponseNo := HTTP_BAD_REQUEST;
      Response.ContentText := '<p>' + HTMLEncode(E.Message) + '</p>';
    end;
  end;
end;

procedure TUploadPage.HandlePart(const Part: TdjUploadPart;
  const Response: TdjResponse);
var
  UploadFile: string;
  Dest: TFileStream;
begin
  if Part.IsFile then
  begin
    // the file name is empty if no file has been selected
    if Part.FileName = '' then Exit;

    UploadFile := '.\' + Part.FileName;
    Dest := TFileStream.Create(UploadFile, fmCreate);
    try
      Dest.CopyFrom(Part.Stream, 0);
    finally
      Dest.Free;
    end;

    Response.ContentText := Response.ContentText
      + Format('<p>%s %d bytes</p>' + #13#10,
        [HTMLEncode(Part.FileName), Part.Stream.Size])
      + '<p>' + HTMLEncode(UploadFile) + ' written</p>';
  end else begin
    Response.ContentText := Response.ContentText
      + '<p>' + HTMLEncode(Part.FieldName) + ': '
      + HTMLEncode(Part.AsString) + '</p>';
  end;
end;

procedure Demo;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Server := TdjServer.Create(80);
  try
    Context := TdjWebAppContext.Create('', True);
    Context.Add(THomePage, '/index.html');
    Context.Add(TUploadPage, '/upload');
    Context.Add(TdjNCSALogFilter, '/*');

    Server.Add(Context);

    Server.Start;
    WriteLn('Server is running, please open http://127.0.0.1/index.html');
    WriteLn('Hit enter to terminate.');
    ReadLn;
  finally
    Server.Free;
  end;
end;

end.
