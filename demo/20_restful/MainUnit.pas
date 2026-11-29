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

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

procedure Demo;

implementation

uses
  PersonStore,
  rsRestfulComponent,
  djServer, djWebAppContext, djAbstractHandler, djServerContext,
  djInterfaces, djTypes,
  Classes, SysUtils;

const
  FORM = 'application/x-www-form-urlencoded';
  JSON = 'application/json';

var
  Persons: TPersonStore;

type
  // A CRUD API for the person list, at /api/persons.
  //
  // The handlers are methods, which works with Delphi and Free Pascal. On
  // Delphi they can also be anonymous methods.
  TPersonResource = class(TdjRestfulComponent)
  private
    procedure ListPersons(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure CreatePerson(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure GetPerson(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure UpdatePerson(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure DeletePerson(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
    procedure Crash(Request: TdjRequest; Response: TdjResponse;
      PathParams: TStrings);
  public
    procedure Init(const Config: IWebComponentConfig); override;
  end;

  // Turns any exception in the context into a JSON 500 response. The
  // exception detail stays in the server log.
  TJsonErrorHandler = class(TdjAbstractHandler)
  protected
    procedure Handle(const Target: string; Context: TdjServerContext;
      Request: TdjRequest; Response: TdjResponse); override;
  end;

procedure SendNotFound(Response: TdjResponse);
begin
  Response.ResponseNo := 404;
  Response.ContentType := JSON;
  Response.ContentText := '{"status":404,"error":"Not Found"}';
end;

procedure SendBadRequest(Response: TdjResponse; const Error: string);
begin
  Response.ResponseNo := 400;
  Response.ContentType := JSON;
  Response.ContentText := Format('{"status":400,"error":"%s"}',
    [JsonEscape(Error)]);
end;

{ TPersonResource }

procedure TPersonResource.Init(const Config: IWebComponentConfig);
begin
  inherited; // always call inherited Init first

  // GET /api/persons
  &Path('/api/persons');
  Produces(JSON);
  GET(ListPersons);

  // POST /api/persons, form field "name"
  Consumes(FORM);
  Produces(JSON);
  POST(CreatePerson);

  // GET /api/persons/{id}
  &Path('{id}');
  Produces(JSON);
  GET(GetPerson);

  // PUT /api/persons/{id}, form field "name"
  &Path('{id}');
  Consumes(FORM);
  Produces(JSON);
  PUT(UpdatePerson);

  // DELETE /api/persons/{id}
  &Path('{id}');
  DELETE(DeletePerson);

  // GET /api/crash shows the JSON 500 response of TJsonErrorHandler
  &Path('/api/crash');
  GET(Crash);
end;

procedure TPersonResource.ListPersons(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  Response.ContentText := Persons.ListAsJson;
end;

procedure TPersonResource.CreatePerson(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
var
  Name, Json: string;
  ID: Integer;
begin
  Name := Trim(Request.Params.Values['name']);
  if Name = '' then
  begin
    SendBadRequest(Response, 'name is required');
    Exit;
  end;

  ID := Persons.Add(Name);
  Persons.FindAsJson(ID, Json);

  Response.ResponseNo := 201;
  Response.Location := '/api/persons/' + IntToStr(ID);
  Response.ContentText := Json;
end;

procedure TPersonResource.GetPerson(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
var
  Json: string;
begin
  // the id comes from the path, never from the query string
  if Persons.FindAsJson(StrToIntDef(PathParams.Values['id'], 0), Json) then
    Response.ContentText := Json
  else
    SendNotFound(Response);
end;

procedure TPersonResource.UpdatePerson(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
var
  Name, Json: string;
  ID: Integer;
begin
  ID := StrToIntDef(PathParams.Values['id'], 0);
  Name := Trim(Request.Params.Values['name']);
  if Name = '' then
  begin
    SendBadRequest(Response, 'name is required');
  end
  else if Persons.Update(ID, Name) then
  begin
    Persons.FindAsJson(ID, Json);
    Response.ContentText := Json;
  end
  else
  begin
    SendNotFound(Response);
  end;
end;

procedure TPersonResource.DeletePerson(Request: TdjRequest;
  Response: TdjResponse; PathParams: TStrings);
begin
  if Persons.Delete(StrToIntDef(PathParams.Values['id'], 0)) then
    Response.ResponseNo := 204
  else
    SendNotFound(Response);
end;

procedure TPersonResource.Crash(Request: TdjRequest; Response: TdjResponse;
  PathParams: TStrings);
begin
  raise Exception.Create('Database password is "secret" (never sent to the client)');
end;

{ TJsonErrorHandler }

procedure TJsonErrorHandler.Handle(const Target: string;
  Context: TdjServerContext; Request: TdjRequest; Response: TdjResponse);
begin
  // Response.ResponseNo is already 500
  Response.ContentType := JSON;
  Response.ContentText := '{"status":500,"error":"Internal Server Error"}';
end;

procedure Demo;
var
  Server: TdjServer;
  Context: TdjWebAppContext;
begin
  Persons := TPersonStore.Create;
  try
    Server := TdjServer.Create(8080);
    try
      Context := TdjWebAppContext.Create('');
      // the routes are paths inside the context, so the mapping covers them
      Context.Add(TPersonResource, '/api/*');
      Context.ErrorHandler := TJsonErrorHandler.Create;
      Server.Add(Context);

      Server.Start;
      WriteLn('Server is running.');
      WriteLn('curl http://127.0.0.1:8080/api/persons');
      WriteLn('curl -d "name=Ada" http://127.0.0.1:8080/api/persons');
      WriteLn('curl http://127.0.0.1:8080/api/persons/1');
      WriteLn('curl -X PUT -d "name=Leo" http://127.0.0.1:8080/api/persons/1');
      WriteLn('curl -X DELETE http://127.0.0.1:8080/api/persons/3');
      WriteLn('Hit enter to terminate.');
      ReadLn;
    finally
      Server.Free;
    end;
  finally
    Persons.Free;
  end;
end;

end.
