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
unit CorsPage;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  djWebComponent, djTypes;

type
  // A web page with a script which uses the person API of the other server.
  // The other port makes it a page from another origin.
  TCorsPage = class(TdjWebComponent)
  public
    procedure OnGet(Request: TdjRequest; Response: TdjResponse); override;
  end;

implementation

const
  PAGE =
    '<!DOCTYPE html>' + #10
    + '<html lang="en">' + #10
    + '<head>' + #10
    + '  <meta charset="utf-8">' + #10
    + '  <title>CORS example</title>' + #10
    + '</head>' + #10
    + '<body>' + #10
    + '  <h1>CORS example</h1>' + #10
    + '  <p>This page comes from <b id="page"></b>, and its script uses the API' + #10
    + '  at <b id="api"></b>.</p>' + #10
    + '  <p>' + #10
    + '    <label>Id <input id="id" value="1" size="4"></label>' + #10
    + '    <label>Name <input id="name" value="Ada"></label>' + #10
    + '  </p>' + #10
    + '  <p>Without a preflight request:' + #10
    + '    <button id="list">List</button>' + #10
    + '    <button id="add">Add name</button>' + #10
    + '    <button id="crash">Crash (500)</button>' + #10
    + '  </p>' + #10
    + '  <p>With a preflight request:' + #10
    + '    <button id="update">Update id with name</button>' + #10
    + '    <button id="delete">Delete id</button>' + #10
    + '  </p>' + #10
    + '  <pre id="result"></pre>' + #10
    + '  <script>' + #10
    + '    const api = "http://" + location.hostname + ":8080/api";' + #10
    + '    const $ = id => document.getElementById(id);' + #10
    + '    $("page").textContent = location.origin;' + #10
    + '    $("api").textContent = api;' + #10
    + '' + #10
    + '    async function send(method, path, withName) {' + #10
    + '      const options = { method: method };' + #10
    + '      if (withName) {' + #10
    + '        options.body = new URLSearchParams({ name: $("name").value });' + #10
    + '      }' + #10
    + '      let text = method + " " + path + "\n";' + #10
    + '      try {' + #10
    + '        const response = await fetch(api + path, options);' + #10
    + '        text += "Status: " + response.status + "\n";' + #10
    + '        // readable because of cors.exposed.headers' + #10
    + '        const address = response.headers.get("Location");' + #10
    + '        if (address) text += "Location: " + address + "\n";' + #10
    + '        text += await response.text();' + #10
    + '      } catch (e) {' + #10
    + '        // the script does not get the reason, it is in the browser console' + #10
    + '        text += "Failed: " + e.message;' + #10
    + '      }' + #10
    + '      $("result").textContent = text;' + #10
    + '    }' + #10
    + '' + #10
    + '    const person = () => "/persons/" + encodeURIComponent($("id").value);' + #10
    + '    $("list").onclick = () => send("GET", "/persons");' + #10
    + '    $("add").onclick = () => send("POST", "/persons", true);' + #10
    + '    $("crash").onclick = () => send("GET", "/crash");' + #10
    + '    $("update").onclick = () => send("PUT", person(), true);' + #10
    + '    $("delete").onclick = () => send("DELETE", person());' + #10
    + '  </script>' + #10
    + '</body>' + #10
    + '</html>' + #10;

procedure TCorsPage.OnGet(Request: TdjRequest; Response: TdjResponse);
begin
  Response.ContentType := 'text/html';
  Response.CharSet := 'utf-8';
  Response.ContentText := PAGE;
end;

end.
