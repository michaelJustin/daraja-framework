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

unit PersonStore;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  Classes, SyncObjs;

type
  // An in-memory person list. Every request runs on its own thread, so all
  // access goes through a critical section.
  TPersonStore = class(TObject)
  private
    FLock: TCriticalSection;
    FNames: TStrings; // id=name, in id order
    FLastID: Integer;
  public
    constructor Create;
    destructor Destroy; override;

    // all persons as a JSON array
    function ListAsJson: string;
    // one person as a JSON object; False if there is no such person
    function FindAsJson(ID: Integer; out Json: string): Boolean;
    // adds a person and returns the new id
    function Add(const Name: string): Integer;
    // False if there is no such person
    function Update(ID: Integer; const Name: string): Boolean;
    // False if there is no such person
    function Delete(ID: Integer): Boolean;
  end;

// Escapes a string for a JSON string literal.
function JsonEscape(const S: string): string;

implementation

uses
  SysUtils;

function JsonEscape(const S: string): string;
var
  Ch: Char;
begin
  Result := '';
  for Ch in S do
  begin
    case Ch of
      '"': Result := Result + '\"';
      '\': Result := Result + '\\';
      #8: Result := Result + '\b';
      #9: Result := Result + '\t';
      #10: Result := Result + '\n';
      #12: Result := Result + '\f';
      #13: Result := Result + '\r';
    else
      if Ord(Ch) < 32 then
        Result := Result + Format('\u%.4x', [Ord(Ch)])
      else
        Result := Result + Ch;
    end;
  end;
end;

function PersonJson(const ID, Name: string): string;
begin
  Result := Format('{"id":%s,"name":"%s"}', [ID, JsonEscape(Name)]);
end;

{ TPersonStore }

constructor TPersonStore.Create;
begin
  inherited Create;

  FLock := TCriticalSection.Create;
  FNames := TStringList.Create;

  Add('Leonhard');
  Add('Lily');
  Add('Anonymous');
end;

destructor TPersonStore.Destroy;
begin
  FNames.Free;
  FLock.Free;

  inherited;
end;

function TPersonStore.ListAsJson: string;
var
  I: Integer;
begin
  FLock.Enter;
  try
    Result := '';
    for I := 0 to FNames.Count - 1 do
    begin
      if Result <> '' then
        Result := Result + ',';
      Result := Result + PersonJson(FNames.Names[I], FNames.ValueFromIndex[I]);
    end;
    Result := '[' + Result + ']';
  finally
    FLock.Leave;
  end;
end;

function TPersonStore.FindAsJson(ID: Integer; out Json: string): Boolean;
var
  Index: Integer;
begin
  FLock.Enter;
  try
    Index := FNames.IndexOfName(IntToStr(ID));
    Result := Index >= 0;
    if Result then
      Json := PersonJson(FNames.Names[Index], FNames.ValueFromIndex[Index]);
  finally
    FLock.Leave;
  end;
end;

function TPersonStore.Add(const Name: string): Integer;
begin
  FLock.Enter;
  try
    Inc(FLastID);
    Result := FLastID;
    FNames.Add(IntToStr(Result) + '=' + Name);
  finally
    FLock.Leave;
  end;
end;

function TPersonStore.Update(ID: Integer; const Name: string): Boolean;
var
  Index: Integer;
begin
  FLock.Enter;
  try
    Index := FNames.IndexOfName(IntToStr(ID));
    Result := Index >= 0;
    if Result then
      FNames[Index] := IntToStr(ID) + '=' + Name;
  finally
    FLock.Leave;
  end;
end;

function TPersonStore.Delete(ID: Integer): Boolean;
var
  Index: Integer;
begin
  FLock.Enter;
  try
    Index := FNames.IndexOfName(IntToStr(ID));
    Result := Index >= 0;
    if Result then
      FNames.Delete(Index);
  finally
    FLock.Leave;
  end;
end;

end.
