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

unit rsRoute;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  djTypes,
  Classes;

type
  (**
   * A route handler.
   *
   * PathParams holds the values of the route's path parameters, by name:
   * for the route `orders/{id}` and the request `/orders/42`,
   * `PathParams.Values['id']` is `42`. Path parameters are kept apart from
   * `Request.Params` (query and form parameters), so a query string such as
   * `?id=999` can never replace a value taken from the path.
   *
   * On Delphi a handler can be an anonymous method or a method; Free Pascal
   * 3.2 has no anonymous methods, so there it must be a method.
   *)
  {$IFDEF FPC}
  TRouteProc = procedure(Request: TdjRequest; Response: TdjResponse;
    PathParams: TStrings) of object;
  {$ELSE}
  TRouteProc = reference to procedure(Request: TdjRequest;
    Response: TdjResponse; PathParams: TStrings);
  {$ENDIF}

  (**
   * A route: an HTTP method, a path template, the media types it consumes
   * and produces, and the handler.
   *
   * A path template is a path inside the context, such as `orders/{id}`.
   * Leading, trailing and repeated slashes do not matter. A segment in
   * braces is a path parameter and matches any one non-empty segment;
   * every other segment must match exactly (case-sensitive). A parameter
   * must make up a whole segment (`file-{id}.txt` is not supported).
   *
   * Instances are created while the web component is initialized and are
   * read-only afterwards, so concurrent requests can share them.
   *)
  TrsRoute = class(TObject)
  strict private
    FMethod: string;
    FPath: string;
    FConsumes: string;
    FProduces: string;
    FHandler: TRouteProc;
    FSegments: TStrings;
    FLiteralCount: Integer;
    FOrder: Integer;
    function GetShape: string;
  public
    (**
     * Creates a route.
     *
     * @param AMethod the HTTP method, such as GET
     * @param APath the path template, such as `orders/{id}`
     * @param AConsumes the media type of request bodies the route accepts,
     *        such as `application/json`; empty for any (a media range such
     *        as `text/*` is allowed)
     * @param AProduces the media type the route responds with; empty if
     *        not declared
     * @param AHandler the route handler
     * @param AOrder the registration order, used as the last tie-breaker
     *
     * @throws EDarajaMappingException if the path template is invalid
     *)
    constructor Create(const AMethod, APath, AConsumes, AProduces: string;
      AHandler: TRouteProc; AOrder: Integer = 0);
    destructor Destroy; override;

    {*
     * Checks whether a request path matches the path template.
     *
     * @param Path the normalized path inside the context, such as
     *        `/orders/42`
     * @param PathParams if assigned, receives the path parameter values
     *        (name=value) when the path matches
     * @return True if the path matches
     *}
    function MatchesPath(const Path: string; PathParams: TStrings = nil): Boolean;

    {*
     * Checks whether two routes would answer the same requests: same
     * method, same template shape (parameter names do not count), and the
     * same consumed and produced media types.
     *}
    function SameMapping(Other: TrsRoute): Boolean;

    {* The HTTP method *}
    property Method: string read FMethod;
    {* The path template, as given *}
    property Path: string read FPath;
    {* The consumed media type, or empty *}
    property Consumes: string read FConsumes;
    {* The produced media type, or empty *}
    property Produces: string read FProduces;
    {* The handler *}
    property Handler: TRouteProc read FHandler;
    {* The number of literal (non-parameter) segments; more is more specific *}
    property LiteralCount: Integer read FLiteralCount;
    {* The registration order *}
    property Order: Integer read FOrder;
    (** The template with every parameter written as `{}` *)
    property Shape: string read GetShape;
  end;

{*
 * Splits a path into its non-empty segments.
 *
 * @param Path a path such as `/orders/42/`
 * @param Segments receives the segments, such as `orders` and `42`
 *}
procedure SplitPath(const Path: string; Segments: TStrings);

implementation /// \cond

uses
  rsMediaTypes,
  SysUtils;

procedure SplitPath(const Path: string; Segments: TStrings);
var
  I, Start: Integer;
begin
  Segments.Clear;
  Start := 1;
  for I := 1 to Length(Path) + 1 do
  begin
    if (I > Length(Path)) or (Path[I] = '/') then
    begin
      if I > Start then
        Segments.Add(Copy(Path, Start, I - Start));
      Start := I + 1;
    end;
  end;
end;

function IsParameter(const Segment: string): Boolean;
begin
  Result := (Length(Segment) > 0) and (Segment[1] = '{');
end;

function ParameterName(const Segment: string): string;
begin
  Result := Copy(Segment, 2, Length(Segment) - 2);
end;

{ TrsRoute }

constructor TrsRoute.Create(const AMethod, APath, AConsumes,
  AProduces: string; AHandler: TRouteProc; AOrder: Integer);
var
  I, J: Integer;
  Segment, Name: string;
begin
  inherited Create;

  FMethod := UpperCase(AMethod);
  FPath := APath;
  FConsumes := Trim(AConsumes);
  FProduces := Trim(AProduces);
  FHandler := AHandler;
  FOrder := AOrder;

  FSegments := TStringList.Create;
  SplitPath(APath, FSegments);

  for I := 0 to FSegments.Count - 1 do
  begin
    Segment := FSegments[I];

    if IsParameter(Segment) then
    begin
      Name := ParameterName(Segment);
      if (Segment[Length(Segment)] <> '}') or (Name = '')
        or (Pos('{', Name) > 0) or (Pos('}', Name) > 0)
        or (Pos('=', Name) > 0) then
      begin
        raise EDarajaMappingException.CreateFmt(
          'Invalid path parameter "%s" in route "%s"', [Segment, APath]);
      end;

      for J := 0 to I - 1 do
      begin
        if IsParameter(FSegments[J])
          and (ParameterName(FSegments[J]) = Name) then
        begin
          raise EDarajaMappingException.CreateFmt(
            'Duplicate path parameter "%s" in route "%s"', [Name, APath]);
        end;
      end;
    end
    else
    begin
      if (Pos('{', Segment) > 0) or (Pos('}', Segment) > 0) then
      begin
        raise EDarajaMappingException.CreateFmt(
          'A path parameter must be a whole segment: "%s" in route "%s"',
          [Segment, APath]);
      end;
      Inc(FLiteralCount);
    end;
  end;
end;

destructor TrsRoute.Destroy;
begin
  FSegments.Free;

  inherited;
end;

function TrsRoute.GetShape: string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to FSegments.Count - 1 do
  begin
    if IsParameter(FSegments[I]) then
      Result := Result + '/{}'
    else
      Result := Result + '/' + FSegments[I];
  end;
  if Result = '' then
    Result := '/';
end;

function TrsRoute.MatchesPath(const Path: string; PathParams: TStrings): Boolean;
var
  Request: TStrings;
  I: Integer;
begin
  Result := False;

  Request := TStringList.Create;
  try
    SplitPath(Path, Request);

    if Request.Count <> FSegments.Count then
      Exit;

    for I := 0 to FSegments.Count - 1 do
    begin
      if not IsParameter(FSegments[I]) and (FSegments[I] <> Request[I]) then
        Exit;
    end;

    if Assigned(PathParams) then
    begin
      PathParams.Clear;
      for I := 0 to FSegments.Count - 1 do
      begin
        if IsParameter(FSegments[I]) then
          PathParams.Add(ParameterName(FSegments[I]) + '=' + Request[I]);
      end;
    end;

    Result := True;
  finally
    Request.Free;
  end;
end;

function TrsRoute.SameMapping(Other: TrsRoute): Boolean;
begin
  Result := (Method = Other.Method)
    and (Shape = Other.Shape)
    and (MediaTypeOf(Consumes) = MediaTypeOf(Other.Consumes))
    and (MediaTypeOf(Produces) = MediaTypeOf(Other.Produces));
end;

end. /// \endcond
