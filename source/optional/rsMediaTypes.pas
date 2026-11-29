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

unit rsMediaTypes;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

const
  {*
   * The highest quality value of an Accept media range (q=1), in
   * thousandths.
   *}
  RS_QUALITY_MAX = 1000;

type
  {*
   * One media range of an Accept header, such as `text/*;q=0.5`.
   *}
  TrsMediaRange = record
    {* The type, in lower case; `*` for any type *}
    MainType: string;
    {* The subtype, in lower case; `*` for any subtype *}
    SubType: string;
    {* The quality value (q=) in thousandths, 0 to 1000 *}
    Quality: Integer;
  end;

  {*
   * The media ranges of an Accept header, in header order.
   *}
  TrsMediaRanges = array of TrsMediaRange;

{*
 * Gets the media type of a Content-Type (or Produces / Consumes) value:
 * the part before any parameter, trimmed and in lower case.
 *
 * Example: `Application/JSON; charset=utf-8` gives `application/json`.
 *}
function MediaTypeOf(const ContentType: string): string;

{*
 * Parses an Accept header value (RFC 7231 Section 5.3.2).
 *
 * Elements without a `/` are ignored, except a bare `*`, which some clients
 * send for `*/*`. An element with a malformed q= value is ignored as
 * well. Media type parameters other than q are not used.
 *
 * @param Accept the header value; may be empty
 * @return the media ranges, in header order
 *}
function ParseAccept(const Accept: string): TrsMediaRanges;

{*
 * Gets the quality with which a client accepts a media type.
 *
 * The most specific matching media range decides: `type/subtype` before
 * `type/*` before `*/*`, as RFC 7231 Section 5.3.2 requires. A
 * media type that no range matches is not acceptable (0).
 *
 * @param Accept the client's Accept header value. An empty value (no Accept
 *        header) accepts every media type with the highest quality.
 * @param MediaType the media type to check, such as `application/json`;
 *        parameters are ignored
 * @return the quality in thousandths, 0 (not acceptable) to 1000
 *}
function AcceptQuality(const Accept, MediaType: string): Integer; overload;

{*
 * Gets the quality with which already parsed media ranges accept a media
 * type.
 *
 * @sa AcceptQuality
 *
 * @param Ranges the parsed Accept header. No ranges at all (no Accept
 *        header) accept every media type with the highest quality.
 * @param MediaType the media type to check; parameters are ignored
 * @return the quality in thousandths, 0 (not acceptable) to 1000
 *}
function AcceptQuality(const Ranges: TrsMediaRanges;
  const MediaType: string): Integer; overload;

{*
 * Checks whether a media type falls in a media range given as text, such
 * as `text/*`, `*/*` or `application/json`. Parameters on either side
 * are ignored, case is ignored.
 *}
function MediaTypeMatches(const Range, MediaType: string): Boolean;

implementation /// \cond

uses
  SysUtils;

// Splits a media type into its lower-case type and subtype. Returns False
// if it has no '/' (a bare '*' counts as '*/*').
function SplitMediaType(const MediaType: string;
  out MainType, SubType: string): Boolean;
var
  S: string;
  SlashPos: Integer;
begin
  S := MediaTypeOf(MediaType);

  if S = '*' then
  begin
    MainType := '*';
    SubType := '*';
    Result := True;
    Exit;
  end;

  SlashPos := Pos('/', S);
  Result := (SlashPos > 1) and (SlashPos < Length(S));
  if Result then
  begin
    MainType := Trim(Copy(S, 1, SlashPos - 1));
    SubType := Trim(Copy(S, SlashPos + 1, MaxInt));
    Result := (MainType <> '') and (SubType <> '')
      // '*/json' is not a valid media range
      and not ((MainType = '*') and (SubType <> '*'));
  end;
end;

// Parses a q= value ('1', '0.5', '0.125', '1.000') into thousandths.
// Returns False if it is not a valid qvalue.
function ParseQuality(const S: string; out Quality: Integer): Boolean;
var
  I, Digits: Integer;
begin
  Result := False;
  Quality := 0;

  if (S = '') or not ((S[1] = '0') or (S[1] = '1')) then
    Exit;

  Quality := (Ord(S[1]) - Ord('0')) * 1000;

  if Length(S) > 1 then
  begin
    if (S[2] <> '.') or (Length(S) > 5) then
      Exit;

    Digits := 0;
    for I := 3 to Length(S) do
    begin
      if (S[I] < '0') or (S[I] > '9') then
        Exit;
      Inc(Digits);
      case Digits of
        1: Quality := Quality + (Ord(S[I]) - Ord('0')) * 100;
        2: Quality := Quality + (Ord(S[I]) - Ord('0')) * 10;
        3: Quality := Quality + (Ord(S[I]) - Ord('0'));
      end;
    end;
  end;

  Result := Quality <= RS_QUALITY_MAX;
end;

function MediaTypeOf(const ContentType: string): string;
var
  SemicolonPos: Integer;
begin
  Result := ContentType;
  SemicolonPos := Pos(';', Result);
  if SemicolonPos > 0 then
    Result := Copy(Result, 1, SemicolonPos - 1);
  Result := LowerCase(Trim(Result));
end;

// Parses one Accept element ('text/html;level=1;q=0.5') into Range.
function ParseElement(const Element: string; out Range: TrsMediaRange): Boolean;
var
  Rest, Param, Name, Value: string;
  SemicolonPos, EqualsPos: Integer;
begin
  Range.Quality := RS_QUALITY_MAX;

  Result := SplitMediaType(Element, Range.MainType, Range.SubType);
  if not Result then
    Exit;

  // parameters: only q is used
  SemicolonPos := Pos(';', Element);
  if SemicolonPos = 0 then
    Exit;

  Rest := Copy(Element, SemicolonPos + 1, MaxInt);
  while Rest <> '' do
  begin
    SemicolonPos := Pos(';', Rest);
    if SemicolonPos > 0 then
    begin
      Param := Copy(Rest, 1, SemicolonPos - 1);
      Rest := Copy(Rest, SemicolonPos + 1, MaxInt);
    end
    else
    begin
      Param := Rest;
      Rest := '';
    end;

    EqualsPos := Pos('=', Param);
    if EqualsPos = 0 then
      Continue;

    Name := LowerCase(Trim(Copy(Param, 1, EqualsPos - 1)));
    Value := Trim(Copy(Param, EqualsPos + 1, MaxInt));

    if Name = 'q' then
    begin
      Result := ParseQuality(Value, Range.Quality);
      // q ends the media type parameters (RFC 7231 Section 5.3.2); what
      // follows are accept extensions, which are not used
      Exit;
    end;
  end;
end;

function ParseAccept(const Accept: string): TrsMediaRanges;
var
  I, Start, Count: Integer;
  InQuotes: Boolean;
  Range: TrsMediaRange;
begin
  Result := nil;
  Count := 0;

  // split on commas outside of quoted parameter values
  InQuotes := False;
  Start := 1;
  for I := 1 to Length(Accept) + 1 do
  begin
    if (I <= Length(Accept)) and (Accept[I] = '"') then
      InQuotes := not InQuotes;

    if (not InQuotes) and ((I > Length(Accept)) or (Accept[I] = ',')) then
    begin
      if ParseElement(Copy(Accept, Start, I - Start), Range) then
      begin
        SetLength(Result, Count + 1);
        Result[Count] := Range;
        Inc(Count);
      end;
      Start := I + 1;
    end;
  end;
end;

function AcceptQuality(const Ranges: TrsMediaRanges;
  const MediaType: string): Integer;
var
  MainType, SubType: string;
  I, Specificity, BestSpecificity: Integer;
begin
  if Length(Ranges) = 0 then
  begin
    Result := RS_QUALITY_MAX;
    Exit;
  end;

  Result := 0;

  if not SplitMediaType(MediaType, MainType, SubType) then
    Exit;

  BestSpecificity := 0;
  for I := 0 to Length(Ranges) - 1 do
  begin
    if (Ranges[I].MainType = MainType) and (Ranges[I].SubType = SubType) then
      Specificity := 3
    else if (Ranges[I].MainType = MainType) and (Ranges[I].SubType = '*') then
      Specificity := 2
    else if (Ranges[I].MainType = '*') and (Ranges[I].SubType = '*') then
      Specificity := 1
    else
      Specificity := 0;

    if Specificity > BestSpecificity then
    begin
      BestSpecificity := Specificity;
      Result := Ranges[I].Quality;
    end;
  end;
end;

function AcceptQuality(const Accept, MediaType: string): Integer;
begin
  Result := AcceptQuality(ParseAccept(Accept), MediaType);
end;

function MediaTypeMatches(const Range, MediaType: string): Boolean;
var
  RangeMain, RangeSub, MainType, SubType: string;
begin
  Result := SplitMediaType(Range, RangeMain, RangeSub)
    and SplitMediaType(MediaType, MainType, SubType)
    and ((RangeMain = '*') or (RangeMain = MainType))
    and ((RangeSub = '*') or (RangeSub = SubType));
end;

end. /// \endcond
