(*
   Copyright (c) 2016 Michael Justin

   Licensed under the Apache License, Version 2.0 (the "License");
   you may not use this file except in compliance with the License.
   You may obtain a copy of the License at

       http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS,
   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
   See the License for the specific language governing permissions and
   limitations under the License.
*)

unit djFileUploadHelper;

// note: this is unsupported example code

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  djTypes,
  Classes, SysUtils;

type
  {*
   * Raised if a request is not a well-formed multipart/form-data request.
   *
   * This is an error of the client, so a Web Component can answer it with
   * status code 400.
   *}
  EdjFileUploadException = class(Exception);

  {*
   * One part of a multipart/form-data request: an uploaded file, or the
   * value of another form field.
   *}
  TdjUploadPart = class(TObject)
  private
    FCharset: string;
    FContentType: string;
    FFieldName: string;
    FFileName: string;
    FIsFile: Boolean;
    FStream: TStream;
  public
    constructor Create;
    destructor Destroy; override;

    {*
     * Gets the content as text, for form fields.
     *
     * The content is decoded with the charset of the part's Content-Type, or
     * as UTF-8 if there is none.
     *}
    function AsString: string;

    {* The name of the form field. *}
    property FieldName: string read FFieldName;

    {*
     * The file name sent by the client, without a path, and with `_` in
     * place of characters that are not allowed in file names.
     *
     * Empty if the part is not a file, or if no file was selected in the
     * form. The name is chosen by the client: it can be the name of an
     * existing file, or have any extension.
     *}
    property FileName: string read FFileName;

    {* True if the part has a file name parameter, even an empty one. *}
    property IsFile: Boolean read FIsFile;

    {* The Content-Type of the part, or an empty string. *}
    property ContentType: string read FContentType;

    {*
     * The decoded content, positioned at the start. It is only valid until
     * the handler returns.
     *}
    property Stream: TStream read FStream;
  end;

  {*
   * Handles one part of a multipart/form-data request.
   *}
  TdjUploadPartHandler = procedure(const Part: TdjUploadPart;
    const Response: TdjResponse) of object;

{*
 * Reads a multipart/form-data request, and calls the handler for every part,
 * in the order of the request.
 *
 * The request is parsed part by part. If it is malformed, the handler may
 * already have been called for the parts before the error.
 *
 * @param Request the HTTP request
 * @param Response the HTTP response, passed on to the handler
 * @param Handler called for every part
 * @throws EdjFileUploadException if the request is malformed
 *}
procedure HandleMultipartUpload(Request: TdjRequest; Response: TdjResponse;
  Handler: TdjUploadPartHandler);

{*
 * Reads multipart/form-data content (RFC 7578) from a stream, starting at its
 * current position.
 *
 * @sa HandleMultipartUpload
 *
 * @param Source the content, in a stream which supports seeking
 * @param ContentType the Content-Type header value, with the boundary
 * @param Response passed on to the handler; may be nil
 * @param Handler called for every part
 * @throws EdjFileUploadException if the content is malformed
 *}
procedure ParseMultipartFormData(Source: TStream; const ContentType: string;
  Response: TdjResponse; Handler: TdjUploadPartHandler);

implementation /// \cond

uses
  {$IFDEF FPC}{$NOTES OFF}{$ENDIF}{$HINTS OFF}{$WARNINGS OFF}
  IdGlobal, IdGlobalProtocols, IdCoder, IdCoderHeader, IdCoderMIME,
  IdCoderQuotedPrintable;
  {$IFDEF FPC}{$ELSE}{$HINTS ON}{$WARNINGS ON}{$ENDIF}

const
  // RFC 2046 Section 5.1.1
  MAX_BOUNDARY_LENGTH = 70;

  MAX_PART_HEADER_SIZE = 16 * 1024;

  MIN_READ_SIZE = 512;
  MAX_READ_SIZE = 64 * 1024;

type
  // Finds the parts of multipart content. All positions are absolute
  // positions in the source stream.
  TMultipartParser = class(TObject)
  private
    FSource: TStream;
    FDelimiter: TIdBytes; // CRLF + '--' + boundary
    function ReadBytes(const Position: Int64; Count: Integer): TIdBytes;
    function FindBytes(const Pattern: TIdBytes; Position: Int64): Int64;
    function CheckDelimiterEnd(const Position: Int64; out NextPos: Int64;
      out IsLast: Boolean): Boolean;
    function FindDelimiter(Position: Int64; out DelimiterPos, NextPos: Int64;
      out IsLast: Boolean): Boolean;
    function FindFirstDelimiter(const Position: Int64; out NextPos: Int64;
      out IsLast: Boolean): Boolean;
    procedure ReadPart(const Part: TdjUploadPart;
      const StartPos, DelimiterPos: Int64);
    procedure ReadContent(const Dest: TStream; const Position, Count: Int64;
      const TransferEncoding: string);
  public
    constructor Create(Source: TStream; const Boundary: string);
    procedure Parse(Response: TdjResponse; Handler: TdjUploadPartHandler);
  end;

function IsUTF8(const Bytes: TIdBytes): Boolean;
var
  I, Trailing: Integer;
begin
  Result := False;
  Trailing := 0;
  for I := 0 to Length(Bytes) - 1 do
  begin
    if Trailing > 0 then
    begin
      if (Bytes[I] and $C0) <> $80 then Exit;
      Dec(Trailing);
    end
    else
      case Bytes[I] of
        $00..$7F: ;
        $C2..$DF: Trailing := 1;
        $E0..$EF: Trailing := 2;
        $F0..$F4: Trailing := 3;
      else
        Exit;
      end;
  end;
  Result := Trailing = 0;
end;

// Text that is not valid UTF-8 is read as ISO-8859-1.
function DecodeText(const Bytes: TIdBytes; const Charset: string = ''): string;
begin
  if Length(Bytes) = 0 then
    Result := ''
  else if (Charset <> '') and not SameText(Charset, 'utf-8') then
    Result := string(CharsetToEncoding(Charset).GetString(Bytes))
  else if IsUTF8(Bytes) then
    Result := string(IndyTextEncoding_UTF8.GetString(Bytes))
  else
    Result := string(IndyTextEncoding_8Bit.GetString(Bytes));
end;

// Gets the part of a header value before the first parameter.
function MainValueOf(const HeaderValue: string): string;
var
  P: Integer;
begin
  P := Pos(';', HeaderValue);
  if P > 0 then
    Result := Trim(Copy(HeaderValue, 1, P - 1))
  else
    Result := Trim(HeaderValue);
end;

// Gets a parameter of a header value, such as `form-data; name="a"`.
function GetParameter(const HeaderValue, Name: string;
  out Value: string): Boolean;
var
  I, Len, Start: Integer;
  ParamName: string;
begin
  Result := False;
  Value := '';
  Len := Length(HeaderValue);
  I := Pos(';', HeaderValue);
  if I = 0 then Exit;

  while I <= Len do
  begin
    Inc(I); // the semicolon
    Start := I;
    while (I <= Len) and (HeaderValue[I] <> '=') and (HeaderValue[I] <> ';') do
      Inc(I);
    ParamName := Trim(Copy(HeaderValue, Start, I - Start));
    if (I > Len) or (HeaderValue[I] = ';') then Continue;

    Inc(I); // the equals sign
    while (I <= Len) and ((HeaderValue[I] = ' ') or (HeaderValue[I] = #9)) do
      Inc(I);

    Value := '';
    if (I <= Len) and (HeaderValue[I] = '"') then
    begin
      Inc(I);
      while (I <= Len) and (HeaderValue[I] <> '"') do
      begin
        // browsers do not escape a backslash, so it only counts as an escape
        // character before a quote or another backslash
        if (HeaderValue[I] = '\') and (I < Len)
          and ((HeaderValue[I + 1] = '"') or (HeaderValue[I + 1] = '\')) then
          Inc(I);
        Value := Value + HeaderValue[I];
        Inc(I);
      end;
      while (I <= Len) and (HeaderValue[I] <> ';') do
        Inc(I);
    end
    else
    begin
      Start := I;
      while (I <= Len) and (HeaderValue[I] <> ';') do
        Inc(I);
      Value := Trim(Copy(HeaderValue, Start, I - Start));
    end;

    if SameText(ParamName, Name) then
    begin
      Result := True;
      Exit;
    end;
  end;

  Value := '';
end;

// Indy's client sends names as encoded words, such as =?UTF-8?B?w6QudHh0?=
function DecodeName(const Name: string): string;
begin
  if Pos('=?', Name) > 0 then
    Result := DecodeHeader(Name)
  else
    Result := Name;
end;

// Must be called with the decoded name: an encoded name can hide a path.
function CleanFileName(const Name: string): string;
var
  I: Integer;
begin
  Result := Name;
  for I := Length(Result) downto 1 do
    if (Result[I] = '/') or (Result[I] = '\') then
    begin
      Result := Copy(Result, I + 1, MaxInt);
      Break;
    end;

  for I := 1 to Length(Result) do
    if (Result[I] < ' ') or (Pos(Result[I], ':*?"<>|') > 0) then
      Result[I] := '_';

  Result := Trim(Result);
  if (Result = '.') or (Result = '..') then
    Result := '';
end;

{ TdjUploadPart }

constructor TdjUploadPart.Create;
begin
  inherited Create;
  FStream := TMemoryStream.Create;
end;

destructor TdjUploadPart.Destroy;
begin
  FStream.Free;
  inherited;
end;

function TdjUploadPart.AsString: string;
var
  Bytes: TIdBytes;
  OldPosition: Int64;
begin
  OldPosition := Stream.Position;
  Stream.Position := 0;
  SetLength(Bytes, Stream.Size);
  if Length(Bytes) > 0 then
    Stream.ReadBuffer(Bytes[0], Length(Bytes));
  Stream.Position := OldPosition;

  Result := DecodeText(Bytes, FCharset);
end;

{ TMultipartParser }

constructor TMultipartParser.Create(Source: TStream; const Boundary: string);
var
  S: string;
  I: Integer;
begin
  inherited Create;
  FSource := Source;

  S := #13#10'--' + Boundary;
  SetLength(FDelimiter, Length(S));
  for I := 1 to Length(S) do
    FDelimiter[I - 1] := Ord(S[I]) and $FF;
end;

// Returns fewer bytes at the end of the stream.
function TMultipartParser.ReadBytes(const Position: Int64;
  Count: Integer): TIdBytes;
begin
  SetLength(Result, Count);
  FSource.Position := Position;
  if Count > 0 then
    SetLength(Result, FSource.Read(Result[0], Count));
end;

// Returns -1 if the pattern does not occur.
function TMultipartParser.FindBytes(const Pattern: TIdBytes;
  Position: Int64): Int64;
var
  Buffer: TIdBytes;
  ReadSize, I, J, Last: Integer;
begin
  // start small: a request can have a very large number of small parts
  ReadSize := MIN_READ_SIZE;
  repeat
    Buffer := ReadBytes(Position, ReadSize);
    Last := Length(Buffer) - Length(Pattern);
    for I := 0 to Last do
      if Buffer[I] = Pattern[0] then
      begin
        J := 1;
        while (J < Length(Pattern)) and (Buffer[I + J] = Pattern[J]) do
          Inc(J);
        if J = Length(Pattern) then
        begin
          Result := Position + I;
          Exit;
        end;
      end;
    // the pattern may start in the last bytes of the buffer
    Position := Position + Last + 1;
    if ReadSize < MAX_READ_SIZE then
      ReadSize := ReadSize * 2;
  until Last < 0;
  Result := -1;
end;

// A delimiter is followed by '--' (the last one), or by optional white space
// and a line break. Otherwise it is content that only starts like a delimiter.
function TMultipartParser.CheckDelimiterEnd(const Position: Int64;
  out NextPos: Int64; out IsLast: Boolean): Boolean;
var
  Bytes: TIdBytes;
  I: Integer;
begin
  Bytes := ReadBytes(Position, 128);
  I := 0;
  IsLast := (Length(Bytes) >= 2) and (Bytes[0] = Ord('-'))
    and (Bytes[1] = Ord('-'));
  if not IsLast then
    while (I < Length(Bytes)) and ((Bytes[I] = 32) or (Bytes[I] = 9)) do
      Inc(I);
  Result := IsLast
    or ((I + 1 < Length(Bytes)) and (Bytes[I] = 13) and (Bytes[I + 1] = 10));
  NextPos := Position + I + 2;
end;

function TMultipartParser.FindDelimiter(Position: Int64;
  out DelimiterPos, NextPos: Int64; out IsLast: Boolean): Boolean;
begin
  repeat
    DelimiterPos := FindBytes(FDelimiter, Position);
    Position := DelimiterPos + Length(FDelimiter);
    Result := (DelimiterPos >= 0)
      and CheckDelimiterEnd(Position, NextPos, IsLast);
  until Result or (DelimiterPos < 0);
end;

// The first delimiter has no line break before it, unless there is a preamble.
function TMultipartParser.FindFirstDelimiter(const Position: Int64;
  out NextPos: Int64; out IsLast: Boolean): Boolean;
var
  Bytes: TIdBytes;
  DelimiterPos: Int64;
  I: Integer;
begin
  Bytes := ReadBytes(Position, Length(FDelimiter) - 2);
  Result := Length(Bytes) = Length(FDelimiter) - 2;
  for I := 0 to Length(Bytes) - 1 do
    Result := Result and (Bytes[I] = FDelimiter[I + 2]);

  Result := (Result
    and CheckDelimiterEnd(Position + Length(Bytes), NextPos, IsLast))
    or FindDelimiter(Position, DelimiterPos, NextPos, IsLast);
end;

procedure TMultipartParser.Parse(Response: TdjResponse;
  Handler: TdjUploadPartHandler);
var
  Part: TdjUploadPart;
  StartPos, DelimiterPos, NextPos: Int64;
  IsLast: Boolean;
begin
  if not FindFirstDelimiter(FSource.Position, NextPos, IsLast) then
    raise EdjFileUploadException.Create(
      'The multipart/form-data content does not contain the boundary');

  while not IsLast do
  begin
    // Start at the line break before the part. A part without content can end
    // with the same line break that ends its headers.
    StartPos := NextPos - 2;
    if not FindDelimiter(StartPos, DelimiterPos, NextPos, IsLast) then
      raise EdjFileUploadException.Create(
        'Unexpected end of the multipart/form-data content');

    Part := TdjUploadPart.Create;
    try
      ReadPart(Part, StartPos, DelimiterPos);
      Handler(Part, Response);
    finally
      Part.Free;
    end;
  end;
end;

procedure TMultipartParser.ReadPart(const Part: TdjUploadPart;
  const StartPos, DelimiterPos: Int64);
var
  Bytes: TIdBytes;
  Lines: TStringList;
  I, HeaderSize: Integer;
  Disposition, TransferEncoding, Value: string;

  function GetHeader(const Name: string): string;
  var
    J, P: Integer;
  begin
    Result := '';
    for J := 0 to Lines.Count - 1 do
    begin
      P := Pos(':', Lines[J]);
      if (P > 0) and SameText(Trim(Copy(Lines[J], 1, P - 1)), Name) then
      begin
        Result := Trim(Copy(Lines[J], P + 1, MaxInt));
        Exit;
      end;
    end;
  end;

begin
  // the headers end with an empty line
  Bytes := ReadBytes(StartPos,
    Integer(IndyMin(DelimiterPos + 2 - StartPos, Int64(MAX_PART_HEADER_SIZE))));
  HeaderSize := -1;
  for I := 0 to Length(Bytes) - 4 do
    if (Bytes[I] = 13) and (Bytes[I + 1] = 10) and (Bytes[I + 2] = 13)
      and (Bytes[I + 3] = 10) then
    begin
      HeaderSize := I;
      Break;
    end;
  if HeaderSize < 0 then
    raise EdjFileUploadException.Create('Invalid multipart/form-data headers');
  SetLength(Bytes, HeaderSize);

  Lines := TStringList.Create;
  try
    Lines.Text := DecodeText(Bytes);
    // unfold continuation lines
    for I := Lines.Count - 1 downto 1 do
      if (Lines[I] <> '') and ((Lines[I][1] = ' ') or (Lines[I][1] = #9)) then
      begin
        Lines[I - 1] := Lines[I - 1] + ' ' + TrimLeft(Lines[I]);
        Lines.Delete(I);
      end;

    Disposition := GetHeader('Content-Disposition');
    TransferEncoding := MainValueOf(GetHeader('Content-Transfer-Encoding'));
    Part.FContentType := GetHeader('Content-Type');
  finally
    Lines.Free;
  end;

  if not SameText(MainValueOf(Disposition), 'form-data')
    or not GetParameter(Disposition, 'name', Value) then
    raise EdjFileUploadException.Create(
      'A multipart/form-data part has no form field name');
  Part.FFieldName := DecodeName(Value);

  Part.FIsFile := GetParameter(Disposition, 'filename', Value);
  Part.FFileName := CleanFileName(DecodeName(Value));

  GetParameter(Part.FContentType, 'charset', Part.FCharset);

  ReadContent(Part.FStream, StartPos + HeaderSize + 4,
    DelimiterPos - (StartPos + HeaderSize + 4), TransferEncoding);
  Part.FStream.Position := 0;
end;

// RFC 7578 deprecates Content-Transfer-Encoding, but Indy's client sends form
// fields as quoted-printable by default.
procedure TMultipartParser.ReadContent(const Dest: TStream;
  const Position, Count: Int64; const TransferEncoding: string);
var
  Bytes: TIdBytes;
  Encoded: TMemoryStream;
  Decoder: TIdDecoder;
  I, Len: Integer;
begin
  if (TransferEncoding = '') or SameText(TransferEncoding, 'binary')
    or SameText(TransferEncoding, '8bit')
    or SameText(TransferEncoding, '7bit') then
  begin
    FSource.Position := Position;
    if Count > 0 then // CopyFrom copies the whole stream if Count is 0
      Dest.CopyFrom(FSource, Count);
    Exit;
  end;

  if SameText(TransferEncoding, 'quoted-printable') then
    Decoder := TIdDecoderQuotedPrintable.Create(nil)
  else if SameText(TransferEncoding, 'base64') then
    Decoder := TIdDecoderMIME.Create(nil)
  else
    raise EdjFileUploadException.Create(
      'Unsupported Content-Transfer-Encoding in multipart/form-data');

  try
    if Count <= 0 then Exit;
    Bytes := ReadBytes(Position, Integer(Count));
    Len := Length(Bytes);

    if Decoder is TIdDecoderMIME then
    begin
      // Indy's decoder does not skip line breaks
      Len := 0;
      for I := 0 to Length(Bytes) - 1 do
        case Bytes[I] of
          9, 10, 13, 32: ;
          Ord('A')..Ord('Z'), Ord('a')..Ord('z'), Ord('0')..Ord('9'),
          Ord('+'), Ord('/'), Ord('='):
            begin
              Bytes[Len] := Bytes[I];
              Inc(Len);
            end;
        else
          raise EdjFileUploadException.Create(
            'Invalid base64 data in multipart/form-data');
        end;
      if Len mod 4 <> 0 then
        raise EdjFileUploadException.Create(
          'Invalid base64 data in multipart/form-data');
    end;
    if Len = 0 then Exit;

    Encoded := TMemoryStream.Create;
    try
      Encoded.WriteBuffer(Bytes[0], Len);
      Encoded.Position := 0;
      Decoder.DecodeBegin(Dest);
      try
        Decoder.Decode(Encoded);
      finally
        Decoder.DecodeEnd;
      end;
    finally
      Encoded.Free;
    end;
  finally
    Decoder.Free;
  end;
end;

procedure ParseMultipartFormData(Source: TStream; const ContentType: string;
  Response: TdjResponse; Handler: TdjUploadPartHandler);
var
  Parser: TMultipartParser;
  Boundary: string;
begin
  if not SameText(MainValueOf(ContentType), 'multipart/form-data') then
    raise EdjFileUploadException.Create(
      'The content type is not multipart/form-data');

  if not GetParameter(ContentType, 'boundary', Boundary) or (Boundary = '')
    or (Length(Boundary) > MAX_BOUNDARY_LENGTH) then
    raise EdjFileUploadException.Create(
      'The multipart/form-data boundary is missing or invalid');

  if Source = nil then
    raise EdjFileUploadException.Create(
      'The multipart/form-data request has no content');

  Parser := TMultipartParser.Create(Source, Boundary);
  try
    Parser.Parse(Response, Handler);
  finally
    Parser.Free;
  end;
end;

procedure HandleMultipartUpload(Request: TdjRequest; Response: TdjResponse;
  Handler: TdjUploadPartHandler);
begin
  ParseMultipartFormData(Request.PostStream, Request.ContentType, Response,
    Handler);
end;

end. /// \endcond
