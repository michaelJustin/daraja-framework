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

unit djPathMapTests;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

uses
  {$IFDEF FPC}fpcunit,testregistry{$ELSE}TestFramework{$ENDIF};

type

  { TdjPathMapTests }

  TdjPathMapTests = class(TTestCase)
  published
    procedure TestGetSpecType;

    procedure TestUrlPattern;

    procedure TestMoreUrlPattern;

    procedure TestDirUrlPattern;

    procedure TestNormalize;
    procedure TestNormalizeRejectsControlChars;
    procedure TestGetPathInContext;
  end;

implementation

uses
  djPathMap,
  SysUtils, Classes;

type
  TTestPathMap = class(TdjPathMap)
  public
    class function GetSpecType(const Spec: string): TSpecType;
  end;

{ TTestPathMap }

class function TTestPathMap.GetSpecType(const Spec: string): TSpecType;
begin
  Result := inherited;
end;

{ TdjPathMapTests }

procedure TdjPathMapTests.TestGetSpecType;
begin
  CheckTrue(stDefault = TTestPathMap.GetSpecType('/'), '/');

  CheckTrue(stExact = TTestPathMap.GetSpecType('/index.html'), '/index.html');

  CheckTrue(stExact = TTestPathMap.GetSpecType('/dir/index.html'),
    '/dir/index.html');

  CheckTrue(stSuffix = TTestPathMap.GetSpecType('*.html'), '*.html');

  CheckTrue(stUnknown = TTestPathMap.GetSpecType('*.html/a'), '*.html/a');

  CheckTrue(stPrefix = TTestPathMap.GetSpecType('/*'), '/*');

  CheckTrue(stUnknown = TTestPathMap.GetSpecType('/**'), '/**');

  CheckTrue(stUnknown = TTestPathMap.GetSpecType('/*.html'), '/*.html');
end;

procedure TdjPathMapTests.TestUrlPattern;
var
  PS: TdjPathMap;

  MatchList: TStrings;
begin
  PS := TdjPathMap.Create;

  try
    (*
    Matching is performed in the following order
    Exact match.
    Longest prefix match.
    Longest suffix match.
    default.
    *)

    PS.AddUrlPattern('/', nil);
    PS.AddUrlPattern('/foo/*', nil);
    PS.AddUrlPattern('/prefix/*', nil);
    PS.AddUrlPattern('/prefix/more/*', nil);
    PS.AddUrlPattern('/absolute.html', nil);
    PS.AddUrlPattern('/absolute2.html', nil);
    PS.AddUrlPattern('*.suf', nil);
    PS.AddUrlPattern('*.suffix', nil);
    PS.AddUrlPattern('/app/*', nil);
    PS.AddUrlPattern('/app/special/*', nil);


    MatchList := PS.GetMatches('/prefix/absolute.html');
    try
      CheckEquals('/prefix/*', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    // prefix matches
    MatchList := PS.GetMatches('/foo/');
    try
      CheckEquals('/foo/*', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    // the bare prefix path also matches (Servlet semantics: '/foo/*' -> '/foo')
    MatchList := PS.GetMatches('/foo');
    try
      CheckEquals('/foo/*', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    MatchList := PS.GetMatches('/foo/bar');
    try
      CheckEquals('/foo/*', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    MatchList := PS.GetMatches('/foo/bar/baz');
    try
      CheckEquals('/foo/*', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    // no prefix match
    MatchList := PS.GetMatches('/foobar');
    try
      CheckEquals('/', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    // no prefix match
    MatchList := PS.GetMatches('/bar/foo');
    try
      CheckEquals('/', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    // absolute match
    MatchList := PS.GetMatches('/absolute.html');
    try
      CheckEquals('/absolute.html', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    // suffix match
    MatchList := PS.GetMatches('/absolute.suf');
    try
      CheckEquals('*.suf', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    // suffix match
    MatchList := PS.GetMatches('/absolute.suffix');
    try
      CheckEquals('*.suffix', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    // longest match
    MatchList := PS.GetMatches('/prefix/more/absolute.html');
    try
      CheckEquals('/prefix/more/*', MatchList[0]);
      CheckEquals('/prefix/*', MatchList[1]);
    finally
      MatchList.Free;
    end;

    // longest match
    MatchList := PS.GetMatches('/app/special/report');
    try
      CheckEquals('/app/special/*', MatchList[0]);
      CheckEquals('/app/*', MatchList[1]);
    finally
      MatchList.Free;
    end;

    MatchList := PS.GetMatches('/nomatch');
    try
      CheckEquals('/', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

  finally
    PS.Free;
  end;
end;

procedure TdjPathMapTests.TestMoreUrlPattern;
var
  PS: TdjPathMap;
  MatchList: TStrings;
begin
  PS := TdjPathMap.Create;
  try
    PS.AddUrlPattern('/*', nil);

    MatchList := PS.GetMatches('/something');
    try
      CheckEquals('/*', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;
  finally
    PS.Free;
  end;
end;

procedure TdjPathMapTests.TestDirUrlPattern;
var
  PS: TdjPathMap;
  MatchList: TStrings;
begin
  PS := TdjPathMap.Create;
  try
    PS.AddUrlPattern('/*', nil);

    MatchList := PS.GetMatches('/dir');
    try
      CheckEquals('/*', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;

    MatchList := PS.GetMatches('/dir/');
    try
      CheckEquals('/*', Trim(MatchList.Text));
    finally
      MatchList.Free;
    end;
  finally
    PS.Free;
  end;
end;

procedure TdjPathMapTests.TestGetPathInContext;
var
  P: string;
begin
  // root context: the whole (absolute) target
  CheckTrue(TdjPathMap.GetPathInContext('/', '', P));
  CheckEquals('/', P);
  CheckTrue(TdjPathMap.GetPathInContext('/a/b.json', '', P));
  CheckEquals('/a/b.json', P);
  CheckFalse(TdjPathMap.GetPathInContext('*', '', P), 'OPTIONS * is no path');
  CheckFalse(TdjPathMap.GetPathInContext('', '', P), 'empty target');

  // named context
  CheckTrue(TdjPathMap.GetPathInContext('/admin/x.json', 'admin', P));
  CheckEquals('/x.json', P);
  CheckTrue(TdjPathMap.GetPathInContext('/admin/a/b', 'admin', P));
  CheckEquals('/a/b', P);
  CheckTrue(TdjPathMap.GetPathInContext('/admin', 'admin', P));
  CheckEquals('/', P, 'bare context root');

  // targets outside the context are rejected, not cut by character count
  CheckFalse(TdjPathMap.GetPathInContext('/abcdefg/x.json', 'admin', P),
    'normalized form of /admin/../abcdefg/x.json');
  CheckEquals('', P);
  CheckFalse(TdjPathMap.GetPathInContext('/adminx/x.json', 'admin', P),
    'context name is only a prefix of the first segment');
  CheckFalse(TdjPathMap.GetPathInContext('/x/admin/x.json', 'admin', P));
  CheckFalse(TdjPathMap.GetPathInContext('/', 'admin', P));
  CheckFalse(TdjPathMap.GetPathInContext('/Admin/x.json', 'admin', P),
    'context names are case-sensitive');
end;

procedure TdjPathMapTests.TestNormalize;
var
  Normalized: string;
begin
  CheckTrue(TdjPathMap.Normalize('/foo/bar', Normalized));
  CheckEquals('/foo/bar', Normalized, 'plain path unchanged');

  CheckTrue(TdjPathMap.Normalize('/foo//bar', Normalized));
  CheckEquals('/foo/bar', Normalized, 'repeated slash collapsed');

  CheckTrue(TdjPathMap.Normalize('/foo/./bar', Normalized));
  CheckEquals('/foo/bar', Normalized, 'single dot segment dropped');

  CheckTrue(TdjPathMap.Normalize('/foo/../bar', Normalized));
  CheckEquals('/bar', Normalized, 'dot-dot pops the previous segment');

  CheckTrue(TdjPathMap.Normalize('/foo/bar/..', Normalized));
  CheckEquals('/foo', Normalized, 'trailing dot-dot pops the previous segment');

  CheckTrue(TdjPathMap.Normalize('/../../foo', Normalized));
  CheckEquals('/foo', Normalized, 'dot-dot above the root is absorbed, not escaped');

  CheckTrue(TdjPathMap.Normalize('/x.jsp;a=b', Normalized));
  CheckEquals('/x.jsp', Normalized, 'path parameter stripped');

  CheckTrue(TdjPathMap.Normalize('/admin/x;jsessionid=123/y', Normalized));
  CheckEquals('/admin/x/y', Normalized, 'path parameter stripped mid-path');

  CheckTrue(TdjPathMap.Normalize('', Normalized));
  CheckEquals('/', Normalized, 'empty target normalizes to root');

  CheckTrue(TdjPathMap.Normalize('/', Normalized));
  CheckEquals('/', Normalized, 'root stays root');

  CheckTrue(TdjPathMap.Normalize('*', Normalized));
  CheckEquals('*', Normalized, 'OPTIONS * request target is left alone');

  // the classic filter-bypass shapes from the P2 finding: all resolve to
  // the same canonical path a filter and its guarded component both see
  CheckTrue(TdjPathMap.Normalize('/admin/./x', Normalized));
  CheckEquals('/admin/x', Normalized);

  CheckTrue(TdjPathMap.Normalize('//admin/x', Normalized));
  CheckEquals('/admin/x', Normalized);

  // '..;' is still a dot-dot segment once the path parameter is stripped
  CheckTrue(TdjPathMap.Normalize('/admin/..;/abcdefg/x.json', Normalized));
  CheckEquals('/abcdefg/x.json', Normalized);

  // a trailing slash is dropped
  CheckTrue(TdjPathMap.Normalize('/admin/x.json/', Normalized));
  CheckEquals('/admin/x.json', Normalized);

  CheckTrue(TdjPathMap.Normalize('/admin/../admin/x', Normalized));
  CheckEquals('/admin/x', Normalized);
end;

procedure TdjPathMapTests.TestNormalizeRejectsControlChars;
var
  Normalized: string;
begin
  CheckFalse(TdjPathMap.Normalize('/foo' + #0 + 'bar', Normalized),
    'embedded NUL rejected');

  CheckFalse(TdjPathMap.Normalize('/foo' + #10 + 'bar', Normalized),
    'embedded LF rejected');

  CheckFalse(TdjPathMap.Normalize('/foo' + #127 + 'bar', Normalized),
    'embedded DEL rejected');
end;

end.

