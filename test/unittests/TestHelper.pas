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

unit TestHelper;

{$IFDEF FPC}{$MODE DELPHI}{$ENDIF}

interface

const
  LOG_LEVEL = 'trace';

function UseConsoleTestRunner: Boolean;

procedure ConfigureLogging;

procedure RegisterUnitTests;

implementation

uses
  ConfigAPITests,
  {$IFDEF DARAJA_TEST_HTTPS}
  HttpsTests,
  {$ENDIF DARAJA_TEST_HTTPS}
  djAbstractConfigTests,
  djAbstractConnectorTests,
  djContextConfigTests,
  djContextHandlerTests,
  djCorsFilterTests,
  djDefaultWebComponentTests,
  djFileUploadHelperTests,
  djGenericHolderTests,
  djGenericWebComponentTests,
  djGenericWebFilterTests,
  djGlobalTests,
  djHandlerCollectionTests,
  djHandlerWrapperTests,
  djInitParametersTests,
  djNCSALogFilterTests,
  djLifeCycleTests,
  djServerBaseTests,
  djPathMapTests,
  djWebAppContextTests,
  djWebComponentHandlerTests,
  djWebComponentHolderTests,
  djWebFilterTests,
  djWebFilterChainTests,
  djWebFilterMappingTests,
  MalformedRequestTests,
  ServerLimitTests,
  rsRestfulTests,
  djGlobal,
  TestSessions,
  djLogOverSimpleLogger,
  SimpleLogger,
  {$IFDEF FPC}testregistry,fpcunit{$ELSE}TestFramework{$ENDIF};

function UseConsoleTestRunner: Boolean;
begin
  Result := ParamCount > 0;
end;

procedure ConfigureLogging;
begin
  {$IFDEF DARAJA_LOGGING}
  SimpleLogger.Configure('defaultLogLevel', LOG_LEVEL);
  SimpleLogger.Configure('showDateTime', 'true');
  {$ENDIF DARAJA_LOGGING}
end;

{$IFDEF FPC}
procedure RegisterUnitTests;
var
  Tests: TTestSuite;
begin
  Tests := TTestSuite.Create(DWF_SERVER_FULL_NAME);
  Tests.AddTest(TTestSuite.Create(TdjLifeCycleTests));
  Tests.AddTest(TTestSuite.Create(TdjPathMapTests));
  Tests.AddTest(TTestSuite.Create(TdjAbstractConfigTests));
  Tests.AddTest(TTestSuite.Create(TdjContextConfigTests));
  Tests.AddTest(TTestSuite.Create(TdjGenericHolderTests));
  Tests.AddTest(TTestSuite.Create(TdjGenericWebComponentTests));
  Tests.AddTest(TTestSuite.Create(TdjGenericWebFilterTests));
  Tests.AddTest(TTestSuite.Create(TdjGlobalTests));
  Tests.AddTest(TTestSuite.Create(TdjInitParametersTests));
  Tests.AddTest(TTestSuite.Create(TdjHandlerCollectionTests));
  Tests.AddTest(TTestSuite.Create(TdjHandlerWrapperTests));
  Tests.AddTest(TTestSuite.Create(TdjContextHandlerTests));
  Tests.AddTest(TTestSuite.Create(TdjServerBaseTests));
  Tests.AddTest(TTestSuite.Create(TdjAbstractConnectorTests));
  Tests.AddTest(TTestSuite.Create(TdjWebComponentHolderTests));
  Tests.AddTest(TTestSuite.Create(TdjWebComponentHandlerTests));
  Tests.AddTest(TTestSuite.Create(TdjWebAppContextTests));
  Tests.AddTest(TTestSuite.Create(TdjWebFilterTests));
  Tests.AddTest(TTestSuite.Create(TdjWebFilterChainTests));
  Tests.AddTest(TTestSuite.Create(TdjWebFilterMappingTests));
  // optional features
  Tests.AddTest(TTestSuite.Create(TdjDefaultWebComponentTests));
  Tests.AddTest(TTestSuite.Create(TdjNCSALogFilterTests));
  Tests.AddTest(TTestSuite.Create(TdjFileUploadHelperTests));
  Tests.AddTest(TTestSuite.Create(TdjCorsFilterConfigTests));
  Tests.AddTest(TTestSuite.Create(TrsRestfulUnitTests));

  // Integration suites: these start a real HTTP server on the loopback
  // interface. They run in every runner (console and GUI). Set the
  // DARAJA_SKIP_SERVER_TESTS define to exclude them on environments where
  // binding a listening socket is not possible.
  {$IFNDEF DARAJA_SKIP_SERVER_TESTS}
  Tests.AddTest(TTestSuite.Create(TSessionTests));
  Tests.AddTest(TTestSuite.Create(TAPIConfigTests));
  Tests.AddTest(TTestSuite.Create(TdjFileUploadServerTests));
  Tests.AddTest(TTestSuite.Create(TdjCorsFilterServerTests));
  Tests.AddTest(TTestSuite.Create(TrsRestfulServerTests));
  Tests.AddTest(TTestSuite.Create(TMalformedRequestTests));
  Tests.AddTest(TTestSuite.Create(TServerLimitTests));
  {$IFDEF DARAJA_TEST_HTTPS}
  Tests.AddTest(TTestSuite.Create(THttpsTests));
  {$ENDIF DARAJA_TEST_HTTPS}
  {$ENDIF DARAJA_SKIP_SERVER_TESTS}

  RegisterTest('', Tests);
end;
{$ELSE}
procedure RegisterUnitTests;
begin
  RegisterTests('', [TdjLifeCycleTests.Suite]);
  RegisterTests('', [TdjPathMapTests.Suite]);
  RegisterTests('', [TdjAbstractConfigTests.Suite]);
  RegisterTests('', [TdjContextConfigTests.Suite]);
  RegisterTests('', [TdjGenericHolderTests.Suite]);
  RegisterTests('', [TdjGenericWebComponentTests.Suite]);
  RegisterTests('', [TdjGenericWebFilterTests.Suite]);
  RegisterTests('', [TdjGlobalTests.Suite]);
  RegisterTests('', [TdjInitParametersTests.Suite]);
  RegisterTests('', [TdjHandlerCollectionTests.Suite]);
  RegisterTests('', [TdjHandlerWrapperTests.Suite]);
  RegisterTests('', [TdjContextHandlerTests.Suite]);
  RegisterTests('', [TdjServerBaseTests.Suite]);
  RegisterTests('', [TdjAbstractConnectorTests.Suite]);
  RegisterTests('', [TdjWebComponentHolderTests.Suite]);
  RegisterTests('', [TdjWebComponentHandlerTests.Suite]);
  RegisterTests('', [TdjWebAppContextTests.Suite]);
  RegisterTests('', [TdjWebFilterTests.Suite]);
  RegisterTests('', [TdjWebFilterChainTests.Suite]);
  RegisterTests('', [TdjWebFilterMappingTests.Suite]);
  // optional features
  RegisterTests('', [TdjDefaultWebComponentTests.Suite]);
  RegisterTests('', [TdjNCSALogFilterTests.Suite]);
  RegisterTests('', [TdjFileUploadHelperTests.Suite]);
  RegisterTests('', [TdjCorsFilterConfigTests.Suite]);
  RegisterTests('', [TrsRestfulUnitTests.Suite]);

  // Integration suites: these start a real HTTP server on the loopback
  // interface. They run in every runner (text and GUI). Set the
  // DARAJA_SKIP_SERVER_TESTS define to exclude them on environments where
  // binding a listening socket is not possible.
  {$IFNDEF DARAJA_SKIP_SERVER_TESTS}
  RegisterTests('', [TSessionTests.Suite]);
  RegisterTests('', [TAPIConfigTests.Suite]);
  RegisterTests('', [TdjFileUploadServerTests.Suite]);
  RegisterTests('', [TdjCorsFilterServerTests.Suite]);
  RegisterTests('', [TrsRestfulServerTests.Suite]);
  RegisterTests('', [TMalformedRequestTests.Suite]);
  RegisterTests('', [TServerLimitTests.Suite]);
  {$IFDEF DARAJA_TEST_HTTPS}
  RegisterTests('', [THttpsTests.Suite]);
  {$ENDIF DARAJA_TEST_HTTPS}
  {$ENDIF DARAJA_SKIP_SERVER_TESTS}
end;
{$ENDIF}

end.
