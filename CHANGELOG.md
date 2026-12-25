# Changelog

All notable changes to the Daraja HTTP Framework are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).
Releases are tagged `vMAJOR.MINOR.PATCH` and published at
<https://github.com/michaelJustin/daraja-framework/releases>.

## [Unreleased]

### Internal

- Version constant set to `3.7.0-SNAPSHOT`.

## [3.6.0] - 2026-12-25

### Security

- Requests with an ambiguous body length are answered with 400 before the body
  is read, and the connection is closed. This protects against request
  smuggling behind a proxy. Refused are `Content-Length` together with
  `Transfer-Encoding`, repeated headers, a `Content-Length` which is not a
  decimal number, any `Transfer-Encoding` other than `chunked`, and white space
  around these header names. An invalid `Content-Length` was answered with 411
  before. (#594)
- An HTTP/1.1 request without `Host` header was answered with 400, but the Web
  Component was still called, and its content was sent after the headers of the
  400 response. The request is no longer handled. (#595)
- If a read timeout occurs in the request headers, the connection is closed.
  Before, the request was processed with incomplete headers. (#584)
- `TdjHTTPServer.MaxSessions` limits the number of HTTP sessions. While the
  limit is reached, requests which need a new session are answered with 503,
  existing sessions are not affected, and a warning is logged at most once per
  minute. The default is 0 (no limit). (#585)
- `TdjHTTPServer.ReadTimeout` closes connections on which the client sends
  nothing for the given time, and `TdjHTTPServer.MaxRequestBodySize` answers
  requests with a larger body with 413, also if the body is chunked. Both are
  off by default (0). (#584)

### Added

- CORS filter (optional): `TdjCorsFilter` in `source/optional/djCorsFilter.pas`
  lets browser applications from other origins use a server. It is configured
  with init parameters, allows no origin by default, and answers preflight
  requests. `demo/20_restful` shows it with a web page from another
  origin. (#582, #590)

### Changed

- A context with sessions enabled no longer creates a session for a request
  which no component handles (404). (#585)
- The compiler shows a warning if Indy is older than 10.6.3.15, which is the
  recommended version. Older versions still work, see the README for the
  minimum.
- After an exception, the error response keeps the CORS headers
  (`Access-Control-*` and `Vary`) which a filter or component has set. All
  other headers are removed as before. Without them, a browser reported a CORS
  error to scripts of other origins, in place of the 500 response. (#582)
- The file upload helper unit `djFileUploadHelper` has moved from the file
  upload demo to `source/optional`, with a reworked `multipart/form-data`
  parser (RFC 7578). The handler method now receives a `TdjUploadPart` (field
  name, file name, content type, content stream) in place of an Indy message
  decoder and a memory stream, so existing handlers must be adapted. New:
  `quoted-printable` and `base64` parts are decoded, field and file names can
  contain non-ASCII characters, and a malformed request raises
  `EdjFileUploadException`. (#580)

### Fixed

- File upload demo: a line containing only `.` in an uploaded file cut the file
  off and dropped all files after it, and a line starting with `..` lost a
  dot. A request body without a closing boundary caused an endless loop, and
  now raises an exception. (#578)

### Internal

- Version constant set to `3.6.0`.
- Lazarus projects for the demos 07, 16 and 17. Demos 16 and 17 did not compile
  with Free Pascal, and now use `fpjson` there. Demos 09, 13, 16 and 17 now
  also compile on Linux, and all Lazarus demos load `cthreads` there; without
  it they stopped at startup. The project groups are complete, and CI compiles
  all demos with a Lazarus project. (#583)

## [3.5.0] - 2026-11-29

### Security

- Filter bypass through the context path. The context was chosen from the
  raw request target, before `.`/`..` segments and `;` path parameters were
  cleaned up, and the web component handler then cut a fixed number of
  characters off the cleaned target without checking that it still started
  with the context name. A request that stepped out of its context, such as
  `/admin/../abcdefg/x.json` (also with `%2e%2e` or `..;`), reached a
  `*.json` or default (`/`) component of `admin` with the relative path
  `efg/x.json`, which a filter on `/*` did not match (200 instead of 403).
  The context is now chosen from the normalized target, and the context is
  stripped only after checking the prefix on a segment boundary (new
  `TdjPathMap.GetPathInContext`). A target that has left a context is
  handled by the context it addresses, or answered with 404. (#571)
- The bare context root (`/admin` or `/admin/`) skipped all filters,
  because its path inside the context was empty. It is now `/`, so filters
  mapped to `/*` apply to it. (#571)
- `TdjDefaultWebComponent` (optional) also stripped the context from the raw
  `Request.Document` by character count. It now uses the normalized path
  inside the context as well. (#571)
- `TdjDefaultWebComponent` (optional) served a file whose name Windows reads
  differently from the path that web filters were matched against. With a
  filter on `/private/*`, `GET /test/x%5C..%5Cprivate%5Csecret.txt` returned
  `webapps/test/private/secret.txt` (an encoded `\` is a path separator to
  Windows but not to the filter). The component now answers 404 for a path
  that contains `\` or `:`, or has a segment ending with `.` or a space
  (which Windows drops), on every platform. (#573)
- `TdjDefaultWebComponent` (optional) served `/test/PRIVATE/secret.txt` past
  a filter on `/private/*` on Windows, because filters match paths
  case-sensitively (as the Servlet specification requires) and Windows
  opens files case-insensitively, and also by 8.3 short name. Like Tomcat's
  case check and Jetty's alias check, the component now serves a file on
  Windows only if every segment of the request path equals the stored name,
  and answers 404 otherwise. (#573)
- Session IDs were predictable. Indy's default session list builds them from
  `Random` after calling `Randomize`, which reseeds from the clock on every
  call. The new `TdjHTTPSessionList`, which `TdjHTTPServer` now uses, takes
  256 bits from the operating system's CSPRNG (`RtlGenRandom` on Windows,
  `/dev/urandom` elsewhere) and writes them as 64 hex characters. (#573)
- The session cookie had no attributes besides `Path`. It now has
  `HttpOnly` and `SameSite=Lax`, and `Secure` when the request came in over
  TLS. New `TdjHTTPServer` properties `SessionCookieHttpOnly`,
  `SessionCookieSameSite` and `SessionCookieSecure` (set it behind a
  TLS-terminating proxy) change this. The attributes are set on sessions
  created by `GetSession`, by contexts created with sessions enabled, and by
  Indy's `AutoStartSession`. This uses `TIdCookie.SameSite`, which Indy has
  had since April 2023. (#573)
- `TdjNCSALogFilter` (optional) wrote the client-controlled request values
  into its access-log line unescaped. The user name from an
  `Authorization: Basic` header can contain line breaks, so a client could
  forge log entries. A `"` could shift the line's fields, and an ESC could
  start a terminal escape sequence for whoever reads the console. The user
  name, method, URI and version are now escaped the way Apache httpd does:
  `"` → `\"`, `\` → `\\`, control characters → `\xHH`. The line is built by
  the new `FormatNCSALogLine`, the escaping is available as `NCSAEscape`,
  and both are covered by the new `djNCSALogFilterTests` suite. (#563)
- `djGlobal.HTMLEncode` now also escapes `'` (as `&#39;`). It escaped only
  `<`, `>`, `&` and `"`, so application code that used it for a
  single-quoted attribute value (`value='...'`) could be broken out of with
  a `'` (cross-site scripting). The framework's own uses were element text
  and unaffected. It also sizes its result exactly instead of allocating six
  times the input, and returns the input unchanged when there is nothing to
  escape. Its doc comment now says which contexts it is safe for. (#562)

### Added

- RESTful web component (optional, from the archived
  [daraja-restful](https://github.com/michaelJustin/daraja-restful) project):
  `TdjRestfulComponent` in `source/optional/rsRestfulComponent.pas`, with
  `rsRoute`, `rsConfiguration` and `rsMediaTypes`. It routes requests by path
  template (`orders/{id}`), HTTP method, `Content-Type` and `Accept`. Compared
  with daraja-restful:
  - Accept negotiation follows RFC 7231: `*/*`, `type/*`, a missing `Accept`
    header and `q=` weights work. A route that produces `application/json`
    used to answer 404 to curl's `Accept: */*`. No acceptable route gives 406,
    no route for the request's `Content-Type` gives 415.
  - Path parameters are passed to the handler separately (new third handler
    parameter `PathParams`). They were added to `Request.Params` after the
    query parameters, so `/orders/42?orderId=999` reached the handler as
    order 999.
  - Exceptions in a handler propagate to the framework: logged, generic 500
    page, context `ErrorHandler`. The exception class and message used to go
    to the client.
  - A method that is not a standard HTTP method gives 501 (it was a 500 from
    a nil lookup). A path with routes for other methods only gives 405 with
    an `Allow` header, regardless of `Accept`. OPTIONS without a route
    answers with `Allow`, HEAD falls back to the GET route.
  - Routes are matched against `TdjServerContext.PathInContext`, not against
    `Request.Document` with the context cut off by character count. A
    trailing slash, `..` segments and repeated slashes no longer matter, and
    a target that leaves the context is not routed. Route paths are now paths
    inside the context, including the component's mapping (`/api/orders` for
    a component mapped to `/api/*`).
  - The component's own error responses are JSON when the client prefers
    JSON, or accepts JSON and HTML equally and the component produces JSON.
  - Duplicate routes are detected (the old check compared interface
    references and never matched), more literal paths win over templates
    (`orders/new` before `orders/{id}`), and logging uses slf4p's format
    arguments.

  Covered by the new suites `TrsRestfulUnitTests` and
  `TrsRestfulServerTests`, with a regression test for each of the bugs
  above. `demo/20_restful` is a JSON CRUD API built on it. (#572)
- `TdjServerContext.PathInContext`: the normalized request path inside the
  context (always starting with `/`), which filters and components are
  matched against. Code that dispatches on the path should use it instead of
  parsing `Request.Document`. (#571)
- Start-up banner: on `Server.Start`, console applications now print "daraja"
  as ASCII art followed by `HTTP server framework <version>`. It is written at
  most once per process and only when `System.IsConsole` is true. Disable it
  with `TdjServer.ShowBanner := False`. The text is available via
  `djGlobal.GetServerBanner`. (#554)

### Changed

- Requires slf4p 1.2.0, for its `ILogger` overloads that take format
  arguments and an exception
  ([slf4p#97](https://github.com/michaelJustin/slf4p/issues/97)).
- Requires an Indy build from April 2023 or later, for
  `TIdCookie.SameSite` (session cookie attributes). Every 10.6.3 build has
  it; a 10.6.2 snapshot from before April 2023 no longer compiles. (#573)

### Fixed

- When a Web Component or Web Filter raised an exception after it had
  started writing its response, the 500 response kept what it had already
  set: a stale `Content-Length` (so the error page arrived truncated, or the
  client waited for bytes that never came), its `Content-Type` (e.g. an HTML
  error page labelled `application/json`), its custom headers, and, for a
  filter, its partial body. The response is now reset before the 500 page is
  written, and a context's `ErrorHandler` also starts from a clean response.
  If the headers were already sent (a streaming component), the connection
  is closed instead of appending an error page to the partial body. The new
  unit `djErrorResponse` holds the shared reset and 500-page code, also used
  by `TdjHTTPConnector`. (#564)

### Internal

- The `ResponseNo` value that marks a request no handler has answered yet
  (`-1`, a Daraja convention rather than an Indy one) is now the named
  constant `HTTP_NOT_HANDLED` in `djHTTPConstants`. It's used by
  `TdjHTTPConnector`, `TdjHandlerList` and `TdjDefaultHandler`.
  `TdjHandlerList` previously tested `> 0` / `< 0` for the same value. No
  behavior change. (#555)
- Parametrized logging for the five log calls that also pass an exception
  (`TdjWebComponentHandler`, `TdjWebComponentContextHandler`,
  `TdjWebComponentHolder` and `TdjWebFilterHolder`). They built the message
  before the logger checked the level; they now use slf4p's
  format-arguments-plus-exception overloads. The logged text is unchanged.
  (#559)
- Version constant set to `3.5.0`.

## [3.4.0] - 2026-10-14

### Security

- `demo/13_entra_msgraph` (Entra ID / Microsoft Graph sign-in) hardened its
  PKCE and `state` handling. The code verifier is now 32 bytes from
  OpenSSL's random generator, 43 characters (the RFC 7636 minimum), instead
  of 12 characters cut from a GUID string, and `state` is 128 random bits.
  The redirect handler now rejects a callback when no authorization request
  is pending (previously a missing `state` parameter matched the empty
  session value), and removes `state` and the code verifier from the
  session once used. The authorize request's query values are URL-encoded,
  and OpenSSL is loaded once at startup instead of on every request.
  (#557)

### Added

- `TdjServer.StrictStart` (default `False`): an opt-in fail-fast startup
  mode. Today, a broken context or a Web Component whose `Init` raised is
  logged and swallowed, so `Server.Start` reports success regardless. With
  `StrictStart` enabled, a startup failure anywhere in the handler tree now
  raises out of `Server.Start` instead. Must be set before `Start`; setting
  it on an already-started server raises. (#432)
- `TdjContextHandler.ErrorHandler` now actually works: when a Web Component
  or Web Filter raises an unhandled exception, and an `ErrorHandler` is set
  on the context, it is invoked in place of the framework's default generic
  500 response, with the failure detail (status code, exception class and
  message) available via new `TdjServerContext` properties
  (`LastErrorStatusCode`/`LastErrorExceptionClass`/`LastErrorExceptionMessage`).
  Previously the field was stored but never invoked. No `ErrorHandler`
  configured, or the handler itself raising, falls back to exactly today's
  generic response — no behavior change for contexts that don't opt in. See
  `demo/19_error_handler` for a runnable example. (#528)

### Fixed

- `TdjContextHandler.ContextMatches` now matches a named context's bare path
  with no trailing slash (e.g. `/app` for a context registered as `"app"`) —
  previously only `/app/...` matched and the bare path 404'd. This follows
  the Servlet spec's request path matching rule (exact match, or prefix
  followed by `/`), the same rule `TdjPathMap` already applies for `/foo/*`
  patterns matching bare `/foo`. (#544)
- `demo/13_entra_msgraph`: the Free Pascal build read the access token
  through an uninitialized variable instead of the parsed JSON, and both
  builds leaked the parsed JSON object. (#557)

### Documentation

- New `SECURITY.md`: a hardening guide for running Daraja where untrusted
  clients can reach it — resource limits through the connector's Indy
  server, session growth, URL patterns vs. authorization, the
  single-instance threading rule, error-page verbosity, and the caveats of
  the optional units.
- Added `COMMERCIAL-LICENSE.txt`, the commercial license text (v1.0), next
  to the AGPL `LICENSE`, so the dual licensing is visible in the
  repository.
- New illustrated page, [How a web request reaches your Pascal
  code](https://michaeljustin.github.io/daraja-framework/request-path.html),
  that follows one request through the framework's building blocks, for
  developers new to HTTP. Linked from the README and the API reference.
- The Getting Started guide is updated for 3.4.0: Indy 10.6.3, Lazarus 4.x
  / FPC 3.2.2 named as a supported environment, and the
  `demo/commons` → `demo/common` path typo fixed.
- `demo/13_entra_msgraph/readme.md` now covers configuring the Microsoft
  Entra app registration and shows the consent dialog.

### Internal

- New test coverage: `TdjWebFilterChain.DoFilter`'s zero-filter, short-circuit
  (a filter that never calls `Next.DoFilter`) and mid-chain-exception paths,
  and `TdjWebFilterMapping.AppliesTo`'s URL-pattern matching. (#503)
- New test coverage: connector/server lifecycle — `TdjHTTPConnector`'s
  bind/activate on `Start`, deactivate on `Stop`, socket release on `Destroy`,
  double-start and stop-when-never-started as no-ops, and mutating `Port`
  while running leaving the live binding untouched; `TdjServerBase.Handle`'s
  guard on the wrapped handler's own started state. (#504)
- New test coverage: `TdjHandlerWrapper.GetSession`'s three branches —
  returning an existing session as-is, returning `nil` when absent and
  `Create` is `False`, and creating a new session via the HTTP server's
  `CreateSession` when absent and `Create` is `True`. (#505)
- New test coverage: the shared `TdjGenericHolder`/`TdjGenericWebComponent`/
  `TdjGenericWebFilter` base classes reused by every web-component and
  web-filter holder subclass — the `Init(Config)`/`Config` contract, and
  `TdjGenericWebComponent`'s own (previously untested) `GetSession`. (#506)
- New test coverage: `djGlobal.HTMLEncode`'s character escaping and
  `TdjInitParameters`'s case-sensitive key contract; audited
  `djPlatform`/`djHTTPConstants` and confirmed they're low-risk
  constant/wrapper units with no code of their own left to test. (#507)
- New test coverage: `TdjAbstractConfig`'s full contract — missing-key
  lookup, case-sensitive parameter names, duplicate-key rejection,
  `GetInitParameterNames`, `SetContext`'s nil/same-context/different-context
  rules, and the `Name` property; `TdjContextConfig`'s inherited behavior and
  `IContextConfig` conformance. This closes out the coverage audit from
  #502. (#508)
- 13 log calls in five units built their message by string concatenation
  even when the level was disabled; they now use `ILogger`'s
  `(AFormat, AArgs)` overloads. `rsNoPathMapMatchFoundFor` gains a `%s`
  placeholder. Five calls that also pass an `Exception` are still
  eager-built, because `ILogger` has no overload for format arguments
  plus an exception; that is tracked in #559. (#552)
- The Delphi unit-test project (`Unittests.dproj`) is built with range
  checks enabled, and its unit references are fixed.
- Removed the manual-only Linux Doxygen CI workflow.
- Version constant set to `3.4.0`.

## [3.3.0] - 2026-09-23

### Security

- `TdjWebComponentHandler.InvokeService`'s 500 response no longer discloses
  the component class name, the exception class name, or the exception
  message by default — the body is now generic
  (`500 Internal Server Error`) unless `DARAJA_PROJECT_STAGE_DEVELOPMENT` is
  defined, matching the existing gating of the stack-trace block. The full
  detail (component/exception class and message, plus stack trace when
  available) is now always logged server-side via the framework logger,
  regardless of what the client response discloses. (#520)
- `TdjHTTPServer.MyOnException` and `TdjHTTPConnector.OnCommand` now log a
  malformed request line (`EIdHTTPErrorParsingCommand`) and a client that
  dribbles or never finishes a request (`EIdReadTimeout`, e.g. Slowloris) at
  `Debug` instead of `Warn`/`Error`, since spraying malformed requests could
  otherwise inflate the log volume for free. Every other exception keeps its
  existing level. (#521)
- `TdjHTTPConnector.OnCommand` left `ResponseNo` at `-1` when it swallowed an
  exception from request handling, which depending on Indy's handling of an
  invalid status could send the client an empty or malformed response
  instead of a clean 500. It now sets `ResponseNo := 500` with the same
  generic, detail-free body as `TdjWebComponentHandler.InvokeService`'s
  default error page. (#517)
- The request target is now normalized once, centrally, before routing:
  `.`, `..` and repeated `/` are collapsed by path segment, and a
  Servlet-style `;`-parameter is stripped, before a filter's or component's
  URL pattern is matched against it. A target carrying an embedded NUL or
  other raw control byte is rejected with `400` instead of reaching
  routing. This also fixes a real bypass: `TdjWebComponentHandler.Handle`
  used to match a filter's prefix pattern against the raw,
  context-prefixed target while matching the guarded component against the
  context-stripped path, so a prefix-pattern filter (e.g. `/secure/*`)
  silently never applied on any non-root context. (#530)

### Added

- `TdjWebComponentHolder.LoadOnStartup`: an integer property, mirroring the
  Servlet spec's `load-on-startup` element, that controls the order in which
  Web Components are initialized when their context starts — lower values
  first, ties (including the default, 0) broken by registration order. (#492)
- A negative `LoadOnStartup` now defers initialization of a Web Component
  until the first request that matches it, instead of starting it eagerly at
  context start. Concurrent first requests are safe (only one triggers
  `Init`); if that `Init` raises, the triggering request gets a `500`
  response and the component is retried, not permanently unavailable, on the
  next request. (#496)
- `TdjWebComponent.OnGetETag`: an overridable method, alongside
  `OnGetLastModified`, that lets a Web Component supply an ETag for
  conditional GET/HEAD. When a request carries `If-None-Match`, it alone
  decides whether the response is `304 Not Modified`, per RFC 7232 Section
  3.3; `If-Modified-Since` is only consulted when the request has no
  `If-None-Match`. Matching is weak (a leading `W/` is ignored on either
  side), and `If-None-Match: *` matches any current representation. (#430)

### Changed

- `TdjWebComponent.OnOptions` now defaults to `200` with an `Allow` header
  listing the HTTP methods the component supports (i.e. the `On*` handlers it
  overrides, plus the implied `HEAD`), and no response body, instead of
  `405 Method Not Allowed`. A `405` response — whether from a not-overridden
  handler or set explicitly — now also carries the same `Allow` header. (#429)
- Replaced the single `EWebComponentException` with an exception hierarchy:
  `EDarajaException` is now the common base, with `EDarajaConfigException`,
  `EDarajaMappingException` and `EDarajaLifecycleException` for configuration,
  registration/mapping and lifecycle errors respectively, so callers can
  distinguish the cause of a failure. `EWebComponentException` is removed;
  code catching it should catch `EDarajaException` or one of the specific
  subclasses instead. (#435)

### Fixed

- `TdjLifeCycle.Start` could run `DoStart` twice for the same instance when
  two threads called `Start` concurrently before either had finished; it now
  re-checks the started state after acquiring its lock. (#496)
- A `TdjWebComponent.Init` exception during `TdjWebComponentHolder.DoStart`
  was swallowed, leaving the holder marked as started with a half-initialized
  component instead of stopped; it now propagates so the holder is correctly
  left not started. (#496)
- A `304 Not Modified` response from `TdjWebComponent`'s conditional GET/HEAD
  handling omitted the `Date` and `Last-Modified` headers that a `200`
  response to the same request would have carried; it now sends both (and
  `ETag`, if the component supplies one), per RFC 7232 Section 4.1. (#430)
- A failed `TdjLifeCycle.Start` left `FStarted` / `FStopped` at their
  pre-`Start` values without undoing whatever `DoStart` had partially started
  (e.g. connectors already bound before a later one failed), so `Destroy`'s
  `if IsStarted then Stop` never reached them and they leaked for the
  lifetime of the process. `Start` now best-effort rolls back via `DoStop` on
  a `DoStart` failure before re-raising the original exception. (#498)
- `TdjStatisticsFilter.DoFilter` dereferenced `Request.Session.Content`
  unconditionally, so a context without auto-sessions enabled (or a client
  with no session cookie) crashed with an access violation on every
  request. It now raises a clear `EDarajaConfigException` explaining that
  the filter's context must be created with sessions enabled, instead of
  AVing. (#516)

### Internal

- `HTTPTestCase` (test helper base class): extracted the URL-normalization
  logic duplicated across nearly every `Check*` method into `ResolveURL`,
  and the `hoNoProtocolErrorException` toggle duplicated across nine methods
  into `AllowErrorResponseCodes`. No behavior change. (#509)
- New test coverage: `TdjHandlerCollection`'s per-handler exception isolation
  on `Start`/`Handle`, and its start/stop-on-mutation behavior in
  `AddHandler`/`RemoveHandler`; `TdjContextHandler.ContextMatches`'
  path-prefix and connector-name whitelist matching. (#501)
- `TdjWebComponent` and `TdjWebFilter` doc comments now spell out the
  single-instance threading contract (one instance per registered
  component/filter, shared across all concurrent request threads — do not
  keep per-request state in instance fields); the getting-started guide's
  "Web Components and multi-threading" section was fixed (a broken code
  example) and expanded to match. (#513)
- `TdjPathMap.Matches`'s unreachable `stUnknown` branch now asserts (debug
  builds only, via `{$IFDEF DEBUG}`) instead of raising a bare `Exception`,
  so a future bug here would surface as a routing 404 rather than an
  uncaught exception turning into a 500. No behavior change: registration
  already rejects `stUnknown` patterns (#422), so the branch stays
  unreachable in practice. (#519)
- Version constant set to `3.3.0`. (#515)

## [3.2.0] - 2026-09-09

### Security

- `TdjDefaultWebComponent` rejects path traversal: `..`/`.` in the requested
  path are resolved and the result is verified to stay inside the static
  content directory, otherwise a 404 is returned. (#419)

### Added

- `TdjServer.RemoveConnector` removes a previously added connector (stopping it
  first if the server is running), and `TdjServer.GetConnector(Index)` returns
  the connector at a position so the connectors can be enumerated together with
  `ConnectorCount`. (#433)

### Changed

- `TdjServer.AddConnector`: adding a second connector for a `host:port` that is
  already registered now raises `EWebComponentException` with a clear message
  instead of letting a raw `EListError` escape, matching `TdjServer.Add`
  (context) and the web-filter name check. (#433)
- `TdjDefaultWebComponent` serves every static file the same way: it sets
  `Content-Disposition: inline` and hands the file to Indy's `SmartServeFile`,
  instead of special-casing `text/html` with a plain content stream. HTML
  responses therefore gain conditional GET (`304 Not Modified`),
  `Last-Modified` and the OS file-transfer fast path, and still render in the
  browser rather than being offered as a download. (#466)
- `TdjWebComponent.OnHead` is derived from the GET handler instead of always
  responding `405 Method Not Allowed`. A component which overrides `OnGet` now
  answers `HEAD` requests with the GET headers — including the `Content-Length`
  the GET would have produced and the `OnGetLastModified` conditional handling
  — and no body. A component which overrides neither still returns 405. Note
  that the GET handler runs in full for a `HEAD` request, so its cost and any
  side effects apply; override `OnHead` to handle `HEAD` separately. (#428)
- `TdjWebComponent.Service`: an unrecognised HTTP method now responds
  `501 Not Implemented` instead of falling through to 404. (#423)
- `TdjPathMap`: a prefix pattern `/foo/*` now also matches the bare path
  `/foo`, following Servlet path-mapping semantics. Suffix (`*.ext`) matching
  stays case-sensitive as the spec intends. (#427)
- `TdjWebComponentHandler.AddWebFilter` validates the URL pattern when the
  filter is registered, so an invalid pattern fails at registration time
  instead of raising during request handling. (#422)
- Registering a second web filter with a name that is already in use now
  raises `EWebComponentException` with a clear message instead of letting a
  raw `EListError` escape. (#421)
- The fallback 404 page from `TdjHandlerList` is now a well-formed minimal
  HTML document with a `text/html` content type and the HTML-encoded target
  (previously it had empty status text and no content type). (#431)
- **Breaking:** `GetInitParameterNames` on `IContext`, `IWebComponentConfig`,
  `IContextConfig` and `IWebFilterConfig` now returns a `TdjStringArray`
  (`array of string`, returned by value) instead of a `TList<string>` that the
  caller had to free. Callers replace `L := Config.GetInitParameterNames; try
  ... finally L.Free; end;` with a plain `for Name in Config.GetInitParameterNames
  do`. (#436)
- **Breaking:** `TdjLifeCycle.Started` and `TdjLifeCycle.Stopped` are now
  read-only properties (they were read/write, and writing one silently flipped
  the other). Use `Start` / `Stop` to change lifecycle state, or `IsStarted` /
  `IsStopped` to query it. The protected guards `CheckStarted` / `CheckStopped`
  are renamed `CheckNotStarted` / `CheckNotStopped` — they raise when the
  lifecycle is *already* in that state, and the old names read like the opposite
  assertion. (#438)
- The holder and mapping list types (`TdjWebComponentHolders`,
  `TdjWebFilterHolders`, `TdjWebComponentMappings`, `TdjWebFilterMappings`) now
  have a parameterless `Create` that applies the Delphi 2009 `TObjectList<T>`
  comparer workaround internally, so call sites no longer repeat
  `Create(TComparer<T>.Default)`. `TdjWebComponentMappings` and
  `TdjWebFilterMappings` are classes now, not bare aliases. (#466)
- `TdjHandlers` (`TList<IHandler>`) moved from `djInterfaces` to
  `djHandlerCollection`, its only user; `djInterfaces` no longer pulls in
  `Generics.Collections`. (#466)
- `TdjWebComponentHandler.GetFilterChain` moved from `strict private` to
  `protected`, joining `FindComponent` / `AddMapping` as documented extension
  points. (#465)

### Removed

- `IContext.Init` / `TdjContext.Init(const Config: IContextConfig)`. It was
  never called anywhere in the framework and carried a `TODO` questioning
  whether overwriting the config field was safe; the API docs implied a context
  lifecycle step that does not exist. (#426, #446)
- The never-completed "map a web filter to a named web component" machinery
  (`TdjMultiMap`, `TdjWebFilterMapping.WebComponentNames`, the name branch of
  the filter chain). It had no public API and had been dead since June 2024.
  This also removes the shared-object-ownership hazard behind #411. (#425, #411)
- `TdjServer.DoStart`: redundant nested `try..except`. (#440)
- `TdjContext.ValidateContextPath`: the two `Assert` lines; the character
  whitelist below already rejects `/` and `\` in every build. (#449)
- Dead code: broken `{$IFDEF LOG_CREATE}` `Trace` blocks in `TdjServerBase`,
  the empty `TdjContextHandlerCollection` constructor/destructor, and the
  commented-out deprecated methods in `TdjWebComponentContextHandler`. (#439)
- More dead code: the ~25 commented-out `// Trace(...)` lines calling a helper
  the framework no longer has, and in `TdjWebComponentHandler` the
  commented-out `CheckStoreContext` call, the "assign name if empty" block and
  the empty `{$IFDEF}` scaffolding around three `Logger.Warn` calls in the
  500-error handler. No behaviour change. (#463)

### Fixed

- `TdjWebComponentHandler` no longer double-owns web filter mappings:
  `FWebFilterPathMappings` is now an explicitly non-owning view of
  `FWebFilterMappings`. (#411)
- `TdjHandlerWrapper.RemoveHandler`: the directly wrapped handler can now
  actually be removed, and container delegation tests the wrapped handler
  rather than the argument. (#420)
- `TdjWebComponentHandler.AddWebFilter` leaves ownership of the holder with
  the caller on any failure (`WebFilters.Extract`); the holder is then freed
  by `TdjWebComponentContextHandler.AddWebFilter`, closing a leak. (#424)
- `TdjLifeCycle.Stop` now marks the component stopped even when the custom
  `DoStop` code raises (the exception is still logged and swallowed, as
  before), so a failed stop can no longer leave it reporting as started.
  `ILifeCycle.Stop` documents this swallow-and-still-stop behaviour. (#438)

### Documentation

- Init parameters are documented as following the Servlet model: names are
  case-sensitive, `GetInitParameterNames` returns them in an unspecified
  order, and a duplicate key raises. Stated on
  `TdjInitParameters`, the `IContext` / `I*Config` methods and the
  `SetInitParameter` / `Add` doc-comments. (#437)
- Documented the HEAD/OPTIONS/conditional-GET limitations on
  `TdjWebComponent`, the connector/context ownership rules on `TdjServer`,
  and the holder ownership contract. (#443, #434)
- Added a path-traversal / security note to the `TdjDefaultWebComponent`
  class doc-comment. (#444)
- Fixed doc-comment copy/paste errors (`Servive`, "Start the handler" on a
  `DoStop`). (#445)
- Added this `CHANGELOG.md`. (#441)
- The internal `IWriteableConfig` interface is excluded from the generated API
  documentation; it exists only for framework-internal casts. (#446)
- The config-before-init `TODO` comments in `TdjContext` and
  `TdjWebComponentHolder` are replaced by a note stating the invariant: the
  config is created in the constructor because `GetContextConfig` / `Add` run
  at configuration time, before the context is started. (#464)
- Stray `TODO` markers in `source/` resolved as comment-only changes: the
  `DoStop` "raise?" markers now state that the exception is swallowed on
  purpose (matching `TdjLifeCycle.Stop`, #438), and the four unresolved
  member-visibility musings in `djHandlerWrapper`, `djGenericWebComponent`,
  `djGenericWebFilter` and `djAbstractConfig` are dropped. (#466)
- Added a `README.md` to the demo projects that lacked one.

### Internal

- The FPC unit-test suite runs in CI on both Windows and Linux. A new
  `ConsoleCI` build mode carries `-dDARAJA_SKIP_SERVER_TESTS`, so the
  loopback-HTTP-server suites (`TSessionTests`, `TAPIConfigTests`) run via
  the local `run-fpc` / `run-delphi` scripts instead. (#452)
- New test coverage: `CheckUniqueName` rejecting a second holder under a name
  already in use, and `GetFilterChain` short-circuiting on an empty request
  path (#465); `Content-Disposition: inline` for HTML and non-HTML static
  files and a `304` on a conditional GET, with `CheckConditionalGETIs304` /
  `CheckGETResponseHeaderEquals` helpers in `HTTPTestCase` (#466).
- The Doxygen workflow derives `PROJECT_NUMBER` from `source/djGlobal.pas`
  and runs on every push to `master` and on version tags. (#456)
- Version constant set to `3.2.0`. (#451)

## [3.1.2] - 2026-09-08

### Fixed

- `IWebFilterConfig.GetFilterName` now returns the filter name instead of an
  empty string. `SetName` was added to `IWriteableConfig`; `TdjWebFilterHolder`
  passes its `Name` into the config before `Init`. (#415)
- `TdjWebFilterHolder` and `TdjWebComponentHolder` clear their instance field
  after freeing it (in `DoStop`, and on a failed filter init), removing a
  dangling-pointer / repeated-stop hazard. (#415)
- `TdjPathMap` establishes its sort order when URL patterns are added rather than
  as a side effect of every `GetMatches` lookup. (#415)
- `djNCSALogFilter`: correct timezone suffix for UTC offsets west of Greenwich
  (`DecodeTime` was called on a negative `TDateTime`). (#416)

### Changed

- `djStatisticsFilter.RequestsActive` widened to `Int64` to match the backing
  counter and the other accessors. (#417)

### Internal

- The FPC `Console` test build is compiled with heap tracing (`-gh`) and writes
  `heaptrace.log`; `UNIT-TESTS.md` documents checking it on every run. A leaked
  `TTestFilter` in `djWebFilterTests` was fixed. (#448)
- Version constant set to `3.1.2`. (#418)

## [3.1.1] - 2026-05-20

### Changed

- Use parametrized logging. (#406)
- Comment out deprecated methods. (#408)

## [3.1.0] - 2026-05-17

### Changed

- Requires slf4p 1.0.8.
- `TdjLoggerFactory.GetLogger` calls use a class reference. (#396)

[Unreleased]: https://github.com/michaelJustin/daraja-framework/compare/v3.6.0...HEAD
[3.6.0]: https://github.com/michaelJustin/daraja-framework/compare/v3.5.0...v3.6.0
[3.5.0]: https://github.com/michaelJustin/daraja-framework/compare/v3.4.0...v3.5.0
[3.4.0]: https://github.com/michaelJustin/daraja-framework/compare/v3.3.0...v3.4.0
[3.3.0]: https://github.com/michaelJustin/daraja-framework/compare/v3.2.0...v3.3.0
[3.2.0]: https://github.com/michaelJustin/daraja-framework/compare/v3.1.2...v3.2.0
[3.1.2]: https://github.com/michaelJustin/daraja-framework/compare/v3.1.1...v3.1.2
[3.1.1]: https://github.com/michaelJustin/daraja-framework/compare/v3.1.0...v3.1.1
[3.1.0]: https://github.com/michaelJustin/daraja-framework/compare/v3.0.6...v3.1.0
