# RESTful API

A JSON CRUD API for a person list, built on `TdjRestfulComponent`
(`source/optional/rsRestfulComponent.pas`). It replaces the CRUD demo of the
archived [daraja-restful](https://github.com/michaelJustin/daraja-restful)
project.

`TPersonResource` registers its routes in `Init`:

| Method | Path                | Consumes                            | Produces           |
|--------|---------------------|-------------------------------------|--------------------|
| GET    | `/api/persons`      |                                     | `application/json` |
| POST   | `/api/persons`      | `application/x-www-form-urlencoded` | `application/json` |
| GET    | `/api/persons/{id}` |                                     | `application/json` |
| PUT    | `/api/persons/{id}` | `application/x-www-form-urlencoded` | `application/json` |
| DELETE | `/api/persons/{id}` |                                     |                    |
| GET    | `/api/crash`        |                                     |                    |

Route paths are paths inside the context, so the component is mapped to
`/api/*`. Handlers get the path parameters in their own `PathParams` list,
apart from the query and form parameters in `Request.Params`.

The component answers by itself when no route fits: 404 (unknown path), 405
with an `Allow` header (known path, other method), 415 (`Content-Type` not
consumed), 406 (nothing the `Accept` header accepts) and 501 (not a standard
HTTP method). These bodies are JSON for API clients and HTML for browsers.
`/api/crash` raises an exception: the context's `ErrorHandler`
(`TJsonErrorHandler`) turns it into a JSON 500 response, and the exception
message stays in the server log.

## Try it

```
curl http://127.0.0.1:8080/api/persons
curl -d "name=Ada" http://127.0.0.1:8080/api/persons
curl "http://127.0.0.1:8080/api/persons/1?id=3"
curl -X PUT -d "name=Leo" http://127.0.0.1:8080/api/persons/1
curl -X DELETE http://127.0.0.1:8080/api/persons/3
curl -i -X PATCH http://127.0.0.1:8080/api/persons/1
curl -i -H "Accept: text/html" http://127.0.0.1:8080/api/persons
curl -i http://127.0.0.1:8080/api/crash
```

The third request returns person 1: the query parameter `id` does not
replace the path parameter.

## CORS example

The demo starts a second server on port 8081. It serves one web page
(`CorsPage.pas`) with a script which uses the API on port 8080. The other port
makes it a page from another origin, so the browser lets the script read the
responses only if the API allows it. `TdjCorsFilter`
(`source/optional/djCorsFilter.pas`) does that, see `AddCorsFilter` in
`MainUnit.pas`.

Open <http://127.0.0.1:8081/> in a browser. The network tab of the developer
tools shows the requests:

- **List**, **Add** and **Crash** are sent directly. The script can also read
  the JSON 500 response, because error responses keep the CORS headers.
- For **Update** and **Delete**, the browser first asks for permission with a
  preflight request (`OPTIONS`), which the filter answers.

The same with curl:

```
curl -i -H "Origin: http://127.0.0.1:8081" http://127.0.0.1:8080/api/persons
curl -i -H "Origin: http://example.com" http://127.0.0.1:8080/api/persons
curl -i -X OPTIONS -H "Origin: http://127.0.0.1:8081" -H "Access-Control-Request-Method: PUT" http://127.0.0.1:8080/api/persons/1
```

The second response has no `Access-Control-Allow-Origin` header, but it still
contains the persons: CORS is no access control. It only tells browsers which
scripts may read a response.

Origins are compared exactly. `http://127.0.0.1:8081` and
`http://localhost:8081` are different origins, so the demo allows both.

## Note

The handlers are methods, which works with Delphi and Free Pascal. On Delphi
they can also be anonymous methods. Free Pascal 3.2 has no anonymous methods.
