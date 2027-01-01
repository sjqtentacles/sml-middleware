# sml-middleware

[![CI](https://github.com/sjqtentacles/sml-middleware/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-middleware/actions/workflows/ci.yml)

Composable `handler -> handler` middleware for the pure SML HTTP core. A
`handler` is `request -> response` (sml-http's model); middlewares wrap handlers
and stack with ordinary composition. Everything is pure and deterministic —
logs accumulate in a caller-owned sink and static files are served from an
in-memory map, not the OS. Dual-compiler: **MLton + Poly/ML**.

## Features

- **`compose`** — stack middlewares left-to-right (`compose [a, b] h = a (b h)`),
  first listed wraps outermost.
- **`catchErrors`** — turn a raising handler into a response (e.g. a 500).
- **`limitBody`** — reject oversized request bodies with `413 Payload Too Large`.
- **`logTo`** — append a formatted log line per request to a `string list ref`.
  Place it outside `catchErrors`: a request whose handler raises has no response
  to format.
- **`logToWith`** — like `logTo`, with a second formatter for requests whose
  handler raises (the exception is re-raised).
- **`addHeader`** — set a response header on every response, replacing existing
  fields of that name (e.g. security headers).
- **`appendHeader`** — add a response header to every response, keeping existing
  fields of that name (e.g. `Set-Cookie`, `Vary`).
- **`static`** — serve `GET`/`HEAD` from an in-memory file map; keys match by
  exact path or [sml-glob](https://github.com/sjqtentacles/sml-glob) pattern,
  otherwise the request falls through to the inner handler. The request path is
  percent-decoded (an encoded slash stays `%2F`) and its dot segments are removed
  before matching. Keys written percent-encoded match the path as sent.

Added later, all under new names (the eight values above behave as before):

- **Headers** — `setHeader` (replace), `defaultHeader` (only when absent),
  `removeHeader`, `vary` (add a member to `Vary` without duplicates).
- **Combinators** — `identity`, `when` / `unless` (apply a middleware to some
  requests), `mapRequest`, `mapResponse`, `mapResponseWith`, `shortCircuit`,
  `catchErrorsWith` (the error handler sees the request), and the predicates
  `methodIs`, `hostIs`.
- **Path guards** — `pathIs` / `pathPrefix` for `when`, `pathOnlyIs` /
  `pathOnlyUnder` for `unless`, and `strictTarget` (400 for a target that can
  be read in more than one way). See "Guarding a path" below.
- **Limits** — `limitTarget` (414) and `limitHeaders` (431).
- **Logging** — `logWith` / `logWithRaised` write to a `string -> unit` sink;
  `accessLog` writes Common, Combined or JSON lines with every request byte
  escaped; `requestId` keeps or assigns an id and echoes it.
- **`staticWith`** — `static` with `Content-Length`, a media type computed from
  the path, `Exact` keys that are never read as patterns, and directory index
  files.
- **`cors`** — preflight answers and response fields per the Fetch standard.
- **`secureHeaders`**, `cspBuild`, `cacheControl`, `allowHosts`.
- **Conditional requests** — `etag`, `conditional` (304 / 412 for GET and HEAD)
  and `evalPreconditions` for handlers that change things; `parseHttpDate` /
  `formatHttpDate` for the three HTTP date formats.
- **Authentication** — `basicAuth` and `bearerAuth` with a caller-supplied
  check, 401 and a `WWW-Authenticate` challenge otherwise.
- **Request shaping** — `mount`, `autoHead`, `methodOverride`, `trailingSlash`,
  `httpsRedirect`.

## API

```sml
type handler    = Http.request -> Http.response
type middleware = handler -> handler

val compose     : middleware list -> middleware
val catchErrors : (exn -> Http.response) -> middleware
val limitBody   : int -> middleware
val logTo       : string list ref -> (Http.request * Http.response -> string) -> middleware
val logToWith   : string list ref -> { ok : Http.request * Http.response -> string,
                                       raised : Http.request * exn -> string } -> middleware
val addHeader   : string -> string -> middleware
val appendHeader : string -> string -> middleware
val static      : (string * (string * string)) list -> middleware

(* response headers *)
val setHeader     : string -> string -> middleware
val defaultHeader : string -> string -> middleware
val removeHeader  : string -> middleware
val vary          : string -> middleware

(* combinators and predicates *)
val identity        : middleware
val when            : (Http.request -> bool) -> middleware -> middleware
val unless          : (Http.request -> bool) -> middleware -> middleware
val mapRequest      : (Http.request -> Http.request) -> middleware
val mapResponse     : (Http.response -> Http.response) -> middleware
val mapResponseWith : (Http.request * Http.response -> Http.response) -> middleware
val shortCircuit    : (Http.request -> Http.response option) -> middleware
val catchErrorsWith : (Http.request * exn -> Http.response) -> middleware
val normalizePath   : string -> string
val requestPath     : Http.request -> string
val pathIs          : string -> Http.request -> bool   (* could be: use with `when` *)
val pathPrefix      : string -> Http.request -> bool
val pathOnlyIs      : string -> Http.request -> bool   (* surely is: use with `unless` *)
val pathOnlyUnder   : string -> Http.request -> bool
val plainTarget     : Http.request -> bool
val strictTarget    : middleware
val methodIs        : string -> Http.request -> bool
val requestHost     : Http.request -> string option
val hostIs          : string -> Http.request -> bool

(* limits and logging *)
val limitTarget   : int -> middleware
val limitHeaders  : { count : int, bytes : int } -> middleware
val logWith       : (string -> unit) -> (Http.request * Http.response -> string) -> middleware
val logWithRaised : (string -> unit) -> { ok : Http.request * Http.response -> string,
                                          raised : Http.request * exn -> string } -> middleware
datatype logFormat = Common | Combined | JsonLine
val accessLog     : { sink : string -> unit, format : logFormat,
                      time : Http.request -> string,
                      remote : Http.request -> string } -> middleware
val requestId     : { header : string, next : unit -> string } -> middleware

(* static files *)
datatype key = Exact of string | Pattern of string
val staticWith : { files : (key * string) list, typeOf : string -> string,
                   index : string option } -> middleware

(* CORS, security headers, hosts *)
type cors = { allowOrigin : string -> bool, allowMethods : string list,
              allowHeaders : string list, exposeHeaders : string list,
              allowCredentials : bool, maxAge : int option }
val cors          : cors -> middleware
val originIn      : string list -> string -> bool
type secure = { hsts : int option, frameOptions : string option,
                referrerPolicy : string option, noSniff : bool, csp : string option }
val secureHeaders : secure -> middleware
val defaultSecure : secure
val cspBuild      : (string * string list) list -> string
val cspValid      : (string * string list) list -> bool
val cacheControl  : string -> middleware
val allowHosts    : string list -> middleware

(* conditional requests and HTTP dates *)
type httpDate = { year : int, month : int, day : int,
                  hour : int, minute : int, second : int }
val parseHttpDate   : string -> httpDate option
val parseHttpDateIn : int -> string -> httpDate option
val compareHttpDate : httpDate * httpDate -> order
val formatHttpDate  : httpDate -> string option
val etag            : (string -> string) -> middleware
datatype precondition = Proceed | NotModified | PreconditionFailed
val evalPreconditions :
  { method : string, headers : Headers.headers }
  -> { exists : bool, etag : string option, lastModified : string option }
  -> precondition
val conditional     : middleware

(* authentication *)
val parseBasic  : string -> { user : string, password : string } option
val parseBearer : string -> string option
val basicAuth   : { realm : string,
                    check : { user : string, password : string } -> bool } -> middleware
val bearerAuth  : { realm : string, check : string -> bool } -> middleware

(* request shaping *)
val mount          : string -> handler -> middleware
val autoHead       : middleware
val methodOverride : middleware
val trailingSlash  : { add : bool } -> middleware
val httpsRedirect  : middleware
```

The comments in `middleware.sig` give the exact rule for each value.

## Guarding a path

Handlers do not agree on what an unusual target means. sml-router's `dispatch`
takes `//admin/x` and `/admin/../x` for paths under `/admin`, its `dispatchStd`
reads the second as `/x`, and `static` reads the first as `/x`. A guard that
picks one reading can be walked around in front of a handler that picks
another. Two pairs of predicates deal with that, one for each direction:

```sml
(* some paths need a check *)
Middleware.when   (Middleware.pathPrefix "/admin")     auth   (* or pathIs *)
(* all paths need a check except some *)
Middleware.unless (Middleware.pathOnlyUnder "/public") auth   (* or pathOnlyIs *)
```

- `pathPrefix` and `pathIs` are true if the target *could* be read that way:
  `//admin/x`, `/admin/../x`, `/x/%2e%2e/admin`, `/x%2F..%2Fadmin`, `/ADMIN`.
- `pathOnlyUnder` and `pathOnlyIs` are true only if the target can be read in
  one way and that way fits. Any doubt makes them false.
- **Do not swap them.** `unless (pathPrefix "/public") auth` lets
  `/public/../admin` skip `auth`, and `when (pathOnlyUnder "/admin") auth` lets
  `//admin/x` skip it. `not o pathPrefix` is the first mistake in another form.
- They are for access control, not for routing: `pathPrefix` also holds for odd
  targets that the handler will read as something else. Use `mount` to route.

`strictTarget` answers 400 to every target with more than one reading: an empty
segment (`//`), `.` and `..`, a backslash, an encoded slash or backslash, a
control character such as NUL, all of these plain or percent-encoded, a stray
`%`, a doubly encoded character, a space, a `#`. Behind it the handlers agree,
so put it early in the stack unless the application uses names with an encoded
slash. The guards are safe with and without it.

A check placed *inside* a mounted application
(`mount "/api" (auth apiHandler)`) needs no path predicate and is the simplest
choice when a whole mount is private.

## Notes on behaviour

- **`static` keys** are tried in list order and the first match wins. Every key
  is read as a glob pattern as well as compared exactly, and `*` also matches
  `/`, so `"/a[1].txt"` also answers `/a1.txt` and `"/x/*.js"` answers
  `/x/y/app.js`. `static` sets `Content-Type` only. `staticWith` has `Exact`
  keys and sets `Content-Length`.
- **`limitBody`** measures the `#body` of the request as it stands: a chunked
  body that was not passed through `Http.decodeBody` is counted with its chunk
  framing. Its response body says "Payload Too Large"; the reason phrase comes
  from sml-http (`Status.reason 413`, "Content Too Large").
- **`addHeader` replaces** all fields of the name (`setHeader` is the same
  thing under a clearer name); `appendHeader` keeps them; `defaultHeader`
  leaves a response that already has the field alone.
- **`logTo`** is for tests that read the list back: it copies the list on every
  request (20,000 requests took about 1 s here, against under 1 ms for
  `logWith` consing onto a list). Use `logWith` or `accessLog` in a server.
- **Long paths.** `static` removes dot segments with `Uri.removeDotSegments`,
  which takes time quadratic in the number of segments (80,000 segments: 0.8 s
  under MLton, 3.9 s under Poly/ML on the development machine). `staticWith`,
  `mount` and the path guards take linear time (80,000 segments: under 80 ms
  for each of them under both compilers). A glob pattern with several `*` is slow on a long path in both
  (`/*a*a*a*a*.js` against 160 letters: 2.7 s under MLton). Put `limitTarget`
  first.
- **`conditional`** only handles GET and HEAD, because it evaluates the
  conditions against the response the handler has already produced. A handler
  for PUT, PATCH or DELETE calls `evalPreconditions` before it changes
  anything.
- **`cors`** never stops an ordinary request: a response to a disallowed origin
  simply lacks the `Access-Control-*` fields, and the browser withholds it
  from the script. Authorization is a separate middleware. **Never combine
  `allowCredentials = true` with an `allowOrigin` that accepts everything**
  (`fn _ => true`): the origin is echoed, so every web site could read answers
  made with the visitor's cookies. List the origins with `originIn`.
- **`etag` leaves HEAD alone**, since the body of that response is not the one
  GET sends. With `autoHead` outside it (as in the stack below) HEAD carries
  the same `ETag` as GET and can be answered 304.
- **Malformed `If-Match` / `If-None-Match`** (an unquoted tag, for instance)
  fail closed in `evalPreconditions`: a PUT with one gets `PreconditionFailed`.
- **`staticWith`** treats a decoded path with a control character as a miss, so
  `typeOf` never sees one.
- **`basicAuth` / `bearerAuth`**: compare secrets in `check` in constant time
  (for instance with sml-crypto's `Hmac.constantEq`); `=` on strings stops at
  the first differing byte.
- **`httpsRedirect`** builds its Location from the Host field, and
  `hostIs` reads it too: put `allowHosts` before them.
- **A two-digit year** (the obsolete RFC 850 date form) is read by
  `parseHttpDate` as 1970 to 2069; `parseHttpDateIn` takes the current year and
  applies the 50-year rule of RFC 9110.

### A stacking order that works

Outermost first:

```sml
Middleware.compose
  [ Middleware.accessLog { ... }          (* sees every request, logs raises as 500 *)
  , Middleware.requestId { ... }
  , Middleware.catchErrorsWith onError    (* inside the log, outside everything else *)
  , Middleware.limitTarget 2048           (* before anything reads the path *)
  , Middleware.strictTarget               (* 400 unless the path has one reading *)
  , Middleware.limitHeaders { count = 64, bytes = 8192 }
  , Middleware.limitBody 1048576
  , Middleware.allowHosts ["example.org"] (* before anything trusts Host *)
  , Middleware.httpsRedirect
  , Middleware.secureHeaders Middleware.defaultSecure
  , Middleware.cors corsConfig            (* before auth: preflights carry no credentials *)
  , Middleware.autoHead                   (* HEAD gets the fields of GET, ETag included *)
  , Middleware.conditional                (* outside etag, so it sees the tag *)
  , Middleware.etag digest
  , Middleware.methodOverride
  , Middleware.when (Middleware.pathPrefix "/admin") (Middleware.basicAuth { ... })
  , Middleware.mount "/api" (Middleware.bearerAuth { ... } apiHandler)
  , Middleware.staticWith { ... } ]
  (Router.dispatch router notFound)       (* sml-router, or any other handler *)
```

## Example

```sml
val app =
  Middleware.compose
    [ Middleware.logTo sink fmt
    , Middleware.catchErrors (fn _ => Http.text 500 "Internal Error")
    , Middleware.addHeader "X-Powered-By" "sml-web"
    , Middleware.static [("/", ("text/html", "<h1>Welcome</h1>")),
                         ("/static/*", ("text/plain", "asset"))] ]
    (fn _ => Http.text 404 "Not Found")

val res = app someRequest
```

Typed static files with an index, a guarded sub-application, and a cache
validator:

```sml
val app =
  Middleware.compose
    [ Middleware.conditional
    , Middleware.etag (fn body => "len-" ^ Int.toString (String.size body))
    , Middleware.when (Middleware.pathPrefix "/api")
        (Middleware.bearerAuth { realm = "demo", check = fn t => t = "demo-token" })
    , Middleware.mount "/api" apiHandler      (* sees "/items" for "/api/items" *)
    , Middleware.staticWith
        { files = [ (Middleware.Exact "/index.html", "<h1>Welcome</h1>")
                  , (Middleware.Pattern "/static/*", "asset") ]
        , typeOf = fn p => if String.isSuffix ".html" p then "text/html" else "text/plain"
        , index = SOME "index.html" } ]
    (fn _ => Http.text 404 "Not Found")

(* GET /                       -> 200, Content-Length: 16, ETag: "len-16"
   GET / + If-None-Match       -> 304
   GET /api/items              -> 401, WWW-Authenticate: Bearer realm="demo"
   GET /static/../api/items    -> 401 (so do //api/items and /api/../x) *)
```

Run the bundled example (over hand-built requests):

```sh
make example
```

## Build & test

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
```

**690 deterministic checks**, identical under MLton and Poly/ML.

## Installation

```
package github.com/sjqtentacles/sml-middleware
require {
  github.com/sjqtentacles/sml-http
  github.com/sjqtentacles/sml-glob
}
```

Dependencies are also vendored under `lib/github.com/sjqtentacles/` and
committed, so `make` needs no network.

## Layout

```
lib/github.com/sjqtentacles/sml-middleware/
  middleware.sig  middleware.sml
  sources.mlb     sml-middleware.mlb
examples/demo.sml                      stacked example app
test/                                  Harness suite (690 checks)
```

## License

MIT
