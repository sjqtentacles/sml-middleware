(* examples/demo.sml -- a tiny middleware-stacked app over hand-built requests. *)

val files =
  [ ("/", ("text/html", "<h1>Welcome</h1>"))
  , ("/about", ("text/html", "<h1>About</h1>"))
  , ("/static/*", ("text/plain", "asset")) ]

val sink = ref ([] : string list)

val notFound : Middleware.handler = fn _ => Http.text 404 "Not Found"

val app =
  Middleware.compose
    [ Middleware.logTo sink (fn (rq, rs) =>
        #method rq ^ " " ^ #target rq ^ " -> " ^ Int.toString (#status rs))
    , Middleware.catchErrors (fn _ => Http.text 500 "Internal Error")
    , Middleware.addHeader "X-Powered-By" "sml-web"
    , Middleware.static files ]
    notFound

fun hit method target =
  let
    val req = valOf (Http.parseRequest (method ^ " " ^ target ^ " HTTP/1.1\r\n\r\n"))
    val res = app req
  in
    print (Int.toString (#status res) ^ " " ^ method ^ " " ^ target
           ^ " (" ^ Int.toString (String.size (#body res)) ^ " bytes)\n")
  end

val () =
  ( hit "GET" "/"
  ; hit "GET" "/about"
  ; hit "GET" "/static/app.js"
  ; hit "GET" "/missing"
  ; print "--- log ---\n"
  ; List.app (fn l => print (l ^ "\n")) (!sink) )

(* ---- The later additions: a fuller stack ---- *)

val accessLines = ref ([] : string list)
val nextId = ref 0

val site =
  Middleware.staticWith
    { files = [ (Middleware.Exact "/index.html", "<h1>Welcome</h1>")
              , (Middleware.Exact "/docs/index.html", "<h1>Docs</h1>")
              , (Middleware.Pattern "/static/*", "asset") ]
    , typeOf = fn p => if String.isSuffix ".html" p then "text/html" else "text/plain"
    , index = SOME "index.html" }

val api : Middleware.handler =
  fn rq => Http.text 200 ("api saw " ^ #method rq ^ " " ^ #target rq)

val full =
  Middleware.compose
    [ Middleware.accessLog
        { sink = fn l => accessLines := l :: !accessLines
        , format = Middleware.Common
        , time = fn _ => "31/Dec/2026:12:00:00 +0000"
        , remote = fn _ => "192.0.2.7" }
    , Middleware.requestId
        { header = "X-Request-Id"
        , next = fn () => (nextId := !nextId + 1; "req-" ^ Int.toString (!nextId)) }
    , Middleware.catchErrorsWith (fn (_, e) => Http.text 500 (exnName e))
    , Middleware.limitTarget 2048
    , Middleware.limitHeaders { count = 64, bytes = 8192 }
    , Middleware.allowHosts ["demo.test"]
    , Middleware.secureHeaders Middleware.defaultSecure
    , Middleware.cors
        { allowOrigin = Middleware.originIn ["https://app.demo.test"]
        , allowMethods = ["GET", "POST", "DELETE"], allowHeaders = ["Content-Type"]
        , exposeHeaders = [], allowCredentials = false, maxAge = SOME 300 }
    , Middleware.autoHead
    , Middleware.conditional
    , Middleware.etag (fn body => "len-" ^ Int.toString (String.size body))
    , Middleware.methodOverride
    , Middleware.when (Middleware.pathPrefix "/api")
        (Middleware.bearerAuth { realm = "demo", check = fn t => t = "demo-token" })
    , Middleware.mount "/api" api
    , site ]
    notFound

fun show label method target headers =
  let
    val req = { method = method, target = target, version = "HTTP/1.1"
              , headers = Headers.fromList (("Host", "demo.test") :: headers), body = "" }
    val res = full req
    fun field name =
      case Headers.get (#headers res) name of
          SOME v => " " ^ name ^ "=" ^ v
        | NONE => ""
  in
    print (label ^ ": " ^ Int.toString (#status res)
           ^ field "Content-Type" ^ field "Content-Length" ^ field "ETag"
           ^ field "Location" ^ field "WWW-Authenticate"
           ^ field "Access-Control-Allow-Origin" ^ field "X-Request-Id"
           ^ (if #body res = "" then "" else " | " ^ #body res) ^ "\n")
  end

val () =
  ( print "--- full stack ---\n"
  ; show "index via directory" "GET" "/" []
  ; show "encoded path" "GET" "/docs/index%2Ehtml" []
  ; show "revalidation" "GET" "/" [("If-None-Match", "\"len-16\"")]
  ; show "HEAD" "HEAD" "/static/app.js" []
  ; show "api without token" "GET" "/api/items" []
  ; show "api with token" "GET" "/api/items?page=2" [("Authorization", "Bearer demo-token")]
  ; show "method override" "POST" "/api/items/7"
      [("Authorization", "Bearer demo-token"), ("X-HTTP-Method-Override", "DELETE")]
  ; show "dot segments do not skip the guard" "GET" "/static/../api/items" []
  ; show "nor does a double slash" "GET" "//api/items" []
  ; show "preflight" "OPTIONS" "/api/items"
      [("Origin", "https://app.demo.test"), ("Access-Control-Request-Method", "DELETE")]
  ; show "cross-origin read" "GET" "/index.html" [("Origin", "https://app.demo.test")]
  ; show "kept request id" "GET" "/missing" [("X-Request-Id", "client-42")]
  ; print "--- guards and ambiguous targets ---\n"
  ; List.app
      (fn t =>
         let
           val rq = Http.get t
           fun yn b = if b then "yes" else "no"
         in
           print (t ^ ": could be under /admin " ^ yn (Middleware.pathPrefix "/admin" rq)
                  ^ ", surely under /public " ^ yn (Middleware.pathOnlyUnder "/public" rq)
                  ^ ", strictTarget "
                  ^ Int.toString (#status (Middleware.strictTarget (fn _ => Http.text 200 "") rq)) ^ "\n")
         end)
      ["/admin/users", "//admin/users", "/public/a.css", "/public/../admin", "/public/%2e%2e%2Fadmin"]
  ; print "--- access log ---\n"
  ; List.app (fn l => print (l ^ "\n")) (List.rev (!accessLines))
  ; print "--- dates ---\n"
  ; print (getOpt (Middleware.formatHttpDate
                     { year = 2026, month = 12, day = 31, hour = 12, minute = 0, second = 0 }, "?") ^ "\n")
  ; print (case Middleware.parseHttpDate "Thursday, 31-Dec-26 12:00:00 GMT" of
               SOME d => Int.toString (#year d) ^ "-" ^ Int.toString (#month d) ^ "-" ^ Int.toString (#day d) ^ "\n"
             | NONE => "unparsed\n") )
