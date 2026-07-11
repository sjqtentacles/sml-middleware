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
