(* test.sml -- sml-middleware tests over hand-built requests. *)

structure MiddlewareTests =
struct
  open Harness

  exception Boom

  fun req method target body =
    valOf (Http.parseRequest
      (method ^ " " ^ target ^ " HTTP/1.1\r\n"
       ^ "Content-Length: " ^ Int.toString (String.size body) ^ "\r\n\r\n"
       ^ body))

  fun run () =
    let
      val ok : Middleware.handler = fn _ => Http.text 200 "ok"
      val boom : Middleware.handler = fn _ => raise Boom

      (* ---- catchErrors ---- *)
      val () = section "catchErrors"
      val guarded = Middleware.catchErrors (fn _ => Http.text 500 "boom") boom
      val () = checkInt "raising handler -> 500" (500, #status (guarded (req "GET" "/" "")))
      val () = checkInt "non-raising passes through"
        (200, #status (Middleware.catchErrors (fn _ => Http.text 500 "x") ok (req "GET" "/" "")))

      (* ---- limitBody ---- *)
      val () = section "limitBody"
      val limited = Middleware.limitBody 4 ok
      val () = checkInt "within limit" (200, #status (limited (req "POST" "/" "abc")))
      val () = checkInt "at limit" (200, #status (limited (req "POST" "/" "abcd")))
      val () = checkInt "over limit -> 413" (413, #status (limited (req "POST" "/" "abcde")))

      (* ---- logTo ---- *)
      val () = section "logTo"
      val sink = ref ([] : string list)
      val logged = Middleware.logTo sink
                     (fn (rq, rs) => #method rq ^ " " ^ #target rq ^ " " ^ Int.toString (#status rs))
                     ok
      val _ = logged (req "GET" "/a" "")
      val _ = logged (req "POST" "/b" "x")
      val () = checkStringList "log lines"
        (["GET /a 200", "POST /b 200"], !sink)

      (* ---- addHeader ---- *)
      val () = section "addHeader"
      val withHdr = Middleware.addHeader "X-Frame-Options" "DENY" ok
      val res = withHdr (req "GET" "/" "")
      val () = checkBool "header added"
        (true, Headers.get (#headers res) "x-frame-options" = SOME "DENY")

      (* ---- static ---- *)
      val () = section "static"
      val files = [ ("/index.html", ("text/html", "<h1>home</h1>"))
                  , ("/style.css", ("text/css", "body{}"))
                  , ("/assets/*", ("application/octet-stream", "blob")) ]
      val fallback : Middleware.handler = fn _ => Http.text 404 "not found"
      val served = Middleware.static files fallback
      val r1 = served (req "GET" "/index.html" "")
      val () = checkInt "exact match status" (200, #status r1)
      val () = checkString "exact match body" ("<h1>home</h1>", #body r1)
      val () = checkBool "content-type set"
        (true, Headers.get (#headers r1) "content-type" = SOME "text/html")
      val r2 = served (req "GET" "/assets/logo.png" "")
      val () = checkInt "glob match status" (200, #status r2)
      val () = checkString "glob match body" ("blob", #body r2)
      val r3 = served (req "GET" "/unknown" "")
      val () = checkInt "miss falls through" (404, #status r3)
      val r4 = served (req "POST" "/index.html" "")
      val () = checkInt "non-GET falls through" (404, #status r4)
      val r5 = served (req "HEAD" "/index.html" "")
      val () = checkInt "HEAD status" (200, #status r5)
      val () = checkString "HEAD has empty body" ("", #body r5)

      (* ---- compose ordering ---- *)
      val () = section "compose"
      val order = ref ([] : string list)
      fun mark s (inner : Middleware.handler) rq =
        (order := !order @ [s]; inner rq)
      val stacked = Middleware.compose [mark "outer", mark "inner"] ok
      val _ = stacked (req "GET" "/" "")
      val () = checkStringList "outer runs first" (["outer", "inner"], !order)
      (* compose with catchErrors wrapping a static fallback chain *)
      val app = Middleware.compose
                  [ Middleware.catchErrors (fn _ => Http.text 500 "err")
                  , Middleware.addHeader "X-App" "yes"
                  , Middleware.static files ] fallback
      val ra = app (req "GET" "/style.css" "")
      val () = checkInt "composed static hit" (200, #status ra)
      val () = checkBool "composed header present"
        (true, Headers.get (#headers ra) "x-app" = SOME "yes")
      val rb = app (req "GET" "/missing" "")
      val () = checkInt "composed fallthrough 404" (404, #status rb)
    in
      ()
    end
end
