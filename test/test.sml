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
      val sink = ref ([] : string list)
      val withRaised = Middleware.logToWith sink
                         { ok = fn (rq, rs) => #target rq ^ " " ^ Int.toString (#status rs)
                         , raised = fn (rq, e) => #target rq ^ " raised " ^ exnName e }
      fun guardedLog h = Middleware.compose
                           [Middleware.catchErrors (fn _ => Http.text 500 "e"), withRaised] h
      val () = checkInt "logToWith re-raises to catchErrors"
        (500, #status (guardedLog boom (req "GET" "/x" "")))
      val () = checkInt "logToWith passes the response through"
        (200, #status (guardedLog ok (req "GET" "/y" "")))
      val () = checkStringList "logToWith logs raising and normal requests"
        (["/x raised Boom", "/y 200"], !sink)

      (* ---- addHeader ---- *)
      val () = section "addHeader"
      val withHdr = Middleware.addHeader "X-Frame-Options" "DENY" ok
      val res = withHdr (req "GET" "/" "")
      val () = checkBool "header added"
        (true, Headers.get (#headers res) "x-frame-options" = SOME "DENY")
      val cookie : Middleware.handler = fn _ =>
        Http.response 200
          (Headers.fromList [("Set-Cookie", "sid=1"), ("Vary", "Accept"), ("set-cookie", "a=b")]) ""
      fun hdrs mw name = Headers.getAll (#headers (mw cookie (req "GET" "/" ""))) name
      val () = checkStringList "appendHeader keeps existing fields"
        (["sid=1", "a=b", "theme=dark"],
         hdrs (Middleware.appendHeader "Set-Cookie" "theme=dark") "Set-Cookie")
      val () = checkStringList "appendHeader leaves other fields alone"
        (["Accept"], hdrs (Middleware.appendHeader "Set-Cookie" "theme=dark") "Vary")
      val () = checkStringList "addHeader replaces every field of the name"
        (["theme=dark"], hdrs (Middleware.addHeader "SET-COOKIE" "theme=dark") "Set-Cookie")
      val () = checkStringList "appendHeader adds when absent"
        (["DENY"], hdrs (Middleware.appendHeader "X-Frame-Options" "DENY") "x-frame-options")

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
      val encoded = Middleware.static
        [ ("/my file.txt", ("text/plain", "space")), ("/index.html", ("text/html", "home"))
        , ("/a%2Fb", ("text/plain", "slash")), ("/raw%20key", ("text/plain", "raw"))
        , ("/100%", ("text/plain", "percent")), ("/pub/*", ("text/plain", "pub")) ] fallback
      fun body t = #body (encoded (req "GET" t ""))
      val () = checkString "encoded space matches" ("space", body "/my%20file.txt")
      val () = checkString "encoded dot matches" ("home", body "/index%2Ehtml")
      val () = checkString "query is still ignored" ("home", body "/index%2ehtml?v=1")
      val () = checkString "dot segments removed" ("home", body "/x/.././index.html")
      val () = checkString "encoded dot segments removed" ("home", body "/x/%2e%2E/index.html")
      val () = checkString "dot segments cannot stay under a glob"
        ("home", body "/pub/../index.html")
      val () = checkString "encoded slash is not a separator" ("slash", body "/a%2fb")
      val () = checkString "slash does not match encoded slash" ("not found", body "/a/b")
      val () = checkString "decoded only once" ("not found", body "/my%2520file.txt")
      val () = checkString "malformed percent is literal" ("percent", body "/100%")
      val () = checkString "key written percent-encoded still matches" ("raw", body "/raw%20key")
      val encodedGlob = Middleware.static
        [ ("/my%20dir/*", ("text/plain", "dir")), ("/a%2fb/*", ("text/plain", "lower")) ] fallback
      fun body t = #body (encodedGlob (req "GET" t ""))
      val () = checkString "pattern written percent-encoded still matches"
        ("dir", body "/my%20dir/a.txt")
      val () = checkString "percent-encoded pattern after dot segments"
        ("dir", body "/x/../my%20dir/a.txt")
      val () = checkString "pattern with a lower-case %2f still matches"
        ("lower", body "/a%2fb/c")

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
