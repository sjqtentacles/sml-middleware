(* test_features.sml -- tests for the values added to Middleware after the
   first six, and for behaviour of those six that test.sml does not cover.
   All requests, paths, dates and credentials here were written for this
   file. *)

structure FeatureTests =
struct
  open Harness
  structure M = Middleware

  exception Boom
  exception Other

  fun mk method target hs body : M.request =
    { method = method, target = target, version = "HTTP/1.1"
    , headers = Headers.fromList hs, body = body }
  fun get target = mk "GET" target [] ""
  fun getH target hs = mk "GET" target hs ""

  val ok : M.handler = fn _ => Http.text 200 "ok"
  val boom : M.handler = fn _ => raise Boom
  val notFound : M.handler = fn _ => Http.text 404 "not found"
  (* answers with the method and target it was given *)
  val echo : M.handler = fn r => Http.text 200 (#method r ^ " " ^ #target r)

  fun all (res : M.response) name = Headers.getAll (#headers res) name
  fun one (res : M.response) name = Headers.get (#headers res) name
  fun status (res : M.response) = #status res
  fun body (res : M.response) = #body res

  (* A small generator with the same values on both compilers: the state is
     kept below 2^31 and the product is taken in Word32. *)
  val seed = ref (0w20261231 : Word32.word)
  fun rand n =
    let
      val s = Word32.andb (!seed * 0w1103515245 + 0w12345, 0wx7FFFFFFF)
      val () = seed := s
    in
      Word32.toInt (Word32.>> (s, 0w8)) mod n
    end
  fun pick s = String.sub (s, rand (String.size s))
  fun randString alphabet maxLen =
    String.implode (List.tabulate (rand (maxLen + 1), fn _ => pick alphabet))

  fun repeat n s = String.concat (List.tabulate (n, fn _ => s))

  (* Base64 encoder used only to build test input (RFC 4648 section 4). *)
  val b64chars = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  fun b64 s =
    let
      val n = String.size s
      fun byte i = Char.ord (String.sub (s, i))
      fun ch v = String.sub (b64chars, v)
      fun go (i, acc) =
        if i + 3 <= n then
          let val a = byte i and b = byte (i + 1) and c = byte (i + 2)
          in go (i + 3, ch (c mod 64) :: ch ((b mod 16) * 4 + c div 64)
                        :: ch ((a mod 4) * 16 + b div 16) :: ch (a div 4) :: acc)
          end
        else if i + 2 = n then
          let val a = byte i and b = byte (i + 1)
          in #"=" :: ch ((b mod 16) * 4) :: ch ((a mod 4) * 16 + b div 16)
             :: ch (a div 4) :: acc
          end
        else if i + 1 = n then
          let val a = byte i
          in #"=" :: #"=" :: ch ((a mod 4) * 16) :: ch (a div 4) :: acc end
        else acc
    in
      String.implode (List.rev (go (0, [])))
    end

  (* ------------------------------------------------------------------ *)
  fun existingSix () =
    let
      val () = section "existing values: more cases"
      val seen = ref ""
      val guarded = M.catchErrors (fn e => (seen := exnName e; Http.text 500 "x")) boom
      val _ = guarded (get "/")
      val () = checkString "catchErrors passes the exception to onError" ("Boom", !seen)
      val () = checkBool "catchErrors does not catch what onError raises"
        (true, (ignore (M.catchErrors (fn _ => raise Other) boom (get "/")); false)
               handle Other => true | _ => false)
      val () = checkString "compose [] is the handler" ("ok", body (M.compose [] ok (get "/")))
      val trace = ref ([] : string list)
      fun mark s (inner : M.handler) rq = (trace := s :: !trace; inner rq)
      val a = [mark "a", mark "b"] and b = [mark "c"]
      val _ = M.compose (a @ b) ok (get "/")
      val whole = List.rev (!trace)
      val () = trace := []
      val _ = (M.compose a o M.compose b) ok (get "/")
      val () = checkStringList "compose (a @ b) = compose a o compose b"
        (whole, List.rev (!trace))
      val () = checkStringList "compose order over three" (["a", "b", "c"], whole)
      val () = checkInt "limitBody 0 accepts an empty body"
        (200, status (M.limitBody 0 ok (mk "POST" "/" [] "")))
      val () = checkInt "limitBody 0 rejects one byte"
        (413, status (M.limitBody 0 ok (mk "POST" "/" [] "x")))
      val () = checkInt "limitBody with a negative limit rejects an empty body"
        (413, status (M.limitBody ~1 ok (mk "POST" "/" [] "")))
      val () = checkString "limitBody 413 body text"
        ("Payload Too Large", body (M.limitBody 0 ok (mk "POST" "/" [] "x")))
      val () = checkInt "limitBody measures the raw body, chunk framing included"
        (413, status (M.limitBody 3 ok
                 (mk "POST" "/" [("Transfer-Encoding", "chunked")] "3\r\nabc\r\n0\r\n\r\n")))
      val files = [ ("/a*", ("text/plain", "first")), ("/ab", ("text/plain", "second"))
                  , ("/index.html", ("text/html", "home")), ("/x/*.js", ("text/javascript", "js")) ]
      val served = M.static files notFound
      val () = checkString "static: first matching key wins" ("first", body (served (get "/ab")))
      val () = checkString "static: query is ignored" ("home", body (served (get "/index.html?v=1")))
      val () = checkString "static: absolute-form target"
        ("home", body (served (get "http://files.test/index.html")))
      val () = checkString "static: star matches across slashes"
        ("js", body (served (get "/x/y/z/app.js")))
      val head = served (mk "HEAD" "/index.html" [] "")
      val () = checkStringList "static: HEAD keeps the Content-Type" (["text/html"], all head "Content-Type")
      val () = checkStringList "static: no Content-Length on GET" ([], all (served (get "/ab")) "Content-Length")
      val () = checkInt "static: a key is read as a pattern"
        (200, status (M.static [("/a[1].txt", ("text/plain", "x"))] notFound (get "/a1.txt")))
      (* logTo inside and outside catchErrors *)
      val sink = ref ([] : string list)
      fun fmt (rq : M.request, rs : M.response) = #target rq ^ " " ^ Int.toString (#status rs)
      val inside = M.compose [M.catchErrors (fn _ => Http.text 500 "e"), M.logTo sink fmt] boom
      val _ = inside (get "/in")
      val () = checkStringList "logTo inside catchErrors loses the raising request" ([], !sink)
      val outside = M.compose [M.logTo sink fmt, M.catchErrors (fn _ => Http.text 500 "e")] boom
      val _ = outside (get "/out")
      val () = checkStringList "logTo outside catchErrors logs the 500" (["/out 500"], !sink)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun headers () =
    let
      val () = section "setHeader / defaultHeader / removeHeader / vary"
      val inner : M.handler = fn _ =>
        Http.response 200
          (Headers.fromList [ ("Set-Cookie", "sid=1"), ("Vary", "Accept"), ("set-cookie", "a=b")
                            , ("Cache-Control", "no-store") ]) ""
      fun run mw name = all (mw inner (get "/")) name
      val () = checkStringList "setHeader replaces every field"
        (["t=1"], run (M.setHeader "SET-COOKIE" "t=1") "Set-Cookie")
      val () = checkBool "setHeader gives what addHeader gives"
        (true, Headers.equal (#headers (M.setHeader "Vary" "X" inner (get "/")),
                              #headers (M.addHeader "Vary" "X" inner (get "/"))))
      val () = checkStringList "setHeader adds when absent" (["1"], run (M.setHeader "X-A" "1") "x-a")
      val () = checkStringList "defaultHeader leaves an existing field"
        (["no-store"], run (M.defaultHeader "cache-control" "max-age=60") "Cache-Control")
      val () = checkStringList "defaultHeader leaves repeated fields"
        (["sid=1", "a=b"], run (M.defaultHeader "Set-Cookie" "z=1") "Set-Cookie")
      val () = checkStringList "defaultHeader adds when absent"
        (["max-age=60"], run (M.defaultHeader "Expires-In" "max-age=60") "Expires-In")
      val () = checkStringList "removeHeader removes every field" ([], run (M.removeHeader "SET-cookie") "Set-Cookie")
      val () = checkStringList "removeHeader leaves other fields" (["Accept"], run (M.removeHeader "Set-Cookie") "Vary")
      val () = checkInt "removeHeader of an absent field changes nothing"
        (4, Headers.size (#headers (M.removeHeader "X-None" inner (get "/"))))
      val () = checkStringList "vary appends a new member" (["Accept", "Origin"], run (M.vary "Origin") "Vary")
      val () = checkStringList "vary skips a listed member, any case" (["Accept"], run (M.vary "accept") "Vary")
      val star : M.handler = fn _ => Http.response 200 (Headers.fromList [("Vary", "*")]) ""
      val () = checkStringList "vary leaves a star alone" (["*"], all (M.vary "Origin" star (get "/")) "Vary")
      val multi : M.handler = fn _ => Http.response 200 (Headers.fromList [("Vary", "A, Origin , B")]) ""
      val () = checkStringList "vary finds a member inside a list" (["A, Origin , B"], all (M.vary "origin" multi (get "/")) "Vary")
      val () = checkStringList "vary on a response without Vary" (["Origin"], all (M.vary "Origin" ok (get "/")) "Vary")
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun combinators () =
    let
      val () = section "general combinators"
      val () = checkString "identity" ("GET /p", body (M.identity echo (get "/p")))
      val built = ref 0
      fun tag (inner : M.handler) : M.handler =
        (built := !built + 1; fn rq => Http.text 201 (body (inner rq)))
      val isPost = M.methodIs "POST"
      val w = M.when isPost tag ok
      val () = checkInt "when: predicate true applies the middleware" (201, status (w (mk "POST" "/" [] "")))
      val () = checkInt "when: predicate false skips it" (200, status (w (get "/")))
      val _ = w (mk "POST" "/" [] "")
      val () = checkInt "when: the middleware is applied to the handler once" (1, !built)
      val u = M.unless isPost tag ok
      val () = checkInt "unless: predicate true skips" (200, status (u (mk "POST" "/" [] "")))
      val () = checkInt "unless: predicate false applies" (201, status (u (get "/")))
      val () = checkString "mapRequest rewrites before the handler"
        ("GET /new", body (M.mapRequest (fn r => mk (#method r) "/new" [] "") echo (get "/old")))
      val () = checkInt "mapResponse rewrites after the handler"
        (202, status (M.mapResponse (fn r => Http.text 202 (#body r)) ok (get "/")))
      val () = checkString "mapResponseWith sees the request"
        ("/q:ok", body (M.mapResponseWith (fn (rq, rs) => Http.text 200 (#target rq ^ ":" ^ #body rs)) ok (get "/q")))
      val called = ref 0
      val counted : M.handler = fn _ => (called := !called + 1; Http.text 200 "inner")
      val sc = M.shortCircuit (fn r => if #target r = "/stop" then SOME (Http.text 403 "no") else NONE) counted
      val () = checkInt "shortCircuit answers" (403, status (sc (get "/stop")))
      val () = checkInt "shortCircuit did not call the handler" (0, !called)
      val () = checkString "shortCircuit falls through" ("inner", body (sc (get "/go")))
      val () = checkInt "shortCircuit called the handler once" (1, !called)
      val ce = M.catchErrorsWith (fn (rq, e) => Http.text 500 (#target rq ^ " " ^ exnName e))
      val () = checkString "catchErrorsWith gets request and exception" ("/t Boom", body (ce boom (get "/t")))
      val () = checkString "catchErrorsWith passes a normal response" ("ok", body (ce ok (get "/t")))
      val () = checkBool "catchErrorsWith does not catch what onError raises"
        (true, (ignore (M.catchErrorsWith (fn _ => raise Other) boom (get "/")); false)
               handle Other => true | _ => false)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  (* The path rule of `static`, spelled out with the vendored functions, as a
     reference for normalizePath. *)
  fun referenceNormalize s =
    let
      fun protect (#"%" :: #"2" :: c :: rest, acc) =
            if c = #"F" orelse c = #"f"
            then protect (rest, #"F" :: #"2" :: #"5" :: #"2" :: #"%" :: acc)
            else protect (#"2" :: c :: rest, #"%" :: acc)
        | protect (c :: rest, acc) = protect (rest, c :: acc)
        | protect ([], acc) = String.implode (List.rev acc)
    in
      Uri.removeDotSegments (Percent.decode (protect (String.explode s, [])))
    end

  fun paths () =
    let
      val () = section "normalizePath and predicates"
      fun np (name, input, expected) = checkString name (expected, M.normalizePath input)
      val () = List.app np
        [ ("plain path unchanged", "/a/b.txt", "/a/b.txt")
        , ("space decoded", "/my%20file", "/my file")
        , ("encoded dot decoded", "/i%2Ex", "/i.x")
        , ("encoded slash kept, upper-cased", "/a%2fb", "/a%2Fb")
        , ("decoded once", "/a%2520b", "/a%20b")
        , ("lone percent literal", "/100%", "/100%")
        , ("short escape literal", "/a%4", "/a%4")
        , ("bad hex literal", "/a%zz", "/a%zz")
        , ("dot segment removed", "/a/./b", "/a/b")
        , ("double dot removes a segment", "/a/b/../c", "/a/c")
        , ("encoded double dot removes a segment", "/a/%2e%2E/c", "/c")
        , ("cannot climb above the root", "/../../x", "/x")
        , ("trailing double dot leaves a slash", "/a/b/..", "/a/")
        , ("trailing dot leaves a slash", "/a/.", "/a/")
        , ("empty path", "", "")
        , ("relative leading dots dropped", "../x", "x")
        , ("empty segments kept", "/a//b", "/a//b")
        , ("high byte decoded", "/%C3%A9", "/\195\169") ]
      val differ = ref 0
      val firstBad = ref ""
      fun probe alphabet =
        let
          val p = randString alphabet 24
        in
          if M.normalizePath p = referenceNormalize p then ()
          else (differ := !differ + 1; if !firstBad = "" then firstBad := p else ())
        end
      val () = List.app (fn _ => probe "/.%2fF5a") (List.tabulate (6000, fn i => i))
      val () = List.app (fn _ => probe "/..%%2eE25fFxz ") (List.tabulate (6000, fn i => i))
      val () = checkString "normalizePath agrees with the vendored functions on 12000 random paths"
        ("0 ", Int.toString (!differ) ^ " " ^ !firstBad)
      (* static itself, as a second witness: a key equal to the normalized path
         must be found by the request for the raw path *)
      val misses = ref 0
      fun viaStatic _ =
        let
          (* a second slash at the front would make the target name a host *)
          val p = "/a" ^ randString "/.%2fF5a" 20
          val key = M.normalizePath p
          val target = p
        in
          if body (M.static [(key, ("t", "hit"))] notFound (get target)) = "hit" then ()
          else misses := !misses + 1
        end
      val () = List.app viaStatic (List.tabulate (3000, fn i => i))
      val () = checkInt "static finds normalizePath of 3000 random paths" (0, !misses)
      val big = repeat 40000 "/ab/../c%41"
      val bigOut = M.normalizePath big
      val () = checkInt "normalizePath on 440000 bytes" (120000, String.size bigOut)
      val () = checkString "normalizePath on 440000 bytes: content" ("/cA/cA/cA", String.substring (bigOut, 0, 9))
      val dots = M.normalizePath (repeat 100000 "/..")
      val () = checkString "normalizePath on 100000 double dots" ("/", dots)
      val () = checkString "requestPath drops the query" ("/a b", M.requestPath (get "/a%20b?x=%2F"))
      val () = checkString "requestPath of an absolute-form target" ("/p", M.requestPath (get "http://h.test/q/../p"))
      val () = checkBool "pathIs on the decoded path" (true, M.pathIs "/a b" (get "/a%20b"))
      val () = checkBool "pathIs ignores a trailing slash, as a router does" (true, M.pathIs "/a" (get "/a/"))
      val () = checkBool "pathPrefix: the prefix itself" (true, M.pathPrefix "/api" (get "/api"))
      val () = checkBool "pathPrefix: below it" (true, M.pathPrefix "/api" (get "/api/v1?x=1"))
      val () = checkBool "pathPrefix: not a longer name" (false, M.pathPrefix "/api" (get "/apix"))
      val () = checkBool "pathPrefix: holds if only the undotted reading is below it" (true, M.pathPrefix "/api" (get "/api/../admin"))
      val () = checkBool "pathPrefix: trailing slash on the prefix ignored" (true, M.pathPrefix "/api/" (get "/api"))
      val () = checkBool "pathPrefix: root holds for every path" (true, M.pathPrefix "/" (get "/x"))
      val () = checkBool "pathPrefix: empty prefix holds for every path" (true, M.pathPrefix "" (get "/x"))
      val () = checkBool "pathPrefix: root holds for an asterisk target too" (true, M.pathPrefix "/" (mk "OPTIONS" "*" [] ""))
      val () = checkBool "methodIs exact" (true, M.methodIs "GET" (get "/"))
      val () = checkBool "methodIs is case-sensitive" (false, M.methodIs "get" (get "/"))
      fun host t hs = M.requestHost (getH t hs)
      val () = checkBool "requestHost from the Host field" (true, host "/" [("Host", "Files.Test:8080")] = SOME "files.test")
      val () = checkBool "requestHost prefers an absolute-form target"
        (true, host "http://A.test/x" [("Host", "b.test")] = SOME "a.test")
      val () = checkBool "requestHost: no Host field" (true, host "/" [] = NONE)
      val () = checkBool "requestHost: repeated Host field" (true, host "/" [("Host", "a.test"), ("Host", "a.test")] = NONE)
      val () = checkBool "requestHost: userinfo refused" (true, host "/" [("Host", "u@a.test")] = NONE)
      val () = checkBool "requestHost: port must be digits" (true, host "/" [("Host", "a.test:x")] = NONE)
      val () = checkBool "requestHost: empty host refused" (true, host "/" [("Host", ":80")] = NONE)
      val () = checkBool "requestHost: IPv6 literal keeps brackets" (true, host "/" [("Host", "[::1]:8080")] = SOME "[::1]")
      val () = checkBool "hostIs ignores case and port" (true, M.hostIs "FILES.test" (getH "/" [("Host", "files.TEST:81")]))
      val () = checkBool "hostIs false for another host" (false, M.hostIs "a.test" (getH "/" [("Host", "b.test")]))
      val () = checkBool "hostIs false without a Host field" (false, M.hostIs "" (get "/"))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  (* Handlers that read the target themselves, each in its own way, to stand
     behind the guards. `rawSegments` is how sml-router's `dispatch` reads it
     and `stdSegments` how its `dispatchStd` does (that library is not a
     dependency, so the rules are written out here). *)
  fun rawFields (r : M.request) =
    let
      val t = #target r
      val p = if String.isPrefix "/" t
              then Substring.string (Substring.takel (fn c => c <> #"?" andalso c <> #"#") (Substring.full t))
              else #path (Uri.parse t)
    in
      List.map Percent.decode (String.fields (fn c => c = #"/") p)
    end
  fun full fs = List.filter (fn s => s <> "") fs
  fun undot fs =
    List.rev (List.foldl (fn (".", out) => out | ("..", _ :: out) => out | ("..", []) => [] | (s, out) => s :: out) [] fs)
  fun rawSegments r = full (rawFields r)
  fun stdSegments r = full (undot (rawFields r))
  (* a server that drops empty segments first, and one that also splits at
     encoded slashes and backslashes *)
  fun mergedSegments r = undot (full (rawFields r))
  fun looseSegments r =
    undot (full (List.concat (List.map (String.fields (fn c => c = #"/" orelse c = #"\\")) (rawFields r))))

  (* answers with the area the handler thinks the request is in *)
  fun area segments : M.handler = fn r =>
    Http.text 200
      (case segments r of
           s :: _ => if String.map Char.toLower s = "admin" then "admin" else if s = "public" then "public" else "other"
         | [] => "other")
  val oldStatic : M.handler = fn r =>
    let
      val files = List.map (fn (k, t) => (k, (t, t)))
        [("/admin", "admin"), ("/admin/*", "admin"), ("/public", "public"), ("/public/*", "public")]
    in
      M.static files (fn _ => Http.text 200 "other") r
    end
  val newStatic =
    M.staticWith { files = [ (M.Exact "/admin", "admin"), (M.Pattern "/admin/*", "admin")
                           , (M.Exact "/public", "public"), (M.Pattern "/public/*", "public") ]
                 , typeOf = fn _ => "t", index = NONE } (fn _ => Http.text 200 "other")
  val readers =
    [ area rawSegments, area stdSegments, area mergedSegments, area looseSegments, oldStatic, newStatic
    , M.mount "/admin" (fn _ => Http.text 200 "admin")
        (M.mount "/public" (fn _ => Http.text 200 "public") (fn _ => Http.text 200 "other")) ]
  (* the same behind a mount: their area is "/api/admin" there *)
  val mounted = List.map (fn h => M.mount "/api" h (fn _ => Http.text 200 "other")) readers

  fun guards () =
    let
      val () = section "path guards in front of handlers that read the target"
      val deny : M.middleware = fn _ => fn _ => Http.text 401 "denied"
      (* targets that some handler takes for a path under /admin *)
      val hostile =
        [ "/admin", "/admin/", "/admin/users", "//admin/users", "///admin", "/admin/../x", "/admin/%2e%2e/x"
        , "/admin/..", "/x/../admin/users", "/x/%2E%2e/admin", "/x//../admin", "/x/y//../../admin", "/%61dmin/users"
        , "/./admin", "/admin//users", "/admin/users?x", "/admin#x", "//h/admin/users", "//h?/admin"
        , "http://h.test/admin", "http://h.test//admin/x", "http:admin/x", "admin/x", "/x%2F..%2Fadmin"
        , "/x\\..\\admin", "/x%5c..%5cadmin/y", "\\admin", "/ADMIN/x", "/admin%2Fusers", "/%2561dmin" ]
      fun reached mw hs want targets =
        List.filter (fn t => List.exists (fn h => body (mw h (get t)) = want) hs) targets
      val guard = M.when (M.pathPrefix "/admin") deny
      val () = checkStringList "when (pathPrefix \"/admin\"): no written-out target gets past it"
        ([], reached guard readers "admin" hostile)
      val () = checkBool "and most of them reach /admin without it"
        (true, List.length (reached M.identity readers "admin" hostile) >= 27)
      val () = checkStringList "pathPrefix leaves other paths alone" ([],
        List.filter (fn t => M.pathPrefix "/admin" (get t))
          ["/", "/administrator", "/x/admin", "/x?/admin", "/x#/admin", "/admin.html", "//h/x/admin", "http://admin/x", "*"])
      val () = checkStringList "pathIs: every spelling of one path" ([],
        List.filter (fn t => not (M.pathIs "/a/b" (get t)))
          ["/a/b", "/a/b/", "//a/b", "/a//b", "/x/../a/b", "/a/%62?q", "/A/b", "/a%2fb", "//h/a/b", "http://h.test/a/b"])
      val () = checkStringList "pathIs: other paths" ([],
        List.filter (M.pathIs "/a/b" o get) ["/a", "/a/b/c", "/a/bc", "/", "/b/a"])
      val () = checkBool "pathPrefix: the prefix may be written encoded" (true, M.pathPrefix "/my%20dir" (get "/my dir/x"))
      val () = checkBool "pathPrefix: encoded slash in the prefix" (true, M.pathPrefix "/a%2Fb" (get "/a%2fb/c"))
      val keyed = M.staticWith { files = [(M.Exact "/a%2Fb", "secret")], typeOf = fn _ => "t", index = NONE } notFound
      val () = checkString "staticWith finds a key with an encoded slash through a double escape" ("secret", body (keyed (get "/a%252Fb")))
      val () = checkInt "and pathPrefix guards that spelling too" (401, status (M.when (M.pathPrefix "/a%2Fb") deny keyed (get "/a%252Fb")))

      (* a mounted handler resolves ".." against its own root *)
      val strip : M.middleware = fn inner => fn rq =>
        if String.isPrefix "/api/" (#target rq)
        then inner (mk "GET" (String.extract (#target rq, 4, NONE)) [] "") else notFound rq
      val inApi = strip (area stdSegments)
      val () = checkString "a handler behind a prefix stripper sees /admin" ("admin", body (inApi (get "/api/../admin")))
      val () = checkInt "pathPrefix \"/api/admin\" covers it" (401, status (M.when (M.pathPrefix "/api/admin") deny inApi (get "/api/../admin")))

      (* the other direction *)
      val open' = M.unless (M.pathOnlyUnder "/public") deny
      val sneaky =
        [ "/public/../admin", "/public/%2e%2e/admin", "/public/%2E./admin", "/public//../admin", "/public/..%2Fadmin"
        , "/public/..%2f..%2fadmin", "/public/..\\admin", "/public%5c..%5cadmin", "/public\\..\\admin", "//public/admin"
        , "//admin/public", "//public/../admin", "/admin/../public", "http://h.test/public/../admin", "public/x", "http:public/x" ]
      val () = checkStringList "unless (pathOnlyUnder \"/public\"): none of these skips the check"
        ([], List.filter (fn t => status (open' ok (get t)) <> 401) sneaky)
      val () = checkBool "unless (pathPrefix \"/public\") is the hole the signature describes"
        (true, body (M.unless (M.pathPrefix "/public") deny (area stdSegments) (get "/public/../admin")) = "admin")
      val () = checkBool "when (pathOnlyUnder \"/admin\") is the other one"
        (true, body (M.when (M.pathOnlyUnder "/admin") deny (area rawSegments) (get "//admin/x")) = "admin")
      val () = checkStringList "pathOnlyUnder: plain targets below the prefix" ([],
        List.filter (fn t => not (M.pathOnlyUnder "/public/" (get t)))
          ["/public", "/public/", "/public/a/b.css?x=/../y", "/%70ublic/a%20b", "http://h.test/public/x", "HTTPS://h.test:8443/public"])
      val () = checkStringList "pathOnlyUnder: other paths" ([],
        List.filter (M.pathOnlyUnder "/public" o get) ["/", "/publicx", "/PUBLIC/x", "/x/public", "*", "", "http://public/x"])
      val () = checkBool "pathOnlyUnder: a CONNECT target is no path" (false, M.pathOnlyUnder "/" (mk "CONNECT" "/x" [] ""))
      val () = checkBool "pathOnlyUnder \"/\" holds for a plain path" (true, M.pathOnlyUnder "/" (get "/x"))
      val () = checkBool "pathOnlyIs: the path" (true, M.pathOnlyIs "/login" (get "/login?next=/"))
      val () = checkBool "pathOnlyIs: the root" (true, M.pathOnlyIs "/" (get "http://h.test"))
      val () = checkStringList "pathOnlyIs: anything else" ([],
        List.filter (M.pathOnlyIs "/login" o get) ["/login/", "//login", "/login/x", "/Login", "/x/../login", "/login%2F", "/"])
      val () = checkBool "pathOnlyIs: a trailing slash must match" (true, M.pathOnlyIs "/d/" (get "/d/") andalso not (M.pathOnlyIs "/d/" (get "/d")))

      (* strictTarget *)
      val strict = M.strictTarget ok
      fun code m t = status (strict (mk m t [] ""))
      val () = checkStringList "strictTarget: plain targets pass" ([],
        List.filter (fn t => code "GET" t <> 200)
          [ "/", "/a", "/a/", "/a/b.c?x=//y/../z%2F\\", "/...", "/.well-known/x", "/a..b/..c", "/a%20b", "/%C3%A9", "/a;v=1:2@3"
          , "http://h.test", "http://h.test/", "https://h.test:8443/a?b", "/100%25", "/?" ])
      val () = checkStringList "strictTarget: ambiguous targets get 400" ([],
        List.filter (fn t => code "GET" t <> 400)
          [ "//a", "/a//b", "/a//", "//", "/a\\b", "/a%5Cb", "/a%5cb", "/.", "/..", "/a/.", "/a/../b", "/a/./b", "/%2e", "/a/%2E%2e/b"
          , "/a/.%2e", "/a%2Fb", "/a%2fb", "/a%00", "/a\000b", "/a%0d%0ab", "/a%7f", "/a b", "/a?x y", "/a#b", "/a%", "/a%4", "/a%zz", "/a%252Fb", "/a%2541"
          , "", "a", "*", "h.test:80", "http:/a", "http://", "http:///a", "http://h.test//a", "http://h.test/../a", "http://h\\x/a", "ftp://h.test/a" ])
      val () = checkInt "strictTarget: OPTIONS *" (200, code "OPTIONS" "*")
      val () = checkInt "strictTarget: CONNECT host:port" (200, code "CONNECT" "h.test:443")
      val () = checkInt "strictTarget: CONNECT IPv6" (200, code "CONNECT" "[::1]:443")
      val () = checkIntList "strictTarget: CONNECT with anything else" ([400, 400, 400, 400, 400, 400, 400],
        List.map (code "CONNECT") ["/x", "h.test", "http://h.test/", "u@h.test:443", "h.test:443/x", "h test:443", "h/../x:443"])
      val called = ref 0
      val refused = M.strictTarget (fn _ => (called := !called + 1; Http.text 200 "")) (get "/a/..")
      val () = checkString "strictTarget: 400 body" ("Bad Request", body refused)
      val () = checkInt "strictTarget: handler not called" (0, !called)

      (* random targets, every reader, both directions *)
      val toks = Vector.fromList
        [ "/", "/", "/", "//", "admin", "admin", "%61dmin", "ADMIN", "public", "public", "/api", "api", "..", "/..", "/../", "."
        , "%2e", "%2E%2e", "%2F", "%5c", "\\", "%00", "x", "?", "#", "%252F", "http://h", "http:", "/admin/", "/public/" ]
      fun randTarget _ =
        String.concat (List.tabulate (1 + rand 8, fn _ => Vector.sub (toks, rand (Vector.length toks))))
      val targets = List.map randTarget (List.tabulate (20000, fn i => i))
      (* most of these start below the mount, the others anywhere *)
      val targetsIn = List.map (fn t => if rand 4 = 0 then t else "/api" ^ t) targets
      fun count f = List.length (List.filter f targets)
      fun countIn f = List.length (List.filter f targetsIn)
      fun someBody hs want t = List.exists (fn h => body (h (get t)) = want) hs
      fun wrap mw = List.map (fn h => mw h)
      val admin = wrap guard readers
      val adminIn = wrap (M.when (M.pathPrefix "/api/admin") deny) mounted
      val public = wrap open' readers
      val publicIn = wrap (M.unless (M.pathOnlyUnder "/api/public") deny) mounted
      fun leaks hs t = List.exists (fn h => let val b = body (h (get t)) in b <> "denied" andalso b <> "public" end) hs
      val () = checkInt "20000 random targets: when (pathPrefix ..) lets none through" (0, count (someBody admin "admin"))
      val () = checkInt "20000 random targets: when (pathPrefix ..) in front of a mount" (0, countIn (someBody adminIn "admin"))
      val () = checkInt "20000 random targets: unless (pathOnlyUnder ..) frees only public ones" (0, count (leaks public))
      val () = checkInt "20000 random targets: unless (pathOnlyUnder ..) in front of a mount" (0, countIn (leaks publicIn))
      val () = checkBool "20000 random targets: enough of them matter"
        (true, count (someBody readers "admin") > 2000 andalso countIn (someBody mounted "admin") > 500
               andalso count (someBody public "public") > 200 andalso countIn (someBody publicIn "public") > 100)
      val () = checkInt "behind strictTarget all readings are one" (0,
        count (fn t => M.plainTarget (get t)
                       andalso (rawSegments (get t) <> looseSegments (get t) orelse rawSegments (get t) <> stdSegments (get t)
                                orelse String.concat (List.map (fn s => "/" ^ s) (rawSegments (get t)))
                                       <> (let val p = M.requestPath (get t)
                                           in if String.isSuffix "/" p then String.substring (p, 0, String.size p - 1) else p end))))

      (* size *)
      val long = repeat 100000 "/a/../%2e%2e\\b"
      val () = checkBool "pathPrefix on a 1300000-byte target" (false, M.pathPrefix "/admin" (get long))
      val () = checkBool "plainTarget on a 1000000-byte target" (true, M.plainTarget (get (repeat 100000 "/abcdef%20")))
      val () = checkBool "pathOnlyUnder with a 100000-segment prefix" (true,
        let val p = repeat 100000 "/ab" in M.pathOnlyUnder p (get (p ^ "/c")) end)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun limits () =
    let
      val () = section "limitTarget / limitHeaders"
      val lt = M.limitTarget 8 ok
      val () = checkInt "limitTarget: at the limit" (200, status (lt (get "/1234567")))
      val over = lt (get "/12345678")
      val () = checkInt "limitTarget: one over" (414, status over)
      val () = checkString "limitTarget: reason phrase" ("URI Too Long", #reason over)
      val () = checkInt "limitTarget counts the query" (414, status (lt (get "/a?bcdefg")))
      val () = checkInt "limitTarget 0 rejects every target" (414, status (M.limitTarget 0 ok (get "/")))
      val called = ref 0
      val counted : M.handler = fn _ => (called := !called + 1; Http.text 200 "")
      val _ = M.limitTarget 1 counted (get "/long")
      val () = checkInt "limitTarget does not call the handler" (0, !called)
      (* "A: 1" counts 1 + 1 + 4 = 6 *)
      fun lh c b hs = status (M.limitHeaders { count = c, bytes = b } ok (getH "/" hs))
      val () = checkInt "limitHeaders: within both" (200, lh 2 12 [("A", "1"), ("B", "2")])
      val () = checkInt "limitHeaders: one field too many" (431, lh 1 100 [("A", "1"), ("B", "2")])
      val () = checkInt "limitHeaders: one byte too many" (431, lh 2 11 [("A", "1"), ("B", "2")])
      val () = checkInt "limitHeaders: no fields" (200, lh 0 0 [])
      val () = checkString "limitHeaders: reason phrase"
        ("Request Header Fields Too Large",
         #reason (M.limitHeaders { count = 0, bytes = 0 } ok (getH "/" [("A", "1")])))
      val many = List.tabulate (100000, fn i => ("X-" ^ Int.toString i, "v"))
      val () = checkInt "limitHeaders over 100000 fields" (431, lh 200000 1000 many)
      val () = checkInt "limitHeaders: 100000 fields within limits" (200, lh 100000 1188890 many)
      val () = checkInt "limitHeaders: 100000 fields, one byte short" (431, lh 100000 1188889 many)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun logging () =
    let
      val () = section "logWith / logWithRaised"
      val lines = ref ([] : string list)
      fun sink s = lines := s :: !lines
      fun fmt (rq : M.request, rs : M.response) = #target rq ^ " " ^ Int.toString (#status rs)
      val h = M.logWith sink fmt ok
      val _ = h (get "/a")
      val _ = h (get "/b")
      val () = checkStringList "logWith: one line per request, in order" (["/a 200", "/b 200"], List.rev (!lines))
      val () = lines := []
      val () = checkBool "logWith: a raising handler propagates"
        (true, (ignore (M.logWith sink fmt boom (get "/x")); false) handle Boom => true)
      val () = checkStringList "logWith: and leaves no line" ([], !lines)
      val both = M.logWithRaised sink { ok = fmt, raised = fn (rq, e) => #target rq ^ " ! " ^ exnName e }
      val () = checkBool "logWithRaised re-raises the same exception"
        (true, (ignore (both boom (get "/x")); false) handle Boom => true | _ => false)
      val _ = both ok (get "/y")
      val () = checkStringList "logWithRaised logs both kinds" (["/x ! Boom", "/y 200"], List.rev (!lines))
      val count = ref 0
      val total = ref 0
      val counting = M.logWith (fn s => (count := !count + 1; total := !total + String.size s)) fmt ok
      val rq = get "/n"
      fun loop 0 = () | loop n = (ignore (counting rq); loop (n - 1))
      val () = loop 200000
      val () = checkInt "logWith: 200000 requests, 200000 lines" (200000, !count)
      val () = checkInt "logWith: bytes written" (1200000, !total)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun staticFiles () =
    let
      val () = section "staticWith"
      fun typeOf p =
        if String.isSuffix ".html" p then "text/html"
        else if String.isSuffix ".css" p then "text/css"
        else "application/octet-stream"
      val site = M.staticWith
        { files = [ (M.Exact "/index.html", "<p>home</p>")
                  , (M.Exact "/docs/index.html", "<p>docs</p>")
                  , (M.Exact "/a[1].txt", "brackets")
                  , (M.Exact "/my file.css", "b{}")
                  , (M.Pattern "/assets/*", "blob")
                  , (M.Exact "/assets/late.css", "never")
                  , (M.Exact "/a%2Fb", "slash") ]
        , typeOf = typeOf, index = SOME "index.html" } notFound
      val r = site (get "/index.html")
      val () = checkInt "exact key: status" (200, status r)
      val () = checkString "exact key: body" ("<p>home</p>", body r)
      val () = checkStringList "Content-Type from typeOf" (["text/html"], all r "Content-Type")
      val () = checkStringList "Content-Length on GET" (["11"], all r "Content-Length")
      val h = site (mk "HEAD" "/index.html" [] "")
      val () = checkString "HEAD: empty body" ("", body h)
      val () = checkStringList "HEAD: the GET length" (["11"], all h "Content-Length")
      val () = checkStringList "HEAD: the GET type" (["text/html"], all h "Content-Type")
      val () = checkString "index for the root" ("<p>home</p>", body (site (get "/")))
      val d = site (get "/docs/")
      val () = checkString "index for a directory" ("<p>docs</p>", body d)
      val () = checkStringList "index: type of the index file" (["text/html"], all d "Content-Type")
      val () = checkInt "no index without the trailing slash" (404, status (site (get "/docs")))
      val () = checkInt "no index file, no answer" (404, status (site (get "/other/")))
      val () = checkString "exact key with brackets answers its own path" ("brackets", body (site (get "/a[1].txt")))
      val () = checkInt "exact key is not a pattern" (404, status (site (get "/a1.txt")))
      val () = checkString "decoded path matches a key with a space" ("b{}", body (site (get "/my%20file.css")))
      val () = checkStringList "type of a decoded path" (["text/css"], all (site (get "/my%20file.css")) "Content-Type")
      val () = checkString "pattern key" ("blob", body (site (get "/assets/x/y.bin")))
      val () = checkString "list order: earlier pattern wins over later exact" ("blob", body (site (get "/assets/late.css")))
      val () = checkStringList "type of the path a pattern matched" (["text/css"], all (site (get "/assets/late.css")) "Content-Type")
      val () = checkString "dot segments removed first" ("<p>home</p>", body (site (get "/assets/../index.html")))
      val () = checkString "encoded slash stays encoded" ("slash", body (site (get "/a%2fb")))
      val () = checkInt "a real slash is not an encoded one" (404, status (site (get "/a/b")))
      val () = checkInt "POST falls through" (404, status (site (mk "POST" "/index.html" [] "")))
      val () = checkString "query ignored" ("<p>home</p>", body (site (get "/index.html?v=2")))
      val glued = M.staticWith { files = [(M.Exact "/dirindex.html", "x")], typeOf = typeOf, index = SOME "index.html" } notFound
      val () = checkInt "index name is only appended after a slash" (404, status (glued (get "/dir")))
      val noIndex = M.staticWith { files = [(M.Exact "/d/index.html", "x")], typeOf = typeOf, index = NONE } notFound
      val () = checkInt "index = NONE serves no directory" (404, status (noIndex (get "/d/")))
      val asked = ref ([] : string list)
      val echoType = M.staticWith { files = [(M.Pattern "/pub/*", "x"), (M.Exact "/n\000", "x")]
                                  , typeOf = fn p => (asked := p :: !asked; p), index = SOME "i" } notFound
      fun statusOf t = status (echoType (get t))
      val () = checkIntList "a decoded control character is a miss"
        ([404, 404, 404, 404, 404], List.map statusOf ["/pub/x%0d%0aSet-Cookie:%20a=b", "/pub/%00", "/pub/%7F", "/n%00", "/pub/\t/"])
      val () = checkStringList "and typeOf never sees it" ([], !asked)
      val () = checkInt "a space or a high byte is no control character" (200, statusOf "/pub/a%20b%C3%A9")
      val empty = M.staticWith { files = [(M.Exact "/e", "")], typeOf = typeOf, index = NONE } notFound
      val () = checkStringList "empty file: Content-Length 0" (["0"], all (empty (get "/e")) "Content-Length")
      val compiled = ref 0
      val manyFiles = List.tabulate (100000, fn i => (M.Exact ("/f/" ^ Int.toString i), Int.toString i))
      val big = M.staticWith { files = manyFiles @ [(M.Pattern "/g/*", "g")]
                             , typeOf = fn _ => (compiled := !compiled + 1; "t"), index = NONE } notFound
      val () = checkString "100000 keys: last exact key" ("99999", body (big (get "/f/99999")))
      val () = checkString "100000 keys: pattern after them" ("g", body (big (get ("/g/" ^ repeat 100000 "ab"))))
      val () = checkInt "typeOf called once per hit" (2, !compiled)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun corsTests () =
    let
      val () = section "cors"
      val origin = "https://app.test"
      val cfg : M.cors =
        { allowOrigin = M.originIn [origin], allowMethods = ["GET", "PUT"]
        , allowHeaders = ["Content-Type", "X-Token"], exposeHeaders = ["X-Total", "X-Page"]
        , allowCredentials = false, maxAge = SOME 600 }
      val called = ref 0
      val inner : M.handler = fn _ =>
        (called := !called + 1
        ; Http.response 200 (Headers.fromList [("Vary", "Accept"), ("Access-Control-Allow-Origin", "stale")]) "data")
      val app = M.cors cfg inner
      fun pre org m hs = mk "OPTIONS" "/r"
        ([("Origin", org), ("Access-Control-Request-Method", m)]
         @ (case hs of "" => [] | _ => [("Access-Control-Request-Headers", hs)])) ""
      val p = app (pre origin "PUT" "content-type, x-token")
      val () = checkInt "preflight: 204" (204, status p)
      val () = checkInt "preflight: handler not called" (0, !called)
      val () = checkStringList "preflight: origin echoed" ([origin], all p "Access-Control-Allow-Origin")
      val () = checkStringList "preflight: methods" (["GET, PUT"], all p "Access-Control-Allow-Methods")
      val () = checkStringList "preflight: headers" (["Content-Type, X-Token"], all p "Access-Control-Allow-Headers")
      val () = checkStringList "preflight: max age" (["600"], all p "Access-Control-Max-Age")
      val () = checkStringList "preflight: no credentials field" ([], all p "Access-Control-Allow-Credentials")
      val () = checkStringList "preflight: Vary"
        (["Origin", "Access-Control-Request-Method", "Access-Control-Request-Headers"], all p "Vary")
      val () = checkStringList "preflight: no Content-Length on a 204" ([], all p "Content-Length")
      val () = checkString "preflight: empty body" ("", body p)
      fun refused name r =
        ( checkInt (name ^ ": still 204") (204, status r)
        ; checkInt (name ^ ": no Access-Control fields")
            (0, Headers.size (Headers.filter (fn (k, _) => String.isPrefix "Access-Control-" k) (#headers r)))
        ; checkInt (name ^ ": Vary present") (3, List.length (all r "Vary")) )
      val () = refused "preflight from another origin" (app (pre "https://evil.test" "PUT" ""))
      val () = refused "preflight for a method not listed" (app (pre origin "DELETE" ""))
      val () = refused "preflight method is case-sensitive" (app (pre origin "put" ""))
      val () = refused "preflight for a header not listed" (app (pre origin "PUT" "x-token, x-other"))
      val () = refused "preflight with a header that is not a token" (app (pre origin "PUT" "x token"))
      val () = refused "preflight with an origin that differs in case" (app (pre "https://APP.test" "GET" ""))
      val noHs = app (pre origin "GET" "")
      val () = checkStringList "preflight without requested headers is granted" ([origin], all noHs "Access-Control-Allow-Origin")
      val () = checkInt "no preflight reached the handler" (0, !called)
      (* actual requests *)
      val a = app (getH "/r" [("Origin", origin)])
      val () = checkInt "actual: handler called" (1, !called)
      val () = checkString "actual: body kept" ("data", body a)
      val () = checkStringList "actual: origin set, replacing the handler's" ([origin], all a "Access-Control-Allow-Origin")
      val () = checkStringList "actual: expose headers" (["X-Total, X-Page"], all a "Access-Control-Expose-Headers")
      val () = checkStringList "actual: Vary appended, not replaced" (["Accept", "Origin"], all a "Vary")
      val () = checkStringList "actual: no methods field" ([], all a "Access-Control-Allow-Methods")
      val b = app (getH "/r" [("Origin", "https://evil.test")])
      val () = checkInt "actual from another origin: still served" (200, status b)
      val () = checkStringList "actual from another origin: handler's field untouched" (["stale"], all b "Access-Control-Allow-Origin")
      val () = checkStringList "actual from another origin: no expose field" ([], all b "Access-Control-Expose-Headers")
      val () = checkStringList "actual from another origin: Vary" (["Accept", "Origin"], all b "Vary")
      val c = app (get "/r")
      val () = checkStringList "no Origin: Vary still added" (["Accept", "Origin"], all c "Vary")
      val () = checkStringList "no Origin: no expose field" ([], all c "Access-Control-Expose-Headers")
      val two = app (getH "/r" [("Origin", origin), ("Origin", origin)])
      val () = checkStringList "two Origin fields: not treated as allowed" ([], all two "Access-Control-Expose-Headers")
      val sofar = !called
      val plain = app (mk "OPTIONS" "/r" [("Origin", origin)] "")
      val () = checkInt "OPTIONS without a request method is an ordinary request" (sofar + 1, !called)
      val () = checkInt "OPTIONS without a request method: handler's status" (200, status plain)
      (* credentials and wildcard *)
      val cred : M.cors =
        { allowOrigin = fn _ => true, allowMethods = ["POST"], allowHeaders = ["*"]
        , exposeHeaders = [], allowCredentials = true, maxAge = SOME ~5 }
      val capp = M.cors cred ok
      val cp = capp (pre "https://any.test" "POST" "x-one, x-two")
      val () = checkStringList "credentials: origin echoed, never a star" (["https://any.test"], all cp "Access-Control-Allow-Origin")
      val () = checkStringList "credentials: field sent" (["true"], all cp "Access-Control-Allow-Credentials")
      val () = checkStringList "credentials with wildcard headers: names repeated" (["x-one, x-two"], all cp "Access-Control-Allow-Headers")
      val () = checkStringList "negative max age sent as 0" (["0"], all cp "Access-Control-Max-Age")
      val () = checkStringList "credentials with wildcard: a name that is not a token is refused"
        ([], all (capp (pre "https://any.test" "POST" "x-one, x two")) "Access-Control-Allow-Origin")
      val () = checkStringList "credentials with wildcard, nothing asked: no headers field"
        ([], all (capp (pre "https://any.test" "POST" "")) "Access-Control-Allow-Headers")
      val ca = capp (getH "/" [("Origin", "null")])
      val () = checkStringList "actual with credentials" (["true"], all ca "Access-Control-Allow-Credentials")
      val () = checkStringList "the null origin reaches allowOrigin" (["null"], all ca "Access-Control-Allow-Origin")
      val () = checkStringList "no expose field when the list is empty" ([], all ca "Access-Control-Expose-Headers")
      val inj = capp (getH "/" [("Origin", "https://a.test\r\nX-Evil: 1")])
      val () = checkStringList "an origin with a line break is never echoed" ([], all inj "Access-Control-Allow-Origin")
      val open' : M.cors =
        { allowOrigin = fn _ => true, allowMethods = ["GET"], allowHeaders = ["*"]
        , exposeHeaders = [], allowCredentials = false, maxAge = NONE }
      val op' = M.cors open' ok (pre "https://any.test" "GET" "x-one")
      val () = checkStringList "wildcard headers without credentials: star" (["*"], all op' "Access-Control-Allow-Headers")
      val () = checkStringList "no max age field when NONE" ([], all op' "Access-Control-Max-Age")
      val none : M.cors =
        { allowOrigin = fn _ => true, allowMethods = ["GET"], allowHeaders = []
        , exposeHeaders = [], allowCredentials = false, maxAge = NONE }
      val () = checkStringList "empty allowHeaders: no headers field"
        ([], all (M.cors none ok (pre "https://any.test" "GET" "")) "Access-Control-Allow-Headers")
      val () = checkBool "cors lets a handler's exception through"
        (true, (ignore (M.cors none boom (getH "/" [("Origin", "https://a.test")])); false) handle Boom => true)
      val () = checkBool "originIn: listed" (true, M.originIn ["a", "b"] "b")
      val () = checkBool "originIn: not listed" (false, M.originIn ["a", "b"] "c")
      val () = checkBool "originIn: empty list" (false, M.originIn [] "")
      val wide = String.concatWith ", " (List.tabulate (100000, fn i => "x-h" ^ Int.toString i))
      val wp = M.cors open' ok (pre "https://any.test" "GET" wide)
      val () = checkStringList "100000 requested headers against a wildcard" (["*"], all wp "Access-Control-Allow-Headers")
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun security () =
    let
      val () = section "secureHeaders / csp / cacheControl / allowHosts"
      val d = M.secureHeaders M.defaultSecure ok (get "/")
      val () = checkStringList "default: frame options" (["DENY"], all d "X-Frame-Options")
      val () = checkStringList "default: referrer policy" (["no-referrer"], all d "Referrer-Policy")
      val () = checkStringList "default: nosniff" (["nosniff"], all d "X-Content-Type-Options")
      val () = checkStringList "default: no HSTS" ([], all d "Strict-Transport-Security")
      val () = checkStringList "default: no CSP" ([], all d "Content-Security-Policy")
      val full : M.secure =
        { hsts = SOME 86400, frameOptions = SOME "SAMEORIGIN", referrerPolicy = NONE
        , noSniff = false, csp = SOME "default-src 'none'" }
      val own : M.handler = fn _ =>
        Http.response 200 (Headers.fromList [("content-security-policy", "img-src *")]) ""
      val f = M.secureHeaders full own (get "/")
      val () = checkStringList "hsts max-age" (["max-age=86400"], all f "Strict-Transport-Security")
      val () = checkStringList "frame options as given" (["SAMEORIGIN"], all f "X-Frame-Options")
      val () = checkStringList "referrerPolicy NONE: no field" ([], all f "Referrer-Policy")
      val () = checkStringList "noSniff false: no field" ([], all f "X-Content-Type-Options")
      val () = checkStringList "the handler's own CSP is kept" (["img-src *"], all f "Content-Security-Policy")
      val () = checkStringList "CSP added when the handler sets none"
        (["default-src 'none'"], all (M.secureHeaders full ok (get "/")) "Content-Security-Policy")
      val neg = M.secureHeaders { hsts = SOME ~1, frameOptions = NONE, referrerPolicy = NONE, noSniff = false, csp = NONE } ok (get "/")
      val () = checkStringList "negative hsts sent as 0" (["max-age=0"], all neg "Strict-Transport-Security")
      val () = checkString "cspBuild joins directives"
        ("default-src 'self'; img-src 'self' data:; upgrade-insecure-requests",
         M.cspBuild [("default-src", ["'self'"]), ("img-src", ["'self'", "data:"]), ("upgrade-insecure-requests", [])])
      val () = checkString "cspBuild of nothing" ("", M.cspBuild [])
      val () = checkBool "cspValid: ordinary policy" (true, M.cspValid [("default-src", ["'self'", "https://cdn.test"]), ("sandbox", [])])
      val () = checkBool "cspValid: semicolon in a source" (false, M.cspValid [("img-src", ["a;script-src *"])])
      val () = checkBool "cspValid: comma in a source" (false, M.cspValid [("img-src", ["a,b"])])
      val () = checkBool "cspValid: space in a source" (false, M.cspValid [("img-src", ["a b"])])
      val () = checkBool "cspValid: empty source" (false, M.cspValid [("img-src", [""])])
      val () = checkBool "cspValid: bad directive name" (false, M.cspValid [("img src", [])])
      val () = checkBool "cspValid: empty directive name" (false, M.cspValid [("", [])])
      val () = checkBool "cspValid: line break in a source" (false, M.cspValid [("img-src", ["a\r\nb"])])
      val () = checkBool "cspValid: empty policy" (true, M.cspValid [])
      val bigPolicy = M.cspBuild (List.tabulate (100000, fn i => ("d" ^ Int.toString i, ["'self'"])))
      val () = checkInt "cspBuild with 100000 directives" (1488888, String.size bigPolicy)
      val () = checkStringList "cacheControl sets a default" (["max-age=60"], all (M.cacheControl "max-age=60" ok (get "/")) "Cache-Control")
      val stored : M.handler = fn _ => Http.response 200 (Headers.fromList [("Cache-Control", "no-store")]) ""
      val () = checkStringList "cacheControl keeps the handler's" (["no-store"], all (M.cacheControl "max-age=60" stored (get "/")) "Cache-Control")
      val guard = M.allowHosts ["Site.test", "[::1]"] ok
      fun g t hs = status (guard (getH t hs))
      val () = checkInt "allowHosts: listed host" (200, g "/" [("Host", "site.test")])
      val () = checkInt "allowHosts: case and port ignored" (200, g "/" [("Host", "SITE.TEST:8443")])
      val () = checkInt "allowHosts: IPv6 literal" (200, g "/" [("Host", "[::1]:80")])
      val () = checkInt "allowHosts: unlisted host" (400, g "/" [("Host", "evil.test")])
      val () = checkInt "allowHosts: listed name as a prefix only" (400, g "/" [("Host", "site.test.evil.test")])
      val () = checkInt "allowHosts: missing Host" (400, g "/" [])
      val () = checkInt "allowHosts: repeated Host" (400, g "/" [("Host", "site.test"), ("Host", "site.test")])
      val () = checkInt "allowHosts: userinfo" (400, g "/" [("Host", "site.test@evil.test")])
      val () = checkInt "allowHosts: non-numeric port" (400, g "/" [("Host", "site.test:x")])
      val () = checkInt "allowHosts: absolute target must be listed too" (400, g "http://evil.test/" [("Host", "site.test")])
      val () = checkInt "allowHosts: absolute target listed" (200, g "http://site.test/" [("Host", "site.test")])
      fun c m t = status (guard (mk m t [("Host", "site.test")] ""))
      val () = checkInt "allowHosts: CONNECT to an unlisted host" (400, c "CONNECT" "evil.test:443")
      val () = checkInt "allowHosts: CONNECT to a listed host" (200, c "CONNECT" "Site.test:443")
      val () = checkInt "allowHosts: CONNECT with a path" (400, c "CONNECT" "/x")
      val () = checkInt "allowHosts: CONNECT with a URL" (400, c "CONNECT" "http://evil.test/")
      val () = checkInt "allowHosts: a scheme without a host" (400, c "GET" "evil.test:443")
      val () = checkInt "allowHosts: a colon in a path is no scheme" (200, c "GET" "/a:b")
      val () = checkInt "allowHosts: asterisk target" (200, c "OPTIONS" "*")
      val () = checkBool "requestHost of a CONNECT target"
        (true, M.requestHost (mk "CONNECT" "Tunnel.test:443" [("Host", "site.test")] "") = SOME "tunnel.test")
      val () = checkInt "allowHosts: empty list refuses all" (400, status (M.allowHosts [] ok (getH "/" [("Host", "site.test")])))
      val () = checkString "allowHosts: 400 body" ("Bad Request", body (guard (get "/")))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun dates () =
    let
      val () = section "HTTP dates"
      fun show NONE = "NONE"
        | show (SOME ({ year, month, day, hour, minute, second } : M.httpDate)) =
            String.concatWith "-" (List.map Int.toString [year, month, day, hour, minute, second])
      fun p (name, input, expected) = checkString name (expected, show (M.parseHttpDate input))
      val () = List.app p
        [ ("IMF-fixdate", "Tue, 29 Feb 2000 12:34:56 GMT", "2000-2-29-12-34-56")
        , ("RFC 850 form", "Tuesday, 29-Feb-00 12:34:56 GMT", "2000-2-29-12-34-56")
        , ("asctime form", "Tue Feb 29 12:34:56 2000", "2000-2-29-12-34-56")
        , ("asctime with a one-digit day", "Thu Dec  3 01:02:03 2026", "2026-12-3-1-2-3")
        , ("RFC 850 two-digit year 70 is 1970", "Thursday, 01-Jan-70 00:00:00 GMT", "1970-1-1-0-0-0")
        , ("RFC 850 two-digit year 69 is 2069", "Tuesday, 01-Jan-69 00:00:00 GMT", "2069-1-1-0-0-0")
        , ("leap second accepted", "Sat, 31 Dec 2016 23:59:60 GMT", "2016-12-31-23-59-60")
        , ("day name is not checked against the date", "Mon, 29 Feb 2000 12:34:56 GMT", "2000-2-29-12-34-56")
        , ("year 0", "Sat, 01 Jan 0000 00:00:00 GMT", "0-1-1-0-0-0")
        , ("year 9999", "Fri, 31 Dec 9999 23:59:59 GMT", "9999-12-31-23-59-59")
        , ("30 February refused", "Wed, 30 Feb 2000 12:00:00 GMT", "NONE")
        , ("29 February in a common year refused", "Thu, 29 Feb 2001 12:00:00 GMT", "NONE")
        , ("29 February 1900 refused", "Thu, 29 Feb 1900 12:00:00 GMT", "NONE")
        , ("day 00 refused", "Thu, 00 Mar 2001 12:00:00 GMT", "NONE")
        , ("hour 24 refused", "Thu, 01 Mar 2001 24:00:00 GMT", "NONE")
        , ("minute 60 refused", "Thu, 01 Mar 2001 12:60:00 GMT", "NONE")
        , ("second 61 refused", "Thu, 01 Mar 2001 12:00:61 GMT", "NONE")
        , ("lower-case month refused", "Thu, 01 mar 2001 12:00:00 GMT", "NONE")
        , ("unknown day name refused", "Thr, 01 Mar 2001 12:00:00 GMT", "NONE")
        , ("zone other than GMT refused", "Thu, 01 Mar 2001 12:00:00 UTC", "NONE")
        , ("offset zone refused", "Thu, 01 Mar 2001 12:00:00 +0000", "NONE")
        , ("one-digit day in IMF refused", "Thu, 1 Mar 2001 12:00:00 GMT", "NONE")
        , ("double space in IMF refused", "Thu,  01 Mar 2001 12:00:00 GMT", "NONE")
        , ("trailing text refused", "Thu, 01 Mar 2001 12:00:00 GMT ", "NONE")
        , ("leading space refused", " Thu, 01 Mar 2001 12:00:00 GMT", "NONE")
        , ("sign in a number refused", "Thu, 01 Mar 2001 ~1:00:00 GMT", "NONE")
        , ("RFC 850 with a short day name refused", "Tue, 29-Feb-00 12:34:56 GMT", "NONE")
        , ("RFC 850 with a four-digit year refused", "Tuesday, 29-Feb-2000 12:34:56 GMT", "NONE")
        , ("asctime with a zone refused", "Tue Feb 29 12:34:56 2000 GMT", "NONE")
        , ("asctime day 0 refused", "Tue Feb  0 12:34:56 2000", "NONE")
        , ("empty string", "", "NONE")
        , ("a comma alone", ",", "NONE")
        , ("29 commas", repeat 29 ",", "NONE") ]
      fun pin (name, now, input, expected) = checkString name (expected, show (M.parseHttpDateIn now input))
      val () = List.app pin
        [ ("parseHttpDateIn: within 50 years ahead", 2026, "Sunday, 01-Jan-76 00:00:00 GMT", "2076-1-1-0-0-0")
        , ("parseHttpDateIn: 51 years ahead goes back a century", 2026, "Saturday, 01-Jan-77 00:00:00 GMT", "1977-1-1-0-0-0")
        , ("parseHttpDateIn: past year in this century", 2026, "Saturday, 01-Jan-00 00:00:00 GMT", "2000-1-1-0-0-0")
        , ("parseHttpDateIn: near a century end", 2099, "Friday, 01-Jan-10 00:00:00 GMT", "2010-1-1-0-0-0")
        , ("parseHttpDateIn: four-digit years unaffected", 1980, "Tue, 29 Feb 2000 12:34:56 GMT", "2000-2-29-12-34-56")
        , ("parseHttpDateIn: year out of range uses the fixed window", 123456, "Thursday, 01-Jan-70 00:00:00 GMT", "1970-1-1-0-0-0")
        , ("parseHttpDateIn: negative year uses the fixed window", ~5, "Thursday, 01-Jan-70 00:00:00 GMT", "1970-1-1-0-0-0") ]
      fun d (y, mo, dd, h, mi, s) : M.httpDate =
        { year = y, month = mo, day = dd, hour = h, minute = mi, second = s }
      fun f (name, date, expected) =
        checkString name (expected, getOpt (M.formatHttpDate date, "NONE"))
      val () = List.app f
        [ ("format: epoch", d (1970, 1, 1, 0, 0, 0), "Thu, 01 Jan 1970 00:00:00 GMT")
        , ("format: leap day 2000", d (2000, 2, 29, 12, 34, 56), "Tue, 29 Feb 2000 12:34:56 GMT")
        , ("format: last day of 2026", d (2026, 12, 31, 23, 59, 59), "Thu, 31 Dec 2026 23:59:59 GMT")
        , ("format: year padded to four digits", d (33, 4, 3, 9, 0, 0), "Sun, 03 Apr 0033 09:00:00 GMT")
        , ("format: month 13 refused", d (2000, 13, 1, 0, 0, 0), "NONE")
        , ("format: month 0 refused", d (2000, 0, 1, 0, 0, 0), "NONE")
        , ("format: 31 April refused", d (2000, 4, 31, 0, 0, 0), "NONE")
        , ("format: year 10000 refused", d (10000, 1, 1, 0, 0, 0), "NONE")
        , ("format: negative year refused", d (~1, 1, 1, 0, 0, 0), "NONE")
        , ("format: negative second refused", d (2000, 1, 1, 0, 0, ~1), "NONE") ]
      (* Walk every day of 400 years from a known Thursday. The day names must
         cycle, and every formatted date must parse back to itself. *)
      val names = Vector.fromList ["Thu", "Fri", "Sat", "Sun", "Mon", "Tue", "Wed"]
      val common = Vector.fromList [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
      fun leap y = y mod 4 = 0 andalso (y mod 100 <> 0 orelse y mod 400 = 0)
      fun walk (y, mo, dd, n, bad) =
        if y >= 2370 then (n, bad)
        else
          let
            val date = d (y, mo, dd, n mod 24, n mod 60, (n * 7) mod 60)
            val good =
              case M.formatHttpDate date of
                  NONE => false
                | SOME s => String.substring (s, 0, 3) = Vector.sub (names, n mod 7)
                            andalso M.parseHttpDate s = SOME date
            val len = if mo = 2 andalso leap y then 29 else Vector.sub (common, mo - 1)
            val (y', mo', dd') =
              if dd < len then (y, mo, dd + 1)
              else if mo < 12 then (y, mo + 1, 1)
              else (y + 1, 1, 1)
          in
            walk (y', mo', dd', n + 1, if good then bad else bad + 1)
          end
      val (days, bad) = walk (1970, 1, 1, 0, 0)
      val () = checkInt "400 years of days walked" (146097, days)
      val () = checkInt "day names cycle and dates round-trip on every day" (0, bad)
      val a = d (2026, 12, 31, 10, 0, 0)
      fun cmp (name, x, y, expected) = checkBool name (true, M.compareHttpDate (x, y) = expected)
      val () = List.app cmp
        [ ("compare: equal", a, a, EQUAL)
        , ("compare: second", a, d (2026, 12, 31, 10, 0, 1), LESS)
        , ("compare: minute beats second", d (2026, 12, 31, 10, 1, 0), d (2026, 12, 31, 10, 0, 59), GREATER)
        , ("compare: hour", d (2026, 12, 31, 9, 59, 59), a, LESS)
        , ("compare: day", d (2026, 12, 30, 23, 0, 0), a, LESS)
        , ("compare: month beats day", d (2026, 11, 30, 0, 0, 0), d (2026, 10, 31, 0, 0, 0), GREATER)
        , ("compare: year beats month", d (2027, 1, 1, 0, 0, 0), a, GREATER) ]
      (* hostile input: damage a valid date one byte at a time; nothing may
         raise, and whatever parses must format back to the damaged text *)
      val valid = [ "Tue, 29 Feb 2000 12:34:56 GMT", "Tuesday, 29-Feb-00 12:34:56 GMT"
                  , "Tue Feb 29 12:34:56 2000" ]
      val raised = ref 0
      val wrong = ref 0
      fun damage s =
        let
          val i = rand (String.size s)
          val c = pick "0123456789 ,:-GMTaeu~\000\255"
          val t = case rand 3 of
                      0 => String.substring (s, 0, i) ^ String.str c ^ String.extract (s, i + 1, NONE)
                    | 1 => String.substring (s, 0, i) ^ String.extract (s, i + 1, NONE)
                    | _ => String.substring (s, 0, i) ^ String.str c ^ String.extract (s, i, NONE)
        in
          (case (M.parseHttpDate t, M.parseHttpDateIn 2026 t) of
               (SOME date, _) =>
                 if String.size t = 29
                 then (* IMF: all but the day name must survive a round trip *)
                   (case M.formatHttpDate date of
                        SOME u => if String.extract (u, 3, NONE) = String.extract (t, 3, NONE)
                                  then () else wrong := !wrong + 1
                      | NONE => wrong := !wrong + 1)
                 else ()
             | _ => ())
          handle _ => raised := !raised + 1
        end
      val () = List.app (fn _ => List.app damage valid) (List.tabulate (4000, fn i => i))
      val () = checkInt "12000 damaged dates: nothing raised" (0, !raised)
      val () = checkInt "12000 damaged dates: accepted IMF dates round-trip" (0, !wrong)
      val () = checkBool "a megabyte of junk is refused" (true, M.parseHttpDate (repeat 1000000 "9") = NONE)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun conditionals () =
    let
      val () = section "etag / evalPreconditions / conditional"
      fun digest s = "h" ^ Int.toString (String.size s)
      val page : M.handler = fn _ => Http.text 200 "hello"
      val tagged = M.etag digest page (get "/")
      val () = checkStringList "etag: strong tag from the digest" (["\"h5\""], all tagged "ETag")
      val () = checkString "etag: body untouched" ("hello", body tagged)
      val own : M.handler = fn _ => Http.response 200 (Headers.fromList [("etag", "W/\"mine\"")]) "x"
      val () = checkStringList "etag: an existing tag is kept" (["W/\"mine\""], all (M.etag digest own (get "/")) "ETag")
      val () = checkStringList "etag: not on a 404" ([], all (M.etag digest notFound (get "/")) "ETag")
      val () = checkStringList "etag: not on POST" ([], all (M.etag digest page (mk "POST" "/" [] "")) "ETag")
      val () = checkStringList "etag: not on HEAD" ([], all (M.etag digest page (mk "HEAD" "/" [] "")) "ETag")
      val () = checkStringList "etag: digest with a quote is not used"
        ([], all (M.etag (fn _ => "a\"b") page (get "/")) "ETag")
      val () = checkStringList "etag: digest with a space is not used"
        ([], all (M.etag (fn _ => "a b") page (get "/")) "ETag")
      val () = checkStringList "etag: empty digest gives an empty tag" (["\"\""], all (M.etag (fn _ => "") page (get "/")) "ETag")

      fun show M.Proceed = "proceed"
        | show M.NotModified = "304"
        | show M.PreconditionFailed = "412"
      val lm = "Tue, 29 Feb 2000 12:00:00 GMT"
      val earlier = "Tue, 29 Feb 2000 11:59:59 GMT"
      val later = "Tue, 29 Feb 2000 12:00:01 GMT"
      fun ev (name, method, hs, exists, etag, modified, expected) =
        checkString name
          (expected,
           show (M.evalPreconditions { method = method, headers = Headers.fromList hs }
                   { exists = exists, etag = etag, lastModified = modified }))
      val strong = SOME "\"v1\""
      val weak = SOME "W/\"v1\""
      val () = List.app ev
        [ ("no conditions", "GET", [], true, strong, SOME lm, "proceed")
        , ("If-Match: same strong tag", "PUT", [("If-Match", "\"v1\"")], true, strong, NONE, "proceed")
        , ("If-Match: other tag", "PUT", [("If-Match", "\"v2\"")], true, strong, NONE, "412")
        , ("If-Match: one of a list", "PUT", [("If-Match", "\"v0\", \"v1\" ,\"v2\"")], true, strong, NONE, "proceed")
        , ("If-Match: list over two lines", "PUT", [("If-Match", "\"v0\""), ("If-Match", "\"v1\"")], true, strong, NONE, "proceed")
        , ("If-Match: weak request tag never matches", "PUT", [("If-Match", "W/\"v1\"")], true, strong, NONE, "412")
        , ("If-Match: weak current tag never matches", "PUT", [("If-Match", "\"v1\"")], true, weak, NONE, "412")
        , ("If-Match: star with a resource", "PUT", [("If-Match", "*")], true, NONE, NONE, "proceed")
        , ("If-Match: star without a resource", "PUT", [("If-Match", " * ")], false, NONE, NONE, "412")
        , ("If-Match: tag without a resource", "PUT", [("If-Match", "\"v1\"")], false, strong, NONE, "412")
        , ("If-Match: resource has no tag", "PUT", [("If-Match", "\"v1\"")], true, NONE, NONE, "412")
        , ("If-Match on GET fails with 412", "GET", [("If-Match", "\"v2\"")], true, strong, NONE, "412")
        , ("If-Match: tag compared exactly", "PUT", [("If-Match", "\"V1\"")], true, strong, NONE, "412")
        , ("If-Match wins over If-Unmodified-Since", "PUT", [("If-Match", "\"v1\""), ("If-Unmodified-Since", earlier)], true, strong, SOME lm, "proceed")
        , ("unquoted If-Match fails closed", "PUT", [("If-Match", "v1")], true, strong, NONE, "412")
        , ("empty If-Match fails closed", "PUT", [("If-Match", "")], true, strong, NONE, "412")
        , ("unterminated If-Match fails closed", "DELETE", [("If-Match", "\"v1")], true, strong, NONE, "412")
        , ("malformed If-Match on GET fails too", "GET", [("If-Match", "v1")], true, strong, NONE, "412")
        , ("malformed If-Match: a passing If-Unmodified-Since does not rescue it", "PUT", [("If-Match", "v1"), ("If-Unmodified-Since", later)], true, strong, SOME lm, "412")
        , ("If-None-Match: star given twice fails closed on PUT", "PUT", [("If-None-Match", "*"), ("If-None-Match", "*")], true, strong, NONE, "412")
        , ("If-None-Match: star in a list fails closed on PUT", "PUT", [("If-None-Match", "*, \"zzz\"")], true, strong, NONE, "412")
        , ("If-None-Match: unquoted tag fails closed on PUT", "PUT", [("If-None-Match", "v1")], true, strong, NONE, "412")
        , ("If-None-Match: malformed without a resource proceeds", "PUT", [("If-None-Match", "*, *")], false, NONE, NONE, "proceed")
        , ("malformed If-Match with a failing If-Unmodified-Since", "PUT", [("If-Match", "\"v1"), ("If-Unmodified-Since", earlier)], true, strong, SOME lm, "412")
        , ("If-Unmodified-Since: same instant", "PUT", [("If-Unmodified-Since", lm)], true, NONE, SOME lm, "proceed")
        , ("If-Unmodified-Since: modified later", "PUT", [("If-Unmodified-Since", earlier)], true, NONE, SOME lm, "412")
        , ("If-Unmodified-Since: date after the change", "PUT", [("If-Unmodified-Since", later)], true, NONE, SOME lm, "proceed")
        , ("If-Unmodified-Since: bad date ignored", "PUT", [("If-Unmodified-Since", "yesterday")], true, NONE, SOME lm, "proceed")
        , ("If-Unmodified-Since: no Last-Modified, ignored", "PUT", [("If-Unmodified-Since", earlier)], true, NONE, NONE, "proceed")
        , ("If-Unmodified-Since: RFC 850 form understood", "PUT", [("If-Unmodified-Since", "Tuesday, 29-Feb-00 11:59:59 GMT")], true, NONE, SOME lm, "412")
        , ("If-None-Match: same tag on GET", "GET", [("If-None-Match", "\"v1\"")], true, strong, NONE, "304")
        , ("If-None-Match: same tag on HEAD", "HEAD", [("If-None-Match", "\"v1\"")], true, strong, NONE, "304")
        , ("If-None-Match: same tag on PUT", "PUT", [("If-None-Match", "\"v1\"")], true, strong, NONE, "412")
        , ("If-None-Match: weak comparison, weak request", "GET", [("If-None-Match", "W/\"v1\"")], true, strong, NONE, "304")
        , ("If-None-Match: weak comparison, weak current", "GET", [("If-None-Match", "\"v1\"")], true, weak, NONE, "304")
        , ("If-None-Match: other tag", "GET", [("If-None-Match", "\"v2\"")], true, strong, NONE, "proceed")
        , ("If-None-Match: in a list with empty members", "GET", [("If-None-Match", ", \"a\",, W/\"v1\" ,")], true, strong, NONE, "304")
        , ("If-None-Match: star with a resource", "PUT", [("If-None-Match", "*")], true, NONE, NONE, "412")
        , ("If-None-Match: star without a resource", "PUT", [("If-None-Match", "*")], false, NONE, NONE, "proceed")
        , ("If-None-Match: resource has no tag", "GET", [("If-None-Match", "\"v1\"")], true, NONE, NONE, "proceed")
        , ("If-None-Match wins over If-Modified-Since", "GET", [("If-None-Match", "\"v2\""), ("If-Modified-Since", lm)], true, strong, SOME lm, "proceed")
        , ("malformed If-None-Match still overrides If-Modified-Since", "GET", [("If-None-Match", "\"a\" \"b\""), ("If-Modified-Since", lm)], true, strong, SOME lm, "proceed")
        , ("two tags without a comma are malformed", "GET", [("If-None-Match", "\"v1\" \"v2\"")], true, strong, NONE, "proceed")
        , ("star mixed into a list is malformed", "GET", [("If-None-Match", "*, \"v1\"")], true, strong, NONE, "proceed")
        , ("tag with a space inside is malformed", "GET", [("If-None-Match", "\"v 1\"")], true, SOME "\"v 1\"", NONE, "proceed")
        , ("empty If-None-Match is malformed", "GET", [("If-None-Match", "")], true, strong, NONE, "proceed")
        , ("lower-case weak prefix is malformed", "GET", [("If-None-Match", "w/\"v1\"")], true, strong, NONE, "proceed")
        , ("If-Modified-Since: same instant", "GET", [("If-Modified-Since", lm)], true, NONE, SOME lm, "304")
        , ("If-Modified-Since: modified later", "GET", [("If-Modified-Since", earlier)], true, NONE, SOME lm, "proceed")
        , ("If-Modified-Since: date after the change", "GET", [("If-Modified-Since", later)], true, NONE, SOME lm, "304")
        , ("If-Modified-Since ignored on POST", "POST", [("If-Modified-Since", later)], true, NONE, SOME lm, "proceed")
        , ("If-Modified-Since: bad date ignored", "GET", [("If-Modified-Since", "Tue, 29 Feb 2000 12:00:00")], true, NONE, SOME lm, "proceed")
        , ("If-Modified-Since: repeated field ignored", "GET", [("If-Modified-Since", later), ("If-Modified-Since", later)], true, NONE, SOME lm, "proceed")
        , ("If-Modified-Since: bad Last-Modified ignored", "GET", [("If-Modified-Since", later)], true, NONE, SOME "long ago", "proceed")
        , ("If-Match passes, then If-None-Match decides", "GET", [("If-Match", "\"v1\""), ("If-None-Match", "\"v1\"")], true, strong, NONE, "304")
        , ("If-Match fails before If-None-Match", "GET", [("If-Match", "\"v2\""), ("If-None-Match", "\"v1\"")], true, strong, NONE, "412") ]
      val manyTags = String.concatWith ", " (List.tabulate (100000, fn i => "\"t" ^ Int.toString i ^ "\""))
      val () = ev ("100000 tags, last one matches", "GET", [("If-None-Match", manyTags)], true, SOME "\"t99999\"", NONE, "304")
      val () = ev ("100000 tags, none matches", "GET", [("If-None-Match", manyTags)], true, SOME "\"t100000\"", NONE, "proceed")
      val noRaise = ref 0
      fun junk _ =
        (ignore (M.evalPreconditions
                   { method = "GET"
                   , headers = Headers.fromList [ ("If-None-Match", randString "\"W/*, a\\\t\127" 12)
                                                , ("If-Match", randString "\"W/*, a" 12) ] }
                   { exists = true, etag = SOME (randString "\"W/a" 6), lastModified = NONE }))
        handle _ => noRaise := !noRaise + 1
      val () = List.app junk (List.tabulate (5000, fn i => i))
      val () = checkInt "5000 random tag fields: nothing raised" (0, !noRaise)

      (* the middleware *)
      val calls = ref 0
      val doc : M.handler = fn _ =>
        ( calls := !calls + 1
        ; Http.response 200
            (Headers.fromList [ ("Content-Type", "text/plain"), ("Content-Length", "5")
                              , ("ETag", "\"v1\""), ("Last-Modified", lm)
                              , ("Cache-Control", "max-age=5"), ("Set-Cookie", "a=1") ]) "hello" )
      val cond = M.conditional doc
      val n = cond (getH "/" [("If-None-Match", "\"v1\"")])
      val () = checkInt "conditional: 304 on a matching tag" (304, status n)
      val () = checkString "conditional: 304 reason" ("Not Modified", #reason n)
      val () = checkString "conditional: 304 has no body" ("", body n)
      val () = checkStringList "conditional: 304 keeps the ETag" (["\"v1\""], all n "ETag")
      val () = checkStringList "conditional: 304 keeps Cache-Control" (["max-age=5"], all n "Cache-Control")
      val () = checkStringList "conditional: 304 keeps Set-Cookie" (["a=1"], all n "Set-Cookie")
      val () = checkStringList "conditional: 304 drops Content-Length" ([], all n "Content-Length")
      val () = checkStringList "conditional: 304 drops Content-Type" ([], all n "Content-Type")
      val () = checkInt "conditional: other tag gives the response" (200, status (cond (getH "/" [("If-None-Match", "\"v2\"")])))
      val () = checkInt "conditional: If-Modified-Since" (304, status (cond (getH "/" [("If-Modified-Since", lm)])))
      val () = checkInt "conditional: HEAD" (304, status (cond (mk "HEAD" "/" [("If-None-Match", "*")] "")))
      val f = cond (getH "/" [("If-Match", "\"v2\"")])
      val () = checkInt "conditional: failed If-Match gives 412" (412, status f)
      val () = checkStringList "conditional: 412 does not carry the handler's fields" ([], all f "Set-Cookie")
      val () = checkInt "conditional: no conditions" (200, status (cond (get "/")))
      val earlier' = !calls
      val post = cond (mk "POST" "/" [("If-Match", "\"v2\"")] "")
      val () = checkInt "conditional: POST is passed through" (200, status post)
      val () = checkInt "conditional: POST handler ran once" (earlier' + 1, !calls)
      val () = checkInt "conditional: a 404 is left alone"
        (404, status (M.conditional notFound (getH "/" [("If-None-Match", "*")])))
      val stack = M.compose [M.conditional, M.etag digest] page
      val () = checkInt "conditional outside etag sees the computed tag"
        (304, status (stack (getH "/" [("If-None-Match", "\"h5\"")])))
      val headStack = M.compose [M.autoHead, M.conditional, M.etag digest] page
      val viaHead = headStack (mk "HEAD" "/" [] "")
      val () = checkStringList "autoHead outside etag: HEAD gets the tag of GET" (["\"h5\""], all viaHead "ETag")
      val () = checkString "autoHead outside etag: HEAD has no body" ("", body viaHead)
      val () = checkInt "autoHead outside conditional: HEAD revalidates"
        (304, status (headStack (mk "HEAD" "/" [("If-None-Match", "\"h5\"")] "")))
      val wrongOrder = M.compose [M.etag digest, M.conditional] page
      val () = checkInt "conditional inside etag does not"
        (200, status (wrongOrder (getH "/" [("If-None-Match", "\"h5\"")])))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun auth () =
    let
      val () = section "basicAuth / bearerAuth"
      fun showB NONE = "NONE"
        | showB (SOME { user, password }) = "[" ^ user ^ "][" ^ password ^ "]"
      fun pb (name, value, expected) = checkString name (expected, showB (M.parseBasic value))
      val () = List.app pb
        [ ("parseBasic: user and password", "Basic " ^ b64 "ann:s3cret", "[ann][s3cret]")
        , ("parseBasic: scheme in any case", "bAsIc " ^ b64 "ann:s3cret", "[ann][s3cret]")
        , ("parseBasic: several spaces", "Basic    " ^ b64 "ann:s3cret", "[ann][s3cret]")
        , ("parseBasic: split at the first colon", "Basic " ^ b64 "ann:a:b:c", "[ann][a:b:c]")
        , ("parseBasic: empty password", "Basic " ^ b64 "ann:", "[ann][]")
        , ("parseBasic: empty user", "Basic " ^ b64 ":pw", "[][pw]")
        , ("parseBasic: only a colon", "Basic " ^ b64 ":", "[][]")
        , ("parseBasic: high bytes kept", "Basic " ^ b64 "\195\169:\255", "[\195\169][\255]")
        , ("parseBasic: known encoding, one pad", "Basic YTpiYw==", "[a][bc]")
        , ("parseBasic: known encoding, no pad", "Basic YWI6Y2Q6", "[ab][cd:]")
        , ("parseBasic: no colon", "Basic " ^ b64 "annsecret", "NONE")
        , ("parseBasic: other scheme", "Bearer " ^ b64 "ann:s3cret", "NONE")
        , ("parseBasic: scheme glued to the token", "Basic" ^ b64 "ann:s3cret", "NONE")
        , ("parseBasic: scheme alone", "Basic", "NONE")
        , ("parseBasic: scheme and spaces", "Basic   ", "NONE")
        , ("parseBasic: empty value", "", "NONE")
        , ("parseBasic: tab as separator", "Basic\t" ^ b64 "a:b", "NONE")
        , ("parseBasic: missing padding", "Basic YTpiYw", "NONE")
        , ("parseBasic: too much padding", "Basic YTpi====", "NONE")
        , ("parseBasic: padding in the middle", "Basic YT==YTpi", "NONE")
        , ("parseBasic: known encoding, five bytes", "Basic YTpiY2Q=", "[a][bcd]")
        , ("parseBasic: stray bits before one pad", "Basic YTpiY2R=", "NONE")
        , ("parseBasic: stray bits before two pads", "Basic YTpiYx==", "NONE")
        , ("parseBasic: URL-safe alphabet refused", "Basic YTo-_w==", "NONE")
        , ("parseBasic: space inside the token", "Basic YTpi Yw==", "NONE")
        , ("parseBasic: trailing text", "Basic YTpiYw== x", "NONE")
        , ("parseBasic: control character in the user", "Basic " ^ b64 "a\nb:c", "NONE")
        , ("parseBasic: DEL in the password", "Basic " ^ b64 "a:b\127", "NONE")
        , ("parseBasic: NUL in the password", "Basic " ^ b64 "a:\000", "NONE") ]
      val bad = ref 0
      fun roundTrip _ =
        let
          val user = randString "abcXYZ019 !~\200\255" 9
          val password = randString "abc:XYZ019 !~\200\255" 14
        in
          if M.parseBasic ("Basic " ^ b64 (user ^ ":" ^ password))
             = SOME { user = user, password = password }
          then () else bad := !bad + 1
        end
      val () = List.app roundTrip (List.tabulate (5000, fn i => i))
      val () = checkInt "parseBasic: 5000 random credentials round-trip" (0, !bad)
      val raised = ref 0
      fun junk _ =
        (ignore (M.parseBasic ("Basic " ^ randString "YTpi=+/ \000\255-" 13));
         ignore (M.parseBearer ("Bearer " ^ randString "ab=+/ .\000\255" 9)))
        handle _ => raised := !raised + 1
      val () = List.app junk (List.tabulate (5000, fn i => i))
      val () = checkInt "5000 random Authorization values: nothing raised" (0, !raised)
      val long = repeat 100000 "p"
      val () = checkBool "parseBasic: 100000-byte password"
        (true, M.parseBasic ("Basic " ^ b64 ("u:" ^ long)) = SOME { user = "u", password = long })
      fun pt (name, value, expected) = checkString name (expected, getOpt (M.parseBearer value, "NONE"))
      val () = List.app pt
        [ ("parseBearer: token", "Bearer abc.DEF-123_~+/", "abc.DEF-123_~+/")
        , ("parseBearer: trailing pads", "Bearer abc==", "abc==")
        , ("parseBearer: scheme in any case", "BEARER t", "t")
        , ("parseBearer: several spaces", "Bearer   t", "t")
        , ("parseBearer: only pads", "Bearer ==", "NONE")
        , ("parseBearer: pad in the middle", "Bearer a=b", "NONE")
        , ("parseBearer: empty token", "Bearer ", "NONE")
        , ("parseBearer: scheme alone", "Bearer", "NONE")
        , ("parseBearer: space in the token", "Bearer a b", "NONE")
        , ("parseBearer: comma in the token", "Bearer a,b", "NONE")
        , ("parseBearer: other scheme", "Basic abc", "NONE") ]

      val called = ref 0
      val secret : M.handler = fn _ => (called := !called + 1; Http.text 200 "secret")
      val basic = M.basicAuth { realm = "ops \"east\"\r\n", check = fn { user, password } => user = "ann" andalso password = "pw" } secret
      fun withAuth v = getH "/" [("Authorization", v)]
      val okRes = basic (withAuth ("Basic " ^ b64 "ann:pw"))
      val () = checkString "basicAuth: right credentials reach the handler" ("secret", body okRes)
      val denied = basic (withAuth ("Basic " ^ b64 "ann:no"))
      val () = checkInt "basicAuth: wrong password gives 401" (401, status denied)
      val () = checkStringList "basicAuth: challenge with the realm quoted and cleaned"
        (["Basic realm=\"ops \\\"east\\\"\", charset=\"UTF-8\""], all denied "WWW-Authenticate")
      val () = checkString "basicAuth: 401 body" ("Unauthorized", body denied)
      val () = checkStringList "basicAuth: 401 has a Content-Length" (["12"], all denied "Content-Length")
      val () = checkInt "basicAuth: no field gives 401" (401, status (basic (get "/")))
      val () = checkInt "basicAuth: malformed field gives 401" (401, status (basic (withAuth "Basic !!!")))
      val () = checkInt "basicAuth: Bearer field gives 401" (401, status (basic (withAuth "Bearer abc")))
      val () = checkInt "basicAuth: two fields give 401"
        (401, status (basic (getH "/" [("Authorization", "Basic " ^ b64 "ann:pw"), ("Authorization", "Basic " ^ b64 "ann:pw")])))
      val () = checkInt "basicAuth: handler ran only for the right credentials" (1, !called)
      val () = checkBool "basicAuth: an exception from check is not caught"
        (true, (ignore (M.basicAuth { realm = "r", check = fn _ => raise Other } secret (withAuth ("Basic " ^ b64 "a:b"))); false)
               handle Other => true)

      val () = called := 0
      val bearer = M.bearerAuth { realm = "api", check = fn t => t = "tok123" } secret
      val () = checkString "bearerAuth: right token reaches the handler" ("secret", body (bearer (withAuth "Bearer tok123")))
      val none = bearer (get "/")
      val () = checkInt "bearerAuth: no field gives 401" (401, status none)
      val () = checkStringList "bearerAuth: bare challenge" (["Bearer realm=\"api\""], all none "WWW-Authenticate")
      val other = bearer (withAuth ("Basic " ^ b64 "a:b"))
      val () = checkStringList "bearerAuth: another scheme gets the bare challenge" (["Bearer realm=\"api\""], all other "WWW-Authenticate")
      val wrong = bearer (withAuth "Bearer nope")
      val () = checkInt "bearerAuth: refused token gives 401" (401, status wrong)
      val () = checkStringList "bearerAuth: refused token names the error"
        (["Bearer realm=\"api\", error=\"invalid_token\""], all wrong "WWW-Authenticate")
      val () = checkStringList "bearerAuth: malformed token names the error"
        (["Bearer realm=\"api\", error=\"invalid_token\""], all (bearer (withAuth "Bearer a b")) "WWW-Authenticate")
      val () = checkInt "bearerAuth: two fields give 401"
        (401, status (bearer (getH "/" [("Authorization", "Bearer tok123"), ("Authorization", "Bearer tok123")])))
      val () = checkStringList "bearerAuth: two fields name the error"
        (["Bearer realm=\"api\", error=\"invalid_token\""],
         all (bearer (getH "/" [("Authorization", "Bearer tok123"), ("Authorization", "Bearer tok123")])) "WWW-Authenticate")
      val () = checkInt "bearerAuth: handler ran only for the right token" (1, !called)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun shaping () =
    let
      val () = section "mount / autoHead / methodOverride / trailingSlash / httpsRedirect"
      val outer : M.handler = fn r => Http.text 200 ("outer " ^ #target r)
      val sub : M.handler = fn r => Http.text 200 ("sub " ^ #target r)
      val app = M.mount "/api" sub outer
      fun m (name, target, expected) = checkString name (expected, body (app (get target)))
      val () = List.app m
        [ ("mount: below the prefix", "/api/users", "sub /users")
        , ("mount: the prefix itself becomes the root", "/api", "sub /")
        , ("mount: the prefix with a slash", "/api/", "sub /")
        , ("mount: query kept", "/api/users?id=7&x=%2F", "sub /users?id=7&x=%2F")
        , ("mount: query on the prefix itself", "/api?x=1", "sub /?x=1")
        , ("mount: longer name is not under the prefix", "/apix", "outer /apix")
        , ("mount: other path untouched", "/other/api", "outer /other/api")
        , ("mount: dot segments cannot leave the mount", "/api/../admin", "outer /api/../admin")
        , ("mount: encoded dot segments cannot either", "/api/%2e%2E/admin", "outer /api/%2e%2E/admin")
        , ("mount: dot segments can enter it", "/x/../api/y", "sub /y")
        , ("mount: dot segments inside are removed", "/api/a/./b/../c", "sub /a/c")
        , ("mount: escapes of unreserved characters decoded", "/%61pi/%7Euser", "sub /~user")
        , ("mount: other escapes stay, upper-cased", "/api/a%2fb%20c", "sub /a%2Fb%20c")
        , ("mount: an encoded slash is not a separator", "/api%2Fusers", "outer /api%2Fusers")
        , ("mount: double slash cannot become a host", "/api//evil.test/x", "sub /.//evil.test/x")
        , ("mount: a leading double slash is a path, not a host", "//admin/api/users", "outer //admin/api/users")
        , ("mount: and is not under the prefix", "//api/users", "outer //api/users")
        , ("mount: absolute-form target", "http://h.test/api/v?q=1", "sub http://h.test/v?q=1") ]
      val () = checkString "mount: trailing slash on the prefix ignored"
        ("sub /u", body (M.mount "/api/" sub outer (get "/api/u")))
      val () = checkString "mount: empty prefix takes every path"
        ("sub /a/b", body (M.mount "" sub outer (get "/a/b")))
      val () = checkString "mount: asterisk target is not mounted"
        ("outer *", body (M.mount "" sub outer (mk "OPTIONS" "*" [] "")))
      val () = checkString "mount: method and body reach the mounted handler"
        ("POST /p body", body (M.mount "/api" (fn r => Http.text 200 (#method r ^ " " ^ #target r ^ " " ^ #body r)) outer (mk "POST" "/api/p" [] "body")))
      val deep = "/api" ^ repeat 50000 "/a/../b%41"
      val deepRes = body (app (get deep))
      val () = checkInt "mount: 500000-byte target" (4 + 50000 * 3, String.size deepRes)

      val page : M.handler = fn r => Http.response 200 (Headers.fromList [("X-Method", #method r)]) "12345"
      val h = M.autoHead page (mk "HEAD" "/" [] "")
      val () = checkString "autoHead: empty body" ("", body h)
      val () = checkStringList "autoHead: handler saw GET" (["GET"], all h "X-Method")
      val () = checkStringList "autoHead: length of the dropped body" (["5"], all h "Content-Length")
      val () = checkString "autoHead: GET untouched" ("12345", body (M.autoHead page (get "/")))
      val () = checkStringList "autoHead: GET gets no Content-Length added" ([], all (M.autoHead page (get "/")) "Content-Length")
      val withLen = M.autoHead ok (mk "HEAD" "/" [] "")
      val () = checkStringList "autoHead: an existing Content-Length is kept once" (["2"], all withLen "Content-Length")
      val chunked : M.handler = fn _ => Http.response 200 (Headers.fromList [("Transfer-Encoding", "chunked")]) "2\r\nhi\r\n0\r\n\r\n"
      val () = checkStringList "autoHead: no Content-Length beside Transfer-Encoding" ([], all (M.autoHead chunked (mk "HEAD" "/" [] "")) "Content-Length")
      val empty204 : M.handler = fn _ => Http.response 204 Headers.empty ""
      val () = checkStringList "autoHead: no Content-Length on a 204" ([], all (M.autoHead empty204 (mk "HEAD" "/" [] "")) "Content-Length")
      val () = checkString "autoHead: POST untouched" ("12345", body (M.autoHead page (mk "POST" "/" [] "")))

      val seen : M.handler = fn r =>
        Http.text 200 (#method r ^ " " ^ Int.toString (List.length (Headers.getAll (#headers r) "x-http-method-override")))
      fun ov method hs = body (M.methodOverride seen (mk method "/" hs ""))
      val () = checkString "methodOverride: POST to DELETE, field removed" ("DELETE 0", ov "POST" [("X-HTTP-Method-Override", "DELETE")])
      val () = checkString "methodOverride: any case" ("PATCH 0", ov "POST" [("x-http-method-override", "patch")])
      val () = checkString "methodOverride: PUT" ("PUT 0", ov "POST" [("X-HTTP-Method-Override", "PUT")])
      val () = checkString "methodOverride: GET is not a target" ("POST 1", ov "POST" [("X-HTTP-Method-Override", "GET")])
      val () = checkString "methodOverride: CONNECT is not a target" ("POST 1", ov "POST" [("X-HTTP-Method-Override", "CONNECT")])
      val () = checkString "methodOverride: only POST is rewritten" ("GET 1", ov "GET" [("X-HTTP-Method-Override", "DELETE")])
      val () = checkString "methodOverride: repeated field ignored"
        ("POST 2", ov "POST" [("X-HTTP-Method-Override", "DELETE"), ("X-HTTP-Method-Override", "DELETE")])
      val () = checkString "methodOverride: no field" ("POST 0", ov "POST" [])

      fun ts add method target =
        let val r = M.trailingSlash { add = add } echo (mk method target [] "")
        in if status r = 308 then "308 " ^ getOpt (one r "Location", "?") else Int.toString (status r) ^ " " ^ body r end
      fun t (name, add, target, expected) = checkString name (expected, ts add "GET" target)
      val () = List.app t
        [ ("trailingSlash add: redirect", true, "/docs", "308 /docs/")
        , ("trailingSlash add: query kept", true, "/docs?a=1&b=2", "308 /docs/?a=1&b=2")
        , ("trailingSlash add: already there", true, "/docs/", "200 GET /docs/")
        , ("trailingSlash add: root", true, "/", "200 GET /")
        , ("trailingSlash add: a target that names a host is passed through", true, "//evil.test", "200 GET //evil.test")
        , ("trailingSlash add: so is one with three slashes", true, "///evil.test/x", "200 GET ///evil.test/x")
        , ("trailingSlash add: backslash passed through", true, "/\\evil.test", "200 GET /\\evil.test")
        , ("trailingSlash add: space passed through", true, "/a b", "200 GET /a b")
        , ("trailingSlash add: line break passed through", true, "/a\r\nX: y", "200 GET /a\r\nX: y")
        , ("trailingSlash add: high byte passed through", true, "/caf\233", "200 GET /caf\233")
        , ("trailingSlash add: absolute-form passed through", true, "http://h.test/docs", "200 GET http://h.test/docs")
        , ("trailingSlash add: asterisk passed through", true, "*", "200 GET *")
        , ("trailingSlash add: empty query kept", true, "/docs?", "308 /docs/?")
        , ("trailingSlash remove: redirect", false, "/docs/", "308 /docs")
        , ("trailingSlash remove: several slashes", false, "/docs///", "308 /docs")
        , ("trailingSlash remove: query kept", false, "/docs/?a=1", "308 /docs?a=1")
        , ("trailingSlash remove: nothing to do", false, "/docs", "200 GET /docs")
        , ("trailingSlash remove: root stays", false, "/", "200 GET /")
        , ("trailingSlash remove: only slashes are passed through", false, "///", "200 GET ///")
        , ("trailingSlash remove: a target that names a host is passed through", false, "//evil.test/", "200 GET //evil.test/")
        , ("trailingSlash remove: inner double slash kept", false, "/a//b/", "308 /a//b")
        , ("trailingSlash remove: backslash in the query passed through", false, "/a/?x=\\", "200 GET /a/?x=\\") ]
      val () = checkString "trailingSlash: POST is redirected with 308 too" ("308 /f/", ts true "POST" "/f")
      val rr = M.trailingSlash { add = true } echo (get "/docs")
      val () = checkString "trailingSlash: redirect has no body" ("", body rr)

      fun hr hs target =
        let val r = M.httpsRedirect echo (getH target hs)
        in if status r = 308 then "308 " ^ getOpt (one r "Location", "?") else Int.toString (status r) ^ " " ^ body r end
      fun x (name, hs, target, expected) = checkString name (expected, hr hs target)
      val () = List.app x
        [ ("httpsRedirect: http is redirected", [("Host", "site.test"), ("X-Forwarded-Proto", "http")], "/a?b=1", "308 https://site.test/a?b=1")
        , ("httpsRedirect: any case", [("Host", "site.test"), ("X-Forwarded-Proto", "HTTP")], "/", "308 https://site.test/")
        , ("httpsRedirect: first list member decides", [("Host", "site.test"), ("X-Forwarded-Proto", "http, https")], "/", "308 https://site.test/")
        , ("httpsRedirect: https passes", [("Host", "site.test"), ("X-Forwarded-Proto", "https")], "/a", "200 GET /a")
        , ("httpsRedirect: https first passes", [("Host", "site.test"), ("X-Forwarded-Proto", "https, http")], "/a", "200 GET /a")
        , ("httpsRedirect: no field passes", [("Host", "site.test")], "/a", "200 GET /a")
        , ("httpsRedirect: port 80 dropped", [("Host", "site.test:80"), ("X-Forwarded-Proto", "http")], "/", "308 https://site.test/")
        , ("httpsRedirect: other port kept", [("Host", "site.test:8080"), ("X-Forwarded-Proto", "http")], "/", "308 https://site.test:8080/")
        , ("httpsRedirect: no Host", [("X-Forwarded-Proto", "http")], "/", "400 Bad Request")
        , ("httpsRedirect: two Hosts", [("Host", "a.test"), ("Host", "a.test"), ("X-Forwarded-Proto", "http")], "/", "400 Bad Request")
        , ("httpsRedirect: Host with a path", [("Host", "a.test/x"), ("X-Forwarded-Proto", "http")], "/", "400 Bad Request")
        , ("httpsRedirect: Host with userinfo", [("Host", "a@b.test"), ("X-Forwarded-Proto", "http")], "/", "400 Bad Request")
        , ("httpsRedirect: Host with a comma", [("Host", "a,b.test"), ("X-Forwarded-Proto", "http")], "/", "400 Bad Request")
        , ("httpsRedirect: Host that is only a port", [("Host", ":80"), ("X-Forwarded-Proto", "http")], "/", "400 Bad Request")
        , ("httpsRedirect: absolute-form target", [("Host", "a.test"), ("X-Forwarded-Proto", "http")], "http://a.test/", "400 Bad Request")
        , ("httpsRedirect: target with a line break", [("Host", "a.test"), ("X-Forwarded-Proto", "http")], "/a\r\nX: y", "400 Bad Request")
        , ("httpsRedirect: target with a backslash", [("Host", "a.test"), ("X-Forwarded-Proto", "http")], "/\\b", "400 Bad Request") ]
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun accessLogs () =
    let
      val () = section "accessLog / requestId"
      val lines = ref ([] : string list)
      fun sink s = lines := s :: !lines
      fun logger format =
        M.accessLog { sink = sink, format = format, time = fn _ => "31/Dec/2026:10:00:00 +0000"
                    , remote = fn r => getOpt (Headers.get (#headers r) "X-Peer", "-") }
      fun line format (h : M.handler) rq =
        (lines := []; ignore (logger format h rq); String.concatWith "\n" (List.rev (!lines)))
      val rq = getH "/a?b=1" [("X-Peer", "203.0.113.9"), ("Referer", "https://ref.test/"), ("User-Agent", "probe/1.0")]
      val () = checkString "Common line"
        ("203.0.113.9 - - [31/Dec/2026:10:00:00 +0000] \"GET /a?b=1 HTTP/1.1\" 200 2", line M.Common ok rq)
      val () = checkString "Combined line"
        ("203.0.113.9 - - [31/Dec/2026:10:00:00 +0000] \"GET /a?b=1 HTTP/1.1\" 200 2 \"https://ref.test/\" \"probe/1.0\"",
         line M.Combined ok rq)
      val () = checkString "JsonLine line"
        ("{\"time\":\"31/Dec/2026:10:00:00 +0000\",\"remote\":\"203.0.113.9\",\"method\":\"GET\",\"target\":\"/a?b=1\",\"version\":\"HTTP/1.1\",\"status\":200,\"bytes\":2,\"referer\":\"https://ref.test/\",\"userAgent\":\"probe/1.0\"}",
         line M.JsonLine ok rq)
      val bare = get "/"
      val emptyBody : M.handler = fn _ => Http.response 204 Headers.empty ""
      val () = checkString "Common: empty body is a dash"
        ("- - - [31/Dec/2026:10:00:00 +0000] \"GET / HTTP/1.1\" 204 -", line M.Common emptyBody bare)
      val () = checkString "Combined: missing fields are dashes"
        ("- - - [31/Dec/2026:10:00:00 +0000] \"GET / HTTP/1.1\" 204 - \"-\" \"-\"", line M.Combined emptyBody bare)
      val () = checkString "JsonLine: missing fields are null, bytes 0"
        ("{\"time\":\"31/Dec/2026:10:00:00 +0000\",\"remote\":\"-\",\"method\":\"GET\",\"target\":\"/\",\"version\":\"HTTP/1.1\",\"status\":204,\"bytes\":0,\"referer\":null,\"userAgent\":null}",
         line M.JsonLine emptyBody bare)
      val nasty = mk "GET" "/x\"y\\z\r\n\233" [("User-Agent", "a\"b\n\127"), ("X-Peer", "1.2.3.4 \"x\"\n")] ""
      val () = checkString "Combined: quotes, backslashes and other bytes escaped"
        ("1.2.3.4\\x20\\\"x\\\"\\x0a - - [31/Dec/2026:10:00:00 +0000] \"GET /x\\\"y\\\\z\\x0d\\x0a\\xe9 HTTP/1.1\" 200 2 \"-\" \"a\\\"b\\x0a\\x7f\"",
         line M.Combined ok nasty)
      val () = checkString "JsonLine: escaped as JSON, invalid UTF-8 byte by byte"
        ("{\"time\":\"31/Dec/2026:10:00:00 +0000\",\"remote\":\"1.2.3.4 \\\"x\\\"\\u000a\",\"method\":\"GET\",\"target\":\"/x\\\"y\\\\z\\u000d\\u000a\\u00e9\",\"version\":\"HTTP/1.1\",\"status\":200,\"bytes\":2,\"referer\":null,\"userAgent\":\"a\\\"b\\u000a\\u007f\"}",
         line M.JsonLine ok nasty)
      (* the two fields outside quotes *)
      fun bareFields (remote, time) =
        ( lines := []
        ; ignore (M.accessLog { sink = sink, format = M.Common, time = fn _ => time, remote = fn _ => remote } ok bare)
        ; String.concatWith "\n" (!lines) )
      fun b (name, fields, expected) = checkString name (expected ^ " \"GET / HTTP/1.1\" 200 2", bareFields fields)
      val () = List.app b
        [ ("accessLog: a space in remote adds no field", ("6.6.6.6 - admin", "t"), "6.6.6.6\\x20-\\x20admin - - [t]")
        , ("accessLog: an empty remote is a dash", ("", "t"), "- - - [t]")
        , ("accessLog: brackets in time cannot close the field", ("r", "t] \"GET /fake HTTP/1.1\" 200 1 ["),
           "r - - [t\\x5d \\\"GET /fake HTTP/1.1\\\" 200 1 \\x5b]")
        , ("accessLog: an empty time is a dash", ("r", ""), "r - - [-]") ]
      val shape = ref 0
      fun fuzzLine _ =
        let
          val l = bareFields (randString "a. -[]\"\\\t\n\233" 10, randString "t: []\"\\\r\200" 10)
          (* remote has no space, so the first " - - [" is the line's own *)
          val (left, rest) = Substring.position " - - [" (Substring.full l)
          val l' = Substring.string left
          val rest = Substring.triml 6 rest
          val (inside, right) = Substring.splitl (fn c => c <> #"]") rest
        in
          if not (Substring.isEmpty left)
             andalso CharVector.all (fn c => Char.ord c > 32 andalso Char.ord c < 127) l'
             andalso not (Char.contains (Substring.string inside) #"[")
             andalso Substring.string right = "] \"GET / HTTP/1.1\" 200 2"
          then () else shape := !shape + 1
        end
      val () = List.app fuzzLine (List.tabulate (5000, fn i => i))
      val () = checkInt "accessLog: 5000 hostile remote and time values keep the line's shape" (0, !shape)
      fun targetField t =
        let
          val l = line M.JsonLine ok (get t)
          val key = "\"target\":"
          val (_, rest) = Substring.position key (Substring.full l)
          val (v, _) = Substring.position ",\"version\"" rest
        in
          Substring.string (Substring.triml (String.size key) v)
        end
      fun j (name, t, expected) = checkString name (expected, targetField t)
      val () = List.app j
        [ ("JsonLine: valid two-byte UTF-8 kept", "/\195\169", "\"/\195\169\"")
        , ("JsonLine: valid three-byte UTF-8 kept", "/\226\130\172", "\"/\226\130\172\"")
        , ("JsonLine: valid four-byte UTF-8 kept", "/\240\159\152\128", "\"/\240\159\152\128\"")
        , ("JsonLine: overlong form escaped", "/\192\175", "\"/\\u00c0\\u00af\"")
        , ("JsonLine: surrogate escaped", "/\237\160\128", "\"/\\u00ed\\u00a0\\u0080\"")
        , ("JsonLine: above U+10FFFF escaped", "/\244\144\128\128", "\"/\\u00f4\\u0090\\u0080\\u0080\"")
        , ("JsonLine: truncated sequence escaped", "/\226\130", "\"/\\u00e2\\u0082\"")
        , ("JsonLine: lone continuation byte escaped", "/\128", "\"/\\u0080\"")
        , ("JsonLine: tab escaped", "/\t", "\"/\\u0009\"") ]
      val () = checkBool "accessLog: a raising handler is re-raised"
        (true, (lines := []; ignore (logger M.Common boom rq); false) handle Boom => true)
      val () = checkStringList "accessLog: and logged as a 500 without bytes"
        (["203.0.113.9 - - [31/Dec/2026:10:00:00 +0000] \"GET /a?b=1 HTTP/1.1\" 500 -"], !lines)
      val times = ref 0
      val once = M.accessLog { sink = sink, format = M.Common, time = fn _ => (times := !times + 1; "t"), remote = fn _ => "r" } ok
      val _ = once bare
      val () = checkInt "accessLog: time is asked once per request" (1, !times)
      val hugeTarget = "/" ^ repeat 100000 "\"\233"
      val () = lines := []
      val _ = logger M.JsonLine ok (get hugeTarget)
      val () = checkInt "JsonLine: 200000-byte hostile target" (800154, String.size (hd (!lines)))
      val () = lines := []
      val _ = logger M.Common ok (get hugeTarget)
      val () = checkInt "Common: 200000-byte hostile target" (600057, String.size (hd (!lines)))

      val counter = ref 0
      fun next () = (counter := !counter + 1; "gen-" ^ Int.toString (!counter))
      val showId : M.handler = fn r =>
        Http.response 200 (Headers.fromList [("X-Request-Id", "from-handler")])
          (String.concatWith "," (Headers.getAll (#headers r) "X-Request-Id"))
      val rid = M.requestId { header = "X-Request-Id", next = next } showId
      val r1 = rid (get "/")
      val () = checkString "requestId: generated id reaches the handler" ("gen-1", body r1)
      val () = checkStringList "requestId: and the response, replacing the handler's" (["gen-1"], all r1 "X-Request-Id")
      val r2 = rid (getH "/" [("x-request-id", "abc-123.DEF:4+5/6=")])
      val () = checkString "requestId: an incoming id is kept" ("abc-123.DEF:4+5/6=", body r2)
      val () = checkStringList "requestId: and echoed" (["abc-123.DEF:4+5/6="], all r2 "X-Request-Id")
      val () = checkInt "requestId: next not called for a kept id" (1, !counter)
      val () = checkString "requestId: an id with a space is replaced" ("gen-2", body (rid (getH "/" [("X-Request-Id", "a b")])))
      val () = checkString "requestId: an id with a line break is replaced" ("gen-3", body (rid (getH "/" [("X-Request-Id", "a\r\nb")])))
      val () = checkString "requestId: an empty id is replaced" ("gen-4", body (rid (getH "/" [("X-Request-Id", "")])))
      val () = checkString "requestId: 128 characters kept" (repeat 128 "a", body (rid (getH "/" [("X-Request-Id", repeat 128 "a")])))
      val () = checkString "requestId: 129 characters replaced" ("gen-5", body (rid (getH "/" [("X-Request-Id", repeat 129 "a")])))
      val () = checkString "requestId: a repeated field is replaced by one id"
        ("gen-6", body (rid (getH "/" [("X-Request-Id", "a"), ("X-Request-Id", "b")])))
      val () = checkBool "requestId: a handler's exception passes"
        (true, (ignore (M.requestId { header = "X-Request-Id", next = next } boom (get "/")); false) handle Boom => true)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun stack () =
    let
      val () = section "a whole stack"
      val lines = ref ([] : string list)
      val app =
        M.compose
          [ M.accessLog { sink = fn s => lines := s :: !lines, format = M.Common
                        , time = fn _ => "t", remote = fn _ => "peer" }
          , M.catchErrorsWith (fn (_, e) => Http.text 500 (exnName e))
          , M.limitTarget 64
          , M.allowHosts ["site.test"]
          , M.secureHeaders M.defaultSecure
          , M.cors { allowOrigin = M.originIn ["https://app.test"], allowMethods = ["GET"]
                   , allowHeaders = [], exposeHeaders = [], allowCredentials = false, maxAge = NONE }
          , M.conditional
          , M.etag (fn s => Int.toString (String.size s))
          , M.mount "/fail" boom
          , M.when (M.pathPrefix "/admin")
              (M.bearerAuth { realm = "admin", check = fn t => t = "k" })
          , M.staticWith { files = [(M.Exact "/index.html", "<p>hi</p>")]
                         , typeOf = fn _ => "text/html", index = SOME "index.html" } ]
          (fn r => Http.text 200 ("app " ^ #target r))
      fun go target hs = app (getH target (("Host", "site.test") :: hs))
      val home = go "/" [("Origin", "https://app.test")]
      val () = checkInt "stack: index page" (200, status home)
      val () = checkStringList "stack: tag from the body" (["\"9\""], all home "ETag")
      val () = checkStringList "stack: CORS" (["https://app.test"], all home "Access-Control-Allow-Origin")
      val () = checkStringList "stack: security header" (["nosniff"], all home "X-Content-Type-Options")
      val () = checkInt "stack: revalidation" (304, status (go "/" [("If-None-Match", "\"9\"")]))
      val () = checkInt "stack: admin without a token" (401, status (go "/admin/x" []))
      val () = checkString "stack: admin with the token" ("app /admin/x", body (go "/admin/x" [("Authorization", "Bearer k")]))
      val () = checkInt "stack: admin reached through dot segments is still guarded" (401, status (go "/a/../admin" []))
      val () = checkString "stack: mounted handler's exception becomes a 500" ("Boom", body (go "/fail/now" []))
      val () = checkInt "stack: long target" (414, status (go ("/" ^ repeat 64 "a") []))
      val () = checkInt "stack: wrong host" (400, status (app (getH "/" [("Host", "evil.test")])))
      val () = checkInt "stack: one log line per request" (8, List.length (!lines))
      val () = checkString "stack: last log line" ("peer - - [t] \"GET / HTTP/1.1\" 400 11", hd (!lines))
    in
      ()
    end

  fun run () =
    ( existingSix (); headers (); combinators (); paths (); guards (); limits (); logging ()
    ; staticFiles (); corsTests (); security (); dates (); conditionals ()
    ; auth (); shaping (); accessLogs (); stack () )
end
