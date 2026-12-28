import Krisis

/-!
# Tests

The transition table, validation, and the store against a fresh database: what keeps the list
true. `lake test` runs them.
-/

open Lean Krisis

structure Suite where
  failures : IO.Ref (Array String)

def Suite.check (s : Suite) (name : String) (cond : Bool) (detail : String := "") : IO Unit := do
  if cond then IO.println s!"  ok  {name}"
  else
    IO.println s!"  FAIL {name} {detail}"
    s.failures.modify (·.push name)

def Suite.eq [BEq α] [Repr α] (s : Suite) (name : String) (actual expected : α) : IO Unit :=
  s.check name (actual == expected) s!"\n    expected {repr expected}\n    actual   {repr actual}"

def question : Asked :=
  { kind := .question, title := "Restart the backup job?", options := #["yes", "no"] }

def approval : Asked :=
  { kind := .approval, title := "Merge #42"
    link := some "https://approvals.example.org/approve/00ff" }

def transitions (s : Suite) : IO Unit := do
  IO.println "transitions"
  s.eq "a question is answered" (Status.open.step .question .answer) (some .answered)
  s.eq "an approval is not answered here" (Status.open.step .approval .answer) none
  s.eq "an answered question is resolved" (Status.answered.step .question .resolve) (some .resolved)
  s.eq "an answered question is not withdrawn" (Status.answered.step .question .withdraw) none
  s.eq "an answered question does not expire" (Status.answered.step .question .expire) none
  for st in [Status.resolved, .withdrawn, .expired] do
    for e in [Event.answer, .resolve, .withdraw, .expire] do
      s.eq s!"{st.name} is final ({repr e})" (st.step .question e) none

def validation (s : Suite) : IO Unit := do
  IO.println "validation"
  s.check "a question" (question.validate matches .ok _)
  s.check "an approval" (approval.validate matches .ok _)
  s.check "an approval needs a link" ({ approval with link := none }.validate matches .error _)
  s.check "links are https"
    ({ approval with link := some "http://approvals.example.org/x" }.validate matches .error _)
  s.check "no javascript: links"
    ({ approval with link := some "javascript:alert(1)" }.validate matches .error _)
  s.check "no whitespace in links"
    ({ approval with link := some "https://a.example/ b" }.validate matches .error _)
  s.check "a title is one line" ({ question with title := "a\nb" }.validate matches .error _)
  s.check "a title is not empty" ({ question with title := "  " }.validate matches .error _)
  s.check "an approval has no options"
    ({ approval with options := #["yes"] }.validate matches .error _)
  s.check "an answer is an option" (validAnswer #["yes", "no"] "yes")
  s.check "not another one" (!validAnswer #["yes", "no"] "maybe")
  s.check "free text" (validAnswer #[] "in an hour")
  s.check "not empty" (!validAnswer #[] " ")
  s.check "external ids" (validExternalId "gate:3f-a1.b_2" && !validExternalId "a/b"
    && !validExternalId "" && !validExternalId ".." && !validExternalId ".")
  s.check "no control characters in a title"
    ({ question with title := "a\rb" }.validate matches .error _)
  s.check "no direction override in a title"
    ({ question with title := "evil‮txt.exe" }.validate matches .error _)
  s.check "no zero-width characters in an option"
    ({ question with options := #["ye​s", "no"] }.validate matches .error _)
  s.check "line breaks in a body" ({ question with body := "a\nb\tc" }.validate matches .ok _)
  s.check "no NUL in a body" ({ question with body := "a\u0000b" }.validate matches .error _)
  s.check "no duplicate options"
    ({ question with options := #["a", "a"] }.validate matches .error _)
  s.check "no negative time" ({ question with due := some (-1) }.validate matches .error _)
  s.check "no time past 2^40" ({ question with expires := some (2 ^ 64 + 100) }.validate
    matches .error _)
  s.check "a free-text answer is plain text" (!validAnswer #[] "ok‮")
  s.check "a changed due is the same content" (question.sameContent { question with due := some 5 })
  s.check "a changed title is not" (!question.sameContent { question with title := "other" })

def ticket : Pushed :=
  { kind := .ticket, title := "ICE 597 Bonn → München", starts := 10000
    note := "Coach 7, seat 45", place := "Bonn Hbf, platform 3"
    links := #[{ kind := .wallet, url := "https://pay.google.com/gp/v/save/eyJhbGciOi" }] }

def documentValidation (s : Suite) : IO Unit := do
  IO.println "documents"
  s.check "a ticket" (ticket.validate matches .ok _)
  let join : DocLink :=
    { kind := .meeting, url := "https://teams.microsoft.com/l/meetup-join/x", passcode := some "a1b2" }
  s.check "a meeting with a passcode"
    ({ ticket with kind := .meeting, links := #[join] }.validate matches .ok _)
  let link (l : DocLink) := { ticket with links := #[l] }.validate
  s.check "a passcode is a meeting's" (link
    { kind := .wallet, url := "https://pay.google.com/x", passcode := some "1" } matches .error _)
  s.check "links are https"
    (link { kind := .pdf, url := "http://example.org/t.pdf" } matches .error _)
  s.check "no javascript: wallet"
    (link { kind := .wallet, url := "javascript:alert(1)" } matches .error _)
  s.check "a title is one line" ({ ticket with title := "a\nb" }.validate matches .error _)
  s.check "a label is plain"
    (link { kind := .web, url := "https://a.example/", label := some "evil‮fdp" } matches .error _)
  s.check "it ends after it starts" ({ ticket with ends := some 9999 }.validate matches .error _)
  s.check "not for half a year" ({ ticket with ends := some (10000 + 180 * 86400) }.validate
    matches .error _)
  s.check "no negative start" ({ ticket with starts := -5 }.validate matches .error _)
  s.check "a year ahead" (ticket.validateAt (10000 - maxAhead) matches .ok _)
  s.check "not more" (ticket.validateAt (10000 - maxAhead - 1) matches .error _)
  s.check "reminders" ({ ticket with remind := #[3600, 86400] }.validate matches .ok _)
  s.check "not a year ahead" ({ ticket with remind := #[365 * 86400] }.validate matches .error _)
  s.eq "hidden at its end" ({ ticket with ends := some 20000 }.hideAt) (20000 : Int)
  s.eq "or six hours after it starts" ticket.hideAt (10000 + 6 * 3600)
  s.check "a kind" (Pushed.ofJson (Json.mkObj [("kind", "parking"), ("title", "x"),
    ("starts", (1 : Int))]) matches .error _)
  s.check "a start" (Pushed.ofJson (Json.mkObj [("kind", "ticket"), ("title", "x")])
    matches .error _)
  let pdf := "%PDF-1.7\n".toUTF8
  s.check "a PDF" (checkFile "application/pdf" pdf matches .ok _)
  s.check "HTML is not a PDF" (checkFile "application/pdf" "<html><script>".toUTF8
    matches .error _)
  s.eq "HTML, as named" (checkFile "text/html" "<html>".toUTF8).toOption (some "text/html")
  s.check "a pass is a ZIP" (checkFile "application/vnd.apple.pkpass"
    (ByteArray.mk #[0x50, 0x4b, 0x03, 0x04, 0]) matches .ok _)
  s.eq "a media type" (mediaType "Application/PDF; name=x") "application/pdf"
  s.check "the type is the bytes', whatever is named" (checkFile "image/png" pdf matches .error _)
  s.eq "a type left out is sniffed" (checkFile "" pdf).toOption (some "application/pdf")
  s.eq "as is octet-stream" (checkFile "application/octet-stream; x=y" pdf).toOption
    (some "application/pdf")
  let png := ByteArray.mk #[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0, 0]
  s.eq "a PNG" (checkFile "image/png" png).toOption (some "image/png")
  s.check "text is not a PNG" (checkFile "image/png" "hello".toUTF8 matches .error _)
  s.check "text needs its type named" (checkFile "" "hello".toUTF8 matches .error _)
  s.eq "plain text" (checkFile "text/plain; charset=utf-8" "Seat 45\n".toUTF8).toOption
    (some "text/plain")
  s.check "text is UTF-8" (checkFile "text/plain" (ByteArray.mk #[0x41, 0xff, 0xfe])
    matches .error _)
  s.check "text has no NUL" (checkFile "text/html" (ByteArray.mk #[0x3c, 0, 0x3e])
    matches .error _)
  s.check "nor escapes" (checkFile "text/plain" "\x1b[2J".toUTF8 matches .error _)
  s.eq "an SVG" (checkFile "image/svg+xml"
    "<?xml version=\"1.0\"?><svg xmlns=\"http://www.w3.org/2000/svg\"/>".toUTF8).toOption
    (some "image/svg+xml")
  s.check "an SVG is one" (checkFile "image/svg+xml" "<html></html>".toUTF8 matches .error _)
  s.check "PDF bytes are not text" (checkFile "text/plain" pdf matches .error _)
  s.check "no other type" (checkFile "application/x-msdownload" "MZ".toUTF8 matches .error _)
  s.check "nor an empty file" (checkFile "text/plain" .empty matches .error _)
  s.check "a code is an image" (({ kind := .code } : FileMeta).validate "image/png" matches .ok _
    && ({ kind := .code } : FileMeta).validate "application/pdf" matches .error _)
  s.check "a title is one short line"
    (({ title := some "BahnCard" } : FileMeta).validate "image/png" matches .ok _ &&
     ({ title := some "a\nb" } : FileMeta).validate "image/png" matches .error _ &&
     ({ title := some (String.ofList (List.replicate 41 'x')) } : FileMeta).validate "image/png"
       matches .error _)
  s.check "a kind from the query"
    ((FileMeta.ofQuery (fun k => if k == "kind" then some "code" else none)).toOption ==
      some { kind := .code } &&
     FileMeta.ofQuery (fun k => if k == "kind" then some "qr" else none) matches .error _)
  s.check "an expiry ahead, not far"
    (validateExpires (some 200) 100 matches .ok _ && validateExpires (some 100) 100 matches .error _
     && validateExpires (some (100 + maxKeepAhead + 1)) 100 matches .error _)
  s.check "file names" (validFileName "ticket.pdf" && !validFileName ".htaccess" &&
    !validFileName "a/b" && !validFileName "")

def approvalReturn (s : Suite) : IO Unit := do
  IO.println "the way back from an approval"
  let o := "https://krisis.example.org"
  let back := "return=https%3A%2F%2Fkrisis.example.org%2F%3Fdecision%3Dd1"
  s.eq "no query" (returnLink "https://kleis.example/.kleis/approve/ab12" o "d1")
    s!"https://kleis.example/.kleis/approve/ab12?{back}"
  s.eq "after the link's own query"
    (returnLink "https://kleis.example/.kleis/approve/ab12?lang=de&x=1" o "d1")
    s!"https://kleis.example/.kleis/approve/ab12?lang=de&x=1&{back}"
  s.eq "an empty query" (returnLink "https://kleis.example/a?" o "d1")
    s!"https://kleis.example/a?{back}"
  s.eq "a query ending in &" (returnLink "https://kleis.example/a?x=1&" o "d1")
    s!"https://kleis.example/a?x=1&{back}"
  s.eq "before the fragment" (returnLink "https://kleis.example/a?x=1#top" o "d1")
    s!"https://kleis.example/a?x=1&{back}#top"
  s.eq "a fragment and no query" (returnLink "https://kleis.example/a#top" o "d1")
    s!"https://kleis.example/a?{back}#top"
  s.eq "the id is encoded" (returnLink "https://kleis.example/a" o "a b&c")
    "https://kleis.example/a?return=https%3A%2F%2Fkrisis.example.org%2F%3Fdecision%3Da%20b%26c"
  s.eq "a return already named stays"
    (returnLink "https://kleis.example/a?return=https%3A%2F%2Fx.example" o "d1")
    "https://kleis.example/a?return=https%3A%2F%2Fx.example"
  s.check "no fragment, which kleis drops: the decision is in the query"
    (!(returnLink "https://kleis.example/a" o "d1").contains '#')
  s.eq "a name ending in return is not one"
    (returnLink "https://kleis.example/a?noreturn=1" o "d1")
    s!"https://kleis.example/a?noreturn=1&{back}"
  let d : Decision := { id := "d1", source := "gate", externalId := "x", asked := approval
                        status := .open, revision := 1, askedAt := 0, updatedAt := 0 }
  s.eq "the owner's approval leads back"
    ((d.toOwnerJson (some o)).getObjValAs? String "decide_link" |>.toOption)
    (some s!"https://approvals.example.org/approve/00ff?{back}")
  s.eq "without a public origin, the link as it is"
    ((d.toOwnerJson none).getObjValAs? String "decide_link" |>.toOption)
    (some "https://approvals.example.org/approve/00ff")
  s.check "a question has none"
    (({ d with asked := question }.toOwnerJson (some o)).getObjVal? "decide_link"
      matches .ok .null)

def askers (s : Suite) : IO Unit := do
  IO.println "askers"
  let agent : Asker := { name := "ops", tokenHash := "" }
  let gate : Asker :=
    { name := "gate", tokenHash := "", approvalOrigin := some "https://approvals.example.org" }
  s.check "an agent asks questions" (agent.mayAsk question matches .ok _)
  s.check "an agent does not list approvals" (agent.mayAsk approval matches .error _)
  s.check "the gate lists approvals under its origin" (gate.mayAsk approval matches .ok _)
  s.check "not elsewhere" (gate.mayAsk { approval with link := some "https://evil.example/x" }
    matches .error _)
  s.check "not on a lookalike host" (gate.mayAsk
    { approval with link := some "https://approvals.example.org.evil.example/x" } matches .error _)

def config (s : Suite) : IO Unit := do
  IO.println "config"
  let h1 := Crypto.sha256Hex "one"
  let h2 := Crypto.sha256Hex "two"
  let parse (text : String) := Json.parse text >>= Config.ofJson
  s.check "a config" (parse s!"\{\"ownerTokenHash\": \"{h1}\", \"askers\": [\{\"name\": \"ops\",
    \"tokenHash\": \"{h2}\"}, \{\"name\": \"gate\", \"tokenHash\": \"{Crypto.sha256Hex "k"}\",
    \"approvalOrigin\": \"https://approvals.example.org\"}]}" matches .ok _)
  s.check "the owner's token is not an asker's" (parse s!"\{\"ownerTokenHash\": \"{h1}\",
    \"askers\": [\{\"name\": \"ops\", \"tokenHash\": \"{h1}\"}]}" matches .error _)
  s.check "an origin has no path" (parse s!"\{\"ownerTokenHash\": \"{h1}\", \"askers\":
    [\{\"name\": \"k\", \"tokenHash\": \"{h2}\", \"approvalOrigin\": \"https://a.example/x\"}]}"
    matches .error _)
  s.check "a hash is a hash" (parse "{\"ownerTokenHash\": \"secret\"}" matches .error _)
  s.eq "SHA-256 of abc" (Crypto.sha256Hex "abc")
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

def page (s : Suite) : IO Unit := do
  IO.println "page"
  s.eq "the script" (Server.staticFile ["app.js"]) "app.js"
  s.eq "the way back read" (Server.staticFile ["return.js"]) "return.js"
  s.eq "the style" (Server.staticFile ["style.css"]) "style.css"
  s.eq "the root" (Server.staticFile []) "index.html"
  s.eq "an absolute path is the page" (Server.staticFile ["/etc/hostname"]) "index.html"
  s.eq "a climb is the page" (Server.staticFile ["..", "config.json"]) "index.html"
  s.eq "the database is the page" (Server.staticFile ["krisis.db"]) "index.html"
  s.eq "the service worker" (Server.staticFile ["sw.js"]) "sw.js"
  s.eq "the manifest" (Server.contentTypeOf (Server.staticFile ["manifest.webmanifest"]))
    "application/manifest+json"
  s.eq "an icon" (Server.contentTypeOf (Server.staticFile ["icon-192.png"])) "image/png"

def signIn (s : Suite) : IO Unit := do
  IO.println "signing in"
  let b64 (t : String) := Encoding.base64url t.toUTF8
  s.eq "base64url, RFC 4648" [b64 "f", b64 "fo", b64 "foo", b64 "foob", b64 "fooba", b64 "foobar"]
    ["Zg", "Zm8", "Zm9v", "Zm9vYg", "Zm9vYmE", "Zm9vYmFy"]
  s.eq "the URL alphabet" (Encoding.base64url (ByteArray.mk #[0xfb, 0xff])) "-_8"
  s.check "and back"
    ((Encoding.unbase64url "Zm9vYmE").map (String.fromUTF8? ·) == some (some "fooba"))
  s.check "not the standard alphabet" (Encoding.unbase64url "+/8").isNone
  s.check "no bits left over" (Encoding.unbase64url "Zh").isNone
  s.eq "PKCE S256, RFC 7636 appendix B"
    (Oidc.challengeOf "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk")
    "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
  s.eq "percent-encoding" (Encoding.percentEncode "a b&c=d/é~") "a%20b%26c%3Dd%2F%C3%A9~"

  let h1 := Crypto.sha256Hex "one"
  let parse (text : String) := Json.parse text >>= Config.ofJson
  let oidc := "\"oidc\": {\"issuer\": \"https://id.example.org\", \"clientId\": \"krisis\",
    \"owners\": [\"abc\"]}"
  s.check "sign-in alone" (parse s!"\{\"publicOrigin\": \"https://k.example.org\", {oidc}}"
    matches .ok _)
  s.check "sign-in needs the page's origin" (parse s!"\{{oidc}}" matches .error _)
  s.check "an origin is an origin"
    (parse s!"\{\"publicOrigin\": \"https://k.example.org/x\", {oidc}}" matches .error _)
  s.check "the owner needs a way in" (parse "{\"askers\": []}" matches .error _)
  s.check "a token alone still does" (parse s!"\{\"ownerTokenHash\": \"{h1}\"}" matches .ok _)
  s.check "no owners, no sign-in" (parse "{\"publicOrigin\": \"https://k.example.org\",
    \"oidc\": {\"issuer\": \"https://id.example.org\", \"clientId\": \"k\", \"owners\": []}}"
    matches .error _)
  s.check "an issuer over plain http elsewhere" (parse
    "{\"publicOrigin\": \"https://k.example.org\",
    \"oidc\": {\"issuer\": \"http://id.example.org\", \"clientId\": \"k\", \"owners\": [\"a\"]}}"
    matches .error _)

  let c : OidcConfig := { issuer := "https://id.example.org", clientId := "krisis",
                          owners := #["abc"] }
  let claims (extra : List (String × Json)) : Json :=
    let base : List (String × Json) := [("iss", "https://id.example.org"), ("aud", "krisis"),
      ("exp", (2000 : Int)), ("nonce", "n1"), ("sub", "abc")]
    Json.mkObj (base.filter (fun (k, _) => !extra.any (·.1 == k)) ++ extra)
  s.check "an ID token for this sign-in"
    ((Oidc.check c (claims []) "n1" 1000).toOption == some "abc")
  s.check "another issuer" (Oidc.check c (claims [("iss", "https://evil.example")]) "n1" 1000
    matches .error _)
  s.check "another client" (Oidc.check c (claims [("aud", "other")]) "n1" 1000 matches .error _)
  s.check "this client among others, named as azp" ((Oidc.check c
    (claims [("aud", toJson #["other", "krisis"]), ("azp", "krisis")]) "n1" 1000).toOption ==
    some "abc")
  s.check "among others, without azp" (Oidc.check c
    (claims [("aud", toJson #["other", "krisis"])]) "n1" 1000 matches .error _)
  s.check "expired" (Oidc.check c (claims []) "n1" 2000 matches .error _)
  s.check "another sign-in's" (Oidc.check c (claims []) "n2" 1000 matches .error _)
  s.check "no nonce" (Oidc.check c (Json.mkObj [("iss", "https://id.example.org"),
    ("aud", "krisis"), ("exp", (2000 : Int)), ("sub", "abc")]) "n1" 1000 matches .error _)
  let jwt := "eyJhbGciOiJub25lIn0." ++ Encoding.base64url (claims []).compress.toUTF8 ++ ".sig"
  s.check "a JWT's claims" ((Oidc.claimsOf jwt).toOption.map (·.compress) ==
    some (claims []).compress)
  s.check "not a JWT" (Oidc.claimsOf "abc" matches .error _)

  let doc (iss auth : String) : Json := Json.mkObj [("issuer", iss),
    ("authorization_endpoint", auth), ("token_endpoint", "https://id.example.org/token")]
  s.check "discovery" (Oidc.endpointsOf c (doc "https://id.example.org"
    "https://id.example.org/authorize") matches .ok _)
  s.check "discovery of another issuer" (Oidc.endpointsOf c (doc "https://evil.example"
    "https://id.example.org/authorize") matches .error _)
  s.check "an endpoint over http" (Oidc.endpointsOf c (doc "https://id.example.org"
    "http://id.example.org/authorize") matches .error _)
  let e : Oidc.Endpoints :=
    { authorization := "https://id.example.org/authorize", token := "" }
  let p : Oidc.Login := { state := "s", nonce := "n", verifier := "v" }
  let url := Oidc.authorizeUrl c e "https://k.example.org" p
  let expected := "https://id.example.org/authorize?response_type=code&client_id=krisis" ++
    "&redirect_uri=https%3A%2F%2Fk.example.org%2Fcallback&scope=openid&state=s&nonce=n" ++
    "&code_challenge=" ++ Oidc.challengeOf "v" ++ "&code_challenge_method=S256"
  s.eq "the authorize URL" url expected

  s.check "https" (secureUrl "https://id.example.org/token")
  s.check "loopback with a port" (secureUrl "http://127.0.0.1:8080/token" &&
    secureUrl "http://localhost:1")
  s.check "not plain http elsewhere" !(secureUrl "http://id.example.org/token")
  s.check "no user part" !(secureUrl "http://localhost:1@evil.example/token" ||
    secureUrl "http://127.0.0.1:80@evil.example/" || secureUrl "https://a@id.example.org/")
  s.check "no other host after loopback" !(secureUrl "http://127.0.0.1.evil.example:1/" ||
    secureUrl "http://localhost:1evil/")

  let l : Oidc.Login := { state := Encoding.base64url (ByteArray.mk (Array.replicate 32 1))
                          nonce := Encoding.base64url (ByteArray.mk (Array.replicate 32 2))
                          verifier := Encoding.base64url (ByteArray.mk (Array.replicate 32 3)) }
  s.check "the login cookie, and back" (Oidc.Login.decode l.encode == some l)
  s.check "not a login cookie" ((Oidc.Login.decode "a.b.c").isNone &&
    (Oidc.Login.decode (l.encode ++ ".x")).isNone)

  let strict : OidcConfig := { c with acr := #["phr", "phrh"] }
  s.check "a level asked for" ((Oidc.check strict (claims [("acr", "phr")]) "n1" 1000).toOption ==
    some "abc")
  s.check "a weaker level" (Oidc.check strict (claims [("acr", "mfa")]) "n1" 1000
    matches .error _)
  s.check "no level said" (Oidc.check strict (claims []) "n1" 1000 matches .error _)
  let strictUrl := Oidc.authorizeUrl strict e "https://k.example.org" p
  s.check "levels are asked for" ((strictUrl.splitOn "&acr_values=phr%20phrh").length == 2)

  s.eq "an error code" (Server.errorCode "access_denied") "access_denied"
  s.eq "not a message" (Server.errorCode "Call +1 555 0100") "an error"

  let headers (cookie : String) : String → Option String := fun k =>
    if k == "cookie" then some cookie else none
  s.eq "a cookie" (Server.cookieOf (headers "a=1; krisis_session=x=y; b=2") "krisis_session")
    (some "x=y")
  s.eq "the first of two" (Server.cookieOf (headers "k=1; k=2") "k") (some "1")
  s.eq "a cookie whose name ends another's" (Server.cookieOf (headers "xkrisis_session=1")
    "krisis_session") none

/-- Ask, and expect it to be taken. -/
def askOk (db : Db.Conn) (source ext : String) (a : Asked) (now : Int) : IO Decision := do
  match ← Db.ask db source ext a now with
  | .ok d => pure d
  | .otherKind _ => throw (IO.userError s!"{ext}: asked as the other kind")
  | .full => throw (IO.userError s!"{ext}: full")

def store (s : Suite) : IO Unit := do
  IO.println "store"
  let dir := ((← IO.getEnv "TMPDIR").filter (!·.isEmpty)).getD "/tmp"
  let path : System.FilePath := dir / s!"krisis-test-{← randomId}.db"
  let db ← Db.connect path
  try
    let d ← askOk db "ops" "q1" question 100
    s.eq "asked: open, revision 1" (d.status, d.revision) (.open, 1)
    let d' ← askOk db "ops" "q1" question 101
    s.eq "asked again unchanged: same decision" (d'.id, d'.revision) (d.id, 1)
    let moved ← askOk db "ops" "q1" { question with due := some 500 } 101
    s.eq "asked again with another due: same revision"
      (moved.revision, moved.asked.due) (1, some 500)
    let changed := { question with title := "Restart the backup job now?" }
    let d2 ← askOk db "ops" "q1" changed 102
    s.eq "asked again changed: revision 2" (d2.id, d2.revision) (d.id, 2)
    match ← Db.ask db "ops" "q1" approval 102 with
    | .otherKind k => s.eq "asked again as the other kind: refused, unchanged" k.revision 2
    | _ => s.check "asked again as the other kind: refused, unchanged" false
    let other ← askOk db "pm" "q1" question 103
    s.check "another asker's q1 is another decision" (other.id != d.id)
    match ← Db.apply db d.id .answer 104 (some "yes") (some 1) with
    | .conflict _ _ => s.check "an answer to revision 1 is refused at revision 2" true
    | _ => s.check "an answer to revision 1 is refused at revision 2" false
    match ← Db.apply db d.id .answer 105 (some "yes") (some 2) with
    | .ok a => s.eq "answered" (a.status, a.answer) (.answered, some "yes")
    | _ => s.check "answered" false
    let w ← Db.waiting db 106
    s.check "an answered question is off the list" (!w.any (·.id == d.id))
    let again ← askOk db "ops" "q1" question 107
    s.eq "asking again does not reopen it" again.status .answered
    match ← Db.apply db d.id .withdraw 108 with
    | .conflict _ _ => s.check "an answered question cannot be withdrawn" true
    | _ => s.check "an answered question cannot be withdrawn" false
    match ← Db.apply db d.id .resolve 109 with
    | .ok r => s.eq "the asker picks the answer up" (r.status, r.answer) (.resolved, some "yes")
    | _ => s.check "the asker picks the answer up" false
    -- Reconciliation: an asker's open set closes what it no longer lists.
    let a1 ← askOk db "gate" "a1" approval 110
    let a2 ← askOk db "gate" "a2" approval 110
    let closed ← Db.reconcile db "gate" #["a2"] 111
    s.eq "reconcile closes what is not listed" closed #[a1.id]
    let w ← Db.waiting db 112
    s.check "a2 still waits, a1 does not" (w.any (·.id == a2.id) && !w.any (·.id == a1.id))
    s.check "reconcile touches no other asker" (w.any (·.id == other.id))
    -- Expiry.
    let e ← askOk db "ops" "soon" { question with expires := some 200 } 113
    s.check "waiting before it expires" ((← Db.waiting db 199).any (·.id == e.id))
    s.check "gone once it has" (!(← Db.waiting db 200).any (·.id == e.id))
    s.eq "and expired" ((← Db.get? db e.id).map (·.status)) (some .expired)
    -- Expiry where nothing read the list first: no write acts on an expired decision.
    let x1 ← askOk db "ops" "x1" { question with expires := some 300 } 120
    let x1' ← askOk db "ops" "x1" { question with expires := some 9000 } 301
    s.eq "asking again after expiry does not reopen" (x1'.id, x1'.status) (x1.id, .expired)
    let x2 ← askOk db "ops" "x2" { question with expires := some 300 } 120
    match ← Db.apply db x2.id .answer 301 (some "yes") (some 1) with
    | .conflict c _ => s.eq "an expired question is not answered" c.status .expired
    | _ => s.check "an expired question is not answered" false
    let x3 ← askOk db "ops" "x3" { question with expires := some 300 } 120
    match ← Db.apply db x3.id .withdraw 301 with
    | .conflict c _ => s.eq "nor withdrawn" c.status .expired
    | _ => s.check "nor withdrawn" false
    -- Order: due first, then oldest.
    let x ← askOk db "ops" "late" { question with due := some 900 } 302
    let y ← askOk db "ops" "early" { question with due := some 300 } 303
    let ids := (← Db.waiting db 304).map (·.id)
    s.check "soonest due first" (ids.toList.take 2 == [y.id, x.id])
    -- At most `maxOpenPerSource` open per asker.
    let mut full := false
    for i in [0:Db.maxOpenPerSource + 1] do
      if let .full ← Db.ask db "flood" s!"f{i}" question 305 then full := true
    s.check s!"the {Db.maxOpenPerSource + 1}st is refused" full
    s.eq s!"{Db.maxOpenPerSource} wait" ((← Db.waiting db 306).filter (·.source == "flood")).size
      Db.maxOpenPerSource
    -- Sessions.
    Db.createSession db "h1" "abc" 400
    s.eq "a session, and whose" (← Db.sessionOwner? db "h1" 399) (some "abc")
    s.eq "not another" (← Db.sessionOwner? db "h2" 399) none
    s.eq "until it ends" (← Db.sessionOwner? db "h1" 400) none
    Db.createSession db "h3" "abc" 500
    Db.endSession db "h3"
    s.eq "or is signed out" (← Db.sessionOwner? db "h3" 401) none
  finally
    for suffix in ["", "-shm", "-wal"] do
      try IO.FS.removeFile s!"{path}{suffix}" catch _ => pure ()

/-- Push, and expect it to be taken. -/
def pushOk (db : Db.Conn) (source ext : String) (p : Pushed) (now : Int) : IO Document := do
  match ← Db.push db source ext p now with
  | .ok d => pure d
  | .withdrawn _ => throw (IO.userError s!"{ext}: withdrawn")
  | .full => throw (IO.userError s!"{ext}: full")
  | .past => throw (IO.userError s!"{ext}: past")

/-- A fresh database for `act`, removed afterwards. -/
def withTempDb (act : Db.Conn → IO Unit) : IO Unit := do
  let dir := ((← IO.getEnv "TMPDIR").filter (!·.isEmpty)).getD "/tmp"
  let path : System.FilePath := dir / s!"krisis-test-{← randomId}.db"
  let db ← Db.connect path
  try act db
  finally
    for suffix in ["", "-shm", "-wal"] do
      try IO.FS.removeFile s!"{path}{suffix}" catch _ => pure ()

def documentStore (s : Suite) : IO Unit := do
  IO.println "documents, stored"
  withTempDb fun db => do
    let t ← pushOk db "travel" "t1" { ticket with starts := 1000 } 100
    let up (now : Int) := do return (← Db.upcoming db now).map (·.id)
    s.check "upcoming before it starts" ((← up 500).contains t.id)
    s.check "and while it is on" ((← up (1000 + graceSeconds - 1)).contains t.id)
    s.check "not after the grace period" (!(← up (1000 + graceSeconds)).contains t.id)
    let m ← pushOk db "travel" "m1"
      { ticket with kind := .meeting, starts := 2000, ends := some 900000 } 100
    s.check "with an end, until it" ((← up 899999).contains m.id && !(← up 900000).contains m.id)
    let later ← pushOk db "travel" "later" { ticket with starts := 800 } 100
    s.eq "soonest first" ((← up 500).toList.take 3) [later.id, t.id, m.id]
    let moved ← pushOk db "travel" "t1" { ticket with starts := 50000 } 30000
    s.eq "a changed ticket: the same document, the next revision" (moved.id, moved.revision)
      (t.id, 2)
    s.check "on the list again at its new time" ((← up 30000).contains t.id)
    let same ← pushOk db "travel" "t1" { ticket with starts := 50000 } 30001
    s.eq "pushed again unchanged: the same revision" same.revision 2
    let other ← pushOk db "mail" "t1" ticket 100
    s.check "another agent's t1 is another document" (other.id != t.id)
    s.eq "an agent lists its own" ((← Db.docsOfSource db "mail" 100).map (·.id)) #[other.id]
    let pdf := "%PDF-1.7\n".toUTF8
    match ← Db.putFile db "travel" "t1" "ticket.pdf" "application/pdf" pdf 30002 with
    | .ok d => s.eq "a file" (d.files.map (·.name), d.revision) (#["ticket.pdf"], 3)
    | _ => s.check "a file" false
    s.check "the owner opens it"
      ((← Db.fileOf? db t.id "ticket.pdf" 0).map (·.2.toList) == some pdf.toList)
    s.check "another agent cannot add to it"
      ((← Db.putFile db "mail" "m1" "x.pdf" "application/pdf" pdf 30002) matches .notFound)
    for i in [0:maxFiles - 1] do
      let _ ← Db.putFile db "travel" "t1" s!"p{i}.pdf" "application/pdf" pdf 30003
    s.check s!"at most {maxFiles} files"
      ((← Db.putFile db "travel" "t1" "one-more.pdf" "application/pdf" pdf 30004)
        matches .conflict _ _)
    s.check "replacing one is fine"
      ((← Db.putFile db "travel" "t1" "p0.pdf" "application/pdf" pdf 30004) matches .ok _)
    match ← Db.withdrawDoc db "travel" "t1" 30005 with
    | .ok d => s.eq "withdrawn, its files gone" (d.status, d.files.size) (.withdrawn, 0)
    | _ => s.check "withdrawn, its files gone" false
    s.check "off the list" (!(← up 30006).contains t.id)
    s.check "its file too" (← Db.fileOf? db t.id "ticket.pdf" 0).isNone
    s.check "pushing it again does not bring it back"
      ((← Db.push db "travel" "t1" ticket 30007) matches .withdrawn _)
    s.check "nor does withdrawing it twice"
      ((← Db.withdrawDoc db "travel" "t1" 30007) matches .conflict _ _)
    -- The files of a past document go a while after it is off the list.
    let past ← pushOk db "travel" "past" { ticket with starts := 1000 } 100
    let _ ← Db.putFile db "travel" "past" "a.pdf" "application/pdf" pdf 100
    let _ ← Db.upcoming db (past.pushed.hideAt + Db.keepFilesSeconds - 1)
    s.check "kept for a while" (← Db.fileOf? db past.id "a.pdf" 0).isSome
    let _ ← Db.upcoming db (past.pushed.hideAt + Db.keepFilesSeconds)
    s.check "then gone" (← Db.fileOf? db past.id "a.pdf" 0).isNone
    s.check "no file for a past one"
      ((← Db.putFile db "travel" "past" "b.pdf" "application/pdf" pdf past.pushed.hideAt)
        matches .conflict _ _)
    s.check "a new one already past is refused"
      ((← Db.push db "travel" "gone" { ticket with starts := 1000 } (1000 + graceSeconds))
        matches .past)
    s.check "an old one moved into the past is fine"
      ((← Db.push db "travel" "later" { ticket with starts := 900 } (900 + graceSeconds))
        matches .ok _)
    let mut full := false
    for i in [0:Db.maxShownPerSource + 1] do
      if let .full ← Db.push db "flood" s!"f{i}" ticket 100 then full := true
    s.check s!"at most {Db.maxShownPerSource} on the list per agent" full
    -- Moved into the past and back, one does not get round the limit.
    let _ ← Db.push db "flood" "f0" { ticket with starts := 0, ends := some 50 } 100
    s.check "a free place" ((← Db.push db "flood" "new" ticket 100) matches .ok _)
    s.check "so the past one cannot come back"
      ((← Db.push db "flood" "f0" ticket 100) matches .full)
    -- Files count against the agent's bytes, all its documents together.
    let _ ← pushOk db "files" "a" ticket 100
    let _ ← pushOk db "files" "b" ticket 100
    let put (ext name : String) := Db.putFile db "files" ext name "application/pdf" pdf 100
      (maxBytes := 2 * pdf.size)
    s.check "within the bytes" ((← put "a" "1.pdf") matches .ok _)
    s.check "on another document" ((← put "b" "1.pdf") matches .ok _)
    s.check "replacing one takes no more" ((← put "a" "1.pdf") matches .ok _)
    s.check "but no more than the bytes" ((← put "b" "2.pdf") matches .full)
    -- A past document's files stop counting once purged, without the owner looking.
    let old ← pushOk db "files" "a" { ticket with starts := 0, ends := some 50 } 100
    let later := 50 + Db.keepFilesSeconds
    let _ ← pushOk db "files" "c" { ticket with starts := later + 1000 } later
    s.check "its files are purged on the next upload"
      ((← Db.putFile db "files" "c" "1.pdf" "application/pdf" pdf later
        (maxBytes := 2 * pdf.size)) matches .ok _)
    s.check "and are gone" (← Db.fileOf? db old.id "1.pdf" 0).isNone

instance : Repr Json := ⟨fun j _ => j.compress⟩

def statusOf (r : Server.ApiResponse) : Nat := r.status.toCode.toNat

/-- The document API end to end, short of the socket: routing, who may do what, the JSON. -/
def documentApi (s : Suite) : IO Unit := do
  IO.println "documents, by the API"
  withTempDb fun conn => do
    let config : Config :=
      { ownerTokenHash := some (Crypto.sha256Hex "owner")
        askers := #[{ name := "travel", tokenHash := Crypto.sha256Hex "t" },
                    { name := "mail", tokenHash := Crypto.sha256Hex "m" }] }
    let ctx : Server.AppContext := { config, db := ← Std.Mutex.new conn
                                     endpoints := ← Std.Mutex.new none }
    let travel := Server.Principal.asker config.askers[0]!
    let mail := Server.Principal.asker config.askers[1]!
    let owner := Server.Principal.owner false
    let call (p : Server.Principal) (method : Std.Http.Method) (path : String)
        (body : String := "") (bytes : ByteArray := .empty) (type : String := "") :=
      Server.runApi ctx p { method, segments := (path.splitOn "/").filter (!·.isEmpty), body
                            bytes, header := fun k => if k == "content-type" then some type else none }
    let json (r : Server.ApiResponse) (k : String) : Json := (r.body.getObjVal? k).toOption.getD .null
    let now ← nowSeconds
    let body := (Json.mkObj [("kind", "ticket"), ("title", "ICE 597 Bonn → München"),
      ("starts", toJson (now + 3600)), ("ends", toJson (now + 7 * 3600)), ("note", "Coach 7, seat 45"),
      ("origin", "mail:<abc@db.de>"), ("remind", toJson #[3600]),
      ("links", Json.arr #[Json.mkObj [("kind", "wallet"),
        ("url", "https://pay.google.com/gp/v/save/eyJhbGciOi")]])]).compress
    let r ← call travel .put "documents/trip-1" body
    s.eq "pushed" (statusOf r, json r "revision", json r "shown") (200, (1 : Nat), true)
    let id := (json r "id").getStr?.toOption.getD ""
    let pdf := "%PDF-1.7\n% a ticket\n".toUTF8
    let r ← call travel .put "documents/trip-1/files/ticket.pdf" (bytes := pdf)
      (type := "application/pdf")
    s.eq "its PDF" (statusOf r, (json r "files").getArrVal? 0 |>.toOption |>.map
      (·.getObjValD "url")) (200, some (Json.str s!"/api/upcoming/{id}/files/ticket.pdf"))
    let r ← call travel .put "documents/trip-1/files/page.pdf" (bytes := "<html>".toUTF8)
      (type := "application/pdf")
    s.eq "not a PDF" (statusOf r) 400
    let r ← call travel .put "documents/trip-1/files/page.pdf" (bytes := pdf)
      (type := "image/png")
    s.eq "nor a PDF named a PNG" (statusOf r) 400
    let r ← call travel .put "documents/trip-1/files/..pdf" (bytes := pdf)
      (type := "application/pdf")
    s.eq "nor a dotted name" (statusOf r) 400
    let r ← call travel .put "documents/trip-2" "{\"kind\": \"ticket\", \"title\": \"x\"}"
    s.eq "a start is needed" (statusOf r) 400

    let r ← call owner .get "upcoming"
    let up := (json r "upcoming").getArr?.toOption.getD #[]
    s.eq "the owner sees it" (statusOf r, up.map (·.getObjValD "id")) (200, #[Json.str id])
    s.eq "with its wallet link" ((up[0]!.getObjValD "links").getArrVal? 0 |>.toOption |>.map
      (·.getObjValD "url")) (some (Json.str "https://pay.google.com/gp/v/save/eyJhbGciOi"))
    let r ← call owner .get s!"upcoming/{id}/files/ticket.pdf"
    s.eq "and opens the PDF" (statusOf r, r.file.map (·.1), r.file.map (·.2.toList))
      (200, some "application/pdf", some pdf.toList)
    s.eq "by its name" r.headers [("Content-Disposition", "inline; filename=\"ticket.pdf\"")]
    s.eq "a PDF opens in the browser's viewer, which a CSP sandbox turns off"
      (Server.fileHeaders "application/pdf")
      [("Content-Type", "application/pdf"), ("Cache-Control", "private, no-store"),
       ("X-Content-Type-Options", "nosniff"), ("X-Frame-Options", "SAMEORIGIN"),
       ("Content-Security-Policy", "frame-ancestors 'self'"),
       ("Referrer-Policy", "no-referrer")]
    s.eq "any other file is sandboxed" (Server.fileHeaders "image/png")
      [("Content-Type", "image/png"), ("Cache-Control", "private, no-store"),
       ("X-Content-Type-Options", "nosniff"), ("X-Frame-Options", "SAMEORIGIN"),
       ("Content-Security-Policy", Server.sandboxedFile),
       ("Referrer-Policy", "no-referrer")]
    s.check "and runs no script, framed by the page alone"
      ((Server.sandboxedFile.splitOn "; ").take 2 == ["sandbox", "default-src 'none'"] &&
       (Server.sandboxedFile.splitOn "script").length == 1 &&
       Server.sandboxedFile.endsWith "frame-ancestors 'self'")
    s.eq "text goes as UTF-8" ((Server.fileHeaders "text/html").head?)
      (some ("Content-Type", "text/html; charset=utf-8"))
    s.eq "no other file" (statusOf (← call owner .get s!"upcoming/{id}/files/other.pdf")) 404

    -- Agents do not see or touch each other's.
    s.eq "another agent cannot read it" (statusOf (← call mail .get "documents/trip-1")) 404
    s.eq "nor withdraw it" (statusOf (← call mail .delete "documents/trip-1")) 404
    s.eq "nor add a file" (statusOf (← call mail .put "documents/trip-1/files/x.pdf"
      (bytes := pdf) (type := "application/pdf"))) 404
    s.eq "nor remove one" (statusOf (← call mail .delete "documents/trip-1/files/ticket.pdf")) 404
    let r ← call mail .get "documents"
    s.eq "nor list it" (statusOf r, json r "documents") (200, Json.arr #[])
    let r ← call mail .put "documents/trip-1" body
    s.check "its own trip-1 is another document" (statusOf r == 200 && json r "id" != Json.str id)
    s.eq "an agent does not read what is upcoming" (statusOf (← call travel .get "upcoming")) 403
    s.eq "nor a file" (statusOf (← call travel .get s!"upcoming/{id}/files/ticket.pdf")) 403
    s.eq "the owner does not push" (statusOf (← call owner .put "documents/x" body)) 403

    -- Updated, listed, withdrawn.
    let changed := body.replace "seat 45" "seat 61"
    let r ← call travel .put "documents/trip-1" changed
    s.eq "updated: the same, the next revision" (json r "id", json r "revision", json r "note")
      (Json.str id, (3 : Nat), Json.str "Coach 7, seat 61")
    let r ← call travel .get "documents"
    s.eq "listed" ((json r "documents").getArr?.toOption.map (·.map (·.getObjValD "id")))
      (some #[Json.str id])
    let r ← call travel .delete "documents/trip-1"
    s.eq "withdrawn" (statusOf r, json r "status", json r "shown")
      (200, Json.str "withdrawn", Json.bool false)
    let r ← call owner .get "upcoming"
    s.check "gone from the owner's list" (!((json r "upcoming").getArr?.toOption.getD #[]).any
      (·.getObjValD "id" == Json.str id))
    s.eq "its PDF too" (statusOf (← call owner .get s!"upcoming/{id}/files/ticket.pdf")) 404
    s.eq "pushed again: refused" (statusOf (← call travel .put "documents/trip-1" changed)) 409
    let r ← call travel .get "documents/trip-1"
    s.eq "and still withdrawn" (statusOf r, json r "status") (200, Json.str "withdrawn")

    -- One already past is not taken; one moved into the past is not shown.
    let call' (starts : Int) := (Json.mkObj [("kind", "meeting"), ("title", "A call"),
      ("starts", toJson starts)]).compress
    s.eq "past: refused" (statusOf (← call travel .put "documents/past" (call' (now - 86400)))) 400
    s.eq "nor years ahead"
      (statusOf (← call travel .put "documents/far" (call' (now + 2 * 365 * 86400)))) 400
    let r ← call travel .put "documents/call" (call' (now + 3600))
    let callId := json r "id"
    s.eq "a call" (statusOf r, json r "shown") (200, Json.bool true)
    let r ← call travel .put "documents/call" (call' (now - 86400))
    s.eq "moved into the past: taken, not shown" (statusOf r, json r "id", json r "shown")
      (200, callId, Json.bool false)
    let r ← call owner .get "upcoming"
    s.check "not upcoming" (!((json r "upcoming").getArr?.toOption.getD #[]).any
      (·.getObjValD "id" == callId))
    s.eq "no file for it" (statusOf (← call travel .put "documents/call/files/a.pdf" (bytes := pdf)
      (type := "application/pdf"))) 409

/-- Files described, and reusable files: kept once, shown on many documents, the agent's alone. -/
def reusableStore (s : Suite) : IO Unit := do
  IO.println "files described, and reusable files, stored"
  withTempDb fun db => do
    let png := ByteArray.mk #[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 1]
    let png2 := ByteArray.mk #[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 2]
    let pdf := "%PDF-1.7\n".toUTF8
    let t ← pushOk db "travel" "t1" { ticket with starts := 1000 } 100
    let _ ← Db.putFile db "travel" "t1" "ticket.png" "image/png" png 100
      (info := { title := some "Ticket", kind := .code })
    let _ ← Db.putFile db "travel" "t1" "a.pdf" "application/pdf" pdf 100
    let d := (← Db.getDoc? db t.id 100).get!
    s.eq "files in the order they came, described"
      (d.files.map fun f => (f.name, f.title, f.kind))
      #[("ticket.png", some "Ticket", .code), ("a.pdf", none, .file)]
    -- Kept once.
    match ← Db.putReusable db "travel" "bahncard" "image/png" png
        { title := some "BahnCard", kind := .code } (some 5000) 100 with
    | .ok r => s.eq "a reusable file" (r.name, r.size, r.expires) ("bahncard", png.size, some 5000)
    | _ => s.check "a reusable file" false
    s.eq "listed" ((← Db.reusableOf db "travel" 100).map (·.name)) #["bahncard"]
    s.eq "the agent's alone" ((← Db.reusableOf db "mail" 100).map (·.name)) #[]
    -- Shown on documents.
    match ← Db.putRef db "travel" "t1" "bc" "bahncard" none 200 with
    | .doc (.ok d) =>
      s.eq "shown on a document, as it is described"
        ((d.files.find? (·.name == "bc")).map fun f => (f.type, f.size, f.title, f.kind, f.reusable))
        (some ("image/png", png.size, some "BahnCard", .code, some "bahncard"))
    | _ => s.check "shown on a document" false
    s.check "the owner opens it" ((← Db.fileOf? db t.id "bc" 200).map (·.2.toList) == some png.toList)
    let t2 ← pushOk db "travel" "t2" { ticket with starts := 2000 } 100
    let _ ← Db.putRef db "travel" "t2" "card" "bahncard" (some { title := some "Card" }) 200
    s.eq "on another under its own title"
      ((← Db.getDoc? db t2.id 200).get!.files.map (·.title)) #[some "Card"]
    s.check "as a code, being an image"
      ((← Db.putRef db "travel" "t2" "x" "bahncard" (some { kind := .code }) 200) matches .doc (.ok _))
    let _ ← Db.putReusable db "travel" "doc" "application/pdf" pdf {} none 100
    s.check "a PDF is no code"
      ((← Db.putRef db "travel" "t2" "y" "doc" (some { kind := .code }) 200) matches .invalid _)
    let _ ← pushOk db "mail" "m1" { ticket with starts := 1000 } 100
    s.check "another agent cannot show it"
      ((← Db.putRef db "mail" "m1" "bc" "bahncard" none 200) matches .noReusable)
    s.check "nor a name it does not keep"
      ((← Db.putRef db "travel" "t1" "z" "nothing" none 200) matches .noReusable)
    -- A reference counts as a file of the document.
    let _ ← Db.putFile db "travel" "t1" "c.pdf" "application/pdf" pdf 200
    let _ ← Db.putFile db "travel" "t1" "d.pdf" "application/pdf" pdf 200
    s.check s!"at most {maxFiles} files, references included"
      ((← Db.putRef db "travel" "t1" "e" "doc" none 200) matches .doc (.conflict _ _))
    -- Described anew.
    let described ← Db.describeFile db "travel" "t1" "a.pdf" { title := some "PDF" } 300
    let title := match described with
      | .doc (.ok d) => (d.files.find? (·.name == "a.pdf")).map (·.title)
      | _ => none
    s.eq "described anew" title (some (some "PDF"))
    s.check "a PDF is still no code"
      ((← Db.describeFile db "travel" "t1" "a.pdf" { kind := .code } 300) matches .invalid _)
    s.check "no such file"
      ((← Db.describeFile db "travel" "t1" "none.pdf" {} 300) matches .doc .notFound)
    -- Replaced: every document showing it shows the new one, at its next revision.
    let before := (← Db.getDoc? db t.id 300).get!.revision
    let _ ← Db.putReusable db "travel" "bahncard" "image/png" png2 { kind := .code } (some 5000) 400
    s.check "replaced everywhere" ((← Db.fileOf? db t2.id "card" 400).map (·.2.toList) ==
      some png2.toList)
    s.eq "at the next revision" (← Db.getDoc? db t.id 400).get!.revision (before + 1)
    -- The bytes count once, against the agent's.
    s.check "within the bytes" ((← Db.putReusable db "small" "a" "image/png" png {} none 100
      (maxBytes := 2 * png.size)) matches .ok _)
    s.check "replacing takes no more" ((← Db.putReusable db "small" "a" "image/png" png {} none 100
      (maxBytes := 2 * png.size)) matches .ok _)
    let _ ← pushOk db "small" "s" ticket 100
    s.check "with the documents' files" ((← Db.putFile db "small" "s" "x.png" "image/png" png 100
      (maxBytes := 2 * png.size)) matches .ok _)
    s.check "but no more" ((← Db.putReusable db "small" "b" "image/png" png {} none 100
      (maxBytes := 2 * png.size)) matches .full)
    let mut many := false
    for i in [0:maxReusable + 1] do
      if let .tooMany ← Db.putReusable db "many" s!"f{i}" "image/png" png {} none 100 then many := true
    s.check s!"at most {maxReusable} reusable files" many
    -- Expired: gone, from every document.
    s.check "until it expires" (← Db.fileOf? db t.id "bc" 4999).isSome
    s.check "not after" (← Db.fileOf? db t.id "bc" 5000).isNone
    s.check "listed until it expires" ((← Db.getDoc? db t.id 4999).get!.files.any (·.name == "bc"))
    s.check "not listed after, before it is purged"
      (!(← Db.getDoc? db t.id 5000).get!.files.any (·.name == "bc"))
    let _ ← Db.upcoming db 5000
    s.eq "then gone" ((← Db.reusableOf db "travel" 5000).map (·.name)) #["doc"]
    s.check "from its documents too"
      (!(← Db.getDoc? db t.id 5000).get!.files.any (·.name == "bc"))
    -- Deleted.
    let _ ← Db.putRef db "travel" "t2" "pdf" "doc" none 5000
    s.check "deleted" (← Db.deleteReusable db "travel" "doc" 5001)
    s.check "from its documents too" (!(← Db.getDoc? db t2.id 5001).get!.files.any (·.name == "pdf"))
    s.check "and only once" !(← Db.deleteReusable db "travel" "doc" 5001)

/-- Reusable files and file descriptions by the API. -/
def reusableApi (s : Suite) : IO Unit := do
  IO.println "files described, and reusable files, by the API"
  withTempDb fun conn => do
    let config : Config :=
      { ownerTokenHash := some (Crypto.sha256Hex "owner")
        askers := #[{ name := "travel", tokenHash := Crypto.sha256Hex "t" },
                    { name := "mail", tokenHash := Crypto.sha256Hex "m" }] }
    let ctx : Server.AppContext := { config, db := ← Std.Mutex.new conn
                                     endpoints := ← Std.Mutex.new none }
    let travel := Server.Principal.asker config.askers[0]!
    let mail := Server.Principal.asker config.askers[1]!
    let owner := Server.Principal.owner false
    let call (p : Server.Principal) (method : Std.Http.Method) (path : String)
        (body : String := "") (bytes : ByteArray := .empty) (type : String := "")
        (query : List (String × String) := []) :=
      Server.runApi ctx p { method, segments := (path.splitOn "/").filter (!·.isEmpty), body
                            bytes, header := fun k => if k == "content-type" then some type else none
                            query := fun k => query.lookup k }
    let json (r : Server.ApiResponse) (k : String) : Json := (r.body.getObjVal? k).toOption.getD .null
    let now ← nowSeconds
    let png := ByteArray.mk #[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 1]
    let body := (Json.mkObj [("kind", "ticket"), ("title", "ICE 597"),
      ("starts", toJson (now + 3600))]).compress
    let r ← call travel .put "documents/trip" body
    let id := (json r "id").getStr?.toOption.getD ""
    let r ← call travel .put "documents/trip/files/ticket.png" (bytes := png) (type := "image/png")
      (query := [("title", "Ticket"), ("kind", "code")])
    let f := (json r "files").getArrVal? 0 |>.toOption |>.getD .null
    s.eq "a code, titled" (statusOf r, f.getObjValD "title", f.getObjValD "kind")
      (200, Json.str "Ticket", Json.str "code")
    s.eq "the type is sniffed" (statusOf (← call travel .put "documents/trip/files/x.png"
      (bytes := png))) 200
    s.eq "no PDF is a code" (statusOf (← call travel .put "documents/trip/files/t.pdf"
      (bytes := "%PDF-1.7".toUTF8) (type := "application/pdf") (query := [("kind", "code")]))) 400
    s.eq "no such kind" (statusOf (← call travel .put "documents/trip/files/y.png"
      (bytes := png) (type := "image/png") (query := [("kind", "qr")]))) 400
    let r ← call travel .put "documents/trip/files/x.png" "{\"title\": \"Seat plan\"}"
      (type := "application/json")
    s.eq "described anew" (statusOf r, ((json r "files").getArrVal? 1).toOption.map
      (·.getObjValD "title")) (200, some (Json.str "Seat plan"))
    s.eq "a description of no file" (statusOf (← call travel .put "documents/trip/files/n.png"
      "{\"title\": \"x\"}" (type := "application/json"))) 404
    -- Reusable.
    let r ← call travel .put "files/bahncard" (bytes := png) (type := "image/png")
      (query := [("title", "BahnCard"), ("kind", "code"), ("expires", toString (now + 86400))])
    s.eq "kept" (statusOf r, json r "name", json r "kind") (200, Json.str "bahncard", Json.str "code")
    s.eq "not expired already" (statusOf (← call travel .put "files/old" (bytes := png)
      (type := "image/png") (query := [("expires", toString (now - 1))]))) 400
    s.eq "nor as text" (statusOf (← call travel .put "files/t" (bytes := "<html>".toUTF8)
      (type := "image/png"))) 400
    s.eq "a bad name" (statusOf (← call travel .put "files/.x" (bytes := png)
      (type := "image/png"))) 400
    let r ← call travel .get "files"
    s.eq "listed" ((json r "files").getArr?.toOption.map (·.map (·.getObjValD "name")))
      (some #[Json.str "bahncard"])
    s.eq "read" (json (← call travel .get "files/bahncard") "title") (Json.str "BahnCard")
    let r ← call mail .get "files"
    s.eq "not by another agent" (json r "files") (Json.arr #[])
    s.eq "nor read" (statusOf (← call mail .get "files/bahncard")) 404
    s.eq "nor deleted" (statusOf (← call mail .delete "files/bahncard")) 404
    s.eq "the owner keeps none" (statusOf (← call owner .get "files")) 403
    let r ← call travel .put "documents/trip/files/bc" "{\"reusable\": \"bahncard\"}"
      (type := "application/json")
    let bc := ((json r "files").getArr?.toOption.getD #[]).find? (·.getObjValD "name" == Json.str "bc")
    s.eq "shown on a document" (statusOf r, bc.map (·.getObjValD "reusable"),
      bc.map (·.getObjValD "title")) (200, some (Json.str "bahncard"), some (Json.str "BahnCard"))
    let _ ← call mail .put "documents/mine" body
    s.eq "not on another agent's" (statusOf (← call mail .put "documents/mine/files/bc"
      "{\"reusable\": \"bahncard\"}" (type := "application/json"))) 404
    let r ← call owner .get s!"upcoming/{id}/files/bc"
    s.eq "the owner opens it" (statusOf r, r.file.map (·.1), r.file.map (·.2.toList))
      (200, some "image/png", some png.toList)
    let r ← call travel .delete "files/bahncard"
    s.eq "deleted" (statusOf r) 200
    s.eq "and gone from the document" (statusOf (← call owner .get s!"upcoming/{id}/files/bc")) 404
    s.eq "and from the agent's" (statusOf (← call travel .get "files/bahncard")) 404
    s.eq "a file body is a file's"
      (Server.bodyLimit ["files", "x"], Server.bodyLimit ["documents", "x", "files", "y"])
      (maxFileBytes, maxFileBytes)

/-! ## Push messages: the cryptography, against the RFCs' examples -/

/-- Back from kleis's approval page: the approval found by kleis's id, which is its external id
    under an asker that lists approvals, and by no one else. -/
def approvalApi (s : Suite) : IO Unit := do
  IO.println "approvals by kleis's id, by the API"
  withTempDb fun conn => do
    let config : Config :=
      { ownerTokenHash := some (Crypto.sha256Hex "owner")
        publicOrigin := some "https://krisis.example.org"
        askers := #[{ name := "ops", tokenHash := Crypto.sha256Hex "o" },
                    { name := "kleis", tokenHash := Crypto.sha256Hex "k"
                      approvalOrigin := some "https://approvals.example.org" }] }
    let ctx : Server.AppContext := { config, db := ← Std.Mutex.new conn
                                     endpoints := ← Std.Mutex.new none }
    let ops := Server.Principal.asker config.askers[0]!
    let kleis := Server.Principal.asker config.askers[1]!
    let owner := Server.Principal.owner false
    let call (p : Server.Principal) (method : Std.Http.Method) (path : String) :=
      Server.runApi ctx p { method, segments := (path.splitOn "/").filter (!·.isEmpty), body := ""
                            bytes := .empty, header := fun _ => none }
    let str (r : Server.ApiResponse) (k : String) : String :=
      ((r.body.getObjVal? k).toOption.bind (·.getStr?.toOption)).getD ""
    let now ← nowSeconds
    let d ← askOk conn "kleis" "ab12" approval now
    let _ ← askOk conn "ops" "q1" question now
    let r ← call owner .get "approvals/ab12"
    s.eq "found by kleis's id" (statusOf r, str r "id", str r "status") (200, d.id, "open")
    s.eq "with its way back"
      (str r "decide_link") s!"https://approvals.example.org/approve/00ff?return=\
        https%3A%2F%2Fkrisis.example.org%2F%3Fdecision%3D{d.id}"
    let _ ← Db.apply conn d.id .resolve (now + 1)
    let r ← call owner .get "approvals/ab12"
    s.eq "and what became of it" (str r "status") "resolved"
    s.eq "a question is no approval" (statusOf (← call owner .get "approvals/q1")) 404
    s.eq "nor is an id nobody used" (statusOf (← call owner .get "approvals/ff00")) 404
    s.eq "nor a malformed one" (statusOf (← call owner .get "approvals/a%20b")) 400
    s.eq "an asker does not read it" (statusOf (← call kleis .get "approvals/ab12")) 403
    s.eq "nor does another" (statusOf (← call ops .get "approvals/ab12")) 403

def b64 (s : String) : ByteArray := (Encoding.unbase64url s).getD .empty
def hex (b : ByteArray) : String := Crypto.toHex b

def crypto (s : Suite) : IO Unit := do
  IO.println "cryptography"
  s.eq "HMAC-SHA-256, RFC 4231 case 1"
    (hex (Crypto.hmacSha256 (ByteArray.mk (Array.replicate 20 0x0b)) "Hi There".toUTF8))
    "b0344c61d8db38535ca8afceaf0bf12b881dc200c9833da726e9376c2e32cff7"
  s.eq "HMAC-SHA-256, RFC 4231 case 2"
    (hex (Crypto.hmacSha256 "Jefe".toUTF8 "what do ya want for nothing?".toUTF8))
    "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
  s.eq "HMAC-SHA-256 with a key longer than a block, RFC 4231 case 6"
    (hex (Crypto.hmacSha256 (ByteArray.mk (Array.replicate 131 0xaa))
      "Test Using Larger Than Block-Size Key - Hash Key First".toUTF8))
    "60e431591ee0b67f0d8a26aacbf5b77f8e0bc6213728c5140546040f0ee37f54"
  let prk := Crypto.hkdfExtract (Crypto.unhex "000102030405060708090a0b0c")
    (ByteArray.mk (Array.replicate 22 0x0b))
  s.eq "HKDF-Extract, RFC 5869 A.1" (hex prk)
    "077709362c2e32df0ddc3f0dc47bba6390b6c73bb50f9c3122ec844ad7c2b3e5"
  s.eq "HKDF-Expand, RFC 5869 A.1" (hex (Crypto.hkdfExpand prk (Crypto.unhex "f0f1f2f3f4f5f6f7f8f9") 42))
    ("3cb25f25faacd57a90434f64d0362f2a2d2d0a90cf1a5a4c5db02d56ecc4c5bf" ++ "34007208d5b887185865")
  s.eq "AES-128, FIPS 197 C.1" (hex ((Aes.Key.ofBytes (Crypto.unhex "000102030405060708090a0b0c0d0e0f")).encryptBlock
    (Crypto.unhex "00112233445566778899aabbccddeeff"))) "69c4e0d86a7b0430d8cdb78070b4c55a"
  s.eq "AES-GCM, McGrew-Viega case 2" (hex (Aes.gcmEncrypt (ByteArray.mk (Array.replicate 16 0))
    (ByteArray.mk (Array.replicate 12 0)) (ByteArray.mk (Array.replicate 16 0))))
    "0388dace60b6a392f328c2b971b2fe78ab6e47d42cec13bdf53a67b21257bddf"
  let k4 := Crypto.unhex "feffe9928665731c6d6a8f9467308308"
  let iv4 := Crypto.unhex "cafebabefacedbaddecaf888"
  let p4 := Crypto.unhex ("d9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a72" ++
    "1c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39")
  let a4 := Crypto.unhex "feedfacedeadbeeffeedfacedeadbeefabaddad2"
  let c4 := Aes.gcmEncrypt k4 iv4 p4 a4
  s.eq "AES-GCM with additional data, McGrew-Viega case 4" (hex c4)
    ("42831ec2217774244b7221b784d0d49ce3aa212f2c02a4e035c17e2329aca12e" ++
     "21d514b25466931c7d8f6a5aac84aa051ba30b396a0aac973d58e091" ++
     "5bc94fbc3221a5db94fae95ae7121a47")
  s.check "and back" ((Aes.gcmDecrypt k4 iv4 c4 a4).map (·.toList) == some p4.toList)
  s.check "not if a byte changed" (Aes.gcmDecrypt k4 iv4 (c4.set! 3 (c4[3]! ^^^ 1)) a4).isNone
  -- RFC 8188 §3.1: one record, no key id.
  let salt := b64 "I1BsxtFttlv3u_Oo94xnmw"
  let prk := Crypto.hkdfExtract salt (b64 "yqdlZ-tYemfogSmv7Ws5PQ")
  let cek := Crypto.hkdfExpand prk ("Content-Encoding: aes128gcm".toUTF8.push 0) 16
  let nonce := Crypto.hkdfExpand prk ("Content-Encoding: nonce".toUTF8.push 0) 12
  let body := salt ++ ByteArray.mk #[0, 0, 0x10, 0, 0] ++
    Aes.gcmEncrypt cek nonce ("I am the walrus".toUTF8.push 2)
  s.eq "aes128gcm, RFC 8188 §3.1" (Encoding.base64url body)
    "I1BsxtFttlv3u_Oo94xnmwAAEAAA-NAVub2qFgBEuQKRapoZu-IxkIva3MEB1PD-ly8Thjg"

  -- RFC 6979 A.2.5: P-256, SHA-256.
  let d := P256.ofBytes (Crypto.unhex "C9AFA9D845BA75166B5C215767B1D6934E50C3DB36E89B127B8A622B120F6721")
  let pub := P256.publicKey d
  s.eq "a P-256 public key, RFC 6979 A.2.5" (pub.map fun (x, y) => (hex (P256.toBytes x), hex (P256.toBytes y)))
    (some ("60fed4ba255a9d31c961eb74c6356d68c049b8923b61fa6ce669622e60f29fb6",
           "7903fe1008b8bc99a41ae9e95628bc64f2f1b20c2d7e9f5177a3c294d4462299"))
  let sig := P256.sign d "sample".toUTF8
  s.eq "a deterministic ECDSA signature, RFC 6979 A.2.5" (hex sig)
    ("efd48b2aacb6a8fd1140dd9cd45e81d69d2c877b56aaf991c34d0ea84eaf3716" ++
     "f7cb1c942d657c41d436c7a1b6e29f65f3e900dbb9aff4064dc4ab2f843acda8")
  s.eq "and of another message" (hex (P256.sign d "test".toUTF8))
    ("f1abb023518351cd71d881567b1ea663ed3efcf6c5132b354f28d3b0b7d38367" ++
     "019f4113742a2b14bd25926b49c649155f267e60d3814b4c0cc84250e46f0083")
  s.check "it verifies" (pub.any (P256.verify · "sample".toUTF8 sig))
  s.check "not for another message" (!pub.any (P256.verify · "sampel".toUTF8 sig))
  s.check "a point off the curve is refused"
    (P256.decodePoint (ByteArray.mk #[4] ++ ByteArray.mk (Array.replicate 64 1))).isNone

def webPush (s : Suite) : IO Unit := do
  IO.println "web push"
  -- RFC 8291 §5 and appendix A.
  let sub : WebPush.Subscription :=
    { endpoint := "https://push.example.net/push/JzLQ3raZJfFBR0aqvOMsLrt54w4rJUsV"
      p256dh := b64 ("BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcx" ++
        "aOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4")
      auth := b64 "BTBZMqHH6r4Tts7J_aSIgg" }
  let asPrivate := P256.ofBytes (b64 "yfWPiYE-n46HLnH0KqZOF1fJJU3MYrct3AELtAQ-oRw")
  let uaPrivate := P256.ofBytes (b64 "q1dXpw3UpT5VOmu_cf_v6ih07Aems3njxI-JWgLcM94")
  let salt := b64 "DGv6ra1nlYgDCS1FRnbzlw"
  let asPublic := (P256.publicKey asPrivate).map P256.encodePoint
  s.eq "the sender's public key" (asPublic.map Encoding.base64url)
    (some ("BP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27mlmlMoZIIg" ++
      "Dll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A8"))
  let secret := (P256.decodePoint sub.p256dh).bind (P256.ecdh asPrivate)
  s.eq "the shared secret" (secret.map Encoding.base64url)
    (some "kyrL1jIIOHEzg3sM2ZWRHDRB62YACZhhSlknJ672kSs")
  s.eq "the same from the other side" ((asPublic.bind P256.decodePoint).bind (P256.ecdh uaPrivate)
    |>.map Encoding.base64url) (some "kyrL1jIIOHEzg3sM2ZWRHDRB62YACZhhSlknJ672kSs")
  let (cek, nonce) := WebPush.deriveKeys (secret.getD .empty) sub.auth sub.p256dh
    (asPublic.getD .empty) salt
  s.eq "the content encryption key and nonce" (Encoding.base64url cek, Encoding.base64url nonce)
    ("oIhVW04MRdy2XN9CiKLxTg", "4h_95klXJ5E_qnoN")
  let body := WebPush.encrypt sub asPrivate salt "When I grow up, I want to be a watermelon".toUTF8
  s.eq "the push message, RFC 8291 §5" (body.toOption.map Encoding.base64url)
    (some ("DGv6ra1nlYgDCS1FRnbzlwAAEABBBP4z9KsN6nGRTbVYI_c7VJSPQTBtkgcy27ml" ++
      "mlMoZIIgDll6e3vCYLocInmYWAmS6TlzAC8wEqKK6PBru3jl7A_yl95bQpu6cVPT" ++
      "pK4Mqgkf1CXztLVBSt2Ks3oZwbuwXPXLWyouBWLVWGNWQexSgSxsj_Qulcy4a-fN"))
  -- The device's side: decrypt what was sent, padding and all.
  let padded := WebPush.encrypt sub asPrivate salt "hello".toUTF8 (WebPush.padFor 5)
  let opened := padded.toOption.bind fun b =>
    Aes.gcmDecrypt cek nonce (b.extract 86 b.size)
  s.eq "padded to a block, and the device reads it" (padded.toOption.map (·.size),
    opened.map fun o => (o.extract 0 6).toList)
    (some (86 + WebPush.padBlock + 16), some ("hello".toUTF8.push 2).toList)
  s.check "a subscription's key must be a point"
    (WebPush.encrypt { sub with p256dh := ByteArray.mk (Array.replicate 65 4) } asPrivate salt
      .empty matches .error _)
  s.check "nothing longer than one record"
    (WebPush.encrypt sub asPrivate salt (ByteArray.mk (Array.replicate 4000 0)) matches .error _)

  -- VAPID, RFC 8292.
  let key := P256.ofBytes (Crypto.unhex "C9AFA9D845BA75166B5C215767B1D6934E50C3DB36E89B127B8A622B120F6721")
  let token := WebPush.vapidToken key "https://push.example.net" "mailto:push@example.com" 1453523768
  let parts := token.splitOn "."
  let json (p : String) := (Encoding.unbase64url p).bind (String.fromUTF8? ·) |>.map
    (Json.parse · |>.toOption) |>.join
  s.eq "a VAPID token's header" ((json (parts.getD 0 "")).map (·.compress))
    (some "{\"alg\":\"ES256\",\"typ\":\"JWT\"}")
  s.eq "its claims" ((json (parts.getD 1 "")).map (·.compress))
    (some "{\"aud\":\"https://push.example.net\",\"exp\":1453523768,\"sub\":\"mailto:push@example.com\"}")
  s.check "its signature, by the key" ((P256.publicKey key).any fun q => P256.verify q
    s!"{parts.getD 0 ""}.{parts.getD 1 ""}".toUTF8 (b64 (parts.getD 2 "")))
  let pub := (P256.publicKey key).map P256.encodePoint |>.getD .empty
  s.check "the Authorization header" ((WebPush.vapidAuthorization key pub "https://push.example.net"
    "mailto:push@example.com" 1453523768).startsWith s!"vapid t={token}, k=")
  s.eq "the audience of an endpoint" (WebPush.audienceOf "https://fcm.googleapis.com/fcm/send/abc:x")
    (some "https://fcm.googleapis.com")
  s.eq "with a port" (WebPush.audienceOf "https://push.example.net:8443/p?x") (some "https://push.example.net:8443")
  s.eq "not over http" (WebPush.audienceOf "http://push.example.net/p") none
  s.eq "no user part" (WebPush.audienceOf "https://a@evil.example/p") none
  s.check "Apple's push service is allowed" (WebPush.defaultHosts.any
    (WebPush.hostMatches · "web.push.apple.com"))
  s.check "not a lookalike" (!WebPush.defaultHosts.any (WebPush.hostMatches · "push.apple.com.evil.example"))
  s.check "nor a host of the same ending" (!WebPush.hostMatches "*.push.apple.com" "evilpush.apple.com")
  s.check "hosts regardless of case" (WebPush.hostMatches "FCM.googleapis.com" "fcm.googleapis.com" &&
    WebPush.hostMatches "*.Push.Apple.com" "WEB.push.apple.com")
  let sender : PushOut.Sender := { key := 1, publicKey := .empty, subject := "mailto:a@b" }
  s.check "an endpoint at a push service" (sender.allows "https://fcm.googleapis.com/fcm/send/a:b" &&
    sender.allows "https://fcm.googleapis.com:443/fcm/send/a")
  s.check "on no other port" (!sender.allows "https://fcm.googleapis.com:8443/fcm/send/a" &&
    !sender.allows "https://fcm.googleapis.com:/fcm/send/a")
  s.check "nothing curl would expand into many requests"
    (!sender.allows "https://fcm.googleapis.com/fcm/send/{a,b}" &&
     !sender.allows "https://fcm.googleapis.com/fcm/send/[1-100000]")
  s.check "a host that is a plain DNS name"
    (!sender.allows "https://evil.example\\.web.push.apple.com/p" &&
     !sender.allows "https://evil.example%2f.web.push.apple.com/p" &&
     !sender.allows "https://evil.example!.web.push.apple.com/p" &&
     sender.allows "https://web.push.apple.com/p")
  s.eq "only the host of a URL in the log"
    (Curl.hostOf "https://fcm.googleapis.com/fcm/send/secret?x", Curl.hostOf "nothing")
    ("fcm.googleapis.com", "nothing")
  s.check "a key file for the owner alone" (!PushOut.readableByOthers "600\n" &&
    !PushOut.readableByOthers "400" && !PushOut.readableByOthers "")
  s.check "or not" (PushOut.readableByOthers "640" && PushOut.readableByOthers "604" &&
    PushOut.readableByOthers "100644")

  -- Key files.
  let pem := "-----BEGIN EC PRIVATE KEY-----
MHcCAQEEIFzGXXaldssA6xdLaw3KxxkPPq4LcYivXqzXWTTDr2q+oAoGCCqGSM49
AwEHoUQDQgAEudu6C2CdtGuSuHl/i0lUcAkrGC5593kuEkDKV0Vriqj+ikEGj4Ur
XDVeklzrmX7Sv3YlxHR9WMwI9h5NsUjKBw==
-----END EC PRIVATE KEY-----
"
  s.eq "a key from openssl's PEM, and its public key"
    ((WebPush.parsePrivateKey pem).toOption.bind P256.publicKey |>.map (Encoding.base64url ∘ P256.encodePoint))
    (some ("BLnbugtgnbRrkrh5f4tJVHAJKxguefd5LhJAyldFa4qo_opBBo-FK1w1XpJc65l-" ++
      "0r92JcR0fVjMCPYeTbFIygc"))
  s.eq "a key in base64url" (WebPush.parsePrivateKey "yfWPiYE-n46HLnH0KqZOF1fJJU3MYrct3AELtAQ-oRw\n"
    |>.toOption) (some asPrivate)
  let pkcs8 := "-----BEGIN PRIVATE KEY-----
MIGHAgEAMBMGByqGSM49AgEGCCqGSM49AwEHBG0wawIBAQQgQ8mj+p5J2XZ/ei4T
R4NPigmeA3EUZqp6uixeFmOrohOhRANCAAQmvMQckhoFoBwkBhjxYGI0dS+KGGOl
4tg9aj1VXcn5NakHsZFIfxzK0tvNn02QZY7w6eQn0vA9Eap2CoLjPYVR
-----END PRIVATE KEY-----
"
  s.eq "a key in PKCS #8" ((WebPush.parsePrivateKey pkcs8).toOption.bind P256.publicKey
    |>.map (Encoding.base64url ∘ P256.encodePoint))
    (some ("BCa8xBySGgWgHCQGGPFgYjR1L4oYY6Xi2D1qPVVdyfk1qQexkUh_HMrS282fTZBljvDp5CfS8D0RqnYKguM9hVE"))
  let k1 := "-----BEGIN EC PRIVATE KEY-----
MHQCAQEEIMWqWLkCwWz6OEBNjsJe76SDs93X6He0ftAFMHsn0TLkoAcGBSuBBAAK
oUQDQgAEMKSpSNIuGraoyyccTwbcJb8U8HMSEgrt0WylVey7WzauLkvE+Cn4OGeD
DnfuJCprXfPtcybILMlIaLTpt3Kqkg==
-----END EC PRIVATE KEY-----
"
  s.check "not a key on another curve" (WebPush.parsePrivateKey k1 matches .error _)
  s.check "not a key" (WebPush.parsePrivateKey "abc" matches .error _)
  s.check "not zero" (WebPush.parsePrivateKey (Encoding.base64url (ByteArray.mk (Array.replicate 32 0)))
    matches .error _)

/-! ## Notifications: when the owner hears of what -/

/-- 2026-12-21 00:00 UTC, a Monday. -/
def monday : Int := 1798156800

def hm (h m : Nat) : Int := monday + h * 3600 + m * 60

def berlin : Notify.Zone := .fixed 3600

def urgentQuestion : Asked := { question with urgency := .urgent }

def decisionAt (id source : String) (a : Asked) (t : Int) : Decision :=
  { id, source, externalId := id, asked := a, revision := 1, status := .open, askedAt := t
    updatedAt := t }

def docAt (id : String) (p : Pushed) (t : Int) : Document :=
  { id, source := "travel", externalId := id, pushed := p, revision := 1, status := .active
    pushedAt := t, updatedAt := t }

def policy (s : Suite) : IO Unit := do
  IO.println "notification policy"
  let quiet : Notify.Settings := { quiet := some (22 * 60, 7 * 60), timeZone := "Europe/Berlin" }
  let z := Notify.Zone.utc
  -- In UTC for these: 22:00 to 07:00.
  let at23 := hm 23 0
  let q := Notify.decisionNotice (decisionAt "q" "ops" question at23) at23
  s.eq "a question at once" ({ : Notify.Settings }.deliverAt z q at23) (some (at23, false))
  s.eq "in quiet hours: at their end" (quiet.deliverAt z q at23) (some (hm 31 0, false))
  let u := Notify.decisionNotice (decisionAt "u" "ops" urgentQuestion at23) at23
  s.eq "an urgent one: at once, quiet hours or not" (quiet.deliverAt z u at23) (some (at23, false))
  let digest : Notify.Settings := { modes := [(.question, .digest)], digestAt := #[9 * 60, 18 * 60] }
  let at10 := hm 10 0
  let q10 := { q with dueAt := at10 }
  s.eq "in the digest: at the next digest time" (digest.deliverAt z q10 at10) (some (hm 18 0, true))
  s.eq "the morning's, after the evening's" (digest.deliverAt z q10 (hm 19 0)) (some (hm 33 0, true))
  s.eq "an urgent one does not wait for the digest"
    (digest.deliverAt z { u with dueAt := at10 } at10) (some (at10, false))
  -- No more than three urgent ones an hour from a source, and none from a source refused.
  let us := (List.range 5).toArray.map fun i =>
    Notify.decisionNotice (decisionAt s!"u{i}" (if i == 4 then "mail" else "ops") urgentQuestion at23) at23
  s.eq "three urgent an hour from a source; the next as any other"
    (({ : Notify.Settings }.admitUrgent #[] us).map (·.urgent)) #[true, true, true, false, true]
  s.eq "counting those already told within the hour"
    (({ : Notify.Settings }.admitUrgent #["ops", "ops"] us).map (·.urgent))
    #[true, false, false, false, true]
  let refused : Notify.Settings := { quiet := some (22 * 60, 7 * 60), refuseUrgent := #["ops"] }
  s.eq "a source the owner refused urgency"
    ((refused.admitUrgent #[] us).map (·.urgent)) #[false, false, false, false, true]
  s.eq "waits for the end of the quiet hours"
    (quiet.deliverAt z (refused.admitUrgent #[] #[u])[0]! at23) (some (hm 31 0, false))
  let quietDigest := { digest with quiet := some (17 * 60, 8 * 60) }
  s.eq "a digest time in quiet hours is skipped" (quietDigest.deliverAt z q10 at10)
    (some (hm 33 0, true))
  let muted : Notify.Settings := { sources := #[{ source := "ops", mode := .muted }] }
  s.eq "a muted source: never" (muted.deliverAt z q at23) none
  s.eq "not even urgent" (muted.deliverAt z u at23) none
  s.eq "another source is heard" (muted.deliverAt z { q with source := "mail" } at23)
    (some (at23, false))
  let byKind : Notify.Settings := { sources := #[{ source := "ops", mode := .muted },
    { source := "ops", topic := some .approval, mode := .immediate }] }
  s.eq "a source's rule for a kind before its rule for all"
    (byKind.modeFor "ops" .approval, byKind.modeFor "ops" .question) (.immediate, .muted)

  -- Quiet hours and digests in the owner's time zone, summer time included.
  let cet := Notify.Zone.fixed 3600
  s.check "22:30 in Berlin is quiet" (quiet.quietAt cet (hm 21 30))
  s.check "22:30 UTC is not 22:00 in Berlin, but 23:30" (quiet.quietAt cet (hm 22 30))
  s.check "06:30 UTC is 07:30 in Berlin: not quiet" (!quiet.quietAt cet (hm 6 30))
  s.eq "quiet hours end at 07:00 Berlin, 06:00 UTC" (quiet.quietEnd cet (hm 23 0)) (hm 30 0)
  -- Summer time begins at 01:00 UTC on this Monday: from then on, UTC+2.
  let dst : Notify.Zone := ⟨fun t => if t < hm 1 0 then 3600 else 7200⟩
  s.eq "the end of the quiet hours across a change to summer time"
    (quiet.quietEnd dst (hm 0 0) - hm 0 0) (5 * 3600)
  s.eq "a digest at 09:00 local, in summer time"
    ({ digest with timeZone := "x" }.nextDigest dst (hm 2 0)) (hm 7 0)
  s.eq "the clock" (dst.clock (hm 12 5)) "14:05"

  -- Documents: reminders before they are needed, and the day's pin.
  let train := { ticket with starts := hm 8 0, ends := some (hm 12 0), remind := #[] }
  let d := docAt "d" train (monday - 86400)
  let plain : Notify.Settings := { pinToday := false }
  s.eq "no reminder before its time" (plain.documentNotices z d (hm 6 0)).size 0
  s.eq "the kind's reminder: a ticket an hour before"
    ((plain.documentNotices z d (hm 7 0)).map (·.key)) #[s!"remind:d:{hm 8 0}:3600"]
  let own := docAt "d" { train with remind := #[600, 7200] } (monday - 86400)
  s.eq "its own lead times, if it says"
    ((plain.documentNotices z own (hm 7 55)).map (·.key))
    #[s!"remind:d:{hm 8 0}:600", s!"remind:d:{hm 8 0}:7200"]
  s.eq "no reminder once it started" (plain.documentNotices z d (hm 8 30)).size 0
  let pinned : Notify.Settings := { morning := 7 * 60 }
  s.eq "pinned in the morning of its day, or at its start"
    (pinned.pinAt z (hm 8 0), pinned.pinAt z (hm 6 0)) (hm 7 0, hm 6 0)
  s.eq "a pin and its reminder at 07:00"
    ((pinned.documentNotices z d (hm 7 0)).map (·.key))
    #[s!"remind:d:{hm 8 0}:3600", s!"pin:d:{hm 8 0}"]
  s.eq "the pin stays due until it is past" ((pinned.documentNotices z d (hm 11 0)).map (·.key))
    #[s!"pin:d:{hm 8 0}"]
  s.eq "nothing once it is past" (pinned.documentNotices z d (hm 12 0)).size 0
  -- A 05:30 train with quiet hours until 07:00: its reminder cannot wait for their end.
  let early := docAt "e" { train with starts := hm 5 30 } (monday - 86400)
  let r := (plain.documentNotices z early (hm 4 30))[0]!
  s.eq "a reminder in quiet hours: at their end if that is soon enough"
    (quiet.deliverAt z { r with deadline := some (hm 9 0) } (hm 4 30)) (some (hm 7 0, false))
  s.eq "else when it is due" (quiet.deliverAt z r (hm 4 30)) (some (hm 4 30, false))

  -- Messages.
  let now := hm 7 0
  let m := Notify.ofDecision (decisionAt "q" "ops" question now) now
  s.eq "a question's notification" (m.tag, m.title, m.url, m.answer)
    ("decision:q", "Restart the backup job?", "/#decision=q", some ("q", 1, #["yes", "no"]))
  s.check "answered from its buttons, and not urgent" (!m.urgent && !m.requireInteraction)
  let mu := Notify.ofDecision (decisionAt "u" "ops" urgentQuestion now) now
  s.check "an urgent one wakes the device and stays" (mu.urgent && mu.requireInteraction)
  let many := { question with options := #["a", "b", "c", "d"] }
  s.eq "no buttons for four options" (Notify.ofDecision (decisionAt "q" "ops" many now) now).answer none
  let ma := Notify.ofDecision (decisionAt "a" "gate" approval now) now
  s.eq "an approval names where it is decided" (ma.body, ma.answer)
    ("approval · gate: decided at approvals.example.org", none)
  let md := pinned.ofDocument z d now false
  s.eq "a ticket's reminder" (md.tag, md.title, md.body, md.requireInteraction, md.hideAt)
    ("document:d", "ICE 597 Bonn → München", "08:00 (in 1 h) · Bonn Hbf, platform 3", true,
     some (hm 12 0))
  let tomorrow := plain.ofDocument z d (hm 8 0 - 86400) false
  s.eq "the day before, not pinned" (tomorrow.body, tomorrow.requireInteraction)
    ("tomorrow 08:00 (in 24 h) · Bonn Hbf, platform 3", false)
  let mp := pinned.ofDocument z d (hm 9 0) true
  s.eq "the pin, once it started: quiet" (mp.body, mp.silent, mp.renotify)
    ("now, until 12:00 · Bonn Hbf, platform 3", true, false)
  let long := { m with body := String.ofList (List.replicate 5000 'x') }
  s.check "a long message is shortened to fit" ((long.encode WebPush.maxPlaintext).size ≤
    WebPush.maxPlaintext)
  let wide := { m with title := String.ofList (List.replicate 2000 '€') }
  s.check "however it is made up" ((wide.encode WebPush.maxPlaintext).size ≤ WebPush.maxPlaintext)

  -- Grouping a round.
  let dn (k : String) (digest : Bool) (due : Notify.Due) : Notify.DueNotice :=
    { key := k, digest, due, urgent := match due with
      | .decision d => d.asked.urgency == .urgent
      | _ => false }
  let qs := (List.range 5).toArray.map fun i =>
    dn s!"decision:{i}" false (.decision (decisionAt s!"{i}" "ops" question now))
  let plan := pinned.plan z now (qs.extract 0 2)
  s.eq "two decisions: one notification each" (plan.map (·.2)) #[#["decision:0"], #["decision:1"]]
  let plan := pinned.plan z now (qs.push (dn "decision:u" false
    (.decision (decisionAt "u" "ops" urgentQuestion now))))
  s.eq "a burst: urgent alone, the rest as one"
    (plan.map (·.1.tag)) #["decision:u", "digest"]
  s.eq "the burst delivers them all" (plan[1]!.2.size) 5
  let urgents := (List.range 4).toArray.map fun i =>
    dn s!"decision:u{i}" false (.decision (decisionAt s!"u{i}" s!"agent{i}" urgentQuestion now))
  let plan := pinned.plan z now urgents
  s.eq "a burst of urgent ones: one urgent message"
    (plan.map fun (m, ks) => (m.tag, m.title, m.urgent, m.requireInteraction, ks.size))
    #[("urgent", "4 urgent decisions", true, true, 4)]
  s.eq "three urgent ones: one each" (pinned.plan z now (urgents.extract 0 3)).size 3
  let plan := pinned.plan z now #[{ dn "decision:u" false
    (.decision (decisionAt "u" "ops" urgentQuestion now)) with urgent := false }]
  s.eq "urgent, but not let be: an ordinary notification"
    (plan.map fun (m, _) => (m.urgent, m.requireInteraction)) #[(false, false)]
  let plan := pinned.plan z now #[dn "remind:d" false (.document d false),
    dn "pin:d" false (.document d true)]
  s.eq "a document once, as its reminder" (plan.map fun (m, ks) => (m.silent, ks.size)) #[(false, 2)]
  let plan := pinned.plan z now #[dn "decision:0" true (.decision (decisionAt "0" "ops" question now)),
    dn "decision:1" true (.decision (decisionAt "1" "ops" question now))]
  s.eq "the digest" (plan.map fun (m, ks) => (m.tag, m.title, ks.size)) #[("digest", "2 things for you", 2)]

  -- Settings as JSON.
  let custom : Notify.Settings :=
    { modes := [(.question, .digest), (.approval, .immediate), (.document, .muted)]
      sources := #[{ source := "ops", topic := some .question, mode := .muted }]
      digestAt := #[8 * 60, 20 * 60 + 30], quiet := some (22 * 60, 6 * 60 + 15)
      timeZone := "Europe/Berlin", pinToday := false, morning := 6 * 60
      refuseUrgent := #["ops"] }
  s.check "settings, and back" ((Notify.Settings.ofJson custom.toJson).toOption == some custom)
  s.check "the defaults from nothing" ((Notify.Settings.ofJson (Json.mkObj [])).toOption == some {})
  let bad (k : String) (v : Json) := Notify.Settings.ofJson (Json.mkObj [(k, v)]) matches .error _
  s.check "a time is HH:MM" (bad "digest_at" (toJson #["9"]) && bad "morning" "25:00")
  s.check "a mode is one of three" (bad "kinds" (Json.mkObj [("question", "loudly")]))
  s.check "no way out of the time zone database" (bad "time_zone" "../../etc/passwd" &&
    bad "time_zone" "/etc/localtime")
  s.check "sources refused urgency are named" (bad "refuse_urgent" (toJson #[""]))
  s.check "lead times within 30 days" (bad "lead_minutes" (Json.mkObj [("ticket", (50000 : Nat))]))
  s.check "an urgency" ((Asked.ofJson (Json.mkObj [("kind", "question"), ("title", "x"),
    ("urgency", "urgent")])).toOption.map (·.urgency) == some .urgent)
  s.check "or none" ((Asked.ofJson (Json.mkObj [("kind", "question"), ("title", "x")])).toOption.map
    (·.urgency) == some .normal)
  s.check "but not any" (Asked.ofJson (Json.mkObj [("kind", "question"), ("title", "x"),
    ("urgency", "now!")]) matches .error _)

/-- The notifier's rounds against a database, with a stand-in for the push services. -/
def notifierRounds (s : Suite) : IO Unit := do
  IO.println "notifier"
  withTempDb fun conn => do
    let db ← Std.Mutex.new conn
    let sent ← IO.mkRef (#[] : Array Notify.Message)
    let round (now : Int) (delivered : Bool := true) : IO (Array String) := do
      sent.set #[]
      Notifier.tick db (fun m => do sent.modify (·.push m); pure delivered) now
      return (← sent.get).map (·.tag)
    Db.setNotificationSettings conn { quiet := some (22 * 60, 7 * 60), pinToday := false }
    let night := hm 23 0
    let q ← askOk conn "ops" "q1" question night
    let u ← askOk conn "ops" "u1" urgentQuestion night
    s.eq "at night, only the urgent question" (← round night) #[s!"decision:{u.id}"]
    s.eq "and only once" (← round (night + 30)) #[]
    s.eq "the other when the quiet hours end" (← round (hm 31 0)) #[s!"decision:{q.id}"]
    let train := { ticket with starts := hm 33 0, ends := some (hm 35 0), remind := #[] }
    let d ← pushOk conn "travel" "train" train (hm 31 0)
    s.eq "a document: nothing yet" (← round (hm 31 1)) #[]
    s.eq "its reminder an hour before" (← round (hm 32 0)) #[s!"document:{d.id}"]
    s.eq "moved: reminded again, of its new time" (← do
      let _ ← pushOk conn "travel" "train" { train with starts := hm 34 0 } (hm 32 1)
      round (hm 33 0)) #[s!"document:{d.id}"]
    -- What closes before it goes out is not told of.
    Db.setNotificationSettings conn
      { modes := [(.question, .digest)], digestAt := #[18 * 60], pinToday := false }
    let later ← askOk conn "ops" "q2" question (hm 34 0)
    s.eq "held for the digest" (← round (hm 34 0)) #[]
    let _ ← Db.apply conn later.id .answer (hm 35 0) (some "yes") (some 1)
    s.eq "answered before it: not told" (← round (hm 42 0)) #[]
    -- A message that reaches no device is tried again, for an hour.
    let v ← askOk conn "ops" "u2" urgentQuestion (hm 43 0)
    s.eq "not delivered" (← round (hm 43 0) (delivered := false)) #[s!"decision:{v.id}"]
    s.eq "tried again" (← round (hm 43 1) (delivered := false)) #[s!"decision:{v.id}"]
    s.eq "until an hour has passed" (← round (hm 44 1) (delivered := false)) #[s!"decision:{v.id}"]
    s.eq "then given up" (← round (hm 44 2)) #[]
    -- An agent that asks urgently, again and again.
    Db.setNotificationSettings conn { quiet := some (22 * 60, 7 * 60), pinToday := false }
    let night := hm 47 0
    let mut floods := #[]
    let mut told := #[]
    for i in [0:4] do
      floods := floods.push (← askOk conn "flood" s!"f{i}" urgentQuestion (night + i * 60))
      told := told ++ (← round (night + i * 60))
    s.eq "three urgent within the hour" told (floods.extract 0 3 |>.map (s!"decision:{·.id}"))
    let f4 ← askOk conn "flood" "f4" urgentQuestion (night + 3600 + 60)
    s.eq "an hour on, urgent again" (← round (night + 3600 + 60)) #[s!"decision:{f4.id}"]
    s.eq "the fourth waited for the morning" (← round (hm 55 0)) #[s!"decision:{floods[3]!.id}"]
    Db.setNotificationSettings conn
      { modes := [(.question, .digest)], digestAt := #[18 * 60], pinToday := false }
    let _ ← askOk conn "ops" "q3" question (hm 58 0)
    let _ ← askOk conn "ops" "q4" question (hm 58 0)
    s.eq "two held for the digest" (← round (hm 58 0)) #[]
    s.eq "come in it together" (← round (hm 66 0)) #["digest"]

/-- The owner's notification API, short of the socket. -/
def notificationApi (s : Suite) : IO Unit := do
  IO.println "notifications, by the API"
  withTempDb fun conn => do
    let key := P256.ofBytes (b64 "yfWPiYE-n46HLnH0KqZOF1fJJU3MYrct3AELtAQ-oRw")
    let pub := P256.encodePoint ((P256.publicKey key).getD (0, 0))
    let config : Config :=
      { ownerTokenHash := some (Crypto.sha256Hex "owner")
        askers := #[{ name := "travel", tokenHash := Crypto.sha256Hex "t" }] }
    let ctx : Server.AppContext := { config, db := ← Std.Mutex.new conn
                                     endpoints := ← Std.Mutex.new none
                                     push := some { key, publicKey := pub, subject := "mailto:a@b" } }
    let owner := Server.Principal.owner false
    let call (p : Server.Principal) (method : Std.Http.Method) (path : String)
        (body : String := "") :=
      Server.runApi ctx p { method, segments := (path.splitOn "/").filter (!·.isEmpty), body
                            header := fun _ => none }
    let json (r : Server.ApiResponse) (k : String) : Json := (r.body.getObjVal? k).toOption.getD .null
    let r ← call owner .get "notifications"
    s.eq "the key a device subscribes with" (statusOf r, json r "push", json r "public_key")
      (200, Json.bool true, Json.str (Encoding.base64url pub))
    s.eq "and the sources to set apart" (json r "sources") (toJson #["travel"])
    s.eq "an asker is not notified"
      (statusOf (← call (.asker config.askers[0]!) .get "notifications")) 403
    let uaKey := "BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcx" ++
      "aOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4"
    let device (endpoint : String) (p256dh : String := uaKey) :=
      (Json.mkObj [("endpoint", endpoint), ("label", "Pixel, Chrome"),
        ("keys", Json.mkObj [("p256dh", p256dh), ("auth", "BTBZMqHH6r4Tts7J_aSIgg")])]).compress
    let fcm := "https://fcm.googleapis.com/fcm/send/dXJ1:APA91b"
    s.eq "no endpoint but at a push service"
      (statusOf (← call owner .put "notifications/devices" (device "https://evil.example/x"))) 400
    s.eq "nor over http"
      (statusOf (← call owner .put "notifications/devices" (device "http://fcm.googleapis.com/x"))) 400
    s.eq "nor a key off the curve" (statusOf (← call owner .put "notifications/devices"
      (device fcm (Encoding.base64url (ByteArray.mk #[4] ++ ByteArray.mk (Array.replicate 64 1)))))) 400
    let r ← call owner .put "notifications/devices" (device fcm)
    s.eq "a device subscribed" (statusOf r, json r "id") (200, Json.str (Crypto.sha256Hex fcm))
    let r ← call owner .get "notifications"
    s.eq "and listed" ((json r "devices").getArrVal? 0 |>.toOption |>.map (·.getObjValD "label"))
      (some (Json.str "Pixel, Chrome"))
    let r ← call owner .put "notifications/settings" (Json.mkObj [("time_zone", "Mars/Olympus")]).compress
    s.eq "a time zone the server knows" (statusOf r) 400
    let r ← call owner .put "notifications/settings" (Json.mkObj [("quiet", Json.mkObj
      [("from", "22:00"), ("until", "07:00")]), ("kinds", Json.mkObj [("document", "muted")])]).compress
    s.eq "settings saved" (statusOf r, (json r "settings").getObjValD "quiet")
      (200, Json.mkObj [("from", "22:00"), ("until", "07:00")])
    s.eq "and kept" ((← Db.notificationSettings conn).kindMode .document) .muted
    s.eq "a device removed" (statusOf (← call owner .delete s!"notifications/devices/{Crypto.sha256Hex fcm}")) 200
    s.eq "and gone" (← Db.devices conn).size 0
    let r ← call owner .post "notifications/test"
    s.eq "a test without devices reaches none" (statusOf r, json r "devices") (200, Json.arr #[])

/-- A database from before urgency takes the column, and keeps its decisions. -/
def migration (s : Suite) : IO Unit := do
  IO.println "migration"
  let dir := ((← IO.getEnv "TMPDIR").filter (!·.isEmpty)).getD "/tmp"
  let path : System.FilePath := dir / s!"krisis-test-{← randomId}.db"
  try
    let old ← SQLite.openWith path .readWriteCreate
    old.exec "CREATE TABLE document_file (document TEXT NOT NULL, name TEXT NOT NULL,
      type TEXT NOT NULL, size INTEGER NOT NULL, data BLOB NOT NULL,
      PRIMARY KEY (document, name))"
    old.exec "CREATE TABLE decision (id TEXT PRIMARY KEY, source TEXT NOT NULL,
      external_id TEXT NOT NULL, kind TEXT NOT NULL, title TEXT NOT NULL, body TEXT NOT NULL,
      options TEXT NOT NULL, link TEXT, due INTEGER, expires INTEGER, revision INTEGER NOT NULL,
      status TEXT NOT NULL, answer TEXT, asked_at INTEGER NOT NULL, updated_at INTEGER NOT NULL,
      UNIQUE (source, external_id));
      INSERT INTO decision VALUES ('old', 'ops', 'q0', 'question', 'Old', '', '[]', NULL, NULL,
        NULL, 1, 'open', NULL, 1, 1)"
    let db ← Db.connect path
    s.eq "an old decision is normal" ((← Db.get? db "old").map (·.asked.urgency)) (some .normal)
    let d ← askOk db "ops" "q1" urgentQuestion 5
    s.eq "a new one urgent" ((← Db.get? db d.id).map (·.asked.urgency)) (some .urgent)
    let t ← pushOk db "travel" "t" ticket 100
    s.check "an old file table takes descriptions"
      ((← Db.putFile db "travel" "t" "a.png" "image/png"
        (ByteArray.mk #[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]) 100
        (info := { kind := .code })) matches .ok _)
    s.eq "described" ((← Db.getDoc? db t.id 100).map (·.files.map (·.kind))) (some #[.code])
  finally
    for suffix in ["", "-shm", "-wal"] do
      try IO.FS.removeFile s!"{path}{suffix}" catch _ => pure ()

def main : IO UInt32 := do
  let s : Suite := { failures := ← IO.mkRef #[] }
  transitions s
  validation s
  approvalReturn s
  askers s
  config s
  page s
  signIn s
  store s
  documentValidation s
  documentStore s
  documentApi s
  reusableStore s
  reusableApi s
  approvalApi s
  crypto s
  webPush s
  policy s
  notifierRounds s
  notificationApi s
  migration s
  let failures ← s.failures.get
  if failures.isEmpty then
    IO.println "all passed"
    return 0
  IO.println s!"{failures.size} failed"
  return 1
