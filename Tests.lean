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
  s.eq "the style" (Server.staticFile ["style.css"]) "style.css"
  s.eq "the root" (Server.staticFile []) "index.html"
  s.eq "an absolute path is the page" (Server.staticFile ["/etc/hostname"]) "index.html"
  s.eq "a climb is the page" (Server.staticFile ["..", "config.json"]) "index.html"
  s.eq "the database is the page" (Server.staticFile ["krisis.db"]) "index.html"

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

def main : IO UInt32 := do
  let s : Suite := { failures := ← IO.mkRef #[] }
  transitions s
  validation s
  askers s
  config s
  page s
  signIn s
  store s
  let failures ← s.failures.get
  if failures.isEmpty then
    IO.println "all passed"
    return 0
  IO.println s!"{failures.size} failed"
  return 1
