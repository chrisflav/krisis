import Lean.Data.Json
import Krisis.Config
import Krisis.Crypto
import Krisis.Curl
import Krisis.Encoding

/-!
# Signing in through OpenID Connect

The authorization code flow with PKCE (`S256`), krisis as the client. `/login` makes a fresh
`state`, `nonce` and code verifier, keeps them in the browser -- an `HttpOnly` cookie, which
the page's scripts cannot read and no other site can send -- and sends the browser to the
provider; `/callback` reads them back, checks the `state`, exchanges the code at the token
endpoint and reads the ID token's claims. Nothing is kept on the server until the session, so
nobody can crowd a sign-in out by starting many of their own.

The ID token's signature is not checked: it comes straight from the token endpoint, over TLS
and in answer to krisis's own request, so TLS has already said who sent it (OpenID Connect Core
§3.1.3.7, step 6). What is checked is everything that says it is meant for this sign-in: the
issuer, the audience (and `azp` when there are several), the expiry and the nonce.
-/

open Lean

namespace Krisis.Oidc

/-- Where the provider takes requests, from its discovery document. -/
structure Endpoints where
  authorization : String
  token : String

def wellKnown (issuer : String) : String :=
  (if issuer.endsWith "/" then (issuer.dropEnd 1).toString else issuer) ++
    "/.well-known/openid-configuration"

/-- The endpoints of a discovery document, which must name the configured issuer. -/
def endpointsOf (c : OidcConfig) (doc : Json) : Except String Endpoints := do
  let iss ← doc.getObjValAs? String "issuer"
  if iss != c.issuer then throw s!"the provider calls itself {iss}, not {c.issuer}"
  let authorization ← doc.getObjValAs? String "authorization_endpoint"
  let token ← doc.getObjValAs? String "token_endpoint"
  if !secureUrl authorization || !secureUrl token then
    throw "the provider's endpoints are not https"
  return { authorization, token }

def discover (c : OidcConfig) : IO Endpoints := do
  let r ← Curl.request "GET" (wellKnown c.issuer) [("Accept", "application/json")]
  if r.status != 200 then throw (IO.userError s!"discovery: HTTP {r.status}")
  IO.ofExcept (Json.parse r.body >>= endpointsOf c)

/-- One sign-in under way, as the browser keeps it. -/
structure Login where
  state : String
  nonce : String
  verifier : String
  deriving BEq, Repr

/-- How long a sign-in may take, in seconds: the login cookie's lifetime. -/
def loginSeconds : Nat := 600

def random : IO String := return Encoding.base64url (← IO.getRandomBytes 32)

def newLogin : IO Login :=
  return { state := ← random, nonce := ← random, verifier := ← random }

/-- The login cookie's value: the three, base64url each, so a `.` cannot occur within one. -/
def Login.encode (l : Login) : String := s!"{l.state}.{l.nonce}.{l.verifier}"

def Login.decode (v : String) : Option Login :=
  match v.splitOn "." with
  | [state, nonce, verifier] =>
    if [state, nonce, verifier].all (fun p => p.length == 43 &&
        (Encoding.unbase64url p).isSome) then
      some { state, nonce, verifier }
    else none
  | _ => none

def challengeOf (verifier : String) : String :=
  Encoding.base64url (Crypto.sha256 verifier.toUTF8)

def redirectUri (publicOrigin : String) : String := publicOrigin ++ "/callback"

def authorizeUrl (c : OidcConfig) (e : Endpoints) (publicOrigin : String) (p : Login) :
    String :=
  let fields := [("response_type", "code"), ("client_id", c.clientId),
    ("redirect_uri", redirectUri publicOrigin), ("scope", "openid"), ("state", p.state),
    ("nonce", p.nonce), ("code_challenge", challengeOf p.verifier),
    ("code_challenge_method", "S256")] ++
    (if c.acr.isEmpty then [] else [("acr_values", " ".intercalate c.acr.toList)])
  e.authorization ++ (if e.authorization.contains '?' then "&" else "?") ++
    Encoding.formEncode fields

/-- The claims of a JWT, read and not verified (see the module's note). -/
def claimsOf (jwt : String) : Except String Json := do
  let [_, payload, _] := jwt.splitOn "." | throw "the ID token is not a JWT"
  let some bytes := Encoding.unbase64url payload | throw "the ID token is not base64url"
  let some text := String.fromUTF8? bytes | throw "the ID token is not UTF-8"
  Json.parse text

/-- The `sub` of an ID token's claims, if they are meant for this client and this sign-in. -/
def check (c : OidcConfig) (claims : Json) (nonce : String) (now : Int) :
    Except String String := do
  let iss ← claims.getObjValAs? String "iss"
  if iss != c.issuer then throw "the ID token is from another issuer"
  let aud : Array String ← match claims.getObjValAs? String "aud" with
    | .ok a => pure #[a]
    | .error _ => claims.getObjValAs? (Array String) "aud"
  if !aud.contains c.clientId then throw "the ID token is for another client"
  if aud.size > 1 then
    if (claims.getObjValAs? String "azp").toOption != some c.clientId then
      throw "the ID token is for several clients, and not authorized for this one"
  let exp ← claims.getObjValAs? Int "exp"
  if exp ≤ now then throw "the ID token has expired"
  if (claims.getObjValAs? String "nonce").toOption != some nonce then
    throw "the ID token is for another sign-in"
  if !c.acr.isEmpty then
    match claims.getObjValAs? String "acr" with
    | .ok a => if !c.acr.contains a then throw s!"the sign-in was at level {a}, not one asked for"
    | .error _ => throw "the ID token does not say how the sign-in was made"
  let sub ← claims.getObjValAs? String "sub"
  if sub.isEmpty then throw "the ID token names nobody"
  return sub

/-- Exchange a code at the token endpoint for the ID token's claims. The client authenticates
    with `client_secret_post` when it has a secret, and by PKCE alone when it is public. -/
def exchange (c : OidcConfig) (e : Endpoints) (publicOrigin code verifier : String) :
    IO (Except String Json) := do
  let secret ← match c.clientSecretFile with
    | some f => pure [("client_secret", (← IO.FS.readFile f).trimAscii.toString)]
    | none => pure []
  let form := Encoding.formEncode ([("grant_type", "authorization_code"), ("code", code),
    ("redirect_uri", redirectUri publicOrigin), ("code_verifier", verifier),
    ("client_id", c.clientId)] ++ secret)
  let r ← Curl.request "POST" e.token
    [("Content-Type", "application/x-www-form-urlencoded"), ("Accept", "application/json")]
    (some form)
  let j := Json.parse r.body
  if r.status != 200 then
    let why := (j.toOption.bind (·.getObjValAs? String "error" |>.toOption)).getD "no reason"
    return .error s!"the provider refused the code: HTTP {r.status}, {why}"
  return do
    let idToken ← (← j).getObjValAs? String "id_token"
    claimsOf idToken

end Krisis.Oidc
