import Krisis.Model

/-!
# Configuration

A JSON file. The owner signs in through an OpenID Connect provider (`oidc`), or presents a
token, or either. Tokens appear in it only as SHA-256 hashes (`krisis new-token` makes one and
prints both): the owner's, and one per asker, whose name is the `source` of every decision it
asks.
-/

open Lean

namespace Krisis

structure Asker where
  name : String
  tokenHash : String
  /-- Where this asker's approvals are decided, `https://host`: an asker without one asks
      questions only, and one with one lists approvals whose link is under it alone. An
      approval is shown with krisis's own words about a security key, so this is what keeps
      an agent from putting a lookalike page there. -/
  approvalOrigin : Option String := none
  deriving FromJson, Inhabited

/-- Whether this asker may ask this: a question always; an approval only under its origin. -/
def Asker.mayAsk (a : Asker) (asked : Asked) : Except String Unit :=
  match asked.kind, a.approvalOrigin, asked.link with
  | .question, _, _ => pure ()
  | .approval, none, _ => throw s!"{a.name} asks questions, not for approvals"
  | .approval, some o, some l =>
    if l.startsWith (o ++ "/") then pure ()
    else throw s!"{a.name}'s approvals are decided under {o}/"
  | .approval, some _, none => throw "an approval links to where it is decided"

/-- Signing in through an OpenID Connect provider: the authorization code flow with PKCE. -/
structure OidcConfig where
  /-- The provider's issuer, exactly as its discovery document and ID tokens name it. -/
  issuer : String
  clientId : String
  /-- A file holding the client secret, for a confidential client; none for a public one. -/
  clientSecretFile : Option String := none
  /-- The `sub` of each account that signs in as the owner. Anyone else who signs in is refused,
      and told their `sub`, which is how the first one is found. -/
  owners : Array String
  /-- The sign-in levels (`acr`) accepted, each as the provider writes it in ID tokens, the
      stronger ones included: asked of the provider as `acr_values`, and required of the ID
      token's `acr`. Asking alone would not do, since the browser carries the request and can
      drop it. Empty: whatever the provider gives. -/
  acr : Array String := #[]
  /-- How long a session lasts. -/
  sessionHours : Nat := 12
  deriving Inhabited

instance : FromJson OidcConfig where
  fromJson? j := do
    let secret : Option String ← optField j "clientSecretFile"
    let acr : Option (Array String) ← optField j "acr"
    let hours : Option Nat ← optField j "sessionHours"
    return { issuer := ← j.getObjValAs? String "issuer"
             clientId := ← j.getObjValAs? String "clientId"
             clientSecretFile := secret
             owners := ← j.getObjValAs? (Array String) "owners"
             acr := acr.getD #[]
             sessionHours := hours.getD 12 }

/-- Whether the rest of a URL after `http://<loopback>` keeps it there: a port of digits, then a
    path or nothing. -/
private def staysOnLoopback (rest : String) : Bool :=
  match rest.toList with
  | ':' :: more =>
    let port := more.takeWhile Char.isDigit
    let after := more.drop port.length
    !port.isEmpty && (after.isEmpty || after.head? == some '/')
  | _ => false

/-- `https://…`, or plain `http` to this host's loopback, for trying it out; nothing that could
    end the URL early or hide where it goes -- no user part, which would make `http://localhost:1@`
    a request to anywhere. -/
def secureUrl (u : String) : Bool :=
  let authority := (((u.splitOn "://").drop 1).headD "").takeWhile (· != '/')
  let loopback (h : String) := u.startsWith s!"http://{h}" &&
    staysOnLoopback (u.drop (s!"http://{h}").length).toString
  (u.startsWith "https://" || loopback "127.0.0.1" || loopback "localhost") &&
    !authority.isEmpty && !authority.contains '@' &&
    !u.any (fun c => c.toNat ≤ 0x20 || c == '"' || c == '\\' || c == '<' || c == '>' ||
      c.toNat == 0x7f)

/-- An origin: a secure URL with no path, query or user. -/
def validOrigin (o : String) : Bool :=
  let rest := ((o.splitOn "://").drop 1).headD ""
  secureUrl o && !rest.isEmpty && !rest.any (fun c => c == '/' || c == '?' || c == '#' || c == '@')

structure Config where
  host : String := "127.0.0.1"
  port : UInt16 := 8095
  dbPath : System.FilePath := "krisis.db"
  staticDir : System.FilePath := "static"
  /-- Where the page is, `https://host`: the address the identity provider sends the owner back
      to (`<publicOrigin>/callback`), and the only `Origin` a signed-in page may post from. -/
  publicOrigin : Option String := none
  /-- The owner by token, for scripts, or for a deployment without sign-in. -/
  ownerTokenHash : Option String := none
  /-- The owner by signing in. -/
  oidc : Option OidcConfig := none
  askers : Array Asker := #[]
  deriving Inhabited

def Config.ofJson (j : Json) : Except String Config := do
  let port : Option Nat ← optField j "port"
  if let some p := port then
    if p == 0 || p > 65535 then throw "'port' is between 1 and 65535"
  let askers : Array Asker := (← optField j "askers").getD #[]
  let hashOk (h : String) := h.length == 64 && h.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')
  let owner : Option String ← optField j "ownerTokenHash"
  if let some o := owner then
    if !hashOk o then throw "'ownerTokenHash' is a SHA-256 in lowercase hex"
  let oidc : Option OidcConfig ← optField j "oidc"
  let publicOrigin : Option String ← optField j "publicOrigin"
  if let some o := publicOrigin then
    if !validOrigin o then throw "'publicOrigin' is https://host, with no path"
  if let some c := oidc then
    if publicOrigin.isNone then throw "signing in needs 'publicOrigin', where the page is"
    if !secureUrl c.issuer then throw "'oidc.issuer' is an https URL"
    if c.clientId.isEmpty || c.clientId.any (fun (ch : Char) => ch.toNat ≤ 0x20) then
      throw "'oidc.clientId' is required"
    if c.owners.isEmpty || c.owners.any (fun (o : String) => o.isEmpty) then
      throw "'oidc.owners' names at least one account, by its `sub`"
    if c.sessionHours == 0 || c.sessionHours > 24 * 30 then
      throw "'oidc.sessionHours' is between 1 and 720"
  if owner.isNone && oidc.isNone then
    throw "the owner needs a way in: 'ownerTokenHash', 'oidc' or both"
  for a in askers do
    if !hashOk a.tokenHash then throw s!"asker {a.name}: 'tokenHash' is a SHA-256 in lowercase hex"
    if a.name.isEmpty || !a.name.all (fun c => c.isAlphanum || c == '-' || c == '_') then
      throw s!"asker '{a.name}': a name is letters, digits, '-' and '_'"
    if let some o := a.approvalOrigin then
      let host := (o.drop 8).toString
      if !o.startsWith "https://" || host.isEmpty ||
          host.any (fun c => c == '/' || c == '?' || c == '#' || c == '@' || c.toNat ≤ 0x20) then
        throw s!"asker {a.name}: 'approvalOrigin' is https://host, with no path"
  let names := askers.map Asker.name
  let hashes := askers.map Asker.tokenHash
  if names.any (fun n => (names.filter (· == n)).size > 1) then
    throw "two askers share a name"
  if hashes.any (fun h => (hashes.filter (· == h)).size > 1 || some h == owner) then
    throw "two principals share a token"
  let host : Option String ← optField j "host"
  let dbPath : Option String ← optField j "dbPath"
  let staticDir : Option String ← optField j "staticDir"
  pure {
    host := host.getD "127.0.0.1"
    port := (port.getD 8095).toUInt16
    dbPath := dbPath.getD "krisis.db"
    staticDir := staticDir.getD "static"
    publicOrigin, ownerTokenHash := owner, oidc
    askers }

def Config.load (path : System.FilePath) : IO Config := do
  let text ← IO.FS.readFile path
  IO.ofExcept (Json.parse text >>= Config.ofJson)

end Krisis
