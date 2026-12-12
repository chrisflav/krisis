import Krisis.Model

/-!
# Configuration

A JSON file. Tokens appear in it only as SHA-256 hashes (`krisis new-token` makes one and prints
both): the owner's, until sign-in through an identity provider replaces it, and one per asker,
whose name is the `source` of every decision it asks.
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

structure Config where
  host : String := "127.0.0.1"
  port : UInt16 := 8095
  dbPath : System.FilePath := "krisis.db"
  staticDir : System.FilePath := "static"
  ownerTokenHash : String
  askers : Array Asker := #[]
  deriving Inhabited

def Config.ofJson (j : Json) : Except String Config := do
  let port : Option Nat ← optField j "port"
  if let some p := port then
    if p == 0 || p > 65535 then throw "'port' is between 1 and 65535"
  let askers : Array Asker := (← optField j "askers").getD #[]
  let hashOk (h : String) := h.length == 64 && h.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')
  let owner ← j.getObjValAs? String "ownerTokenHash"
  if !hashOk owner then throw "'ownerTokenHash' is a SHA-256 in lowercase hex"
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
  if hashes.any (fun h => (hashes.filter (· == h)).size > 1 || h == owner) then
    throw "two principals share a token"
  let host : Option String ← optField j "host"
  let dbPath : Option String ← optField j "dbPath"
  let staticDir : Option String ← optField j "staticDir"
  pure {
    host := host.getD "127.0.0.1"
    port := (port.getD 8095).toUInt16
    dbPath := dbPath.getD "krisis.db"
    staticDir := staticDir.getD "static"
    ownerTokenHash := owner
    askers }

def Config.load (path : System.FilePath) : IO Config := do
  let text ← IO.FS.readFile path
  IO.ofExcept (Json.parse text >>= Config.ofJson)

end Krisis
