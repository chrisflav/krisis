import Krisis.Json

/-!
# Decisions

A decision is something waiting for Christian: an `approval`, decided elsewhere (kleis's page),
or a `question`, answered here. Its status only moves forward (`Status.step`), which is what
lets an asker report state as often, as late and in whatever order it likes: a report can close
a decision, never reopen one.
-/

open Lean

namespace Krisis

inductive Kind where
  | approval
  | question
  deriving BEq, Repr, Inhabited

def Kind.name : Kind → String
  | .approval => "approval"
  | .question => "question"

def Kind.ofName? : String → Option Kind
  | "approval" => some .approval
  | "question" => some .question
  | _ => none

inductive Status where
  | «open»
  | answered
  | resolved
  | withdrawn
  | expired
  deriving BEq, Repr, Inhabited

def Status.name : Status → String
  | .open => "open"
  | .answered => "answered"
  | .resolved => "resolved"
  | .withdrawn => "withdrawn"
  | .expired => "expired"

def Status.ofName? : String → Option Status
  | "open" => some .open
  | "answered" => some .answered
  | "resolved" => some .resolved
  | "withdrawn" => some .withdrawn
  | "expired" => some .expired
  | _ => none

/-- Whether a decision in this status is on the list. -/
def Status.waiting : Status → Bool
  | .open => true
  | _ => false

/-- What can happen to a decision. -/
inductive Event where
  /-- Christian answers a question. -/
  | answer
  /-- The asker says it is decided (an approval) or that it has the answer (a question). -/
  | resolve
  /-- The asker takes it back. -/
  | withdraw
  /-- Its `expires` passed. -/
  | expire
  deriving BEq, Repr

/-- The one transition function. `none`: the event does not apply, and nothing changes. An
    answered question can still be resolved — the asker picking the answer up — but nothing
    else happens to it: it is off the list, and the answer stands. -/
def Status.step (kind : Kind) : Status → Event → Option Status
  | .open, .answer => if kind == .question then some .answered else none
  | .open, .resolve => some .resolved
  | .open, .withdraw => some .withdrawn
  | .open, .expire => some .expired
  | .answered, .resolve => some .resolved
  | _, _ => none

/-- What an asker says about a decision when it asks, or asks again. -/
structure Asked where
  kind : Kind
  title : String
  body : String := ""
  options : Array String := #[]
  link : Option String := none
  due : Option Int := none
  expires : Option Int := none
  deriving BEq, Repr, Inhabited

structure Decision where
  id : String
  source : String
  externalId : String
  asked : Asked
  /-- Bumped whenever the asker changes what an open decision says; an answer names the
      revision it answers, so it cannot land on a question that changed under it. -/
  revision : Nat
  status : Status
  answer : Option String := none
  askedAt : Int
  updatedAt : Int
  deriving Repr, Inhabited

/-! ## Validation

What an asker writes is untrusted: bounded, and links `https` only. Rendering escapes it. -/

def maxTitle : Nat := 200
def maxBody : Nat := 20000
def maxOptions : Nat := 10
def maxOption : Nat := 200
def maxAnswer : Nat := 10000
def maxExternalId : Nat := 200

def validExternalId (s : String) : Bool :=
  !s.isEmpty && s.length ≤ maxExternalId &&
    s.all fun c => c.isAlphanum || c == '.' || c == '_' || c == ':' || c == '-'

/-- An `https` URL with a host and no whitespace or control characters. -/
def validLink (s : String) : Bool :=
  s.startsWith "https://" && s.length ≤ 2000 && s.length > 8 &&
    s.all fun c => c.toNat > 0x20 && c.toNat != 0x7f

def Asked.validate (a : Asked) : Except String Asked := do
  if a.title.trimAscii.isEmpty then throw "a decision needs a title"
  if a.title.length > maxTitle then throw s!"the title is longer than {maxTitle} characters"
  if a.title.any (· == '\n') then throw "the title is one line"
  if a.body.length > maxBody then throw s!"the body is longer than {maxBody} characters"
  if a.options.size > maxOptions then throw s!"more than {maxOptions} options"
  if a.options.any (fun o => o.trimAscii.isEmpty || o.length > maxOption) then
    throw s!"an option is empty or longer than {maxOption} characters"
  match a.kind, a.link with
  | .approval, none => throw "an approval links to where it is decided"
  | .approval, some _ =>
    if !a.options.isEmpty then throw "an approval is decided at its link, not by options"
  | .question, _ => pure ()
  if let some l := a.link then
    if !validLink l then throw "a link is an https URL"
  pure a

/-- Whether `answer` answers a question with these options: one of them, or — with none —
    any text within bounds. -/
def validAnswer (options : Array String) (answer : String) : Bool :=
  if options.isEmpty then !answer.trimAscii.isEmpty && answer.length ≤ maxAnswer
  else options.contains answer

/-! ## JSON -/

def Asked.ofJson (j : Json) : Except String Asked := do
  let kindName ← j.getObjValAs? String "kind"
  let some kind := Kind.ofName? kindName | throw s!"'kind' is approval or question"
  let title ← j.getObjValAs? String "title"
  let body : Option String ← optField j "body"
  let options : Option (Array String) ← optField j "options"
  let link : Option String ← optField j "link"
  let due : Option Int ← optField j "due"
  let expires : Option Int ← optField j "expires"
  pure { kind, title, body := body.getD "", options := options.getD #[], link, due, expires }

def Decision.toJson (d : Decision) : Json :=
  Json.mkObj [
    ("id", d.id), ("source", d.source), ("external_id", d.externalId),
    ("kind", d.asked.kind.name), ("title", d.asked.title), ("body", d.asked.body),
    ("options", Lean.toJson d.asked.options), ("link", Lean.toJson d.asked.link),
    ("due", Lean.toJson d.asked.due), ("expires", Lean.toJson d.asked.expires),
    ("revision", d.revision), ("status", d.status.name), ("answer", Lean.toJson d.answer),
    ("asked_at", d.askedAt), ("updated_at", d.updatedAt)]

end Krisis
