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
  { kind := .question, title := "Restart echo's Kompass?", options := #["yes", "no"] }

def approval : Asked :=
  { kind := .approval, title := "Merge nixos-config#175"
    link := some "https://kleis.merten.dev/.kleis/approve/00ff" }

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
    ({ approval with link := some "http://kleis.merten.dev/x" }.validate matches .error _)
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
  s.check "external ids" (validExternalId "kleis:3f-a1.b_2" && !validExternalId "a/b"
    && !validExternalId "")

def store (s : Suite) : IO Unit := do
  IO.println "store"
  let path : System.FilePath := s!"/tmp/krisis-test-{← randomId}.db"
  let db ← Db.connect path
  try
    let d ← Db.ask db "ops" "q1" question 100
    s.eq "asked: open, revision 1" (d.status, d.revision) (.open, 1)
    let d' ← Db.ask db "ops" "q1" question 101
    s.eq "asked again unchanged: same decision" (d'.id, d'.revision) (d.id, 1)
    let changed := { question with title := "Restart echo's Kompass now?" }
    let d2 ← Db.ask db "ops" "q1" changed 102
    s.eq "asked again changed: revision 2" (d2.id, d2.revision) (d.id, 2)
    let other ← Db.ask db "pm" "q1" question 103
    s.check "another asker's q1 is another decision" (other.id != d.id)
    match ← Db.apply db d.id .answer 104 (some "yes") (some 1) with
    | .conflict _ _ => s.check "an answer to revision 1 is refused at revision 2" true
    | _ => s.check "an answer to revision 1 is refused at revision 2" false
    match ← Db.apply db d.id .answer 105 (some "yes") (some 2) with
    | .ok a => s.eq "answered" (a.status, a.answer) (.answered, some "yes")
    | _ => s.check "answered" false
    let w ← Db.waiting db 106
    s.check "an answered question is off the list" (!w.any (·.id == d.id))
    let again ← Db.ask db "ops" "q1" question 107
    s.eq "asking again does not reopen it" again.status .answered
    match ← Db.apply db d.id .withdraw 108 with
    | .conflict _ _ => s.check "an answered question cannot be withdrawn" true
    | _ => s.check "an answered question cannot be withdrawn" false
    match ← Db.apply db d.id .resolve 109 with
    | .ok r => s.eq "the asker picks the answer up" (r.status, r.answer) (.resolved, some "yes")
    | _ => s.check "the asker picks the answer up" false
    -- Reconciliation: an asker's open set closes what it no longer lists.
    let a1 ← Db.ask db "kleis" "a1" approval 110
    let a2 ← Db.ask db "kleis" "a2" approval 110
    let closed ← Db.reconcile db "kleis" #["a2"] 111
    s.eq "reconcile closes what is not listed" closed #[a1.id]
    let w ← Db.waiting db 112
    s.check "a2 still waits, a1 does not" (w.any (·.id == a2.id) && !w.any (·.id == a1.id))
    s.check "reconcile touches no other asker" (w.any (·.id == other.id))
    -- Expiry.
    let e ← Db.ask db "ops" "soon" { question with expires := some 200 } 113
    s.check "waiting before it expires" ((← Db.waiting db 199).any (·.id == e.id))
    s.check "gone once it has" (!(← Db.waiting db 200).any (·.id == e.id))
    s.eq "and expired" ((← Db.get? db e.id).map (·.status)) (some .expired)
    -- Order: due first, then oldest.
    let x ← Db.ask db "ops" "late" { question with due := some 900 } 114
    let y ← Db.ask db "ops" "early" { question with due := some 300 } 115
    let ids := (← Db.waiting db 116).map (·.id)
    s.check "soonest due first" (ids.toList.take 2 == [y.id, x.id])
  finally
    for suffix in ["", "-shm", "-wal"] do
      try IO.FS.removeFile s!"{path}{suffix}" catch _ => pure ()

def main : IO UInt32 := do
  let s : Suite := { failures := ← IO.mkRef #[] }
  transitions s
  validation s
  store s
  let failures ← s.failures.get
  if failures.isEmpty then
    IO.println "all passed"
    return 0
  IO.println s!"{failures.size} failed"
  return 1
