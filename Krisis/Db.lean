import SQLite
import Krisis.Model
import Krisis.Util

/-!
# Storage

One table, `decision`, unique on `(source, external_id)`. Every change of status is a
compare-and-set on the status (and, for an answer, the revision) it was decided from, so two
writers racing — an asker withdrawing while the owner answers — cannot both win: the loser
finds the row moved and gets a conflict.
-/

open Lean

namespace Krisis.Db

abbrev Conn := SQLite

def schemaSql : String := "
  CREATE TABLE IF NOT EXISTS decision (
    id TEXT PRIMARY KEY,
    source TEXT NOT NULL,
    external_id TEXT NOT NULL,
    kind TEXT NOT NULL,
    title TEXT NOT NULL,
    body TEXT NOT NULL,
    -- A JSON array of strings.
    options TEXT NOT NULL,
    link TEXT,
    due INTEGER,
    expires INTEGER,
    revision INTEGER NOT NULL,
    status TEXT NOT NULL,
    answer TEXT,
    asked_at INTEGER NOT NULL,
    updated_at INTEGER NOT NULL,
    UNIQUE (source, external_id)
  );
  CREATE INDEX IF NOT EXISTS decision_waiting ON decision (status, due, asked_at);
  -- The owner's sessions, by the SHA-256 of the cookie's token.
  CREATE TABLE IF NOT EXISTS session (
    hash TEXT PRIMARY KEY,
    sub TEXT NOT NULL,
    expires INTEGER NOT NULL
  );
"

def schemaVersion : Nat := 1

def connect (path : System.FilePath) : IO Conn := do
  let db ← SQLite.openWith path .readWriteCreate (busyTimeoutMs := 10000)
  db.exec "PRAGMA journal_mode = WAL"
  db.exec "PRAGMA secure_delete = ON"
  db.exec schemaSql
  db.exec s!"PRAGMA user_version = {schemaVersion}"
  pure db

def withTransaction (db : Conn) (act : IO α) : IO α := do
  db.exec "BEGIN IMMEDIATE"
  try
    let r ← act
    db.exec "COMMIT"
    pure r
  catch e =>
    try db.exec "ROLLBACK" catch _ => pure ()
    throw e

private def i64 (n : Int) : Int64 := Int64.ofInt n

private structure Row where
  id : String
  source : String
  externalId : String
  kind : String
  title : String
  body : String
  options : String
  link : Option String
  due : Option Int64
  expires : Option Int64
  revision : Int64
  status : String
  answer : Option String
  askedAt : Int64
  updatedAt : Int64
deriving SQLite.Row, Inhabited

private def Row.toDecision (r : Row) : IO Decision := do
  let some kind := Kind.ofName? r.kind | throw (IO.userError s!"{r.id}: unknown kind {r.kind}")
  let some status := Status.ofName? r.status
    | throw (IO.userError s!"{r.id}: unknown status {r.status}")
  let options ← IO.ofExcept (Json.parse r.options >>= fromJson? (α := Array String))
  return {
    id := r.id, source := r.source, externalId := r.externalId
    asked := { kind, title := r.title, body := r.body, options, link := r.link
               due := r.due.map (·.toInt), expires := r.expires.map (·.toInt) }
    revision := r.revision.toInt.toNat, status, answer := r.answer
    askedAt := r.askedAt.toInt, updatedAt := r.updatedAt.toInt }

private def columns : String :=
  "id, source, external_id, kind, title, body, options, link, due, expires, revision, status, \
   answer, asked_at, updated_at"

def get? (db : Conn) (id : String) : IO (Option Decision) := do
  let rows ← (← db query!"SELECT id, source, external_id, kind, title, body, options, link, due,
    expires, revision, status, answer, asked_at, updated_at FROM decision WHERE id = {id}"
    as Row).toArray
  rows[0]?.mapM Row.toDecision

def find? (db : Conn) (source externalId : String) : IO (Option Decision) := do
  let rows ← (← db query!"SELECT id, source, external_id, kind, title, body, options, link, due,
    expires, revision, status, answer, asked_at, updated_at FROM decision
    WHERE source = {source} AND external_id = {externalId}" as Row).toArray
  rows[0]?.mapM Row.toDecision

/-- What a change came to. -/
inductive Outcome where
  | ok (d : Decision)
  | notFound
  /-- It did not apply: the status (or the revision) is not what it had to be. -/
  | conflict (d : Decision) (why : String)

/-- Close every open decision whose `expires` has passed. Run before anything reads the list,
    so an expired decision is never shown as waiting. -/
def expireDue (db : Conn) (now : Int) : IO Nat := do
  let rows ← (← db query!"UPDATE decision SET status = 'expired', updated_at = {i64 now}
    WHERE status = 'open' AND expires IS NOT NULL AND expires <= {i64 now}
    RETURNING id" as String).toArray
  pure rows.size

/-- The most decisions one asker may have open at once: an agent cannot bury the list. -/
def maxOpenPerSource : Nat := 50

/-- What asking came to. -/
inductive Asking where
  | ok (d : Decision)
  /-- It was asked before as the other kind; nothing changed. -/
  | otherKind (d : Decision)
  /-- The asker has `maxOpenPerSource` decisions open already. -/
  | full

/-- Ask, or ask again. A new `(source, externalId)` is a new open decision. An open one takes
    what it is asked now, its revision bumped if what the owner reads changed. A closed one
    stays closed — expired ones included, which are closed before anything is looked up:
    asking again is how an asker that lost track learns what became of it, not a way back onto
    the list. -/
def ask (db : Conn) (source externalId : String) (a : Asked) (now : Int) : IO Asking :=
  withTransaction db do
    let _ ← expireDue db now
    let options := (toJson a.options).compress
    match ← find? db source externalId with
    | none =>
      let n ← (← db query!"SELECT count(*) FROM decision
        WHERE source = {source} AND status = 'open'" as Int64).toArray
      if n[0]!.toInt ≥ maxOpenPerSource then return .full
      let id ← randomId
      db exec!"INSERT INTO decision (id, source, external_id, kind, title, body, options, link,
          due, expires, revision, status, answer, asked_at, updated_at)
        VALUES ({id}, {source}, {externalId}, {a.kind.name}, {a.title}, {a.body}, {options},
          {a.link}, {a.due.map i64}, {a.expires.map i64}, 1, 'open', NULL, {i64 now}, {i64 now})"
      pure (.ok { id, source, externalId, asked := a, revision := 1, status := .open
                  askedAt := now, updatedAt := now })
    | some d =>
      if d.asked.kind != a.kind then return .otherKind d
      if d.status != .open || d.asked == a then return .ok d
      let revision := if d.asked.sameContent a then d.revision else d.revision + 1
      db exec!"UPDATE decision SET title = {a.title}, body = {a.body}, options = {options},
          link = {a.link}, due = {a.due.map i64}, expires = {a.expires.map i64},
          revision = {i64 revision}, updated_at = {i64 now}
        WHERE id = {d.id} AND status = 'open'"
      pure (.ok { d with asked := a, revision, updatedAt := now })

/-- Apply an event to a decision, from the status it is in now — after closing what has
    expired, so that nothing past its `expires` is answered, withdrawn or resolved. -/
def apply (db : Conn) (id : String) (event : Event) (now : Int)
    (answer : Option String := none) (revision : Option Nat := none) : IO Outcome :=
  withTransaction db do
    let _ ← expireDue db now
    let some d ← get? db id | return .notFound
    if let some r := revision then
      if r != d.revision then
        return .conflict d s!"the question changed: it is at revision {d.revision}, not {r}"
    let some next := d.status.step d.asked.kind event
      | return .conflict d s!"a {d.asked.kind.name} that is {d.status.name} cannot take this"
    let answer := if event == .answer then answer else d.answer
    let rows ← (← db query!"UPDATE decision SET status = {next.name}, answer = {answer},
        updated_at = {i64 now}
      WHERE id = {id} AND status = {d.status.name} AND revision = {i64 d.revision}
      RETURNING id" as String).toArray
    if rows.isEmpty then return .conflict d "it changed meanwhile"
    return .ok { d with status := next, answer, updatedAt := now }

/-- What is waiting: the open decisions, soonest due first, then oldest. -/
def waiting (db : Conn) (now : Int) : IO (Array Decision) := do
  let _ ← expireDue db now
  let rows ← (← db query!"SELECT id, source, external_id, kind, title, body, options, link, due,
    expires, revision, status, answer, asked_at, updated_at FROM decision
    WHERE status = 'open' ORDER BY due IS NULL, due, asked_at" as Row).toArray
  rows.mapM Row.toDecision

/-- An asker's own decisions, newest first. -/
def ofSource (db : Conn) (source : String) (now : Int) (limit : Nat := 200) :
    IO (Array Decision) := do
  let _ ← expireDue db now
  let rows ← (← db query!"SELECT id, source, external_id, kind, title, body, options, link, due,
    expires, revision, status, answer, asked_at, updated_at FROM decision
    WHERE source = {source} ORDER BY asked_at DESC, rowid DESC LIMIT {Int64.ofNat limit}"
    as Row).toArray
  rows.mapM Row.toDecision

/-- An asker reports everything it still has open: any open decision of its that is not among
    them is resolved. This is what puts the list right after a report was lost. Returns the ids
    it closed. -/
def reconcile (db : Conn) (source : String) (stillOpen : Array String) (now : Int) :
    IO (Array String) := withTransaction db do
  let _ ← expireDue db now
  let open_ ← (← db query!"SELECT id, external_id FROM decision
    WHERE source = {source} AND status = 'open'" as (String × String)).toArray
  let gone := open_.filter fun (_, ext) => !stillOpen.contains ext
  for (id, _) in gone do
    db exec!"UPDATE decision SET status = 'resolved', updated_at = {i64 now}
      WHERE id = {id} AND status = 'open'"
  pure (gone.map (·.1))

/-! ## Sessions -/

def createSession (db : Conn) (hash sub : String) (expires : Int) : IO Unit := do
  db exec!"INSERT INTO session (hash, sub, expires) VALUES ({hash}, {sub}, {i64 expires})"

/-- Whose a live session is; ended ones are cleared on the way. -/
def sessionOwner? (db : Conn) (hash : String) (now : Int) : IO (Option String) := do
  db exec!"DELETE FROM session WHERE expires <= {i64 now}"
  let rows ← (← db query!"SELECT sub FROM session WHERE hash = {hash}" as String).toArray
  pure rows[0]?

def endSession (db : Conn) (hash : String) : IO Unit := do
  db exec!"DELETE FROM session WHERE hash = {hash}"

end Krisis.Db
