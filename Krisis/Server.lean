import Std.Http
import Std.Sync.Mutex
import Krisis.Config
import Krisis.Crypto
import Krisis.Db

/-!
# HTTP server

Two kinds of principal, both by bearer token:

- **the owner**, Christian: reads what is waiting and answers questions;
- **an asker**, by name: asks, reads and withdraws its own decisions, reports them resolved, and
  reports the set it still has open. Every asker route names an `external_id`, and the asker's
  name is the `source` it is looked up under, so an asker cannot so much as name another's
  decision.

Nobody approves anything here: an approval is decided at its link, and krisis only lists it.
-/

open Std.Http Std.Http.Server Std.Async Std.Net Lean

namespace Krisis.Server

structure AppContext where
  config : Config
  db : Std.Mutex Db.Conn

def AppContext.withDb (ctx : AppContext) (act : Db.Conn → IO α) : IO α :=
  ctx.db.atomically do act (← get)

structure Req where
  method : Method
  segments : List String
  body : String
  header : String → Option String

/-- The token of `Authorization: Bearer <token>`; the scheme is matched without regard to case. -/
def bearerOf (header : String → Option String) : Option String := do
  let h ← header "authorization"
  if (h.take 7).toString.toLower == "bearer " then some (h.drop 7).toString.trimAscii.toString
  else none

/-- The largest request body read: a decision's fields at their limits fit with room to spare. -/
def maxBodyBytes : Nat := 64 * 1024

structure ApiResponse where
  status : Std.Http.Status := .ok
  body : Json := Json.mkObj []

inductive ApiError where
  | badRequest (msg : String)
  | unauthorized (msg : String)
  | forbidden (msg : String)
  | notFound (msg : String)
  | conflict (msg : String) (current : Option Decision)
  | tooMany (msg : String)
  | tooLarge
  | server (msg : String)

def ApiError.toResponse : ApiError → ApiResponse
  | .badRequest m => { status := .badRequest, body := Json.mkObj [("error", m)] }
  | .unauthorized m => { status := .unauthorized, body := Json.mkObj [("error", m)] }
  | .forbidden m => { status := .forbidden, body := Json.mkObj [("error", m)] }
  | .notFound m => { status := .notFound, body := Json.mkObj [("error", m)] }
  | .conflict m d => { status := .conflict
                       body := Json.mkObj [("error", m), ("decision", toJson (d.map (·.toJson)))] }
  | .tooMany m => { status := .tooManyRequests, body := Json.mkObj [("error", m)] }
  | .tooLarge => { status := .payloadTooLarge
                   body := Json.mkObj [("error",
                     s!"a request body is at most {maxBodyBytes} bytes")] }
  | .server m => { status := .internalServerError, body := Json.mkObj [("error", m)] }

abbrev ApiM := ExceptT ApiError IO

def fail (e : ApiError) : ApiM α := throwThe ApiError e
def ok (j : Json) : ApiM ApiResponse := pure { body := j }
def liftIO (act : IO α) : ApiM α := ExceptT.lift act
def AppContext.dbM (ctx : AppContext) (act : Db.Conn → IO α) : ApiM α := liftIO (ctx.withDb act)

def parseJson (body : String) : ApiM Json :=
  match Json.parse body with
  | .ok j => pure j
  | .error e => fail (.badRequest s!"invalid JSON: {e}")

inductive Principal where
  | owner
  | asker (a : Asker)

def AppContext.authenticate (ctx : AppContext) (header : String → Option String) :
    Option Principal := do
  let token ← bearerOf header
  let h := Crypto.sha256Hex token
  if h == ctx.config.ownerTokenHash then return .owner
  let a ← ctx.config.askers.find? (·.tokenHash == h)
  return .asker a

def decisions (ds : Array Decision) : Json := Json.mkObj [("decisions", toJson (ds.map (·.toJson)))]

def outcome : Db.Outcome → ApiM ApiResponse
  | .ok d => ok d.toJson
  | .notFound => fail (.notFound "no such decision")
  | .conflict d why => fail (.conflict why (some d))

/-! ## Askers -/

def externalId (s : String) : ApiM String :=
  if validExternalId s then pure s
  else fail (.badRequest "an external id is up to 200 letters, digits and . _ : -")

def ask (ctx : AppContext) (asker : Asker) (ext : String) (r : Req) : ApiM ApiResponse := do
  let a ← match Asked.ofJson (← parseJson r.body) >>= Asked.validate with
    | .ok a => pure a
    | .error e => fail (.badRequest e)
  if let .error e := asker.mayAsk a then fail (.forbidden e)
  match ← ctx.dbM (Db.ask · asker.name ext a (← liftIO nowSeconds)) with
  | .ok d => ok d.toJson
  | .otherKind d => fail (.conflict s!"{ext} was asked as {d.asked.kind.name}" (some d))
  | .full => fail (.tooMany s!"{Db.maxOpenPerSource} decisions are open already")

def mine (ctx : AppContext) (source ext : String) : ApiM Decision := do
  let some d ← ctx.dbM (Db.find? · source ext) | fail (.notFound "no such decision")
  pure d

def askerEvent (ctx : AppContext) (source ext : String) (e : Event) : ApiM ApiResponse := do
  let d ← mine ctx source ext
  outcome (← ctx.dbM (Db.apply · d.id e (← liftIO nowSeconds)))

def reconcile (ctx : AppContext) (source : String) (r : Req) : ApiM ApiResponse := do
  let j ← parseJson r.body
  let stillOpen ← match j.getObjValAs? (Array String) "open" with
    | .ok a => pure a
    | .error _ => fail (.badRequest "'open' is the list of external ids still open")
  let closed ← ctx.dbM (Db.reconcile · source stillOpen (← liftIO nowSeconds))
  ok (Json.mkObj [("closed", toJson closed)])

def askerRoutes (ctx : AppContext) (asker : Asker) (r : Req) : ApiM ApiResponse := do
  let source := asker.name
  match r.method, r.segments with
  | .get, ["asked"] => ok (decisions (← ctx.dbM (Db.ofSource · source (← liftIO nowSeconds))))
  | .put, ["asked"] => reconcile ctx source r
  | .put, ["asked", e] => ask ctx asker (← externalId e) r
  | .get, ["asked", e] =>
    let ext ← externalId e
    let _ ← ctx.dbM (Db.expireDue · (← liftIO nowSeconds))
    ok (← mine ctx source ext).toJson
  | .delete, ["asked", e] => askerEvent ctx source (← externalId e) .withdraw
  | .post, ["asked", e, "resolve"] => askerEvent ctx source (← externalId e) .resolve
  | _, _ => fail (.notFound "no such endpoint")

/-! ## The owner -/

def answer (ctx : AppContext) (id : String) (r : Req) : ApiM ApiResponse := do
  let j ← parseJson r.body
  let some d ← ctx.dbM (Db.get? · id) | fail (.notFound "no such decision")
  let .ok (revision : Nat) := j.getObjValAs? Nat "revision"
    | fail (.badRequest "'revision' is the revision being answered")
  let .ok (text : String) := j.getObjValAs? String "answer"
    | fail (.badRequest "'answer' is required")
  if d.asked.kind == .approval then
    fail (.conflict "an approval is decided at its link" (some d))
  if !validAnswer d.asked.options text then
    fail (.badRequest (if d.asked.options.isEmpty
      then "the answer is empty, too long or not plain text"
      else "the answer is one of the options"))
  outcome (← ctx.dbM (Db.apply · id .answer (← liftIO nowSeconds) text revision))

def ownerRoutes (ctx : AppContext) (r : Req) : ApiM ApiResponse := do
  match r.method, r.segments with
  | .get, ["decisions"] => ok (decisions (← ctx.dbM (Db.waiting · (← liftIO nowSeconds))))
  | .get, ["decisions", id] =>
    let _ ← ctx.dbM (Db.expireDue · (← liftIO nowSeconds))
    let some d ← ctx.dbM (Db.get? · id) | fail (.notFound "no such decision")
    ok d.toJson
  | .post, ["decisions", id, "answer"] => answer ctx id r
  | _, _ => fail (.notFound "no such endpoint")

/-- Who may reach what: the owner the list, an asker its own decisions. -/
def dispatch (ctx : AppContext) (p : Principal) (r : Req) : ApiM ApiResponse := do
  match p, r.method, r.segments with
  | .owner, .get, ["me"] => ok (Json.mkObj [("role", "owner")])
  | .asker a, .get, ["me"] => ok (Json.mkObj [("role", "asker"), ("name", a.name)])
  | .owner, _, "asked" :: _ => fail (.forbidden "only an asker asks")
  | .asker _, _, "decisions" :: _ => fail (.forbidden "only the owner reads the list")
  | .owner, _, _ => ownerRoutes ctx r
  | .asker a, _, _ => askerRoutes ctx a r

def runApi (ctx : AppContext) (p : Principal) (r : Req) : IO ApiResponse := do
  try
    match ← (dispatch ctx p r).run with
    | .ok resp => pure resp
    | .error e => pure e.toResponse
  catch e =>
    log "http" s!"{r.method} /{"/".intercalate r.segments}: {e}"
    pure (ApiError.server "internal error").toResponse

/-! ## Wire -/

def headerValue (r : Request Body.Stream) (name : String) : Option String :=
  (Header.Name.ofString? name).bind (r.line.headers.get? ·) |>.map toString

def buildResponse (r : ApiResponse) : Async (Response Body.Full) :=
  (Response.withStatus r.status
    |>.header! "Cache-Control" "no-store"
    |>.header! "X-Content-Type-Options" "nosniff").json r.body.compress

/-- The page's files, and nothing else: any other path is the page itself. A fixed list, not
    a path joined onto a directory, so no decoded segment (`%2F`, `..`, an absolute path) can
    name another file. -/
def staticFile : List String → String
  | ["app.js"] => "app.js"
  | ["style.css"] => "style.css"
  | _ => "index.html"

def contentTypeOf (name : String) : String :=
  if name.endsWith ".html" then "text/html; charset=utf-8"
  else if name.endsWith ".js" then "text/javascript; charset=utf-8"
  else if name.endsWith ".css" then "text/css; charset=utf-8"
  else "application/octet-stream"

/-- The page loads nothing from anywhere else, runs no inline script, posts no form anywhere,
    and cannot be framed. -/
def withPageHeaders (b : Response.Builder) : Response.Builder :=
  b |>.header! "Content-Security-Policy"
      "default-src 'self'; img-src 'self' data:; style-src 'self'; base-uri 'none'; \
       form-action 'self'; frame-ancestors 'none'"
    |>.header! "X-Content-Type-Options" "nosniff"
    |>.header! "X-Frame-Options" "DENY"
    |>.header! "Referrer-Policy" "no-referrer"

def serveStatic (ctx : AppContext) (method : Method) (segs : List String) :
    Async (Response Body.Full) := do
  if method != .get && method != .head then
    return ← (Response.withStatus .methodNotAllowed).text "the page is only read"
  let name := staticFile segs
  let file := ctx.config.staticDir / name
  if !(← (file.pathExists : IO Bool)) then
    return ← Response.notFound.text "no frontend"
  let bytes ← (IO.FS.readBinFile file : IO ByteArray)
  (withPageHeaders Response.ok
    |>.header! "Content-Type" (contentTypeOf name)
    |>.header! "Cache-Control" "no-cache").fromBytes bytes

def apiError (e : ApiError) : Async (Response Body.Any) := do
  return ((← buildResponse e.toResponse : Response Body.Full) : Response Body.Any)

structure AppHandler where
  ctx : AppContext

instance : Handler AppHandler where
  ResponseBody := Body.Any
  onRequest h req := do
    let segs := (req.line.uri.path.toDecodedSegments.filter (· ≠ "")).toList
    match segs with
    | "api" :: rest =>
      -- The token first: nothing is read for a caller without one.
      let some p := h.ctx.authenticate (headerValue req)
        | apiError (.unauthorized "present a token")
      let body ← try
          some <$> req.body.readAll (maximumSize := some (maxBodyBytes.toUInt64))
        catch _ => pure none
      let some body := body | apiError .tooLarge
      let r : Req := { method := req.line.method, segments := rest, body
                       header := headerValue req }
      return ((← buildResponse (← (runApi h.ctx p r : IO ApiResponse)) : Response Body.Full) :
        Response Body.Any)
    | _ => return ((← serveStatic h.ctx req.line.method segs : Response Body.Full) :
        Response Body.Any)
  onFailure _ err := do
    log "http" s!"connection error: {err}"

def serve (ctx : AppContext) : Async Server := do
  let some ip := IPv4Addr.ofString ctx.config.host
    | throw (IO.userError s!"'host' is an IPv4 address, not {ctx.config.host}")
  let addr : SocketAddress := .v4 { addr := ip, port := ctx.config.port }
  Std.Http.Server.serve addr (AppHandler.mk ctx) { maxHeaders := 128 }

end Krisis.Server
