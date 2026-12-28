import Krisis.Config
import Krisis.Curl
import Krisis.Util
import Krisis.WebPush

/-!
# Sending push messages

The one place krisis reaches the push services from: an encrypted message, signed with the
VAPID key, posted to a device's endpoint through `curl` (RFC 8030 §5). A deployment that routes
outbound traffic through a proxy names it here (`push.proxy`, and `push.caFile` if it
intercepts TLS); endpoints are only ever at the push services' hosts (`push.allowedHosts`).
-/

namespace Krisis.PushOut

structure Sender where
  key : Nat
  /-- The VAPID public key, uncompressed: the browser's `applicationServerKey`. -/
  publicKey : ByteArray
  subject : String
  proxy : Option String := none
  caFile : Option String := none
  allowedHosts : Array String := WebPush.defaultHosts

/-- Whether a file's mode, in octal as `stat -c %a` prints it, lets its group or others read
    it. -/
def readableByOthers (octal : String) : Bool :=
  let digits := octal.trimAscii.toString
  let mode := digits.foldl (fun n c => n * 8 + (c.toNat - '0'.toNat)) 0
  !digits.isEmpty && digits.all (fun c => '0' ≤ c && c ≤ '7') && mode &&& 0o044 != 0

/-- Warn if the key file is readable by more than the user krisis runs as. Lean reads no file
    modes, so `stat` does; where it cannot, nothing is said. -/
def warnIfExposed (path : String) : IO Unit := do
  try
    let out ← IO.Process.output { cmd := "stat", args := #["-L", "-c", "%a", "--", path] }
    if out.exitCode == 0 && readableByOthers out.stdout then
      log "push" s!"{path} is readable by its group or others: `chmod 600 {path}`"
  catch _ => pure ()

/-- The sender of a configuration: its key read from its file. -/
def Sender.load (c : PushConfig) : IO Sender := do
  warnIfExposed c.vapidKeyFile
  let key ← match WebPush.parsePrivateKey (← IO.FS.readFile c.vapidKeyFile) with
    | .ok k => pure k
    | .error e => throw (IO.userError s!"{c.vapidKeyFile}: {e}")
  let some pub := P256.publicKey key | throw (IO.userError "the VAPID key has no public key")
  return { key, publicKey := P256.encodePoint pub, subject := c.subject, proxy := c.proxy
           caFile := c.caFile, allowedHosts := c.allowedHosts.getD WebPush.defaultHosts }

/-- Whether a device's endpoint is one krisis posts to: `https`, at an allowed host, on the
    default port. No braces or brackets, which no push service's endpoint has and which curl
    would otherwise expand into many requests. The host is a plain DNS name -- letters, digits,
    `.` and `-` -- so that what is compared with the allowed hosts is the host curl connects to,
    and not a string curl or a proxy would read another way. -/
def Sender.allows (s : Sender) (endpoint : String) : Bool :=
  endpoint.length ≤ 2000 &&
  !endpoint.any (fun (c : Char) => c.toNat ≤ 0x20 || c.toNat == 0x7f || "{}[]".contains c) &&
  match WebPush.audienceOf endpoint, WebPush.hostOf endpoint with
  | some aud, some host =>
    let port := ((aud.drop 8).toString.splitOn ":").drop 1
    (port == [] || port == ["443"]) && !host.isEmpty &&
      host.all (fun c => c.isAlphanum || c == '.' || c == '-') &&
      s.allowedHosts.any (WebPush.hostMatches · host)
  | _, _ => false

/-- What a push service made of a message. -/
inductive Delivery where
  | ok
  /-- The subscription is gone (404, 410): the device unsubscribed, or its browser was reset. -/
  | gone
  /-- Worth trying again later (a 429, a 5xx, no connection), or not. -/
  | failed (again : Bool) (why : String)
  deriving BEq, Repr

def deliveryOf (status : Nat) (body : String) : Delivery :=
  if status == 201 || status == 200 || status == 202 then .ok
  else if status == 404 || status == 410 then .gone
  else .failed (status == 429 || status ≥ 500) s!"HTTP {status}: {body.take 200}"

/-- Send one message to one device, kept by the push service for `ttl` seconds while the device
    is offline. `urgent` asks the push service to wake the device for it (`Urgency: high`). -/
def Sender.send (s : Sender) (sub : WebPush.Subscription) (payload : ByteArray) (ttl : Nat)
    (urgent : Bool) (now : Int) : IO Delivery := do
  if !s.allows sub.endpoint then return .failed false "the endpoint is not at a push service"
  let some audience := WebPush.audienceOf sub.endpoint | return .failed false "not an https URL"
  let body ← WebPush.encryptFresh sub payload
  let auth := WebPush.vapidAuthorization s.key s.publicKey audience s.subject (now + 12 * 3600)
  try
    let r ← Curl.request "POST" sub.endpoint
      [("TTL", toString ttl), ("Urgency", if urgent then "high" else "normal"),
       ("Content-Encoding", "aes128gcm"), ("Content-Type", "application/octet-stream"),
       ("Authorization", auth)]
      (bytes := some body) (proxy := s.proxy) (caFile := s.caFile) (timeoutSeconds := 15)
    return deliveryOf r.status r.body
  catch e =>
    return .failed true (toString e)

end Krisis.PushOut
