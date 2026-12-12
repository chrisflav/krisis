/-!
# Outbound HTTPS

`Std.Http` is a server only and Lean has no TLS, so the few requests krisis makes -- to its
identity provider -- go through the `curl` binary. The body is written to curl's standard input
as a config file (`--config -`), never to its arguments, so a client secret or an authorization
code does not show up in `ps`.
-/

namespace Krisis.Curl

structure Response where
  status : Nat
  body : String

/-- A string in curl's config syntax: double-quoted, with backslash escapes. -/
def configQuote (s : String) : String :=
  let esc (c : Char) : String := match c with
    | '\\' => "\\\\" | '"' => "\\\"" | '\n' => "\\n" | '\r' => "\\r" | '\t' => "\\t"
    | c => c.toString
  "\"" ++ String.join (s.toList.map esc) ++ "\""

/-- One request, redirects not followed. The caller checks that the URL is `https`. -/
def request (method url : String) (headers : List (String × String) := [])
    (body : Option String := none) (timeoutSeconds : Nat := 20) : IO Response := do
  let config := String.join (headers.map fun (k, v) => s!"header = {configQuote s!"{k}: {v}"}\n")
    ++ (body.map fun b => s!"data-binary = {configQuote b}\n").getD ""
  -- `-q` first: no `.curlrc` of the user it runs as may add `-k`, `-L` or a proxy.
  let args := #["-q", "-sS", "--proto", "=https,http", "--proto-redir", "=https",
    "--max-time", toString timeoutSeconds, "--max-filesize", "1048576",
    "-X", method, "-w", "\n%{http_code}", "--config", "-", url]
  let child ← IO.Process.spawn {
    cmd := "curl", args, stdin := .piped, stdout := .piped, stderr := .piped }
  -- The handle is closed when it is dropped at the end of this block, which ends curl's input.
  let child ← do
    let (stdin, child) ← child.takeStdin
    stdin.putStr config
    stdin.flush
    pure child
  let stderrTask ← IO.asTask child.stderr.readToEnd .dedicated
  let stdout ← child.stdout.readToEnd
  let stderr ← IO.ofExcept stderrTask.get
  let exitCode ← child.wait
  if exitCode != 0 then
    throw (IO.userError s!"curl {url}: exit {exitCode}: {stderr.trimAscii}")
  let lines := stdout.splitOn "\n"
  let status := (lines.getLast?.bind (·.trimAscii.toString.toNat?)).getD 0
  return { status, body := "\n".intercalate lines.dropLast }

end Krisis.Curl
