/-!
# Encodings

base64url, as JSON Web Tokens and PKCE use it, and the percent-encoding of a URL's query.
-/

namespace Krisis.Encoding

private def alphabet : Array Char :=
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_".toList.toArray

/-- base64url without padding (RFC 4648 §5). -/
def base64url (b : ByteArray) : String := Id.run do
  let mut out := ""
  let mut i := 0
  while i < b.size do
    let n := (b[i]!.toNat <<< 16) ||| ((b[i + 1]?.getD 0).toNat <<< 8) |||
      (b[i + 2]?.getD 0).toNat
    let rest := b.size - i
    let chars := if rest ≥ 3 then 4 else rest + 1
    for j in [0:chars] do
      out := out.push alphabet[(n >>> (18 - 6 * j)) &&& 63]!
    i := i + 3
  return out

/-- Inverse of `base64url`: the URL alphabet only, padding ignored, and no bits left over. -/
def unbase64url (s : String) : Option ByteArray := do
  let value (c : Char) : Option Nat :=
    if 'A' ≤ c && c ≤ 'Z' then some (c.toNat - 'A'.toNat)
    else if 'a' ≤ c && c ≤ 'z' then some (c.toNat - 'a'.toNat + 26)
    else if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat + 52)
    else if c == '-' then some 62
    else if c == '_' then some 63
    else none
  let mut acc := 0
  let mut bits := 0
  let mut out := ByteArray.empty
  for c in s.toList do
    if c == '=' then continue
    acc := (acc <<< 6) ||| (← value c)
    bits := bits + 6
    if bits ≥ 8 then
      bits := bits - 8
      out := out.push ((acc >>> bits) &&& 0xff).toUInt8
      acc := acc &&& ((1 <<< bits) - 1)
  if acc != 0 then none
  return out

/-- Percent-encoding for a query's names and values: everything but RFC 3986's unreserved
    characters, byte by byte of the UTF-8. -/
def percentEncode (s : String) : String :=
  s.toUTF8.foldl (fun out b =>
    let c := Char.ofNat b.toNat
    if c.isAlphanum && b < 128 || c == '-' || c == '.' || c == '_' || c == '~' then out.push c
    else
      let d := fun (n : Nat) => if n < 10 then Char.ofNat (48 + n) else Char.ofNat (55 + n)
      (out.push '%').push (d (b.toNat / 16)) |>.push (d (b.toNat % 16))) ""

/-- `k=v&…`, each percent-encoded. -/
def formEncode (fields : List (String × String)) : String :=
  "&".intercalate (fields.map fun (k, v) => percentEncode k ++ "=" ++ percentEncode v)

end Krisis.Encoding
