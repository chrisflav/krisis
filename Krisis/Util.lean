import Std.Time

namespace Krisis

def nowSeconds : IO Int := do
  return (← Std.Time.Timestamp.now).toSecondsSinceUnixEpoch.val

def log (component msg : String) : IO Unit :=
  IO.eprintln s!"[krisis:{component}] {msg}"

def hexOf (b : ByteArray) : String :=
  b.foldl (fun s x =>
    let d := fun (n : Nat) => if n < 10 then Char.ofNat (48 + n) else Char.ofNat (87 + n)
    s.push (d (x.toNat / 16)) |>.push (d (x.toNat % 16))) ""

/-- 16 random bytes, in hex: a decision's id. -/
def randomId : IO String := return hexOf (← IO.getRandomBytes 16)

end Krisis
