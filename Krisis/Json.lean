import Lean.Data.Json

open Lean

namespace Krisis

/-- An optional field: absent and `null` are both `none`. -/
def optField {α : Type} [FromJson α] (j : Json) (k : String) : Except String (Option α) :=
  match j.getObjVal? k with
  | .ok .null | .error _ => pure none
  | .ok v => (fromJson? v : Except String α).map some |>.mapError (s!"'{k}': " ++ ·)

end Krisis
