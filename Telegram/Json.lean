import Lean.Data.Json

/-!
# JSON helpers

Small combinators used by the generated `FromJson`/`ToJson` instances in `Telegram.Types`.
Telegram omits optional fields instead of sending `null`, so optional fields are decoded as
`none` when absent and are left out when encoding.
-/

open Lean (Json ToJson FromJson toJson fromJson?)

namespace Telegram.JsonUtil

/-- Decode the required field `key` of the JSON object `j`. -/
def req {α : Type} [FromJson α] (j : Json) (key : String) : Except String α :=
  match j.getObjVal? key with
  | .ok v =>
    match fromJson? v with
    | .ok a => .ok a
    | .error e => .error (key ++ ": " ++ e)
  | .error _ => .error ("missing field '" ++ key ++ "'")

/-- Decode the optional field `key` of the JSON object `j`; absent or `null` gives `none`. -/
def opt {α : Type} [FromJson α] (j : Json) (key : String) : Except String (Option α) :=
  match j.getObjVal? key with
  | .ok Lean.Json.null => .ok none
  | .ok v =>
    match fromJson? v with
    | .ok a => .ok (some a)
    | .error e => .error (key ++ ": " ++ e)
  | .error _ => .ok none

/-- The field `key` of `j` decoded as `α`, or `none` if it is absent or malformed. -/
def get? {α : Type} [FromJson α] (j : Json) (key : String) : Option α :=
  match opt j key with
  | .ok v => v
  | .error _ => none

/-- A key/value pair for `obj`. -/
def field {α : Type} [ToJson α] (key : String) (v : α) : Option (String × Json) :=
  some (key, toJson v)

/-- A key/value pair for `obj` that is left out when the value is `none`. -/
def optField {α : Type} [ToJson α] (key : String) (v : Option α) : Option (String × Json) :=
  match v with
  | some a => some (key, toJson a)
  | none => none

/-- Build a JSON object, skipping the `none` entries. -/
def obj (fields : List (Option (String × Json))) : Json :=
  Lean.Json.mkObj (fields.filterMap id)

/-- How a parameter is written in a `multipart/form-data` request: strings verbatim,
everything else as compact JSON. -/
def toFormValue (j : Json) : String :=
  match j with
  | Lean.Json.str s => s
  | _ => j.compress

end Telegram.JsonUtil
