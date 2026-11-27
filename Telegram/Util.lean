/-!
# Small string utilities

These helpers only rely on very stable parts of the Lean core library (`String.toList`,
`String.push`, list functions), so they keep working across Lean releases.
-/

namespace Telegram.Util

/-- Build a string from a list of characters. -/
def ofChars (cs : List Char) : String :=
  cs.foldl String.push ""

/-- `a` if it is `some`, otherwise `b`. -/
def orElse {α : Type} (a b : Option α) : Option α :=
  match a with
  | some x => some x
  | none => b

/-- Does `s` start with `pre`? -/
def startsWith (s pre : String) : Bool :=
  pre.toList.isPrefixOf s.toList

private def containsAux (needle : List Char) : List Char → Bool
  | [] => needle.isEmpty
  | c :: cs => needle.isPrefixOf (c :: cs) || containsAux needle cs

/-- Does `s` contain `needle` as a substring? -/
def contains (s needle : String) : Bool :=
  containsAux needle.toList s.toList

/-- Drop the first `n` characters. -/
def dropChars (s : String) (n : Nat) : String :=
  ofChars (s.toList.drop n)

/-- Keep the first `n` characters. -/
def takeChars (s : String) (n : Nat) : String :=
  ofChars (s.toList.take n)

private def flushWord (cur : List Char) (acc : List String) : List String :=
  if cur.isEmpty then acc else ofChars cur.reverse :: acc

private def splitAux (p : Char → Bool) : List Char → List Char → List String → List String
  | [], cur, acc => (flushWord cur acc).reverse
  | c :: cs, cur, acc =>
    if p c then splitAux p cs [] (flushWord cur acc) else splitAux p cs (c :: cur) acc

/-- Split `s` at characters satisfying `p` (whitespace by default), dropping empty pieces. -/
def splitOn (s : String) (p : Char → Bool := Char.isWhitespace) : List String :=
  splitAux p s.toList [] []

/-- Remove leading and trailing whitespace. -/
def trim (s : String) : String :=
  let cs := (s.toList.dropWhile Char.isWhitespace).reverse.dropWhile Char.isWhitespace
  ofChars cs.reverse

/-- Escape the characters that are special in HTML (`& < > " '`). -/
def escapeHtml (s : String) : String :=
  s.toList.foldl (fun acc c =>
    match c with
    | '&' => acc ++ "&amp;"
    | '<' => acc ++ "&lt;"
    | '>' => acc ++ "&gt;"
    | '"' => acc ++ "&quot;"
    | '\'' => acc ++ "&#x27;"
    | c => acc.push c) ""

/-- Number of UTF-16 code units used by a character. Telegram measures entity offsets and
lengths in UTF-16 code units. -/
def utf16Len (c : Char) : Nat :=
  if c.val < 0x10000 then 1 else 2

/-- Length of a string in UTF-16 code units. -/
def utf16Length (s : String) : Nat :=
  s.toList.foldl (fun n c => n + utf16Len c) 0

private def dropUtf16 : List Char → Nat → List Char
  | cs, 0 => cs
  | [], _ => []
  | c :: cs, n + 1 => dropUtf16 cs (n + 1 - utf16Len c)

private def takeUtf16 : List Char → Nat → List Char
  | _, 0 => []
  | [], _ => []
  | c :: cs, n + 1 => c :: takeUtf16 cs (n + 1 - utf16Len c)

/-- The part of `s` described by a UTF-16 `offset` and `length`, as in `MessageEntity`. -/
def utf16Slice (s : String) (offset length : Nat) : String :=
  ofChars (takeUtf16 (dropUtf16 s.toList offset) length)

end Telegram.Util
