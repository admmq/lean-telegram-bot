import Std.Data.HashMap
import Telegram.Ext.Handler

/-!
# Conversations

A `Conversation` is a small state machine per chat and/or user, like PTB's
`ConversationHandler`. Each `Step` matches updates and returns the `Next` state:

```
let conv : Conversation := {
  entryPoints := [Step.command "order" askSize]
  states := [
    ("size", [Step.message Filter.text askColor]),
    ("color", [Step.message Filter.text confirm])]
  fallbacks := [Step.command "cancel" cancel] }
let handler ← conv.build
```
-/

namespace Telegram.Ext

/-- What a conversation step decides. -/
inductive Next where
  /-- Stay in the current state. Returned by an entry point, the conversation does not start. -/
  | stay
  /-- Move to the given state. -/
  | goto (state : String)
  /-- End the conversation (PTB's `ConversationHandler.END`). -/
  | finish
  deriving Inhabited, BEq

/-- One step of a conversation: a matcher and a callback that picks the next state. -/
structure Step where
  matcher : Matcher
  run : Context → TelegramM Next

namespace Step

/-- A step for the command `/name`. -/
def command (name : String) (run : Context → TelegramM Next) (filter : Filter := Filter.all) :
    Step :=
  ⟨Matcher.commands [name] filter, run⟩

/-- A step for messages that pass the filter. -/
def message (filter : Filter) (run : Context → TelegramM Next) : Step :=
  ⟨Matcher.message filter, run⟩

/-- A step for callback queries whose data satisfies `pattern`. -/
def callbackQuery (run : Context → TelegramM Next) (pattern : String → Bool := fun _ => true) :
    Step :=
  ⟨Matcher.callbackQuery pattern, run⟩

/-- A step from any matcher. -/
def ofMatcher (m : Matcher) (run : Context → TelegramM Next) : Step :=
  ⟨m, run⟩

end Step

/-- A conversation definition (PTB's `ConversationHandler`). -/
structure Conversation where
  /-- Steps that can start the conversation. -/
  entryPoints : List Step
  /-- The steps available in each state. -/
  states : List (String × List Step)
  /-- Steps tried in every state when no state step matches (e.g. `/cancel`). -/
  fallbacks : List Step := []
  /-- Keep a separate conversation per chat. -/
  perChat : Bool := true
  /-- Keep a separate conversation per user. -/
  perUser : Bool := true
  /-- Let entry points restart a running conversation. -/
  allowReentry : Bool := false

namespace Conversation

/-- The key of the conversation an update belongs to, if it can be determined. -/
def key (c : Conversation) (u : Update) : Option String :=
  let chat : Option Int := if c.perChat then u.effectiveChat?.map (·.id) else none
  let user : Option Int := if c.perUser then u.effectiveUser?.map (·.id) else none
  if (c.perChat && chat.isNone) || (c.perUser && user.isNone) then none
  else some (toString (chat.getD 0) ++ ":" ++ toString (user.getD 0))

/-- The steps to try in a state (`none` means: not in a conversation). -/
def candidates (c : Conversation) (state : Option String) : List Step :=
  match state with
  | none => c.entryPoints
  | some s =>
    let inState := (c.states.lookup s).getD []
    (if c.allowReentry then c.entryPoints else []) ++ inState ++ c.fallbacks

private partial def findStep : List Step → Context → IO (Option (Step × Context))
  | [], _ => pure none
  | s :: rest, ctx => do
    match ← s.matcher.run ctx with
    | some ctx' => pure (some (s, ctx'))
    | none => findStep rest ctx

/-- Turn the conversation into a handler. The state of each conversation is kept in memory. -/
def build (c : Conversation) : IO Handler := do
  let store ← IO.mkRef (∅ : Std.HashMap String String)
  let select (ctx : Context) : IO (Option (String × Step × Context)) := do
    match c.key ctx.update with
    | none => pure none
    | some k =>
      let state := (← store.get).get? k
      match ← findStep (c.candidates state) ctx with
      | some (s, ctx') => pure (some (k, s, ctx'))
      | none => pure none
  let matcher : Matcher := ⟨fun ctx => do
    match ← select ctx with
    | some (_, _, ctx') => pure (some ctx')
    | none => pure none⟩
  let callback : Context → TelegramM Unit := fun ctx => do
    match ← select ctx with
    | none => pure ()
    | some (k, s, ctx') =>
      match ← s.run ctx' with
      | .stay => pure ()
      | .goto st => store.modify (·.insert k st)
      | .finish => store.modify (·.erase k)
  pure { matcher := matcher, callback := callback }

end Conversation

end Telegram.Ext
