/-!
# Errors and the `TelegramM` monad

Mirrors `telegram.error` from python-telegram-bot: every failed request is reported as a
`TelegramError`, and all API methods run in `TelegramM := ExceptT TelegramError IO`.
-/

namespace Telegram

/-- Errors reported by the Bot API or by the HTTP transport. -/
inductive TelegramError where
  /-- HTTP 400: the request was malformed or not allowed (most API errors). -/
  | badRequest (description : String)
  /-- HTTP 403: the bot lacks rights, e.g. it was blocked by the user or kicked from the chat. -/
  | forbidden (description : String)
  /-- HTTP 401/404: the bot token is invalid. -/
  | invalidToken (description : String)
  /-- HTTP 409: e.g. `getUpdates` is called while a webhook is set, or two instances poll. -/
  | conflict (description : String)
  /-- The group was migrated to a supergroup with the given chat id. -/
  | chatMigrated (newChatId : Int)
  /-- Flood control: retry after this many seconds. -/
  | retryAfter (seconds : Nat)
  /-- The request did not complete in time. -/
  | timedOut (description : String)
  /-- The transport failed or the server replied with an unexpected HTTP status. -/
  | network (description : String)
  /-- The server's reply could not be decoded. -/
  | invalidResponse (description : String)
  /-- Any other error, e.g. raised by user code with `throw (.other "...")`. -/
  | other (description : String)
  deriving Inhabited, BEq

namespace TelegramError

/-- A human-readable description of the error. -/
def description : TelegramError → String
  | .badRequest d => d
  | .forbidden d => d
  | .invalidToken d => d
  | .conflict d => d
  | .chatMigrated id => "Group migrated to supergroup. New chat id: " ++ toString id
  | .retryAfter s => "Flood control exceeded. Retry in " ++ toString s ++ " seconds"
  | .timedOut d => d
  | .network d => d
  | .invalidResponse d => d
  | .other d => d

/-- The name of the error kind, as in python-telegram-bot. -/
def kind : TelegramError → String
  | .badRequest _ => "BadRequest"
  | .forbidden _ => "Forbidden"
  | .invalidToken _ => "InvalidToken"
  | .conflict _ => "Conflict"
  | .chatMigrated _ => "ChatMigrated"
  | .retryAfter _ => "RetryAfter"
  | .timedOut _ => "TimedOut"
  | .network _ => "NetworkError"
  | .invalidResponse _ => "InvalidResponse"
  | .other _ => "TelegramError"

instance : ToString TelegramError where
  toString e := e.kind ++ ": " ++ e.description

end TelegramError

/-- The monad of all Bot API calls. `IO` actions lift into it automatically. -/
abbrev TelegramM := ExceptT TelegramError IO

/-- Run a `TelegramM` action in `IO`; a `TelegramError` becomes an `IO.userError`. -/
def TelegramM.toIO {α : Type} (x : TelegramM α) : IO α := do
  match ← ExceptT.run x with
  | .ok a => pure a
  | .error e => throw (IO.userError (toString e))

/-- Run `x`, returning its `TelegramError` instead of propagating it. -/
def TelegramM.attempt {α : Type} (x : TelegramM α) : TelegramM (Except TelegramError α) :=
  ExceptT.lift (ExceptT.run x)

end Telegram
