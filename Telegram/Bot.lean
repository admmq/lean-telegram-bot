import Telegram.Types
import Telegram.Request
import Telegram.Error

/-!
# The `Bot`

A `Bot` holds the token, the HTTP transport and default values. Every Bot API method is a
function `Bot.<methodName>` (see `Telegram.Methods`), so with `bot : Bot` you can write
`bot.sendMessage chatId "Hello"`. Low-level access is available through `Bot.call` and
`Bot.callJson`.
-/

open Lean (Json ToJson FromJson toJson fromJson?)

namespace Telegram

/-- Default values used when a method argument is not given (PTB's `Defaults`). -/
structure Defaults where
  /-- Default `parse_mode` for texts and captions, e.g. `Constants.ParseMode.html`. It is not
  applied when explicit entities are passed. -/
  parseMode : Option String := none
  /-- Default `disable_notification`. -/
  disableNotification : Option Bool := none
  /-- Default `protect_content`. -/
  protectContent : Option Bool := none
  /-- Default `link_preview_options`. -/
  linkPreviewOptions : Option LinkPreviewOptions := none
  deriving Inhabited

/-- The parse mode to send: the explicit one, else the default unless entities are given. -/
def Defaults.parseModeFor (d : Defaults) (explicit : Option String) (entitiesGiven : Bool) :
    Option String :=
  match explicit with
  | some m => some m
  | none => if entitiesGiven then none else d.parseMode

/-- A Telegram bot. Create one with `Bot.new token` or with structure syntax to change the
defaults, e.g. `{ token := t, defaults := { parseMode := Constants.ParseMode.html } }`. -/
structure Bot where
  /-- The bot token from [@BotFather](https://t.me/BotFather). -/
  token : String
  /-- How HTTP requests are made. -/
  transport : Transport := Transport.curl
  /-- Base URL of the Bot API; change it to use a local Bot API server. -/
  baseUrl : String := "https://api.telegram.org/bot"
  /-- Base URL for downloading files. -/
  baseFileUrl : String := "https://api.telegram.org/file/bot"
  /-- Default argument values. -/
  defaults : Defaults := {}
  /-- Request timeout in seconds. Long polling adds its own timeout on top. -/
  timeout : Nat := 30

namespace Bot

/-- A bot with the given token and default settings. -/
def new (token : String) : Bot := { token := token }

/-- The URL of an API method. -/
def methodUrl (bot : Bot) (method : String) : String :=
  bot.baseUrl ++ bot.token ++ "/" ++ method

/-- Map an unsuccessful HTTP status to an error, like PTB's `BaseRequest`. -/
def errorOfStatus (status : Nat) (description : String) : TelegramError :=
  if status == 403 then .forbidden description
  else if status == 401 || status == 404 then .invalidToken description
  else if status == 400 then .badRequest description
  else if status == 409 then .conflict description
  else .network description

/-- Call an API method and return the raw `result` JSON. -/
def callJson (bot : Bot) (method : String) (rd : RequestData)
    (requestTimeout : Option Nat := none) : TelegramM Json := do
  let timeout := requestTimeout.getD bot.timeout
  let r ← EIO.toBaseIO (bot.transport.post (bot.methodUrl method) rd timeout)
  let resp ← match r with
    | .error e => throw (TelegramError.network (method ++ ": " ++ toString e))
    | .ok (.error (.timeout msg)) => throw (TelegramError.timedOut (method ++ ": " ++ msg))
    | .ok (.error (.failed msg)) => throw (TelegramError.network (method ++ ": " ++ msg))
    | .ok (.ok resp) => pure resp
  let httpError := "HTTP status " ++ toString resp.status
  match Lean.Json.parse resp.body with
  | .error _ =>
    if 200 ≤ resp.status ∧ resp.status < 300 then
      throw (TelegramError.invalidResponse (method ++ ": the response is not valid JSON"))
    else
      throw (errorOfStatus resp.status httpError)
  | .ok j =>
    let ok : Bool := (JsonUtil.get? (α := Bool) j "ok").getD false
    if ok then
      match j.getObjVal? "result" with
      | .ok result => pure result
      | .error _ => throw (TelegramError.invalidResponse (method ++ ": the response has no result"))
    else
      let description := (JsonUtil.get? (α := String) j "description").getD httpError
      match JsonUtil.get? (α := Json) j "parameters" with
      | some params =>
        match JsonUtil.get? (α := Int) params "migrate_to_chat_id" with
        | some newId => throw (TelegramError.chatMigrated newId)
        | none =>
          match JsonUtil.get? (α := Int) params "retry_after" with
          | some seconds => throw (TelegramError.retryAfter seconds.toNat)
          | none => throw (errorOfStatus resp.status description)
      | none => throw (errorOfStatus resp.status description)

/-- Call an API method and decode its result. All generated methods use this. -/
def call {α : Type} [FromJson α] (bot : Bot) (method : String) (rd : RequestData)
    (requestTimeout : Option Nat := none) : TelegramM α := do
  let j ← bot.callJson method rd requestTimeout
  match (fromJson? j : Except String α) with
  | .ok a => pure a
  | .error e => throw (TelegramError.invalidResponse (method ++ ": cannot decode the result: " ++ e))

/-- Call any API method with raw JSON parameters, e.g. one that is newer than this library
(PTB's `do_api_request`). -/
def callRaw (bot : Bot) (method : String) (params : List (String × Json)) : TelegramM Json :=
  bot.callJson method { params := params.toArray }

/-- The download URL of a file returned by `getFile`, if it has a `file_path`. -/
def fileUrl? (bot : Bot) (file : File) : Option String :=
  file.filePath?.map fun p => bot.baseFileUrl ++ bot.token ++ "/" ++ p

/-- Download a file returned by `getFile`. -/
def downloadFile (bot : Bot) (file : File) (requestTimeout : Option Nat := none) :
    TelegramM ByteArray := do
  let some url := bot.fileUrl? file
    | throw (TelegramError.other "the file has no file_path; get it with Bot.getFile")
  let r ← EIO.toBaseIO (bot.transport.download url (requestTimeout.getD (max bot.timeout 120)))
  match r with
  | .error e => throw (TelegramError.network ("download: " ++ toString e))
  | .ok (.error (.timeout msg)) => throw (TelegramError.timedOut ("download: " ++ msg))
  | .ok (.error (.failed msg)) => throw (TelegramError.network ("download: " ++ msg))
  | .ok (.ok bytes) => pure bytes

/-- Download a file returned by `getFile` and save it to `path`. -/
def downloadFileTo (bot : Bot) (file : File) (path : System.FilePath)
    (requestTimeout : Option Nat := none) : TelegramM Unit := do
  let bytes ← bot.downloadFile file requestTimeout
  IO.FS.writeBinFile path bytes

end Bot

end Telegram
