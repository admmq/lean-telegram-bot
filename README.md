# Telegram Bot API for Lean 4

Lean 4 bindings for the complete [Telegram Bot API](https://core.telegram.org/bots/api)
(version 10.0), plus a small bot framework. Both are modelled on
[python-telegram-bot](https://github.com/python-telegram-bot/python-telegram-bot) (PTB).

* **All Bot API types** (278 objects, 22 union types) with JSON encoders and decoders.
* **All 176 Bot API methods** as `Bot.<methodName>`, with named optional arguments.
* **File uploads** from disk or memory, including media groups (`attach://`).
* **Errors** like PTB's: `badRequest`, `forbidden`, `retryAfter`, `chatMigrated`, ...
* **`Telegram.Ext`**: filters, command/message/callback handlers, conversations, long
  polling, error handlers and repeating jobs.

> **Status:** builds without errors or warnings on Lean 4.36.0, and the test suite passes
> (see [Tests](#tests)). It has not yet been run against Telegram with a real bot token.

## Requirements

* Lean 4 via [elan](https://github.com/leanprover/elan). The toolchain is pinned in
  `lean-toolchain` (`v4.36.0`); change it if you use another release.
* `curl` on the `PATH`. It ships with Windows 10+, macOS and most Linux distributions.
  Lean's standard library has no HTTPS client, so requests go through curl (see
  [Transport](#transport)).
* Python 3, only to regenerate the bindings.

## Quick start

```lean
import Telegram

open Telegram Telegram.Ext

def start (ctx : Context) : TelegramM Unit := do
  discard <| ctx.reply "Hi! Send me a message and I will repeat it."

def echo (ctx : Context) : TelegramM Unit := do
  if let some text := ctx.text? then
    discard <| ctx.reply text

def main : IO Unit := do
  let some token ← IO.getEnv "TELEGRAM_BOT_TOKEN"
    | throw (IO.userError "set TELEGRAM_BOT_TOKEN")
  let app := Application.new (Bot.new token)
    |>.addHandler (Handler.command "start" start)
    |>.addHandler (Handler.message (Filter.text &&& ~~~Filter.command) echo)
  app.run
```

Build and run the bundled examples (PowerShell shown; use `export` on Linux/macOS):

```powershell
lake build
$env:TELEGRAM_BOT_TOKEN = "123456:ABC..."   # from @BotFather
lake exe echobot          # Examples/EchoBot.lean
lake exe keyboardbot      # Examples/InlineKeyboard.lean
lake exe conversationbot  # Examples/ConversationBot.lean
lake exe rawbot           # Examples/RawBot.lean (no framework)
```

To use the library from another Lake project:

```toml
[[require]]
name = "telegram"
path = "../lean-telegram-bot"   # or: git = "<repository url>"
```

## Calling the API

Every method takes the bot first, then the required parameters, then optional named
parameters (all `Option`, defaulting to `none`):

```lean
def demo (bot : Bot) (chat : Int) : TelegramM Unit := do
  let msg ← bot.sendMessage chat "<b>Hello</b>" (parseMode := Constants.ParseMode.html)
  discard <| bot.sendPhoto chat (InputFile.ofPath "cat.jpg") (caption := "A cat")
  discard <| bot.sendChatAction chat Constants.ChatAction.typing
  match ← bot.editMessageText "Edited" (chatId := some chat) (messageId := some msg.messageId) with
  | .message m => IO.println s!"edited message {m.messageId}"
  | .bool _ => pure ()
```

* Methods return `TelegramM α`, which is `ExceptT TelegramError IO α`. `IO` actions lift
  into it. In `main`, use `TelegramM.toIO`, or `Application.run`.
* `ChatId` accepts an `Int` or a `String` (`"@channelname"`) through coercions.
* Methods that return "the edited Message, or True" return `MessageOrBool`.
* `Bot.callRaw "methodName" [("param", json)]` calls methods that are newer than these
  bindings; `Bot.downloadFile` / `Bot.downloadFileTo` fetch files returned by `getFile`.

### Naming conventions

| Bot API | Lean |
| --- | --- |
| `Message`, `InlineKeyboardButton` | same names, in namespace `Telegram` |
| `message_id` (required) | `messageId : Int` |
| `reply_markup` (optional) | `replyMarkup? : Option InlineKeyboardMarkup := none` |
| `from` | `fromUser` / `fromUser?` |
| `type` | `«type»` (escaped because it may be reserved) |
| Integer / String / Boolean / Float | `Int` / `String` / `Bool` / `Float` |
| dates, durations | `Int` (Unix time, seconds) |
| `Array of X` | `Array X` |
| `sendMessage` | `Bot.sendMessage`, so `bot.sendMessage ...` |

Objects are plain structures, so you build them with structure syntax; optional fields can
be left out:

```lean
let button : InlineKeyboardButton := { text := "Open", url? := "https://lean-lang.org" }
let keyboard := InlineKeyboardMarkup.ofRows [[button, InlineKeyboardButton.callback "Ping" "ping"]]
```

### Union types

Abstract API types are inductive types with one constructor per variant, e.g.
`ChatMember.administrator (value : ChatMemberAdministrator)`. Each variant structure coerces
to its union, and the JSON discriminator (`type`, `status`, `source`) is added
automatically. Unions also have an `unknown (json : Json)` constructor, so an update with a
variant introduced after these bindings were generated still decodes.

`ReplyMarkup` (the `reply_markup` of send methods) is a union of `InlineKeyboardMarkup`,
`ReplyKeyboardMarkup`, `ReplyKeyboardRemove` and `ForceReply`. `InputMedia` covers every
`InputMedia*` type; `InputPollMedia` and `InputPollOptionMedia` are aliases of it.

### Recursive fields

Lean structures cannot contain themselves, and `Message` is recursive
(`reply_to_message`, `pinned_message`, and a few service messages that contain a message).
Those fields store the raw JSON in a `MessageRef` (or `MaybeInaccessibleMessageRef`) and
have a decoding accessor next to them:

```lean
match msg.replyToMessage? with          -- decoded: Option Message
| some original => ...
| none => ...
-- the raw field is msg.replyToMessageRef? : Option MessageRef
```

### Files

`InputFile` is `.fileId id`, `.url url`, `.path path filename?` or `.bytes data filename`.
Uploads are sent as `multipart/form-data`; files nested in objects (media groups, stickers,
paid media, ...) are attached with `attach://` automatically.

### Errors

```lean
try
  discard <| bot.sendMessage chat "hi"
catch e =>
  match e with
  | .retryAfter s => IO.sleep (s * 1000).toUInt32
  | .forbidden _ => IO.println "the user blocked the bot"
  | _ => throw e
```

`TelegramError` has `badRequest`, `forbidden`, `invalidToken`, `conflict`,
`chatMigrated newChatId`, `retryAfter seconds`, `timedOut`, `network`, `invalidResponse`
and `other`. They are mapped from HTTP statuses the same way PTB does it.
`TelegramM.attempt` returns the error as a value instead.

### Defaults

```lean
let bot : Bot := { token := t, defaults := { parseMode := Constants.ParseMode.html } }
```

`Defaults` provides `parseMode` (not applied when explicit entities are passed),
`disableNotification`, `protectContent` and `linkPreviewOptions` for all methods.

## The framework (`Telegram.Ext`)

* **`Application`**: `addHandler h (group := 0)`, `addErrorHandler`, `addRepeatingJob`,
  `addOnceJob`, `runPolling`, `run`. Groups run in ascending order, and in each group the
  first matching handler runs, as in PTB. Options: `allowedUpdates`, `pollTimeout`,
  `dropPendingUpdates`, `concurrentUpdates`, `postInit`.
* **`Handler`**: `command`, `commands`, `message`, `callbackQuery`, `callbackQueryPrefix`,
  `inlineQuery`, `chosenInlineResult`, `shippingQuery`, `preCheckoutQuery`, `poll`,
  `pollAnswer`, `myChatMember`, `chatMember`, `chatJoinRequest`, `messageReaction`,
  `chatBoost`, `businessConnection`, `paidMediaPurchased`, and `ofPredicate` / `ofFilter`
  for anything else.
* **`Filter`**: combine with `&&&`, `|||` and `~~~`: `text`, `command`, `photo`, `video`,
  `document`, `privateChat`, `groups`, `user [ids]`, `chat [ids]`, `textIn`,
  `textStartsWith`, `contains`, `entity "url"`, `forwarded`, `reply`, `statusUpdate`, ...
* **`Context`**: `bot`, `update`, `me`, `args` (command arguments), plus `message?`,
  `chat?`, `user?`, `text?`, `reply`, `answerCallbackQuery`.
* **`Conversation`**: a state machine per chat/user (PTB's `ConversationHandler`). Its
  steps return `.goto "state"`, `.stay` or `.finish`; see `Examples/ConversationBot.lean`.
* **Webhooks**: there is no built-in HTTP server. With your own server, call `app.setup`
  once and pass each request body to `app.processUpdateJson`.

Helpers from `telegram.helpers` live in `Telegram.Helpers` (`escapeMarkdown`,
`mentionHtml`, `createDeepLinkedUrl`, ...), next to `Update.effectiveMessage?` /
`effectiveUser?` / `effectiveChat?` / `effectiveSender?` and shortcuts such as
`Message.reply`, `CallbackQuery.answer` and `InlineQuery.answer`.

## Transport

A `Transport` (PTB's `BaseRequest`) has two functions: `post` for API calls and
`download` for files. `Transport.curl` (the default) runs `curl --config -` and passes all
options, including the URL with the token, on standard input. The token therefore never
appears on a command line. Pass a full path with `Transport.curl "C:\\path\\curl.exe"`, or
provide your own implementation, e.g. an FFI binding to libcurl:

```lean
let bot : Bot := { token := t, transport := myTransport }
```

## Tests

```
lake exe tests                                  # offline tests (mock transport)
python Tests/echo_server.py                     # in a second terminal
lake exe tests --server http://127.0.0.1:8765   # also tests the curl transport
```

The offline tests cover JSON decoding and encoding (recursive messages, unions, unknown
variants), the helpers, request building (uploads, `attach://`, defaults), error mapping,
handler dispatch and conversations. The transport tests send real requests through curl to
the local echo server: JSON and multipart bodies, string escaping, file names, nested
uploads, HTTP errors and file downloads.

## Regenerating the bindings

`Telegram/Types.lean`, `Telegram/Methods.lean` and `Telegram/Constants.lean` are generated
from PTB's source code (read with Python's `ast` module; nothing is imported or run):

```
python codegen/gen.py ../python-telegram-bot/src/telegram
```

When Telegram releases a new Bot API version, update PTB and re-run the generator. The
configuration at the top of `codegen/gen.py` lists the places where PTB differs from the
plain API, such as convenience parameters and discriminator fields.

## Layout

| File | Contents |
| --- | --- |
| `Telegram/Util.lean` | string helpers, UTF-16 entity offsets, HTML escaping |
| `Telegram/Json.lean` | JSON helpers used by the generated instances |
| `Telegram/Basic.lean` | `ChatId`, `InputFile`, `HasInputFiles` |
| `Telegram/Error.lean` | `TelegramError`, `TelegramM` |
| `Telegram/Request.lean` | `RequestData`, `Transport`, the curl transport |
| `Telegram/Types.lean` | generated API types |
| `Telegram/Bot.lean` | `Bot`, `Defaults`, `Bot.call`, file downloads |
| `Telegram/Methods.lean` | generated API methods |
| `Telegram/Constants.lean` | generated constants (`Constants.ParseMode.html`, ...) |
| `Telegram/Helpers.lean` | ports of `telegram.helpers` and object shortcuts |
| `Telegram/Ext/*.lean` | filters, handlers, conversations, application |
| `Examples/*.lean` | runnable example bots |
| `Tests/Main.lean`, `Tests/echo_server.py` | test suite and local echo server |
| `codegen/gen.py` | the generator |

## Not included (compared to PTB)

* A webhook server, persistence (`user_data`/`chat_data`; keep state in an `IO.Ref`), a rate
  limiter, callback-data caching and Telegram Passport decryption.
* Regular expressions: filters and patterns take predicates (`String → Bool`) instead.
* Dates stay Unix timestamps and durations stay seconds (`Int`).
