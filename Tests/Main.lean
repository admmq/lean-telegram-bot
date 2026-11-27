import Telegram

/-!
# Tests

`lake exe tests` runs the offline tests: JSON decoding/encoding, helpers, request building,
error mapping, handler dispatch and conversations (with a mock transport).

With the local echo server running (`python Tests/echo_server.py`),
`lake exe tests --server http://127.0.0.1:8765` also tests the curl transport end to end.
-/

open Telegram Telegram.Ext
open Lean (Json)

/-! ## A tiny test harness -/

structure Tally where
  passed : Nat := 0
  failed : Nat := 0

abbrev TestM := StateT Tally IO

def check (name : String) (ok : Bool) (detail : String := "") : TestM Unit := do
  if ok then
    modify fun t => { t with passed := t.passed + 1 }
  else
    modify fun t => { t with failed := t.failed + 1 }
    IO.println ("FAIL " ++ name ++ (if detail.isEmpty then "" else ": " ++ detail))

def checkEq {α : Type} [BEq α] [ToString α] (name : String) (actual expected : α) : TestM Unit :=
  check name (actual == expected) ("expected " ++ toString expected ++ ", got " ++ toString actual)

def heading (title : String) : TestM Unit :=
  IO.println ("== " ++ title)

/-- Run a `TelegramM` action and return its result or error. -/
def tg {α : Type} (x : TelegramM α) : TestM (Except TelegramError α) := do
  let r ← (ExceptT.run x : IO (Except TelegramError α))
  pure r

def decode (α : Type) [Lean.FromJson α] (s : String) : Except String α := do
  let j ← Lean.Json.parse s
  Lean.fromJson? j

def compact {α : Type} [Lean.ToJson α] (a : α) : String :=
  (Lean.toJson a).compress

/-! ## Sample updates -/

def textUpdate (updateId : Nat) (text : String) (entities : String := "[]") : String :=
  "{\"update_id\": " ++ toString updateId ++ ", \"message\": {\"message_id\": " ++
    toString updateId ++ ", \"date\": 1700000000, " ++
    "\"chat\": {\"id\": 42, \"type\": \"private\", \"first_name\": \"Ann\"}, " ++
    "\"from\": {\"id\": 42, \"is_bot\": false, \"first_name\": \"Ann\", \"username\": \"ann\"}, " ++
    "\"text\": " ++ (Lean.toJson text).compress ++ ", \"entities\": " ++ entities ++ "}}"

def commandUpdate (updateId : Nat) (command : String) (rest : String := "") : String :=
  let entity := "[{\"type\": \"bot_command\", \"offset\": 0, \"length\": " ++
    toString (Util.utf16Length command) ++ "}]"
  textUpdate updateId (command ++ rest) entity

def updateJson : String := r#"{"update_id": 10, "message": {"message_id": 5, "date": 1700000000,
  "chat": {"id": 42, "type": "private", "first_name": "Ann"},
  "from": {"id": 42, "is_bot": false, "first_name": "Ann", "username": "ann", "language_code": "en"},
  "text": "/start@TestBot hello  world",
  "entities": [{"type": "bot_command", "offset": 0, "length": 14}],
  "reply_to_message": {"message_id": 4, "date": 1699999999,
    "chat": {"id": 42, "type": "private"}, "text": "earlier"},
  "forward_origin": {"type": "hidden_user", "date": 3, "sender_user_name": "Zed"},
  "some_future_field": {"x": 1}}}"#

def callbackJson (date : Nat) (data : String := "choice:1") : String :=
  "{\"update_id\": 11, \"callback_query\": {\"id\": \"q1\", \"chat_instance\": \"ci\", " ++
    "\"data\": " ++ (Lean.toJson data).compress ++ ", " ++
    "\"from\": {\"id\": 7, \"is_bot\": false, \"first_name\": \"Bob\"}, " ++
    "\"message\": {\"message_id\": 70, \"date\": " ++ toString date ++ ", " ++
    "\"chat\": {\"id\": -100123, \"type\": \"supergroup\", \"title\": \"G\"}}}}"

/-! ## Decoding -/

def testDecoding : TestM Unit := do
  heading "decoding"
  match decode Update updateJson with
  | .error e => check "decode update" false e
  | .ok u =>
    checkEq "update id" u.updateId 10
    match u.message? with
    | none => check "message present" false
    | some m =>
      checkEq "text" (m.text?.getD "") "/start@TestBot hello  world"
      checkEq "from" (m.fromUser?.bind (·.username?)) (some "ann")
      checkEq "chat type" m.chat.«type» "private"
      checkEq "reply_to_message (MessageRef)" (m.replyToMessage?.bind (·.text?)) (some "earlier")
      match m.forwardOrigin? with
      | some (.hiddenUser o) => checkEq "forward origin" o.senderUserName "Zed"
      | _ => check "forward origin union" false
      match m.botCommand? with
      | none => check "bot command" false
      | some c =>
        checkEq "command" c.command "start"
        checkEq "command username" c.botUsername? (some "TestBot")
        checkEq "command args" c.args.toList ["hello", "world"]
      -- encode and decode again
      match decode Update (compact u) with
      | .ok u' => checkEq "round trip" (u'.message?.bind (·.text?)) m.text?
      | .error e => check "round trip" false e
    checkEq "effective chat" (u.effectiveChat?.map (·.id)) (some 42)
    checkEq "effective user" (u.effectiveUser?.map (·.id)) (some 42)
    checkEq "effective message" (u.effectiveMessage?.map (·.messageId)) (some 5)
  -- callback query with an inaccessible message (date = 0)
  match decode Update (callbackJson 0) with
  | .error e => check "decode callback (inaccessible)" false e
  | .ok u =>
    match u.callbackQuery?.bind (·.message?) with
    | some (.inaccessible m) => checkEq "inaccessible message id" m.messageId 70
    | _ => check "inaccessible message" false
    checkEq "inaccessible: no effective message" (u.effectiveMessage?.map (·.messageId)) none
    checkEq "inaccessible: effective chat" (u.effectiveChat?.map (·.id)) (some (-100123))
    checkEq "callback: effective user" (u.effectiveUser?.map (·.id)) (some 7)
  match decode Update (callbackJson 1700000000) with
  | .error e => check "decode callback" false e
  | .ok u =>
    match u.callbackQuery?.bind (·.message?) with
    | some (.message m) => checkEq "accessible message id" m.messageId 70
    | _ => check "accessible message" false
    checkEq "callback: effective message" (u.effectiveMessage?.map (·.messageId)) (some 70)
  -- unions
  match decode ChatMember r#"{"status": "left", "user": {"id": 1, "is_bot": false, "first_name": "X"}}"# with
  | .ok (.left v) => checkEq "ChatMember.left" v.user.id 1
  | _ => check "ChatMember.left" false
  match decode ChatMember r#"{"status": "from_the_future", "user": {"id": 1, "is_bot": false, "first_name": "X"}}"# with
  | .ok (.unknown _) => check "unknown variant kept" true
  | _ => check "unknown variant kept" false
  match decode ReactionType r#"{"type": "emoji", "emoji": "👍"}"# with
  | .ok (.emoji r) => checkEq "ReactionType.emoji" r.emoji "👍"
  | _ => check "ReactionType.emoji" false
  match decode MessageOrBool "true" with
  | .ok (.bool true) => check "MessageOrBool true" true
  | _ => check "MessageOrBool true" false
  match decode User r#"{"id": 1, "first_name": "X"}"# with
  | .error _ => check "missing required field is an error" true
  | .ok _ => check "missing required field is an error" false

/-! ## Encoding -/

def testEncoding : TestM Unit := do
  heading "encoding"
  let kb : InlineKeyboardMarkup := { inlineKeyboard := #[#[InlineKeyboardButton.callback "A" "a"]] }
  checkEq "inline keyboard" (compact kb) r#"{"inline_keyboard":[[{"callback_data":"a","text":"A"}]]}"#
  checkEq "force reply constant" (compact (ReplyMarkup.forceReply {})) r#"{"force_reply":true}"#
  checkEq "remove keyboard constant" (compact (ReplyMarkup.removeKeyboard { selective? := some true }))
    r#"{"remove_keyboard":true,"selective":true}"#
  checkEq "scope tag" (compact (BotCommandScope.default {})) r#"{"type":"default"}"#
  checkEq "scope with chat id" (compact (BotCommandScope.chat { chatId := "@chan" }))
    r#"{"chat_id":"@chan","type":"chat"}"#
  checkEq "input media" (compact (InputMedia.photo { media := .fileId "XYZ", caption? := some "c" }))
    r#"{"caption":"c","media":"XYZ","type":"photo"}"#
  let article : InlineQueryResult := .article
    { id := "1", title := "T", inputMessageContent := .text { messageText := "hi" } }
  checkEq "inline result" (compact article)
    r#"{"id":"1","input_message_content":{"message_text":"hi"},"title":"T","type":"article"}"#
  checkEq "chat id" (compact (ChatId.id (-5))) "-5"
  checkEq "optional fields omitted" (compact ({ text := "x" } : KeyboardButton)) r#"{"text":"x"}"#
  checkEq "inaccessible date" (compact (MaybeInaccessibleMessage.inaccessible
    { chat := { id := 1, «type» := "private" }, messageId := 2 }))
    r#"{"chat":{"id":1,"type":"private"},"date":0,"message_id":2}"#

/-! ## Helpers -/

def testHelpers : TestM Unit := do
  heading "helpers"
  checkEq "markdown v1" (Helpers.escapeMarkdown "a_b*c[d`e") "a\\_b\\*c\\[d\\`e"
  checkEq "markdown v2" (Helpers.escapeMarkdown "Price: 1.5! (ok)" 2) "Price: 1\\.5\\! \\(ok\\)"
  checkEq "markdown v2 code" (Helpers.escapeMarkdown "a`b\\c*" 2 (some "code")) "a\\`b\\\\c*"
  checkEq "mention html" (Helpers.mentionHtml 5 "<Bob & Co>")
    "<a href=\"tg://user?id=5\">&lt;Bob &amp; Co&gt;</a>"
  checkEq "utf16 slice" (Util.utf16Slice "😀 hi there" 3 2) "hi"
  checkEq "utf16 length" (Util.utf16Length "😀a") 3
  checkEq "deep link" (Helpers.createDeepLinkedUrl "TestBot" (some "abc-1") |>.toOption)
    (some "https://t.me/TestBot?start=abc-1")
  checkEq "deep link group" (Helpers.createDeepLinkedUrl "TestBot" (some "x") (group := true) |>.toOption)
    (some "https://t.me/TestBot?startgroup=x")
  check "deep link invalid payload" (Helpers.createDeepLinkedUrl "TestBot" (some "a b") |>.toOption).isNone
  checkEq "trim" (Util.trim "  x y \n") "x y"
  checkEq "split" (Util.splitOn " a  b c ") ["a", "b", "c"]
  checkEq "contains" (Util.contains "hello world" "o w") true
  let msg : Message := { messageId := 9, date := 1, chat := { id := -1001234, «type» := "supergroup" } }
  checkEq "message link" msg.link? (some "https://t.me/c/1234/9")

/-! ## Requests (mock transport) -/

structure Call where
  method : String
  data : RequestData
  timeout : Nat

def lastSegment (url : String) : String :=
  (Util.splitOn url (· == '/')).getLast?.getD ""

def param? (rd : RequestData) (key : String) : Option String :=
  (rd.params.find? (·.1 == key)).map fun p => JsonUtil.toFormValue p.2

def okResult (result : String) : HttpResponse :=
  { status := 200, body := "{\"ok\": true, \"result\": " ++ result ++ "}" }

def messageResult : String :=
  r#"{"message_id": 1, "date": 1, "chat": {"id": 42, "type": "private"}, "text": "ok"}"#

def defaultRespond : String → HttpResponse
  | "getMe" => okResult r#"{"id": 99, "is_bot": true, "first_name": "Test", "username": "TestBot"}"#
  | "sendMediaGroup" => okResult ("[" ++ messageResult ++ "]")
  | "getUpdates" => okResult "[]"
  | "answerCallbackQuery" | "deleteWebhook" | "editMessageText" => okResult "true"
  | _ => okResult messageResult

def mockBot (calls : IO.Ref (Array Call)) (respond : String → HttpResponse)
    (defaults : Defaults := {}) : Bot :=
  { token := "TOKEN", defaults := defaults,
    transport := {
      post := fun url rd t => do
        calls.modify (·.push { method := lastSegment url, data := rd, timeout := t })
        pure (.ok (respond (lastSegment url)))
      download := fun _ _ => pure (.ok ByteArray.empty) } }

def lastCall (calls : IO.Ref (Array Call)) : TestM Call := do
  match (← calls.get).back? with
  | some c => pure c
  | none => pure { method := "<none>", data := {}, timeout := 0 }

def testRequests : TestM Unit := do
  heading "requests"
  let calls ← IO.mkRef (#[] : Array Call)
  let bot := mockBot calls defaultRespond (defaults := { parseMode := some "HTML" })
  match ← tg (bot.sendMessage 42 "hi") with
  | .ok m => checkEq "sendMessage result" m.messageId 1
  | .error e => check "sendMessage" false (toString e)
  let c ← lastCall calls
  checkEq "method name" c.method "sendMessage"
  checkEq "chat_id" (param? c.data "chat_id") (some "42")
  checkEq "default parse_mode" (param? c.data "parse_mode") (some "HTML")
  checkEq "JSON request" c.data.uploads.size 0
  discard <| tg (bot.sendMessage "@chan" "hi"
    (entities := some #[{ «type» := "bold", offset := 0, length := 2 }]))
  let c ← lastCall calls
  checkEq "username chat_id" (param? c.data "chat_id") (some "@chan")
  checkEq "no default parse_mode with entities" (param? c.data "parse_mode") none
  -- uploads
  discard <| tg (bot.sendPhoto 42 (InputFile.ofPath "pics/cat.jpg") (caption := some "c"))
  let c ← lastCall calls
  checkEq "upload count" c.data.uploads.size 1
  checkEq "upload field" (c.data.uploads.map (·.field)).toList ["photo"]
  checkEq "upload filename" (c.data.uploads.map (·.filename)).toList ["cat.jpg"]
  checkEq "no photo param" (param? c.data "photo") none
  discard <| tg (bot.sendPhoto 42 (.fileId "AgAD"))
  let c ← lastCall calls
  checkEq "file id param" (param? c.data "photo") (some "AgAD")
  checkEq "file id: no upload" c.data.uploads.size 0
  discard <| tg (bot.sendDocument 42 (.bytes "data".toUTF8 "d.txt")
    (thumbnail := some (InputFile.ofPath "thumb.jpg")))
  let c ← lastCall calls
  let thumb := (param? c.data "thumbnail").getD ""
  check "thumbnail uses attach://" (Util.startsWith thumb "attach://") thumb
  checkEq "document + thumbnail uploads" (c.data.uploads.map (·.field)).toList
    ["document", Util.dropChars thumb 9]
  let media : Array InputMedia := #[
    .photo { media := InputFile.ofPath "a.jpg" },
    .photo { media := InputFile.ofPath "a.jpg" },
    .photo { media := .fileId "F" }]
  match ← tg (bot.sendMediaGroup 42 media) with
  | .ok ms => checkEq "media group result" ms.size 1
  | .error e => check "media group" false (toString e)
  let c ← lastCall calls
  checkEq "media group: same file attached once" c.data.uploads.size 1
  let mediaJson := (param? c.data "media").getD ""
  check "media group: attach reference" (Util.contains mediaJson "attach://file") mediaJson
  check "media group: file id kept" (Util.contains mediaJson "\"F\"") mediaJson
  -- long polling adds its timeout to the request timeout
  discard <| tg (bot.getUpdates (offset := some 5) (timeout := some 50))
  let c ← lastCall calls
  checkEq "getUpdates offset" (param? c.data "offset") (some "5")
  checkEq "getUpdates request timeout" c.timeout 80
  -- raw calls
  discard <| tg (bot.callRaw "sendDice" [("chat_id", Lean.toJson (42 : Int))])
  let c ← lastCall calls
  checkEq "callRaw" c.method "sendDice"

/-! ## Error mapping -/

def errorOf (status : Nat) (body : String) : TestM (Except TelegramError User) := do
  let calls ← IO.mkRef (#[] : Array Call)
  tg (mockBot calls (fun _ => { status := status, body := body })).getMe

def testErrors : TestM Unit := do
  heading "errors"
  match ← errorOf 429 r#"{"ok":false,"error_code":429,"description":"Too Many Requests","parameters":{"retry_after":7}}"# with
  | .error (.retryAfter 7) => check "retry after" true
  | r => check "retry after" false (toString r.toOption.isSome)
  match ← errorOf 400 r#"{"ok":false,"error_code":400,"description":"Bad Request: chat not found"}"# with
  | .error (.badRequest d) => checkEq "bad request" d "Bad Request: chat not found"
  | _ => check "bad request" false
  match ← errorOf 403 r#"{"ok":false,"error_code":403,"description":"Forbidden"}"# with
  | .error (.forbidden _) => check "forbidden" true
  | _ => check "forbidden" false
  match ← errorOf 401 r#"{"ok":false,"error_code":401,"description":"Unauthorized"}"# with
  | .error (.invalidToken _) => check "invalid token" true
  | _ => check "invalid token" false
  match ← errorOf 409 r#"{"ok":false,"error_code":409,"description":"Conflict"}"# with
  | .error (.conflict _) => check "conflict" true
  | _ => check "conflict" false
  match ← errorOf 400 r#"{"ok":false,"error_code":400,"description":"migrated","parameters":{"migrate_to_chat_id":-1001}}"# with
  | .error (.chatMigrated id) => checkEq "chat migrated" id (-1001)
  | _ => check "chat migrated" false
  match ← errorOf 502 "<html>Bad Gateway</html>" with
  | .error (.network _) => check "bad gateway" true
  | _ => check "bad gateway" false
  match ← errorOf 200 r#"{"ok":true,"result":{"unexpected":1}}"# with
  | .error (.invalidResponse _) => check "undecodable result" true
  | _ => check "undecodable result" false
  let timeoutBot : Bot := { token := "T", transport := {
    post := fun _ _ _ => pure (.error (.timeout "too slow")),
    download := fun _ _ => pure (.error (.failed "no")) } }
  match ← tg timeoutBot.getMe with
  | .error (.timedOut _) => check "transport timeout" true
  | _ => check "transport timeout" false

/-! ## Application and handlers -/

def me : User := { id := 99, firstName := "Test", isBot := true, username? := some "TestBot" }

def testApplication : TestM Unit := do
  heading "application"
  let calls ← IO.mkRef (#[] : Array Call)
  let bot := mockBot calls defaultRespond
  let seen ← IO.mkRef (#[] : Array String)
  let app := Application.new bot
    |>.addHandler (Handler.command "start" fun ctx => do
        seen.modify (·.push ("start " ++ String.intercalate "," ctx.args.toList))
        discard <| ctx.reply "welcome")
    |>.addHandler (Handler.message (Filter.text &&& ~~~Filter.command) fun ctx =>
        seen.modify (·.push ("echo " ++ ctx.text?.getD "")))
    |>.addHandler (Handler.callbackQueryPrefix "choice:" fun ctx => do
        seen.modify (·.push "button")
        ctx.answerCallbackQuery (text := some "ok"))
    |>.addHandler (Handler.ofFilter Filter.all fun _ => seen.modify (·.push "group1")) (group := 1)
  let run (json : String) : TestM (Array String) := do
    seen.set #[]
    app.processUpdateJson me json
    seen.get
  checkEq "command + group 1" (← run updateJson).toList ["start hello,world", "group1"]
  let c ← lastCall calls
  checkEq "reply sent" (c.method, param? c.data "text", param? c.data "chat_id")
    ("sendMessage", some "welcome", some "42")
  checkEq "plain text" (← run (textUpdate 20 "hello")).toList ["echo hello", "group1"]
  checkEq "command for another bot" (← run (commandUpdate 21 "/start@OtherBot")).toList ["group1"]
  checkEq "unknown command" (← run (commandUpdate 22 "/nope")).toList ["group1"]
  checkEq "callback query" (← run (callbackJson 1 "choice:2")).toList ["button", "group1"]
  let c ← lastCall calls
  checkEq "callback answered" (c.method, param? c.data "callback_query_id", param? c.data "text")
    ("answerCallbackQuery", some "q1", some "ok")
  checkEq "callback without prefix" (← run (callbackJson 1 "other")).toList ["group1"]
  -- errors go to the error handlers and do not stop other groups
  let errors ← IO.mkRef (#[] : Array String)
  let app2 := Application.new bot
    |>.addHandler (Handler.ofFilter Filter.all fun _ => throw (TelegramError.other "boom"))
    |>.addHandler (Handler.ofFilter Filter.all fun _ => seen.modify (·.push "after")) (group := 1)
    |>.addErrorHandler (fun _ u e => errors.modify (·.push (toString (u.map (·.updateId)) ++ " " ++ toString e)))
  seen.set #[]
  app2.processUpdateJson me (textUpdate 30 "x")
  checkEq "error handler called" (← errors.get).toList ["(some 30) TelegramError: boom"]
  checkEq "later groups still run" (← seen.get).toList ["after"]

def testConversation : TestM Unit := do
  heading "conversation"
  let calls ← IO.mkRef (#[] : Array Call)
  let bot := mockBot calls defaultRespond
  let seen ← IO.mkRef (#[] : Array String)
  let textOnly := Filter.text &&& ~~~Filter.command
  let conv : Conversation := {
    entryPoints := [Step.command "order" fun _ => do
      seen.modify (·.push "order")
      pure (.goto "size")],
    states := [("size", [Step.message textOnly fun ctx => do
      seen.modify (·.push ("size " ++ ctx.text?.getD ""))
      pure .finish])],
    fallbacks := [Step.command "cancel" fun _ => do
      seen.modify (·.push "cancel")
      pure .finish] }
  let handler ← conv.build
  let app := Application.new bot |>.addHandler handler
  let run (json : String) : TestM Unit := app.processUpdateJson me json
  run (textUpdate 1 "large")        -- not in a conversation: ignored
  run (commandUpdate 2 "/order")
  run (textUpdate 3 "large")
  run (textUpdate 4 "again")        -- finished: ignored
  run (commandUpdate 5 "/order")
  run (commandUpdate 6 "/cancel")
  run (textUpdate 7 "small")        -- cancelled: ignored
  checkEq "conversation flow" (← seen.get).toList ["order", "size large", "order", "cancel"]

/-! ## curl transport (needs `python Tests/echo_server.py`) -/

def form? (r : Json) (key : String) : Option Json :=
  (JsonUtil.get? (α := Json) r "form").bind fun f => JsonUtil.get? (α := Json) f key

def str? (j : Option Json) (key : String) : Option String :=
  j.bind fun j => JsonUtil.get? (α := String) j key

def testTransport (server : String) : TestM Unit := do
  heading ("curl transport against " ++ server)
  let bot : Bot := { token := "T0K3N", baseUrl := server ++ "/bot", baseFileUrl := server ++ "/file/bot" }
  let tricky := "quote \" backslash \\ newline \n tab \t unicode ü😀 @start {x} %{http_code} -F"
  -- JSON body
  let rd : RequestData := ({} : RequestData).add "chat_id" (42 : Int) |>.add "text" tricky
  match ← tg (bot.callJson "sendMessage" rd) with
  | .error e => check "json request" false (toString e)
  | .ok r =>
    checkEq "method" (JsonUtil.get? (α := String) r "method") (some "sendMessage")
    checkEq "json content type" (JsonUtil.get? (α := String) r "content_type") (some "application/json")
    checkEq "user agent" (JsonUtil.get? (α := String) r "user_agent") (some "lean-telegram-bot")
    let body := JsonUtil.get? (α := Json) r "json"
    checkEq "json text round trip" (str? body "text") (some tricky)
    checkEq "json chat id" ((body.bind fun b => JsonUtil.get? (α := Int) b "chat_id")) (some 42)
  -- multipart with a local file, in-memory bytes and a nested attach:// upload
  let (h, path) ← IO.FS.createTempFile
  h.putStr "file body"
  h.flush
  let media : Array InputMedia := #[.document { media := .bytes "media body".toUTF8 "m.txt" }]
  let rd : RequestData := ({} : RequestData).add "chat_id" (42 : Int)
    |>.add "caption" tricky
    |>.addFile "document" (.path path (some "my pic;1 \"q\".txt"))
    |>.addFile "thumbnail" (.bytes "bytes body".toUTF8 "b.bin")
    |>.addWithFiles "media" media
  match ← tg (bot.callJson "sendDocument" rd) with
  | .error e => check "multipart request" false (toString e)
  | .ok r =>
    checkEq "multipart content type" (JsonUtil.get? (α := String) r "content_type")
      (some "multipart/form-data")
    checkEq "form chat_id" ((form? r "chat_id").bind (·.getStr?.toOption)) (some "42")
    checkEq "form caption round trip" ((form? r "caption").bind (·.getStr?.toOption)) (some tricky)
    -- curl ≥ 7.81 encodes `"` in file names as `%22`, like browsers do
    checkEq "file name" (str? (form? r "document") "filename") (some "my pic;1 %22q%22.txt")
    checkEq "file content" (str? (form? r "document") "content") (some "file body")
    checkEq "bytes content" (str? (form? r "thumbnail") "content") (some "bytes body")
    let mediaField := ((form? r "media").bind (·.getStr?.toOption)).getD ""
    let attachName := match InputFile.bytes "media body".toUTF8 "m.txt" with
      | f => f.attachName
    check "nested media references attach://" (Util.contains mediaField ("attach://" ++ attachName))
      mediaField
    checkEq "nested media content" (str? (form? r attachName) "content") (some "media body")
  try IO.FS.removeFile path catch _ => pure ()
  -- errors
  match ← tg (bot.callJson "failRetry" {}) with
  | .error (.retryAfter 3) => check "http 429" true
  | r => check "http 429" false (toString r.toOption.isSome)
  match ← tg (bot.callJson "failForbidden" {}) with
  | .error (.forbidden d) => checkEq "http 403" d "Forbidden: bot was blocked by the user"
  | _ => check "http 403" false
  match ← tg (bot.callJson "failGateway" {}) with
  | .error (.network _) => check "http 502" true
  | _ => check "http 502" false
  -- download
  let file : File := { fileId := "x", fileUniqueId := "y", filePath? := some "docs/a.txt" }
  match ← tg (bot.downloadFile file) with
  | .ok bytes => checkEq "download" (String.fromUTF8? bytes) (some "file:/file/botT0K3N/docs/a.txt")
  | .error e => check "download" false (toString e)
  -- nothing listening
  let dead : Bot := { token := "T", baseUrl := "http://127.0.0.1:1/bot", timeout := 5 }
  match ← tg dead.getMe with
  | .error (.network _) => check "connection refused" true
  | r => check "connection refused" false (toString r.toOption.isSome)

def main (args : List String) : IO UInt32 := do
  let server := match args with
    | ["--server", url] => some url
    | _ => none
  let tests : TestM Unit := do
    testDecoding
    testEncoding
    testHelpers
    testRequests
    testErrors
    testApplication
    testConversation
    if let some s := server then
      testTransport s
  let ((), tally) ← tests.run {}
  IO.println (toString tally.passed ++ " passed, " ++ toString tally.failed ++ " failed")
  pure (if tally.failed == 0 then 0 else 1)
