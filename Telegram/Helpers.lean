import Telegram.Methods

/-!
# Helpers

Ports of `telegram.helpers` (markup escaping, mentions, deep links), the `effective_*`
properties of `Update`, and convenience shortcuts such as `Message.reply` and
`CallbackQuery.answer`.
-/

open Lean (Json ToJson FromJson toJson fromJson?)

namespace Telegram

namespace Helpers

/-- Escape Telegram markup symbols (`telegram.helpers.escape_markdown`).

`version` is `1` (legacy Markdown) or `2` (MarkdownV2). For MarkdownV2, `entityType` can be
`"pre"`, `"code"` (only `\` and `` ` `` are escaped) or `"text_link"`, `"custom_emoji"`
(only `\` and `)` are escaped, for the link part). -/
def escapeMarkdown (text : String) (version : Nat := 1) (entityType : Option String := none) :
    String :=
  let special : List Char :=
    if version == 1 then "_*`[".toList
    else
      match entityType with
      | some "pre" | some "code" => "\\`".toList
      | some "text_link" | some "custom_emoji" => "\\)".toList
      | _ => "\\_*[]()~`>#+-=|{}.!".toList
  text.toList.foldl (fun acc c => if special.contains c then (acc.push '\\').push c else acc.push c) ""

/-- Escape text for `parse_mode` HTML. -/
def escapeHtml (text : String) : String :=
  Util.escapeHtml text

/-- An HTML mention of a user (`telegram.helpers.mention_html`). -/
def mentionHtml (userId : Int) (name : String) : String :=
  "<a href=\"tg://user?id=" ++ toString userId ++ "\">" ++ Util.escapeHtml name ++ "</a>"

/-- A Markdown mention of a user (`telegram.helpers.mention_markdown`). -/
def mentionMarkdown (userId : Int) (name : String) (version : Nat := 1) : String :=
  let link := "tg://user?id=" ++ toString userId
  if version == 1 then "[" ++ name ++ "](" ++ link ++ ")"
  else "[" ++ escapeMarkdown name 2 ++ "](" ++ link ++ ")"

private def isPayloadChar (c : Char) : Bool :=
  c.isAlphanum || c == '_' || c == '-'

/-- A deep link that starts the bot with `payload` (`telegram.helpers.create_deep_linked_url`).
With `group := true` the user is asked to add the bot to a group. -/
def createDeepLinkedUrl (botUsername : String) (payload : Option String := none)
    (group : Bool := false) : Except String String :=
  if botUsername.length ≤ 3 then .error "You must provide a valid bot username."
  else
    let base := "https://t.me/" ++ botUsername
    match payload with
    | none => .ok base
    | some "" => .ok base
    | some p =>
      if p.length > 64 then .error "The deep-linking payload must not exceed 64 characters."
      else if !p.toList.all isPayloadChar then
        .error "Only the following characters are allowed for deep-linked URLs: A-Z, a-z, 0-9, _ and -"
      else
        .ok (base ++ "?" ++ (if group then "startgroup" else "start") ++ "=" ++ p)

/-- ASCII lower-case. -/
def lower (s : String) : String :=
  Util.ofChars (s.toList.map Char.toLower)

end Helpers

/-! ## Messages -/

namespace MaybeInaccessibleMessage

/-- The chat of the message. -/
def chat : MaybeInaccessibleMessage → Chat
  | .message m => m.chat
  | .inaccessible m => m.chat

/-- The id of the message. -/
def messageId : MaybeInaccessibleMessage → Int
  | .message m => m.messageId
  | .inaccessible m => m.messageId

/-- The message, if it is accessible to the bot. -/
def message? : MaybeInaccessibleMessage → Option Message
  | .message m => some m
  | .inaccessible _ => none

end MaybeInaccessibleMessage

/-- A bot command at the start of a message, e.g. `/start@MyBot a b`. -/
structure ParsedCommand where
  /-- The command without the leading `/` and without the `@username` suffix. -/
  command : String
  /-- The bot username the command was addressed to, if any. -/
  botUsername? : Option String
  /-- The whitespace-separated words after the command. -/
  args : Array String
  deriving Inhabited

namespace Message

/-- The id of the chat the message belongs to. -/
def chatId (m : Message) : Int := m.chat.id

/-- The text covered by an entity of the message text. Telegram measures entity offsets in
UTF-16 code units; this takes care of that. -/
def parseEntity (m : Message) (e : MessageEntity) : String :=
  Util.utf16Slice (m.text?.getD "") e.offset.toNat e.length.toNat

/-- The text covered by an entity of the message caption. -/
def parseCaptionEntity (m : Message) (e : MessageEntity) : String :=
  Util.utf16Slice (m.caption?.getD "") e.offset.toNat e.length.toNat

/-- The entities of the text whose type is in `types` (all if `types` is empty), with the
text they cover. -/
def parseEntities (m : Message) (types : List String := []) : Array (MessageEntity × String) :=
  ((m.entities?.getD #[]).filter fun e => types.isEmpty || types.contains e.«type»).map
    fun e => (e, m.parseEntity e)

/-- The bot command the message starts with, if any. -/
def botCommand? (m : Message) : Option ParsedCommand :=
  match m.text?, m.entities? with
  | some text, some entities =>
    match entities.find? (fun e => e.«type» == "bot_command" && e.offset == 0) with
    | none => none
    | some e =>
      let raw := Util.utf16Slice text 0 e.length.toNat
      let body := Util.dropChars raw 1
      let (cmd, user) := match Util.splitOn body (· == '@') with
        | [c] => (c, none)
        | c :: u :: _ => (c, some u)
        | [] => ("", none)
      let rest := Util.ofChars (text.toList.drop raw.length)
      some { command := cmd, botUsername? := user, args := (Util.splitOn rest).toArray }
  | _, _ => none

/-- A `t.me` link to the message, for messages in supergroups and channels. -/
def link? (m : Message) : Option String :=
  if m.chat.«type» == "private" || m.chat.«type» == "group" then none
  else
    let msgId := toString m.messageId
    match m.chat.username? with
    | some u => some ("https://t.me/" ++ u ++ "/" ++ msgId)
    | none =>
      -- supergroup/channel ids are -100XXXXXXXXXX; the link uses XXXXXXXXXX
      let idStr := toString m.chat.id
      let internal := if Util.startsWith idStr "-100" then Util.dropChars idStr 4 else idStr
      some ("https://t.me/c/" ++ internal ++ "/" ++ msgId)

/-- Reply to the message in its chat (`Message.reply_text`). With `quote := true` the reply
quotes the original message. Messages in forum topics are answered in the same topic. -/
def reply (m : Message) (bot : Bot) (text : String) (quote : Bool := false)
    (parseMode : Option String := none) (replyMarkup : Option ReplyMarkup := none)
    (entities : Option (Array MessageEntity) := none)
    (linkPreviewOptions : Option LinkPreviewOptions := none) : TelegramM Message :=
  bot.sendMessage m.chat.id text
    (parseMode := parseMode)
    (entities := entities)
    (replyMarkup := replyMarkup)
    (linkPreviewOptions := linkPreviewOptions)
    (messageThreadId := if m.isTopicMessage?.getD false then m.messageThreadId? else none)
    (businessConnectionId := m.businessConnectionId?)
    (replyParameters := if quote then some { messageId := m.messageId } else none)

/-- Copy the message to another chat (`Message.copy`). -/
def copyTo (m : Message) (bot : Bot) (chatId : ChatId) : TelegramM MessageId :=
  bot.copyMessage chatId m.chat.id m.messageId

/-- Forward the message to another chat (`Message.forward`). -/
def forwardTo (m : Message) (bot : Bot) (chatId : ChatId) : TelegramM Message :=
  bot.forwardMessage chatId m.chat.id m.messageId

/-- Delete the message (`Message.delete`). -/
def delete (m : Message) (bot : Bot) : TelegramM Bool :=
  bot.deleteMessage m.chat.id m.messageId

/-- Edit the text of the message (`Message.edit_text`). -/
def editText (m : Message) (bot : Bot) (text : String) (parseMode : Option String := none)
    (replyMarkup : Option InlineKeyboardMarkup := none) : TelegramM MessageOrBool :=
  bot.editMessageText text (chatId := some m.chat.id) (messageId := some m.messageId)
    (parseMode := parseMode) (replyMarkup := replyMarkup)
    (businessConnectionId := m.businessConnectionId?)

end Message

/-! ## Users and chats -/

namespace User

/-- First and last name. -/
def fullName (u : User) : String :=
  match u.lastName? with
  | some l => u.firstName ++ " " ++ l
  | none => u.firstName

/-- `@username` if the user has one, otherwise the full name (`User.name`). -/
def name (u : User) : String :=
  match u.username? with
  | some n => "@" ++ n
  | none => u.fullName

/-- An HTML mention of the user. -/
def mentionHtml (u : User) (name : Option String := none) : String :=
  Helpers.mentionHtml u.id (name.getD u.fullName)

/-- A Markdown mention of the user. -/
def mentionMarkdown (u : User) (name : Option String := none) (version : Nat := 1) : String :=
  Helpers.mentionMarkdown u.id (name.getD u.fullName) version

end User

namespace Chat

/-- Is this a private chat? -/
def isPrivate (c : Chat) : Bool := c.«type» == "private"
/-- Is this a group or a supergroup? -/
def isGroup (c : Chat) : Bool := c.«type» == "group" || c.«type» == "supergroup"
/-- Is this a channel? -/
def isChannel (c : Chat) : Bool := c.«type» == "channel"

end Chat

/-! ## Updates -/

/-- The sender of an update: a user, or a chat that sent a message on its own behalf. -/
inductive Sender where
  | user (user : User)
  | chat (chat : Chat)
  deriving Inhabited

namespace Update

/-- The message of the update, whatever kind of update it is (`Update.effective_message`).
For callback queries this is the message with the button, if it is accessible. -/
def effectiveMessage? (u : Update) : Option Message :=
  u.message? <|> u.editedMessage? <|>
    (u.callbackQuery?.bind fun q => q.message?.bind MaybeInaccessibleMessage.message?) <|>
    u.channelPost? <|> u.editedChannelPost? <|> u.businessMessage? <|>
    u.editedBusinessMessage? <|> u.guestMessage?

/-- The user that sent the update (`Update.effective_user`). -/
def effectiveUser? (u : Update) : Option User :=
  match u.message? <|> u.editedMessage? <|> u.businessMessage? <|> u.editedBusinessMessage? <|>
      u.guestMessage? with
  | some m => m.fromUser?
  | none =>
    (u.channelPost?.bind (·.fromUser?)) <|>
    (u.editedChannelPost?.bind (·.fromUser?)) <|>
    (u.inlineQuery?.map (·.fromUser)) <|>
    (u.chosenInlineResult?.map (·.fromUser)) <|>
    (u.callbackQuery?.map (·.fromUser)) <|>
    (u.shippingQuery?.map (·.fromUser)) <|>
    (u.preCheckoutQuery?.map (·.fromUser)) <|>
    (u.pollAnswer?.bind (·.user?)) <|>
    (u.myChatMember?.map (·.fromUser)) <|>
    (u.chatMember?.map (·.fromUser)) <|>
    (u.chatJoinRequest?.map (·.fromUser)) <|>
    (u.messageReaction?.bind (·.user?)) <|>
    (u.businessConnection?.map (·.user)) <|>
    (u.purchasedPaidMedia?.map (·.fromUser)) <|>
    (u.managedBot?.map (·.user))

/-- The chat the update belongs to (`Update.effective_chat`). -/
def effectiveChat? (u : Update) : Option Chat :=
  match u.message? <|> u.editedMessage? <|> u.channelPost? <|> u.editedChannelPost? <|>
      u.businessMessage? <|> u.editedBusinessMessage? <|> u.guestMessage? with
  | some m => some m.chat
  | none =>
    (u.deletedBusinessMessages?.map (·.chat)) <|>
    (u.callbackQuery?.bind fun q => q.message?.map MaybeInaccessibleMessage.chat) <|>
    (u.myChatMember?.map (·.chat)) <|>
    (u.chatMember?.map (·.chat)) <|>
    (u.chatJoinRequest?.map (·.chat)) <|>
    (u.chatBoost?.map (·.chat)) <|>
    (u.removedChatBoost?.map (·.chat)) <|>
    (u.messageReaction?.map (·.chat)) <|>
    (u.messageReactionCount?.map (·.chat))

/-- The user or chat that sent the update (`Update.effective_sender`). -/
def effectiveSender? (u : Update) : Option Sender :=
  let senderChat : Option Chat :=
    match u.message? <|> u.editedMessage? <|> u.channelPost? <|> u.editedChannelPost? <|>
        u.businessMessage? <|> u.editedBusinessMessage? <|> u.guestMessage? with
    | some m => m.senderChat?
    | none => (u.pollAnswer?.bind (·.voterChat?)) <|> (u.messageReaction?.bind (·.actorChat?))
  match senderChat with
  | some c => some (Sender.chat c)
  | none => u.effectiveUser?.map Sender.user

end Update

/-! ## Queries -/

namespace CallbackQuery

/-- Answer the callback query (`CallbackQuery.answer`). Telegram shows a progress bar on the
button until the query is answered, so always answer it. -/
def answer (q : CallbackQuery) (bot : Bot) (text : Option String := none)
    (showAlert : Option Bool := none) (url : Option String := none) : TelegramM Bool :=
  bot.answerCallbackQuery q.id (text := text) (showAlert := showAlert) (url := url)

/-- Edit the text of the message with the button (`CallbackQuery.edit_message_text`). -/
def editMessageText (q : CallbackQuery) (bot : Bot) (text : String)
    (parseMode : Option String := none) (replyMarkup : Option InlineKeyboardMarkup := none) :
    TelegramM MessageOrBool :=
  match q.inlineMessageId?, q.message? with
  | some inlineId, _ =>
    bot.editMessageText text (inlineMessageId := some inlineId) (parseMode := parseMode)
      (replyMarkup := replyMarkup)
  | none, some m =>
    bot.editMessageText text (chatId := some m.chat.id) (messageId := some m.messageId)
      (parseMode := parseMode) (replyMarkup := replyMarkup)
  | none, none => throw (TelegramError.other "the callback query has no message to edit")

end CallbackQuery

namespace InlineQuery

/-- Answer the inline query (`InlineQuery.answer`). -/
def answer (q : InlineQuery) (bot : Bot) (results : Array InlineQueryResult)
    (cacheTime : Option Int := none) (isPersonal : Option Bool := none)
    (nextOffset : Option String := none) : TelegramM Bool :=
  bot.answerInlineQuery q.id results (cacheTime := cacheTime) (isPersonal := isPersonal)
    (nextOffset := nextOffset)

end InlineQuery

/-! ## Keyboards -/

namespace InlineKeyboardButton

/-- A button that sends `data` back to the bot as a callback query. -/
def callback (text data : String) : InlineKeyboardButton :=
  { text := text, callbackData? := some data }

/-- A button that opens a URL. -/
def link (text url : String) : InlineKeyboardButton :=
  { text := text, url? := some url }

end InlineKeyboardButton

/-- An inline keyboard from rows of buttons. -/
def InlineKeyboardMarkup.ofRows (rows : List (List InlineKeyboardButton)) : InlineKeyboardMarkup :=
  { inlineKeyboard := (rows.map List.toArray).toArray }

/-- A reply keyboard from rows of button texts. -/
def ReplyKeyboardMarkup.ofTexts (rows : List (List String)) (resize : Bool := true)
    (oneTime : Bool := false) : ReplyKeyboardMarkup :=
  { keyboard := (rows.map fun r => (r.map fun t => ({ text := t } : KeyboardButton)).toArray).toArray,
    resizeKeyboard? := some resize,
    oneTimeKeyboard? := some oneTime }

/-- Reply parameters that reply to the given message. -/
def ReplyParameters.ofMessage (m : Message) : ReplyParameters :=
  { messageId := m.messageId }

end Telegram
