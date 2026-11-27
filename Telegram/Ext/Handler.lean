import Telegram.Ext.Filters

/-!
# Handlers

A `Handler` pairs a `Matcher` (does this update concern me?) with a callback, like the
handler classes of `telegram.ext` (`CommandHandler`, `MessageHandler`,
`CallbackQueryHandler`, ...). Callbacks receive a `Context` (PTB's `CallbackContext`).
-/

namespace Telegram.Ext

/-- What a callback receives (PTB's `CallbackContext`). -/
structure Context where
  /-- The bot, for calling API methods: `ctx.bot.sendMessage ...`. -/
  bot : Bot
  /-- The update being handled. -/
  update : Update
  /-- The bot's own user, from `getMe` at startup. -/
  me : User
  /-- The words after a command: `/start a b` gives `#["a", "b"]`. -/
  args : Array String := #[]

namespace Context

/-- The message of the update (`update.effective_message`). -/
def message? (ctx : Context) : Option Message := ctx.update.effectiveMessage?
/-- The chat of the update (`update.effective_chat`). -/
def chat? (ctx : Context) : Option Chat := ctx.update.effectiveChat?
/-- The user that caused the update (`update.effective_user`). -/
def user? (ctx : Context) : Option User := ctx.update.effectiveUser?
/-- The callback query of the update. -/
def callbackQuery? (ctx : Context) : Option CallbackQuery := ctx.update.callbackQuery?
/-- The inline query of the update. -/
def inlineQuery? (ctx : Context) : Option InlineQuery := ctx.update.inlineQuery?
/-- The text of the effective message. -/
def text? (ctx : Context) : Option String := ctx.message?.bind (·.text?)

/-- Send a text message to the chat of the update. Replies in the same forum topic. -/
def reply (ctx : Context) (text : String) (quote : Bool := false)
    (parseMode : Option String := none) (replyMarkup : Option ReplyMarkup := none) :
    TelegramM Message :=
  match ctx.message? with
  | some m => m.reply ctx.bot text (quote := quote) (parseMode := parseMode)
      (replyMarkup := replyMarkup)
  | none =>
    match ctx.chat? with
    | some c => ctx.bot.sendMessage c.id text (parseMode := parseMode) (replyMarkup := replyMarkup)
    | none => throw (TelegramError.other "this update has no chat to reply to")

/-- Answer the callback query of the update (does nothing for other updates). -/
def answerCallbackQuery (ctx : Context) (text : Option String := none)
    (showAlert : Option Bool := none) : TelegramM Unit := do
  if let some q := ctx.callbackQuery? then
    discard <| q.answer ctx.bot (text := text) (showAlert := showAlert)

end Context

/-- Decides whether an update should be handled, possibly enriching the context
(e.g. with command arguments). -/
structure Matcher where
  run : Context → IO (Option Context)

namespace Matcher

/-- A matcher from a pure predicate on the update. -/
def ofPredicate (p : Update → Bool) : Matcher :=
  ⟨fun ctx => pure (if p ctx.update then some ctx else none)⟩

/-- A matcher from a filter. -/
def ofFilter (f : Filter) : Matcher := ofPredicate f.test

/-- Both matchers must match; the second sees the context produced by the first. -/
def andThen (a b : Matcher) : Matcher :=
  ⟨fun ctx => do
    match ← a.run ctx with
    | some ctx' => b.run ctx'
    | none => pure none⟩

private def commandCheck (names : List String) (filter : Filter) (ctx : Context) :
    Option Context :=
  match ctx.update.effectiveMessage? with
  | none => none
  | some m =>
    match m.botCommand? with
    | none => none
    | some c =>
      let mine := match c.botUsername?, ctx.me.username? with
        | none, _ => true
        | some u, some me => Helpers.lower u == Helpers.lower me
        | some _, none => false
      if mine && names.any (fun n => Helpers.lower n == Helpers.lower c.command) &&
          filter.test ctx.update then
        some { ctx with args := c.args }
      else none

/-- Messages that start with one of the commands (without `/`); sets `Context.args`.
Commands addressed to another bot (`/start@OtherBot`) are ignored. -/
def commands (names : List String) (filter : Filter := Filter.all) : Matcher :=
  ⟨fun ctx => pure (commandCheck names filter ctx)⟩

/-- Updates with a message that passes the filter (PTB's `MessageHandler`). -/
def message (filter : Filter) : Matcher :=
  ofPredicate fun u => u.effectiveMessage?.isSome && filter.test u

/-- Callback queries whose data satisfies `pattern`. -/
def callbackQuery (pattern : String → Bool := fun _ => true) : Matcher :=
  ofPredicate fun u => match u.callbackQuery? with
    | some q => pattern (q.data?.getD "")
    | none => false

/-- Inline queries whose query text satisfies `pattern`. -/
def inlineQuery (pattern : String → Bool := fun _ => true) : Matcher :=
  ofPredicate fun u => match u.inlineQuery? with
    | some q => pattern q.query
    | none => false

end Matcher

/-- A matcher together with the callback to run when it matches. -/
structure Handler where
  matcher : Matcher
  callback : Context → TelegramM Unit

namespace Handler

/-- Handle the updates that satisfy a predicate (PTB's `TypeHandler`). -/
def ofPredicate (p : Update → Bool) (callback : Context → TelegramM Unit) : Handler :=
  ⟨Matcher.ofPredicate p, callback⟩

/-- Handle the updates that pass a filter. -/
def ofFilter (f : Filter) (callback : Context → TelegramM Unit) : Handler :=
  ⟨Matcher.ofFilter f, callback⟩

/-- Handle `/name` commands (PTB's `CommandHandler`). The words after the command are in
`Context.args`. -/
def command (name : String) (callback : Context → TelegramM Unit)
    (filter : Filter := Filter.all) : Handler :=
  ⟨Matcher.commands [name] filter, callback⟩

/-- Handle several commands with the same callback. -/
def commands (names : List String) (callback : Context → TelegramM Unit)
    (filter : Filter := Filter.all) : Handler :=
  ⟨Matcher.commands names filter, callback⟩

/-- Handle messages that pass the filter (PTB's `MessageHandler`). -/
def message (filter : Filter) (callback : Context → TelegramM Unit) : Handler :=
  ⟨Matcher.message filter, callback⟩

/-- Handle callback queries from inline keyboard buttons (PTB's `CallbackQueryHandler`).
`pattern` tests the callback data. -/
def callbackQuery (callback : Context → TelegramM Unit)
    (pattern : String → Bool := fun _ => true) : Handler :=
  ⟨Matcher.callbackQuery pattern, callback⟩

/-- Handle callback queries whose data starts with `pre`. -/
def callbackQueryPrefix (pre : String) (callback : Context → TelegramM Unit) : Handler :=
  ⟨Matcher.callbackQuery (Util.startsWith · pre), callback⟩

/-- Handle inline queries (PTB's `InlineQueryHandler`). -/
def inlineQuery (callback : Context → TelegramM Unit)
    (pattern : String → Bool := fun _ => true) : Handler :=
  ⟨Matcher.inlineQuery pattern, callback⟩

/-- Handle chosen inline results. -/
def chosenInlineResult (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.chosenInlineResult?.isSome) callback

/-- Handle shipping queries (payments). -/
def shippingQuery (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.shippingQuery?.isSome) callback

/-- Handle pre-checkout queries (payments). -/
def preCheckoutQuery (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.preCheckoutQuery?.isSome) callback

/-- Handle poll state updates. -/
def poll (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.poll?.isSome) callback

/-- Handle answers to non-anonymous polls. -/
def pollAnswer (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.pollAnswer?.isSome) callback

/-- Handle changes of the bot's own membership in chats (`my_chat_member`). -/
def myChatMember (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.myChatMember?.isSome) callback

/-- Handle changes of other members (`chat_member`; must be listed in `allowedUpdates`). -/
def chatMember (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.chatMember?.isSome) callback

/-- Handle join requests. -/
def chatJoinRequest (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.chatJoinRequest?.isSome) callback

/-- Handle reaction changes (`message_reaction`; must be listed in `allowedUpdates`). -/
def messageReaction (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.messageReaction?.isSome) callback

/-- Handle chat boost changes. -/
def chatBoost (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (fun u => u.chatBoost?.isSome || u.removedChatBoost?.isSome) callback

/-- Handle business connection updates. -/
def businessConnection (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.businessConnection?.isSome) callback

/-- Handle purchases of paid media. -/
def paidMediaPurchased (callback : Context → TelegramM Unit) : Handler :=
  ofPredicate (·.purchasedPaidMedia?.isSome) callback

end Handler

end Telegram.Ext
