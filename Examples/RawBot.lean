import Telegram

/-!
# Using the Bot API directly

No `Telegram.Ext` here: a hand-written `getUpdates` loop that answers text messages.
`/json` replies with the raw update, which is handy for exploring the API.
-/

open Telegram

def handle (bot : Bot) (u : Update) : TelegramM Unit := do
  let some msg := u.message? | return
  let some text := msg.text? | return
  if text == "/json" then
    let json := (Lean.toJson u).pretty
    discard <| bot.sendMessage msg.chat.id (Util.takeChars json 4000)
  else
    discard <| bot.sendMessage msg.chat.id ("You said: " ++ text)
      (replyParameters := some (ReplyParameters.ofMessage msg))

def main : IO Unit := do
  let some token ← IO.getEnv "TELEGRAM_BOT_TOKEN"
    | throw (IO.userError "set the TELEGRAM_BOT_TOKEN environment variable")
  let bot := Bot.new token
  TelegramM.toIO do
    let me ← bot.getMe
    IO.println ("Logged in as @" ++ me.username?.getD me.firstName)
    let mut offset : Int := 0
    repeat
      let updates ← bot.getUpdates (offset := some offset) (timeout := some 30)
      for u in updates do
        offset := max offset (u.updateId + 1)
        -- one failing update should not stop the loop
        match ← TelegramM.attempt (handle bot u) with
        | .ok () => pure ()
        | .error e => IO.eprintln ("error: " ++ toString e)
