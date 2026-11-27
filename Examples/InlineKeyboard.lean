import Telegram

/-!
# Inline keyboard

`/start` shows three buttons; pressing one edits the message to show the choice
(python-telegram-bot's `inlinekeyboard.py`).
-/

open Telegram Telegram.Ext

def start (ctx : Context) : TelegramM Unit := do
  let keyboard := InlineKeyboardMarkup.ofRows [
    [InlineKeyboardButton.callback "Option 1" "1", InlineKeyboardButton.callback "Option 2" "2"],
    [InlineKeyboardButton.callback "Option 3" "3"]]
  discard <| ctx.reply "Please choose:" (replyMarkup := some (ReplyMarkup.inlineKeyboard keyboard))

def button (ctx : Context) : TelegramM Unit := do
  let some query := ctx.callbackQuery? | return
  -- Telegram shows a loading indicator until the query is answered.
  discard <| query.answer ctx.bot
  let choice := query.data?.getD "?"
  discard <| query.editMessageText ctx.bot ("Selected option: " ++ choice)

def help (ctx : Context) : TelegramM Unit := do
  discard <| ctx.reply "Use /start to test this bot."

def main : IO Unit := do
  let some token ← IO.getEnv "TELEGRAM_BOT_TOKEN"
    | throw (IO.userError "set the TELEGRAM_BOT_TOKEN environment variable")
  let app := Application.new (Bot.new token)
    |>.addHandler (Handler.command "start" start)
    |>.addHandler (Handler.command "help" help)
    |>.addHandler (Handler.callbackQuery button)
  app.run
