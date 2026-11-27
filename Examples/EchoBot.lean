import Telegram

/-!
# Echo bot

Repeats every text message. Run it with

```
TELEGRAM_BOT_TOKEN=123:abc lake exe echobot
```
-/

open Telegram Telegram.Ext

def start (ctx : Context) : TelegramM Unit := do
  let name := (ctx.user?.map (·.firstName)).getD "there"
  discard <| ctx.reply ("Hi " ++ name ++ "! Send me a message and I will repeat it.")

def help (ctx : Context) : TelegramM Unit := do
  discard <| ctx.reply "Use /start to test this bot."

def echo (ctx : Context) : TelegramM Unit := do
  if let some text := ctx.text? then
    discard <| ctx.reply text

def main : IO Unit := do
  let some token ← IO.getEnv "TELEGRAM_BOT_TOKEN"
    | throw (IO.userError "set the TELEGRAM_BOT_TOKEN environment variable")
  let app := Application.new (Bot.new token)
    |>.addHandler (Handler.command "start" start)
    |>.addHandler (Handler.command "help" help)
    |>.addHandler (Handler.message (Filter.text &&& ~~~Filter.command) echo)
  app.run
