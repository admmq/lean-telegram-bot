import Std.Data.HashMap
import Telegram

/-!
# Conversation bot

`/start` asks for your name and then your age; `/cancel` stops at any point.
Per-user data is kept in an `IO.Ref` that the step functions share.
-/

open Telegram Telegram.Ext

abbrev Names := IO.Ref (Std.HashMap Int String)

def askName (ctx : Context) : TelegramM Next := do
  discard <| ctx.reply "Hi! What is your name? Send /cancel to stop talking to me."
  return .goto "name"

def gotName (names : Names) (ctx : Context) : TelegramM Next := do
  let some user := ctx.user? | return .finish
  let name := Util.trim (ctx.text?.getD "")
  names.modify (·.insert user.id name)
  discard <| ctx.reply ("Nice to meet you, " ++ name ++ "! How old are you?")
  return .goto "age"

def gotAge (names : Names) (ctx : Context) : TelegramM Next := do
  let some user := ctx.user? | return .finish
  match (Util.trim (ctx.text?.getD "")).toNat? with
  | none =>
    discard <| ctx.reply "Please send your age as a number."
    return .stay
  | some age =>
    let name := ((← names.get).get? user.id).getD "stranger"
    discard <| ctx.reply ("Thank you, " ++ name ++ ". You are " ++ toString age ++ " years old.")
    return .finish

def cancel (ctx : Context) : TelegramM Next := do
  discard <| ctx.reply "Bye! I hope we can talk again some day."
  return .finish

def main : IO Unit := do
  let some token ← IO.getEnv "TELEGRAM_BOT_TOKEN"
    | throw (IO.userError "set the TELEGRAM_BOT_TOKEN environment variable")
  let names : Names ← IO.mkRef ∅
  let textOnly := Filter.text &&& ~~~Filter.command
  let conv : Conversation := {
    entryPoints := [Step.command "start" askName],
    states := [
      ("name", [Step.message textOnly (gotName names)]),
      ("age", [Step.message textOnly (gotAge names)])],
    fallbacks := [Step.command "cancel" cancel] }
  let handler ← conv.build
  (Application.new (Bot.new token) |>.addHandler handler).run
