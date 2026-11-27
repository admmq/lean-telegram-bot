import Telegram.Ext.Conversation

/-!
# Application

The `Application` dispatches updates to handlers, like `telegram.ext.Application`:

* Handlers live in numbered groups. Groups run in ascending order; in each group the first
  handler whose matcher accepts the update runs.
* `runPolling` fetches updates with long polling (`getUpdates`) and handles them one at a time
  (or concurrently with `concurrentUpdates := true`).
* Errors raised by callbacks go to the error handlers; by default they are printed to stderr.
* Jobs (PTB's `JobQueue`) run on background threads while polling.

```
def main : IO Unit := do
  let app := Application.new (Bot.new token)
    |>.addHandler (.command "start" fun ctx => discard <| ctx.reply "Hi!")
    |>.addHandler (.message (Filter.text &&& ~~~Filter.command) fun ctx =>
        discard <| ctx.reply (ctx.text?.getD ""))
  app.runPolling.toIO
```
-/

namespace Telegram.Ext

/-- An error raised while handling an update or running a job. -/
inductive AppError where
  | telegram (error : TelegramError)
  | io (error : IO.Error)

instance : ToString AppError where
  toString
    | .telegram e => toString e
    | .io e => "IO error: " ++ toString e

/-- An error handler gets the bot, the update being handled (none for jobs) and the error. -/
abbrev ErrorHandler := Bot → Option Update → AppError → TelegramM Unit

/-- The default error handler: print the error to stderr. -/
def printError : ErrorHandler := fun _ update err => do
  let where_ := match update with
    | some u => " while handling update " ++ toString u.updateId
    | none => ""
  IO.eprintln ("[telegram] error" ++ where_ ++ ": " ++ toString err)

/-- A job (PTB's `JobQueue`): runs `callback` after `first` seconds, then every `interval`
seconds (`interval = 0`: only once). -/
structure Job where
  name : String := "job"
  first : Nat := 0
  interval : Nat := 0
  callback : Bot → TelegramM Unit

/-- A bot application: a bot plus handlers, error handlers and jobs. -/
structure Application where
  bot : Bot
  /-- Handler groups, sorted by group number. -/
  groups : Array (Int × Array Handler) := #[]
  errorHandlers : Array ErrorHandler := #[]
  jobs : Array Job := #[]
  /-- Update types to receive, e.g. `#[Constants.UpdateType.message]`; `none` = Telegram's
  default (everything except `chat_member`, `message_reaction` and
  `message_reaction_count`). -/
  allowedUpdates : Option (Array String) := none
  /-- Long polling timeout in seconds. -/
  pollTimeout : Nat := 30
  /-- Drop the updates that arrived while the bot was not running. -/
  dropPendingUpdates : Bool := false
  /-- Handle updates in parallel (each on its own task) instead of one after another. -/
  concurrentUpdates : Bool := false
  /-- Run once after `getMe`, before polling starts (PTB's `post_init`). -/
  postInit : Bot → User → TelegramM Unit := fun _ _ => pure ()

namespace Application

/-- An application without handlers. -/
def new (bot : Bot) : Application := { bot := bot }

private def insertGroup (groups : Array (Int × Array Handler)) (group : Int) (h : Handler) :
    Array (Int × Array Handler) :=
  if groups.any (fun g => g.1 == group) then
    groups.map fun g => if g.1 == group then (g.1, g.2.push h) else g
  else
    let before := groups.filter (fun g => g.1 < group)
    let after := groups.filter (fun g => g.1 > group)
    before.push (group, #[h]) ++ after

/-- Add a handler to a group (default group 0). -/
def addHandler (app : Application) (h : Handler) (group : Int := 0) : Application :=
  { app with groups := insertGroup app.groups group h }

/-- Add several handlers to a group. -/
def addHandlers (app : Application) (hs : List Handler) (group : Int := 0) : Application :=
  hs.foldl (fun a h => a.addHandler h group) app

/-- Add an error handler. Without any, errors are printed to stderr. -/
def addErrorHandler (app : Application) (h : ErrorHandler) : Application :=
  { app with errorHandlers := app.errorHandlers.push h }

/-- Run `callback` every `interval` seconds, the first time after `first` seconds
(default: `interval`). -/
def addRepeatingJob (app : Application) (interval : Nat) (callback : Bot → TelegramM Unit)
    (first : Option Nat := none) (name : String := "job") : Application :=
  let job : Job :=
    { name := name, first := first.getD interval, interval := max interval 1, callback := callback }
  { app with jobs := app.jobs.push job }

/-- Run `callback` once, `delay` seconds after polling starts. -/
def addOnceJob (app : Application) (delay : Nat) (callback : Bot → TelegramM Unit)
    (name : String := "job") : Application :=
  let job : Job := { name := name, first := delay, interval := 0, callback := callback }
  { app with jobs := app.jobs.push job }

/-- Run a `TelegramM` action, catching both Telegram and IO errors. -/
def catchAll (x : TelegramM Unit) : IO (Option AppError) := do
  match ← EIO.toBaseIO (ExceptT.run x) with
  | .ok (.ok ()) => pure none
  | .ok (.error e) => pure (some (.telegram e))
  | .error e => pure (some (.io e))

/-- Pass an error to the error handlers. -/
def reportError (app : Application) (update : Option Update) (err : AppError) : IO Unit := do
  let handlers := if app.errorHandlers.isEmpty then #[printError] else app.errorHandlers
  for h in handlers do
    if let some e := (← catchAll (h app.bot update err)) then
      IO.eprintln ("[telegram] error in an error handler: " ++ toString e)

/-- Handle one update: in each group, run the first handler that matches. -/
def processUpdate (app : Application) (me : User) (u : Update) : IO Unit := do
  let ctx : Context := { bot := app.bot, update := u, me := me }
  for (_, handlers) in app.groups do
    for h in handlers do
      match ← EIO.toBaseIO (h.matcher.run ctx) with
      | .error e =>
        app.reportError (some u) (.io e)
        break
      | .ok none => continue
      | .ok (some ctx') =>
        if let some e := (← catchAll (h.callback ctx')) then
          app.reportError (some u) e
        break

/-- Decode a JSON update (e.g. the body of a webhook request) and handle it. -/
def processUpdateJson (app : Application) (me : User) (body : String) : IO Unit := do
  match Lean.Json.parse body with
  | .error e => app.reportError none (.telegram (.invalidResponse ("invalid update JSON: " ++ e)))
  | .ok j =>
    match (Lean.fromJson? j : Except String Update) with
    | .ok u => app.processUpdate me u
    | .error e => app.reportError none (.telegram (.invalidResponse ("cannot decode update: " ++ e)))

/-- Run a job until the process ends (or once). -/
def runJob (app : Application) (job : Job) : IO Unit := do
  IO.sleep (job.first * 1000).toUInt32
  repeat
    if let some e := (← catchAll (job.callback app.bot)) then
      app.reportError none e
    if job.interval == 0 then
      break
    IO.sleep (job.interval * 1000).toUInt32

/-- Call `getMe`, run `postInit` and start the jobs. Returns the bot's user.
`runPolling` does this itself; call it when you feed updates with `processUpdateJson`
(e.g. from your own webhook server). -/
def setup (app : Application) : TelegramM User := do
  let me ← app.bot.getMe
  app.postInit app.bot me
  for job in app.jobs do
    discard <| IO.asTask (app.runJob job) Task.Priority.dedicated
  pure me

/-- Seconds to wait after the n-th consecutive failure: 1, 2, 4, ... up to 30. -/
private def backoff (failures : Nat) : Nat :=
  min 30 (2 ^ (min failures 5))

/-- Fetch updates with long polling and handle them, until `stop` is set to `true`
(if given) or a fatal error (invalid token) occurs. Like PTB's `run_polling`, this first
removes a webhook, if one is set. -/
def runPolling (app : Application) (stop : Option (IO.Ref Bool) := none) : TelegramM Unit := do
  let _ ← app.bot.deleteWebhook (dropPendingUpdates := some app.dropPendingUpdates)
  let me ← app.setup
  IO.eprintln ("[telegram] polling as @" ++ me.username?.getD me.firstName)
  let mut offset : Int := 0
  let mut failures : Nat := 0
  repeat
    if let some flag := stop then
      if (← flag.get) then
        break
    let result ← TelegramM.attempt (app.bot.getUpdates
      (offset := some offset)
      (timeout := some (Int.ofNat app.pollTimeout))
      (allowedUpdates := app.allowedUpdates))
    match result with
    | .ok updates =>
      failures := 0
      for u in updates do
        if u.updateId + 1 > offset then
          offset := u.updateId + 1
        if app.concurrentUpdates then
          discard <| IO.asTask (app.processUpdate me u)
        else
          app.processUpdate me u
    | .error (.invalidToken d) =>
      throw (TelegramError.invalidToken d)
    | .error (.retryAfter s) =>
      IO.sleep ((s + 1) * 1000).toUInt32
    | .error e =>
      failures := failures + 1
      app.reportError none (.telegram e)
      IO.sleep (backoff failures * 1000).toUInt32

/-- `runPolling` for use in `main : IO Unit`. A fatal error ends the program with a message. -/
def run (app : Application) : IO Unit :=
  TelegramM.toIO (app.runPolling none)

end Application

end Telegram.Ext
