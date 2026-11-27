import Telegram.Util
import Telegram.Json
import Telegram.Basic
import Telegram.Error
import Telegram.Request
import Telegram.Constants
import Telegram.Types
import Telegram.Bot
import Telegram.Methods
import Telegram.Helpers
import Telegram.Ext

/-!
# Telegram Bot API for Lean 4

* `Telegram.Types`: all Bot API objects (`Message`, `Update`, `User`, ...) with JSON
  encoders/decoders.
* `Telegram.Methods`: all Bot API methods as `Bot.<methodName>`, e.g. `bot.sendMessage`.
* `Telegram.Constants`: the constants of the Bot API, e.g. `Constants.ParseMode.html`.
* `Telegram.Helpers`: markup escaping, mentions, deep links, `Update.effectiveMessage?`, ...
* `Telegram.Ext`: filters, handlers, conversations and a polling `Application`.
-/
