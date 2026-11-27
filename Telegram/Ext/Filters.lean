import Telegram.Helpers

/-!
# Filters

Predicates on updates, like `telegram.ext.filters`. Combine them with `&&&` (and), `|||` (or)
and `~~~` (not):

```
Filter.text &&& ~~~Filter.command
Filter.photo ||| Filter.video
```

Message filters look at `Update.effectiveMessage?` and are `false` for updates without a
message.
-/

namespace Telegram.Ext

/-- A predicate on updates. -/
structure Filter where
  test : Update → Bool

instance : AndOp Filter := ⟨fun a b => ⟨fun u => a.test u && b.test u⟩⟩
instance : OrOp Filter := ⟨fun a b => ⟨fun u => a.test u || b.test u⟩⟩
instance : Complement Filter := ⟨fun a => ⟨fun u => !a.test u⟩⟩

namespace Filter

/-- A filter on the effective message of the update. -/
def ofMessage (p : Message → Bool) : Filter :=
  ⟨fun u => match u.effectiveMessage? with
    | some m => p m
    | none => false⟩

/-- Matches every update. -/
def all : Filter := ⟨fun _ => true⟩

/-- Matches nothing. -/
def nothing : Filter := ⟨fun _ => false⟩

/-! ### Update kinds (PTB's `filters.UpdateType`) -/

/-- New incoming messages (not edits, not channel posts). -/
def message : Filter := ⟨fun u => u.message?.isSome⟩
/-- Edited messages. -/
def editedMessage : Filter := ⟨fun u => u.editedMessage?.isSome⟩
/-- New channel posts. -/
def channelPost : Filter := ⟨fun u => u.channelPost?.isSome⟩
/-- Edited channel posts. -/
def editedChannelPost : Filter := ⟨fun u => u.editedChannelPost?.isSome⟩
/-- New business messages. -/
def businessMessage : Filter := ⟨fun u => u.businessMessage?.isSome⟩
/-- Any kind of edit. -/
def edited : Filter :=
  ⟨fun u => u.editedMessage?.isSome || u.editedChannelPost?.isSome ||
    u.editedBusinessMessage?.isSome⟩

/-! ### Content -/

/-- Messages with text (including commands). -/
def text : Filter := ofMessage (·.text?.isSome)
/-- Messages starting with a bot command. -/
def command : Filter := ofMessage (·.botCommand?.isSome)
/-- Messages with a caption. -/
def caption : Filter := ofMessage (·.caption?.isSome)
def photo : Filter := ofMessage (·.photo?.isSome)
def video : Filter := ofMessage (·.video?.isSome)
def document : Filter := ofMessage (·.document?.isSome)
def audio : Filter := ofMessage (·.audio?.isSome)
def voice : Filter := ofMessage (·.voice?.isSome)
def videoNote : Filter := ofMessage (·.videoNote?.isSome)
def sticker : Filter := ofMessage (·.sticker?.isSome)
def animation : Filter := ofMessage (·.animation?.isSome)
def livePhoto : Filter := ofMessage (·.livePhoto?.isSome)
def location : Filter := ofMessage (·.location?.isSome)
def venue : Filter := ofMessage (·.venue?.isSome)
def contact : Filter := ofMessage (·.contact?.isSome)
def poll : Filter := ofMessage (·.poll?.isSome)
def dice : Filter := ofMessage (·.dice?.isSome)
def game : Filter := ofMessage (·.game?.isSome)
def story : Filter := ofMessage (·.story?.isSome)
def invoice : Filter := ofMessage (·.invoice?.isSome)
def successfulPayment : Filter := ofMessage (·.successfulPayment?.isSome)
def paidMedia : Filter := ofMessage (·.paidMedia?.isSome)
def checklist : Filter := ofMessage (·.checklist?.isSome)
def webAppData : Filter := ofMessage (·.webAppData?.isSome)
def passportData : Filter := ofMessage (·.passportData?.isSome)
def usersShared : Filter := ofMessage (·.usersShared?.isSome)
def chatShared : Filter := ofMessage (·.chatShared?.isSome)

/-- Messages with any kind of attachment. -/
def attachment : Filter :=
  photo ||| video ||| document ||| audio ||| voice ||| videoNote ||| sticker ||| animation |||
    livePhoto ||| location ||| venue ||| contact ||| poll ||| dice ||| game ||| story

/-- Messages that are replies. -/
def reply : Filter := ofMessage (·.replyToMessageRef?.isSome)
/-- Forwarded messages. -/
def forwarded : Filter := ofMessage (·.forwardOrigin?.isSome)
/-- Messages sent via an inline bot. -/
def viaBot : Filter := ofMessage (·.viaBot?.isSome)
/-- Messages that are part of a media group (album). -/
def mediaGroup : Filter := ofMessage (·.mediaGroupId?.isSome)
/-- Channel posts automatically forwarded to the linked discussion group. -/
def isAutomaticForward : Filter := ofMessage (·.isAutomaticForward?.getD false)
/-- Messages sent to a forum topic. -/
def isTopicMessage : Filter := ofMessage (·.isTopicMessage?.getD false)
/-- Messages with media covered by a spoiler. -/
def hasMediaSpoiler : Filter := ofMessage (·.hasMediaSpoiler?.getD false)
/-- Messages that cannot be forwarded. -/
def hasProtectedContent : Filter := ofMessage (·.hasProtectedContent?.getD false)

/-- Messages whose text is exactly one of `texts`. -/
def textIn (texts : List String) : Filter :=
  ofMessage fun m => match m.text? with
    | some t => texts.contains t
    | Option.none => false

/-- Messages whose text starts with `pre`. -/
def textStartsWith (pre : String) : Filter :=
  ofMessage fun m => match m.text? with
    | some t => Util.startsWith t pre
    | Option.none => false

/-- Messages whose text or caption contains `needle`. -/
def contains (needle : String) : Filter :=
  ofMessage fun m => match m.text? <|> m.caption? with
    | some t => Util.contains t needle
    | Option.none => false

/-- Messages whose text satisfies `p`. -/
def textMatches (p : String → Bool) : Filter :=
  ofMessage fun m => match m.text? with
    | some t => p t
    | Option.none => false

/-- Messages whose text has an entity of the given type, e.g. `"url"` or `"mention"`. -/
def entity (kind : String) : Filter :=
  ofMessage fun m => (m.entities?.getD #[]).any (·.«type» == kind)

/-- Messages whose caption has an entity of the given type. -/
def captionEntity (kind : String) : Filter :=
  ofMessage fun m => (m.captionEntities?.getD #[]).any (·.«type» == kind)

/-! ### Chats and users -/

/-- Messages in private chats. -/
def privateChat : Filter := ofMessage (·.chat.isPrivate)
/-- Messages in groups and supergroups. -/
def groups : Filter := ofMessage (·.chat.isGroup)
/-- Messages in channels. -/
def channel : Filter := ofMessage (·.chat.isChannel)
/-- Messages in forum supergroups. -/
def forum : Filter := ofMessage (·.chat.isForum?.getD false)

/-- Messages in one of the given chats. -/
def chat (ids : List Int) : Filter := ofMessage fun m => ids.contains m.chat.id

/-- Updates from one of the given users. -/
def user (ids : List Int) : Filter :=
  ⟨fun u => match u.effectiveUser? with
    | some usr => ids.contains usr.id
    | Option.none => false⟩

/-- Updates from users with one of the given usernames (without `@`, case-insensitive). -/
def username (names : List String) : Filter :=
  ⟨fun u => match u.effectiveUser?.bind (·.username?) with
    | some n => names.any (Helpers.lower · == Helpers.lower n)
    | Option.none => false⟩

/-- Updates from users whose language code starts with one of `codes` (e.g. `["en", "de"]`). -/
def language (codes : List String) : Filter :=
  ⟨fun u => match u.effectiveUser?.bind (·.languageCode?) with
    | some l => codes.any (Util.startsWith l ·)
    | Option.none => false⟩

/-- Updates sent by bots. -/
def fromBot : Filter :=
  ⟨fun u => match u.effectiveUser? with
    | some usr => usr.isBot
    | Option.none => false⟩

/-! ### Service messages (PTB's `filters.StatusUpdate`) -/

def newChatMembers : Filter := ofMessage (·.newChatMembers?.isSome)
def leftChatMember : Filter := ofMessage (·.leftChatMember?.isSome)
def newChatTitle : Filter := ofMessage (·.newChatTitle?.isSome)
def newChatPhoto : Filter := ofMessage (·.newChatPhoto?.isSome)
def deleteChatPhoto : Filter := ofMessage (·.deleteChatPhoto?.getD false)
def chatCreated : Filter :=
  ofMessage fun m => m.groupChatCreated?.getD false || m.supergroupChatCreated?.getD false ||
    m.channelChatCreated?.getD false
def pinnedMessage : Filter := ofMessage (·.pinnedMessageRef?.isSome)
def migrate : Filter :=
  ofMessage fun m => m.migrateToChatId?.isSome || m.migrateFromChatId?.isSome

/-- Any of the common service messages. -/
def statusUpdate : Filter :=
  newChatMembers ||| leftChatMember ||| newChatTitle ||| newChatPhoto ||| deleteChatPhoto |||
    chatCreated ||| pinnedMessage ||| migrate |||
    ofMessage (fun m => m.videoChatStarted?.isSome || m.videoChatEnded?.isSome ||
      m.videoChatScheduled?.isSome || m.videoChatParticipantsInvited?.isSome ||
      m.forumTopicCreated?.isSome || m.forumTopicClosed?.isSome ||
      m.forumTopicReopened?.isSome || m.forumTopicEdited?.isSome ||
      m.messageAutoDeleteTimerChanged?.isSome || m.writeAccessAllowed?.isSome ||
      m.proximityAlertTriggered?.isSome || m.boostAdded?.isSome ||
      m.chatBackgroundSet?.isSome || m.giveawayCreated?.isSome ||
      m.giveawayCompleted?.isSome)

end Filter

end Telegram.Ext
