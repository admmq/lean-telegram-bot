import Telegram.Util
import Telegram.Json

/-!
# Basic Bot API values

`ChatId` ("Integer or String" in the Bot API) and `InputFile` (a file to send), which the
generated types build on.
-/

open Lean (Json ToJson FromJson toJson fromJson?)

namespace Telegram

/-- Unique identifier for the target chat, or the username of a channel or supergroup
(in the format `@channelusername`).

Integers and strings coerce to `ChatId`, so `bot.sendMessage msg.chat.id "hi"` and
`bot.sendMessage "@mychannel" "hi"` both work. -/
inductive ChatId where
  | id (id : Int)
  | username (username : String)
  deriving Inhabited, BEq

instance : ToJson ChatId where
  toJson
    | .id i => toJson i
    | .username u => toJson u

instance : FromJson ChatId where
  fromJson? j :=
    match j.getInt? with
    | .ok i => .ok (ChatId.id i)
    | .error _ => ChatId.username <$> j.getStr?

instance : Coe Int ChatId := ⟨ChatId.id⟩
instance : Coe String ChatId := ⟨ChatId.username⟩
instance {n : Nat} : OfNat ChatId n := ⟨ChatId.id n⟩

instance : ToString ChatId where
  toString
    | .id i => toString i
    | .username u => u

/-- A file to send.

* `fileId`: a file that is already stored on the Telegram servers (recommended when resending).
* `url`: an HTTP URL; Telegram downloads the file itself.
* `path`: upload a local file. The optional `filename` overrides the name sent to Telegram.
* `bytes`: upload in-memory data under the given file name.

<https://core.telegram.org/bots/api#inputfile> -/
inductive InputFile where
  | fileId (id : String)
  | url (url : String)
  | path (path : System.FilePath) (filename : Option String)
  | bytes (data : ByteArray) (filename : String)
  deriving Inhabited

namespace InputFile

/-- Upload a local file. -/
def ofPath (path : System.FilePath) (filename : Option String := none) : InputFile :=
  InputFile.path path filename

/-- Does sending this file require a `multipart/form-data` upload? -/
def isUpload : InputFile → Bool
  | .path .. => true
  | .bytes .. => true
  | _ => false

/-- The file name reported to Telegram for an upload. -/
def uploadName : InputFile → String
  | .path p n => n.getD (p.fileName.getD "file")
  | .bytes _ n => n
  | .fileId s => s
  | .url s => s

private def fnv1a (d : ByteArray) : UInt64 :=
  d.data.foldl (fun h b => (h ^^^ b.toUInt64) * 1099511628211) 14695981039346656037

/-- The multipart field name used to reference an upload with `attach://<name>`.
It is derived from the file itself, so the same file always gets the same name. -/
def attachName : InputFile → String
  | .path p n => "file" ++ toString (hash (p.toString ++ "|" ++ n.getD ""))
  | .bytes d n => "file" ++ toString (mixHash (fnv1a d) (hash n))
  | .fileId s => s
  | .url s => s

end InputFile

instance : ToJson InputFile where
  toJson
    | .fileId s => Lean.Json.str s
    | .url s => Lean.Json.str s
    | f => Lean.Json.str ("attach://" ++ f.attachName)

/-- Types that may contain files to upload. `inputFiles` lists the uploads (local files and
in-memory data) so that a request can attach them; `fileId`/`url` files are not listed. -/
class HasInputFiles (α : Type) where
  inputFiles : α → Array InputFile

instance : HasInputFiles InputFile where
  inputFiles f := if f.isUpload then #[f] else #[]

instance {α : Type} [HasInputFiles α] : HasInputFiles (Option α) where
  inputFiles
    | some a => HasInputFiles.inputFiles a
    | none => #[]

instance {α : Type} [HasInputFiles α] : HasInputFiles (Array α) where
  inputFiles as := as.foldl (fun acc a => acc ++ HasInputFiles.inputFiles a) #[]

end Telegram
