import Telegram.Basic

/-!
# Requests and HTTP transports

`RequestData` collects the parameters of one Bot API call (like PTB's `RequestData`).
A `Transport` performs the HTTP request (like PTB's `BaseRequest`). Lean's standard library
has no HTTPS client, so the default transport, `Transport.curl`, runs the `curl` executable
(shipped with Windows 10+, macOS and most Linux distributions). You can plug in any other
implementation by building a `Transport` value yourself.
-/

open Lean (Json ToJson FromJson toJson fromJson?)

namespace Telegram

/-- Where the bytes of an upload come from. -/
inductive UploadSource where
  | path (path : System.FilePath)
  | bytes (data : ByteArray)
  deriving Inhabited

/-- One file part of a `multipart/form-data` request. -/
structure Upload where
  /-- Name of the multipart field. -/
  field : String
  /-- File name reported to Telegram. -/
  filename : String
  source : UploadSource
  deriving Inhabited

/-- The parameters of a Bot API request. Without uploads it is sent as a JSON object,
otherwise as `multipart/form-data`. -/
structure RequestData where
  params : Array (String × Json) := #[]
  uploads : Array Upload := #[]
  deriving Inhabited

namespace RequestData

/-- Add a parameter. -/
def add {α : Type} [ToJson α] (rd : RequestData) (key : String) (v : α) : RequestData :=
  { rd with params := rd.params.push (key, toJson v) }

/-- Add a parameter if it is `some`. -/
def addOpt {α : Type} [ToJson α] (rd : RequestData) (key : String) (v : Option α) :
    RequestData :=
  match v with
  | some a => rd.add key a
  | none => rd

/-- Register an upload under the multipart field `field` (once per field name). -/
def addUpload (rd : RequestData) (field : String) (f : InputFile) : RequestData :=
  if rd.uploads.any (fun u => u.field == field) then rd
  else
    match f with
    | .path p _ =>
      { rd with uploads := rd.uploads.push { field := field, filename := f.uploadName, source := .path p } }
    | .bytes d _ =>
      { rd with uploads := rd.uploads.push { field := field, filename := f.uploadName, source := .bytes d } }
    | _ => rd

/-- Add a top-level file parameter. Uploads are sent as the multipart field `key`;
file ids and URLs are sent as plain strings. -/
def addFile (rd : RequestData) (key : String) (f : InputFile) : RequestData :=
  if f.isUpload then rd.addUpload key f else rd.add key f

/-- `addFile` for an optional parameter. -/
def addFileOpt (rd : RequestData) (key : String) (f : Option InputFile) : RequestData :=
  match f with
  | some f => rd.addFile key f
  | none => rd

/-- Add a parameter whose value may contain uploads (e.g. `InputMedia`). The uploads are
attached as separate multipart fields and referenced from the JSON with `attach://<name>`. -/
def addWithFiles {α : Type} [ToJson α] [HasInputFiles α] (rd : RequestData) (key : String)
    (v : α) : RequestData :=
  (HasInputFiles.inputFiles v).foldl (fun rd f => rd.addUpload f.attachName f) (rd.add key v)

/-- `addWithFiles` for an optional parameter. -/
def addWithFilesOpt {α : Type} [ToJson α] [HasInputFiles α] (rd : RequestData) (key : String)
    (v : Option α) : RequestData :=
  match v with
  | some a => rd.addWithFiles key a
  | none => rd

/-- The parameters as one JSON object. -/
def toJsonObject (rd : RequestData) : Json :=
  Lean.Json.mkObj rd.params.toList

end RequestData

/-- A raw HTTP response. -/
structure HttpResponse where
  status : Nat
  body : String

/-- Why a transport could not produce a response. -/
inductive TransportError where
  | timeout (message : String)
  | failed (message : String)

instance : ToString TransportError where
  toString
    | .timeout m => "timed out: " ++ m
    | .failed m => m

/-- How HTTP requests are made (PTB's `BaseRequest`). -/
structure Transport where
  /-- `post url data timeoutSeconds` sends a Bot API request. -/
  post : String → RequestData → Nat → IO (Except TransportError HttpResponse)
  /-- `download url timeoutSeconds` fetches a file. -/
  download : String → Nat → IO (Except TransportError ByteArray)

namespace Curl

/-- Quote a value for a curl config file (`--config`). -/
def configQuote (s : String) : String :=
  let body := s.toList.foldl (fun acc c =>
    match c with
    | '\\' => acc ++ "\\\\"
    | '"' => acc ++ "\\\""
    | '\n' => acc ++ "\\n"
    | '\r' => acc ++ "\\r"
    | '\t' => acc ++ "\\t"
    | c => acc.push c) ""
  "\"" ++ body ++ "\""

/-- Quote a file name inside a curl `--form` value. -/
def formQuote (s : String) : String :=
  let body := s.toList.foldl (fun acc c =>
    match c with
    | '\\' => acc ++ "\\\\"
    | '"' => acc ++ "\\\""
    | c => acc.push c) ""
  "\"" ++ body ++ "\""

/-- `curl` writes the HTTP status to stderr behind this marker. -/
def statusMarker : String := "@@TG_HTTP_STATUS="

/-- The `--write-out` format that reports the HTTP status on stderr. -/
def writeOut : String := "%{stderr}\n" ++ statusMarker ++ "%{http_code}@@\n"

private partial def findStatus : List Char → Option Nat
  | [] => none
  | cs@(_ :: rest) =>
    if statusMarker.toList.isPrefixOf cs then
      (Util.ofChars ((cs.drop statusMarker.length).takeWhile Char.isDigit)).toNat?
    else
      findStatus rest

/-- Remove our status line from curl's stderr so that only real error messages remain. -/
private def errorText (stderr : String) : String :=
  let lines := Util.splitOn stderr (fun c => c == '\n' || c == '\r')
  let lines := lines.filter (fun l => !Util.startsWith l statusMarker)
  Util.trim (String.intercalate "\n" lines)

/-- Run `curl --config -` with the given configuration on stdin.
Returns the exit code, stdout and stderr. -/
def run (curl : String) (config : String) : IO (UInt32 × ByteArray × String) := do
  let child ← IO.Process.spawn {
    cmd := curl,
    args := #["--config", "-"],
    stdin := .piped,
    stdout := .piped,
    stderr := .piped }
  child.stdin.putStr config
  child.stdin.flush
  let (_, child) ← child.takeStdin
  let stdoutTask ← IO.asTask child.stdout.readBinToEnd Task.Priority.dedicated
  let stderr ← child.stderr.readToEnd
  let exitCode ← child.wait
  let stdout ← IO.ofExcept stdoutTask.get
  pure (exitCode, stdout, stderr)

/-- Common options of every request. -/
def baseConfig (url : String) (timeout : Nat) : Array String :=
  #["url = " ++ configQuote url,
    "silent",
    "show-error",
    "user-agent = " ++ configQuote "lean-telegram-bot",
    "connect-timeout = " ++ toString (min timeout 30),
    "max-time = " ++ toString timeout]

private def runConfig (curl : String) (lines : Array String) :
    IO (Except TransportError (UInt32 × ByteArray × String)) := do
  let config := String.intercalate "\n" lines.toList ++ "\n"
  match ← EIO.toBaseIO (run curl config) with
  | .ok r => pure (.ok r)
  | .error e =>
    pure (.error (.failed ("could not run '" ++ curl ++ "' (is curl installed and on PATH?): " ++
      toString e)))

/-- Exit code 28 means curl gave up because of `max-time`/`connect-timeout`. -/
private def curlFailure (code : UInt32) (stderr : String) : TransportError :=
  let msg := "curl exit code " ++ toString code ++ ": " ++ errorText stderr
  if code == 28 then .timeout msg else .failed msg

/-- POST a Bot API request with curl. -/
def post (curl : String) (url : String) (rd : RequestData) (timeout : Nat) :
    IO (Except TransportError HttpResponse) := do
  let mut lines := baseConfig url timeout
  lines := lines.push ("write-out = " ++ configQuote writeOut)
  let mut temps : Array System.FilePath := #[]
  if rd.uploads.isEmpty then
    lines := lines.push ("header = " ++ configQuote "Content-Type: application/json")
    lines := lines.push ("data-raw = " ++ configQuote rd.toJsonObject.compress)
  else
    for (k, v) in rd.params do
      lines := lines.push ("form-string = " ++ configQuote (k ++ "=" ++ JsonUtil.toFormValue v))
    for u in rd.uploads do
      let path ← match u.source with
        | .path p => pure p
        | .bytes d => do
          let (h, p) ← IO.FS.createTempFile
          h.write d
          h.flush
          pure p
      if let .bytes _ := u.source then
        temps := temps.push path
      let part := u.field ++ "=@" ++ formQuote path.toString ++ ";filename=" ++ formQuote u.filename
      lines := lines.push ("form = " ++ configQuote part)
  let result ← runConfig curl lines
  for t in temps do
    try IO.FS.removeFile t catch _ => pure ()
  match result with
  | .error e => pure (.error e)
  | .ok (code, stdout, stderr) =>
    if code != 0 then
      pure (.error (curlFailure code stderr))
    else
      match findStatus stderr.toList with
      | none => pure (.error (.failed ("could not read the HTTP status from curl: " ++ stderr)))
      | some status =>
        match String.fromUTF8? stdout with
        | some body => pure (.ok { status := status, body := body })
        | none => pure (.error (.failed "the response is not valid UTF-8"))

/-- Download a file with curl. -/
def download (curl : String) (url : String) (timeout : Nat) :
    IO (Except TransportError ByteArray) := do
  let lines := (baseConfig url timeout).push "fail"
  match ← runConfig curl lines with
  | .error e => pure (.error e)
  | .ok (code, stdout, stderr) =>
    if code != 0 then pure (.error (curlFailure code stderr)) else pure (.ok stdout)

end Curl

/-- The default transport: runs the `curl` executable (`curl` must be on `PATH`, or pass the
full path of the executable). The bot token never appears on the command line: all options
are passed to curl on standard input. -/
def Transport.curl (executable : String := "curl") : Transport where
  post := Curl.post executable
  download := Curl.download executable

end Telegram
