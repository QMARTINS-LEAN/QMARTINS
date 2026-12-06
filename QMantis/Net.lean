import Lean.Data.Json
import QMantis.Util
open Lean

/-! Configuration and outbound I/O: `curl` for HTTPS (Lean's standard library has no
    TLS client), Supabase REST and the Telegram Bot API. -/

namespace QM

structure QMConfig where
  botToken : String := ""
  sbUrl : String := ""
  sbKey : String := ""
  adminId : Int := 0
  siteUrl : String := ""
  xUrl : String := "https://x.com/quantummantis_"
  github : String := "https://github.com/QMARTINS-LEAN"
  publicDir : String := "public"
  port : String := "10000"
  ca : String := ""
  xHandle : String := ""
  deriving Inhabited

def envOr (k d : String) : IO String := do
  let v ← IO.getEnv k
  match v with
  | some s => pure (if s.trim.isEmpty then d else s.trim)
  | none => pure d

def QMConfig.load : IO QMConfig := do
  let botToken ← envOr "BOT_TOKEN" ""
  let sbUrl ← envOr "SUPABASE_URL" ""
  let sbKey ← envOr "SUPABASE_SERVICE_KEY" ""
  let adminS ← envOr "ADMIN_TELEGRAM_ID" "0"
  let siteUrl ← envOr "SITE_URL" ""
  let xUrl ← envOr "X_URL" "https://x.com/quantummantis_"
  let github ← envOr "GITHUB_URL" "https://github.com/QMARTINS-LEAN"
  let publicDir ← envOr "PUBLIC_DIR" "public"
  let port ← envOr "PORT" "10000"
  let ca1 ← envOr "CA" ""
  let ca2 ← envOr "CONTRACT_ADDRESS" ""
  let xHandle ← envOr "X_HANDLE" ""
  pure {
    botToken := botToken
    sbUrl := sbUrl.dropRightWhile (· == '/')
    sbKey := sbKey
    adminId := (adminS.toInt?).getD 0
    siteUrl := siteUrl
    xUrl := xUrl
    github := github
    publicDir := publicDir
    port := port
    ca := if ca1.isEmpty then ca2 else ca1
    xHandle := xHandle
  }

/-! ## Time and scratch files -/

def qmDir : String := "/tmp/qm"

def ensureDir : IO Unit := IO.FS.createDirAll qmDir

/-- Unix time in seconds (via `date`; Lean core only has a monotonic clock). -/
def nowSec : IO Nat := do
  try
    let out ← IO.Process.output { cmd := "date", args := #["+%s"] }
    pure ((out.stdout.trim.toNat?).getD 0)
  catch _ =>
    pure 0

def nowIso : IO String := do
  try
    let out ← IO.Process.output { cmd := "date", args := #["-u", "+%Y-%m-%dT%H:%M:%SZ"] }
    pure out.stdout.trim
  catch _ =>
    pure "1970-01-01T00:00:00Z"

def tmpPath (tag : String) : IO String := do
  ensureDir
  let t ← IO.monoNanosNow
  let pid ← IO.Process.getPID
  pure s!"{qmDir}/{tag}-{pid}-{t}"

/-! ## HTTP through curl -/

structure HttpResp where
  status : Nat
  headers : List (String × String)
  body : String
  deriving Inhabited

/-- Parse `curl -i` output. Skips `100 Continue` blocks. Header names are lowercased. -/
partial def parseRaw (raw : String) : HttpResp :=
  let parts := raw.splitOn "\r\n\r\n"
  let head := parts.headD ""
  let body := "\r\n\r\n".intercalate (parts.drop 1)
  let lines := head.splitOn "\r\n"
  let statusLine := lines.headD ""
  let status :=
    match (statusLine.splitOn " ").drop 1 with
    | s :: _ => (s.toNat?).getD 0
    | [] => 0
  if status == 100 then
    parseRaw body
  else
    let hdrs := (lines.drop 1).filterMap fun l =>
      match l.splitOn ":" with
      | k :: rest => if rest.isEmpty then none else some (k.trim.toLower, (":".intercalate rest).trim)
      | [] => none
    { status := status, headers := hdrs, body := body }

def httpRequest (method url : String) (headers : List String) (body : Option String)
    (maxTime : Nat := 30) : IO HttpResp := do
  let mut args : Array String := #["-sS", "-i", "--max-time", toString maxTime, "-X", method]
  for h in headers do
    args := args ++ #["-H", h]
  let mut bodyFile : Option String := none
  match body with
  | some b =>
    let p ← tmpPath "body"
    IO.FS.writeFile p b
    bodyFile := some p
    args := args ++ #["--data-binary", "@" ++ p]
  | none => pure ()
  args := args.push url
  let res ← (do
    try
      let out ← IO.Process.output { cmd := "curl", args := args }
      pure (some out)
    catch _ =>
      pure none)
  if let some p := bodyFile then
    try
      IO.FS.removeFile p
    catch _ =>
      pure ()
  match res with
  | none => throw (IO.userError "could not start curl")
  | some out =>
    if out.exitCode != 0 then
      throw (IO.userError s!"curl exit {out.exitCode}: {out.stderr.trim}")
    pure (parseRaw out.stdout)

/-! ## Supabase REST (PostgREST) -/

def sbHeaders (cfg : QMConfig) (prefer : Option String) (json : Bool) : List String :=
  let base := [s!"apikey: {cfg.sbKey}", s!"Authorization: Bearer {cfg.sbKey}"]
  let base := if json then base ++ ["Content-Type: application/json"] else base
  match prefer with
  | some p => base ++ [s!"Prefer: {p}"]
  | none => base

def queryString (params : List (String × String)) : String :=
  "&".intercalate (params.map fun (k, v) => urlEncode k ++ "=" ++ urlEncode v)

def sbUrlFor (cfg : QMConfig) (table : String) (params : List (String × String)) : String :=
  let q := queryString params
  cfg.sbUrl ++ "/rest/v1/" ++ table ++ (if q.isEmpty then "" else "?" ++ q)

def db (cfg : QMConfig) (method table : String) (params : List (String × String) := [])
    (body : Option Json := none) (prefer : Option String := none) : IO (Except String Json) := do
  if cfg.sbUrl.isEmpty || cfg.sbKey.isEmpty then
    return Except.error "database not configured"
  try
    let r ← httpRequest method (sbUrlFor cfg table params) (sbHeaders cfg prefer body.isSome)
      (body.map Json.compress)
    if r.status ≥ 200 && r.status < 300 then
      if r.body.trim.isEmpty then
        return Except.ok Json.null
      match Json.parse r.body with
      | Except.ok j => return Except.ok j
      | Except.error e => return Except.error ("bad json from database: " ++ e)
    else
      return Except.error s!"supabase {r.status}: {r.body}"
  catch e =>
    return Except.error (toString e)

/-- GET rows; logs and returns an empty array on any error. -/
def dbRows (cfg : QMConfig) (table : String) (params : List (String × String) := []) :
    IO (Array Json) := do
  let r ← db cfg "GET" table params
  match r with
  | Except.ok j => pure (jarr j)
  | Except.error e =>
    IO.eprintln s!"db GET {table}: {e}"
    pure #[]

/-- Write (POST / PATCH / DELETE); logs and returns false on error. -/
def dbDo (cfg : QMConfig) (method table : String) (params : List (String × String) := [])
    (body : Option Json := none) (prefer : Option String := none) : IO Bool := do
  let r ← db cfg method table params body prefer
  match r with
  | Except.ok _ => pure true
  | Except.error e =>
    IO.eprintln s!"db {method} {table}: {e}"
    pure false

/-- Exact row count through PostgREST's Content-Range header. -/
def dbCount (cfg : QMConfig) (table : String) (params : List (String × String) := []) :
    IO (Option Nat) := do
  if cfg.sbUrl.isEmpty || cfg.sbKey.isEmpty then
    return none
  try
    let url := sbUrlFor cfg table (params ++ [("select", "id"), ("limit", "1")])
    let r ← httpRequest "GET" url (sbHeaders cfg (some "count=exact") false) none
    if r.status ≥ 200 && r.status < 300 then
      let cr := (r.headers.find? (fun p => p.1 == "content-range")).map (fun p => p.2)
      match cr with
      | some v => return ((v.splitOn "/").getLast?.bind (fun t => t.toNat?))
      | none => return none
    else
      return none
  catch _ =>
    return none

/-! ## Telegram Bot API -/

def tgCall (cfg : QMConfig) (method : String) (payload : Json) (maxTime : Nat := 30) : IO Json := do
  try
    let r ← httpRequest "POST" s!"https://api.telegram.org/bot{cfg.botToken}/{method}"
      ["Content-Type: application/json"] (some payload.compress) maxTime
    match Json.parse r.body with
    | Except.ok j => pure j
    | Except.error e => pure (Json.mkObj [("ok", Json.bool false), ("description", Json.str e)])
  catch e =>
    pure (Json.mkObj [("ok", Json.bool false), ("description", Json.str (toString e))])

def tgOk (j : Json) : Bool :=
  match jget j "ok" with
  | some (Json.bool true) => true
  | _ => false

def send (cfg : QMConfig) (chatId : Int) (text : String) (html : Bool := true)
    (markup : Option Json := none) (preview : Bool := false) : IO Json := do
  let mut fields : List (String × Json) :=
    [("chat_id", toJson chatId), ("text", Json.str text),
     ("disable_web_page_preview", Json.bool (!preview))]
  if html then
    fields := fields ++ [("parse_mode", Json.str "HTML")]
  if let some m := markup then
    fields := fields ++ [("reply_markup", m)]
  tgCall cfg "sendMessage" (Json.mkObj fields)

/-- `send` when the reply itself is not needed. -/
def say (cfg : QMConfig) (chatId : Int) (text : String) (html : Bool := true)
    (markup : Option Json := none) (preview : Bool := false) : IO Unit := do
  let _ ← send cfg chatId text html markup preview
  pure ()

def editText (cfg : QMConfig) (chatId : Int) (messageId : Int) (text : String) : IO Unit := do
  let _ ← tgCall cfg "editMessageText"
    (Json.mkObj [("chat_id", toJson chatId), ("message_id", toJson messageId),
                 ("text", Json.str text)])
  pure ()

end QM
