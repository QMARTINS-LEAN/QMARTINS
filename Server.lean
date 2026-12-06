import QMantis.Util
import QMantis.Net
import QMantis.Bot
import QMantis.Http
open QM

/-! `qmbot` is the whole runtime: one binary, two roles.

    qmbot        (default) starts the web listener and the Telegram long-polling loop.
    qmbot http   handles exactly one HTTP request on stdin/stdout; `socat` runs it per connection. -/

def serveOne : IO UInt32 := do
  let cfg ← QMConfig.load
  let b ← Bot.new cfg
  let r ← readRequest (← IO.getStdin)
  match r with
  | Except.error code =>
    respondJson code (Lean.Json.mkObj [("ok", Lean.Json.bool false)])
  | Except.ok req =>
    handleRequest b req
  pure 0

def runAll : IO UInt32 := do
  let cfg ← QMConfig.load
  if cfg.botToken.isEmpty || cfg.sbUrl.isEmpty || cfg.sbKey.isEmpty then
    IO.eprintln "BOT_TOKEN, SUPABASE_URL and SUPABASE_SERVICE_KEY must be set."
    return 1
  ensureDir
  let t ← nowSec
  IO.FS.writeFile (qmDir ++ "/started") (toString t)
  let me ← IO.appPath
  -- One short-lived `qmbot http` process per connection; stderr stays in our logs.
  let _listener ← IO.Process.spawn {
    cmd := "socat"
    args := #["-T", "30", s!"TCP-LISTEN:{cfg.port},reuseaddr,fork,max-children=64",
              s!"EXEC:{me.toString} http,stderr"] }
  IO.println s!"QMantis web listening on port {cfg.port}"
  let b ← Bot.new cfg
  pollForever b
  pure 0

def main (args : List String) : IO UInt32 :=
  match args with
  | ["http"] => serveOne
  | _ => runAll
