import Lean.Data.Json
import QMantis.Util
import QMantis.Net
import QMantis.Bot
open Lean

/-! One HTTP request per process. `socat` accepts TCP connections and runs
    `qmbot http` for each, with the socket as stdin/stdout. This module reads the request,
    routes it, writes the response and exits. It serves the generated site and the JSON API. -/

namespace QM

structure HttpReq where
  method : String
  path : String
  headers : List (String × String)
  body : String

def HttpReq.header (r : HttpReq) (k : String) : Option String :=
  (r.headers.find? (fun p => p.1 == k)).map (fun p => p.2)

/-! ## Reading a request -/

partial def readLineB (h : IO.FS.Stream) (acc : ByteArray) : IO (Option String) := do
  if acc.size > 8192 then
    return none
  let b ← h.read 1
  if b.size == 0 then
    if acc.size == 0 then
      return none
    return (String.fromUTF8? acc).map (fun s => s.trimRight)
  else if b.get! 0 == 10 then
    return (String.fromUTF8? acc).map (fun s => s.trimRight)
  else
    readLineB h (acc ++ b)

partial def readBodyB (h : IO.FS.Stream) (n : Nat) (acc : ByteArray) : IO ByteArray := do
  if acc.size ≥ n then
    return acc
  let chunk ← h.read (USize.ofNat (n - acc.size))
  if chunk.size == 0 then
    return acc
  readBodyB h n (acc ++ chunk)

/-- `Except.error code` carries the HTTP status to answer with. -/
def readRequest (h : IO.FS.Stream) : IO (Except Nat HttpReq) := do
  let first ← readLineB h ByteArray.empty
  let some line := first | return Except.error 400
  let parts := line.trim.splitOn " "
  if parts.length < 2 then
    return Except.error 400
  let m := parts.headD ""
  let target := (parts.drop 1).headD "/"
  let path := (target.splitOn "?").headD "/"
  let mut hs : List (String × String) := []
  let mut count := 0
  let mut bad := false
  repeat
    let l ← readLineB h ByteArray.empty
    match l with
    | none =>
      bad := true
      break
    | some hl =>
      if hl.trim.isEmpty then
        break
      count := count + 1
      if count > 100 then
        bad := true
        break
      match hl.splitOn ":" with
      | k :: rest => hs := hs ++ [(k.trim.toLower, (":".intercalate rest).trim)]
      | [] => pure ()
  if bad then
    return Except.error 400
  let cl := ((hs.find? (fun p => p.1 == "content-length")).bind fun p => p.2.toNat?).getD 0
  if cl > 65536 then
    return Except.error 413
  let bytes ← readBodyB h cl ByteArray.empty
  let body := (String.fromUTF8? bytes).getD ""
  return Except.ok { method := m.toUpper, path := path, headers := hs, body := body }

/-! ## Writing a response -/

def reasonOf (s : Nat) : String :=
  match s with
  | 200 => "OK"
  | 204 => "No Content"
  | 400 => "Bad Request"
  | 404 => "Not Found"
  | 405 => "Method Not Allowed"
  | 413 => "Payload Too Large"
  | 429 => "Too Many Requests"
  | 500 => "Internal Server Error"
  | _ => "OK"

def respond (status : Nat) (ctype : String) (extra : List (String × String)) (body : ByteArray)
    (headOnly : Bool := false) : IO Unit := do
  let out ← IO.getStdout
  let mut head := s!"HTTP/1.1 {status} {reasonOf status}\r\n"
  head := head ++ s!"Content-Type: {ctype}\r\nContent-Length: {body.size}\r\n"
  head := head ++ "Connection: close\r\nX-Content-Type-Options: nosniff\r\n"
  for (k, v) in extra do
    head := head ++ k ++ ": " ++ v ++ "\r\n"
  head := head ++ "\r\n"
  out.putStr head
  if !headOnly then
    out.write body
  out.flush

def corsHeaders : List (String × String) := [("Access-Control-Allow-Origin", "*")]

def respondJson (status : Nat) (j : Json) (extra : List (String × String) := [])
    (headOnly : Bool := false) : IO Unit :=
  let hasCache := extra.any (fun p => p.1 == "Cache-Control")
  let hdrs := if hasCache then extra else ("Cache-Control", "no-store") :: extra
  respond status "application/json" hdrs j.compress.toUTF8 headOnly

def notFound (headOnly : Bool := false) : IO Unit :=
  respondJson 404 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "not found")]) corsHeaders headOnly

/-! ## Static files (the generated site in `public/`) -/

def contentType (path : String) : String :=
  if path.endsWith ".html" then "text/html; charset=utf-8"
  else if path.endsWith ".json" then "application/json"
  else if path.endsWith ".js" then "text/javascript; charset=utf-8"
  else if path.endsWith ".css" then "text/css; charset=utf-8"
  else if path.endsWith ".svg" then "image/svg+xml"
  else if path.endsWith ".png" then "image/png"
  else if path.endsWith ".ico" then "image/x-icon"
  else if path.endsWith ".txt" then "text/plain; charset=utf-8"
  else "application/octet-stream"

def serveStatic (cfg : QMConfig) (path : String) (headOnly : Bool) : IO Unit := do
  let rel := if path == "/" then "index.html" else path.drop 1
  let bad := rel.isEmpty || rel.startsWith "/" || (rel.splitOn "..").length > 1 ||
    rel.contains '\\' || rel.contains '%' || rel.contains (Char.ofNat 0)
  if bad then
    notFound headOnly
    return
  let page := rel.endsWith ".html" || rel == "attestation.json"
  try
    let bytes ← IO.FS.readBinFile (cfg.publicDir ++ "/" ++ rel)
    respond 200 (contentType rel)
      [("Cache-Control", if page then "no-cache" else "public, max-age=3600")] bytes headOnly
  catch _ =>
    notFound headOnly

/-! ## Small file-based state (each request is its own process) -/

def readRl (path : String) : IO (Option (Nat × Nat)) := do
  try
    let txt ← IO.FS.readFile path
    match txt.trim.splitOn " " with
    | [a, b] =>
      match a.toNat?, b.toNat? with
      | some x, some y => pure (some (x, y))
      | _, _ => pure none
    | _ => pure none
  catch _ =>
    pure none

/-- Fixed one-minute window per client and bucket. Returns true when over the limit. -/
def rateLimited (ip bucket : String) (limit : Nat) : IO Bool := do
  ensureDir
  let safe := ip.map (fun c => if c.isAlphanum || c == '.' || c == ':' then c else '_')
  let path := s!"{qmDir}/rl-{bucket}-{safe}"
  let now ← nowSec
  let cur ← readRl path
  let (start, n) :=
    match cur with
    | some (s, k) => if now - s > 60 then (now, 1) else (s, k + 1)
    | none => (now, 1)
  try
    IO.FS.writeFile path s!"{start} {n}"
  catch _ =>
    pure ()
  pure (n > limit)

def readCache (path : String) (now ttl : Nat) : IO (Option Json) := do
  try
    let txt ← IO.FS.readFile path
    let parts := txt.splitOn "\n"
    match (parts.headD "").toNat? with
    | some ts =>
      let body := "\n".intercalate (parts.drop 1)
      if now - ts < ttl then
        pure (Json.parse body).toOption
      else
        pure none
    | none => pure none
  catch _ =>
    pure none

def cachedJson (name : String) (ttl : Nat) (produce : IO Json) : IO Json := do
  ensureDir
  let path := s!"{qmDir}/cache-{name}.json"
  let now ← nowSec
  let hit ← readCache path now ttl
  match hit with
  | some j => pure j
  | none =>
    let j ← produce
    try
      IO.FS.writeFile path s!"{now}\n{j.compress}"
    catch _ =>
      pure ()
    pure j

def clientIp (req : HttpReq) : IO String := do
  match req.header "x-forwarded-for" with
  | some v => pure ((v.splitOn ",").headD "unknown").trim
  | none =>
    let e ← IO.getEnv "SOCAT_PEERADDR"
    pure (e.getD "unknown")

/-! ## API -/

def optNat (v : Option Nat) : Json :=
  match v with
  | some n => toJson n
  | none => Json.null

def botUsername (cfg : QMConfig) : IO Json := do
  let path := qmDir ++ "/botname"
  try
    let txt ← IO.FS.readFile path
    if !txt.trim.isEmpty then
      return Json.str txt.trim
  catch _ =>
    pure ()
  let r ← tgCall cfg "getMe" (Json.mkObj [])
  match (jget r "result").bind (fun res => jstr res "username") with
  | some u =>
    try
      IO.FS.writeFile path u
    catch _ =>
      pure ()
    pure (Json.str u)
  | none => pure Json.null

def statusPayload (b : Bot) : IO Json := do
  ensureDir
  let now ← nowSec
  let started ← (do
    try
      let t ← IO.FS.readFile (qmDir ++ "/started")
      pure ((t.trim.toNat?).getD now)
    catch _ =>
      pure now)
  let subs ← dbCount b.cfg "qm_watchers" [("chat_id", "not.is.null")]
  let wallets ← dbCount b.cfg "qm_wallets"
  let cmds ← publicCommands b
  let name ← botUsername b.cfg
  pure (Json.mkObj [
    ("ok", Json.bool true), ("bot", name), ("uptime_s", toJson (now - started)),
    ("subscribers", optNat subs), ("wallets", optNat wallets),
    ("commands", toJson cmds.size), ("networks", toJson (6 : Nat)), ("ts", toJson now)])

def registerRoute (b : Bot) (req : HttpReq) : IO Unit := do
  let cfg := b.cfg
  let body : Json :=
    match Json.parse req.body with
    | Except.ok j => j
    | Except.error _ => Json.null
  if body == Json.null then
    respondJson 400 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "Invalid JSON")])
    return
  let some user := normUsername ((jstr body "telegram").getD "")
    | respondJson 400 (Json.mkObj [("ok", Json.bool false),
        ("error", Json.str "Enter your Telegram @username (5-32 letters, digits or _).")])
  let raw := match jget body "wallets" with
    | some w => jarr w
    | none => #[]
  if raw.size > 20 then
    respondJson 400 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "Send up to 20 wallet addresses.")])
    return
  let mut found : List (String × String) := []
  let mut bad : List Json := []
  for a in raw do
    let s := (a.getStr?.toOption.getD "").trim
    match detectChain s with
    | some c =>
      if !(found.any (fun p => p.1 == s)) then
        found := found ++ [(s, c)]
    | none => bad := bad ++ [Json.str s]
  if !bad.isEmpty then
    respondJson 400 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "Unrecognised address(es)"),
      ("invalid", Json.arr bad.toArray)])
    return
  let r ← db cfg "POST" "qm_watchers" [("on_conflict", "tg_username")]
    (some (Json.arr #[Json.mkObj [("tg_username", Json.str user)]]))
    (some "resolution=merge-duplicates,return=representation")
  let w : Option Json :=
    match r with
    | Except.ok j => (jarr j)[0]?
    | Except.error _ => none
  let some watcher := w
    | respondJson 500 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "Could not save, try again.")])
  let wid := (jstr watcher "id").getD ""
  if !found.isEmpty then
    let rows := found.map fun (a, c) =>
      Json.mkObj [("watcher_id", Json.str wid), ("address", Json.str a), ("chain", Json.str c)]
    let ok ← dbDo cfg "POST" "qm_wallets" [("on_conflict", "watcher_id,address")]
      (some (Json.arr rows.toArray)) (some "resolution=merge-duplicates")
    if !ok then
      respondJson 500 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "Could not save, try again.")])
      return
  let chat := jint watcher "chat_id"
  -- Bot-first order: send the welcome once, never repeat.
  if let some cid := chat then
    if (jstr watcher "welcomed_at").isNone then
      let ws ← walletsOf cfg wid
      if !ws.isEmpty then
        say cfg cid (welcomeText cfg ws)
        let ts ← nowIso
        let _ ← dbDo cfg "PATCH" "qm_watchers" [("id", "eq." ++ wid)]
          (some (Json.mkObj [("welcomed_at", Json.str ts)]))
  respondJson 200 (Json.mkObj [
    ("ok", Json.bool true), ("telegram", Json.str user),
    ("wallets", Json.arr (found.map (fun (a, c) =>
      Json.mkObj [("address", Json.str a), ("chain", Json.str c)])).toArray),
    ("connected", Json.bool chat.isSome)])

def apiGet (b : Bot) (req : HttpReq) (headOnly : Bool) : IO Unit := do
  let ip ← clientIp req
  if (← rateLimited ip "get" 40) then
    respondJson 429 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "slow down")]) corsHeaders headOnly
    return
  if req.path == "/api/ping" then
    let t ← nowSec
    respondJson 200 (Json.mkObj [("ok", Json.bool true), ("pong", toJson (t * 1000))]) corsHeaders headOnly
  else if req.path == "/api/status" then
    let j ← cachedJson "status" 30 (statusPayload b)
    respondJson 200 j corsHeaders headOnly
  else if req.path == "/api/commands" then
    let j ← cachedJson "cmds" 30 (do
      let cmds ← publicCommands b
      pure (Json.mkObj [("ok", Json.bool true), ("commands", Json.arr cmds)]))
    respondJson 200 j corsHeaders headOnly
  else if req.path == "/api/config" then
    respondJson 200
      (Json.mkObj [("ca", Json.str (b.cfg.ca.take 128)), ("x", Json.str (b.cfg.xHandle.take 100))])
      (("Cache-Control", "public, max-age=60") :: corsHeaders) headOnly
  else
    notFound headOnly

def handleRequest (b : Bot) (req : HttpReq) : IO Unit := do
  let headOnly := req.method == "HEAD"
  try
    if req.method == "OPTIONS" then
      respond 204 "text/plain"
        (corsHeaders ++ [("Access-Control-Allow-Methods", "GET, POST, OPTIONS"),
                         ("Access-Control-Allow-Headers", "Content-Type"),
                         ("Access-Control-Max-Age", "86400")]) ByteArray.empty
    else if req.method == "GET" || headOnly then
      if req.path == "/health" then
        respond 200 "text/plain" [("Cache-Control", "no-store")] "ok".toUTF8 headOnly
      else if req.path.startsWith "/api/" then
        apiGet b req headOnly
      else
        serveStatic b.cfg req.path headOnly
    else if req.method == "POST" && req.path == "/api/register" then
      let ip ← clientIp req
      if (← rateLimited ip "register" 10) then
        respondJson 429 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "Too many attempts, wait a minute.")])
      else
        registerRoute b req
    else
      respondJson 405 (Json.mkObj [("ok", Json.bool false), ("error", Json.str "method not allowed")])
  catch e =>
    IO.eprintln s!"request error: {e}"
    respondJson 500 (Json.mkObj [("ok", Json.bool false)])

end QM
