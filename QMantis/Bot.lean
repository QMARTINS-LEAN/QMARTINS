import Lean.Data.Json
import QMantis.Util
import QMantis.Net
open Lean

/-! The Telegram bot: commands, admin tools, broadcast with confirmation, custom commands.
    Port of the former Python `bot/logic.py`. -/

namespace QM

/-! ## Commands -/

def userCmds : List (String × String) := [
  ("start", "Connect and open the menu"),
  ("help", "Show all commands"),
  ("wallets", "List the wallets you watch"),
  ("chains", "Networks QMantis monitors"),
  ("about", "What QMantis is"),
  ("x", "Our X account"),
  ("github", "Our GitHub"),
  ("site", "Open the website"),
  ("stop", "Delete your data and unsubscribe")]

def adminCmds : List (String × String) := [
  ("admin", "Admin panel"),
  ("stats", "Subscriber and wallet stats"),
  ("broadcast", "Message every subscriber"),
  ("addcmd", "Create a custom command"),
  ("delcmd", "Delete a custom command"),
  ("cmds", "List custom commands")]

def infoCmds : List String := ["help", "chains", "about", "x", "github", "site"]
def flowCmds : List String := ["start", "stop", "wallets"]
def adminNames : List String := adminCmds.map (fun p => p.1)
def reservedCmds : List String := userCmds.map (fun p => p.1) ++ adminNames ++ ["cancel"]

def pendingTtlMs : Nat := 15 * 60 * 1000

structure Bot where
  cfg : QMConfig
  /-- broadcasts waiting for confirmation: admin id, text, created (monotonic ms) -/
  pending : IO.Ref (List (Int × String × Nat))
  /-- custom command cache: fetched at (monotonic ms), rows, table reachable -/
  cc : IO.Ref (Option (Nat × Array Json × Bool))
  startedSec : Nat

def Bot.new (cfg : QMConfig) : IO Bot := do
  let p ← IO.mkRef ([] : List (Int × String × Nat))
  let c ← IO.mkRef (none : Option (Nat × Array Json × Bool))
  let t ← nowSec
  pure { cfg := cfg, pending := p, cc := c, startedSec := t }

def isAdmin (cfg : QMConfig) (uid : Int) : Bool := cfg.adminId != 0 && uid == cfg.adminId

def siteUrl (cfg : QMConfig) : String :=
  let s := cfg.siteUrl.trim
  if s.isEmpty then ""
  else if s.startsWith "http://" || s.startsWith "https://" then s
  else "https://" ++ s

def cmdDesc (c : Json) : String :=
  match jstr c "description" with
  | some d => if d.isEmpty then "Custom command" else d
  | none => "Custom command"

/-! ## Custom commands (Supabase table `qm_commands`) -/

def customCmds (b : Bot) (force : Bool := false) : IO (Array Json) := do
  let now ← IO.monoMsNow
  let cur ← b.cc.get
  let fresh : Option (Array Json) :=
    match cur with
    | some (t, v, _) => if !force && now - t < 60000 then some v else none
    | none => none
  match fresh with
  | some v => pure v
  | none =>
    let r ← db b.cfg "GET" "qm_commands" [("select", "name,response,description"), ("order", "name.asc")]
    match r with
    | Except.ok j =>
      let rows := jarr j
      b.cc.set (some (now, rows, true))
      pure rows
    | Except.error e =>
      IO.eprintln s!"custom commands unavailable: {e}"
      b.cc.set (some (now, #[], false))
      pure #[]

def customCmdsOk (b : Bot) : IO Bool := do
  let cur ← b.cc.get
  match cur with
  | some (_, _, ok) => pure ok
  | none => pure true

def cmdObj (name desc : String) : Json :=
  Json.mkObj [("command", Json.str name), ("description", Json.str desc)]

/-- Everything a normal user can run: built-ins plus custom commands. -/
def publicCommands (b : Bot) : IO (Array Json) := do
  let custom ← customCmds b
  let builtin := (userCmds.map fun (c, d) => cmdObj c d).toArray
  let extra := custom.filterMap fun c => (jstr c "name").map fun n => cmdObj n (cmdDesc c)
  pure (builtin ++ extra)

/-- Publish the `/` menu: users see user commands, the admin also sees the admin ones. -/
def syncMenu (b : Bot) : IO Unit := do
  let custom ← customCmds b true
  let customJ := custom.toList.filterMap fun c => (jstr c "name").map fun n => cmdObj n ((cmdDesc c).take 256)
  let userJ := userCmds.map fun (c, d) => cmdObj c d
  let adminJ := adminCmds.map fun (c, d) => cmdObj c d
  let r1 ← tgCall b.cfg "setMyCommands"
    (Json.mkObj [("commands", Json.arr ((userJ ++ customJ).take 100).toArray),
                 ("scope", Json.mkObj [("type", Json.str "default")])])
  if !tgOk r1 then
    IO.eprintln s!"setMyCommands(default) failed: {r1.compress}"
  if b.cfg.adminId != 0 then
    let r2 ← tgCall b.cfg "setMyCommands"
      (Json.mkObj [("commands", Json.arr ((userJ ++ adminJ ++ customJ).take 100).toArray),
                   ("scope", Json.mkObj [("type", Json.str "chat"),
                                         ("chat_id", toJson b.cfg.adminId)])])
    if !tgOk r2 then
      IO.eprintln s!"setMyCommands(admin) failed: {r2.compress}"

/-! ## Keyboards -/

def urlBtn (label url : String) : Json :=
  Json.mkObj [("text", Json.str label), ("url", Json.str url)]

def cbBtn (label data : String) : Json :=
  Json.mkObj [("text", Json.str label), ("callback_data", Json.str data)]

def kb (rows : List (List Json)) : Json :=
  Json.mkObj [("inline_keyboard", Json.arr (rows.map (fun r => Json.arr r.toArray)).toArray)]

def linkRow (cfg : QMConfig) : List Json :=
  (if (siteUrl cfg).isEmpty then [] else [urlBtn "Website" (siteUrl cfg)]) ++
  [urlBtn "X" cfg.xUrl, urlBtn "GitHub" cfg.github]

def mainMenu (cfg : QMConfig) (admin : Bool) : Json :=
  kb ([linkRow cfg, [cbBtn "My wallets" "m:wallets", cbBtn "Help" "m:help"]] ++
      (if admin then [[cbBtn "Admin panel" "a:panel"]] else []))

def adminMenu : Json :=
  kb [[cbBtn "Stats" "a:stats", cbBtn "Broadcast" "a:bchelp"],
      [cbBtn "Custom commands" "a:cmds", cbBtn "Refresh / menu" "a:sync"]]

/-! ## Texts -/

def quantumFirms : List String :=
  ["IBM Quantum", "Google Quantum AI", "Quantinuum", "IonQ", "Rigetti", "D-Wave",
   "PsiQuantum", "Microsoft Quantum", "Atom Computing", "Pasqal"]

def aiLabs : List String :=
  ["OpenAI", "Anthropic", "Google DeepMind", "Meta AI", "xAI", "Mistral",
   "Safe Superintelligence Inc."]

def walletLine (w : Json) : String :=
  chainLabel ((jstr w "chain").getD "") ++ ": <code>" ++ escHtml ((jstr w "address").getD "") ++ "</code>"

def welcomeText (cfg : QMConfig) (ws : Array Json) : String :=
  let lines := "\n".intercalate (ws.toList.map fun w => "• " ++ walletLine w)
  "<b>Welcome to QMantis</b>\n" ++
  "An autonomous multi-chain quantum security intelligence service, built with Lean 4. " ++
  "It monitors 6 blockchain networks: Bitcoin, Ethereum, Solana, BNB Chain, Avalanche and Polygon.\n\n" ++
  "You will be alerted when QMantis publishes a quantum-security finding or alert that affects " ++
  "the chains you watch, including developments from the leading quantum computing firms and AI/SI labs.\n\n" ++
  "<b>Quantum computing firms we follow</b>\n" ++ ", ".intercalate quantumFirms ++ "\n\n" ++
  "<b>AI / SI labs we follow</b>\n" ++ ", ".intercalate aiLabs ++ "\n\n" ++
  "<b>Wallets on watch</b>\n" ++ (if lines.isEmpty then "none yet, add them on the site" else lines) ++ "\n\n" ++
  "Follow us: <a href=\"" ++ cfg.xUrl ++ "\">X</a> | <a href=\"" ++ cfg.github ++ "\">GitHub</a>\n\n" ++
  "Commands: /help shows everything, /wallets lists what you watch, /stop deletes your data and unsubscribes.\n" ++
  "QMantis only needs public addresses. Never send anyone your seed phrase or private key."

def aboutText : String :=
  "<b>QMantis</b>\n" ++
  "An autonomous multi-chain quantum security intelligence service, built with Lean 4. " ++
  "It monitors Bitcoin, Ethereum, Solana, BNB Chain, Avalanche and Polygon and alerts you here " ++
  "when a quantum-security finding affects the chains you watch.\n\n" ++
  "Add your public wallet addresses on the website to start. Never share a seed phrase or private key."

def chainsText : String :=
  "<b>Networks monitored</b>\nBitcoin, Ethereum, Solana, BNB Chain, Avalanche, Polygon.\n\n" ++
  "Wallet types accepted: Solana, EVM (ETH, BNB, AVAX, POL) and Bitcoin."

def adminText : String :=
  "<b>QMantis admin</b>\n" ++
  "/broadcast your message - preview, then confirm to send to everyone\n" ++
  "/stats - subscribers and wallets\n" ++
  "/addcmd name reply text - create a command like /x for everyone\n" ++
  "/delcmd name - remove one\n" ++
  "/cmds - list custom commands"

def helpText (b : Bot) (admin : Bool) : IO String := do
  let custom ← customCmds b
  let mut lines : List String := ["<b>QMantis commands</b>"]
  lines := lines ++ userCmds.map (fun p => "/" ++ p.1 ++ " - " ++ p.2)
  if !custom.isEmpty then
    lines := lines ++ ["", "<b>More</b>"]
    lines := lines ++ custom.toList.filterMap (fun c =>
      (jstr c "name").map fun n => "/" ++ n ++ " - " ++ escHtml (cmdDesc c))
  if admin then
    lines := lines ++ ["", "<b>Admin</b>"]
    lines := lines ++ adminCmds.map (fun p => "/" ++ p.1 ++ " - " ++ p.2)
  pure ("\n".intercalate lines)

def walletsOf (cfg : QMConfig) (watcherId : String) : IO (Array Json) :=
  dbRows cfg "qm_wallets" [("watcher_id", "eq." ++ watcherId), ("select", "address,chain")]

def walletsText (cfg : QMConfig) (watcherId : String) : IO String := do
  let ws ← walletsOf cfg watcherId
  if ws.isEmpty then
    pure "No wallets yet."
  else
    pure ("\n".intercalate (ws.toList.map walletLine))

def statsText (b : Bot) : IO String := do
  let cfg := b.cfg
  let total ← dbCount cfg "qm_watchers"
  let live ← dbCount cfg "qm_watchers" [("chat_id", "not.is.null")]
  let wallets ← dbCount cfg "qm_wallets"
  let sol ← dbCount cfg "qm_wallets" [("chain", "eq.solana")]
  let evm ← dbCount cfg "qm_wallets" [("chain", "eq.evm")]
  let btc ← dbCount cfg "qm_wallets" [("chain", "eq.bitcoin")]
  let custom ← customCmds b
  let now ← nowSec
  let n : Option Nat → String := fun v =>
    match v with
    | some x => toString x
    | none => "?"
  pure ("<b>QMantis stats</b>\n" ++
    "Reachable subscribers: " ++ n live ++ "\n" ++
    "Total signups: " ++ n total ++ "\n" ++
    "Wallets watched: " ++ n wallets ++ " (Solana " ++ n sol ++ ", EVM " ++ n evm ++
      ", Bitcoin " ++ n btc ++ ")\n" ++
    "Custom commands: " ++ toString custom.size ++ "\n" ++
    "Bot uptime: " ++ uptimeText (now - b.startedSec))

def cmdsText (b : Bot) : IO String := do
  let custom ← customCmds b true
  let ok ← customCmdsOk b
  if !ok then
    pure ("Custom commands are not set up yet. Run the qm_commands block from schema.sql " ++
      "in the Supabase SQL editor, then try again.")
  else if custom.isEmpty then
    pure "No custom commands yet.\nExample: /addcmd docs Read the docs at https://example.com"
  else
    let lines := custom.toList.filterMap fun c =>
      (jstr c "name").map fun n => "/" ++ n ++ " - " ++ escHtml (((jstr c "response").getD "").take 60)
    pure ("<b>Custom commands</b>\n" ++ "\n".intercalate lines)

/-! ## Broadcast -/

def errCode (j : Json) : Option Int := jint j "error_code"

/-- Returns (sent, total, blocked, failed). -/
def broadcast (b : Bot) (text : String) : IO (Nat × Nat × Nat × Nat) := do
  let rows ← dbRows b.cfg "qm_watchers" [("chat_id", "not.is.null"), ("select", "id,chat_id")]
  let mut sent := 0
  let mut blocked := 0
  let mut failed := 0
  for r in rows do
    match jint r "chat_id" with
    | none => failed := failed + 1
    | some cid =>
      let mut res ← send b.cfg cid text (html := false)
      if errCode res == some 429 then
        let ra : Int := ((jget res "parameters").bind fun p => jint p "retry_after").getD 2
        IO.sleep (UInt32.ofNat ((min ra.toNat 30 + 1) * 1000))
        res ← send b.cfg cid text (html := false)
      if tgOk res then
        sent := sent + 1
      else if errCode res == some 403 then
        blocked := blocked + 1
        let _ ← dbDo b.cfg "PATCH" "qm_watchers" [("id", "eq." ++ (jstr r "id").getD "")]
          (some (Json.mkObj [("chat_id", Json.null)]))
      else
        failed := failed + 1
      IO.sleep 50
  pure (sent, rows.size, blocked, failed)

def startBroadcast (b : Bot) (chatId adminId : Int) (body : String) : IO Unit := do
  if body.isEmpty then
    say b.cfg chatId ("Usage: /broadcast your message\n\nYou will see a preview and confirm before it goes out. " ++
      "Links are clickable; formatting is plain text.") (html := false)
    return
  let rows ← dbRows b.cfg "qm_watchers" [("chat_id", "not.is.null"), ("select", "id")]
  let n := rows.size
  if n == 0 then
    say b.cfg chatId "Nobody is connected yet, so there is nobody to send to." (html := false)
    return
  let now ← IO.monoMsNow
  let old ← b.pending.get
  b.pending.set ((adminId, body, now) :: old.filter (fun e => e.1 != adminId))
  say b.cfg chatId s!"Broadcast preview. This goes to {n} subscriber(s):\n\n{body}" (html := false)
    (markup := some (kb [[cbBtn s!"Send to {n}" "bc:send", cbBtn "Cancel" "bc:cancel"]]))

def popPending (b : Bot) (uid : Int) : IO (Option (String × Nat)) := do
  let l ← b.pending.get
  b.pending.set (l.filter fun e => e.1 != uid)
  pure ((l.find? fun e => e.1 == uid).map fun e => e.2)

/-! ## Admin commands -/

def adminCommand (b : Bot) (chatId fromId : Int) (cmd arg : String) : IO Unit := do
  let cfg := b.cfg
  if cmd == "admin" then
    try
      syncMenu b
    catch e =>
      IO.eprintln s!"sync error: {e}"
    say cfg chatId adminText (markup := some adminMenu)
  else if cmd == "stats" then
    let t ← statsText b
    say cfg chatId t
  else if cmd == "broadcast" then
    startBroadcast b chatId fromId arg
  else if cmd == "cmds" then
    let t ← cmdsText b
    say cfg chatId t
  else if cmd == "addcmd" then
    let (first, rest) := splitFirstWord arg
    let name := (first.dropWhile (· == '/')).toLower
    let reply := rest
    if !validCmdName name || reply.isEmpty then
      say cfg chatId ("Usage: /addcmd name reply text\nExample: /addcmd docs Read the docs at https://example.com\n" ++
        "Names use a-z, 0-9 and _.") (html := false)
    else if reservedCmds.contains name then
      say cfg chatId s!"/{name} is a built-in command, pick another name." (html := false)
    else
      let firstLine := (reply.splitOn "\n").headD ""
      let desc :=
        if (firstLine.startsWith "http://" || firstLine.startsWith "https://") && !(firstLine.contains ' ')
        then "Link" else firstLine.take 50
      let ok ← dbDo cfg "POST" "qm_commands" [("on_conflict", "name")]
        (some (Json.arr #[Json.mkObj [("name", Json.str name), ("response", Json.str reply),
                                      ("description", Json.str desc)]]))
        (some "resolution=merge-duplicates")
      if !ok then
        say cfg chatId "Could not save. Run the qm_commands block from schema.sql in Supabase first." (html := false)
      else
        syncMenu b
        say cfg chatId s!"/{name} is live for everyone and added to the / menu." (html := false)
  else if cmd == "delcmd" then
    let name := ((arg.trim).dropWhile (· == '/')).toLower
    if name.isEmpty then
      say cfg chatId "Usage: /delcmd name" (html := false)
    else
      let ok ← dbDo cfg "DELETE" "qm_commands" [("name", "eq." ++ name)]
      if !ok then
        say cfg chatId "Could not delete. Check that the qm_commands table exists." (html := false)
      else
        syncMenu b
        say cfg chatId s!"/{name} removed." (html := false)

/-! ## Public info commands -/

def infoCommand (b : Bot) (chatId : Int) (cmd : String) (admin : Bool) : IO Unit := do
  let cfg := b.cfg
  if cmd == "help" then
    let t ← helpText b admin
    say cfg chatId t (markup := some (mainMenu cfg admin))
  else if cmd == "about" then
    say cfg chatId aboutText (markup := some (kb [linkRow cfg]))
  else if cmd == "chains" then
    say cfg chatId chainsText
  else if cmd == "x" then
    say cfg chatId s!"Follow QMantis on X:\n{cfg.xUrl}" (markup := some (kb [[urlBtn "Open X" cfg.xUrl]]))
  else if cmd == "github" then
    say cfg chatId s!"QMantis is open source:\n{cfg.github}"
      (markup := some (kb [[urlBtn "Open GitHub" cfg.github]]))
  else if cmd == "site" then
    let s := siteUrl cfg
    if s.isEmpty then
      say cfg chatId "The website link is not configured yet." (html := false)
    else
      say cfg chatId s!"QMantis website:\n{s}" (markup := some (kb [[urlBtn "Open website" s]]))

/-! ## Inline buttons -/

def watcherOf (cfg : QMConfig) (frm : Json) : IO (Option Json) := do
  match normUsername ((jstr frm "username").getD "") with
  | none => pure none
  | some user =>
    let rows ← dbRows cfg "qm_watchers" [("tg_username", "eq." ++ user), ("select", "*")]
    pure rows[0]?

def onCallback (b : Bot) (cq : Json) : IO Unit := do
  let cfg := b.cfg
  let data := (jstr cq "data").getD ""
  let frm := (jget cq "from").getD Json.null
  let msg := (jget cq "message").getD Json.null
  let chat := (jget msg "chat").getD Json.null
  let some fromId := jint frm "id" | return
  let admin := isAdmin cfg fromId
  let _ ← tgCall cfg "answerCallbackQuery" (Json.mkObj [("callback_query_id", Json.str ((jstr cq "id").getD ""))])
  let some chatId := jint chat "id" | return
  let mid := (jint msg "message_id").getD 0
  if data == "m:help" then
    let t ← helpText b admin
    say cfg chatId t (markup := some (mainMenu cfg admin))
  else if data == "m:wallets" then
    let w ← watcherOf cfg frm
    match w with
    | some row =>
      let t ← walletsText cfg ((jstr row "id").getD "")
      say cfg chatId t
    | none => say cfg chatId "Nothing is saved for you yet. Add wallets on the website."
  else if !admin then
    pure ()
  else if data == "a:panel" then
    say cfg chatId adminText (markup := some adminMenu)
  else if data == "a:stats" then
    let t ← statsText b
    say cfg chatId t
  else if data == "a:cmds" then
    let t ← cmdsText b
    say cfg chatId t
  else if data == "a:sync" then
    syncMenu b
    say cfg chatId "Command menu refreshed." (html := false)
  else if data == "a:bchelp" then
    say cfg chatId "Type /broadcast followed by your message. You will get a preview with Send and Cancel buttons." (html := false)
  else if data == "bc:cancel" then
    let _ ← popPending b fromId
    editText cfg chatId mid "Broadcast cancelled."
  else if data == "bc:send" then
    let job ← popPending b fromId
    let now ← IO.monoMsNow
    match job with
    | none => editText cfg chatId mid "That preview expired. Run /broadcast again."
    | some (text, ts) =>
      if now - ts > pendingTtlMs then
        editText cfg chatId mid "That preview expired. Run /broadcast again."
      else
        editText cfg chatId mid "Sending..."
        let (sent, total, blocked, failed) ← broadcast b text
        let extra := (if blocked > 0 then s!" {blocked} had blocked the bot." else "") ++
                     (if failed > 0 then s!" {failed} failed." else "")
        editText cfg chatId mid s!"Sent to {sent} of {total} subscribers.{extra}"

/-! ## Messages -/

def onMessage (b : Bot) (msg : Json) : IO Unit := do
  let cfg := b.cfg
  let chat := (jget msg "chat").getD Json.null
  if jstr chat "type" != some "private" then
    return
  let some chatId := jint chat "id" | return
  let frm := (jget msg "from").getD Json.null
  let some fromId := jint frm "id" | return
  let text := ((jstr msg "text").getD "").trim
  let admin := isAdmin cfg fromId
  let (cmd, arg) := parseCommand text

  if adminNames.contains cmd then
    if admin then
      adminCommand b chatId fromId cmd arg   -- silently ignored for everyone else
    return
  if infoCmds.contains cmd then
    infoCommand b chatId cmd admin
    return
  if !cmd.isEmpty && !flowCmds.contains cmd then
    let custom ← customCmds b
    match custom.find? (fun c => jstr c "name" == some cmd) with
    | some hit =>
      say cfg chatId ((jstr hit "response").getD "") (html := false) (preview := true)
    | none =>
      say cfg chatId "Unknown command. Send /help to see what I can do." (html := false)
    return

  let some user := normUsername ((jstr frm "username").getD "")
    | say cfg chatId "Set a Telegram username (Settings, Username) and press /start again."
  let rows ← dbRows cfg "qm_watchers" [("tg_username", "eq." ++ user), ("select", "*")]
  match rows[0]? with
  | none =>
    if cmd == "stop" || cmd == "wallets" then
      say cfg chatId "Nothing is saved for you."
    else
      -- Bot-first order: remember the chat now, the welcome comes once wallets are added on the site.
      let _ ← dbDo cfg "POST" "qm_watchers" []
        (some (Json.arr #[Json.mkObj [("tg_username", Json.str user), ("chat_id", toJson chatId)]]))
      say cfg chatId
        s!"Bot connected for @{user}. Now enter @{user} and your wallet addresses on {siteUrl cfg} and your welcome message will arrive here."
        (markup := some (mainMenu cfg admin))
  | some w =>
    let wid := (jstr w "id").getD ""
    if cmd == "stop" then
      let _ ← dbDo cfg "DELETE" "qm_watchers" [("id", "eq." ++ wid)]
      say cfg chatId "Done. Your username and wallets were deleted and you will get no more messages."
    else if cmd == "wallets" then
      let t ← walletsText cfg wid
      say cfg chatId t
    else
      let _ ← dbDo cfg "PATCH" "qm_watchers" [("id", "eq." ++ wid)]
        (some (Json.mkObj [("chat_id", toJson chatId)]))
      let ws ← walletsOf cfg wid
      let welcomed := (jstr w "welcomed_at").isSome
      if ws.isEmpty then
        say cfg chatId s!"You're connected. Add your wallet addresses on {siteUrl cfg} to start watching."
          (markup := some (mainMenu cfg admin))
      else if !welcomed then
        say cfg chatId (welcomeText cfg ws) (markup := some (mainMenu cfg admin))
        let ts ← nowIso
        let _ ← dbDo cfg "PATCH" "qm_watchers" [("id", "eq." ++ wid)]
          (some (Json.mkObj [("welcomed_at", Json.str ts)]))
      else
        say cfg chatId "You're connected. /wallets lists what you watch, /help shows every command, /stop deletes your data."
          (markup := some (mainMenu cfg admin))

def handle (b : Bot) (u : Json) : IO Unit := do
  match jget u "callback_query" with
  | some cq => onCallback b cq
  | none =>
    match jget u "message" with
    | some msg => onMessage b msg
    | none => pure ()

/-! ## Long polling -/

def pollForever (b : Bot) : IO Unit := do
  -- Polling and webhooks are mutually exclusive: clear any old webhook first.
  let _ ← tgCall b.cfg "deleteWebhook" (Json.mkObj [("drop_pending_updates", Json.bool false)])
  try
    syncMenu b
  catch e =>
    IO.eprintln s!"menu sync error: {e}"
  IO.println "QMantis bot polling"
  let mut offset : Option Int := none
  repeat
    let mut fields : List (String × Json) :=
      [("timeout", toJson (50 : Nat)),
       ("allowed_updates", Json.arr #[Json.str "message", Json.str "callback_query"])]
    if let some o := offset then
      fields := fields ++ [("offset", toJson o)]
    let r ← tgCall b.cfg "getUpdates" (Json.mkObj fields) 70
    if tgOk r then
      let updates := ((jget r "result").map jarr).getD #[]
      for u in updates do
        match jint u "update_id" with
        | some id => offset := some (id + 1)
        | none => pure ()
        try
          handle b u
        catch e =>
          IO.eprintln s!"handler error: {e}"
    else
      IO.eprintln s!"getUpdates error: {r.compress}"
      IO.sleep 5000

end QM
