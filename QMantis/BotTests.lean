import QMantis.Core
import QMantis.Util
import QMantis.Net
import QMantis.Bot
import QMantis.Http

/-! Offline tests for the bot and server code: parsing, address detection, escaping,
    keyboards and curl output handling. No network, no database. -/

namespace QM

def runBotTests (fails : IO.Ref Nat) : IO Unit := do
  IO.println "\n== bot and server self-tests =="
  let t := QMantis.check fails

  -- usernames
  t "username: @Alice_9 is normalised" (normUsername "@Alice_9" == some "alice_9")
  t "username: surrounding space and @ are stripped" (normUsername "  @Bob12 " == some "bob12")
  t "username: too short is rejected" (normUsername "abcd" == none)
  t "username: must start with a letter" (normUsername "1abcde" == none)
  t "username: dash is rejected" (normUsername "ab-cde" == none)
  t "username: empty is rejected" (normUsername "" == none)

  -- commands
  t "command: /Start@QMantisBot  hi" (parseCommand "/Start@QMantisBot  hi" == ("start", "hi"))
  t "command: plain text is not a command" (parseCommand "hello there" == ("", ""))
  t "command: bare /help" (parseCommand "/help" == ("help", ""))
  t "command name: docs is valid" (validCmdName "docs")
  t "command name: uppercase is invalid" (!validCmdName "Docs")
  t "command name: leading digit is invalid" (!validCmdName "1x")
  t "command name: empty is invalid" (!validCmdName "")
  t "splitFirstWord keeps the rest of the line" (splitFirstWord "docs read   the docs" == ("docs", "read   the docs"))
  t "built-in commands are reserved" (reservedCmds.contains "start" && reservedCmds.contains "broadcast")

  -- addresses
  t "evm address" (detectChain ("0x" ++ "".pushn 'a' 40) == some "evm")
  t "evm address with a bad character is rejected" (detectChain ("0x" ++ "".pushn 'g' 40) == none)
  t "bech32 bitcoin address" (detectChain "bc1qar0srrr7xfkvy5l643lydnw9re59gtzzwf5mdq" == some "bitcoin")
  t "legacy bitcoin address (P2PKH)" (detectChain "1A1zP1eP5QGefi2DMPTfTL5SLmv7DivfNa" == some "bitcoin")
  t "legacy bitcoin address (P2SH)" (detectChain "3J98t1WpEZ73CNmQviecrnyiWrnqRhWNLy" == some "bitcoin")
  t "solana address" (detectChain "So11111111111111111111111111111111111111112" == some "solana")
  t "solana system program id" (detectChain "11111111111111111111111111111111" == some "solana")
  t "garbage is rejected" (detectChain "hello world" == none)
  t "empty is rejected" (detectChain "" == none)

  -- text helpers
  t "urlEncode escapes space and ampersand" (urlEncode "a b&c" == "a%20b%26c")
  t "urlEncode keeps PostgREST filters readable" (urlEncode "eq.abc,def" == "eq.abc,def")
  t "uptime 0" (uptimeText 0 == "0m")
  t "uptime 1d 1h 5m" (uptimeText (86400 + 3600 + 300) == "1d 1h 5m")
  t "escHtml" (escHtml "<a&b>" == "&lt;a&amp;b&gt;")
  t "chain labels" (chainLabel "evm" == "EVM (ETH, BNB, AVAX, POL)")

  -- json helpers
  match Lean.Json.parse "{\"a\":{\"b\":\"x\"},\"n\":-5,\"l\":[1,2]}" with
  | Except.error _ => t "json parses" false
  | Except.ok j =>
    t "jget / jstr reach nested strings" ((jget j "a").bind (fun o => jstr o "b") == some "x")
    t "jint reads negatives (Telegram group ids)" (jint j "n" == some (-5))
    t "jarr reads arrays" ((jget j "l").map (fun a => (jarr a).size) == some 2)

  -- keyboards
  let sample := kb [[urlBtn "X" "https://x.com"]]
  t "keyboard has an inline_keyboard" (sample.compress.startsWith "{\"inline_keyboard\":[[")

  -- welcome message
  let cfg : QMConfig := {}
  let w := welcomeText cfg #[Lean.Json.mkObj [("address", Lean.Json.str "0xabc"), ("chain", Lean.Json.str "evm")]]
  t "welcome mentions the product and the wallet" (w.startsWith "<b>Welcome to QMantis</b>" && (w.splitOn "0xabc").length == 2)

  -- curl output
  let raw := "HTTP/1.1 200 OK\r\nContent-Range: 0-0/5\r\nContent-Type: application/json\r\n\r\n[{\"id\":1}]"
  let r := parseRaw raw
  t "parseRaw: status" (r.status == 200)
  t "parseRaw: headers are lowercased" ((r.headers.find? (fun p => p.1 == "content-range")).map (fun p => p.2) == some "0-0/5")
  t "parseRaw: body" (r.body == "[{\"id\":1}]")
  let r2 := parseRaw ("HTTP/1.1 100 Continue\r\n\r\n" ++ raw)
  t "parseRaw: skips 100 Continue" (r2.status == 200 && r2.body == "[{\"id\":1}]")

  -- http helpers
  t "content types" (contentType "index.html" == "text/html; charset=utf-8" && contentType "a.json" == "application/json")
  t "status reasons" (reasonOf 404 == "Not Found" && reasonOf 429 == "Too Many Requests")

end QM
