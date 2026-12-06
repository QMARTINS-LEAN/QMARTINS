import Lean.Data.Json
open Lean

/-! Pure helpers: JSON access, parsing, address detection, escaping.
    Nothing in here does I/O, so all of it is covered by `QMantis/BotTests.lean`. -/

namespace QM

/-! ## JSON access -/

def jget (j : Json) (k : String) : Option Json := (j.getObjVal? k).toOption

def jstr (j : Json) (k : String) : Option String :=
  (jget j k).bind fun v => v.getStr?.toOption

def jint (j : Json) (k : String) : Option Int :=
  (jget j k).bind fun v => v.getInt?.toOption

def jarr (j : Json) : Array Json := (j.getArr?.toOption).getD #[]

/-! ## Strings -/

def isHexChar (c : Char) : Bool :=
  c.isDigit || (97 ≤ c.toNat && c.toNat ≤ 102) || (65 ≤ c.toNat && c.toNat ≤ 70)

def escHtml (s : String) : String :=
  ((s.replace "&" "&amp;").replace "<" "&lt;").replace ">" "&gt;"

/-- Split off the first whitespace-delimited word; the rest is trimmed. -/
def splitFirstWord (s : String) : String × String :=
  let t := s.trim
  let (h, r) := t.toList.span (fun c => !c.isWhitespace)
  (String.mk h, (String.mk r).trim)

/-- `"/Start@MyBot  hi"` becomes `("start", "hi")`; text that is not a command gives `("", "")`. -/
def parseCommand (text : String) : String × String :=
  if text.startsWith "/" then
    let (h, r) := splitFirstWord text
    let name := ((h.drop 1).splitOn "@").headD ""
    (name.toLower, r)
  else
    ("", "")

/-- Telegram username: 5 to 32 chars, starts with a letter, then a-z 0-9 _ (lowercased, no @). -/
def normUsername (s : String) : Option String :=
  let u := ((s.trim).dropWhile (· == '@')).toLower
  match u.toList with
  | [] => none
  | c :: rest =>
    if c.isLower && u.length ≥ 5 && u.length ≤ 32 &&
        rest.all (fun d => d.isLower || d.isDigit || d == '_') then some u else none

/-- Custom command name: a-z first, then a-z 0-9 _, at most 32 chars. -/
def validCmdName (s : String) : Bool :=
  match s.toList with
  | [] => false
  | c :: rest =>
    c.isLower && s.length ≤ 32 && rest.all (fun d => d.isLower || d.isDigit || d == '_')

def uptimeText (sec : Nat) : String :=
  let d := sec / 86400
  let h := (sec % 86400) / 3600
  let m := (sec % 3600) / 60
  (if d > 0 then toString d ++ "d " else "") ++
  (if h > 0 || d > 0 then toString h ++ "h " else "") ++ toString m ++ "m"

def hexNibble (n : Nat) : Char := Char.ofNat (if n < 10 then 48 + n else 55 + n)

/-- Percent-encode for a URL query (keeps letters, digits and `-_.~,*:`). -/
def urlEncode (s : String) : String := Id.run do
  let mut out := ""
  for b in s.toUTF8.data do
    let n := b.toNat
    let c := Char.ofNat n
    if n < 128 && (c.isAlphanum || c == '-' || c == '_' || c == '.' || c == '~' ||
        c == ',' || c == '*' || c == ':') then
      out := out.push c
    else
      out := out.push '%'
      out := out.push (hexNibble (n / 16))
      out := out.push (hexNibble (n % 16))
  return out

/-! ## Wallet address detection (Solana, EVM, Bitcoin; public addresses only) -/

def b58Alphabet : String := "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz"

def b58Index (c : Char) : Option Nat := Id.run do
  let mut i := 0
  for d in b58Alphabet.toList do
    if d == c then
      return some i
    i := i + 1
  return none

/-- Byte length of a base58 string, or `none` if it has an invalid character. -/
def b58ByteLen (s : String) : Option Nat := Id.run do
  let mut n : Nat := 0
  for ch in s.toList do
    match b58Index ch with
    | none => return none
    | some i => n := n * 58 + i
  let zeros := (s.toList.takeWhile (· == '1')).length
  let bits := if n == 0 then 0 else Nat.log2 n + 1
  return some (zeros + (bits + 7) / 8)

def isBech32Lower (c : Char) : Bool :=
  (c.isLower && c != 'b' && c != 'i' && c != 'o') || (c.isDigit && c != '1')

def isBech32Upper (c : Char) : Bool :=
  (c.isUpper && c != 'B' && c != 'I' && c != 'O') || (c.isDigit && c != '1')

/-- `"evm"`, `"bitcoin"`, `"solana"`, or `none` when the text is not a recognised address. -/
def detectChain (addr : String) : Option String :=
  let a := addr.trim
  let cs := a.toList
  if a.length == 42 && a.startsWith "0x" && (cs.drop 2).all isHexChar then
    some "evm"
  else if (a.startsWith "bc1" && a.length ≥ 14 && a.length ≤ 74 && (cs.drop 3).all isBech32Lower) ||
      (a.startsWith "BC1" && a.length ≥ 14 && a.length ≤ 74 && (cs.drop 3).all isBech32Upper) then
    some "bitcoin"
  else if a.length ≥ 25 && a.length ≤ 44 then
    match b58ByteLen a with
    | some 32 => some "solana"
    | some 25 => if a.startsWith "1" || a.startsWith "3" then some "bitcoin" else none
    | _ => none
  else
    none

def chainLabel (chain : String) : String :=
  if chain == "solana" then "Solana"
  else if chain == "evm" then "EVM (ETH, BNB, AVAX, POL)"
  else if chain == "bitcoin" then "Bitcoin"
  else chain

end QM
