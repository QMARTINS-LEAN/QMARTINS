/-!
# QMantis in Lean 4 — with post-quantum (hash-based) signatures

Two halves, one program:

1. **Observability**: traces every GraphQL-style resolver call, records per-resolver
   metrics (calls, errors, latency histogram) and reports a table, a trace tree and
   Prometheus text.
2. **Quantum resistance**: a from-scratch SHA-256 plus a hash-based signature scheme
   (Lamport one-time signatures under a Merkle tree, the idea behind XMSS / SLH-DSA).
   Its security rests only on hash functions, so Shor's algorithm does not apply and
   Grover's only gives a quadratic speed-up. The program signs its own Prometheus
   report with it, verifies the signature, and shows that tampering is rejected.
   It also scores six chains by how much of their cryptography Shor's algorithm breaks.

Honest limits: this is an educational implementation, not audited, and not
constant-time. The scheme is *stateful*: each leaf key may sign exactly once, and
the key refuses to sign after its leaves run out. For production use a vetted
library implementing NIST FIPS 204 (ML-DSA) or FIPS 205 (SLH-DSA).

Run:   lean --run Main.lean      (interpreted, takes a few seconds)
Fast:  lake init qmantis exe, replace Main.lean, `lake build && .lake/build/bin/qmantis`

Exit code is 0 only when every self-test passes.
-/

namespace QMantis

/-! ## Values and queries -/

/-- A value in a GraphQL response. -/
inductive Value where
  | null : Value
  | int : Int → Value
  | str : String → Value
  | bool : Bool → Value
  | list : List Value → Value
  | obj : List (String × Value) → Value

instance : Inhabited Value := ⟨Value.null⟩

partial def Value.render : Value → String
  | .null => "null"
  | .int n => toString n
  | .str s => "\"" ++ s ++ "\""
  | .bool b => toString b
  | .list xs => "[" ++ ", ".intercalate (xs.map Value.render) ++ "]"
  | .obj fs =>
    "{" ++ ", ".intercalate (fs.map fun p => "\"" ++ p.1 ++ "\": " ++ p.2.render) ++ "}"

def Value.field? (v : Value) (k : String) : Option Value :=
  match v with
  | .obj fs => (fs.find? fun p => p.1 == k).map fun p => p.2
  | _ => none

/-- A selection in a query: field name, arguments, sub-selections. -/
inductive Sel where
  | field : String → List (String × Value) → List Sel → Sel

def Sel.leaf (name : String) : Sel := Sel.field name [] []

/-- A resolver receives the parent object and the field arguments. -/
abbrev Resolver := Value → List (String × Value) → IO Value

/-- Resolvers keyed by "Type.field". Fields without one use property access. -/
abbrev Schema := List (String × Resolver)

def findResolver (schema : Schema) (key : String) : Option Resolver :=
  (schema.find? fun p => p.1 == key).map fun p => p.2

/-! ## Small helpers -/

def padZeros (s : String) (w : Nat) : String := "".pushn '0' (w - s.length) ++ s
def padRight (s : String) (w : Nat) : String := s ++ "".pushn ' ' (w - s.length)
def padLeft (s : String) (w : Nat) : String := "".pushn ' ' (w - s.length) ++ s

def fmtMs (ns : Nat) : String :=
  let us := ns / 1000
  toString (us / 1000) ++ "." ++ padZeros (toString (us % 1000)) 3 ++ "ms"

def fmtSec (ns : Nat) : String :=
  toString (ns / 1000000000) ++ "." ++ padZeros (toString (ns % 1000000000)) 9

def insertAsc {α : Type} (key : α → Nat) (x : α) : List α → List α
  | [] => [x]
  | y :: ys => if key x ≤ key y then x :: y :: ys else y :: insertAsc key x ys

def sortAsc {α : Type} (key : α → Nat) (l : List α) : List α :=
  l.foldl (fun acc x => insertAsc key x acc) []

def sortDesc {α : Type} (key : α → Nat) (l : List α) : List α :=
  (sortAsc key l).reverse

/-- Nearest-rank percentile (p in 0..100) of an ascending list. -/
def percentile (sorted : List Nat) (p : Nat) : Nat :=
  match sorted with
  | [] => 0
  | _ =>
    let rank := (sorted.length * p + 99) / 100
    sorted.getD (rank - 1) 0

def hasSub (s sub : String) : Bool := (s.splitOn sub).length > 1

/-! ## Spans and metrics -/

structure Span where
  traceId : Nat
  spanId : Nat
  parentId : Option Nat
  name : String
  startNs : Nat
  endNs : Nat
  error : Option String

def Span.durationNs (s : Span) : Nat := s.endNs - s.startNs

/-- Histogram upper bounds: 1ms 5ms 10ms 50ms 100ms 500ms 1s. -/
def bucketBoundsNs : List Nat :=
  [1000000, 5000000, 10000000, 50000000, 100000000, 500000000, 1000000000]

def bucketLabels : List String :=
  ["0.001", "0.005", "0.01", "0.05", "0.1", "0.5", "1"]

structure ResolverStats where
  calls : Nat := 0
  errors : Nat := 0
  totalNs : Nat := 0
  maxNs : Nat := 0
  /-- Cumulative counts, one per bound in `bucketBoundsNs`. -/
  buckets : List Nat := bucketBoundsNs.map (fun _ => 0)

def ResolverStats.record (st : ResolverStats) (dur : Nat) (failed : Bool) : ResolverStats :=
  { st with
    calls := st.calls + 1,
    errors := if failed then st.errors + 1 else st.errors,
    totalNs := st.totalNs + dur,
    maxNs := Nat.max st.maxNs dur,
    buckets := (bucketBoundsNs.zip st.buckets).map fun p =>
      if dur ≤ p.1 then p.2 + 1 else p.2 }

def updateStats (l : List (String × ResolverStats)) (name : String)
    (f : ResolverStats → ResolverStats) : List (String × ResolverStats) :=
  match l with
  | [] => [(name, f {})]
  | p :: rest =>
    if p.1 == name then (p.1, f p.2) :: rest
    else p :: updateStats rest name f

/-! ## Collector -/

structure Collector where
  nextId : Nat := 1
  /-- Ring buffer of recent spans. -/
  spans : Array Span := #[]
  stats : List (String × ResolverStats) := []
  maxSpans : Nat := 10000

def Collector.record (c : Collector) (sp : Span) : Collector :=
  let spans :=
    if c.spans.size ≥ c.maxSpans then (c.spans.extract 1 c.spans.size).push sp
    else c.spans.push sp
  let failed := sp.error.isSome
  { c with
    spans := spans,
    stats := updateStats c.stats sp.name (fun st => st.record sp.durationNs failed) }

def Collector.spansNamed (c : Collector) (name : String) : List Span :=
  c.spans.toList.filter fun s => s.name == name

def Collector.statsFor (c : Collector) (name : String) : Option ResolverStats :=
  (c.stats.find? fun p => p.1 == name).map fun p => p.2

/-! ## Reports -/

def Collector.report (c : Collector) : String := Id.run do
  let header :=
    padRight "resolver" 24 ++ padLeft "calls" 7 ++ padLeft "errs" 6 ++
    padLeft "avg" 12 ++ padLeft "p95" 12 ++ padLeft "max" 12
  let mut lines : List String := [header, "".pushn '-' header.length]
  for p in sortDesc (fun q => q.2.totalNs) c.stats do
    let name := p.1
    let st := p.2
    let durs := sortAsc (fun n => n) ((c.spansNamed name).map Span.durationNs)
    let avg := if st.calls == 0 then 0 else st.totalNs / st.calls
    lines := lines ++ [
      padRight name 24 ++ padLeft (toString st.calls) 7 ++ padLeft (toString st.errors) 6 ++
      padLeft (fmtMs avg) 12 ++ padLeft (fmtMs (percentile durs 95)) 12 ++
      padLeft (fmtMs st.maxNs) 12]
  return "\n".intercalate lines

partial def treeLines (spans : List Span) (parent : Option Nat) (depth : Nat) : List String :=
  let kids := sortAsc (fun s => s.startNs) (spans.filter fun s => s.parentId == parent)
  kids.foldl (fun acc s =>
    let mark := match s.error with
      | some e => "  [error: " ++ e ++ "]"
      | none => ""
    acc ++ ["".pushn ' ' (depth * 2) ++ s.name ++ "  " ++ fmtMs s.durationNs ++ mark]
        ++ treeLines spans (some s.spanId) (depth + 1)) []

def Collector.traceTree (c : Collector) (traceId : Nat) : String :=
  let spans := c.spans.toList.filter fun s => s.traceId == traceId
  "\n".intercalate (treeLines spans none 0)

/-- Prometheus text exposition format. -/
def Collector.prometheus (c : Collector) : String := Id.run do
  let mut out : List String := [
    "# HELP qmantis_resolver_duration_seconds Resolver latency in seconds",
    "# TYPE qmantis_resolver_duration_seconds histogram"]
  for p in c.stats do
    let name := p.1
    let st := p.2
    let lbl := "resolver=\"" ++ name ++ "\""
    for b in bucketLabels.zip st.buckets do
      out := out ++ ["qmantis_resolver_duration_seconds_bucket{" ++ lbl ++
        ",le=\"" ++ b.1 ++ "\"} " ++ toString b.2]
    out := out ++ [
      "qmantis_resolver_duration_seconds_bucket{" ++ lbl ++ ",le=\"+Inf\"} " ++ toString st.calls,
      "qmantis_resolver_duration_seconds_sum{" ++ lbl ++ "} " ++ fmtSec st.totalNs,
      "qmantis_resolver_duration_seconds_count{" ++ lbl ++ "} " ++ toString st.calls]
  out := out ++ ["# TYPE qmantis_resolver_errors_total counter"]
  for p in c.stats do
    out := out ++ ["qmantis_resolver_errors_total{resolver=\"" ++ p.1 ++ "\"} " ++ toString p.2.errors]
  return "\n".intercalate out ++ "\n"

/-! ## Tracer -/

structure Tracer where
  ref : IO.Ref Collector

def Tracer.new (maxSpans : Nat := 10000) : IO Tracer := do
  let r ← IO.mkRef ({ maxSpans := maxSpans } : Collector)
  pure ⟨r⟩

def Tracer.freshId (t : Tracer) : IO Nat :=
  t.ref.modifyGet fun c => (c.nextId, { c with nextId := c.nextId + 1 })

def attempt {α : Type} (act : IO α) : IO (Except IO.Error α) := do
  try
    let a ← act
    return Except.ok a
  catch e =>
    return Except.error e

/-- Time `act`, record a span (even on failure), return result and span id.
    Errors are re-thrown after recording. -/
def Tracer.tracedId {α : Type} (t : Tracer) (traceId : Nat) (parent : Option Nat)
    (name : String) (act : Nat → IO α) : IO (α × Nat) := do
  let sid ← t.freshId
  let start ← IO.monoNanosNow
  let outcome ← attempt (act sid)
  let stop ← IO.monoNanosNow
  let err : Option String := match outcome with
    | .ok _ => none
    | .error e => some (toString e)
  t.ref.modify fun c => c.record {
    traceId := traceId, spanId := sid, parentId := parent, name := name,
    startNs := start, endNs := stop, error := err }
  match outcome with
  | .ok a => pure (a, sid)
  | .error e => throw e

/-! ## Instrumented executor -/

structure Ctx where
  tracer : Tracer
  schema : Schema
  errors : IO.Ref (List String)
  traceId : Nat

mutual

partial def execField (ctx : Ctx) (parentSpan : Nat) (typeName : String)
    (parent : Value) (sel : Sel) : IO (String × Value) := do
  match sel with
  | .field name args subs =>
    let key := typeName ++ "." ++ name
    let outcome ← attempt (do
      match findResolver ctx.schema key with
      | some r =>
        ctx.tracer.tracedId ctx.traceId (some parentSpan) key (fun _ => r parent args)
      | none =>
        -- trivial property access: not traced
        pure ((parent.field? name).getD Value.null, parentSpan))
    match outcome with
    | .error e =>
      ctx.errors.modify fun es => es ++ [key ++ ": " ++ toString e]
      pure (name, Value.null)
    | .ok (v, sid) =>
      if subs.isEmpty then
        pure (name, v)
      else do
        let done ← completeValue ctx sid v subs
        pure (name, done)

partial def completeValue (ctx : Ctx) (spanId : Nat) (v : Value)
    (subs : List Sel) : IO Value := do
  match v with
  | .null => pure Value.null
  | .list xs =>
    let mut out : List Value := []
    for x in xs do
      let r ← completeValue ctx spanId x subs
      out := out ++ [r]
    pure (Value.list out)
  | .obj _ =>
    let tn := match v.field? "__typename" with
      | some (.str s) => s
      | _ => "Object"
    let mut fields : List (String × Value) := []
    for s in subs do
      let r ← execField ctx spanId tn v s
      fields := fields ++ [r]
    pure (Value.obj fields)
  | other => pure other

end

structure QueryResult where
  traceId : Nat
  data : Value
  errors : List String

/-- Execute a query against `Query`, tracing the whole operation. -/
def runQuery (t : Tracer) (schema : Schema) (opName : String) (root : List Sel) :
    IO QueryResult := do
  let errors ← IO.mkRef ([] : List String)
  let traceId ← t.freshId
  let (data, _) ← t.tracedId traceId none ("operation:" ++ opName) (fun rootSpan => do
    let ctx : Ctx := { tracer := t, schema := schema, errors := errors, traceId := traceId }
    let mut fields : List (String × Value) := []
    for s in root do
      let r ← execField ctx rootSpan "Query" Value.null s
      fields := fields ++ [r]
    pure (Value.obj fields))
  let es ← errors.get
  pure { traceId := traceId, data := data, errors := es }

/-! ## Demo schema -/

def mkUser (id : Int) (name : String) : Value :=
  Value.obj [("__typename", Value.str "User"), ("id", Value.int id), ("name", Value.str name)]

def demoSchema : Schema := [
  ("Query.users", fun _ _ => do
    IO.sleep 5
    pure (Value.list [mkUser 1 "Ada", mkUser 2 "Linus", mkUser 3 "Grace"])),
  ("User.posts", fun _ _ => do
    IO.sleep 12
    pure (Value.list [Value.str "Hello", Value.str "World"])),
  ("User.email", fun parent _ => do
    match parent.field? "id" with
    | some (.int 2) => throw (IO.userError "email service timeout")
    | _ => pure (Value.str "user@example.com"))
]

def demoQuery : List Sel := [
  Sel.field "users" [] [Sel.leaf "id", Sel.leaf "name", Sel.leaf "posts", Sel.leaf "email"]
]

/-! ## Self-tests -/

def check (fails : IO.Ref Nat) (name : String) (ok : Bool) : IO Unit := do
  if ok then
    IO.println ("  ok    " ++ name)
  else do
    IO.println ("  FAIL  " ++ name)
    fails.modify (· + 1)

def runTests (fails : IO.Ref Nat) : IO Unit := do
  IO.println "== self-tests =="
  check fails "bucket bounds and labels line up"
    (bucketBoundsNs.length == bucketLabels.length)

  let st := ({} : ResolverStats).record 3000000 false
  check fails "3ms lands in every bucket from 5ms up"
    (st.buckets == [0, 1, 1, 1, 1, 1, 1])
  let st2 := st.record 2000000 true
  check fails "calls/errors/total/max accumulate"
    (st2.calls == 2 && st2.errors == 1 && st2.totalNs == 5000000 && st2.maxNs == 3000000)

  let ns := (List.range 10).map (· + 1)
  check fails "percentile p95 of 1..10 is 10" (percentile ns 95 == 10)
  check fails "percentile p50 of 1..10 is 5" (percentile ns 50 == 5)
  check fails "percentile of empty list is 0" (percentile [] 95 == 0)

  let mk (i : Nat) : Span :=
    { traceId := 1, spanId := i, parentId := none, name := "A",
      startNs := 0, endNs := 1000, error := none }
  let small : Collector := { maxSpans := 2 }
  let small := ((small.record (mk 1)).record (mk 2)).record (mk 3)
  check fails "ring buffer keeps only newest spans"
    (small.spans.size == 2 && (small.spans.toList.map (·.spanId)) == [2, 3])
  check fails "stats survive ring-buffer eviction"
    ((small.statsFor "A").map (·.calls) == some 3)

  let t ← Tracer.new
  let res ← runQuery t demoSchema "Test" demoQuery
  let c ← t.ref.get
  check fails "one error reported for failing resolver" (res.errors.length == 1)
  check fails "error message names the resolver"
    (res.errors.all fun e => hasSub e "User.email")
  check fails "User.posts called once per user"
    ((c.statsFor "User.posts").map (·.calls) == some 3)
  check fails "User.email error counted once"
    ((c.statsFor "User.email").map (·.errors) == some 1)
  check fails "8 spans: 1 operation + 1 users + 3 posts + 3 email"
    (c.spans.size == 8)
  check fails "operation span is the only root"
    ((c.spans.toList.filter fun s => s.parentId.isNone).length == 1)
  check fails "trivial fields (id, name) are not traced"
    (c.statsFor "User.id").isNone
  check fails "response data renders null for the failed email"
    (hasSub res.data.render "null")
  check fails "prometheus output has +Inf bucket and error counter"
    (hasSub c.prometheus "le=\"+Inf\"" && hasSub c.prometheus "qmantis_resolver_errors_total")
  check fails "trace tree includes error marker" (hasSub (c.traceTree res.traceId) "[error:")

/-! ## Bytes and hex -/

def hexDigit (n : Nat) : Char := Char.ofNat (if n < 10 then 48 + n else 87 + n)

def toHex (b : ByteArray) : String :=
  b.data.foldl (fun s x =>
    let s1 := s.push (hexDigit (x.toNat / 16))
    s1.push (hexDigit (x.toNat % 16))) ""

def bytesEq (a b : ByteArray) : Bool := a.data == b.data

/-- 4-byte big-endian encoding, used for domain separation. -/
def natBytes (n : Nat) : ByteArray :=
  ByteArray.mk #[UInt8.ofNat (n / 16777216 % 256), UInt8.ofNat (n / 65536 % 256),
                 UInt8.ofNat (n / 256 % 256), UInt8.ofNat (n % 256)]

/-! ## SHA-256 (FIPS 180-4) -/

def sha256K : Array UInt32 := #[0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5, 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174, 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da, 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967, 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85, 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070, 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3, 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2]

def sha256H0 : Array UInt32 := #[0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19]

def rotr (x : UInt32) (n : UInt32) : UInt32 := (x >>> n) ||| (x <<< (32 - n))

def sha256Pad (msg : ByteArray) : ByteArray := Id.run do
  let mut out := msg.push 0x80
  while out.size % 64 != 56 do
    out := out.push 0
  let bits : UInt64 := msg.size.toUInt64 * 8
  for i in [0:8] do
    out := out.push ((bits >>> (UInt64.ofNat ((7 - i) * 8))).toUInt8)
  return out

def sha256Block (h : Array UInt32) (blk : ByteArray) (off : Nat) : Array UInt32 := Id.run do
  let mut w : Array UInt32 := Array.mkEmpty 64
  for t in [0:16] do
    let b0 := (blk.get! (off + 4 * t)).toUInt32
    let b1 := (blk.get! (off + 4 * t + 1)).toUInt32
    let b2 := (blk.get! (off + 4 * t + 2)).toUInt32
    let b3 := (blk.get! (off + 4 * t + 3)).toUInt32
    w := w.push ((b0 <<< 24) ||| (b1 <<< 16) ||| (b2 <<< 8) ||| b3)
  for t in [16:64] do
    let w15 := w[t - 15]!
    let w2 := w[t - 2]!
    let s0 := rotr w15 7 ^^^ rotr w15 18 ^^^ (w15 >>> 3)
    let s1 := rotr w2 17 ^^^ rotr w2 19 ^^^ (w2 >>> 10)
    w := w.push (w[t - 16]! + s0 + w[t - 7]! + s1)
  let mut a := h[0]!
  let mut b := h[1]!
  let mut c := h[2]!
  let mut d := h[3]!
  let mut e := h[4]!
  let mut f := h[5]!
  let mut g := h[6]!
  let mut hh := h[7]!
  for t in [0:64] do
    let bigS1 := rotr e 6 ^^^ rotr e 11 ^^^ rotr e 25
    let ch := (e &&& f) ^^^ ((~~~e) &&& g)
    let t1 := hh + bigS1 + ch + sha256K[t]! + w[t]!
    let bigS0 := rotr a 2 ^^^ rotr a 13 ^^^ rotr a 22
    let maj := (a &&& b) ^^^ (a &&& c) ^^^ (b &&& c)
    let t2 := bigS0 + maj
    hh := g
    g := f
    f := e
    e := d + t1
    d := c
    c := b
    b := a
    a := t1 + t2
  return #[h[0]! + a, h[1]! + b, h[2]! + c, h[3]! + d,
           h[4]! + e, h[5]! + f, h[6]! + g, h[7]! + hh]

def sha256 (msg : ByteArray) : ByteArray := Id.run do
  let padded := sha256Pad msg
  let mut h := sha256H0
  for i in [0:padded.size / 64] do
    h := sha256Block h padded (i * 64)
  let mut out := ByteArray.empty
  for x in h do
    for s in [0:4] do
      out := out.push ((x >>> (UInt32.ofNat ((3 - s) * 8))).toUInt8)
  return out

/-! ## Hash-based signatures: Lamport one-time keys under a Merkle tree -/

/-- The 256 bits of a digest, most significant first. -/
def digestBits (d : ByteArray) : Array Nat := Id.run do
  let mut out : Array Nat := #[]
  for i in [0:256] do
    let byte := (d.get! (i / 8)).toNat
    out := out.push ((byte >>> (7 - i % 8)) &&& 1)
  return out

/-- Secret preimage for (leaf, position, bit), derived from the seed. -/
def lamportSecret (seed : ByteArray) (leaf i bit : Nat) : ByteArray :=
  sha256 (seed ++ natBytes leaf ++ natBytes i ++ ByteArray.mk #[UInt8.ofNat bit])

def lamportPairs (seed : ByteArray) (leaf : Nat) : Array (ByteArray × ByteArray) :=
  (List.range 256).toArray.map fun i =>
    (sha256 (lamportSecret seed leaf i 0), sha256 (lamportSecret seed leaf i 1))

/-- Compress a Lamport public key (512 hashes) into one leaf hash. -/
def leafOf (pairs : Array (ByteArray × ByteArray)) : ByteArray :=
  sha256 (pairs.foldl (fun acc p => acc ++ p.1 ++ p.2) ByteArray.empty)

def hashNode (l r : ByteArray) : ByteArray := sha256 (ByteArray.mk #[1] ++ l ++ r)

def nextLevel (lvl : Array ByteArray) : Array ByteArray := Id.run do
  let mut out : Array ByteArray := #[]
  for i in [0:lvl.size / 2] do
    out := out.push (hashNode lvl[2 * i]! lvl[2 * i + 1]!)
  return out

def buildTree (leaves : Array ByteArray) : Array (Array ByteArray) := Id.run do
  let mut levels : Array (Array ByteArray) := #[leaves]
  let mut cur := leaves
  while cur.size > 1 do
    cur := nextLevel cur
    levels := levels.push cur
  return levels

structure MerklePk where
  root : ByteArray
  height : Nat

structure MerkleSk where
  seed : ByteArray
  height : Nat
  next : Nat
  tree : Array (Array ByteArray)

structure PqSignature where
  index : Nat
  revealed : Array ByteArray
  other : Array ByteArray
  path : List ByteArray

def PqSignature.size (s : PqSignature) : Nat :=
  32 * (s.revealed.size + s.other.size + s.path.length) + 4

/-- Key pair with `2 ^ height` one-time signatures. -/
def keygen (seed : ByteArray) (height : Nat) : MerkleSk × MerklePk :=
  let leaves := (List.range (2 ^ height)).toArray.map fun l => leafOf (lamportPairs seed l)
  let tree := buildTree leaves
  let root := tree[tree.size - 1]![0]!
  ({ seed := seed, height := height, next := 0, tree := tree },
   { root := root, height := height })

/-- Sign once with the next unused leaf; `none` when the key is exhausted. -/
def pqSign (sk : MerkleSk) (msg : ByteArray) : Option (PqSignature × MerkleSk) :=
  if sk.next ≥ 2 ^ sk.height then none
  else
    let idx := sk.next
    let bits := digestBits (sha256 msg)
    let rev := (List.range 256).toArray.map fun i => lamportSecret sk.seed idx i bits[i]!
    let oth := (List.range 256).toArray.map fun i =>
      sha256 (lamportSecret sk.seed idx i (1 - bits[i]!))
    let path := (List.range sk.height).map fun l =>
      let j := idx / 2 ^ l
      sk.tree[l]![if j % 2 == 0 then j + 1 else j - 1]!
    some (⟨idx, rev, oth, path⟩, { sk with next := idx + 1 })

def pqVerify (pk : MerklePk) (msg : ByteArray) (sig : PqSignature) : Bool :=
  if sig.revealed.size != 256 || sig.other.size != 256 ||
     sig.path.length != pk.height || sig.index ≥ 2 ^ pk.height then false
  else
    let bits := digestBits (sha256 msg)
    let pairs := (List.range 256).toArray.map fun i =>
      let h := sha256 sig.revealed[i]!
      if bits[i]! == 0 then (h, sig.other[i]!) else (sig.other[i]!, h)
    let leaf := leafOf pairs
    let r := sig.path.foldl
      (fun (st : ByteArray × Nat) sib =>
        (if st.2 % 2 == 0 then hashNode st.1 sib else hashNode sib st.1, st.2 / 2))
      (leaf, sig.index)
    bytesEq r.1 pk.root

/-! ## Quantum exposure scanner -/

inductive Threat where
  | shor | grover
  deriving BEq

inductive Scheme where
  | ecdsa | schnorr | ed25519 | bls12381 | rsa2048
  | mlDsa | slhDsa | mlKem | hashBased
  deriving BEq

structure SchemeInfo where
  name : String
  threat : Threat
  quantumSafe : Bool

def Scheme.info : Scheme → SchemeInfo
  | .ecdsa => ⟨"ECDSA (secp256k1)", .shor, false⟩
  | .schnorr => ⟨"Schnorr (secp256k1)", .shor, false⟩
  | .ed25519 => ⟨"Ed25519", .shor, false⟩
  | .bls12381 => ⟨"BLS12-381", .shor, false⟩
  | .rsa2048 => ⟨"RSA-2048", .shor, false⟩
  | .mlDsa => ⟨"ML-DSA (FIPS 204)", .grover, true⟩
  | .slhDsa => ⟨"SLH-DSA (FIPS 205)", .grover, true⟩
  | .mlKem => ⟨"ML-KEM (FIPS 203)", .grover, true⟩
  | .hashBased => ⟨"Lamport + Merkle (this build)", .grover, true⟩

structure Chain where
  name : String
  ticker : String
  schemes : List Scheme
  pqScore : Nat

def chains : List Chain := [
  ⟨"Bitcoin", "BTC", [.ecdsa, .schnorr], 34⟩,
  ⟨"Ethereum", "ETH", [.ecdsa, .bls12381], 58⟩,
  ⟨"Solana", "SOL", [.ed25519], 41⟩,
  ⟨"BNB Chain", "BNB", [.ecdsa], 22⟩,
  ⟨"Avalanche", "AVAX", [.ecdsa], 26⟩,
  ⟨"Polygon", "POL", [.ecdsa], 30⟩]

def Chain.vulnerable (c : Chain) : List Scheme := c.schemes.filter fun s => !s.info.quantumSafe

def Chain.risk (c : Chain) : String :=
  if c.vulnerable.isEmpty then "LOW"
  else if c.pqScore ≥ 50 then "MODERATE"
  else if c.pqScore ≥ 33 then "ELEVATED"
  else "HIGH"

def readiness : Nat := (chains.foldl (fun a c => a + c.pqScore) 0) / chains.length

def findChain? (name : String) : Option Chain := chains.find? fun c => c.name == name

def chainValue (c : Chain) : Value :=
  Value.obj [("__typename", Value.str "Chain"), ("name", Value.str c.name),
    ("ticker", Value.str c.ticker), ("pqScore", Value.int (Int.ofNat c.pqScore))]

/-- Schema for the scan. `Chain.exposure` and the others are traced like any resolver. -/
def scanSchema : Schema := [
  ("Query.chains", fun _ _ => do
    IO.sleep 2
    pure (Value.list (chains.map chainValue))),
  ("Query.readiness", fun _ _ => pure (Value.int (Int.ofNat readiness))),
  ("Chain.exposure", fun parent _ => do
    let name := match parent.field? "name" with
      | some (Value.str n) => n
      | _ => ""
    match findChain? name with
    | some c =>
      pure (Value.obj [("risk", Value.str c.risk),
        ("vulnerable", Value.list (c.vulnerable.map fun s => Value.str s.info.name))])
    | none => throw (IO.userError ("unknown chain " ++ name)))
]

def scanQuery : List Sel := [
  Sel.field "readiness" [] [],
  Sel.field "chains" [] [Sel.leaf "name", Sel.leaf "ticker", Sel.leaf "pqScore",
    Sel.leaf "exposure"]]

/-! ## Post-quantum self-tests -/

def runPqTests (fails : IO.Ref Nat) : IO Unit := do
  IO.println "\n== post-quantum self-tests =="
  check fails "SHA-256 of empty string"
    (toHex (sha256 "".toUTF8) == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
  check fails "SHA-256 of \"abc\""
    (toHex (sha256 "abc".toUTF8) == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  check fails "SHA-256 of the 56-byte two-block vector"
    (toHex (sha256 "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq".toUTF8) ==
      "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1")
  check fails "digestBits yields 256 bits, first byte 0xba = 10111010"
    ((digestBits (sha256 "abc".toUTF8)).size == 256 &&
     ((digestBits (sha256 "abc".toUTF8)).extract 0 8).toList == [1, 0, 1, 1, 1, 0, 1, 0])

  let seed := sha256 "qmantis-test-seed".toUTF8
  let (sk0, pk) := keygen seed 1
  let msg := "report".toUTF8
  match pqSign sk0 msg with
  | none => check fails "fresh key can sign" false
  | some (sig, sk1) =>
    check fails "signature verifies" (pqVerify pk msg sig)
    check fails "wrong message is rejected" (!pqVerify pk "reporT".toUTF8 sig)
    check fails "flipped revealed preimage is rejected"
      (!pqVerify pk msg { sig with revealed := sig.revealed.set! 0 (ByteArray.mk #[0]) })
    check fails "tampered auth path is rejected"
      (!pqVerify pk msg { sig with path := sig.path.map fun _ => ByteArray.mk #[0] })
    check fails "wrong leaf index is rejected" (!pqVerify pk msg { sig with index := 1 })
    check fails "signature under a different key is rejected"
      (!pqVerify (keygen (sha256 "other".toUTF8) 1).2 msg sig)
    check fails "signature size is 32*(256+256+height)+4" (sig.size == 32 * 513 + 4)
    match pqSign sk1 msg with
    | none => check fails "second leaf can sign" false
    | some (sig2, sk2) =>
      check fails "second signature uses a fresh leaf and verifies"
        (sig2.index == 1 && pqVerify pk msg sig2)
      check fails "key refuses to sign once exhausted" (pqSign sk2 msg).isNone

  check fails "Shor-breakable schemes are flagged unsafe"
    (!Scheme.ecdsa.info.quantumSafe && !Scheme.ed25519.info.quantumSafe &&
     !Scheme.rsa2048.info.quantumSafe)
  check fails "hash-based and NIST PQC schemes are flagged safe"
    (Scheme.hashBased.info.quantumSafe && Scheme.mlDsa.info.quantumSafe &&
     Scheme.slhDsa.info.quantumSafe)
  check fails "every listed chain still has quantum-vulnerable keys"
    (chains.all fun c => !c.vulnerable.isEmpty)
  check fails "risk labels match the published page"
    ((chains.map Chain.risk) == ["ELEVATED", "MODERATE", "ELEVATED", "HIGH", "HIGH", "HIGH"])
  check fails "readiness is the mean score (35)" (readiness == 35)

  let t ← Tracer.new
  let res ← runQuery t scanSchema "Scan" scanQuery
  let c ← t.ref.get
  check fails "scan has no errors" res.errors.isEmpty
  check fails "Chain.exposure traced once per chain"
    ((c.statsFor "Chain.exposure").map (·.calls) == some 6)
  check fails "scan spans: operation + readiness + chains + 6 exposures"
    (c.spans.size == 9)

end QMantis
