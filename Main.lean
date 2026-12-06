import QMantis.Core
import QMantis.BotTests
open QMantis

/-! ## Demo: trace, scan, sign, test -/

def main : IO UInt32 := do
  IO.println "== QMantis demo =="
  let tracer ← Tracer.new

  -- 1. Observe a normal GraphQL-style query (with one failing resolver).
  let res ← runQuery tracer demoSchema "GetUsers" demoQuery
  IO.println ("data:   " ++ res.data.render)
  IO.println ("errors: " ++ toString res.errors)

  -- 2. Post-quantum signing keys (seeded from OS randomness), keygen is traced too.
  let seed ← IO.getRandomBytes 32
  let kgTrace ← tracer.freshId
  let ((sk0, pk), _) ← tracer.tracedId kgTrace none "pq:keygen" (fun _ => pure (keygen seed 2))
  IO.println ("\n-- post-quantum key --")
  IO.println ("scheme:      Lamport one-time keys under a Merkle tree (hash-based)")
  IO.println ("public root: " ++ toHex pk.root)
  IO.println ("signatures:  " ++ toString (2 ^ pk.height) ++ " (stateful, one per leaf)")

  -- 3. Scan the chains with the traced executor.
  let scan ← runQuery tracer scanSchema "QuantumScan" scanQuery
  IO.println "\n-- quantum exposure scan --"
  for ch in chains do
    IO.println (padRight (ch.name ++ " (" ++ ch.ticker ++ ")") 20 ++
      padRight ch.risk 10 ++ ", ".intercalate (ch.schemes.map fun s => s.info.name))
  IO.println ("readiness score: " ++ toString readiness ++ "/100 (mean migration progress)")
  IO.println ("scan errors: " ++ toString scan.errors)

  -- 4. Sign the Prometheus report, verify it, then check that tampering is caught.
  let c1 ← tracer.ref.get
  let report := c1.prometheus.toUTF8
  IO.println ("\nreport digest (SHA-256): " ++ toHex (sha256 report))
  let signTrace ← tracer.freshId
  let signed ← tracer.tracedId signTrace none "pq:sign" (fun _ => do
    match pqSign sk0 report with
    | some r => pure (some r)
    | none => pure none)
  match signed.1 with
  | none =>
    IO.println "signing failed: key exhausted"
    return 1
  | some (sig, _) =>
    let verTrace ← tracer.freshId
    let (ok, _) ← tracer.tracedId verTrace none "pq:verify" (fun _ =>
      pure (pqVerify pk report sig))
    let forged := (c1.prometheus ++ "qmantis_resolver_errors_total{resolver=\"X\"} 0\n").toUTF8
    IO.println ("signature size: " ++ toString sig.size ++ " bytes, leaf index " ++ toString sig.index)
    IO.println ("verify original report: " ++ toString ok)
    IO.println ("verify tampered report: " ++ toString (pqVerify pk forged sig))

  -- 5. Final observability output, now including the pq: spans.
  let c ← tracer.ref.get
  IO.println "\n-- metrics --"
  IO.println c.report
  IO.println "\n-- trace (scan) --"
  IO.println (c.traceTree scan.traceId)
  IO.println "\n-- prometheus --"
  IO.print c.prometheus
  IO.println ""

  let fails ← IO.mkRef 0
  runTests fails
  runPqTests fails
  QM.runBotTests fails
  let n ← fails.get
  if n == 0 then
    IO.println "\nall tests passed"
    return 0
  else
    IO.println ("\n" ++ toString n ++ " test(s) failed")
    return 1
