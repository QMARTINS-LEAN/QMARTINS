import QMantis.Core
open QMantis

/-! Static site generator: runs the scan, signs the result with the hash-based
    scheme, and writes `public/index.html` (template + attestation section) and
    `public/attestation.json`. A fresh key is made per build and used for exactly
    one signature, so the one-time-key rule is respected. -/

def esc (s : String) : String :=
  ((s.replace "&" "&amp;").replace "<" "&lt;").replace ">" "&gt;"

def jsonStr (s : String) : String :=
  "\"" ++ (((s.replace "\\" "\\\\").replace "\"" "\\\"").replace "\n" "\\n") ++ "\""

def jsonArr (xs : List String) : String := "[" ++ ",".intercalate xs ++ "]"

def hexArr (xs : Array ByteArray) : String := jsonArr (xs.toList.map fun b => jsonStr (toHex b))

def chainRow (c : Chain) : String :=
  "<tr><td>" ++ esc c.name ++ " (" ++ esc c.ticker ++ ")</td><td>" ++ c.risk ++ "</td><td>" ++
  toString c.pqScore ++ "</td><td>" ++ esc (", ".intercalate (c.schemes.map fun s => s.info.name)) ++
  "</td></tr>"

def attestHead : String := r##"<section id="attest"><div class="wrap">
<div class="lbl">Attestation</div>
<h2>Built in Lean 4. <em>Signed with hash-based cryptography.</em></h2>
<p>This table was computed by the Lean program that built this page, then signed with a Lamport–Merkle hash-based signature (SHA-256). Hash-based signatures are believed to resist quantum attacks. You can verify it yourself, in your browser.</p>
<div class="card" style="overflow-x:auto"><table class="mono" style="width:100%;border-collapse:collapse;font-size:.78rem;white-space:nowrap"><thead><tr><th align="left">Chain</th><th align="left">Risk</th><th align="left">PQ score</th><th align="left">Signature schemes</th></tr></thead><tbody>"##

def verifyJs : String := r##"(function(){
var el=document.getElementById("qa"),ROOT=el.dataset.root,out=document.getElementById("qa-out");
var hx=function(s){var a=new Uint8Array(s.length/2);for(var i=0;i<a.length;i++)a[i]=parseInt(s.substr(2*i,2),16);return a};
var hs=function(a){return Array.from(a,function(x){return("0"+x.toString(16)).slice(-2)}).join("")};
var cat=function(l){var n=0;l.forEach(function(a){n+=a.length});var o=new Uint8Array(n),p=0;l.forEach(function(a){o.set(a,p);p+=a.length});return o};
var H=async function(a){return new Uint8Array(await crypto.subtle.digest("SHA-256",a))};
document.getElementById("qa-go").onclick=async function(){out.textContent="Verifying…";
try{var j=await(await fetch("attestation.json")).json();
var d=await H(new TextEncoder().encode(j.message));
var ok=j.root===ROOT&&j.revealed.length===256&&j.other.length===256&&j.path.length===j.height;
if(ok){var pairs=[];for(var i=0;i<256;i++){var bit=(d[i>>3]>>(7-i%8))&1,h=await H(hx(j.revealed[i])),o=hx(j.other[i]);pairs.push(bit===0?cat([h,o]):cat([o,h]))}
var acc=await H(cat(pairs)),idx=j.index;
for(var k=0;k<j.path.length;k++){var sib=hx(j.path[k]);acc=await H(idx%2===0?cat([new Uint8Array([1]),acc,sib]):cat([new Uint8Array([1]),sib,acc]));idx=Math.floor(idx/2)}
ok=hs(acc)===ROOT}
out.textContent=ok?"✓ Signature valid. The signed report matches the public key shown above.":"✗ Verification failed."}
catch(e){out.textContent="Could not load attestation.json."}}})();"##

def main : IO UInt32 := do
  let tmpl ← IO.FS.readFile "template/index.html"
  let marker := "<!--LEAN:ATTESTATION-->"
  if (tmpl.splitOn marker).length != 2 then
    IO.eprintln "template must contain exactly one <!--LEAN:ATTESTATION--> marker"
    return 1
  -- 1. Run the scan through the tracer.
  let tracer ← Tracer.new
  let scan ← runQuery tracer scanSchema "QuantumScan" scanQuery
  if !scan.errors.isEmpty then
    IO.eprintln ("scan failed: " ++ toString scan.errors)
    return 1
  let c ← tracer.ref.get
  let summary := "QMantis scan\n" ++
    String.join (chains.map fun ch => ch.name ++ "|" ++ ch.risk ++ "|" ++ toString ch.pqScore ++ "\n") ++
    "readiness|" ++ toString readiness ++ "\n\n" ++ c.prometheus
  let msg := summary.toUTF8
  -- 2. Fresh key, one signature, self-check before publishing.
  let seed ← IO.getRandomBytes 32
  let (sk, pk) := keygen seed 1
  match pqSign sk msg with
  | none =>
    IO.eprintln "signing failed"
    return 1
  | some (sig, _) =>
    if !pqVerify pk msg sig then
      IO.eprintln "self-verification failed"
      return 1
    let root := toHex pk.root
    let json := "{" ++ ",".intercalate [
      "\"scheme\":\"lamport-merkle-sha256\"", "\"height\":" ++ toString pk.height,
      "\"root\":" ++ jsonStr root, "\"message\":" ++ jsonStr summary,
      "\"index\":" ++ toString sig.index, "\"revealed\":" ++ hexArr sig.revealed,
      "\"other\":" ++ hexArr sig.other,
      "\"path\":" ++ jsonArr (sig.path.map fun b => jsonStr (toHex b))] ++ "}"
    let section := attestHead ++ String.join (chains.map chainRow) ++
      "</tbody></table></div>\n" ++
      "<div id=\"qa\" class=\"card mono\" data-root=\"" ++ root ++ "\" style=\"margin-top:14px;font-size:.74rem;overflow-wrap:anywhere\">" ++
      "<div>public key (Merkle root): " ++ root ++ "</div>" ++
      "<div>report digest (SHA-256): " ++ toHex (sha256 msg) ++ "</div>" ++
      "<div>readiness score: " ++ toString readiness ++ "/100 · signature " ++ toString sig.size ++ " bytes · <a href=\"attestation.json\" style=\"color:var(--acc)\">attestation.json</a></div>" ++
      "<button class=\"btn p\" id=\"qa-go\" style=\"border:0;margin-top:12px\">Verify in my browser</button>" ++
      "<div id=\"qa-out\" class=\"msgline mono\" aria-live=\"polite\"></div></div>\n" ++
      "<script>" ++ verifyJs ++ "</script>\n</div></section>\n"
    IO.FS.createDirAll "public"
    IO.FS.writeFile "public/index.html" ((tmpl.splitOn marker).foldl (fun a b => if a.isEmpty then b else a ++ section ++ b) "")
    IO.FS.writeFile "public/attestation.json" json
    IO.println ("wrote public/index.html and public/attestation.json, root " ++ root)
    return 0
