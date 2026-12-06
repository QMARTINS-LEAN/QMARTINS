<div align="center">

# QMantis

**Quantum-security intelligence for crypto wallets, built in Lean 4.**

[![CI](https://github.com/QMARTINS-LEAN/QMARTINS/actions/workflows/ci.yml/badge.svg)](https://github.com/QMARTINS-LEAN/QMARTINS/actions/workflows/ci.yml)
![Lean 4](https://img.shields.io/badge/Lean-4.20-2ee57f)
![Runtime](https://img.shields.io/badge/runtime-one%20binary-111)
![Status](https://img.shields.io/badge/status-experimental-orange)

[Website](https://x.com/quantummantis_) · [X](https://x.com/quantummantis_) · [Report a bug](../../issues/new/choose) · [Security](SECURITY.md)

</div>

---

## What it is

Shor's algorithm threatens the elliptic-curve signatures (ECDSA, Schnorr, Ed25519) that Bitcoin, Ethereum, Solana,
BNB Chain, Avalanche and Polygon rely on. Hash-based and NIST post-quantum schemes are the way out.

QMantis scores six chains by how much of their cryptography Shor breaks, publishes the result **signed with a
hash-based signature you can verify in your browser**, and lets people watch their public wallet addresses and get
alerts on Telegram.

## What is in the box

| | |
| --- | --- |
| **Signed scan** | The Lean program that builds the site runs the scan, signs it (Lamport + Merkle over SHA-256, written from scratch) and the page verifies it client-side. |
| **Telegram bot** | `/start /help /wallets /chains /about /x /github /site /stop`, admin `/broadcast` with preview and confirm, `/addcmd` for custom commands. |
| **Web + API** | The same binary serves the site and a small JSON API. Signups go to Supabase. |
| **Observability** | A resolver tracer with Prometheus metrics, used to trace the scan itself. |
| **Self-tests** | `lake exe qmantis` runs the crypto, bot and server tests and exits 0 only if all pass. |

## Architecture

```mermaid
flowchart LR
  B[Browser] -->|HTTPS| P[Render proxy]
  P --> S[socat]
  S -->|one process per connection| H["qmbot http<br/>(site + /api/*)"]
  M["qmbot<br/>(main process)"] -->|spawns| S
  M -->|long polling| T[Telegram Bot API]
  H --> D[(Supabase)]
  M --> D
  G["lake exe site<br/>(build time)"] -->|public/ + attestation.json| H
```

`qmbot` is the only process you start. It spawns `socat`, which runs `qmbot http` for every connection, then it
long-polls Telegram. Lean has no TLS client in its standard library, so outbound HTTPS goes through `curl`.

## Quick start

Prerequisites: [elan](https://github.com/leanprover/elan), `curl`, `socat`.

```sh
git clone https://github.com/QMARTINS-LEAN/QMARTINS.git
cd QMARTINS
lake build
lake exe qmantis      # self-tests
lake exe site         # writes public/
cp .env.example .env  # fill it in
set -a; . ./.env; set +a
.lake/build/bin/qmbot # http://localhost:10000
```

## Deploy

1. Run [`schema.sql`](schema.sql) once in the Supabase SQL editor.
2. In Render, create a Blueprint from this repo ([`render.yaml`](render.yaml)) or a Docker web service by hand.
3. Set `BOT_TOKEN`, `SUPABASE_URL`, `SUPABASE_SERVICE_KEY`, `ADMIN_TELEGRAM_ID`, `SITE_URL` (optionally `CA`).

More detail in [docs/DEPLOY.md](docs/DEPLOY.md).

## HTTP API

| Route | Notes |
| --- | --- |
| `GET /health` | liveness |
| `GET /api/ping` · `/api/status` · `/api/commands` | read-only, cached 30 s, 40 requests/min per IP |
| `GET /api/config` | contract address and X handle from env |
| `POST /api/register` | `{"telegram":"@name","wallets":["addr"]}`, 10 requests/min per IP |

## Project layout

```text
QMantis/Core.lean       tracer, SHA-256, hash-based signatures, scanner
QMantis/Util.lean       parsing, address detection (pure, tested)
QMantis/Net.lean        curl, Supabase and Telegram clients, config
QMantis/Bot.lean        Telegram bot logic
QMantis/Http.lean       request parsing, routing, JSON API, static files
QMantis/BotTests.lean   offline tests
Server.lean             `qmbot` entry point
Site.lean               site generator (`lake exe site`)
Main.lean               demo + self-tests (`lake exe qmantis`)
template/index.html     the page; Lean fills in the attestation
schema.sql              Supabase tables
```

## Limits, stated plainly

- **Educational cryptography.** Not audited, not constant-time, and the signature scheme is stateful (each leaf
  signs once). For production use a vetted FIPS 204 (ML-DSA) or FIPS 205 (SLH-DSA) implementation.
- **Scores are constants** in `Core.lean`. Nothing here monitors chains live.
- **Alerts are manual.** The bot sends a welcome message and admin `/broadcast`s; it does not generate alerts itself.
- **Small-scale state.** Rate limits and caches live in `/tmp` and reset on restart.
- **Experimental.** The all-Lean runtime is new; expect rough edges.

## Contributing

Issues and pull requests are welcome. Read [CONTRIBUTING.md](CONTRIBUTING.md) first, and report vulnerabilities
privately as described in [SECURITY.md](SECURITY.md).
