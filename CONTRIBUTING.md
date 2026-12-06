# Contributing

Thanks for helping. This is a small project, so the process is light.

## Setup

Install [elan](https://github.com/leanprover/elan), `curl` and `socat`, then:

```sh
lake build
lake exe qmantis   # must exit 0
lake exe site
```

## Before you open a pull request

- `lake build` and `lake exe qmantis` pass locally (CI runs the same).
- New parsing or logic goes in `QMantis/Util.lean` or `QMantis/Bot.lean` as pure functions, with a test in
  `QMantis/BotTests.lean`.
- Keep I/O at the edges (`Net.lean`, `Http.lean`).
- Do not commit secrets, `.env` files, wallet lists or the generated `public/` folder.
- One change per pull request, with a short description of what and why.

## Commit messages

Short imperative subject, e.g. `Add /about command` or `Fix base58 length check`.

## Changing the cryptography

Changes to `QMantis/Core.lean` (SHA-256, signatures) need new or updated test vectors in the same pull request.
The scheme is educational; do not present it as production-ready.

## Reporting bugs and security issues

Bugs: use the issue templates. Security: see [SECURITY.md](SECURITY.md), do not open a public issue.
