# Security policy

## Reporting a vulnerability

Please do **not** open a public issue. Use GitHub's private reporting:
**Security tab → Report a vulnerability** on this repository. Include what you found, how to reproduce it and
the impact. We will acknowledge it and follow up.

## What counts

- Anything that exposes the Supabase service key, the bot token, or stored Telegram usernames and wallet lists.
- Bypasses of the admin checks (`ADMIN_TELEGRAM_ID`) or of the broadcast confirmation.
- Path traversal or request-handling bugs in the web server (`QMantis/Http.lean`).
- Flaws in the signature verification in `QMantis/Core.lean`.

## Known and documented limits

The post-quantum signature scheme is an educational, unaudited implementation. That is documented in the README
and is not a vulnerability report by itself.

## For people using the service

QMantis only ever needs **public wallet addresses**. Never send a seed phrase or private key to the bot or the
website.
