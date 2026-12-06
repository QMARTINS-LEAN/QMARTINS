# Deploying

One Docker service runs the website, the API and the Telegram bot.

## 1. Supabase

Create a project and run `schema.sql` in the SQL editor. Copy the project URL and the **service role** key
(keep it secret; the tables have row-level security on and no policies, so only the server can read them).

## 2. Telegram

Create a bot with @BotFather and copy the token. Get your numeric Telegram id (for example from @userinfobot);
that is `ADMIN_TELEGRAM_ID` and unlocks `/admin`, `/broadcast`, `/addcmd`, `/delcmd`, `/cmds`.

## 3. Render

Create a Blueprint from the repo (`render.yaml`) or a Docker web service by hand, then set:

| Variable | Required | Purpose |
| --- | --- | --- |
| `BOT_TOKEN` | yes | Telegram bot token |
| `SUPABASE_URL` | yes | project URL |
| `SUPABASE_SERVICE_KEY` | yes | service role key |
| `ADMIN_TELEGRAM_ID` | yes | your Telegram user id |
| `SITE_URL` | yes | public URL of this service |
| `CA` | no | contract address shown in the page header |
| `X_HANDLE`, `X_URL`, `GITHUB_URL` | no | links |

Health check path: `/health`.

## Notes

- The free plan sleeps when idle, and the bot stops polling until the next request wakes it. Use a paid instance
  for an always-on bot.
- The first build installs the Lean toolchain and takes a few minutes.
- Run locally with `.env.example` as a template.
