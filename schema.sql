-- Run once in the Supabase SQL editor.
create extension if not exists pgcrypto;

create table if not exists qm_watchers (
  id uuid primary key default gen_random_uuid(),
  tg_username text unique not null,      -- lowercase, no @
  chat_id bigint,                        -- filled when they press Start in the bot
  welcomed_at timestamptz,
  created_at timestamptz not null default now()
);

create table if not exists qm_wallets (
  id uuid primary key default gen_random_uuid(),
  watcher_id uuid not null references qm_watchers(id) on delete cascade,
  address text not null,                 -- public address only, never keys or seed phrases
  chain text not null,                   -- solana | evm | bitcoin
  created_at timestamptz not null default now(),
  unique (watcher_id, address)
);

-- No policies on purpose: only the server (service-role key) can read or write.
alter table qm_watchers enable row level security;
alter table qm_wallets enable row level security;

-- Custom bot commands (/addcmd, /delcmd, /cmds in the bot). Run this block once.
create table if not exists qm_commands (
  name text primary key,                 -- lowercase, no slash, a-z 0-9 _
  response text not null,                -- text the bot replies with
  description text,                      -- shown in Telegram's command menu
  created_at timestamptz not null default now()
);
alter table qm_commands enable row level security;
