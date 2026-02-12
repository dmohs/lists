-- pragma journal_mode affects the database
pragma journal_mode = WAL;

-- These must be set per-connection
-- pragma synchronous = NORMAL;
-- pragma foreign_keys = ON;

create table accounts (
  username text primary key
    check (length(username) <= 100),
  saltedhash text not null
) strict;

create table lists (
  username text not null,
  listid text not null
    check (length(listid) = 24
      and listid glob
        '[0-9][0-9][0-9][0-9]-[0-9][0-9][0-9][0-9]-[0-9][0-9][0-9][0-9]-[0-9][0-9][0-9][0-9]-[0-9][0-9][0-9][0-9]'
    ),
  primary key (username, listid),
  foreign key (username)
    references accounts(username)
    on delete cascade on update cascade
) strict;

create index lists_username_idx on lists(username);

create table sessions (
  username text not null,
  sessionkey text not null,
  creation integer not null,
  expiration integer not null,
  primary key (username, sessionkey, creation),
  foreign key (username)
    references accounts(username)
    on delete cascade on update cascade
) strict;
