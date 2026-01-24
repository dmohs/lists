pragma journal_mode=WAL;
pragma synchronous=NORMAL;

create table list (
  label text not null unique
    check (length(label) <= 500),
  status text not null
    check (status in ('u', 'c', 'd')),
  ord integer not null
) strict;

create index list_ord_idx on list(ord);

create trigger limit_list_table_to_300_rows
before insert on list
when (select count(*) from list) >= 300
begin
  select raise(abort, 'list row limit (300) exceeded');
end;

create table config (
  k text not null unique
    check (length(k) <= 100),
  v text
    check (length(v) <= 200)
) strict;
