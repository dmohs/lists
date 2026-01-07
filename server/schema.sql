create table list (
  label text not null unique,
  status text not null
    check (status in ('u', 'c', 'd')),
  ord integer not null
) strict
