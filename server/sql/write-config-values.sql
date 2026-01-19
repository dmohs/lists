insert into config (k,v) values (?,?)
on conflict(k) do update set v=excluded.v
