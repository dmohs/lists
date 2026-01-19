insert into list (label,status,ord)
values (?,'u',coalesce((select max(ord) from list), 0) + ?)
returning ord
