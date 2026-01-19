create trigger limit_list_table_to_300_rows
before insert on list
when (select count(*) from list) >= 300
begin
  select raise(abort, 'list row limit (300) exceeded');
end;
