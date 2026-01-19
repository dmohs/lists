with
this as (
  select ord
  from list
  where label = ?
),
prevsib as (
  select ord
  from list
  where ord < (select ord from this)
  order by ord desc
  limit 1
),
ppsib as (
  select ord
  from list
  where ord < (select ord from sibling)
  order by ord desc
  limit 1
)
update list
set ord =
  case
    -- no sibling above -> no-op
    when (select ord from prevsib) is null
    then ord

    -- only one above -> move to top
    when (select ord from ppsib) is null
    then (select ord from prevsib) - ?

    -- normal case -> midpoint
    else ((select ord from prevsib) + (select ord from ppsib)) / 2
  end
where label = ?
returning ord
