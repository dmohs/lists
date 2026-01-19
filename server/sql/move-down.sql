with
this as (
  select ord
  from list
  where label = ?
),
nextsib as (
  select ord
  from list
  where ord > (select ord from this)
  order by ord asc
  limit 1
),
nnsib as (
  select ord
  from list
  where ord > (select ord from nextsib)
  order by ord desc
  limit 1
)
update list
set ord =
  case
    -- no sibling below -> no-op
    when (select ord from nextsib) is null
    then ord

    -- only one below -> move to bottom
    when (select ord from nnsib) is null
    then (select ord from nextsib) + ?

    -- normal case -> midpoint
    else ((select ord from nextsib) + (select ord from nnsib)) / 2
  end
where label = ?
returning ord
