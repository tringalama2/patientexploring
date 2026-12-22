-- lab_outcome: the rule applied to one result (first, last, highest or lowest)
-- of the custom lab set {{codeset}} collected from day {{from_day}} to
-- {{window_end}}. A change is measured from the baseline result (see
-- lab_baseline). Unknown (NULL) when there is no result in the window, no
-- baseline for a change, or a result that doesn't settle the rule. `early`:
-- the change was already there between admission and day {{from_day}}, so it
-- can't be a new event; value is then NULL too.
-- Needs: {{units}}, std_lab, std_medication_orders (treatment questions),
-- {{codeset}}. Produces: unit_id, value (boolean), early (boolean).
with {{lab_rows}},
win as (
  select r.*,
         row_number() over (partition by r.unit_id order by r.d, r.tm nulls last, r.lo, r.hi) as rn_first,
         row_number() over (partition by r.unit_id order by r.d desc, r.tm desc nulls last, r.lo, r.hi) as rn_last
  from raw r
  join {{units}} u using (unit_id)
  where r.day >= {{from_day}} and r.d <= {{window_end}}
),
picked as (
  select unit_id, {{lab_stat}} as s
  from win
  group by unit_id
),
stat as (
  select unit_id, s.lo as lo, s.hi as hi, s.lo_open as lo_open, s.hi_open as hi_open
  from picked
),
early as (
  select unit_id, bool_or(met) as early
  from (
    select v.unit_id, {{early_rule}} as met
    from raw v
    join base b using (unit_id)
    where v.day >= 0 and v.day < {{from_day}}
  ) x
  group by unit_id
)
select u.unit_id, case when coalesce(e.early, false) then null else {{lab_rule}} end as value,
       coalesce(e.early, false) as early
from {{units}} u
left join stat v using (unit_id)
left join base b using (unit_id)
left join early e using (unit_id)
