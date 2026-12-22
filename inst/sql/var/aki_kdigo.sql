-- aki_kdigo: acute kidney injury by the creatinine part of the KDIGO 2012
-- definition: (a) a rise of at least {{aki_rise}} mg/dL within 48 hours; or (b) a
-- result at least {{aki_ratio}} times a result from the {{aki_days}} days before it, or, up
-- to day {{aki_days}} of the stay, {{aki_ratio}} times the baseline. The higher result is the
-- one that counts; it must be collected on day {{from_day}} or later in the stay.
-- Without collection times, 48 hours is 2 calendar days.
-- `early`: met from admission to before day {{from_day}}, so not a new injury; value
-- is then NULL.
-- Unknown (NULL) too when no creatinine was measured in the window, when there
-- is no baseline and no rise was seen, or when a result is {{aki_ratio}} times the
-- baseline but nothing was measured in the {{aki_days}} days before it, so when it
-- rose isn't known.
-- Needs: {{units}}, std_lab, std_medication_orders (treatment questions),
-- {{codeset}}. Produces: unit_id, value (boolean), early (boolean).
with {{lab_rows}},
stay as (
  select r.* from raw r
  join {{units}} u using (unit_id)
  where r.day >= 0 and r.d <= u.discharge_date
),
-- each result in the stay against the earlier ones of the {{aki_days}} days before it
pairs as (
  select w.unit_id, w.day, w.d, w.tm, w.lo,
         count(p.unit_id) > 0 as has_prior,
         coalesce(bool_or(round(w.lo - p.hi, 6) >= {{aki_rise}} and p.d >= w.d - 2
           and (w.tm is null or p.tm is null or (w.d + w.tm) <= (p.d + p.tm) + interval 48 hour)), false) as rise,
         coalesce(bool_or(p.lo > 0 and round(w.lo, 6) >= round({{aki_ratio}} * p.hi, 6)), false) as ratio
  from stay w
  left join raw p on p.unit_id = w.unit_id and p.d between w.d - {{aki_days}} and w.d
    and case when w.tm is null or p.tm is null then p.d < w.d else (w.d + w.tm) > (p.d + p.tm) end
  group by all
),
judged as (
  select x.unit_id, x.day,
         x.rise or x.ratio or (x.day <= {{aki_days}} and coalesce(over_base, false)) as hit,
         coalesce(over_base, false) and x.day > {{aki_days}} and not x.has_prior as untimed
  from (
    select q.*, b.lo > 0 and round(q.lo, 6) >= round({{aki_ratio}} * b.hi, 6) as over_base
    from pairs q
    left join base b using (unit_id)
  ) x
),
by_unit as (
  select unit_id,
         coalesce(bool_or(hit) filter (where day >= {{from_day}}), false) as hit,
         coalesce(bool_or(untimed) filter (where day >= {{from_day}}), false) as untimed,
         bool_or(day >= {{from_day}}) as measured,
         coalesce(bool_or(hit) filter (where day < {{from_day}}), false) as early
  from judged
  group by unit_id
)
select u.unit_id,
       case when a.early then null
            when a.hit then true
            when not coalesce(a.measured, false) or a.untimed or b.unit_id is null then null
            else false end as value,
       coalesce(a.early, false) as early
from {{units}} u
left join by_unit a using (unit_id)
left join base b using (unit_id)
