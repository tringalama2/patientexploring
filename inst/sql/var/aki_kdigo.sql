-- aki_kdigo: acute kidney injury by the creatinine part of the KDIGO 2012
-- definition: (a) a rise of at least {{aki_rise}} mg/dL within 48 hours, the
-- higher result collected on day {{from_day}} or later in the stay; or (b) a
-- result at least {{aki_ratio}} times the baseline collected from day
-- {{from_day}} to day {{aki_days}} of the stay. Without collection times, 48 hours is
-- 2 calendar days. Unknown (NULL) when no creatinine was measured in the
-- window, or when there is no baseline and no rise was seen.
-- Needs: {{units}}, std_lab, std_medication_orders (treatment questions),
-- {{codeset}}. Produces: unit_id, value (boolean).
with {{lab_rows}},
win as (
  select r.* from raw r
  join {{units}} u using (unit_id)
  where r.day >= {{from_day}} and r.d <= u.discharge_date
),
rise as (
  select distinct w.unit_id
  from win w
  join raw p on p.unit_id = w.unit_id and p.d between w.d - 2 and w.d
  where case when w.tm is null or p.tm is null then p.d < w.d
             else (w.d + w.tm) > (p.d + p.tm) and (w.d + w.tm) <= (p.d + p.tm) + interval 48 hour end
    and round(w.lo - p.hi, 6) >= {{aki_rise}}
),
ratio as (
  select w.unit_id, bool_or(b.lo > 0 and round(w.lo, 6) >= round({{aki_ratio}} * b.hi, 6)) as hit
  from win w
  join base b using (unit_id)
  where w.day <= {{aki_days}}
  group by w.unit_id
),
any_result as (select distinct unit_id from win)
select u.unit_id,
       case when rise.unit_id is not null or ratio.hit then true
            when any_result.unit_id is null or b.unit_id is null then null
            else false end as value
from {{units}} u
left join rise using (unit_id)
left join ratio using (unit_id)
left join any_result using (unit_id)
left join base b using (unit_id)
