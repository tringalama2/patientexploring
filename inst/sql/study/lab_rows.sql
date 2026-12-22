tx as (
  {{first_treatment}}
),
raw as (
  select u.unit_id, date_diff('day', u.t0, l.lab_collection_date) as day, l.lab_collection_date as d,
         {{clock}} as tm,
         {{lo}} as lo,
         {{hi}} as hi,
         {{lo_open}} as lo_open, {{hi_open}} as hi_open,
         u.encounter_id
  from {{units}} u
  join std_lab l on l.patient_id = u.patient_id
  where l.lab_collection_date >= u.t0 - {{lookback}}
    and {{lab_match}}
    and {{unit_match}}
    and {{known}}
),
-- the latest result up to day 0; on day 0 the first one, unless it was
-- collected after the first treatment order
base as (
  select unit_id, lo, hi, lo_open, hi_open, d, tm
  from (
    select r.*, row_number() over (
             partition by r.unit_id
             order by r.d desc, case when r.day = 0 then r.tm end asc nulls last, r.tm desc nulls last, r.lo, r.hi
           ) as rn
    from raw r
    left join tx on tx.encounter_id = r.encounter_id
    where r.day <= 0 and not (r.day = 0 and coalesce(r.tm > tx.tx_time, false))
  ) x
  where rn = 1
)
