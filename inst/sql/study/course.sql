-- s_course: each patient's course of the treatment, for a comparison of
-- durations (plan M8 task 13, design section 7). Day 1 is the day the first
-- hospital order starts.
-- - Hospital orders for any drug in the set are joined into one course; up to
--   {{gap}} day(s) without one don't end it. An order's last day is the earlier
--   of its scheduled end and its discontinued date, and never after discharge.
-- - An order with no stop date leaves the course unknown, unless a later order
--   shows it went on.
-- - A discharge prescription that follows on continues the course. One with no
--   stop date, or longer than {{rx_days}} days, leaves it unknown from discharge,
--   and so does every one when {{use_rx}} is false (hospital days only).
-- - Someone still on treatment at discharge with no prescription stopped if
--   they went home, and is unknown if they went anywhere else.
-- Needs: s_units_nu, std_medication_orders, d_admissions, std_patients.
-- Produces: unit_id, start_day (days from admission), known_days, reason
-- (stopped, died, unknown), death_day, hosp_known, home_on_drug, n_rx, n_rx_ok.
create or replace temp table s_course as
with adm as (
  select u.unit_id, u.patient_id, u.encounter_id, u.t0, u.discharge_date,
         coalesce(a.inhospital_death, false) as inhospital_death,
         coalesce(regexp_matches(upper(a.discharge_disposition), '{{home}}')
           and not regexp_matches(upper(a.discharge_disposition), '{{not_home}}'), false) as went_home
  from s_units_nu u
  join d_admissions a on a.encounter_id = u.encounter_id
),
ord as (
  select s.unit_id, s.t0, s.discharge_date,
         upper(trim(m.medication_order_mode)) = 'INPATIENT' as inpatient,
         m.medication_order_start_date as start_d,
         least(m.medication_order_end_date, m.medication_order_discontinued_date) as raw_stop,
         m.medication_order_ordered_date as ordered_d
  from adm s
  join std_medication_orders m on m.patient_id = s.patient_id and m.medication_orders_encounter_id = s.encounter_id
  where {{med_match}}
),
hosp as (
  select unit_id, t0, discharge_date, start_d, raw_stop,
         min(start_d) over (partition by unit_id order by start_d
           range between interval 1 day following and unbounded following) as next_start
  from ord
  where inpatient and start_d >= t0 and start_d <= coalesce(discharge_date, start_d)
    and (raw_stop is null or raw_stop >= start_d)
),
hosp_stop as (
  select unit_id, start_d,
         case when raw_stop is not null then least(raw_stop, discharge_date)
              else coalesce(next_start, start_d) end::date as stop_d,
         raw_stop is null and next_start is null as open_end,
         coalesce(raw_stop > discharge_date, false) as past
  from hosp
),
hosp_break as (
  select *, coalesce(start_d > max(stop_d) over (partition by unit_id order by start_d, stop_d
           rows between unbounded preceding and 1 preceding) + {{gap}} + 1, false) as brk
  from hosp_stop
),
hosp_course as (
  select unit_id, min(start_d) as start_d, max(stop_d) as hosp_end, bool_or(open_end) as open_end, bool_or(past) as past
  from (
    select *, sum(brk::integer) over (partition by unit_id order by start_d, stop_d rows unbounded preceding) as grp
    from hosp_break
  ) x
  where grp = 0
  group by unit_id
),
rx as (
  select o.unit_id, greatest(o.start_d, o.discharge_date) as start_d, greatest(o.raw_stop, o.discharge_date) as stop_d,
         coalesce(o.raw_stop - o.start_d + 1 <= {{rx_days}}, false) as ok
  from ord o
  where not coalesce(o.inpatient, false) and o.discharge_date is not null and o.start_d >= o.t0
    and (o.start_d <= o.discharge_date or o.ordered_d between o.t0 and o.discharge_date)
    -- one that ended before discharge isn't for after it
    and (o.raw_stop is null or o.raw_stop >= greatest(o.start_d, o.discharge_date))
),
-- the hospital course and the prescriptions, joined the same way
parts as (
  select unit_id, start_d, hosp_end as stop_d, false as is_rx, true as ok from hosp_course
  union all
  select r.unit_id, r.start_d, case when r.ok then r.stop_d else r.start_d end, true, r.ok
  from rx r
  join hosp_course h using (unit_id)
),
parts_break as (
  select *, coalesce(start_d > max(stop_d) over (partition by unit_id order by is_rx, start_d, stop_d
           rows between unbounded preceding and 1 preceding) + {{gap}} + 1, false) as brk
  from parts
),
joined as (
  select unit_id, max(stop_d) as full_end, bool_or(is_rx) as has_rx, bool_or(is_rx and not ok) as rx_bad
  from (
    select *, sum(brk::integer) over (partition by unit_id order by is_rx, start_d, stop_d rows unbounded preceding) as grp
    from parts_break
  ) x
  where grp = 0
  group by unit_id
),
n_rx as (select unit_id, count(*) as n_rx, count(*) filter (where ok) as n_rx_ok from rx group by unit_id),
p as (
  select patient_id, min(patient_death_date) as death_date
  from std_patients
  group by patient_id
),
known as (
  select s.unit_id, s.t0, h.start_d, h.hosp_end, h.open_end,
         least(case when p.death_date >= h.start_d then p.death_date end,
               case when s.inhospital_death then s.discharge_date end) as death_d,
         j.has_rx,
         case when h.open_end or s.discharge_date is null then 'unknown'
              when j.has_rx and {{use_rx}} and not j.rx_bad then 'stopped'
              when j.has_rx then 'unknown'
              when (h.past or h.hosp_end + {{gap}} >= s.discharge_date) and not s.went_home then 'unknown'
              else 'stopped' end as next_is,
         case when j.has_rx and {{use_rx}} and not j.rx_bad and not h.open_end then j.full_end else h.hosp_end end as last_d
  from adm s
  join hosp_course h using (unit_id)
  join joined j using (unit_id)
  left join p on p.patient_id = s.patient_id
)
select k.unit_id,
       date_diff('day', k.t0, k.start_d) as start_day,
       (least(k.last_d, k.death_d) - k.start_d + 1)::integer as known_days,
       -- a death in the allowed gap ends a course that had stopped; when the
       -- course isn't known, only a death on a known day does, because the
       -- survivors leave the next day
       case when k.death_d <= k.last_d + case when k.next_is = 'unknown' then 0 else {{gap}} end then 'died' else k.next_is end as reason,
       (k.death_d - k.start_d + 1)::integer as death_day,
       not k.open_end or coalesce(k.death_d <= k.hosp_end, false) as hosp_known,
       k.has_rx as home_on_drug,
       coalesce(n.n_rx, 0)::integer as n_rx, coalesce(n.n_rx_ok, 0)::integer as n_rx_ok
from known k
left join n_rx n using (unit_id)
