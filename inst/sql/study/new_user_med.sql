-- new_user_med: pathway B keeps new users only (dev spec 4.5, Ray 2003) for a
-- medication strategy (plan M5b task 3): drop a unit whose patient had any
-- {{treat_set}} order, inpatient or outpatient, on any encounter, that was
-- running in the {{new_user_days}} days before T0: it started before T0 and its
-- stop (discontinued date, else end date, else start date) falls on or after
-- T0 - {{new_user_days}}. A chronic order started long ago and still open
-- counts (M5b review I1). Cancelled orders (discontinued before their start
-- date) don't count.
-- Needs: s_units_all, std_medication_orders, {{treat_set}}. Produces: s_units.
create or replace temp table s_units as
select u.*
from s_units_all u
where not exists (
  select 1 from std_medication_orders m
  where m.patient_id = u.patient_id
    and m.medication_order_start_date < u.t0
    and coalesce(m.medication_order_discontinued_date, m.medication_order_end_date, m.medication_order_start_date)
        >= u.t0 - {{new_user_days}}
    and {{med_match}}
)
