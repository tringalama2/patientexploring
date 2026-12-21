-- new_user: pathway B keeps new users only (dev spec 4.5, Ray 2003): drop a
-- unit whose patient had a {{treat_set}} procedure billed in the
-- {{new_user_days}} days before T0. s_units_all keeps the cohort before this
-- step for the flow diagram.
-- Needs: s_units_all (a copy of s_units), std_billing, {{treat_set}}. Produces: s_units.
create or replace temp table s_units as
select u.*
from s_units_all u
where not exists (
  select 1 from std_billing b
  join {{treat_set}} c on {{match_b}}
  where b.patient_id = u.patient_id
    and b.billing_service_date >= u.t0 - {{new_user_days}}
    and b.billing_service_date < u.t0
)
