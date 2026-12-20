-- proc_during_stay: TRUE when a procedure code from {{codeset}} (CPT) is
-- billed on the unit's own admission. Never NULL.
-- Needs: {{units}}, std_billing, {{codeset}}. Produces: unit_id, value (boolean).
select u.unit_id,
       exists (
         select 1 from std_billing b
         join {{codeset}} c on {{match_b}}
         where b.billing_encounter_id = u.encounter_id
       ) as value
from {{units}} u
