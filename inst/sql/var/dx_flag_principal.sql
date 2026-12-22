-- dx_flag_principal: TRUE when the study admission's principal diagnosis is in
-- {{codeset}} (design spec 4.1). Present-on-admission flags are ignored, as for
-- the qualifying diagnosis of an association question. An admission with no
-- principal flag is FALSE, never NULL.
-- Needs: {{units}}, d_admission_dx, {{codeset}}. Produces: unit_id, value (boolean).
select u.unit_id,
       exists (
         select 1 from d_admission_dx x join {{codeset}} c on {{match_x}}
         where x.encounter_id = u.encounter_id and x.is_principal
       ) as value
from {{units}} u
