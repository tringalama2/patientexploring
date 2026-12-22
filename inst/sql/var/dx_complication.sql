-- dx_complication: TRUE when a code from {{codeset}} on the study admission is
-- marked as arising during the stay (POA = N) and no row of that code counts as
-- present (CONTEXT.md, complication). Blank and unknown POA count as present,
-- so the count is conservative. Never NULL.
-- Needs: {{units}}, d_admission_dx, {{codeset}}. Produces: unit_id, value (boolean).
select u.unit_id,
       exists (
         select 1 from d_admission_dx x join {{codeset}} c on {{match_x}}
         where x.encounter_id = u.encounter_id and not x.poa_not_no
       ) as value
from {{units}} u
