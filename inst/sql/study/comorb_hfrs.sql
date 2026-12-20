-- s_hfrs: Hospital Frailty Risk Score per unit (Gilbert 2018): the sum of
-- weights over distinct HFRS code categories. Own-stay codes count only when
-- present on admission (design spec 6).
-- Needs: s_dx_base, {{hfrs_codes}}. Produces: TEMP TABLE s_hfrs.
create or replace temp table s_hfrs as
with hits as (
  select distinct b.unit_id, h.code, h.weight::double as weight
  from s_dx_base b
  join {{hfrs_codes}} h on starts_with(b.code, h.code)
  where not b.own_stay or b.poa_present
)
select unit_id, sum(weight) as score
from hits
group by unit_id
