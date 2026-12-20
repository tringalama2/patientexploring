-- s_charlson: Charlson conditions per unit (Quan 2005 ICD-10 codes). Codes
-- on the own stay count only when present on admission (design spec 6);
-- the Charlson hierarchy keeps only the more severe of a pair.
-- Needs: s_dx_base, {{charlson_codes}}, {{charlson_weights}}. Produces: TEMP TABLE s_charlson.
create or replace temp table s_charlson as
with hits as (
  select distinct b.unit_id, c.condition
  from s_dx_base b
  join {{charlson_codes}} c on starts_with(b.code, c.code)
  where not b.own_stay or b.poa_present
)
select h.unit_id, h.condition
from hits h
join {{charlson_weights}} w using (condition)
where coalesce(w.excluded_by, '') = ''
   or not exists (select 1 from hits g where g.unit_id = h.unit_id and g.condition = w.excluded_by)
