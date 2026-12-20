-- s_elix: AHRQ Elixhauser Comorbidity Software Refined v2025.1 measures per
-- unit, following the AHRQ mapping program: combined labels count toward
-- each of their measures; POA-required measures count from the own stay
-- only when present on admission; CBVD has its own rule; then the AHRQ
-- hierarchy (e.g. complicated diabetes replaces uncomplicated).
-- Needs: s_dx_base, {{elix_codes}}, {{elix_measures}}. Produces: TEMP TABLE s_elix.
create or replace temp table s_elix as
with hits as (
  select b.unit_id, e.label, b.own_stay, b.poa_present, b.poa_no
  from s_dx_base b
  join {{elix_codes}} e on b.code = e.code
),
expanded as (
  select h.*, m.measure, m.poa_required::int as poa_required, m.rule
  from hits h
  join {{elix_measures}} m on list_contains(string_split(m.maps_from, ';'), h.label)
),
standard as (
  select distinct unit_id, measure
  from expanded
  where rule = 'standard' and (not own_stay or poa_required = 0 or poa_present)
),
cbvd as (
  -- AHRQ: CBVD on admission, or a CBVD sequela when no CBVD code on the stay
  -- was marked not present on admission.
  select unit_id, 'CBVD' as measure
  from expanded
  where rule = 'cbvd'
  group by unit_id
  having bool_or(label = 'CBVD_POA' and (not own_stay or poa_present))
      or (not bool_or(label = 'CBVD_POA' and own_stay and poa_no)
          and bool_or(label in ('CBVD_SQLA', 'CBVD_SQLAPARALYSIS') and (not own_stay or poa_present)))
),
flags as (
  select * from standard
  union
  select * from cbvd
)
select f.unit_id, f.measure
from flags f
join {{elix_measures}} m using (measure)
where coalesce(m.excluded_by, '') = ''
   or not exists (
     select 1 from flags g
     where g.unit_id = f.unit_id
       and list_contains(string_split(m.excluded_by, ';'), g.measure)
   )
