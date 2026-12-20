-- admission_year: calendar year of T0, as a category. PEDB shifts dates by up
-- to a year, so trend output carries that caveat (design spec 3).
-- Needs: {{units}}. Produces: unit_id, value (varchar).
select u.unit_id, year(u.t0)::varchar as value
from {{units}} u
