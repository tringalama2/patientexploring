-- hfrs_group: Gilbert 2018 risk groups: low under 5, intermediate 5 to 15,
-- high over 15. Labels match hfrs_group_label() in R/comorb.R.
-- Needs: {{units}}, s_hfrs. Produces: unit_id, value (text).
select u.unit_id,
       case when coalesce(h.score, 0) < 5 then 'Low (under 5)'
            when h.score <= 15 then 'Intermediate (5 to 15)'
            else 'High (over 15)' end as value
from {{units}} u
left join s_hfrs h using (unit_id)
