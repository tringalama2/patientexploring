-- Build one typed, Fresno-only std_<table> from _raw (dev spec 4.1 steps 3-4).
-- Needs: _raw; <std_name>; <select_list> (one typed expression per dictionary
-- column, built by R/load_build.R from inst/dictionary/pedb_v1_columns.csv);
-- <fresno_source>.
-- Rules applied in the select list: dates < 1900-01-01 become NULL; Yes/No
-- flags become BOOLEAN; failed casts become NULL (and are counted in
-- _load_issues). ORDER BY patient_id lets DuckDB's zone maps skip most of the
-- table for one patient's rows.
CREATE TABLE {{std_name}} AS
SELECT {{select_list}}
FROM _raw
WHERE data_source = {{fresno_source}}
ORDER BY patient_id;
