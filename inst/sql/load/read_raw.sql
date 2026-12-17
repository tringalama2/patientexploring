-- Read every file of one PEDB table into a temporary all-text table.
-- Needs: <files> (a DuckDB list of quoted paths).
-- Produces: TEMP TABLE _raw (every column VARCHAR, plus "filename").
-- Why all_varchar: nothing is guessed or silently dropped. Each column is cast
-- explicitly in std_table.sql, and failed casts are counted, not lost.
-- Why union_by_name: split files can list their columns in different orders.
-- Never use ignore_errors here: it drops whole rows without saying so.
CREATE OR REPLACE TEMP TABLE _raw AS
SELECT *
FROM read_csv({{files}},
              header = true,
              all_varchar = true,
              union_by_name = true,
              filename = true);
