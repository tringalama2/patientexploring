-- Count a row once when split files repeat it (dev spec 4.1; Steve, 2026-12-22).
-- PatientExploreR exports at most 1 million records per file, so a large
-- cohort is downloaded in pieces, and a patient who falls in two pieces has
-- the same rows in both. Run only when a table has more than one file.
-- Needs: _raw (from read_raw.sql); <cols> (every column but filename, quoted).
-- Produces: _raw again, without rows already present in another file.
-- Rule: copies of a row inside ONE file are kept (two identical billing lines
-- can be real), so each distinct row keeps the largest number of copies that
-- any single file holds.
CREATE OR REPLACE TEMP TABLE _raw AS
WITH numbered AS (
    SELECT *, row_number() OVER (PARTITION BY filename, {{cols}}) AS _copy
    FROM _raw
),
firsts AS (
    SELECT *, row_number() OVER (PARTITION BY {{cols}}, _copy ORDER BY filename) AS _keep
    FROM numbered
)
SELECT * EXCLUDE (_copy, _keep)
FROM firsts
WHERE _keep = 1;
