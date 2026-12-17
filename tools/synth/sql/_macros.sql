-- Shared macros for the synthetic PEDB generator.
-- Placeholders filled by tools/synth/generate.R: {{seed}}, {{sf_fraction}},
-- {{fresno_source}}, {{k_enc}}, {{pe_rate}} (per-patient rates: see
-- synth_profiles in generate.R).
--
-- Determinism: every random value is hash(row id, seed, salt), never random(),
-- so output is identical whatever DuckDB's thread count.

-- uniform [0, 1) from (id, salt)
CREATE OR REPLACE MACRO u(id, salt) AS
  (hash(id, {{seed}}, salt) % 1000000)::DOUBLE / 1000000.0;

-- pick one element of a list from (id, salt)
CREATE OR REPLACE MACRO pick(id, salt, arr) AS
  arr[1 + (hash(id, {{seed}}, salt) % len(arr))::BIGINT];

CREATE OR REPLACE MACRO iso(d) AS strftime(d, '%Y-%m-%d');
CREATE OR REPLACE MACRO yn(b) AS CASE WHEN b THEN 'Y' ELSE 'N' END;

-- ---- patients (p = 0 .. n_patients - 1) --------------------------------
CREATE OR REPLACE MACRO pat_id(p) AS 'SYN' || lpad(p::VARCHAR, 7, '0');
CREATE OR REPLACE MACRO pat_is_sf(p) AS u(p, 'sf') < {{sf_fraction}};
CREATE OR REPLACE MACRO pat_source(p) AS
  CASE WHEN pat_is_sf(p) THEN 'UCSF_PEDB' ELSE '{{fresno_source}}' END;
-- ages 5 to 100 on 2025-05-31, so some PE admissions are in minors and
-- must be dropped by the cohort's age rule
CREATE OR REPLACE MACRO pat_birth(p) AS
  DATE '2025-05-31' - floor((5 + u(p, 'age') * 95) * 365.25)::INTEGER;
CREATE OR REPLACE MACRO age_at(p, d) AS
  floor(date_diff('day', pat_birth(p), d) / 365.25)::INTEGER;

-- ---- encounters (e = 0 .. n_patients * k_enc - 1) -----------------------
CREATE OR REPLACE MACRO enc_pat(e) AS e // {{k_enc}};
CREATE OR REPLACE MACRO enc_id(e) AS 'E' || lpad(e::VARCHAR, 9, '0');
-- 2010-01-01 .. 2025-05-31 (5,629 days)
CREATE OR REPLACE MACRO enc_date(e) AS
  DATE '2010-01-01' + floor(u(e, 'date') * 5630)::INTEGER;
CREATE OR REPLACE MACRO enc_inpt(e) AS u(e, 'inpt') < 0.08;
-- planted PE cohort: {{pe_rate}} of admissions (1.5% in the full profile) have a
-- principal I26.x diagnosis
CREATE OR REPLACE MACRO enc_pe(e) AS enc_inpt(e) AND u(e, 'pe') < {{pe_rate}};
CREATE OR REPLACE MACRO enc_los(e) AS
  CASE WHEN enc_inpt(e) THEN floor(u(e, 'los') * 12)::INTEGER ELSE 0 END;
CREATE OR REPLACE MACRO enc_died(e) AS
  enc_inpt(e) AND u(e, 'died') < CASE WHEN enc_pe(e) THEN 0.10 ELSE 0.04 END;
-- quirk: 0.1% of encounterdate values are 'N/A'
CREATE OR REPLACE MACRO enc_bad_date(e) AS u(e, 'baddate') < 0.001;
