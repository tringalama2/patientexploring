-- Shared macros for the synthetic PEDB generator.
-- Placeholders filled by tools/synth/generate.R: {{seed}}, {{sf_fraction}},
-- {{fresno_source}}, {{k_enc}}, {{pe_rate}}, {{sepsis_rate}}, {{as_rate}}, {{cap_rate}} (rates: see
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
-- Flag spellings seen in the real Fresno export (spike Task 8): Yes/No on
-- diagnosis flags, 0/1 on encounter type flags and patient_is_multiracial,
-- Inpatient/Outpatient on every *_encounter_is_inpatient column.
CREATE OR REPLACE MACRO yesno(b) AS CASE WHEN b THEN 'Yes' ELSE 'No' END;
CREATE OR REPLACE MACRO b01(b) AS CASE WHEN b THEN '1' ELSE '0' END;
CREATE OR REPLACE MACRO in_out(b) AS CASE WHEN b THEN 'Inpatient' ELSE 'Outpatient' END;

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
-- fractional LOS: 1.7% of admissions under one day (whole-day LOS 0), the
-- rest 1 to 12 days (spike Task 8 second run: LOS = 0 on 1.7%)
CREATE OR REPLACE MACRO enc_los_fract(e) AS
  CASE WHEN NOT enc_inpt(e) THEN NULL
       WHEN u(e, 'los0') < 0.017 THEN round(0.05 + u(e, 'losf') * 0.9, 2)
       ELSE round(1 + u(e, 'los') * 11, 2) END;
CREATE OR REPLACE MACRO enc_los(e) AS
  CASE WHEN enc_inpt(e) THEN floor(enc_los_fract(e))::INTEGER ELSE 0 END;
-- 0.5% of admissions have no fractional LOS (spike Task 8: present on 99.5%)
CREATE OR REPLACE MACRO enc_los_fract_na(e) AS u(e, 'losna') < 0.005;
-- Principal flags (spike Task 8 fourth run): a Hospital Problem row flagged
-- principal problem on ~70% of admissions, none on the rest.
-- Hospital-acquired PE: 10% of planted PE admissions have I26 billed with
-- POA = No and no principal flag; they belong in neither PE cohort.
CREATE OR REPLACE MACRO enc_pe_hac(e) AS enc_pe(e) AND u(e, 'pe_hac') < 0.10;
CREATE OR REPLACE MACRO enc_princ(e) AS
  enc_inpt(e) AND u(e, 'princ') < 0.70 AND NOT enc_pe_hac(e);
-- Secondary PE: 2% of other admissions bill I26.99 present on admission in
-- slot 2 (any-position cohort only).
CREATE OR REPLACE MACRO enc_pe2(e) AS
  enc_inpt(e) AND NOT enc_pe(e) AND u(e, 'pe2') < 0.02;
-- Sepsis (T3): {{sepsis_rate}} of other admissions bill A41.9 present on
-- admission; a quarter of them also bill cirrhosis (K74.60) present on
-- admission. Planted effect: in-hospital death odds ratio 2.0 for cirrhosis
-- (death 10% without, 18.18% with: odds 0.111 vs 0.222).
CREATE OR REPLACE MACRO enc_sepsis(e) AS
  enc_inpt(e) AND NOT enc_pe(e) AND NOT enc_pe2(e) AND u(e, 'sepsis') < {{sepsis_rate}};
CREATE OR REPLACE MACRO enc_cirrh(e) AS enc_sepsis(e) AND u(e, 'cirrh') < 0.25;
-- Aortic stenosis (T2, T5): {{as_rate}} of the remaining admissions bill I35.0
-- present on admission. TAVR (CPT 33361) is billed on 45% of AS admissions
-- in patients under 80 and 15% at 80 or over, so age confounds TAVR vs.
-- death (T5): AS in-hospital death is 15% at 80+ and 5% under 80, with no
-- TAVR effect, so the true risk difference is 0 and the crude one is not.
CREATE OR REPLACE MACRO enc_as(e) AS
  enc_inpt(e) AND NOT enc_pe(e) AND NOT enc_pe2(e) AND NOT enc_sepsis(e) AND u(e, 'as') < {{as_rate}};
CREATE OR REPLACE MACRO enc_old(e) AS age_at(enc_pat(e), enc_date(e)) >= 80;
CREATE OR REPLACE MACRO enc_tavr(e) AS
  enc_as(e) AND u(e, 'tavr') < CASE WHEN enc_old(e) THEN 0.15 ELSE 0.45 END;
-- TAVR service day relative to admission (T5 grace period): 75% on days
-- 0 to 2 (in the arm), 20% on days 3 to 6 (after the grace period: control
-- under ITT), 5% 30 days before admission (a prevalent user: dropped).
CREATE OR REPLACE MACRO tavr_day(e) AS
  CASE WHEN u(e, 'tavrd') < 0.75 THEN floor(u(e, 'tavrd0') * 3)::INTEGER
       WHEN u(e, 'tavrd') < 0.95 THEN 3 + floor(u(e, 'tavrd1') * 4)::INTEGER
       ELSE -30 END;
-- Community-acquired pneumonia (new T5, plan M5b task 5): {{cap_rate}} of the
-- remaining admissions bill J18.9 present on admission; 10% of them also bill
-- U07.1 (COVID-19), which the CAP cohort excludes. Age confounds steroids vs.
-- death smoothly, so a propensity model with linear age can remove it: with
-- a = (age - 18) / 82 clamped to [0, 1], steroids are ordered with chance
-- 0.10 + 0.60a and in-hospital death is 0.02 + 0.20a, with no steroid effect
-- (true risk difference 0; crude risk difference well above 0).
CREATE OR REPLACE MACRO enc_cap(e) AS
  enc_inpt(e) AND NOT enc_pe(e) AND NOT enc_pe2(e) AND NOT enc_sepsis(e) AND NOT enc_as(e)
  AND u(e, 'cap') < {{cap_rate}};
CREATE OR REPLACE MACRO enc_covid(e) AS enc_cap(e) AND u(e, 'covid') < 0.10;
CREATE OR REPLACE MACRO enc_agefrac(e) AS
  least(greatest((age_at(enc_pat(e), enc_date(e)) - 18) / 82.0, 0.0), 1.0);
CREATE OR REPLACE MACRO enc_steroid(e) AS
  enc_cap(e) AND u(e, 'ster') < 0.10 + 0.60 * enc_agefrac(e);
-- Steroid order start day from admission (check 22 shape, T5 grace = 1 day):
-- 55% day 0 and 20% day 1 (in the arm), 20% days 2 to 6 (after the grace
-- period: control under ITT), 5% an outpatient order 30 days before
-- admission (a prevalent user: dropped by the washout).
CREATE OR REPLACE MACRO steroid_day(e) AS
  CASE WHEN u(e, 'sterd') < 0.55 THEN 0
       WHEN u(e, 'sterd') < 0.75 THEN 1
       WHEN u(e, 'sterd') < 0.95 THEN 2 + floor(u(e, 'sterd1') * 5)::INTEGER
       ELSE -30 END;
-- Repeated principal: 10% of flagged non-PE, non-sepsis, non-AS, non-CAP admissions have a second flagged
-- Hospital Problem (slot 2) starting a day later; the rule must pick it.
CREATE OR REPLACE MACRO enc_princ2(e) AS
  enc_princ(e) AND NOT enc_pe(e) AND NOT enc_pe2(e)
  AND NOT enc_sepsis(e) AND NOT enc_as(e) AND NOT enc_cap(e) AND u(e, 'princ2') < 0.10;
CREATE OR REPLACE MACRO enc_died(e) AS
  enc_inpt(e) AND u(e, 'died') < CASE WHEN enc_pe(e) THEN 0.10
                                       WHEN enc_cirrh(e) THEN 0.18182
                                       WHEN enc_sepsis(e) THEN 0.10
                                       WHEN enc_as(e) THEN CASE WHEN enc_old(e) THEN 0.15 ELSE 0.05 END
                                       WHEN enc_cap(e) THEN 0.02 + 0.20 * enc_agefrac(e)
                                       ELSE 0.04 END;
-- quirk: 0.1% of encounterdate values are 'N/A'
CREATE OR REPLACE MACRO enc_bad_date(e) AS u(e, 'baddate') < 0.001;
