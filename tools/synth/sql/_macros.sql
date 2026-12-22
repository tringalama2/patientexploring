-- Shared macros for the synthetic PEDB generator.
-- Placeholders filled by tools/synth/generate.R: {{seed}}, {{sf_fraction}},
-- {{fresno_source}}, {{k_enc}}, {{pe_rate}}, {{sepsis_rate}}, {{as_rate}}, {{cap_rate}},
-- {{hf_rate}}, {{thy_rate}}, {{hcm_rate}} (rates: see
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
CREATE OR REPLACE MACRO enc_date_base(e) AS
  DATE '2010-01-01' + floor(u(e, 'date') * 5630)::INTEGER;
-- Heart failure (T6, plan M7, generator v9): {{hf_rate}} of each patient's
-- first encounter (slot 0) is a heart failure admission (0 in the shipped
-- profiles, so the committed tiny set is unchanged). Age confounds IV iron
-- vs readmission: with a = (age - 18) / 82 clamped to [0, 1], IV iron goes
-- to 0.10 + 0.60a and readmission within 30 days is 0.05 + 0.30a, with no
-- iron effect (true risk difference 0). A readmission is the patient's next
-- encounter (slot 1), made inpatient and dated 1 to 30 days after discharge.
CREATE OR REPLACE MACRO enc_hf(e) AS e % {{k_enc}} = 0 AND u(e, 'hf') < {{hf_rate}};
CREATE OR REPLACE MACRO hf_agefrac(e) AS
  least(greatest((age_at(enc_pat(e), enc_date_base(e)) - 18) / 82.0, 0.0), 1.0);
CREATE OR REPLACE MACRO hf_los(e) AS 1 + floor(u(e, 'hflos') * 6)::INTEGER;
CREATE OR REPLACE MACRO enc_hf_re(e) AS enc_hf(e) AND u(e, 'hfre') < 0.05 + 0.30 * hf_agefrac(e);
CREATE OR REPLACE MACRO enc_hf_readmit(e) AS e % {{k_enc}} = 1 AND enc_hf_re(e - 1);
CREATE OR REPLACE MACRO enc_date(e) AS
  CASE WHEN enc_hf_readmit(e) THEN enc_date_base(e - 1) + hf_los(e - 1) + 1 + floor(u(e, 'hfred') * 30)::INTEGER
       ELSE enc_date_base(e) END;
CREATE OR REPLACE MACRO enc_inpt(e) AS u(e, 'inpt') < 0.08 OR enc_hf(e) OR enc_hf_readmit(e);
-- HF admissions: 60% iron deficiency E61.1, 20% anemia D50.9 (excluded), the
-- rest neither; 3% die in hospital and 3% go to hospice.
CREATE OR REPLACE MACRO enc_hf_idef(e) AS enc_hf(e) AND u(e, 'hfid') < 0.60;
CREATE OR REPLACE MACRO enc_hf_anem(e) AS enc_hf(e) AND NOT enc_hf_idef(e) AND u(e, 'hfan') < 0.50;
CREATE OR REPLACE MACRO enc_hf_hospice(e) AS enc_hf(e) AND u(e, 'hfhos') < 0.03;
-- Iron orders on HF admissions alive at discharge: IV iron inpatient on day 1
-- (0.10 + 0.60a); oral iron as a discharge prescription (outpatient mode on
-- the admission, ordered and started on the discharge day) for 85% of the
-- rest and 30% of the IV group (both: counts as IV); the rest neither.
CREATE OR REPLACE MACRO enc_hf_iv(e) AS enc_hf(e) AND u(e, 'hfiv') < 0.10 + 0.60 * hf_agefrac(e);
CREATE OR REPLACE MACRO enc_hf_po(e) AS
  enc_hf(e) AND u(e, 'hfpo') < CASE WHEN enc_hf_iv(e) THEN 0.30 ELSE 0.85 END;
-- planted PE cohort: {{pe_rate}} of admissions (1.5% in the full profile) have a
-- principal I26.x diagnosis
CREATE OR REPLACE MACRO enc_pe(e) AS enc_inpt(e) AND NOT enc_hf(e) AND u(e, 'pe') < {{pe_rate}};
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
  enc_inpt(e) AND NOT enc_hf(e) AND NOT enc_pe(e) AND u(e, 'pe2') < 0.02;
-- Sepsis (T3): {{sepsis_rate}} of other admissions bill A41.9 present on
-- admission; a quarter of them also bill cirrhosis (K74.60) present on
-- admission. Planted effect: in-hospital death odds ratio 2.0 for cirrhosis
-- (death 10% without, 18.18% with: odds 0.111 vs 0.222).
CREATE OR REPLACE MACRO enc_sepsis(e) AS
  enc_inpt(e) AND NOT enc_hf(e) AND NOT enc_pe(e) AND NOT enc_pe2(e) AND u(e, 'sepsis') < {{sepsis_rate}};
CREATE OR REPLACE MACRO enc_cirrh(e) AS enc_sepsis(e) AND u(e, 'cirrh') < 0.25;
-- Aortic stenosis (T2): {{as_rate}} of the remaining admissions bill I35.0
-- present on admission (T2). AS in-hospital death is 15% at 80+ and 5% under 80.
CREATE OR REPLACE MACRO enc_as(e) AS
  enc_inpt(e) AND NOT enc_hf(e) AND NOT enc_pe(e) AND NOT enc_pe2(e) AND NOT enc_sepsis(e) AND u(e, 'as') < {{as_rate}};
CREATE OR REPLACE MACRO enc_old(e) AS age_at(enc_pat(e), enc_date(e)) >= 80;
-- Community-acquired pneumonia (new T5, plan M5b task 5): {{cap_rate}} of the
-- remaining admissions bill J18.9 present on admission; 10% of them also bill
-- U07.1 (COVID-19), which the CAP cohort excludes. Age confounds steroids vs.
-- death smoothly, so a propensity model with linear age can remove it: with
-- a = (age - 18) / 82 clamped to [0, 1], steroids are ordered with chance
-- 0.10 + 0.60a and in-hospital death is 0.02 + 0.20a, with no steroid effect
-- (true risk difference 0; crude risk difference well above 0).
CREATE OR REPLACE MACRO enc_cap(e) AS
  enc_inpt(e) AND NOT enc_hf(e) AND NOT enc_pe(e) AND NOT enc_pe2(e) AND NOT enc_sepsis(e) AND NOT enc_as(e)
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
-- NIS-style studies (T7 and T8, plan M6, generator v10). Both rates are 0 in
-- the shipped profiles, so the committed tiny set is unchanged.
-- Hypothyroidism (T7): {{thy_rate}} of the remaining admissions; 20% are
-- myxedema coma (E03.5), the rest E03.9. Myxedema coma: in-hospital death 15%
-- vs 5%, and three more days in hospital.
CREATE OR REPLACE MACRO enc_plain(e) AS
  enc_inpt(e) AND NOT enc_hf(e) AND NOT enc_pe(e) AND NOT enc_pe2(e) AND NOT enc_sepsis(e) AND NOT enc_as(e) AND NOT enc_cap(e);
CREATE OR REPLACE MACRO enc_thy(e) AS enc_plain(e) AND u(e, 'thy') < {{thy_rate}};
CREATE OR REPLACE MACRO enc_myx(e) AS enc_thy(e) AND u(e, 'myx') < 0.20;
-- Hypertrophic cardiomyopathy (T8): {{hcm_rate}} of the rest, I42.1 or I42.2
-- present on admission. 40% also bill heart failure present on admission and
-- 10% heart failure that arose in hospital (POA No: not a baseline
-- condition). In-hospital death 15% with heart failure on admission, 5%
-- without.
CREATE OR REPLACE MACRO enc_hcm(e) AS enc_plain(e) AND NOT enc_thy(e) AND u(e, 'hcm') < {{hcm_rate}};
CREATE OR REPLACE MACRO enc_hcm_hf(e) AS enc_hcm(e) AND u(e, 'hcmhf') < 0.40;
CREATE OR REPLACE MACRO enc_hcm_hf_hac(e) AS enc_hcm(e) AND u(e, 'hcmhf') >= 0.40 AND u(e, 'hcmhf') < 0.50;
-- fractional LOS: 1.7% of admissions under one day (whole-day LOS 0), the
-- rest 1 to 12 days (spike Task 8 second run: LOS = 0 on 1.7%)
CREATE OR REPLACE MACRO enc_los_fract(e) AS
  CASE WHEN NOT enc_inpt(e) THEN NULL
       WHEN enc_hf(e) THEN hf_los(e) + 0.25
       WHEN u(e, 'los0') < 0.017 THEN round(0.05 + u(e, 'losf') * 0.9, 2)
       ELSE round(1 + u(e, 'los') * 11, 2) + CASE WHEN enc_myx(e) THEN 3 ELSE 0 END END;
CREATE OR REPLACE MACRO enc_los(e) AS
  CASE WHEN enc_inpt(e) THEN floor(enc_los_fract(e))::INTEGER ELSE 0 END;
-- Repeated principal: 10% of flagged non-PE, non-sepsis, non-AS, non-CAP admissions have a second flagged
-- Hospital Problem (slot 2) starting a day later; the rule must pick it.
CREATE OR REPLACE MACRO enc_princ2(e) AS
  enc_princ(e) AND NOT enc_pe(e) AND NOT enc_pe2(e)
  AND NOT enc_sepsis(e) AND NOT enc_as(e) AND NOT enc_cap(e)
  AND NOT enc_thy(e) AND NOT enc_hcm(e) AND u(e, 'princ2') < 0.10;
CREATE OR REPLACE MACRO enc_died(e) AS
  enc_inpt(e) AND u(e, 'died') < CASE WHEN enc_pe(e) THEN 0.10
                                       WHEN enc_cirrh(e) THEN 0.18182
                                       WHEN enc_sepsis(e) THEN 0.10
                                       WHEN enc_as(e) THEN CASE WHEN enc_old(e) THEN 0.15 ELSE 0.05 END
                                       WHEN enc_cap(e) THEN 0.02 + 0.20 * enc_agefrac(e)
                                       WHEN enc_hf(e) THEN 0.03
                                       WHEN enc_myx(e) OR enc_hcm_hf(e) THEN 0.15
                                       WHEN enc_thy(e) OR enc_hcm(e) THEN 0.05
                                       ELSE 0.04 END;
-- quirk: 0.1% of encounterdate values are 'N/A'
CREATE OR REPLACE MACRO enc_bad_date(e) AS u(e, 'baddate') < 0.001;
