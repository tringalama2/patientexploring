# Code sets

A code set is a list of ICD-10-CM or CPT codes the app uses to decide whether a patient has a condition or a procedure. Each set is a CSV in `inst/codesets/`, listed in `inst/codesets/index.yaml` with its source.

## Sign-off

A set without `signed_off_by` is DRAFT. Every methods paragraph and Word export that uses a DRAFT set says it was not yet reviewed by the study team. Steve signs off by having `signed_off_by` and `signed_off_date` filled in through a pull request. Any change to a signed-off set's codes raises its `version`, and its sign-off is reviewed again.

How much review each kind of set needs:

| Kind | Sets | What to check |
|---|---|---|
| Published comorbidity software | Elixhauser (AHRQ Refined v2025.1), Charlson (Quan 2005), HFRS (Gilbert 2018) | That the version is the one to cite. The code lists are copied from the source and cross-checked against independent packages (see `tools/codesets/build_comorbidity.R`), so they don't need to be read code by code. |
| Clinical condition and procedure lists | PE, sepsis, cirrhosis, aortic stenosis, TAVR | Read every code. |
| Local mappings | Insurance groups | Confirm each row. |

## Roles

Some sets have a `role` in the index (the comorbidity, insurance and outcome sets have none). `condition` sets define who is eligible (screen 2). `strategy` sets define a treatment that pathway B compares against no treatment (screen 4). A strategy set has one of two kinds:

- `codes` (CPT procedures, e.g. TAVR `tavr_cpt_v1`): matched on the billed CPT's service date. Use these only on exports whose billing dates are real. On the Fresno exports every inpatient CPT carries the admission date (check 20), so the app warns when billing dates can't time the treatment.
- `medication` (M5b): matched on inpatient medication orders whose start date falls in the grace period. Each row is a `field` (`pharm_class`, `generic_name` or `route`), a `value`, and `match` (always `exact`; values are trimmed and upper-cased on both sides). An order qualifies when it matches at least one `pharm_class`/`generic_name` row and, if the set has `route` rows, one of them. The export has orders, not administrations, so the methods say "ordered", not "received". The first set is `glucocorticoid_systemic_v1`: class GLUCOCORTICOIDS by oral, intravenous, intramuscular, injection or feeding-tube route, so inhaled, topical and ophthalmic orders don't count. Check 23 showed the Fresno export labels systemic routes "Oral" and "Injection", so a joint or soft-tissue injection labelled "Injection" also counts. An order with no route never counts. The washout drops anyone with a matching order running in the washout window, including a long-standing order that started earlier and is still open.

## Status

Every set shipped through M5 was signed off by Steve on 2026-12-20. Cirrhosis and aortic stenosis are at version 2 and sepsis at version 3 after his revisions; all others are at version 1.

Three sets added in M5b are DRAFT until Steve signs them off after check 23: `cap_v1` (community-acquired pneumonia: J13, J14, J15, J16, J18, and J12 except J12.82 COVID-19 pneumonia; aspiration J69.0 left out), `covid19_v1` (U07.1, used as an exclusion for the CAP cohort because dexamethasone is standard care for hypoxic COVID-19), and `glucocorticoid_systemic_v1` (above). Its route list was checked against check 23 (2026-12-21) and INJECTION added.

## Notes on individual sets

### Cirrhosis (`cirrhosis_v1`, version 2)

The set follows the consensus code set from Shearer et al. (Aliment Pharmacol Ther 2022;55:645-57, [doi 10.1111/apt.16806](https://doi.org/10.1111/apt.16806)):

- the cirrhosis codes K70.3 and K74.6;
- complication codes I85 (esophageal varices), K76.6 (portal hypertension), K72.9 (hepatic failure, unspecified) and K76.7 (hepatorenal syndrome).

Shearer et al. built the set from a systematic review of 18 validation studies. Cirrhosis codes alone have modest sensitivity, and the consensus set found more patients with cirrhosis than the most widely used set (Kramer et al.): 61% vs 44% in the UK cohort and 100% vs 89% in the US cohort. Its positive predictive value stayed at 83% to 89%.

- The WHO codes I98.2 and I98.3 (secondary esophageal varices) don't exist in ICD-10-CM. ICD-10-CM codes secondary varices as I85.10 and I85.11, which the I85 prefix already covers.
- K74.3 (primary biliary cirrhosis) was removed. Its positive predictive value for cirrhosis was among the lowest in Burkholder et al. (Dig Dis Sci 2022;67:3623-31, [doi 10.1007/s10620-021-07282-x](https://doi.org/10.1007/s10620-021-07282-x)), and it was dropped from that study's later analyses (study team's reading of the full text; the abstract reports only the overall results).
- K71.7, K74.4 and K74.5 were kept from version 1. Shearer et al. left K74.4 and K74.5 out only because they never appeared in their validation cohorts.

When a study uses cirrhosis, the methods paragraph says why this set was chosen (`methods_note` in the index).

### Sepsis (`sepsis_v1`, version 3)

The set uses explicit sepsis codes only:

- the categories A40, A41 and R65.2;
- organism-specific sepsis: A02.1, A20.7, A21.7, A22.7, A24.1, A26.7, A28.2, A32.7, A39.2 to A39.4, A42.7, A54.86, B00.7 and B37.7;
- postprocedural sepsis (T81.44) and septic shock (T81.12).

Implicit definitions (an infection code plus an organ dysfunction code) are not used. Puerperal and obstetric sepsis (O85, O86.04) were considered and left out.

### Aortic stenosis (`aortic_stenosis_v1`, version 2)

The set covers nonrheumatic (I35.0, I35.2), rheumatic (I06.0, I06.2) and congenital (Q23.0) aortic stenosis.
