-- PATIENT_RACE: one row per patient. Quirk: ~3% of derived race values are
-- comma-separated (e.g. "Asian,White"), as seen in real exports.
SELECT
  p AS rid,
  pat_id(p) AS patient_id,
  CASE WHEN u(p, 'race_multi') < 0.03
       THEN pick(p, 'race2', ['Asian,White', 'Black or African American,White',
                              'American Indian or Alaska Native,White'])
       ELSE pick(p, 'race', ['White', 'White', 'White', 'Asian',
                             'Black or African American', 'Other',
                             'American Indian or Alaska Native',
                             'Native Hawaiian or Other Pacific Islander',
                             'Unknown/Declined'])
  END AS patient_race,
  CASE WHEN u(p, 'race_multi') < 0.03
       THEN pick(p, 'race2', ['Asian,White', 'Black or African American,White',
                              'American Indian or Alaska Native,White'])
       ELSE pick(p, 'race', ['White', 'White', 'White', 'Asian',
                             'Black or African American', 'Other',
                             'American Indian or Alaska Native',
                             'Native Hawaiian or Other Pacific Islander',
                             'Unknown/Declined'])
  END AS patient_race_derived,
  pat_source(p) AS data_source
FROM range({{n_patients}}) t(p)
