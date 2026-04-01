DSEM module test datasets

1. dsem_test_basic_equal.csv
   Use for the simplest module check.
   id = id
   time = time
   vars = phq2, socialMedia

2. dsem_test_extended_equal.csv
   Use to test more than two dynamic variables plus covariates and time-varying predictors.
   id = id
   time = time
   vars = phq2, socialMedia, gad2
   covariates = age, traitStress
   tvPredictors = stressDaily, sleepHours, weekend

3. dsem_test_irregular_missing.csv
   Use to test unequal intervals and missing data handling.
   id = id
   time = time
   vars = phq2, socialMedia, gad2
   covariates = age, traitStress
   tvPredictors = stressDaily, sleepHours, weekend
   allowUnequalIntervals = TRUE
   maxInterval = 3
   missingMethod = fiml

4. dsem_mental_health_conspiracy_long.csv
   DSEM-ready long-format file matching your mental health variables.
   id = id
   time = time
   vars = phq_total, gad_total, paranoia_score, conspiracy_belief
   covariates = age, traitVulnerability
   tvPredictors = stressDaily, sleepHours, weekend
   Note: phq_item1/phq_item2 and gad_item1/gad_item2 are included for reference,
   but for a first DSEM test use the totals rather than totals plus items together.

5. dsem_mental_health_conspiracy_irregular_missing.csv
   Same construct set, but with irregular spacing and missing data.
   id = id
   time = time
   vars = phq_total, gad_total, paranoia_score, conspiracy_belief
   covariates = age, traitVulnerability
   tvPredictors = stressDaily, sleepHours, weekend
   allowUnequalIntervals = TRUE
   maxInterval = 3
   missingMethod = fiml
