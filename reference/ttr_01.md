# TTR-01 Calculation

This function calculates the TTR-01 measure, which evaluates the
completeness of vitals documentation for patients not experiencing
cardiac arrest who were also not transported during a 911 response. It
determines the total population, adult population, and pediatric
population meeting the criteria for the TTR_01 measure.

## Usage

``` r
ttr_01(
  df = NULL,
  patient_scene_table = NULL,
  response_table = NULL,
  disposition_table = NULL,
  vitals_table = NULL,
  arrest_table = NULL,
  erecord_01_col,
  incident_date_col = NULL,
  patient_DOB_col = NULL,
  epatient_15_col,
  epatient_16_col,
  eresponse_05_col,
  transport_disposition_col,
  earrest_01_col,
  evitals_06_col,
  evitals_07_col,
  evitals_10_col,
  evitals_12_col,
  evitals_14_col,
  evitals_23_col,
  evitals_26_col,
  confidence_interval = FALSE,
  method = c("wilson", "clopper-pearson"),
  conf.level = 0.95,
  correct = TRUE,
  ...
)
```

## Arguments

- df:

  A dataframe or tibble contianing EMS data where each row represents an
  observation and columns represent features.

- patient_scene_table:

  A data.frame or tibble containing at least ePatient, and eScene as a
  fact table.

- response_table:

  A data.frame or tibble containing at least the eResponse fields needed
  for this measure's calculations.

- disposition_table:

  A data.frame or tibble containing only the edisposition fields needed
  for this measure's calculations.

- vitals_table:

  A dataframe or tibble containing at least the eVitals fields needed.

- arrest_table:

  A data.frame or tibble containing at least the eArrest fields needed
  for this measure's calculations.

- erecord_01_col:

  The column representing the EMS record unique identifier.

- incident_date_col:

  Column that contains the incident date. This defaults to `NULL` as it
  is optional in case not available due to PII restrictions.

- patient_DOB_col:

  Column that contains the patient's date of birth. This defaults to
  `NULL` as it is optional in case not available due to PII
  restrictions.

- epatient_15_col:

  Column representing the patient's numeric age agnostic of unit.

- epatient_16_col:

  Column representing the patient's age unit ("Years", "Months", "Days",
  "Hours", or "Minutes").

- eresponse_05_col:

  Column that contains eResponse.05 or the response type.

- transport_disposition_col:

  One or more unquoted column names (such as edisposition.12,
  edisposition.30) containing transport disposition for an EMS event
  identifying whether a transport occurred and by which unit.

- earrest_01_col:

  Column representing whether or not the patient is in arrest.

- evitals_06_col:

  Numeric column containing systolic blood pressure values.

- evitals_07_col:

  A column containing the patient's diastolic blood pressure.

- evitals_10_col:

  Column name containing the patient's heart rate expressed as a number
  per minute.

- evitals_12_col:

  Numeric column containing pulse oximetry values.

- evitals_14_col:

  Column name containing the patient's respiratory rate expressed as a
  number per minute.

- evitals_23_col:

  Column for Glasgow Coma Scale (GCS) scores.

- evitals_26_col:

  Column for AVPU alertness levels.

- confidence_interval:

  Logical. If `TRUE`, the function calculates a confidence interval for
  the proportion estimate.

- method:

  Character. Specifies the method used to calculate confidence
  intervals. Options are `"wilson"` (Wilson score interval) and
  `"clopper-pearson"` (exact binomial interval). Partial matching is
  supported, so `"w"` and `"c"` can be used as shorthand.

- conf.level:

  Numeric. The confidence level for the interval, expressed as a
  proportion (e.g., 0.95 for a 95% confidence interval). Defaults to
  0.95.

- correct:

  Logical. If `TRUE`, applies a continuity correction to the Wilson
  score interval when `method = "wilson"`. Defaults to `TRUE`.

- ...:

  optional additional arguments to pass onto
  [`dplyr::summarize`](https://dplyr.tidyverse.org/reference/summarise.html).

## Value

A data.frame summarizing results for three population groups (All,
Adults and Peds) with the following columns:

- `pop`: Population type (All, Adults, and Peds).

- `numerator`: Count of incidents meeting the measure.

- `denominator`: Total count of included incidents.

- `prop`: Proportion of incidents meeting the measure.

- `prop_label`: Proportion formatted as a percentage with a specified
  number of decimal places.

- `lower_ci`: Lower bound of the confidence interval for `prop` (if
  `confidence_interval = TRUE`).

- `upper_ci`: Upper bound of the confidence interval for `prop` (if
  `confidence_interval = TRUE`).

## Author

Nicolas Foss, Ed.D., MS

## Examples

``` r

# Synthetic test data
  test_data <- tibble::tibble(
    erecord_01 = c("R1", "R2", "R3", "R4", "R5"),
    incident_date = as.Date(c("2025-01-01", "2025-01-05", "2025-02-01",
    "2025-01-01", "2025-06-01")),
    patient_dob = as.Date(c("2000-01-01", "2020-01-01", "2023-02-01",
    "2023-01-01", "1970-06-01")),
    epatient_15 = c(34, 5, 45, 2, 60),  # Ages
    epatient_16 = c("Years", "Years", "Years", "Months", "Years"),
    eresponse_05 = rep(2205001, 5),
    earrest_01 = rep("No", 5),
    evitals_06 = c(100, 90, 80, 70, 85),
    evitals_07 = c(80, 90, 50, 60, 87),
    evitals_10 = c(110, 89, 88, 71, 85),
    evitals_12 = c(50, 60, 70, 80, 75),
    evitals_14 = c(30, 9, 8, 7, 31),
    evitals_23 = c(6, 7, 8, 9, 10),
    evitals_26 = c(3326007, 3326005, 3326003, 3326001, 3326007),
    edisposition_30 = c(4230013, 4230009, 4230013, 4230009, 4230013)
  )

  # Run function with the first and last pain score columns
  # Return 95% confidence intervals using the Wilson method
  ttr_01(
    df = test_data,
    erecord_01_col = erecord_01,
    incident_date_col = incident_date,
    patient_DOB_col = patient_dob,
    epatient_15_col = epatient_15,
    epatient_16_col = epatient_16,
    eresponse_05_col = eresponse_05,
    earrest_01_col = earrest_01,
    evitals_06_col = evitals_06,
    evitals_07_col = evitals_07,
    evitals_10_col = evitals_10,
    evitals_12_col = evitals_12,
    evitals_14_col = evitals_14,
    evitals_23_col = evitals_23,
    evitals_26_col = evitals_26,
    transport_disposition_col = edisposition_30
  )
#> 
#> ── TTR-01 ──────────────────────────────────────────────────────────────────────
#> 
#> ── Gathering Records for TTR-01 ──
#> 
#> Running `ttr_01_population()`  [Working on 1 of 11 tasks] ●●●●─────────────────…
#> Running `ttr_01_population()`  [Working on 2 of 11 tasks] ●●●●●●───────────────…
#> Running `ttr_01_population()`  [Working on 3 of 11 tasks] ●●●●●●●●●────────────…
#> Running `ttr_01_population()`  [Working on 4 of 11 tasks] ●●●●●●●●●●●●─────────…
#> Running `ttr_01_population()`  [Working on 5 of 11 tasks] ●●●●●●●●●●●●●●●──────…
#> Running `ttr_01_population()`  [Working on 6 of 11 tasks] ●●●●●●●●●●●●●●●●●────…
#> Running `ttr_01_population()`  [Working on 7 of 11 tasks] ●●●●●●●●●●●●●●●●●●●●─…
#> Running `ttr_01_population()`  [Working on 8 of 11 tasks] ●●●●●●●●●●●●●●●●●●●●●…
#> Running `ttr_01_population()`  [Working on 9 of 11 tasks] ●●●●●●●●●●●●●●●●●●●●●…
#> Running `ttr_01_population()`  [Working on 10 of 11 tasks] ●●●●●●●●●●●●●●●●●●●●…
#> Running `ttr_01_population()`  [Working on 11 of 11 tasks] ●●●●●●●●●●●●●●●●●●●●…
#> 
#> 
#> 
#> ── Calculating TTR-01 ──
#> 
#> 
#> ✔ Function completed in 0.15214 secs.
#> 
#> # A tibble: 3 × 6
#>   measure pop    numerator denominator  prop prop_label
#>   <chr>   <chr>      <int>       <int> <dbl> <chr>     
#> 1 TTR-01  Adults         3           3     1 100%      
#> 2 TTR-01  Peds           3           3     1 100%      
#> 3 TTR-01  All            5           5     1 100%      
```
