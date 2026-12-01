#' @title Summarize Documentation Time Distribution
#'
#' @description
#'
#' Calculates descriptive statistics for documentation timeliness using both
#' documentation time in hours and documentation time in days.
#'
#' The function returns empirical marginal distributions for the supplied
#' population and, optionally, empirical conditional distributions stratified
#' by one or more grouping variables supplied through `group_vars`.
#'
#' Documentation timeliness is summarized separately for hours and days and
#' identified using the `time_unit` variable in the returned output.
#'
#' @inheritParams summarize_validity_bands
#' @inheritParams summarize_time_bands
#' @param documentation_time_hours The tidyselect column containing
#'   documentation timeliness expressed in hours.
#' @param documentation_time_days The tidyselect column containing
#'   documentation timeliness expressed in days.
#'
#' @return A named list containing two or more tibbles:
#'
#'   - `overall`: Descriptive statistics for the documentation time calculated
#'     across the entire population (the empirical marginal distribution).
#'
#'   - `stratified`: Descriptive statistics for the documentation time
#'     calculated within levels of the variables supplied through `group_vars`
#'     (the empirical conditional distribution). Returned only when `group_vars`
#'     is specified.
#'
#' Each tibble contains:
#'   - `measure`: Measure identifier.
#'   - `pop`: Population identifier.
#'   - Grouping variables supplied through `group_vars`, when requested.
#'   - `n_obs`: Total number of observations.
#'   - `n_time_complete`: Number of non-missing documentation times.
#'   - `n_time_miss`: Number of missing documentation times.
#'   - `prop_time_miss`: Proportion of observations with missing
#'     documentation times.
#'   - `min`: Minimum documentation time.
#'   - `q10`: 10th percentile of documentation time.
#'   - `q25`: 25th percentile of documentation time.
#'   - `median`: Median documentation time.
#'   - `q75`: 75th percentile of documentation time.
#'   - `q90`: 90th percentile of documentation time.
#'   - `max`: Maximum documentation time.
#'   - `iqr`: Interquartile range (`q75 - q25`), a robust measure of
#'     variability describing the spread of the middle 50% of observations.
#'   - `mean`: Mean documentation time.
#'   - `mad`: Median absolute deviation, a robust measure of variability around
#'     the median that is less influenced by extreme observations than the
#'     standard deviation.
#'   - `sd`: Standard deviation of documentation times.
#'   - `lower_outlier_fence`: Lower Tukey outlier threshold calculated as
#'     `q25 - (1.5 * iqr)`.
#'   - `upper_outlier_fence`: Upper Tukey outlier threshold calculated as
#'     `q75 + (1.5 * iqr)`.
#'   - `n_lower_outliers`: Number of observations below the lower
#'     outlier fence.
#'   - `n_upper_outliers`: Number of observations above the upper
#'     outlier fence.
#'   - `n_outliers`: Total number of observations outside the Tukey
#'     outlier fences.
#'   - `prop_outliers`: Proportion of complete observations identified as
#'     outliers using the Tukey fence method.
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#'
#' @noRd
#'
summarize_time_distribution <- function(
  data,
  measure_name,
  population_name,
  documentation_time_hours,
  documentation_time_days,
  group_vars = NULL
) {
  # initialize the empty list ----
  out <- list()

  # perform calculations ----
  # always return the empirical marginal distribution ----
  ## hours
  out_hours <- data |>
    dplyr::summarize(
      time_unit = "Hours",
      measure = measure_name,
      pop = population_name,
      min = min({{ documentation_time_hours }}, na.rm = TRUE),
      q10 = stats::quantile(
        x = {{ documentation_time_hours }},
        probs = 0.10,
        na.rm = TRUE
      ),
      q25 = stats::quantile(
        x = {{ documentation_time_hours }},
        probs = 0.25,
        na.rm = TRUE
      ),
      median = stats::median(
        x = {{ documentation_time_hours }},
        na.rm = TRUE
      ),
      q75 = stats::quantile(
        x = {{ documentation_time_hours }},
        probs = 0.75,
        na.rm = TRUE
      ),
      q90 = stats::quantile(
        x = {{ documentation_time_hours }},
        probs = 0.90,
        na.rm = TRUE
      ),
      max = max({{ documentation_time_hours }}, na.rm = TRUE),
      iqr = stats::IQR(x = {{ documentation_time_hours }}, na.rm = TRUE),
      mad = stats::mad(x = {{ documentation_time_hours }}, na.rm = TRUE),
      mean = mean({{ documentation_time_hours }}, na.rm = TRUE),
      sd = stats::sd(x = {{ documentation_time_hours }}, na.rm = TRUE),
      n_time_complete = sum(!is.na({{ documentation_time_hours }})),
      n_time_miss = sum(is.na({{ documentation_time_hours }})),
      prop_time_miss = n_time_miss / dplyr::n(),
      n_obs = dplyr::n(),
      lower_outlier_fence = q25 - (1.5 * iqr),
      upper_outlier_fence = q75 + (1.5 * iqr),
      n_lower_outliers = sum(
        {{ documentation_time_hours }} < lower_outlier_fence,
        na.rm = TRUE
      ),
      n_upper_outliers = sum(
        {{ documentation_time_hours }} > upper_outlier_fence,
        na.rm = TRUE
      ),
      n_outliers = n_lower_outliers +
        n_upper_outliers,
      prop_outliers = n_outliers /
        n_time_complete
    )

  ## days
  out_days <- data |>
    dplyr::summarize(
      time_unit = "Days",
      measure = measure_name,
      pop = population_name,
      min = min({{ documentation_time_days }}, na.rm = TRUE),
      q10 = stats::quantile(
        x = {{ documentation_time_days }},
        probs = 0.10,
        na.rm = TRUE
      ),
      q25 = stats::quantile(
        x = {{ documentation_time_days }},
        probs = 0.25,
        na.rm = TRUE
      ),
      median = stats::median(
        x = {{ documentation_time_days }},
        na.rm = TRUE
      ),
      q75 = stats::quantile(
        x = {{ documentation_time_days }},
        probs = 0.75,
        na.rm = TRUE
      ),
      q90 = stats::quantile(
        {{ documentation_time_days }},
        probs = 0.90,
        na.rm = TRUE
      ),
      max = max({{ documentation_time_days }}, na.rm = TRUE),
      iqr = stats::IQR(x = {{ documentation_time_days }}, na.rm = TRUE),
      mad = stats::mad(x = {{ documentation_time_days }}, na.rm = TRUE),
      mean = mean({{ documentation_time_days }}, na.rm = TRUE),
      sd = stats::sd(x = {{ documentation_time_days }}, na.rm = TRUE),
      n_time_complete = sum(!is.na({{ documentation_time_days }})),
      n_time_miss = sum(is.na({{ documentation_time_days }})),
      prop_time_miss = n_time_miss / dplyr::n(),
      n_obs = dplyr::n(),
      lower_outlier_fence = q25 - (1.5 * iqr),
      upper_outlier_fence = q75 + (1.5 * iqr),
      n_lower_outliers = sum(
        {{ documentation_time_days }} < lower_outlier_fence,
        na.rm = TRUE
      ),
      n_upper_outliers = sum(
        {{ documentation_time_days }} > upper_outlier_fence,
        na.rm = TRUE
      ),
      n_outliers = n_lower_outliers +
        n_upper_outliers,
      prop_outliers = n_outliers /
        n_time_complete
    )

  ## union the hours and days analyses ----
  out[["overall"]] <- dplyr::bind_rows(
    out_hours,
    out_days
  )

  # Case when subclass analysis is requested ----
  if (!is.null(group_vars)) {
    ## subclass analysis of hours ----
    out_strat_hours <- data |>
      dplyr::summarize(
        time_unit = "Hours",
        measure = measure_name,
        pop = population_name,
        min = min({{ documentation_time_hours }}, na.rm = TRUE),
        q10 = stats::quantile(
          x = {{ documentation_time_hours }},
          probs = 0.10,
          na.rm = TRUE
        ),
        q25 = stats::quantile(
          x = {{ documentation_time_hours }},
          probs = 0.25,
          na.rm = TRUE
        ),
        median = stats::median(
          x = {{ documentation_time_hours }},
          na.rm = TRUE
        ),
        q75 = stats::quantile(
          x = {{ documentation_time_hours }},
          probs = 0.75,
          na.rm = TRUE
        ),
        q90 = stats::quantile(
          x = {{ documentation_time_hours }},
          probs = 0.90,
          na.rm = TRUE
        ),
        max = max({{ documentation_time_hours }}, na.rm = TRUE),
        iqr = stats::IQR(x = {{ documentation_time_hours }}, na.rm = TRUE),
        mad = stats::mad(x = {{ documentation_time_hours }}, na.rm = TRUE),
        mean = mean({{ documentation_time_hours }}, na.rm = TRUE),
        sd = stats::sd(x = {{ documentation_time_hours }}, na.rm = TRUE),
        n_time_complete = sum(!is.na({{ documentation_time_hours }})),
        n_time_miss = sum(is.na({{ documentation_time_hours }})),
        prop_time_miss = n_time_miss / dplyr::n(),
        n_obs = dplyr::n(),
        lower_outlier_fence = q25 - (1.5 * iqr),
        upper_outlier_fence = q75 + (1.5 * iqr),
        n_lower_outliers = sum(
          {{ documentation_time_hours }} < lower_outlier_fence,
          na.rm = TRUE
        ),
        n_upper_outliers = sum(
          {{ documentation_time_hours }} > upper_outlier_fence,
          na.rm = TRUE
        ),
        n_outliers = n_lower_outliers +
          n_upper_outliers,
        prop_outliers = n_outliers /
          n_time_complete,
        .by = dplyr::all_of(group_vars)
      )

    ## subclass analysis of days
    out_strat_days <- data |>
      dplyr::summarize(
        time_unit = "Days",
        measure = measure_name,
        pop = population_name,
        min = min({{ documentation_time_days }}, na.rm = TRUE),
        q10 = stats::quantile(
          x = {{ documentation_time_days }},
          probs = 0.10,
          na.rm = TRUE
        ),
        q25 = stats::quantile(
          x = {{ documentation_time_days }},
          probs = 0.25,
          na.rm = TRUE
        ),
        median = stats::median(x = {{ documentation_time_days }}, na.rm = TRUE),
        q75 = stats::quantile(
          x = {{ documentation_time_days }},
          probs = 0.75,
          na.rm = TRUE
        ),
        q90 = stats::quantile(
          x = {{ documentation_time_days }},
          probs = 0.90,
          na.rm = TRUE
        ),
        max = max({{ documentation_time_days }}, na.rm = TRUE),
        iqr = stats::IQR(x = {{ documentation_time_days }}, na.rm = TRUE),
        mad = stats::mad(x = {{ documentation_time_days }}, na.rm = TRUE),
        mean = mean({{ documentation_time_days }}, na.rm = TRUE),
        sd = stats::sd(x = {{ documentation_time_days }}, na.rm = TRUE),
        n_time_complete = sum(!is.na({{ documentation_time_days }})),
        n_time_miss = sum(is.na({{ documentation_time_days }})),
        prop_time_miss = n_time_miss / dplyr::n(),
        n_obs = dplyr::n(),
        lower_outlier_fence = q25 - (1.5 * iqr),
        upper_outlier_fence = q75 + (1.5 * iqr),
        n_lower_outliers = sum(
          {{ documentation_time_days }} < lower_outlier_fence,
          na.rm = TRUE
        ),
        n_upper_outliers = sum(
          {{ documentation_time_days }} > upper_outlier_fence,
          na.rm = TRUE
        ),
        n_outliers = n_lower_outliers +
          n_upper_outliers,
        prop_outliers = n_outliers /
          n_time_complete,
        .by = dplyr::all_of(group_vars)
      )

    ## union the return of the empirical conditional distribution ----
    out[["stratified"]] <- dplyr::bind_rows(
      out_strat_hours,
      out_strat_days
    )
  }

  # return the list object
  return(out)
}
