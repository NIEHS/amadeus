# Pure shared period resolution: no I/O or scientific extraction.
resolve_reference_periods <- function(request, profile) {
  fail <- function(code) stop(code, call. = FALSE)
  selected <- unlist(request$metrics)
  keys <- c('historical_baseline_start_year', 'historical_baseline_end_year')
  present <- vapply(keys, function(k) !is.null(request[[k]]), TRUE)
  if (any(present) && !'historical_average' %in% selected) fail('HISTORICAL_BASELINE_NOT_USED')
  if (sum(present) == 1L) fail('HISTORICAL_BASELINE_PAIR_REQUIRED')
  period <- list(historical_average = NULL, percentile = NULL)
  if ('historical_average' %in% selected) {
    first <- if (all(present)) request[[keys[1]]] else profile$historical_average_default_start_year
    last <- if (all(present)) request[[keys[2]]] else profile$historical_average_default_end_year
    integer_scalar <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x == floor(x)
    if (!integer_scalar(first) || !integer_scalar(last)) fail('HISTORICAL_BASELINE_INTEGER_YEARS_REQUIRED')
    if (first < profile$source_start_year) fail('HISTORICAL_BASELINE_OUTSIDE_SOURCE_SUPPORT')
    if (first > last) fail('HISTORICAL_BASELINE_REVERSED')
    target_year <- as.integer(substr(request$target_date, 1, 4))
    if (last >= target_year) fail('HISTORICAL_BASELINE_NOT_PRIOR_TO_TARGET')
    n <- last - first + 1L
    if (n < profile$historical_average_minimum_year_count) fail('HISTORICAL_BASELINE_TOO_SHORT')
    period$historical_average <- list(start_year = as.integer(first), end_year = as.integer(last),
      year_count = as.integer(n), years = as.list(seq.int(as.integer(first), as.integer(last))),
      default_used = !all(present), interpretation = 'Selected-period same-calendar-date reference average; scientific approval pending')
  }
  if ('percentile' %in% selected) {
    period$percentile <- list(start_year = profile$baseline_start_year, end_year = profile$baseline_end_year,
      years = as.list(seq.int(profile$baseline_start_year, profile$baseline_end_year)),
      window_half_width_days = profile$window_half_width_days,
      interpretation = 'Unchanged percentile reference; independent of historical-average input')
  }
  period
}
