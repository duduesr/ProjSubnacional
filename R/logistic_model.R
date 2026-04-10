#' Logistic Population Growth Model
#'
#' Projects population using the logistic (S-curve) growth model, which
#' assumes population growth slows as it approaches a carrying capacity
#' (upper asymptote \eqn{K}). An optional lower asymptote \eqn{A} can be
#' specified for the generalised form.
#'
#' The standard logistic equation used is:
#' \deqn{P(t) = \frac{K}{1 + \left(\frac{K}{P_0} - 1\right) e^{-r(t - t_0)}}}
#'
#' The carrying capacity \eqn{K} can be supplied directly or calculated as
#' a multiple of the last observed population.
#'
#' @param pop1 Numeric. Population at the first census date.
#' @param pop2 Numeric. Population at the second census date.
#' @param year1 Numeric. Year of the first census.
#' @param year2 Numeric. Year of the second census.
#' @param target_years Numeric vector. Target years for projection.
#' @param k_factor Numeric. Multiplier applied to \code{pop2} to derive the
#'   carrying capacity \eqn{K} when \code{k_value} is \code{NULL}.
#'   Default is \code{2} (i.e., \eqn{K = 2 \times P_2}).
#' @param k_value Numeric or \code{NULL}. Explicit carrying capacity. When
#'   supplied, \code{k_factor} is ignored.
#' @param lower Numeric. Lower asymptote (default \code{0}). Use a positive
#'   value for populations that will never fall below a minimum threshold.
#'
#' @return A data frame with columns \code{year}, \code{population},
#'   and \code{model} (e.g., \code{"Logistic_k2"}).
#'
#' @examples
#' # Default: K = 2 * pop2
#' result <- logistic_model(
#'   pop1         = 3405813,
#'   pop2         = 4351516,
#'   year1        = 2010,
#'   year2        = 2023,
#'   target_years = 2023:2038,
#'   k_factor     = 2
#' )
#' head(result)
#'
#' # Custom K
#' result2 <- logistic_model(
#'   pop1         = 3405813,
#'   pop2         = 4351516,
#'   year1        = 2010,
#'   year2        = 2023,
#'   target_years = 2023:2038,
#'   k_value      = 10000000
#' )
#'
#' @export
logistic_model <- function(pop1,
                            pop2,
                            year1,
                            year2,
                            target_years,
                            k_factor = 2,
                            k_value  = NULL,
                            lower    = 0) {

  # --- input validation -------------------------------------------------------
  if (!is.numeric(c(pop1, pop2, year1, year2))) {
    stop("Population and year arguments must be numeric.")
  }
  if (year2 <= year1) stop("`year2` must be greater than `year1`.")
  if (pop1 <= 0 || pop2 <= 0) stop("Populations must be positive.")

  # --- carrying capacity ------------------------------------------------------
  K <- if (!is.null(k_value)) k_value else k_factor * pop2

  if (K <= pop2) {
    stop(paste0(
      "Carrying capacity K (", round(K), ") must be greater than pop2 (",
      round(pop2), ")."
    ))
  }

  # --- fit intrinsic growth rate r using the two census points ----------------
  # Derived from the logistic solution evaluated at t = year1 and year2
  t_interval <- year2 - year1

  # Standardised populations relative to K and lower bound
  p1_std <- (pop1 - lower) / (K - lower)
  p2_std <- (pop2 - lower) / (K - lower)

  if (p1_std <= 0 || p1_std >= 1 || p2_std <= 0 || p2_std >= 1) {
    stop("Standardised populations must be in (0, 1). Adjust K or lower.")
  }

  r <- (1 / t_interval) * log((p2_std / (1 - p2_std)) / (p1_std / (1 - p1_std)))

  # --- project ----------------------------------------------------------------
  # Using year2 as origin
  p2_std_val <- (pop2 - lower) / (K - lower)
  t_proj <- target_years - year2

  pop_proj <- lower + (K - lower) / (1 + ((1 - p2_std_val) / p2_std_val) * exp(-r * t_proj))

  # Build model label
  label <- if (!is.null(k_value)) {
    paste0("Logistic_K", formatC(k_value, format = "fg", big.mark = ""))
  } else {
    paste0("Logistic_k", k_factor)
  }

  proj <- data.frame(
    year       = target_years,
    population = pop_proj,
    model      = label,
    stringsAsFactors = FALSE
  )

  return(proj)
}
