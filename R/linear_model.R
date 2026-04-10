#' Linear Population Growth Model
#'
#' Projects population using a linear (arithmetic) growth model fitted on
#' two census observations. The annual absolute increment is held constant
#' across the projection horizon.
#'
#' The model follows:
#' \deqn{P(t) = P_0 + b \cdot (t - t_0)}
#' where \eqn{b = (P_2 - P_1) / (t_2 - t_1)}.
#'
#' @param pop1 Numeric. Population at the first census date.
#' @param pop2 Numeric. Population at the second census date.
#' @param year1 Numeric. Year of the first census (reference).
#' @param year2 Numeric. Year of the second census (reference).
#' @param target_years Numeric vector. Target years for projection.
#'
#' @return A data frame with columns \code{year}, \code{population},
#'   and \code{model} (\code{"Linear"}).
#'
#' @examples
#' result <- linear_model(
#'   pop1         = 3405813,
#'   pop2         = 4351516,
#'   year1        = 2010,
#'   year2        = 2023,
#'   target_years = 2023:2038
#' )
#' head(result)
#'
#' @export
linear_model <- function(pop1, pop2, year1, year2, target_years) {

  # --- input validation -------------------------------------------------------
  if (!is.numeric(c(pop1, pop2, year1, year2))) {
    stop("All population and year arguments must be numeric.")
  }
  if (year2 <= year1) {
    stop("`year2` must be greater than `year1`.")
  }

  # Annual absolute increment
  b <- (pop2 - pop1) / (year2 - year1)

  proj <- data.frame(
    year       = target_years,
    population = pop2 + b * (target_years - year2),
    model      = "Linear",
    stringsAsFactors = FALSE
  )

  return(proj)
}
