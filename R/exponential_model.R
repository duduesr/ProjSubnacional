#' Exponential Population Growth Model
#'
#' Projects population using the exponential (geometric) growth model,
#' consistent with the interface of all other projection functions in this
#' package: census populations are supplied as \code{pop1}/\code{pop2} at
#' integer reference years \code{year1}/\code{year2}.
#'
#' The model follows the equation:
#' \deqn{P(t) = P_2 \cdot e^{r(t - \text{year2})}}
#' where the continuous annual growth rate is
#' \deqn{r = \frac{\ln(P_2 / P_1)}{\text{year2} - \text{year1}}}
#'
#' @param pop1 Numeric. Population at \code{year1}.
#' @param pop2 Numeric. Population at \code{year2} (projection base).
#' @param year1 Numeric. First census year (integer or decimal).
#' @param year2 Numeric. Second census year (projection base year).
#' @param target_years Numeric vector. Years for which projections are
#'   required.  If \code{NULL}, only the growth rate is returned.
#'
#' @return When \code{target_years} is supplied: a data frame with columns
#'   \code{year}, \code{population}, and \code{model} (\code{"Exponential"}).
#'
#'   When \code{target_years = NULL}: a named list with element
#'   \code{growth_rate}.
#'
#' @examples
#' result <- exponential_model(
#'   pop1         = 130000,
#'   pop2         = 162000,
#'   year1        = 2010,
#'   year2        = 2022,
#'   target_years = 2022:2035
#' )
#' head(result)
#'
#' @seealso [shift_to_date()] for temporal alignment of census populations
#'   before calling this function.
#' @export
exponential_model <- function(pop1,
                               pop2,
                               year1,
                               year2,
                               target_years = NULL) {

  if (!is.numeric(pop1) || !is.numeric(pop2))
    stop("`pop1` and `pop2` must be numeric.")
  if (pop1 <= 0 || pop2 <= 0)
    stop("`pop1` and `pop2` must be positive.")
  if (!is.numeric(year1) || !is.numeric(year2))
    stop("`year1` and `year2` must be numeric.")
  t_int <- year2 - year1
  if (t_int <= 0)
    stop("`year2` must be greater than `year1`.")

  r <- log(pop2 / pop1) / t_int

  if (is.null(target_years)) {
    message("No `target_years` supplied. Returning growth rate only.")
    return(list(growth_rate = r))
  }

  data.frame(
    year             = target_years,
    population       = pop2 * exp(r * (target_years - year2)),
    model            = "Exponential",
    stringsAsFactors = FALSE
  )
}
