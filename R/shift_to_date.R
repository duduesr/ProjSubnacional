#' Shift Census Populations to a Reference Day Within Each Census Year
#'
#' Aligns census populations collected on different calendar dates to a common
#' reference day within each census year (e.g., January 1st), using the
#' inter-censal exponential growth rate.  The result is a pair of populations
#' suitable for direct use as \code{pop1}/\code{pop2} in
#' \code{\link{exponential_model}} and \code{\link{methods_application}}.
#'
#' @section Method:
#' \enumerate{
#'   \item Estimate the preliminary growth rate \eqn{r} from the exact raw
#'     census dates using \eqn{r = \ln(P_2/P_1) / (t_2 - t_1)}, where
#'     \eqn{t} is the decimal year of each census date.
#'   \item Shift \code{pop1} to the reference day of \code{year(date1)}:
#'     \deqn{P_1^* = P_1 \cdot e^{r \cdot (\text{ref}_1 - t_1)}}
#'   \item Shift \code{pop2} to the reference day of \code{year(date2)}:
#'     \deqn{P_2^* = P_2 \cdot e^{r \cdot (\text{ref}_2 - t_2)}}
#'   \item Recompute the growth rate from the aligned populations and the
#'     integer-year interval: \eqn{r^* = \ln(P_2^*/P_1^*) / (\text{year2} -
#'     \text{year1})}.
#' }
#'
#' @param pop1 Numeric. Population at the first census date.
#' @param pop2 Numeric. Population at the second census date.
#' @param date1 Character or Date. Exact date of the first census
#'   (format \code{"YYYY-MM-DD"}).
#' @param date2 Character or Date. Exact date of the second census
#'   (format \code{"YYYY-MM-DD"}).
#' @param ref_day Character. Reference day within each census year expressed
#'   as \code{"MM/DD"}.  Default \code{"01/01"} (January 1st).  Examples:
#'   \code{"07/01"} (mid-year), \code{"06/15"}.
#'
#' @return A named list with:
#' \describe{
#'   \item{\code{pop1_shifted}}{Numeric. \code{pop1} shifted to
#'     \code{ref_day} of \code{year(date1)}.}
#'   \item{\code{pop2_shifted}}{Numeric. \code{pop2} shifted to
#'     \code{ref_day} of \code{year(date2)}.}
#'   \item{\code{year1}}{Integer. \code{year(date1)} — use as \code{year1}
#'     in \code{\link{exponential_model}} and related functions.}
#'   \item{\code{year2}}{Integer. \code{year(date2)}.}
#'   \item{\code{growth_rate_raw}}{Numeric. Growth rate estimated from the
#'     exact (unshifted) census dates.}
#'   \item{\code{growth_rate_shifted}}{Numeric. Growth rate recomputed after
#'     alignment, over the integer-year interval.}
#'   \item{\code{ref_day}}{Character. The \code{ref_day} used.}
#' }
#'
#' @examples
#' # Shift 2010 and 2023 Panama census to January 1st
#' shifted <- shift_to_date(
#'   pop1  = 3405813,
#'   pop2  = 4351516,
#'   date1 = "2010-05-16",
#'   date2 = "2023-01-01"
#' )
#' shifted$pop1_shifted   # 2010-01-01 equivalent
#' shifted$pop2_shifted   # 2023-01-01 equivalent (unchanged)
#'
#' # Then use in exponential_model or methods_application
#' result <- exponential_model(
#'   pop1         = shifted$pop1_shifted,
#'   pop2         = shifted$pop2_shifted,
#'   year1        = shifted$year1,
#'   year2        = shifted$year2,
#'   target_years = 2023:2035
#' )
#'
#' # Shift to mid-year (July 1st)
#' shifted_jul <- shift_to_date(
#'   pop1    = 3405813,
#'   pop2    = 4351516,
#'   date1   = "2010-05-16",
#'   date2   = "2023-01-01",
#'   ref_day = "07/01"
#' )
#'
#' @importFrom lubridate as_date decimal_date year
#' @export
shift_to_date <- function(pop1,
                           pop2,
                           date1,
                           date2,
                           ref_day = "01/01") {

  # --- validation -------------------------------------------------------------
  if (!is.numeric(pop1) || !is.numeric(pop2))
    stop("`pop1` and `pop2` must be numeric.")
  if (pop1 <= 0 || pop2 <= 0)
    stop("`pop1` and `pop2` must be positive.")

  date1 <- lubridate::as_date(date1)
  date2 <- lubridate::as_date(date2)
  if (date2 <= date1)
    stop("`date2` must be later than `date1`.")

  if (!is.character(ref_day) || length(ref_day) != 1L)
    stop('`ref_day` must be a character string in "MM/DD" format.')
  if (!grepl("^\\d{2}/\\d{2}$", ref_day))
    stop('`ref_day` must be in "MM/DD" format, e.g. "01/01" or "07/01".')

  parts  <- strsplit(ref_day, "/")[[1L]]
  ref_mm <- parts[1L]
  ref_dd <- parts[2L]

  y1 <- lubridate::year(date1)
  y2 <- lubridate::year(date2)

  # --- preliminary growth rate from exact dates -------------------------------
  t_raw <- lubridate::decimal_date(date2) - lubridate::decimal_date(date1)
  if (t_raw <= 0)
    stop("Inter-censal interval is zero or negative.")
  r_raw <- log(pop2 / pop1) / t_raw

  # --- reference dates (ref_day within each census year) ----------------------
  ref1 <- lubridate::as_date(paste0(y1, "-", ref_mm, "-", ref_dd))
  ref2 <- lubridate::as_date(paste0(y2, "-", ref_mm, "-", ref_dd))

  # --- shift populations ------------------------------------------------------
  dt1          <- lubridate::decimal_date(ref1) - lubridate::decimal_date(date1)
  dt2          <- lubridate::decimal_date(ref2) - lubridate::decimal_date(date2)
  pop1_shifted <- pop1 * exp(r_raw * dt1)
  pop2_shifted <- pop2 * exp(r_raw * dt2)

  # --- recompute growth rate over aligned integer-year interval ---------------
  t_shifted <- y2 - y1
  if (t_shifted <= 0)
    stop("`date1` and `date2` must fall in different calendar years.")
  r_shifted <- log(pop2_shifted / pop1_shifted) / t_shifted

  list(
    pop1_shifted      = pop1_shifted,
    pop2_shifted      = pop2_shifted,
    year1             = y1,
    year2             = y2,
    growth_rate_raw   = r_raw,
    growth_rate_shifted = r_shifted,
    ref_day           = ref_day
  )
}
