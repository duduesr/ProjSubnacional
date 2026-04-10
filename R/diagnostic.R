#' Diagnostic Analysis of Projection Results
#'
#' Computes a set of descriptive and comparative statistics for one or more
#' subnational projection scenarios. For each method, it reports:
#' total projected population per year, annual growth rates, absolute and
#' relative differences between methods, and a concordance summary.
#'
#' @param proj_data Data frame. Output of \code{\link{methods_application}} or
#'   any data frame with columns \code{year}, \code{area}, \code{population},
#'   and \code{model}.
#' @param census_pop2 Named numeric vector (optional). Observed census
#'   populations by area for the base year (\code{year2}). When supplied,
#'   back-projections are validated against the census.
#' @param base_year Numeric. The base year for comparison (default: minimum
#'   year in \code{proj_data}).
#' @param verbose Logical. Print a summary table to the console
#'   (default \code{FALSE}).
#'
#' @return A list with three elements:
#'   \describe{
#'     \item{\code{totals}}{Data frame: total projected population by
#'       \code{year} and \code{model}.}
#'     \item{\code{growth_rates}}{Data frame: annual growth rates
#'       (\%) by model.}
#'     \item{\code{summary}}{Data frame: min, mean, max projected population
#'       across models for each year.}
#'   }
#'
#' @examples
#' \dontrun{
#' diag <- diagnostic(results, base_year = 2023, verbose = TRUE)
#' diag$totals
#' }
#'
#' @importFrom dplyr group_by summarise arrange mutate n lag
#' @importFrom dplyr ungroup left_join filter
#' @export
diagnostic <- function(proj_data,
                        census_pop2 = NULL,
                        base_year   = NULL,
                        verbose     = FALSE) {

  # --- input checks -----------------------------------------------------------
  required <- c("year", "area", "population", "model")
  miss <- setdiff(required, names(proj_data))
  if (length(miss) > 0) {
    stop(paste("proj_data missing columns:", paste(miss, collapse = ", ")))
  }

  if (is.null(base_year)) base_year <- min(proj_data$year)

  # --- totals per year per model ----------------------------------------------
  totals <- proj_data |>
    dplyr::group_by(year, model) |>
    dplyr::summarise(total_pop = sum(population), .groups = "drop") |>
    dplyr::arrange(model, year)

  # --- annual growth rates ----------------------------------------------------
  growth_rates <- totals |>
    dplyr::group_by(model) |>
    dplyr::arrange(year) |>
    dplyr::mutate(
      growth_rate_pct = 100 * (total_pop / dplyr::lag(total_pop) - 1)
    ) |>
    dplyr::ungroup()

  # --- cross-model summary per year -------------------------------------------
  summary_df <- totals |>
    dplyr::group_by(year) |>
    dplyr::summarise(
      min_pop  = min(total_pop),
      mean_pop = mean(total_pop),
      max_pop  = max(total_pop),
      range    = max(total_pop) - min(total_pop),
      .groups  = "drop"
    )

  # --- optional: validate base year against census ----------------------------
  validation <- NULL
  if (!is.null(census_pop2)) {
    base_proj <- proj_data[proj_data$year == base_year, ]
    base_proj$census <- census_pop2[base_proj$area]
    base_proj <- base_proj[!is.na(base_proj$census), ]
    if (nrow(base_proj) > 0) {
      base_proj$abs_error <- abs(base_proj$population - base_proj$census)
      base_proj$pct_error <- 100 * base_proj$abs_error / base_proj$census
      validation <- base_proj[, c("area", "model", "population", "census",
                                   "abs_error", "pct_error")]
    }
  }

  if (verbose) {
    cat("=== Subnational Projection Diagnostic ===\n\n")
    cat("-- Total population by year and model --\n")
    print(totals)
    cat("\n-- Cross-model summary --\n")
    print(summary_df)
    if (!is.null(validation)) {
      cat("\n-- Base-year validation vs census --\n")
      print(validation)
    }
  }

  out <- list(
    totals       = totals,
    growth_rates = growth_rates,
    summary      = summary_df
  )
  if (!is.null(validation)) out$validation <- validation

  return(out)
}
