#' Constant Share Method
#'
#' Distributes the projected population of a larger area to smaller sub-areas
#' by keeping each sub-area's share of the total population constant at its
#' last observed value. Shares are computed directly from \code{sub_pop}
#' (i.e., \eqn{s_i = P_i / \sum P_i}); no external reference total is needed.
#'
#' \deqn{P_{i,t} = s_i \times P_{T,t}, \quad s_i = \frac{P_{i,0}}{\sum_j P_{j,0}}}
#'
#' @param sub_pop Numeric vector. Sub-area populations at the reference year.
#'   Shares are computed as \code{sub_pop / sum(sub_pop)}.
#' @param major_pop_proj Numeric vector. Projected major-area populations for
#'   each target year (same length as \code{target_years}).
#' @param target_years Numeric vector. Target projection years.
#' @param sub_names Character vector. Names/IDs for sub-areas (optional;
#'   defaults to \code{"Area_1"}, \code{"Area_2"}, …).
#' @param round_result Logical. If \code{TRUE} (default), rounds to integers
#'   and applies a Hamilton raking correction so sub-area totals exactly equal
#'   the major-area projection.
#'
#' @return A data frame with columns \code{year}, \code{area},
#'   \code{population}, and \code{model} (\code{"ConstantShare"}).
#'
#' @examples
#' result <- constant_share(
#'   sub_pop        = c(40, 35, 25),
#'   major_pop_proj = c(102, 104, 106),
#'   target_years   = 2023:2025,
#'   sub_names      = c("A", "B", "C")
#' )
#' # Verify totals equal major projection
#' stopifnot(all(tapply(result$population, result$year, sum) == c(102, 104, 106)))
#'
#' @export
constant_share <- function(sub_pop,
                            major_pop_proj,
                            target_years,
                            sub_names    = NULL,
                            round_result = TRUE) {

  # --- input validation -------------------------------------------------------
  if (!is.numeric(sub_pop) || any(!is.finite(sub_pop)) || any(sub_pop < 0))
    stop("`sub_pop` must be a finite non-negative numeric vector.")
  if (sum(sub_pop) == 0)
    stop("`sub_pop` sums to zero; shares cannot be computed.")
  if (length(major_pop_proj) != length(target_years))
    stop("`major_pop_proj` and `target_years` must have the same length.")

  if (is.null(sub_names))
    sub_names <- paste0("Area_", seq_along(sub_pop))
  if (length(sub_names) != length(sub_pop))
    stop("`sub_names` must have the same length as `sub_pop`.")

  # Shares derived solely from sub_pop (no external reference needed)
  shares <- sub_pop / sum(sub_pop)

  result_list <- vector("list", length(target_years))
  for (i in seq_along(target_years)) {
    raw <- shares * major_pop_proj[i]
    if (round_result)
      raw <- .rake_round(raw, major_pop_proj[i])
    result_list[[i]] <- data.frame(
      year             = target_years[i],
      area             = sub_names,
      population       = raw,
      model            = "ConstantShare",
      stringsAsFactors = FALSE
    )
  }

  return(do.call(rbind, result_list))
}


#' Share of Growth Method
#'
#' Distributes the projected population growth of a larger area to sub-areas
#' proportionally to each sub-area's share of the observed inter-censal growth.
#'
#' \deqn{P_{i,t} = P_{i,2} + g_i \times (P_{T,t} - P_{T,2})}
#' where \eqn{g_i = (P_{i,2} - P_{i,1}) / (P_{T,2} - P_{T,1})} is the
#' sub-area's share of total growth between the two census periods.
#'
#' @param sub_pop1 Numeric vector. Sub-area populations at the first census.
#' @param sub_pop2 Numeric vector. Sub-area populations at the second census.
#' @param major_pop_proj Numeric vector. Projected major-area populations for
#'   each target year.
#' @param target_years Numeric vector. Target projection years.
#' @param sub_names Character vector. Names/IDs for sub-areas (optional).
#' @param round_result Logical. Round to integers with Hamilton raking
#'   (default \code{TRUE}).
#'
#' @return A data frame with columns \code{year}, \code{area},
#'   \code{population}, and \code{model} (\code{"ShareOfGrowth"}).
#'
#' @examples
#' result <- share_of_growth(
#'   sub_pop1       = c(38, 32, 20),
#'   sub_pop2       = c(40, 35, 25),
#'   major_pop_proj = c(102, 104, 106),
#'   target_years   = 2024:2026,
#'   sub_names      = c("A", "B", "C")
#' )
#'
#' @export
share_of_growth <- function(sub_pop1,
                             sub_pop2,
                             major_pop_proj,
                             target_years,
                             sub_names    = NULL,
                             round_result = TRUE) {

  # --- input validation -------------------------------------------------------
  if (length(sub_pop1) != length(sub_pop2))
    stop("`sub_pop1` and `sub_pop2` must have the same length.")
  if (length(major_pop_proj) != length(target_years))
    stop("`major_pop_proj` and `target_years` must have the same length.")

  if (is.null(sub_names))
    sub_names <- paste0("Area_", seq_along(sub_pop1))
  if (length(sub_names) != length(sub_pop1))
    stop("`sub_names` must have the same length as `sub_pop1`.")

  # Major-area totals derived from sub-area sums
  major_pop1  <- sum(sub_pop1)
  major_pop2  <- sum(sub_pop2)
  delta_major <- major_pop2 - major_pop1

  if (delta_major == 0)
    stop(paste("Total inter-censal growth is zero;",
               "the share-of-growth method is undefined."))

  growth_shares <- (sub_pop2 - sub_pop1) / delta_major

  result_list <- vector("list", length(target_years))
  for (i in seq_along(target_years)) {
    delta_proj <- major_pop_proj[i] - major_pop2
    raw        <- sub_pop2 + growth_shares * delta_proj
    if (round_result)
      raw <- .rake_round(raw, major_pop_proj[i])
    result_list[[i]] <- data.frame(
      year             = target_years[i],
      area             = sub_names,
      population       = raw,
      model            = "ShareOfGrowth",
      stringsAsFactors = FALSE
    )
  }

  return(do.call(rbind, result_list))
}


# =============================================================================
# Internal helpers (shared by share_of_growth.R and methods_application.R)
# =============================================================================

# Hamilton (largest-remainder) integer rounding that preserves a target sum.
#
# Handles edge cases:
#   - non-finite values in x are set to 0 before flooring
#   - deficit can be 0 (no adjustment needed)
#   - deficit is coerced to integer to avoid NA in seq_len()
#
# @param x      Numeric vector of (possibly non-integer) values.
# @param target Numeric scalar. Required integer sum after rounding.
# @return Integer vector of the same length as x, summing to round(target).
#' @noRd
.rake_round <- function(x, target) {

  # Use double throughout to avoid 32-bit integer overflow when populations
  # are large or when correction factors amplify integer values.
  target <- round(as.numeric(target))
  x      <- as.numeric(x)

  # Replace any non-finite values with 0 so floor() and order() work safely
  x[!is.finite(x)] <- 0

  floored <- floor(x)
  deficit <- target - sum(floored)

  # deficit must be finite and positive for seq_len() to work
  if (!is.finite(deficit) || deficit <= 0)
    return(as.integer(floored))

  n_adjust <- min(as.integer(round(deficit)), length(floored))
  if (n_adjust > 0L) {
    idx <- order(x - floored, decreasing = TRUE)
    floored[idx[seq_len(n_adjust)]] <- floored[idx[seq_len(n_adjust)]] + 1
  }

  return(as.integer(floored))
}
