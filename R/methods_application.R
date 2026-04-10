# =============================================================================
# methods_application.R
# =============================================================================
# Unified batch function applying all subnational projection methods.
#
# MULTI-POINT FITTING (n_points parameter)
# ─────────────────────────────────────────
# When sub_data contains a "history" column (a list-column where each element
# is a data frame with columns `year` and `population`), the function can use
# N historical census points to fit each model via regression, rather than
# just the last two observations.
#
# n_points = 2   → use the 2 most-recent observations only (original behaviour)
# n_points = Inf → use ALL available observations
# n_points = k   → use the k most-recent observations
#
# LOGISTIC ESTIMATION
# ────────────────────
# The logistic model uses the linear-transform (LT) method exclusively:
# standardise p to (0,1) within [lower, upper], then fit OLS on
# logit(p*) ~ year.  Works with 2+ census points; exact for 2 points.
# K (upper asymptote) is always fixed at upper × max(observed), ensuring
# demographically consistent growth without the instability that arises
# from jointly estimating K via NLS.
#
# INTERFACE
# ──────────
# sub_data must contain:
#   area      — area identifier
#   pop1      — population at year1 (always the second-to-last census)
#   pop2      — population at year2 (always the most-recent census)
#   history   — (optional) list-column; each element is a data frame
#               with columns `year` (integer) and `population` (numeric),
#               containing ALL available census observations for that area,
#               sorted chronologically.  pop1/pop2 may overlap with history.
# =============================================================================


# =============================================================================
# Internal helpers
# =============================================================================

# -----------------------------------------------------------------------------
# .select_points: select N census observations to bracket or extrapolate ref_year
#
# Two modes depending on where ref_year falls relative to the census series:
#
# INTERPOLATION mode  (ref_year <= max census year):
#   Guarantees that the selected points include at least one observation on
#   each side of ref_year (or as close as possible when ref_year is before
#   the first census or exactly on a census year).
#   Algorithm:
#     1. Find the immediately preceding census (last year <= ref_year).
#     2. Find the immediately following census (first year > ref_year).
#     3. These two anchor points are always included first.
#     4. The remaining (n_points - 2) slots are filled by the next-nearest
#        points, alternating outward from the two anchors.
#
# EXTRAPOLATION mode  (ref_year > max census year):
#   No future census exists.  Select the N most-recent observations so the
#   model is anchored to the most up-to-date data.
#
# @param hist_df  Data frame with columns `year` and `population`,
#                 sorted chronologically.
# @param n_points Positive integer or Inf.
# @param ref_year Numeric. The projection / interpolation year.
#
# @return Subset of hist_df (chronologically sorted) with n_points rows.
# -----------------------------------------------------------------------------
#' @noRd
.select_points <- function(hist_df, n_points, ref_year) {
  hist_df <- hist_df[order(hist_df$year), ]
  n       <- nrow(hist_df)
  if (is.infinite(n_points) || n_points >= n) return(hist_df)

  yrs <- hist_df$year

  # ---- EXTRAPOLATION: ref_year is beyond all available censuses ----
  if (ref_year > max(yrs)) {
    # Use the N most-recent observations
    keep <- seq(n - n_points + 1L, n)
    return(hist_df[keep, ])
  }

  # ---- INTERPOLATION: ref_year is within (or at the boundary of) the series ----

  # Index of the immediately preceding census (last year <= ref_year)
  before_idx <- which(yrs <= ref_year)
  before_idx <- if (length(before_idx) > 0L) max(before_idx) else NA_integer_

  # Index of the immediately following census (first year > ref_year)
  after_idx  <- which(yrs > ref_year)
  after_idx  <- if (length(after_idx)  > 0L) min(after_idx)  else NA_integer_

  # Anchor set: the two bracket points (or just one if ref_year is at/before
  # the first census or at/after the last)
  anchor <- na.omit(c(before_idx, after_idx))
  anchor <- unique(anchor)

  if (length(anchor) >= n_points) {
    # Already have enough anchors — take the n_points closest among them
    keep <- sort(anchor[seq_len(n_points)])
    return(hist_df[keep, ])
  }

  # Fill remaining slots with next-nearest points not already in anchor,
  # ordered by distance to ref_year
  remaining <- setdiff(seq_len(n), anchor)
  dist_rem  <- abs(yrs[remaining] - ref_year)
  extra     <- remaining[order(dist_rem)]
  n_extra   <- min(n_points - length(anchor), length(extra))
  keep      <- sort(c(anchor, extra[seq_len(n_extra)]))
  hist_df[keep, ]
}


# -----------------------------------------------------------------------------
# .fit_exponential: OLS on log(population) ~ year
# Returns r (rate) and the fitted value at year_ref.
# Uses coef() arithmetic — no predict(), avoids newdata name-mismatch issues.
# -----------------------------------------------------------------------------
#' @noRd
.fit_exponential <- function(years, pops, year_ref) {
  ok <- is.finite(pops) & pops > 0
  if (sum(ok) < 2L) return(NULL)
  y   <- as.numeric(years[ok])
  lp  <- log(as.numeric(pops[ok]))
  cf  <- stats::coef(stats::lm(lp ~ y))
  int <- cf[[1]]; r <- cf[[2]]
  p_ref <- exp(int + r * year_ref)
  list(r = r, p_ref = p_ref, year_ref = year_ref)
}


# -----------------------------------------------------------------------------
# .fit_linear_abs: OLS on population ~ year (absolute mode)
# Returns slope b and predicted value at year_ref.
# -----------------------------------------------------------------------------
#' @noRd
.fit_linear_abs <- function(years, pops, year_ref) {
  ok <- is.finite(pops)
  if (sum(ok) < 2L) return(NULL)
  y  <- as.numeric(years[ok])
  p  <- as.numeric(pops[ok])
  cf <- stats::coef(stats::lm(p ~ y))
  int <- cf[[1]]; b <- cf[[2]]
  p_ref <- int + b * year_ref
  list(b = b, p_ref = p_ref, year_ref = year_ref)
}


# -----------------------------------------------------------------------------
# .fit_linear_shr: OLS on share ~ year
# Returns slope b and predicted share at year_ref.
# -----------------------------------------------------------------------------
#' @noRd
.fit_linear_shr <- function(years, shares, year_ref) {
  ok <- is.finite(shares) & shares > 0
  if (sum(ok) < 2L) return(NULL)
  y  <- as.numeric(years[ok])
  s  <- as.numeric(shares[ok])
  cf <- stats::coef(stats::lm(s ~ y))
  int <- cf[[1]]; b <- cf[[2]]
  s_ref <- int + b * year_ref
  list(b = b, s_ref = s_ref, year_ref = year_ref)
}


# -----------------------------------------------------------------------------
# .fit_logistic_lt: linear-transform logistic method
#   Standardise p to (0,1) within [lower_abs, upper_abs],
#   then OLS on logit(p_s) ~ year.
# -----------------------------------------------------------------------------
#' @noRd
.fit_logistic_lt <- function(years, pops, year_ref, lower_abs, upper_abs) {
  range <- upper_abs - lower_abs
  if (!is.finite(range) || range <= 0) return(NULL)
  p_s <- (as.numeric(pops) - lower_abs) / range
  ok  <- is.finite(p_s) & p_s > 0 & p_s < 1
  if (sum(ok) < 2L) return(NULL)
  y         <- as.numeric(years[ok])
  logit_p   <- log(p_s[ok] / (1 - p_s[ok]))
  cf        <- stats::coef(stats::lm(logit_p ~ y))
  int <- cf[[1]]; r <- cf[[2]]
  logit_ref <- int + r * year_ref
  p_s_ref   <- 1 / (1 + exp(-logit_ref))
  p_ref     <- lower_abs + range * p_s_ref
  C         <- (1 / p_s_ref) - 1
  list(r = r, C = C, p_ref = p_ref, year_ref = year_ref,
       lower_abs = lower_abs, upper_abs = upper_abs, range = range,
       method = "linear_transform")
}


# -----------------------------------------------------------------------------
# .project_logistic_fit: project from a fitted logistic parameter set
# target_years may be a scalar (single year) or a numeric vector.
# -----------------------------------------------------------------------------
#' @noRd
.project_logistic_fit <- function(fit, target_years) {
  if (is.null(fit)) return(rep(NA_real_, length(target_years)))
  t_proj <- target_years - fit$year_ref
  fit$lower_abs + fit$range / (1 + fit$C * exp(-fit$r * t_proj))
}


# -----------------------------------------------------------------------------
# .linear_fallback: project linearly from two most-recent points
# -----------------------------------------------------------------------------
#' @noRd
.linear_fallback <- function(p1, p2, year1, year2, target_years) {
  b <- (p2 - p1) / (year2 - year1)
  p2 + b * (target_years - year2)
}


# -----------------------------------------------------------------------------
# .rake_round  (Hamilton largest-remainder integer rounding)
# Uses double arithmetic throughout to prevent 32-bit integer overflow
# when population values are large or correction factors amplify them.
# -----------------------------------------------------------------------------
#' @noRd
.rake_round <- function(x, target) {
  target  <- round(as.numeric(target))   # double — no 32-bit overflow risk
  x       <- as.numeric(x)              # ensure double arithmetic
  x[!is.finite(x)] <- 0
  floored <- floor(x)
  deficit <- target - sum(floored)
  # Guard: deficit must be finite and positive before seq_len()
  if (!is.finite(deficit) || deficit <= 0)
    return(as.integer(floored))
  n_adjust <- min(as.integer(round(deficit)), length(floored))
  if (n_adjust > 0L) {
    idx <- order(x - floored, decreasing = TRUE)
    floored[idx[seq_len(n_adjust)]] <- floored[idx[seq_len(n_adjust)]] + 1
  }
  as.integer(floored)
}


# -----------------------------------------------------------------------------
# .constrain_to_major: scale each column of raw_mat to major_vec total
# -----------------------------------------------------------------------------
#' @noRd
.constrain_to_major <- function(raw_mat, major_vec, round_result) {
  n_years <- length(major_vec)
  out     <- matrix(NA_real_, nrow = nrow(raw_mat), ncol = n_years)
  for (j in seq_len(n_years)) {
    col_sum <- sum(raw_mat[, j], na.rm = TRUE)
    if (!is.finite(col_sum) || col_sum == 0) {
      out[, j] <- 0L
    } else {
      scaled   <- raw_mat[, j] / col_sum * major_vec[j]
      out[, j] <- if (round_result) .rake_round(scaled, major_vec[j]) else scaled
    }
  }
  return(out)
}


# =============================================================================
# Main exported function
# =============================================================================

#' Apply All Subnational Projection Methods
#'
#' Unified interface applying the complete set of subnational projection
#' methods to a set of sub-areas, with results constrained so sub-area totals
#' match the supplied major-area projections in every year.
#'
#' @section Multi-point fitting:
#' When \code{sub_data} contains a \code{history} list-column (each element a
#' data frame with columns \code{year} and \code{population} for all available
#' census points), the \code{n_points} argument controls how many of those
#' observations are used to calibrate each model:
#' \describe{
#'   \item{\code{n_points = 2} (default)}{Uses only the two most-recent
#'     observations (\code{pop1}/\code{pop2}).  Reproduces the original
#'     two-point behaviour.}
#'   \item{\code{n_points = k}}{Uses the \emph{k} most-recent census points
#'     for regression fitting.}
#'   \item{\code{n_points = Inf}}{Uses all available historical observations.}
#' }
#' When \code{history} is absent (or \code{n_points = 2}) the function falls
#' back to \code{pop1}/\code{pop2} exactly as before.
#'
#' @section Methods:
#' \describe{
#'   \item{\strong{Exponential}}{Log-linear OLS (\code{log(pop) ~ year}) when
#'     \eqn{n \geq 3}; exact two-point formula when \eqn{n = 2}.}
#'   \item{\strong{Linear_abs}}{OLS (\code{pop ~ year}); absolute populations.}
#'   \item{\strong{Linear_shr}}{OLS on population share (\code{share ~ year});
#'     back-transformed via major-area projection.}
#'   \item{\strong{ShareOfGrowth}}{Two most-recent points only (by definition).}
#'   \item{\strong{Logistic_abs / Logistic_shr}}{Logistic curve fitted via the
#'     linear-transform (LT) method: populations (or shares) are standardised
#'     to \eqn{(0,1)} within the supplied bounds, the logit is taken, and OLS
#'     is fitted on \eqn{\text{logit}(p^*) \sim \text{year}}.  The upper
#'     asymptote \eqn{K} is always fixed at \eqn{\text{upper} \times
#'     \max(P_{\text{obs}})}, ensuring demographically consistent growth
#'     without the instability that arises from jointly estimating \eqn{K}.
#'     Falls back to linear when observations fall outside the logistic window.}
#' }
#'
#' @param sub_data Data frame. Required columns: \code{area}, \code{pop1},
#'   \code{pop2}.  Optional: \code{history} (list-column; each element a data
#'   frame with columns \code{year} and \code{population}).
#' @param major_proj Data frame with columns \code{year}, \code{population}.
#' @param year1 Numeric. Second-to-last census year (after Jan-1 shift).
#' @param year2 Numeric. Most-recent census year (after Jan-1 shift).
#' @param target_years Numeric vector. Projection years (intersected with
#'   \code{major_proj$year}).
#' @param n_points Positive integer or \code{Inf}. Number of most-recent
#'   census observations to use for model fitting.  \code{2} (default) uses
#'   only \code{pop1}/\code{pop2}.  Requires \code{history} column when
#'   \code{n_points > 2}.
#' @param logistic_bounds List of named lists each with \code{lower},
#'   \code{upper}, \code{bound_type} (\code{"absolute"} or \code{"share"}).
#'   The asymptotes are computed from the observed values actually used in
#'   estimation (the \code{n_points} most-recent census observations):
#'   \deqn{L_i = \text{lower} \times \min(P_{i,1}, \ldots, P_{i,n})}
#'   \deqn{U_i = \text{upper} \times \max(P_{i,1}, \ldots, P_{i,n})}
#'   This anchors the lower asymptote to the historical minimum and the
#'   upper asymptote to the historical maximum of the series used, making
#'   the bounds data-adaptive and invariant to which single census year is
#'   chosen as reference.  For \code{bound_type = "share"} the same rule
#'   applies to the population share series.
#' @param include_exponential Logical. Include Exponential method (default
#'   \code{TRUE}).
#' @param include_linear Logical. Include \code{Linear_abs} and
#'   \code{Linear_shr} (default \code{TRUE}).
#' @param include_share_of_growth Logical. Include ShareOfGrowth (default
#'   \code{TRUE}).
#' @param constrain_to_major Logical. If \code{TRUE} (default), each method's
#'   raw sub-area projections are scaled so their sum equals the major-area
#'   projection in every target year, followed by Hamilton raking when
#'   \code{round_result = TRUE}.  If \code{FALSE}, raw model outputs are
#'   returned without any scaling — sub-area totals will generally differ from
#'   \code{major_proj}.  Setting \code{FALSE} is useful when you want to
#'   inspect the unconstrained model trajectories or when no reliable
#'   major-area constraint exists.
#' @param round_result Logical. Round to integers with Hamilton raking so
#'   sub-area totals exactly equal the major-area projection (default
#'   \code{TRUE}). Ignored when \code{constrain_to_major = FALSE}.
#'
#' @return A data frame with columns \code{year}, \code{area},
#'   \code{population}, \code{model}.
#'
#' @examples
#' \dontrun{
#' # Two-point (original behaviour)
#' results <- methods_application(
#'   sub_data     = sub,
#'   major_proj   = major,
#'   year1        = 2010,
#'   year2        = 2022,
#'   target_years = 2022:2037
#' )
#'
#' # Multi-point: use all 5 census years
#' sub_hist <- sub |>
#'   dplyr::mutate(history = lapply(area, function(a) {
#'     data.frame(
#'       year       = c(1980L, 1991L, 2000L, 2010L, 2022L),
#'       population = c(p80[a], p91[a], p00[a], p10[a], p22[a])
#'     )
#'   }))
#'
#' results_mp <- methods_application(
#'   sub_data     = sub_hist,
#'   major_proj   = major,
#'   year1        = 2010,
#'   year2        = 2022,
#'   target_years = 2022:2037,
#'   n_points     = Inf
#' )
#' }
#'
#' @seealso [constant_share()], [share_of_growth()], [diagnostic()]
#' @export
methods_application <- function(
    sub_data,
    major_proj,
    year1,
    year2,
    target_years,
    n_points               = 2,
    logistic_bounds        = list(
      list(lower = 0.9, upper = 1.1, bound_type = "absolute"),
      list(lower = 0.8, upper = 1.2, bound_type = "absolute"),
      list(lower = 0.7, upper = 1.3, bound_type = "absolute"),
      list(lower = 0.9, upper = 1.1, bound_type = "share"),
      list(lower = 0.8, upper = 1.2, bound_type = "share"),
      list(lower = 0.7, upper = 1.3, bound_type = "share")
    ),
    include_exponential    = TRUE,
    include_linear         = TRUE,
    include_share_of_growth = TRUE,
    constrain_to_major     = TRUE,
    round_result           = TRUE) {

  # ---------------------------------------------------------------------------
  # 1.  Input validation
  # ---------------------------------------------------------------------------
  miss_sub   <- setdiff(c("area","pop1","pop2"), names(sub_data))
  miss_major <- setdiff(c("year","population"),  names(major_proj))

  if (length(miss_sub)   > 0)
    stop(paste("sub_data is missing columns:", paste(miss_sub, collapse = ", ")))
  if (length(miss_major) > 0)
    stop(paste("major_proj is missing columns:", paste(miss_major, collapse = ", ")))
  if (!is.numeric(n_points) || length(n_points) != 1 || n_points < 2)
    stop("`n_points` must be a single number >= 2 (use Inf for all points).")
  if (!is.list(logistic_bounds) || length(logistic_bounds) == 0)
    stop("`logistic_bounds` must be a non-empty list.")
  for (b in logistic_bounds) {
    if (!all(c("lower","upper","bound_type") %in% names(b)))
      stop("Each logistic_bounds element needs: lower, upper, bound_type.")
    if (!b$bound_type %in% c("absolute","share"))
      stop('bound_type must be "absolute" or "share".')
    if (b$upper <= b$lower)
      stop(sprintf("upper (%.4g) must exceed lower (%.4g).", b$upper, b$lower))
  }

  if (!is.logical(constrain_to_major) || length(constrain_to_major) != 1L)
    stop("`constrain_to_major` must be TRUE or FALSE.")
  if (!is.logical(round_result) || length(round_result) != 1L)
    stop("`round_result` must be TRUE or FALSE.")

  sub_data   <- as.data.frame(sub_data, stringsAsFactors = FALSE)
  major_proj <- as.data.frame(major_proj)

  has_history <- "history" %in% names(sub_data)

  # ---------------------------------------------------------------------------
  # 2.  Align target_years to major_proj
  # ---------------------------------------------------------------------------
  major_proj   <- major_proj[major_proj$year %in% target_years, ]
  major_proj   <- major_proj[order(major_proj$year), ]
  target_years <- major_proj$year

  if (length(target_years) == 0)
    stop("No overlap between `target_years` and `major_proj$year`.")

  n_years   <- length(target_years)
  n_areas   <- nrow(sub_data)
  major_vec <- major_proj$population

  # Base two-point values (always available)
  pop1    <- sub_data$pop1
  pop2    <- sub_data$pop2
  tot1    <- sum(pop1)
  tot2    <- sum(pop2)
  shares1 <- pop1 / tot1
  shares2 <- pop2 / tot2
  t_int   <- year2 - year1

  # ---------------------------------------------------------------------------
  # 3.  Build per-area FULL history data frames
  # ---------------------------------------------------------------------------
  # Store the complete available history for each area.
  # Point selection (nearest N to each target year) happens inside the
  # fitting loops, so each projection year uses the most appropriate census
  # observations — enabling true interpolation when the target year falls
  # between two census dates.
  area_hist_full <- vector("list", n_areas)   # full absolute history

  for (i in seq_len(n_areas)) {
    if (has_history && !is.null(sub_data$history[[i]])) {
      h <- as.data.frame(sub_data$history[[i]])
      h <- h[order(h$year), ]
      # Ensure pop1/pop2 are always represented
      extras <- data.frame(year       = c(year1, year2),
                           population = c(pop1[i], pop2[i]))
      h <- unique(rbind(h[, c("year","population")], extras))
      h <- h[order(h$year), ]
    } else {
      # No history provided: two-point only
      h <- data.frame(year       = c(year1, year2),
                      population = c(pop1[i], pop2[i]))
    }
    area_hist_full[[i]] <- h
  }

  # Helper: for area i and projection year t, return the n_points nearest
  # census observations (absolute populations).
  .hist_abs <- function(i, ref_year) {
    .select_points(area_hist_full[[i]], n_points, ref_year)
  }

  # Helper: for area i and projection year t, return share history.
  # Shares are computed on-the-fly from the selected subset so that the
  # cross-area denominator is consistent with the same census years.
  .hist_shr <- function(i, ref_year) {
    h_list <- lapply(seq_len(n_areas), function(k)
      .select_points(area_hist_full[[k]], n_points, ref_year))
    # Common years across all areas in this selection
    common_yrs <- Reduce(intersect,
                         lapply(h_list, function(hh) hh$year))
    if (length(common_yrs) == 0) {
      # Fallback: use all years from area i, share = pop / tot_at_year2
      hi <- h_list[[i]]
      hi$population <- hi$population / sum(pop2)
      return(hi)
    }
    # Total population across areas at each common year
    tot_by_yr <- vapply(common_yrs, function(yr) {
      vals <- vapply(h_list, function(hh) {
        v <- hh$population[hh$year == yr]
        if (length(v) == 1L && is.finite(v)) as.numeric(v) else NA_real_
      }, numeric(1))
      s <- sum(vals, na.rm = TRUE)
      if (s == 0) NA_real_ else s
    }, numeric(1))
    names(tot_by_yr) <- as.character(common_yrs)

    hi <- h_list[[i]]
    hi <- hi[hi$year %in% common_yrs, ]
    hi$population <- vapply(hi$year, function(yr) {
      tot <- tot_by_yr[as.character(yr)]
      if (is.finite(tot) && tot > 0)
        hi$population[hi$year == yr] / tot
      else NA_real_
    }, numeric(1))
    hi
  }

  results <- list()

  # Helper: append result — constrained or raw depending on constrain_to_major
  .append_result <- function(raw_mat, model_label) {
    if (constrain_to_major) {
      # Scale sub-area values to match major_proj total; optionally rake-round
      out_mat <- .constrain_to_major(raw_mat, major_vec, round_result)
    } else {
      # Return raw model output — no scaling, optional rounding only
      out_mat <- if (round_result)
        apply(raw_mat, 2, function(col) as.integer(round(col)))
      else
        raw_mat
    }
    for (j in seq_len(n_years)) {
      results[[length(results) + 1L]] <<- data.frame(
        year       = target_years[j],
        area       = sub_data$area,
        population = out_mat[, j],
        model      = model_label,
        stringsAsFactors = FALSE
      )
    }
  }

  n_pts_lbl <- if (n_points == 2 || !has_history) "2pt" else
               if (is.infinite(n_points)) "npt" else paste0(n_points, "pt")

  # ---------------------------------------------------------------------------
  # 4.  Exponential
  # ---------------------------------------------------------------------------
  if (include_exponential) {
    raw_mat <- matrix(0, nrow = n_areas, ncol = n_years)
    for (i in seq_len(n_areas)) {
      for (j in seq_len(n_years)) {
        ty <- target_years[j]
        h  <- .hist_abs(i, ty)
        if (nrow(h) < 2L) next
        fit <- .fit_exponential(h$year, h$population, year_ref = ty)
        if (is.null(fit)) {
          # fallback: two nearest points linear in log
          p1i <- pop1[i]; p2i <- pop2[i]
          if (p1i > 0 && p2i > 0) {
            r <- log(p2i / p1i) / t_int
            raw_mat[i, j] <- p2i * exp(r * (ty - year2))
          }
        } else {
          raw_mat[i, j] <- fit$p_ref * exp(fit$r * (ty - fit$year_ref))
        }
      }
    }
    .append_result(raw_mat, paste0("Exponential_", n_pts_lbl))
  }

  # ---------------------------------------------------------------------------
  # 5.  Linear — absolute and share modes
  # ---------------------------------------------------------------------------
  if (include_linear) {

    # 5a. Linear_abs: fit per target year using nearest n_points censuses
    raw_abs <- matrix(0, nrow = n_areas, ncol = n_years)
    for (i in seq_len(n_areas)) {
      for (j in seq_len(n_years)) {
        ty  <- target_years[j]
        h   <- .hist_abs(i, ty)
        if (nrow(h) < 2L) next
        fit <- .fit_linear_abs(h$year, h$population, year_ref = ty)
        if (is.null(fit)) next
        raw_abs[i, j] <- fit$p_ref + fit$b * (ty - fit$year_ref)
      }
    }
    .append_result(raw_abs, paste0("Linear_abs_", n_pts_lbl))

    # 5b. Linear_shr: fit on shares, per target year
    raw_shr <- matrix(0, nrow = n_areas, ncol = n_years)
    for (i in seq_len(n_areas)) {
      for (j in seq_len(n_years)) {
        ty  <- target_years[j]
        h   <- .hist_shr(i, ty)
        if (nrow(h) < 2L) next
        fit <- .fit_linear_shr(h$year, h$population, year_ref = ty)
        if (is.null(fit)) next
        raw_shr[i, j] <- fit$s_ref + fit$b * (ty - fit$year_ref)
      }
    }
    # Renormalise shares column-wise and back-transform to absolute
    raw_shr_abs <- matrix(0, nrow = n_areas, ncol = n_years)
    for (j in seq_len(n_years)) {
      s_sum <- sum(raw_shr[, j], na.rm = TRUE)
      if (is.finite(s_sum) && s_sum > 0)
        raw_shr_abs[, j] <- raw_shr[, j] / s_sum * major_vec[j]
    }
    .append_result(raw_shr_abs, paste0("Linear_shr_", n_pts_lbl))
  }

  # ---------------------------------------------------------------------------
  # 6.  Share of Growth  (always uses 2 most-recent points by definition)
  # ---------------------------------------------------------------------------
  if (include_share_of_growth) {
    delta_tot <- tot2 - tot1
    if (delta_tot == 0) {
      message("ShareOfGrowth skipped: total inter-censal growth is zero.")
    } else {
      g_shares <- (pop2 - pop1) / delta_tot
      raw_mat  <- matrix(0, nrow = n_areas, ncol = n_years)
      for (j in seq_len(n_years))
        raw_mat[, j] <- pop2 + g_shares * (major_vec[j] - tot2)
      .append_result(raw_mat, "ShareOfGrowth_2pt")
    }
  }

  # ---------------------------------------------------------------------------
  # 7.  Logistic variants (linear-transform method only)
  # ---------------------------------------------------------------------------
  for (b in logistic_bounds) {
    lo    <- b$lower
    hi    <- b$upper
    btype <- b$bound_type
    bound_lbl <- paste0("_L", lo, "_U", hi)

    label <- paste0("Logistic_",
                    if (btype == "absolute") "abs" else "shr",
                    bound_lbl, "_", n_pts_lbl)

    raw_mat <- matrix(0, nrow = n_areas, ncol = n_years)

    # ---- Absolute mode -------------------------------------------------------
    if (btype == "absolute") {
      for (i in seq_len(n_areas)) {
        for (j in seq_len(n_years)) {
          ty    <- target_years[j]
          h     <- .hist_abs(i, ty)
          p_obs <- as.numeric(h$population)
          p_obs <- p_obs[is.finite(p_obs) & p_obs > 0]
          if (length(p_obs) < 2L) next
          lo_abs <- lo * min(p_obs)
          hi_abs <- hi * max(p_obs)
          fit <- .fit_logistic_lt(h$year, h$population, ty, lo_abs, hi_abs)
          raw_mat[i, j] <- if (!is.null(fit))
            .project_logistic_fit(fit, ty)
          else
            .linear_fallback(pop1[i], pop2[i], year1, year2, ty)
        }
      }
      .append_result(raw_mat, label)

    # ---- Share mode ----------------------------------------------------------
    } else {
      share_mat <- matrix(0, nrow = n_areas, ncol = n_years)
      for (i in seq_len(n_areas)) {
        for (j in seq_len(n_years)) {
          ty    <- target_years[j]
          h     <- .hist_shr(i, ty)
          s_obs <- as.numeric(h$population)
          s_obs <- s_obs[is.finite(s_obs) & s_obs > 0]
          if (length(s_obs) < 2L) next
          lo_s <- lo * min(s_obs)
          hi_s <- hi * max(s_obs)
          fit <- .fit_logistic_lt(h$year, h$population, ty, lo_s, hi_s)
          share_mat[i, j] <- if (!is.null(fit))
            .project_logistic_fit(fit, ty)
          else
            shares2[i]
        }
      }
      for (j in seq_len(n_years)) {
        s_sum <- sum(share_mat[, j], na.rm = TRUE)
        if (is.finite(s_sum) && s_sum > 0)
          raw_mat[, j] <- share_mat[, j] / s_sum * major_vec[j]
      }
      .append_result(raw_mat, label)
    }
  }

  # ---------------------------------------------------------------------------
  # 8.  Combine and return
  # ---------------------------------------------------------------------------
  out           <- do.call(rbind, results)
  rownames(out) <- NULL
  return(out)
}
