#' Export Population Projections to Excel
#'
#' Exports subnational projection results to a formatted \code{.xlsx} workbook.
#' The workbook contains one sheet per projection method (wide format, years
#' as columns) plus a \strong{Summary} sheet comparing all methods at the
#' horizon year, and optionally an \strong{Accuracy} sheet with mean absolute
#' relative errors when census data are supplied.
#'
#' @section Sheet structure:
#' \describe{
#'   \item{\strong{Summary}}{One row per area. Columns: area identifier(s),
#'     then one column per method showing the population at the last
#'     \code{target_years} value.}
#'   \item{\strong{<method name>}}{One row per area, years as columns.
#'     One sheet per projection method.  Sheet names are truncated to 31
#'     characters (Excel limit).}
#'   \item{\strong{Accuracy} (optional)}{Mean Absolute Relative Error
#'     \eqn{100 \times |P_{\text{est}} - P_{\text{obs}}| / P_{\text{obs}}}
#'     for each method at each census year supplied in \code{census_data}.
#'     Only years present in both the projections and \code{census_data}
#'     are evaluated.}
#' }
#'
#' @param proj_data Data frame. Must contain columns \code{year},
#'   \code{area}, \code{population}, \code{model}. Optionally \code{area1}
#'   and/or \code{area2} for hierarchical data.
#' @param census_data Optional data frame of observed census populations.
#'   Must contain the same area column(s) as \code{proj_data} plus
#'   \code{year} and \code{population}.  When supplied, an \strong{Accuracy}
#'   sheet is added.
#' @param area_vars Character vector. Names of the area identifier columns in
#'   \code{proj_data} (default \code{"area"}).  The first element is used as
#'   the row identifier in wide-format sheets.
#' @param path Character. Directory where the file will be saved
#'   (default: current working directory).
#' @param file_name Character. Output file name without extension
#'   (default \code{"pop_projections"}).
#' @param title Character. Workbook title stored in document properties.
#'
#' @return Invisibly returns the full path of the saved \code{.xlsx} file.
#'
#' @examples
#' \dontrun{
#' export_pop_excel(
#'   proj_data   = proj_distritos,
#'   census_data = Panama_Distrito_Census |>
#'     tidyr::pivot_longer(c(pop_2010, pop_2023),
#'                         names_to = "year", values_to = "population") |>
#'     dplyr::mutate(year = as.integer(sub("pop_", "", year)),
#'                   area = distrito),
#'   area_vars   = "area",
#'   file_name   = "panama_district_projections"
#' )
#' }
#'
#' @export
export_pop_excel <- function(proj_data,
                              census_data = NULL,
                              area_vars   = "area",
                              path        = getwd(),
                              file_name   = "pop_projections",
                              title       = "Population Projections") {

  # ---- 0. Dependency check ---------------------------------------------------
  if (!requireNamespace("openxlsx", quietly = TRUE))
    stop("Package 'openxlsx' is required. Install with: install.packages('openxlsx')")

  # ---- 1. Validate inputs ----------------------------------------------------
  proj_data <- as.data.frame(proj_data, stringsAsFactors = FALSE)
  required  <- c("year", "population", "model")
  missing_c <- setdiff(required, names(proj_data))
  if (length(missing_c) > 0)
    stop("proj_data is missing columns: ", paste(missing_c, collapse = ", "))

  area_col <- area_vars[1]   # primary area identifier
  if (!area_col %in% names(proj_data))
    stop("Area column '", area_col, "' not found in proj_data.")

  out_path <- file.path(path, paste0(file_name, ".xlsx"))

  # ---- 2. Helper functions ---------------------------------------------------

  # Format number with thousand separator
  fmt_pop <- function(x) formatC(x, format = "d", big.mark = ",")

  # Truncate sheet name to 31 chars (Excel limit)
  sheet_name <- function(s) substr(gsub("[\\[\\]\\*\\?:/\\\\]", "_", s), 1, 31)

  # Pivot to wide: rows = areas, cols = years
  to_wide <- function(df, area_col) {
    years   <- sort(unique(df$year))
    areas   <- sort(unique(df[[area_col]]))
    mat     <- matrix(NA_real_, nrow = length(areas), ncol = length(years))
    rownames(mat) <- areas
    colnames(mat) <- as.character(years)
    for (k in seq_len(nrow(df))) {
      r <- match(df[[area_col]][k], areas)
      c <- match(as.character(df$year[k]), as.character(years))
      if (!is.na(r) && !is.na(c)) mat[r, c] <- df$population[k]
    }
    df_out <- data.frame(Area = areas, stringsAsFactors = FALSE)
    names(df_out)[1] <- area_col
    for (y in as.character(years)) df_out[[y]] <- as.integer(round(mat[, y]))
    df_out
  }

  # ---- 3. Styles -------------------------------------------------------------
  wb <- openxlsx::createWorkbook(title = title)

  # Header style: dark background, white bold text
  hdr_style <- openxlsx::createStyle(
    fontName      = "Arial",
    fontSize      = 10,
    fontColour    = "#FFFFFF",
    fgFill        = "#2C3E50",
    halign        = "CENTER",
    textDecoration = "bold",
    border        = "TopBottomLeftRight",
    borderColour  = "#1A252F"
  )
  # Sub-header style (year columns): slightly lighter
  yr_style <- openxlsx::createStyle(
    fontName      = "Arial",
    fontSize      = 10,
    fontColour    = "#FFFFFF",
    fgFill        = "#34495E",
    halign        = "CENTER",
    textDecoration = "bold",
    border        = "TopBottomLeftRight",
    borderColour  = "#1A252F"
  )
  # Area label style
  area_style <- openxlsx::createStyle(
    fontName   = "Arial",
    fontSize   = 10,
    fontColour = "#2C3E50",
    textDecoration = "bold",
    border     = "TopBottomLeftRight",
    borderColour = "#BDC3C7"
  )
  # Number style
  num_style <- openxlsx::createStyle(
    fontName     = "Arial",
    fontSize     = 10,
    halign       = "RIGHT",
    numFmt       = "#,##0",
    border       = "TopBottomLeftRight",
    borderColour = "#BDC3C7"
  )
  # Highlight style (best method in accuracy sheet)
  good_style <- openxlsx::createStyle(
    fontName   = "Arial",
    fontSize   = 10,
    fgFill     = "#D5F5E3",
    halign     = "RIGHT",
    numFmt     = "0.00",
    border     = "TopBottomLeftRight",
    borderColour = "#BDC3C7"
  )
  num_style_pct <- openxlsx::createStyle(
    fontName     = "Arial",
    fontSize     = 10,
    halign       = "RIGHT",
    numFmt       = "0.00",
    border       = "TopBottomLeftRight",
    borderColour = "#BDC3C7"
  )

  # ---- helper: write a wide data frame to a sheet ----------------------------
  write_wide_sheet <- function(wb, sname, wide_df, note = NULL) {
    openxlsx::addWorksheet(wb, sheetName = sname)

    # Title row
    openxlsx::writeData(wb, sname, x = data.frame(V1 = title),
                        startRow = 1, startCol = 1,
                        colNames = FALSE, rowNames = FALSE)
    openxlsx::mergeCells(wb, sname, cols = 1:ncol(wide_df), rows = 1)
    openxlsx::addStyle(wb, sname,
      style = openxlsx::createStyle(fontName="Arial", fontSize=12,
                                     textDecoration="bold",
                                     fontColour="#2C3E50", halign="LEFT"),
      rows = 1, cols = 1, gridExpand = TRUE)

    if (!is.null(note)) {
      openxlsx::writeData(wb, sname, x = data.frame(V1 = note),
                          startRow = 2, startCol = 1,
                          colNames = FALSE, rowNames = FALSE)
      openxlsx::mergeCells(wb, sname, cols = 1:ncol(wide_df), rows = 2)
      openxlsx::addStyle(wb, sname,
        style = openxlsx::createStyle(fontName="Arial", fontSize=9,
                                       fontColour="#7F8C8D", halign="LEFT"),
        rows = 2, cols = 1, gridExpand = TRUE)
      data_start_row <- 4
    } else {
      data_start_row <- 3
    }

    # Header row
    openxlsx::writeData(wb, sname, x = wide_df,
                        startRow = data_start_row, startCol = 1,
                        colNames = TRUE, rowNames = FALSE)

    n_rows <- nrow(wide_df)
    n_cols <- ncol(wide_df)
    hdr_row <- data_start_row

    # Style header
    openxlsx::addStyle(wb, sname, style = hdr_style,
                        rows = hdr_row, cols = 1, gridExpand = TRUE)
    openxlsx::addStyle(wb, sname, style = yr_style,
                        rows = hdr_row, cols = 2:n_cols, gridExpand = TRUE)

    # Style area column
    openxlsx::addStyle(wb, sname, style = area_style,
                        rows = (hdr_row + 1):(hdr_row + n_rows),
                        cols = 1, gridExpand = TRUE)

    # Style number columns
    openxlsx::addStyle(wb, sname, style = num_style,
                        rows = (hdr_row + 1):(hdr_row + n_rows),
                        cols = 2:n_cols, gridExpand = TRUE)

    # Column widths
    openxlsx::setColWidths(wb, sname, cols = 1, widths = 28)
    openxlsx::setColWidths(wb, sname, cols = 2:n_cols,
                           widths = rep(10, n_cols - 1))

    # Freeze panes: freeze area column and header row
    openxlsx::freezePane(wb, sname,
                          firstActiveRow = hdr_row + 1,
                          firstActiveCol = 2)
  }

  # ---- 4. Summary sheet ------------------------------------------------------
  methods     <- sort(unique(proj_data$model))
  all_years   <- sort(unique(proj_data$year))
  horizon_yr  <- max(all_years)

  horizon_df <- proj_data[proj_data$year == horizon_yr, ]
  summary_wide <- data.frame(Area = sort(unique(horizon_df[[area_col]])),
                              stringsAsFactors = FALSE)
  names(summary_wide)[1] <- area_col

  for (m in methods) {
    sub_m <- horizon_df[horizon_df$model == m, c(area_col, "population")]
    names(sub_m)[2] <- m
    summary_wide <- merge(summary_wide, sub_m, by = area_col, all.x = TRUE)
  }

  write_wide_sheet(
    wb, "Summary", summary_wide,
    note = paste0("Population at horizon year (", horizon_yr,
                  "). All methods side by side.")
  )

  # ---- 5. One sheet per method -----------------------------------------------
  for (m in methods) {
    sub_m  <- proj_data[proj_data$model == m, ]
    wide_m <- to_wide(sub_m, area_col)
    sname  <- sheet_name(m)
    write_wide_sheet(
      wb, sname, wide_m,
      note = paste0("Method: ", m,
                    " | Years: ", min(all_years), "\u2013", max(all_years))
    )
  }

  # ---- 6. Accuracy sheet (optional) ------------------------------------------
  if (!is.null(census_data)) {
    census_data <- as.data.frame(census_data, stringsAsFactors = FALSE)
    census_yrs  <- sort(unique(census_data$year))
    eval_yrs    <- intersect(census_yrs, all_years)

    if (length(eval_yrs) > 0) {
      # Compute MARE per method × year × area
      mare_list <- list()
      for (m in methods) {
        sub_m <- proj_data[proj_data$model == m & proj_data$year %in% eval_yrs, ]
        for (yr in eval_yrs) {
          est <- sub_m[sub_m$year == yr, c(area_col, "population")]
          obs <- census_data[census_data$year == yr, c(area_col, "population")]
          names(obs)[2] <- "pop_obs"
          merged <- merge(est, obs, by = area_col)
          if (nrow(merged) == 0) next
          merged$are <- 100 * abs(merged$population - merged$pop_obs) /
            merged$pop_obs
          mare_list[[paste(m, yr)]] <- data.frame(
            model = m,
            year  = yr,
            MARE  = mean(merged$are, na.rm = TRUE)
          )
        }
      }

      if (length(mare_list) > 0) {
        mare_df <- do.call(rbind, mare_list)
        rownames(mare_df) <- NULL

        # Pivot MARE to wide: rows = methods, cols = census years
        acc_wide <- data.frame(Method = methods, stringsAsFactors = FALSE)
        for (yr in eval_yrs) {
          col_vals <- vapply(methods, function(m) {
            v <- mare_df$MARE[mare_df$model == m & mare_df$year == yr]
            if (length(v) == 1L) v else NA_real_
          }, numeric(1))
          acc_wide[[as.character(yr)]] <- round(col_vals, 3)
        }

        openxlsx::addWorksheet(wb, sheetName = "Accuracy")

        # Title
        openxlsx::writeData(wb, "Accuracy",
          x = data.frame(V1 = paste0(title, " — Accuracy (MARE %)")),
          startRow = 1, startCol = 1, colNames = FALSE)
        openxlsx::mergeCells(wb, "Accuracy",
          cols = 1:ncol(acc_wide), rows = 1)
        openxlsx::addStyle(wb, "Accuracy",
          style = openxlsx::createStyle(fontName="Arial", fontSize=12,
                                         textDecoration="bold",
                                         fontColour="#2C3E50"),
          rows = 1, cols = 1, gridExpand = TRUE)

        openxlsx::writeData(wb, "Accuracy",
          x = data.frame(V1 = paste0(
            "Mean Absolute Relative Error = 100 * |estimated - observed| / observed. ",
            "Lower = better. Green = lowest MARE per year.")),
          startRow = 2, startCol = 1, colNames = FALSE)
        openxlsx::mergeCells(wb, "Accuracy",
          cols = 1:ncol(acc_wide), rows = 2)
        openxlsx::addStyle(wb, "Accuracy",
          style = openxlsx::createStyle(fontName="Arial", fontSize=9,
                                         fontColour="#7F8C8D"),
          rows = 2, cols = 1, gridExpand = TRUE)

        openxlsx::writeData(wb, "Accuracy", x = acc_wide,
                            startRow = 4, startCol = 1,
                            colNames = TRUE, rowNames = FALSE)

        n_r <- nrow(acc_wide); n_c <- ncol(acc_wide)

        openxlsx::addStyle(wb, "Accuracy", style = hdr_style,
          rows = 4, cols = 1, gridExpand = TRUE)
        openxlsx::addStyle(wb, "Accuracy", style = yr_style,
          rows = 4, cols = 2:n_c, gridExpand = TRUE)
        openxlsx::addStyle(wb, "Accuracy", style = area_style,
          rows = 5:(4 + n_r), cols = 1, gridExpand = TRUE)
        openxlsx::addStyle(wb, "Accuracy", style = num_style_pct,
          rows = 5:(4 + n_r), cols = 2:n_c, gridExpand = TRUE)

        # Highlight best (lowest) MARE per year column
        for (col_i in 2:n_c) {
          col_vals <- acc_wide[[col_i]]
          if (all(is.na(col_vals))) next
          best_row <- which.min(col_vals)
          openxlsx::addStyle(wb, "Accuracy", style = good_style,
            rows = 4 + best_row, cols = col_i, gridExpand = TRUE)
        }

        openxlsx::setColWidths(wb, "Accuracy", cols = 1, widths = 36)
        openxlsx::setColWidths(wb, "Accuracy", cols = 2:n_c,
                               widths = rep(12, n_c - 1))
        openxlsx::freezePane(wb, "Accuracy",
                              firstActiveRow = 5, firstActiveCol = 2)
      }
    }
  }

  # ---- 7. Save ---------------------------------------------------------------
  openxlsx::saveWorkbook(wb, out_path, overwrite = TRUE)
  message("Excel workbook saved to: ", out_path)
  invisible(out_path)
}
