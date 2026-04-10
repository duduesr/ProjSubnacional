#' ProjSubnacional: Subnational Population Projection Methods
#'
#' @description
#' The \pkg{ProjSubnacional} package provides a complete workflow for
#' subnational demographic projections. It implements standard mathematical
#' growth models and distributional methods commonly used in applied
#' demography, along with utilities for hierarchical consistency, diagnostic
#' analysis, and HTML report generation.
#'
#' @section Main workflow:
#' \enumerate{
#'   \item **Temporal alignment** – Use \code{\link{exponential_model}} with
#'     \code{shift_to_date = "01/01"} to shift census populations to January 1st
#'     of the census year, ensuring inter-censal consistency.
#'   \item **Major-area projection** – Project the larger administrative unit
#'     (e.g., Province) using any growth model. These totals act as
#'     constraints.
#'   \item **Sub-area correction** – Linearly correct sub-area census
#'     populations so they sum to the major-area projections in each census
#'     year before applying distributional methods.
#'   \item **Sub-area projection** – Apply \code{\link{methods_application}}
#'     to project smaller areas (e.g., Districts) using all available methods,
#'     constrained to major-area totals.
#'   \item **Third-level distribution** – Use \code{\link{constant_share}} to
#'     distribute District totals to Corregimientos based on the last-census
#'     share.
#'   \item **Diagnostics and export** – Use \code{\link{diagnostic}},
#'     \code{\link{export_pop_html}}, \code{\link{export_pop_analysis}}, and
#'     \code{\link{export_diagnostic_html}}.
#' }
#'
#' @section Available methods:
#' \describe{
#'   \item{Growth models (area-level)}{\code{\link{exponential_model}},
#'     \code{\link{linear_model}}, \code{\link{logistic_model}}}
#'   \item{Distributional methods}{\code{\link{constant_share}},
#'     \code{\link{share_of_growth}}}
#'   \item{Batch application}{\code{\link{methods_application}}}
#' }
#'
#' @section Built-in data (Panama):
#' \describe{
#'   \item{\code{\link{Panama_Provincias_Proj}}}{Provincial-level projections
#'     (2023-2038).}
#'   \item{\code{\link{Panama_Distrito_Census}}}{District census populations
#'     (2010 and 2023).}
#'   \item{\code{\link{Panama_Corregimento_Census}}}{Corregimiento census
#'     populations (2010 and 2023).}
#' }
#'
#' @keywords internal
"_PACKAGE"

# Suppress R CMD check NOTEs for bare column names used in dplyr pipes
# and ggplot2 aes() calls throughout the package.
utils::globalVariables(c(
  # shared across diagnostic, export_pop_analysis, export_diagnostic_html
  "year", "model", "population", "area", "total", "total_pop",
  "agr_pct", "agr", "share_pct", "mean_pop", "sd_pop", "cv_pct",
  "dist_total", "prov_total", "corr_total",
  # export_pop_analysis
  "abs_error", "pct_error", "census",
  # internal pipe temporaries
  ".s", "pop_2010", "pop_2023", "pop1_j1", "pop2_j1",
  "pop1_corr", "pop2_corr", "cf_2010", "cf_2023",
  "dsum_2010", "dsum_2023", "prov_2010", "prov_2023",
  "ds_2010", "ds_2023"
))


# ---------------------------------------------------------------------------
# Data documentation
# ---------------------------------------------------------------------------

#' Panama Provincial Population Projections (2023-2038)
#'
#' Pre-computed population projections for each of Panama's provinces,
#' covering the 2023-2038 horizon at annual intervals. These serve as
#' higher-level constraints for district-level projections.
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{\code{provincia}}{Province name (character).}
#'   \item{\code{year}}{Projection year (integer, 2023-2038).}
#'   \item{\code{population}}{Projected population (integer).}
#' }
#'
#' @source Panama National Census 2010 and 2023. Projections computed
#'   with the exponential growth model.
#'
#' @examples
#' data("Panama_Provincias_Proj")
#' head(Panama_Provincias_Proj)
"Panama_Provincias_Proj"


#' Panama District Census Populations (2010 and 2023)
#'
#' Census population counts for all districts (distritos) of Panama,
#' from the 2010 and 2023 national censuses. Each row represents one
#' district.
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{\code{provincia}}{Province name (character).}
#'   \item{\code{distrito}}{District name (character).}
#'   \item{\code{pop_2010}}{Population at 2010 census (integer).}
#'   \item{\code{pop_2023}}{Population at 2023 census (integer).}
#' }
#'
#' @source Panama National Census 2010 and 2023 (INEC-Panama).
#'
#' @examples
#' data("Panama_Distrito_Census")
#' head(Panama_Distrito_Census)
"Panama_Distrito_Census"


#' Panama Corregimiento Census Populations (2010 and 2023)
#'
#' Census population counts for all corregimientos (the smallest
#' administrative unit in Panama) from the 2010 and 2023 censuses.
#'
#' @format A data frame with columns:
#' \describe{
#'   \item{\code{provincia}}{Province name (character).}
#'   \item{\code{distrito}}{District name (character).}
#'   \item{\code{corregimiento}}{Corregimiento name (character).}
#'   \item{\code{pop_2010}}{Population at 2010 census (integer).}
#'   \item{\code{pop_2023}}{Population at 2023 census (integer).}
#' }
#'
#' @source Panama National Census 2010 and 2023 (INEC-Panama).
#'
#' @examples
#' data("Panama_Corregimento_Census")
#' head(Panama_Corregimento_Census)
"Panama_Corregimento_Census"


#' Mexico Municipality Census Populations (1990, 2000, 2010, 2020)
#'
#' Census population counts for all 2,475 municipalities of Mexico from four
#' national censuses (1990-2020), prepared for direct use with
#' \code{\link{methods_application}} and \code{\link{exponential_model}}.
#'
#' @format A data frame with 2,475 rows and 17 columns:
#' \describe{
#'   \item{\code{clave_ent}}{Integer. State (estado) code (1-32).}
#'   \item{\code{estado}}{Character. State name.}
#'   \item{\code{clave_mun}}{Integer. Municipality code within the state
#'     (3-digit INEGI code).}
#'   \item{\code{municipio}}{Character. Municipality name.}
#'   \item{\code{clave_geoest}}{Integer. Full 4-5 digit INEGI geostatistical
#'     key (\code{clave_ent * 1000 + clave_mun}).}
#'   \item{\code{pop_1990}}{Integer. Population at 1990 census.}
#'   \item{\code{pop_2000}}{Integer. Population at 2000 census.}
#'   \item{\code{pop_2010}}{Integer. Population at 2010 census.}
#'   \item{\code{pop_2020}}{Integer. Population at 2020 census.}
#'   \item{\code{date_1990}}{Character. Exact census reference date:
#'     \code{"1990-11-12"}.}
#'   \item{\code{date_2000}}{Character. Exact census reference date:
#'     \code{"2000-02-14"}.}
#'   \item{\code{date_2010}}{Character. Exact census reference date:
#'     \code{"2010-06-12"}.}
#'   \item{\code{date_2020}}{Character. Exact census reference date:
#'     \code{"2020-03-15"}.}
#'   \item{\code{pop_1990_reconstructed}}{Logical. \code{TRUE} if the 1990
#'     population was reconstructed by SGCONAPO to account for boundary
#'     changes (159 municipalities).}
#'   \item{\code{pop_2000_reconstructed}}{Logical. \code{TRUE} if the 2000
#'     population was reconstructed (79 municipalities).}
#'   \item{\code{pop_2010_reconstructed}}{Logical. \code{TRUE} if the 2010
#'     population was reconstructed (49 municipalities).}
#'   \item{\code{pop_2020_reconstructed}}{Logical. \code{TRUE} if the 2020
#'     population was reconstructed (17 municipalities).}
#' }
#'
#' @section Hierarchy:
#' \strong{Estado} (32 states) \eqn{\rightarrow}
#' \strong{Municipio} (2,475 municipalities)
#'
#' @section Exact census dates:
#' Use the \code{date_*} columns directly with
#' \code{\link{exponential_model}(shift_to_date = "01/01")} to shift
#' populations to January 1st before projecting:
#' \preformatted{
#' exponential_model(
#'   pop1  = mun$pop_2010,
#'   pop2  = mun$pop_2020,
#'   date1 = mun$date_2010,   # "2010-06-12"
#'   date2 = mun$date_2020,   # "2020-03-15"
#'   target_years  = 2020:2035,
#'   shift_to_date = "01/01"
#' )
#' }
#'
#' @section Multi-point fitting:
#' All four census years can be passed as a \code{history} list-column to
#' \code{\link{methods_application}} when \code{n_points > 2}:
#' \preformatted{
#' sub_data <- Mexico_Municipality_Census |>
#'   dplyr::filter(estado == "Jalisco") |>
#'   dplyr::transmute(
#'     area = municipio,
#'     pop1 = pop_2010,
#'     pop2 = pop_2020,
#'     history = lapply(seq_len(dplyr::n()), function(i)
#'       data.frame(
#'         year       = c(1990L, 2000L, 2010L, 2020L),
#'         population = c(pop_1990[i], pop_2000[i],
#'                        pop_2010[i], pop_2020[i])
#'       ))
#'   )
#' }
#'
#' @section Source:
#' SGCONAPO (Secretaría General del Consejo Nacional de Población).
#' \emph{Reconstrucción de la población municipal de México 1990-2020}.
#' INEGI Censos de Población y Vivienda 1990, 2000, 2010, 2020.
#'
#' @examples
#' data("Mexico_Municipality_Census")
#'
#' # Count municipalities per state
#' table(Mexico_Municipality_Census$estado)
#'
#' # Filter one state
#' jalisco <- Mexico_Municipality_Census[
#'   Mexico_Municipality_Census$estado == "Jalisco", ]
#' head(jalisco[, c("municipio","pop_2010","pop_2020")])
"Mexico_Municipality_Census"
