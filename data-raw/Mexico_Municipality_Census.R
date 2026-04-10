# data-raw/Mexico_Municipality_Census.R
# =============================================================================
# Prepares the Mexico municipality-level census dataset for inclusion in the
# ProjSubnacional package.
#
# Source: SGCONAPO (Secretaría General del Consejo Nacional de Población)
#   File: "2 - CENSOS_POB_1990_2020_RECONS.xlsx"
#
# Hierarchy : Estado (32) -> Municipio (2,475)
#
# Census points and exact dates:
#   1990 — XI Censo General de Población y Vivienda (1990-11-12)
#   2000 — XII Censo General de Población y Vivienda (2000-02-14)
#   2010 — Censo de Población y Vivienda (2010-06-12)
#   2020 — Censo de Población y Vivienda (2020-03-15)
#
# Note on reconstructed populations:
#   Some municipalities have non-integer populations in 1990 (and a smaller
#   number in 2000-2020). These were reconstructed by SGCONAPO to account
#   for boundary changes between census rounds. The flag columns
#   pop_{year}_reconstructed = TRUE identify these records.
#   All populations are rounded to the nearest integer in this dataset.
#
# Usage with ProjSubnacional:
#   The two most-recent census points (2010 and 2022) are typically used as
#   pop1 / pop2 in methods_application(). All four census dates are stored
#   so the full history can be passed via the `history` list-column for
#   multi-point fitting (n_points > 2).
#
# Census date reference strings (for exponential_model(shift_to_date = ...)):
#   date_1990 = "1990-11-12"
#   date_2000 = "2000-02-14"
#   date_2010 = "2010-06-12"
#   date_2020 = "2020-03-15"
# =============================================================================

library(readxl)

# --- Read source file ---------------------------------------------------------
raw <- readxl::read_excel(
  "data-raw/2_-CENSOS_POB_1990_2020_RECONS.xlsx"
)

# --- Derive hierarchy codes --------------------------------------------------
raw$clave_ent <- raw$CLAVE %/% 1000L   # state code  (1-32)
raw$clave_mun <- raw$CLAVE %% 1000L    # municipality code within state
raw$AÑO = paste0("pop_",raw$AÑO)
# --- Pivot to wide format ----------------------------------------------------
pop_wide <- reshape(
  raw[, c("clave_ent","NOM_ENT","CLAVE","NOM_MUN","clave_mun","AÑO","POB")],
  idvar     = c("clave_ent","NOM_ENT","CLAVE","NOM_MUN","clave_mun"),
  timevar   = "AÑO",
  direction = "wide"
)

pop_wide <- reshape(
  raw[, c("CLAVE","AÑO","POB")],
  idvar     = c("CLAVE"),
  timevar   = "AÑO",
  direction = "wide", v.names = 'POB'
)

names(pop_wide) <- gsub("POB\\.", "pop_", names(pop_wide))
names(pop_wide)[names(pop_wide) == "NOM_ENT"]  <- "estado"
names(pop_wide)[names(pop_wide) == "NOM_MUN"]  <- "municipio"
names(pop_wide)[names(pop_wide) == "CLAVE"]    <- "clave_geoest"

# Round reconstructed (non-integer) populations to nearest integer
for (col in c("pop_1990","pop_2000","pop_2010","pop_2020")) {
  pop_wide[[col]] <- as.integer(round(pop_wide[[col]]))
}

# --- Reconstruction flags ----------------------------------------------------
for (yr in c(1990L, 2000L, 2010L, 2020L)) {
  recon_claves <- raw$CLAVE[
    raw$AÑO == yr & grepl("Reconstrucci", raw$FUENTE)
  ]
  flag_col <- paste0("pop_", yr, "_reconstructed")
  pop_wide[[flag_col]] <- pop_wide$clave_geoest %in% recon_claves
}

# --- Add exact census reference dates ----------------------------------------
pop_wide$date_1990 <- "1990-11-12"
pop_wide$date_2000 <- "2000-02-14"
pop_wide$date_2010 <- "2010-06-12"
pop_wide$date_2020 <- "2020-03-15"

# --- Final column order and sorting ------------------------------------------
Mexico_Municipality_Census <- pop_wide[
  order(pop_wide$clave_ent, pop_wide$clave_mun),
  c("clave_ent","estado","clave_mun","municipio","clave_geoest",
    "pop_1990","pop_2000","pop_2010","pop_2020",
    "date_1990","date_2000","date_2010","date_2020",
    "pop_1990_reconstructed","pop_2000_reconstructed",
    "pop_2010_reconstructed","pop_2020_reconstructed")
]

rownames(Mexico_Municipality_Census) <- NULL

# --- Sanity checks -----------------------------------------------------------
stopifnot(nrow(Mexico_Municipality_Census) == 2475L)
stopifnot(length(unique(Mexico_Municipality_Census$estado)) == 32L)
stopifnot(all(!is.na(Mexico_Municipality_Census[,
  c("pop_1990","pop_2000","pop_2010","pop_2020")])))

cat(sprintf(
  "Mexico_Municipality_Census: %d municipalities across %d states\n",
  nrow(Mexico_Municipality_Census),
  length(unique(Mexico_Municipality_Census$estado))
))

# --- Save to data/ ------------------------------------------------------------
usethis::use_data(Mexico_Municipality_Census, overwrite = TRUE)
message("Mexico_Municipality_Census saved to data/")
