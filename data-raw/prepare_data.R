# data-raw/prepare_data.R
# ============================================================================
# Script to prepare and document the Panama census data bundled with the
# ProjSubnacional package. Run this script once to regenerate the .rda files
# in the data/ folder.
#
# Source files expected in data-raw/:
#   - Panama_Provincias_Proj.rds
#   - Panama_Distrito_Census.rds
#   - Panama_Corregimento_Census.rds
# ============================================================================

# Load source data (adjust paths as needed)
Panama_Provincias_Proj     <- readRDS("data-raw/Panama_Provincias_Proj.rds")
Panama_Distrito_Census     <- readRDS("data-raw/Panama_Distrito_Census.rds")
Panama_Corregimento_Census <- readRDS("data-raw/Panama_Corregimento_Census.rds")

# Enforce consistent column names and types
colnames(Panama_Provincias_Proj) = c("provincia", 'year', 'population')


# --- Provincias_Proj --------------------------------------------------------
stopifnot(all(c("provincia", "year", "population") %in%
              names(Panama_Provincias_Proj)))
Panama_Provincias_Proj$year       <- as.integer(Panama_Provincias_Proj$year)
Panama_Provincias_Proj$population <- as.integer(round(Panama_Provincias_Proj$population))

# --- Distrito_Census --------------------------------------------------------
colnames(Panama_Distrito_Census) =c("provincia", "distrito", "pop_2010", "pop_2023")
stopifnot(all(c("provincia", "distrito", "pop_2010", "pop_2023") %in%
              names(Panama_Distrito_Census)))
Panama_Distrito_Census$pop_2010 <- as.integer(Panama_Distrito_Census$pop_2010)
Panama_Distrito_Census$pop_2023 <- as.integer(Panama_Distrito_Census$pop_2023)

# --- Corregimento_Census ----------------------------------------------------
Panama_Corregimento_Census = Panama_Corregimento_Census[,c(1:3,5,6)]
colnames(Panama_Corregimento_Census) = c("provincia", "distrito", "corregimiento",
                                         "pop_2010", "pop_2023")

stopifnot(all(c("provincia", "distrito", "corregimiento",
                "pop_2010", "pop_2023") %in%
              names(Panama_Corregimento_Census)))
Panama_Corregimento_Census$pop_2010 <- as.integer(Panama_Corregimento_Census$pop_2010)
Panama_Corregimento_Census$pop_2023 <- as.integer(Panama_Corregimento_Census$pop_2023)

#MExico

Mexico_Municipality_Census = read.csv("data-raw/Mexico_Municipality_Census.csv")
Mexico_Municipality_Census = Mexico_Municipality_Census[,c(1:13)]
# Save to data/ (usethis handles compression and documentation links)
usethis::use_data(Panama_Provincias_Proj,     overwrite = TRUE)
usethis::use_data(Panama_Distrito_Census,     overwrite = TRUE)
usethis::use_data(Panama_Corregimento_Census, overwrite = TRUE)
usethis::use_data(Mexico_Municipality_Census, overwrite = TRUE)
message("Data files written to data/")
