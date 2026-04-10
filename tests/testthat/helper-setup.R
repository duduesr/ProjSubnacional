# tests/testthat/helper-setup.R
# Loaded automatically by testthat before each test file.
# Place shared fixtures and helper functions here.

library(ProjSubnacional)

# Small fixture: 3 sub-areas over 3 years
make_sub_data <- function() {
  data.frame(
    area = c("A", "B", "C"),
    pop1 = c(300L, 200L, 100L),
    pop2 = c(350L, 230L, 120L)
  )
}

make_major_proj <- function(years = 2023:2025, start = 700, end = 750) {
  data.frame(
    year       = years,
    population = as.integer(seq(start, end, length.out = length(years)))
  )
}
