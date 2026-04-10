# 1. Copie os .rds originais para data-raw/ e gere os .rda:
source("data-raw/prepare_data.R")
# 2. Regenere NAMESPACE e man/ (se alterar roxygen tags):
devtools::document()

# 3. Valide:
devtools::check()
