# Source the app's and the pipeline's functions so tests can call them.
# testthat runs from tests/testthat/, so paths are relative to that folder.
for (f in list.files(c("../../app/R", "../../pipeline/R"), pattern = "\\.R$", full.names = TRUE)) {
  source(f)
}
