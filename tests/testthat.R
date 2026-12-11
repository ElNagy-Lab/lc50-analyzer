# Run from the app root:  Rscript tests/testthat.R
library(testthat); suppressMessages({ library(ggplot2); library(drc) })
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) {
  if (!grepl("^R/(mod_|grid_widget|ui_)", f)) source(f)
}
test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)
