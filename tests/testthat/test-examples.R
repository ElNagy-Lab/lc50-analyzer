root <- app_root()

test_that("Examples: 2 Standard + 12 Advanced synthetic datasets, Data with Errors last", {
  cat_ <- example_catalog()
  expect_length(cat_, 15)
  g <- vapply(cat_, `[[`, "", "group")
  expect_equal(sum(g == "Standard Mode Examples"), 2)
  expect_equal(sum(g == "Advanced Mode Examples"), 12)
  expect_equal(names(cat_)[15], "problems"); expect_equal(cat_[[15]]$label, "Data with Errors")
  adv <- Filter(function(e) e$target == "advanced", cat_)
  m <- synthetic_manifest()
  expect_setequal(m$generating_model[m$mode == "advanced"], ADV_MODELS$id)       # one per supported family
  expect_false(any(c("grouped", "abbott") %in% names(cat_)))                    # old examples removed from the list
})

test_that("Data with Errors is unchanged", {
  expect_equal(unname(tools::md5sum(file.path(root, "examples", "problem_example.csv"))), "a63a3ee88a7e86f3f8d7ad047c94be61")
})

test_that("every synthetic example loads ready for analysis with valid counts and a separate control", {
  for (k in synthetic_manifest()$key) {
    st <- load_example(k)
    d <- derive_rows(st$treatments, "treatment")
    expect_true(all(d$dead_num >= 0 & d$dead_num <= d$total_num), info = k)
    expect_false(any(d$conc_num == 0), info = k)
    expect_equal(nrow(non_blank(st$controls, "control")), 1, info = k)
    expect_true(readiness(st, validate_dataset(st))$analysis_allowed, info = k)
    expect_identical(control_status(CONTROL_RULE, control_summary(st$controls))$status, "ok")   # no Abbott change
  }
})

test_that("the generator reproduces the shipped datasets exactly", {
  tmp <- tempfile(); dir.create(file.path(tmp, "examples", "synthetic"), recursive = TRUE)
  file.copy(file.path(root, "examples", "synthetic", "generate_synthetic_examples.R"), file.path(tmp, "examples", "synthetic"))
  old <- setwd(tmp); on.exit(setwd(old))
  system2(file.path(R.home("bin"), "Rscript"), "examples/synthetic/generate_synthetic_examples.R", stdout = FALSE, stderr = FALSE)
  for (f in synthetic_manifest()$file) {
    a <- utils::read.csv(file.path(root, "examples", "synthetic", f)); b <- utils::read.csv(file.path(tmp, "examples", "synthetic", f))
    expect_identical(a, b, info = f)
  }
})

test_that("selected datasets recover their generating model through the real pipeline", {
  m <- synthetic_manifest()
  s1 <- run_standard_analysis(load_example("STD_01"), ANALYSIS_DEFAULTS); a1 <- tbl_model_summary(s1)
  expect_lt(a1$aic[a1$model == "Probit"] + 2, a1$aic[a1$model == "Logit"])
  s2 <- run_standard_analysis(load_example("STD_02"), ANALYSIS_DEFAULTS); a2 <- tbl_model_summary(s2)
  expect_lt(a2$aic[a2$model == "Logit"] + 2, a2$aic[a2$model == "Probit"])
  for (k in c("ADV_04", "ADV_07", "ADV_08")) {
    a <- suppressWarnings(run_advanced_analysis(load_example(k), ADV_DEFAULTS))
    expect_identical(a$selection$selected, m$generating_model[m$key == k], info = k)
  }
})

test_that("stored validation summary and report agree with the full validation", {
  s <- utils::read.csv(file.path(root, "examples", "synthetic", "validation_summary.csv"))
  expect_equal(nrow(s), 14)
  v <- readRDS(file.path(root, "examples", "synthetic", "validation_results.rds"))
  expect_identical(s$status, unname(v$summary$status))
  h <- paste(readLines(file.path(root, "examples", "synthetic", "Synthetic_Dataset_Model_Comparison_Report.html"), warn = FALSE), collapse = " ")
  expect_true(grepl(sprintf("%d PASS, %d INCONCLUSIVE, %d FAIL of 14", sum(s$status == "PASS"), sum(s$status == "INCONCLUSIVE"),
                            sum(s$status == "FAIL")), h, fixed = TRUE))
})

test_that("synthetic datasets avoid 0% and 100% groups (at most one of each; currently none)", {
  for (f in synthetic_manifest()$file) {
    d <- utils::read.csv(file.path(root, "examples", "synthetic", f)); t <- d[d$Record_Type == "treatment", ]
    expect_lte(sum(t$Dead == 0), 1, label = f); expect_lte(sum(t$Dead == t$Exposed), 1, label = f)
    expect_equal(sum(t$Dead == 0) + sum(t$Dead == t$Exposed), 0, label = f)
  }
})

test_that("plots hide points by default", {
  expect_false(DEFAULT_PLOT_OPTS$points); expect_false(ADV_PLOT_DEFAULTS$points)
})
