test_that("strict number parsing never guesses", {
  expect_equal(parse_num(c("1", " 2.5 ", "1e-3", ".5")), c(1, 2.5, 0.001, 0.5))
  expect_true(all(is.na(parse_num(c("1,5", "1,000", "8 mg/L", "abc", "", "<2")))))
})

test_that("derived alive and mortality are correct", {
  d <- derive_rows(tr_df(c(1, 2, 3), c(20, 10, 8), c(5, 10, 0)))
  expect_equal(d$alive, c(15, 0, 8))
  expect_equal(d$mortality, c(25, 100, 0))
})

test_that("invalid counts are blocking errors", {
  tr <- tr_df(c(1, 2, 3, 4, 5, 6, 7), c(20, 20, 20.5, 0, 20, 20, -3), c(25, -1, 3, 0, 2.5, "x", 1))
  m <- validate_treatment_rows(tr, new_state()$meta, "grouped", strict = FALSE)
  err <- m[m$severity == "error", ]
  expect_true("T0001" %in% err$row_id[err$code == "dead_invalid"])   # dead > total
  expect_true("T0002" %in% err$row_id[err$code == "dead_invalid"])   # negative
  expect_true("T0003" %in% err$row_id[err$code == "total_invalid"])  # non-integer
  expect_true("T0004" %in% err$row_id[err$code == "total_invalid"])  # zero total
  expect_true("T0005" %in% err$row_id[err$code == "dead_invalid"])   # non-integer dead
  expect_true("T0006" %in% err$row_id[err$code == "dead_invalid"])   # non-numeric
  expect_true("T0007" %in% err$row_id[err$code == "total_invalid"])  # negative total
})

test_that("concentration errors: non-numeric, negative, zero, unit text, decimal comma", {
  tr <- tr_df(c("abc", "-1", "0", "8 mg/L", "16,5", "control"), 20, 2)
  m <- validate_treatment_rows(tr, new_state()$meta, "grouped", FALSE)
  e <- m[m$severity == "error", ]
  expect_setequal(e$row_id[e$code == "conc_nonnumeric"], c("T0001", "T0004", "T0005"))
  expect_equal(e$row_id[e$code == "conc_negative"], "T0002")
  expect_setequal(e$row_id[e$code == "control_in_treatments"], c("T0003", "T0006"))
  expect_match(e$message[e$row_id == "T0004"], "unit text")
  expect_match(e$message[e$row_id == "T0005"], "comma")
})

test_that("incomplete rows are not errors until strict validation", {
  tr <- tr_df(c("1", "2"), c("20", "20"), c("3", ""))
  m <- validate_treatment_rows(tr, new_state()$meta, "grouped", strict = FALSE)
  expect_equal(m$severity[m$code == "missing_required"], "incomplete")
  m2 <- validate_treatment_rows(tr, new_state()$meta, "grouped", strict = TRUE)
  expect_equal(m2$severity[m2$code == "missing_required"], "error")
  st <- state_with(tr)
  expect_equal(readiness(st, validate_dataset(st))$status, "editing")
})

test_that("blank spare rows are ignored", {
  tr <- tr_df(c("1", ""), c("20", ""), c("3", ""))
  m <- validate_treatment_rows(tr, new_state()$meta, "grouped", FALSE)
  expect_false("T0002" %in% m$row_id)
})

test_that("unit mismatch is blocking and never converted", {
  tr <- tr_df(c(1, 2), 20, 2, unit = c("mg/L", "\u00b5g/L"))
  m <- validate_treatment_rows(tr, new_state()$meta, "grouped", FALSE)
  expect_equal(m$row_id[m$code == "unit_mismatch"], "T0002")
  expect_equal(tr$concentration, c("1", "2"))
})

test_that("pasted header rows are detected", {
  tr <- tr_df(c("Concentration", "1"), c("Total", "20"), c("Dead", "3"))
  m <- validate_treatment_rows(tr, new_state()$meta, "grouped", FALSE)
  expect_true("header_row" %in% codes(m, "error"))
})

test_that("invalid datasets are never Ready for Analysis", {
  st <- state_with(tr_df(c(1, 2, 4, 8), 20, c(0, 5, 30, 20)))
  r <- readiness(st, validate_dataset(st))
  expect_equal(r$status, "errors")
  expect_false(r$analysis_allowed)
})

test_that("a clean dataset with a valid control becomes Ready after warnings are reviewed", {
  st <- state_with(tr_df(c(1, 2, 4, 8, 16), 20, c(1, 5, 10, 15, 19)))
  m <- validate_dataset(st)
  r <- readiness(st, m)
  if (r$warnings > 0) {
    expect_equal(r$status, "warnings")
    st$reviewed_warnings <- warning_hash(m)
  }
  expect_equal(readiness(st, m)$status, "ready")
  expect_true(readiness(st, m)$analysis_allowed)
})
