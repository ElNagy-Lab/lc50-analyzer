test_that("Abbott formula, negatives kept, division by zero prevented", {
  expect_equal(abbott(c(50, 100), 10)$value, c(100 * 40 / 90, 100))
  expect_lt(abbott(5, 10)$value, 0)                   # not truncated to zero
  r <- abbott(c(50, 80), 100)
  expect_true(all(is.na(r$value)))
  expect_match(r$reason, "100%")
})

status_of <- function(total, dead) control_status(CONTROL_RULE, control_summary(ct_df(total, dead)))

test_that("fixed rule: <= 5% none, 5-20% Abbott, > 20% invalid", {
  expect_equal(status_of(20, 1)$status, "ok")            # 5 %   (boundary: no correction)
  expect_equal(status_of(100, 3)$status, "ok")           # 3 %
  expect_equal(status_of(20, 2)$status, "correctable")   # 10 %
  expect_equal(status_of(20, 4)$status, "correctable")   # 20 %  (boundary: still corrected)
  expect_equal(status_of(20, 5)$status, "exceeds")       # 25 %
  expect_equal(resolve_correction(CONTROL_RULE, status_of(20, 1))$method, "none")
  expect_equal(resolve_correction(CONTROL_RULE, status_of(20, 2))$method, "abbott")
  expect_equal(resolve_correction(CONTROL_RULE, status_of(20, 5))$method, "none")
})

test_that("the user is told the outcome in the messages", {
  m <- validate_dataset(state_with(tr_df(c(1, 2, 4), 20, c(2, 8, 16)), ct_df(20, 1)))
  expect_true("control_ok" %in% codes(m, "info"))
  m <- validate_dataset(state_with(tr_df(c(1, 2, 4), 20, c(2, 8, 16)), ct_df(20, 3)))
  expect_true("control_correction" %in% codes(m, "info"))
  expect_match(m$message[m$code == "control_correction"], "Abbott correction will be applied")
})

test_that("control mortality above 20% is a blocking error", {
  st <- state_with(tr_df(c(1, 2, 4), 20, c(5, 10, 18)), ct_df(20, 6))
  m <- validate_dataset(st)
  expect_true("control_invalid" %in% codes(m, "error"))
  r <- readiness(st, m)
  expect_equal(r$status, "errors")
  expect_false(r$analysis_allowed)
})

test_that("the control is required", {
  st <- state_with(tr_df(c(1, 2, 4), 20, c(2, 8, 16)), empty_controls())
  m <- validate_dataset(st)
  expect_true("control_required" %in% codes(m, "incomplete"))
  expect_false(readiness(st, m)$analysis_allowed)
  st$options$strict <- TRUE
  expect_true("control_required" %in% codes(validate_dataset(st), "error"))
})

test_that("invalid control counts are blocking", {
  m <- validate_dataset(state_with(tr_df(c(1, 2, 4), 20, c(2, 8, 16)), ct_df(20, 25)))
  expect_true("dead_invalid" %in% codes(m, "error"))
})

test_that("Abbott correction never overwrites raw observations", {
  tr <- tr_df(c(1, 2, 4), 20, c(2, 8, 16)); ct <- ct_df(20, 2)      # control 10 %
  st <- state_with(tr, ct)
  before <- st
  a <- build_analysis_dataset(st)
  expect_identical(st$treatments, before$treatments)
  expect_identical(st$controls, before$controls)
  expect_equal(a$observations$dead, c(2, 8, 16))
  expect_equal(a$controls$dead, 2)
  expect_equal(a$correction_table$raw_mortality, c(10, 40, 80))
  expect_equal(a$correction_table$corrected_mortality, abbott(c(10, 40, 80), 10)$value)
  expect_true(a$correction$applied)
  expect_equal(a$correction$method, "abbott")
})

test_that("correction is never applied twice", {
  a <- build_analysis_dataset(state_with(tr_df(c(1, 2, 4), 20, c(2, 8, 16)), ct_df(20, 2)))
  expect_error(apply_correction_flag(a, "abbott", 10), "twice")
})

test_that("no correction when control mortality is 5% or less", {
  a <- build_analysis_dataset(state_with(tr_df(c(1, 2, 4), 20, c(2, 8, 16)), ct_df(20, 1)))
  expect_false(a$correction$applied)
  expect_true(all(is.na(a$correction_table$corrected_mortality)))
})

test_that("negative corrected values produce a warning", {
  st <- state_with(tr_df(c(1, 2, 4), 20, c(1, 8, 16)), ct_df(20, 3))   # control 15 %
  expect_true("abbott_negative" %in% codes(validate_dataset(st), "warning"))
  expect_lt(build_analysis_dataset(st)$correction_table$corrected_mortality[1], 0)
})

test_that("controls are kept separate from treatments", {
  st <- state_with(tr_df(c(0, 1, 2), 20, c(1, 5, 12)), empty_controls())
  expect_true("control_in_treatments" %in% codes(validate_dataset(st), "error"))
  st2 <- move_zero_rows_to_controls(st)
  expect_equal(nrow(st2$treatments), 2)
  expect_equal(nrow(st2$controls), 1)
  expect_equal(st2$controls$dead, "1")
  expect_equal(st2$controls$row_id, "C0001")
  a <- build_analysis_dataset(st2)
  expect_false(0 %in% a$observations$concentration)
  expect_equal(a$controls$n, 20)
})

test_that("control replicates are pooled into one control", {
  cs <- control_summary(ct_df(c(10, 10, 10), c(0, 1, 2), rep = c("R1", "R2", "R3")))
  expect_equal(nrow(cs), 1)
  expect_equal(cs$pooled_mortality, 10)
})

test_that("imports with several control types are refused, not merged", {
  df <- data.frame(record_type = c("untreated", "solvent", "treatment"), concentration = c("0", "0", "1"),
                   total = "20", dead = c("1", "2", "5"), stringsAsFactors = FALSE)
  imp <- apply_mapping(df, guess_mapping(names(df)), NULL, new_state())
  expect_equal(length(imp$control_labels), 2)
})
