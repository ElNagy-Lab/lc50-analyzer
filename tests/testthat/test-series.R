test_that("duplicate concentrations are informational and pooled", {
  st <- state_with(tr_df(c(1, 2, 4, 4, 8), 20, c(1, 4, 9, 11, 18)))
  m <- validate_dataset(st)
  expect_true("duplicate_conc" %in% codes(m, "info"))
  expect_false(any(m$severity == "error"))
  cs <- concentration_summary(st$treatments)
  expect_equal(cs$total_dead[cs$concentration == 4], 20)
  expect_equal(cs$total_exposed[cs$concentration == 4], 40)
  expect_equal(nrow(st$treatments), 5)   # raw rows untouched
})

test_that("pooled and mean replicate mortality are distinguished", {
  tr <- tr_df(c(1, 1), c(10, 30), c(5, 3), rep = c("R1", "R2"))
  cs <- concentration_summary(tr)
  expect_equal(cs$pooled_mortality, 100 * 8 / 40)
  expect_equal(cs$mean_replicate_mortality, mean(c(50, 10)))
  expect_false(isTRUE(all.equal(cs$pooled_mortality, cs$mean_replicate_mortality)))
  expect_equal(cs$min_replicate_mortality, 10)
  expect_equal(cs$max_replicate_mortality, 50)
  expect_true(cs$unequal_sizes)
})

test_that("replicate ID duplicates: exact duplicate is error, reused ID is warning", {
  tr <- tr_df(c(1, 1, 2, 2), 10, c(3, 3, 4, 5), rep = c("R1", "R1", "R1", "R1"))
  m <- validate_treatment_rows(tr, new_state()$meta, "replicate", FALSE)
  expect_setequal(m$row_id[m$code == "replicate_exact_duplicate"], c("T0001", "T0002"))
  expect_setequal(m$row_id[m$code == "replicate_id_reused"], c("T0003", "T0004"))
  expect_equal(unique(m$severity[m$code == "replicate_exact_duplicate"]), "error")
  expect_equal(unique(m$severity[m$code == "replicate_id_reused"]), "warning")
})

test_that("repeated concentrations in replicate mode are not errors", {
  tr <- tr_df(c(1, 1, 1, 2, 2), 10, c(1, 2, 1, 5, 6), rep = c("R1", "R2", "R3", "R1", "R2"))
  m <- validate_treatment_rows(tr, new_state()$meta, "replicate", FALSE)
  expect_false(any(m$severity == "error"))
})

test_that("series checks: all zero / all full / no intermediate / extrapolation", {
  expect_true("all_zero" %in% codes(validate_series(tr_df(c(1, 2, 4), 10, 0), "grouped")))
  expect_true("all_full" %in% codes(validate_series(tr_df(c(1, 2, 4), 10, 10), "grouped")))
  expect_true("no_intermediate" %in% codes(validate_series(tr_df(c(1, 2, 4), 10, c(0, 0, 10)), "grouped")))
  expect_true("below_50" %in% codes(validate_series(tr_df(c(1, 2, 4), 10, c(0, 1, 3)), "grouped")))
  expect_true("above_50" %in% codes(validate_series(tr_df(c(1, 2, 4), 10, c(6, 8, 10)), "grouped")))
  expect_true("few_conc" %in% codes(validate_series(tr_df(c(1, 2), 10, c(2, 8)), "grouped")))
})

test_that("non-monotonic, wide spacing and unsorted are flagged", {
  m <- validate_series(tr_df(c(1, 2, 400, 4), 20, c(2, 12, 20, 4)), "grouped")
  expect_true("non_monotonic" %in% codes(m))
  expect_true("wide_spacing" %in% codes(m))
  expect_true("unsorted" %in% codes(m, "info"))
})

test_that("zero and complete mortality observations are preserved everywhere", {
  tr <- tr_df(c(0.5, 1, 2, 4, 8, 16), 20, c(0, 0, 4, 12, 20, 20))
  st <- state_with(tr)
  a <- build_analysis_dataset(st)
  expect_equal(nrow(a$observations), 6)
  expect_true(all(c(0, 20) %in% a$observations$dead))
  expect_equal(st$treatments, tr)
})

test_that("sorting preserves row identity", {
  tr <- tr_df(c(8, 1, 4, 2), 20, c(15, 1, 9, 4))
  s <- sort_raw(tr, "concentration")
  expect_equal(s$concentration, c("1", "2", "4", "8"))
  for (id in tr$row_id) expect_equal(as.list(s[s$row_id == id, ]), as.list(tr[tr$row_id == id, ]))
  s2 <- sort_raw(tr, "concentration", decreasing = TRUE)
  expect_equal(s2$concentration, c("8", "4", "2", "1"))
})
