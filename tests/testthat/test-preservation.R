test_that("filtered-view edits never touch hidden rows", {
  master <- tr_df(c(1, 2, 4, 8), 20, c(1, 5, 9, 15))
  view <- master[master$row_id %in% c("T0002", "T0004"), ]
  view$dead[view$row_id == "T0002"] <- "6"
  view <- view[view$row_id != "T0004", ]                       # user deleted T0004
  view <- rbind(view, data.frame(row_id = "", concentration = "16", replicate_id = "",
                                 total = "20", dead = "20", exp_unit = "", notes = "", unit = ""))
  r <- merge_view_edits(master, c("T0002", "T0004"), view,
                        c("concentration", "total", "dead", "notes"), FALSE, "T", 5L)
  expect_equal(r$master$row_id, c("T0001", "T0002", "T0003", "T0005"))
  expect_equal(r$master$dead[r$master$row_id == "T0002"], "6")
  expect_equal(r$master$dead[r$master$row_id == "T0001"], "1")
  expect_equal(r$deleted, "T0004")
  expect_equal(r$next_id, 6L)
})

test_that("merge preserves columns not shown in the grid", {
  master <- tr_df(c(1, 2), 10, c(1, 2), rep = c("R1", "R2"))
  view <- master[, c("row_id", "concentration", "total", "dead", "notes")]
  view$dead[1] <- "3"
  r <- merge_view_edits(master, master$row_id, view, c("concentration", "total", "dead", "notes"),
                        TRUE, "T", 3L)
  expect_equal(r$master$replicate_id, c("R1", "R2"))
  expect_equal(r$master$dead, c("3", "2"))
})

test_that("client-assigned IDs are stable and duplicate IDs are re-assigned", {
  master <- tr_df(c(1), 10, 1)
  view <- rbind(master, master)                                # duplicated ID from a paste
  r <- merge_view_edits(master, master$row_id, view, c("concentration", "total", "dead"), TRUE, "T", 2L)
  expect_equal(nrow(r$master), 2)
  expect_equal(anyDuplicated(r$master$row_id), 0)
})

test_that("grid payload conversion handles nulls and numbers", {
  payload <- list(list("T0001", 1.5, NULL, 20, 3), list(NULL, "2", "", NULL, NULL))
  df <- grid_payload_to_df(payload, c("row_id", "concentration", "notes", "total", "dead"))
  expect_equal(df$concentration, c("1.5", "2"))
  expect_equal(df$row_id, c("T0001", ""))
  expect_equal(df$total, c("20", ""))
})

test_that("mode conversion never silently discards data", {
  tr <- tr_df(c(1, 1, 2), c(10, 12, 10), c(2, 3, 5))
  rep <- convert_grouped_to_replicate(tr)
  expect_equal(rep$replicate_id, c("R1", "R2", "R1"))
  expect_equal(rep[, c("concentration", "total", "dead")], tr[, c("concentration", "total", "dead")])
  agg <- aggregate_replicates(rep, "T", 10L)
  expect_equal(agg$df$total, c("22", "10"))
  expect_equal(agg$df$dead, c("5", "5"))
  expect_match(agg$df$notes[1], "R1, R2")
})

test_that("pasted blocks are parsed and column mismatches detected", {
  txt <- "Concentration\tDead\tTotal\n1\t20\t2\n2\t20\t6\n"
  df <- parse_pasted_block(txt)
  expect_equal(names(df), c("Concentration", "Dead", "Total"))
  mp <- guess_mapping(names(df))
  expect_equal(unname(mp["dead"]), "Dead")
  expect_true(any(grepl("swapped", mapping_issues(df, mp))))
})

test_that("export and re-import round trip preserves raw data and settings", {
  st <- load_example("abbott")
  st$treatments$notes[2] <- "Text with, comma and \"quotes\""
  m <- validate_dataset(st)
  f <- tempfile(fileext = ".xlsx")
  write_workbook(export_sheets(st, m), f)
  expect_true(is_lc50_workbook(f))
  st2 <- restore_from_workbook(f)
  expect_equal(st2$treatments, non_blank(st$treatments, "treatment"), ignore_attr = TRUE)
  expect_equal(st2$controls, non_blank(st$controls, "control"), ignore_attr = TRUE)
  expect_equal(st2$meta$experiment_name, st$meta$experiment_name)
  expect_gt(st2$next_id$T, max(as.integer(sub("T", "", st$treatments$row_id))))
})

test_that("raw CSV export re-imports with controls separated", {
  st <- load_example("grouped")
  f <- tempfile(fileext = ".csv")
  export_raw_csv(st, f)
  src <- read_source(f)
  imp <- apply_mapping(src$data, guess_mapping(names(src$data)), src$text_typed, new_state())
  expect_equal(imp$treatments$dead, st$treatments$dead)
  expect_equal(nrow(imp$controls), 1)
  expect_equal(imp$controls$dead, st$controls$dead)
})

test_that("export includes all rows unless filtered rows explicitly requested", {
  st <- load_example("grouped")
  sh <- export_sheets(st, validate_dataset(st))
  expect_equal(nrow(sh$treatments_raw), nrow(st$treatments))
  sh2 <- export_sheets(st, validate_dataset(st), visible_ids = st$treatments$row_id[1:2])
  expect_equal(nrow(sh2$treatments_raw), 2)
})

test_that("several control records are combined into the single control", {
  p <- pool_controls(ct_df(c(10, 10, 12), c(0, 1, 2)))
  expect_equal(nrow(p), 1)
  expect_equal(c(p$total, p$dead), c("32", "3"))
  expect_match(p$notes, "Pooled from 3")
  expect_null(pool_controls(ct_df(c(10, 10), c(0, 15))))      # invalid -> refuse, no guessing
  df <- data.frame(record_type = c("control", "control", "treatment"), concentration = c("0", "0", "1"),
                   total = c("10", "10", "20"), dead = c("1", "0", "5"), stringsAsFactors = FALSE)
  imp <- apply_mapping(df, guess_mapping(names(df)), NULL, new_state())
  expect_equal(nrow(imp$controls), 1)
  expect_true(imp$control_pooled)
})

test_that("a new dataset starts with empty rows and is Empty", {
  st <- new_state()
  expect_equal(nrow(st$treatments), 5)
  expect_equal(readiness(st, validate_dataset(st))$status, "empty")
})
