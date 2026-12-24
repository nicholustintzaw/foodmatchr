test_that("fm_name_key keeps letters of any script and digits", {
  expect_identical(
    fm_name_key(c("Rice, white (raw)", "  Teff-flour ", "B\u00e1nh m\u00ec 2")),
    c("rice white raw", "teff flour", "b\u00e1nh m\u00ec 2")
  )
})

test_that("fm_namesim gives similarity and word share", {
  s <- fm_namesim(c("rice", "abc", ""), c("rice white", "abd", ""))
  expect_equal(s$similarity[2], 1 - 1 / 3, tolerance = 1e-12)
  expect_identical(s$token[1], 1)
  expect_true(is.na(s$similarity[3]))
  expect_true(is.na(s$token[3]))
  expect_identical(
    fm_namesim("Rice,  White", "rice white", clean = TRUE)$similarity, 1
  )
})

test_that("fm_nearest picks the most similar name, ties by code", {
  q <- data.frame(id = c("9", "8"), name = c("Tea leaves", "Coffee"))
  r <- data.frame(id = c("2", "1"), name = c("Tea, leaves", "Coffee"))
  out <- fm_nearest(q, r, code = "id", name = "name")
  expect_named(out, c("id", "best_id", "best_name", "similarity", "token"))
  expect_identical(out$best_id, c("1", "2"))
  expect_identical(out$similarity, c("1.0000", "1.0000"))
  expect_identical(nrow(fm_nearest(q[0, ], r, "id", "name")), 0L)
})

test_that("fm_flag_share counts records and units by group", {
  d <- data.frame(module = c("A", "A", "B", "B"), outlet = c(1, 2, 1, 1),
                  other = c(1, 0, 0, 1))
  out <- fm_flag_share(d, "module", "outlet", "other", group_name = "fe_module",
                       flag_label = "other", unit_label = "outlet",
                       all_label = "All modules")
  expect_named(out, c("fe_module", "n_records", "n_records_other",
                      "pct_records_other", "n_outlets", "n_outlets_other",
                      "pct_outlets_other"))
  expect_identical(out$fe_module, c("A", "B", "All modules"))
  expect_identical(out$pct_records_other, c("50.0", "50.0", "50.0"))
  expect_identical(out$n_outlets_other, c(1L, 1L, 1L))
})

test_that("fm_format_num and fm_write_csv", {
  expect_identical(fm_format_num(c(0.1875, NA), 3), c("0.188", ""))
  f <- tempfile(fileext = ".csv")
  fm_write_csv(data.frame(a = c("x", NA)), f)
  expect_identical(readLines(f), c('"a"', '"x"', ""))
  # whole numbers never in scientific notation (Stata writes 100000)
  sp <- getOption("scipen")
  fm_write_csv(data.frame(code = c(100000, 2048, NA),
                          share = c(0.5, 0.25, 1)), f)
  expect_identical(readLines(f),
                   c('"code","share"', "100000,0.5", "2048,0.25", ",1"))
  # option restored
  expect_identical(getOption("scipen"), sp)
})

test_that("fm_run_match writes results with trace columns", {
  d <- tempfile(); dir.create(d)
  q <- data.frame(code = c("q1", "q2"), name = c("Rice, white, raw", "Zzzz"))
  r <- data.frame(code = c("r1", "r2"), name = c("White rice", "Banana"))
  capture.output({
    m <- fm_run_match(q, r, "code", "name", "code", "name", out_dir = d,
                      workbook = NULL, labels = c("diet", "fe"),
                      query_trace = data.frame(code = c("q1", "q2"),
                                               item = c("I1", "I2")),
                      ref_trace = data.frame(code = c("r1", "r2"),
                                             fe_label = c("L1", "L2")),
                      identity_min = 0.35, k = 5)
  })
  expect_true(all(file.exists(file.path(d, "results", c(
    "step1_facets_diet.csv", "step1_facets_fe.csv",
    "step2_candidates.csv", "step2_candidates.rds",
    "step2_no_identity_match.csv"
  )))))
  ca <- read.csv(file.path(d, "results", "step2_candidates.csv"))
  expect_identical(names(ca)[1:6], c("query_code", "query_name", "item",
                                     "ref_code", "ref_name", "fe_label"))
  expect_identical(ca$item[ca$query_code == "q1"][1], "I1")
})
