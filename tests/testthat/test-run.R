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
