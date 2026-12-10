test_that("mean inference counts sampling units with observed outcomes", {
  skip_if_not_installed("survey")
  d <- data.frame(
    id = 1:10,
    psu = rep(1:5, each = 2),
    y = c(1, 3, 8, rep(NA_real_, 7)),
    w = 1
  )
  x <- studyframe(
    d,
    "id",
    "person",
    "sample",
    sampling = list(sampling_spec(
      "s",
      stages = list(sampling_stage("psu", method = "srs", replacement = "with"))
    )),
    weights = list(weight_spec("main", "w", sampling = "s"))
  )
  result <- estimate_mean(x, "y", "main", missing = "omit")
  direct <- survey::svydesign(ids = ~psu, weights = ~w, data = d)
  observed <- subset(direct, !is.na(y))
  expected <- survey::svymean(~y, observed)
  expect_equal(result$analysis$design_df, 1)
  expect_equal(result$analysis$current_rows, 10L)
  expect_equal(result$analysis$used_rows, 3L)
  expect_equal(result$analysis$missing_rows, 7L)
  expect_equal(coef(result$fit), coef(expected))
  expect_equal(survey::SE(result$fit), survey::SE(expected))
  expect_equal(
    confint(result$fit, df = result$analysis$design_df),
    confint(expected, df = survey::degf(observed))
  )

  view <- x[d$psu != 2, ]
  request <- analysis_request(
    "mean",
    "y",
    weight = "main",
    domain = TRUE,
    missing = "omit"
  )
  checked <- check_analysis(view, request)
  expect_false(checked$ok)
  expect_identical(
    vapply(checked$issues, `[[`, character(1), "code"),
    "design_df_insufficient"
  )
  expect_error(run_analysis(view, request), class = "studyframe_analysis_error")
})

test_that("mean inference counts replicate rank among observed outcomes", {
  skip_if_not_installed("survey")
  d <- data.frame(
    id = 1:5,
    y = c(2, 4, 8, NA, NA),
    w = 1,
    r1 = c(1, 1, 1, 2, 1),
    r2 = c(1, 1, 2, 1, 1),
    r3 = c(1, 1, 1, 1, 2)
  )
  reps <- c("r1", "r2", "r3")
  x <- studyframe(
    d,
    "id",
    "person",
    "replicates",
    weights = list(weight_spec(
      "main",
      "w",
      variance = variance_spec("other", reps, scale = 1, rscales = rep(1, 3))
    ))
  )
  direct <- survey::svrepdesign(
    variables = d,
    weights = d$w,
    repweights = d[reps],
    type = "other",
    combined.weights = TRUE,
    scale = 1,
    rscales = rep(1, 3),
    mse = TRUE
  )
  observed <- subset(direct, !is.na(y))
  expected <- survey::svymean(~y, observed)
  result <- estimate_mean(x, "y", "main", missing = "omit")
  expect_equal(result$analysis$design_df, 1)
  expect_equal(coef(result$fit), coef(expected))
  expect_equal(survey::SE(result$fit), survey::SE(expected))
  expect_equal(
    confint(result$fit, df = result$analysis$design_df),
    confint(expected, df = survey::degf(observed))
  )
})
