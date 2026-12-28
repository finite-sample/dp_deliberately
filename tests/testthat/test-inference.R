test_that("survey inference agrees with an independent paired-mean calculation", {
  skip_if_not_installed("survey")
  x <- survey_fixture()
  x$tables$sampling <- data.frame(
    event_id = "e",
    person_id = paste0("p", 1:4),
    weight = 1,
    psu = paste0("p", 1:4),
    stratum = "all"
  )
  m <- survey_metrics(x, list(), audit_config(probability_sample = TRUE))
  changes <- c(.2, .1, 0, -.1)
  se <- stats::sd(changes) / 2
  expect_equal(m$estimate, mean(changes))
  expect_equal(m$se, se)
  expect_equal(m$lower, mean(changes) - stats::qt(.975, 3) * se)
  expect_true(is.na(survey_metrics(x, list(), audit_config())$estimate))
})

test_that("unsupported randomization and incomplete rosters are not permuted", {
  x <- example_deliberation()
  x$tables$randomization$mechanism <- "unknown"
  m <- group_metrics(x, list(), quick_config())
  expect_true(all(is.na(m$p_value)))
  x$tables$randomization$mechanism <- "complete_fixed_sizes"
  x$tables$responses$value[1] <- NA_real_
  m <- group_metrics(x, list(), quick_config())
  row <- m[m$analysis == "randomization" & m$item_id == "support", ]
  expect_true(is.na(row$p_value))
})

test_that("blocked assignment tests reproduce the null and preserve random state", {
  x <- example_deliberation()
  x$tables$randomization$mechanism <- "blocked_fixed_sizes"
  x$tables$assignments$block <- rep(c("a", "b"), 8)
  set.seed(42)
  before <- .Random.seed
  a <- group_metrics(x, list(), quick_config())
  b <- group_metrics(x, list(), quick_config())
  expect_identical(a, b)
  expect_identical(before, .Random.seed)
  expect_true(all(a$p_value[a$analysis == "randomization"] == 1))
})

test_that("normal paired intervals have expected coverage in a known-truth simulation", {
  coverage <- with_seed(
    77,
    replicate(500, {
      delta <- stats::rnorm(30, .2, .5)
      ci <- mean(delta) +
        c(-1, 1) * stats::qt(.975, 29) * stats::sd(delta) / sqrt(30)
      ci[1] <= .2 && ci[2] >= .2
    })
  )
  expect_gt(mean(coverage), .92)
  expect_lt(mean(coverage), .98)
  plan <- detectable_change(100, .5)
  expect_equal(plan$se, .05)
  expect_equal(plan$half_width, stats::qnorm(.975) * .05)
  expect_error(detectable_change(1, .5), "Invalid")
})

test_that("detectable change attains the requested two-sided normal power", {
  for (power in c(.01, .05)) {
    expect_equal(detectable_change(100, 1, power = power)$detectable_change, 0)
  }
  targets <- data.frame(
    alpha = c(.05, .05, .2, .05, .01),
    power = c(.050001, .1, .5, .8, .99)
  )
  for (i in seq_len(nrow(targets))) {
    plan <- detectable_change(
      100,
      .5,
      design_effect = 2,
      power = targets$power[i],
      alpha = targets$alpha[i]
    )
    expect_gt(plan$detectable_change, 0)
    # The squared shifted standard normal has a noncentral chi-squared law.
    achieved <- stats::pchisq(
      stats::qchisq(1 - targets$alpha[i], df = 1),
      df = 1,
      ncp = (plan$detectable_change / (.5 * sqrt(2 / 100)))^2,
      lower.tail = FALSE
    )
    expect_equal(achieved, targets$power[i])
  }
})

test_that("out-of-fold AUC handles ties and unknown selection", {
  expect_equal(auc_score(c(0, 1, 0, 1), rep(.5, 4)), .5)
  expect_equal(auc_score(c(0, 0, 1, 1), c(.1, .2, .8, .9)), 1)
  expect_true(is.na(auc_score(rep(1, 4), rep(.5, 4))))
  d <- data.frame(
    attended = c(FALSE, TRUE, FALSE, TRUE),
    age = c(20, 30, 40, 50)
  )
  expect_true(is.na(attendance_auc(d, character(), 1)$value))
})

test_that("attendance ranking compares scores from the same fitted model", {
  # The folds contain (2,1), (1,1), (1,1), (1,1), (1,1) attenders and nonattenders.
  # Pooled predictions yield 13/30 even though every within-fold comparison ties.
  d <- data.frame(attended = rep(c(TRUE, FALSE), c(6, 5)), x = 1)
  expect_equal(attendance_auc(d, "x", 1)$value, 0.5)
  expect_equal(attendance_auc(d, "x", 2)$value, 0.5)
  # Training means in fold three both equal 10. Its four pairs must tie.
  # The five folds contribute 2/6, 2/4, 2/4, 2/4 and 0/4 concordant pairs.
  d <- data.frame(
    attended = rep(c(TRUE, FALSE), c(11, 10)),
    x = c(1, 15, 11, 8, 14, 19, 4, 21, 13, 10, 3, 18, 6, 17, 9, 16, 5, 12, 2, 7, 20)
  )
  expect_equal(attendance_auc(d, "x", 1)$value, 8 / 22)
  expect_error(audit_config(baseline_predictors = "attended"), "attended")
})

test_that("weighted benchmarks require a sampling table", {
  x <- example_deliberation()
  x$tables$sampling <- NULL
  expect_error(audit_dp(x, config = audit_config(weighted = TRUE)), "sampling table")
})

test_that("missing recruitment stages have their own count", {
  x <- example_deliberation()
  x$tables$recruitment$stage <- c(rep("invited", 10), rep("advanced", 9), NA)
  m <- audit_dp(x, config = quick_config())$metrics
  stages <- m[m$metric == "recruitment_stage_count", ]
  expect_equal(stages$estimate[match(c("invited", "advanced", NA), stages$detail)], c(10, 9, 1))
  expect_equal(sum(stages$estimate), nrow(x$tables$recruitment))
})

test_that("tiny attendance folds keep ties and require every prediction", {
  d <- data.frame(attended = rep(c(TRUE, FALSE), each = 2), x = 1)
  expect_equal(attendance_auc(d, "x", 1)$value, 0.5)
  d$x <- factor(seq_len(4))
  expect_true(is.na(attendance_auc(d, "x", 1)$value))
})
