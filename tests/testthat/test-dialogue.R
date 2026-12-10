test_that("participation includes silent attendees and matches hand calculations", {
  x <- example_deliberation()
  m <- participation_metrics(x, list(), quick_config())
  expect_equal(estimate_of(m, "max_speaker_share"), 15 / 55)
  expect_equal(estimate_of(m, "talk_gini"), 15 / 220)
  expect_equal(estimate_of(m, "silent_fraction"), 0)
  x$tables$turns <- x$tables$turns[x$tables$turns$turn_id != "s1t1", ]
  m <- participation_metrics(x, list(), quick_config())
  expect_equal(estimate_of(m, "silent_fraction"), .25)
  expect_equal(estimate_of(m, "talk_gini"), .25)
})

test_that("partial recordings do not classify silence; word shares survive missing timing", {
  x <- example_deliberation()
  x$tables$coverage$end <- 100
  m <- participation_metrics(x, list(), quick_config())
  expect_true(all(is.na(m$estimate[m$metric == "silent_fraction"])))
  x$tables$turns$start <- x$tables$turns$end <- NULL
  m <- participation_metrics(x, list(), quick_config())
  expect_true(any(is.finite(m$estimate[m$metric == "person_word_share"])))
  expect_true(all(is.na(m$estimate[m$metric == "person_seconds"])))
})

test_that("overlap is counted separately and repeated attendee intervals are unioned", {
  expect_equal(
    union_intervals(c(0, 5, 20), c(10, 15, 25)),
    data.frame(start = c(0, 20), end = c(15, 25))
  )
  expect_equal(
    intersection_length(
      union_intervals(c(0, 5), c(10, 15)),
      union_intervals(10, 20)
    ),
    5
  )
  x <- example_deliberation()
  x$tables$turns$start[2] <- 10
  m <- participation_metrics(x, list(), quick_config())
  expect_equal(estimate_of(m, "overlap_pair_seconds"), 5)
  expect_false(any(m$metric == "interruptions"))
})

test_that("overlap and role shares use each speaker's elapsed time", {
  x <- example_deliberation()
  turns <- x$tables$turns
  i <- match(c("s1t1", "s1t2", "s1t3", "s1t4"), turns$turn_id)
  turns$person_id[i] <- c("p01", "p01", "p03", "p04")
  turns$start[i] <- c(5, 10, 12, 14)
  turns$end[i] <- c(20, 18, 16, 19)
  x$tables$turns <- turns
  result <- audit_dp(x, config = quick_config())$metrics
  expect_equal(estimate_of(result, "overlap_pair_seconds"), 4 + 5 + 2)
  expect_equal(
    estimate_of(result, "moderator_talk_share"),
    10 / (15 + 4 + 5 + 10 + 15)
  )
  expect_equal(
    estimate_of(result, "expert_talk_share"),
    15 / (15 + 4 + 5 + 10 + 15)
  )

  x$tables$turns$person_id[i[1:2]] <- "m1"
  moderator <- audit_dp(x, config = quick_config())$metrics
  expect_equal(estimate_of(moderator, "moderator_talk_share"), 25 / 49)

  x$tables$turns$end[i[1:2]] <- c(10, 20)
  adjacent <- audit_dp(x, config = quick_config())$metrics
  expect_equal(estimate_of(adjacent, "overlap_pair_seconds"), 11)
  expect_equal(estimate_of(adjacent, "overlap_pair_seconds", group = "g2"), 0)
})

test_that("unknown speakers prevent misleading participant shares", {
  x <- example_deliberation()
  x$tables$turns$person_id[1] <- NA_character_
  m <- participation_metrics(x, list(), quick_config())
  expect_true(is.na(estimate_of(m, "max_speaker_share")))
  expect_equal(estimate_of(m, "unknown_speaker_turns"), 1)
  moderator <- m[m$metric == "moderator_talk_share" & m$group_id == "g1", ]
  expect_true(is.na(moderator$estimate))
  expect_equal(moderator$denominator, 80)
})

test_that("annotations distinguish absent, missing, conflicting and adjudicated codes", {
  x <- example_deliberation()
  m <- exchange_metrics(x, list(), quick_config())
  expect_equal(estimate_of(m, "reason_giving"), 1)
  expect_equal(estimate_of(m, "evidence_giving"), .25)
  expect_equal(estimate_of(m, "counterargument_response_rate"), 1)
  target <- x$tables$annotations[
    x$tables$annotations$target_id == "s1t1" &
      x$tables$annotations$code == "reason_level",
  ]
  target$annotation_id <- "conflict"
  target$coder <- "other"
  target$value <- "0"
  x$tables$annotations <- rbind(x$tables$annotations, target)
  m <- exchange_metrics(x, list(), quick_config())
  row <- m[m$group_id == "g1" & m$metric == "reason_giving", ]
  expect_equal(row$n, 3)
  expect_equal(row$coverage, .75)
  target$annotation_id <- "adjudication"
  target$review_status <- "adjudicated"
  x$tables$annotations <- rbind(x$tables$annotations, target)
  m <- exchange_metrics(x, list(), quick_config())
  expect_equal(estimate_of(m, "reason_giving"), .75)
})

test_that("missing response links do not establish ignored counterarguments", {
  x <- example_deliberation()
  x$tables$links <- NULL
  x$tables$annotations <- x$tables$annotations[
    x$tables$annotations$code != "response_observed",
  ]
  m <- exchange_metrics(x, list(), quick_config())
  expect_true(all(is.na(m$estimate[
    m$metric == "counterargument_response_rate"
  ])))
})

test_that("argument coverage distinguishes lower bounds from completed coding", {
  x <- example_deliberation()
  m <- argument_metrics(x, list(), quick_config())
  expect_true(all(m$estimate[m$metric == "argument_coverage"] == 1))
  x$tables$turns$argument_coding_complete <- FALSE
  m <- argument_metrics(x, list(), quick_config())
  expect_true(all(is.na(m$estimate[m$metric == "argument_coverage"])))
  expect_true(all(m$estimate[m$metric == "argument_coverage_lower_bound"] == 1))
  x$tables$materials$available_at <- 200
  m <- argument_metrics(x, list(), quick_config())
  expect_true(all(m$estimate[m$metric == "briefing_argument_coverage"] == 0))
})

test_that("opposing exposure requires attendance overlap and reviewed arguments", {
  x <- example_deliberation()
  m <- exposure_metrics(x, list(), quick_config())
  expect_true(all(m$estimate == 1))
  x$tables$attendance$enter <- 90
  m <- exposure_metrics(x, list(), quick_config())
  expect_true(all(m$estimate == 0))
  x$tables$arguments$reviewed <- FALSE
  m <- exposure_metrics(x, list(), quick_config())
  expect_true(all(is.na(m$estimate)))
})
