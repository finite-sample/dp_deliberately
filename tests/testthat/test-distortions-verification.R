test_that("the historical comparison covers every group and item in both directions", {
  source(system.file("examples", "compare-distortions.R", package = "deliberately"),
         local = TRUE)
  roster <- data.frame(event_id = "poll", group_id = c("a", "b", "c"), item_id = "item")
  expected <- transform(roster[1:2, ], expected = c(0.2, NA))
  got <- transform(roster, estimate = c(0.2, NA, NA),
                   status = c("computed", "unassessable", "unassessable"))
  check <- function(x, metric = "D") compare_distortions(metric, expected, x, roster)
  expect_equal(check(got[3:1, ])$additional_undefined, 1)
  expect_error(check(got, "P"))
  expect_error(check(got[-1, ]))
  expect_error(check(got[-3, ]))
  expect_error(check(rbind(got, got[3, ])))
  expect_error(check(transform(got, group_id = c("a", "b", "d"))))
  expect_error(check(transform(got, estimate = c(0.2, NA, 0))))
  expect_error(check(transform(got, estimate = c(0.2, 0, NA))))
  expect_error(check(transform(got, estimate = c(0.3, NA, NA))))
})
