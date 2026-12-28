compare_distortions <- function(metric, expected, got, roster) {
  keys <- c("event_id", "group_id", "item_id")
  stopifnot(
    !anyNA(expected[keys]), !anyDuplicated(expected[keys]),
    !anyNA(got[keys]), !anyDuplicated(got[keys]),
    !any(is.infinite(expected$expected)), !any(is.infinite(got$estimate)),
    !any(is.nan(expected$expected)), !any(is.nan(got$estimate)),
    nrow(dplyr::anti_join(expected, got, by = keys)) == 0L,
    nrow(dplyr::anti_join(roster, got, by = keys)) == 0L,
    nrow(dplyr::anti_join(got, roster, by = keys)) == 0L
  )
  # The education table omits groups without both baseline education categories.
  extra <- dplyr::anti_join(got, expected, by = keys)
  if (nrow(extra)) {
    stopifnot(
      metric == "D", all(extra$status == "unassessable"),
      all(is.na(extra$estimate))
    )
  }
  joined <- dplyr::left_join(expected, got, by = keys, relationship = "one-to-one")
  stopifnot(identical(is.na(joined$expected), is.na(joined$estimate)))
  difference <- max(abs(joined$expected - joined$estimate), na.rm = TRUE)
  stopifnot(is.finite(difference), difference < 1e-10)
  data.frame(
    metric = metric,
    pairs = nrow(joined),
    finite = sum(is.finite(joined$estimate)),
    additional_undefined = nrow(extra),
    max_absolute_difference = difference
  )
}
