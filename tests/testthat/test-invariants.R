## Invariants of ct_to_recurrent(), derived from its documented contract.
##
## Fixtures and helpers live in helper-fixtures.R.

# ---------------------------------------------------------------- completeness ----

test_that("every observation of the primary species yields exactly one survey", {

  for (nm in c("fx_mixed", "fx_no_secondary", "fx_two_sites", "fx_ties",
               "fx_leading_secondary")) {
    d <- get(nm)
    out <- recu(d)
    expect_equal(
      dplyr::n_distinct(out$survey_id),
      n_expected_surveys(d, "Deer"),
      info = nm)
  }
})

test_that("surveys without any event are kept and censored", {

  out <- recu(fx_no_secondary)

  # Two Deer observations, no Coyote anywhere: two surveys, one censoring row each.
  expect_equal(dplyr::n_distinct(out$survey_id), 2L)
  expect_equal(nrow(out), 2L)
  expect_true(all(out$event == 0))
})

test_that("the primary species is not required to be followed by a secondary one", {

  # Same data, but with one Coyote added after the first Deer. The second survey must
  # survive either way; only the first one gains an event.
  with_event <- recu(rbind(fx_no_secondary, ct_fixture(1, "Coyote")))
  expect_equal(dplyr::n_distinct(with_event$survey_id), 2L)
  expect_equal(sum(with_event$event == 1), 1L)
})

test_that("survey ids do not run across sites", {

  out <- recu(fx_two_sites)
  per_site <- tapply(out$survey_id, out$Site, dplyr::n_distinct)
  expect_equal(as.integer(per_site[["A"]]), 2L)
  expect_equal(as.integer(per_site[["B"]]), 2L)
  expect_equal(dplyr::n_distinct(out$survey_id), 4L)
})

test_that("secondary observations before the first primary one are dropped", {

  out <- recu(fx_leading_secondary)
  # One Deer observation, so one survey; the two leading Coyotes belong to no survey.
  expect_equal(dplyr::n_distinct(out$survey_id), 1L)
  expect_equal(sum(out$event == 1), 1L)
})

# ------------------------------------------------------------------ well-formed ----

test_that("every survey is a contiguous, strictly increasing interval sequence", {

  out <- recu(fx_mixed)
  expect_false(anyNA(out$t.start))
  expect_false(anyNA(out$t.stop))
  expect_true(all(out$t.stop > out$t.start))

  by_survey <- split(out[order(out$t.start), ], out$survey_id[order(out$t.start)])
  for (s in by_survey) {
    expect_equal(s$t.start[1], 0, info = s$survey_id[1])
    if (nrow(s) > 1L)
      expect_equal(s$t.start[-1], s$t.stop[-nrow(s)], info = s$survey_id[1])
  }
})

test_that("no interval extends beyond survey_duration", {

  for (dur in c(1, 7, 30)) {
    out <- recu(fx_mixed, survey_duration = dur)
    expect_lte(max(out$t.stop), dur + 1e-8)
  }
})

test_that("each survey ends in exactly one censoring row, and it comes last", {

  for (nm in c("fx_mixed", "fx_no_secondary", "fx_two_sites", "fx_ties")) {
    out <- recu(get(nm))
    by_survey <- split(out, out$survey_id)
    for (s in by_survey) {
      expect_equal(sum(s$event == 0), 1L, info = paste(nm, s$survey_id[1]))
      expect_equal(s$event[which.max(s$t.stop)], 0, info = paste(nm, s$survey_id[1]))
    }
  }
})

test_that("enum numbers the rows of a survey consecutively from one", {

  out <- recu(fx_ties)
  by_survey <- split(out[order(out$t.start), ], out$survey_id[order(out$t.start)])
  for (s in by_survey)
    expect_equal(as.integer(s$enum), seq_len(nrow(s)), info = s$survey_id[1])
})

test_that("event is binary and censoring rows carry no event", {

  out <- recu(fx_mixed)
  expect_true(all(out$event %in% c(0, 1)))
})

test_that("simultaneous observations are separated rather than collapsed", {

  # Three Coyotes in the same second after one Deer: three events, not one.
  out <- recu(fx_ties)
  expect_equal(sum(out$event == 1), 3L)
  expect_true(all(diff(sort(out$t.stop)) > 0))
})

# --------------------------------------------------------------- time semantics ----

test_that("DateTime agrees with t.stop", {

  out <- recu(fx_mixed, survey_duration = 10)
  delta <- as.numeric(difftime(out$DateTime, out$datetime_primary, units = "days"))
  # One second of slack: ties are separated by shifting t.stop by a second.
  expect_equal(delta, out$t.stop, tolerance = 1 / 86400)
})

test_that("time_unit only rescales the time columns", {

  days  <- recu(fx_mixed, survey_duration = 10, time_unit = "days")
  hours <- recu(fx_mixed, survey_duration = 10 * 24, time_unit = "hours")
  expect_equal(nrow(days), nrow(hours))
  expect_equal(days$event, hours$event)
  expect_equal(days$t.stop * 24, hours$t.stop, tolerance = 1e-6)
  expect_equal(days$t.start * 24, hours$t.start, tolerance = 1e-6)
})

test_that("the result does not depend on the order of the input rows", {

  set.seed(1)
  shuffled <- fx_mixed[sample(nrow(fx_mixed)), ]
  a <- recu(fx_mixed)[, c("survey_id", "t.start", "t.stop", "event")]
  b <- recu(shuffled)[, c("survey_id", "t.start", "t.stop", "event")]
  ord <- function(x) as.data.frame(x[order(x$survey_id, x$t.start), ], row.names = NULL)
  expect_equal(ord(a), ord(b))
})

# -------------------------------------------------------------------- a fixture ----

test_that("the mixed fixture produces the table the contract implies", {

  # Deer on day 0: Coyote on day 1 is an event, the Deer on day 2 ends the survey.
  # Deer on day 2: the Bear on day 3 ends it after one day, with no event.
  # Deer on day 5: the only Coyote is on day 20, past the 10-day window, so the survey
  #                is censored at day 10 with no event.
  out <- recu(fx_mixed, survey_duration = 10)
  out <- out[order(out$datetime_primary, out$t.start), ]

  expect_equal(nrow(out), 4L)
  expect_equal(out$t.start, c(0, 1, 0, 0))
  expect_equal(out$t.stop,  c(1, 2, 1, 10))
  expect_equal(out$event,   c(1, 0, 0, 0))
  expect_equal(dplyr::n_distinct(out$survey_id), 3L)
})

# ----------------------------------------------------------------- real data set ----

test_that("murphy: one survey per Deer observation", {

  tertiary <- c("Fawn", "Bear", "Bobcat", "Human", "Motorized")
  end_date <- max(murphy$DateTime)
  out <- ct_to_recurrent(murphy, "Deer", "Coyote", tertiary = tertiary,
                         survey_end_date = end_date, survey_duration = 30)

  expect_equal(
    dplyr::n_distinct(out$survey_id),
    n_expected_surveys(murphy, "Deer", end_date))
})

test_that("murphy: the number of events never exceeds the Coyote observations", {

  tertiary <- c("Fawn", "Bear", "Bobcat", "Human", "Motorized")
  end_date <- max(murphy$DateTime)
  out <- ct_to_recurrent(murphy, "Deer", "Coyote", tertiary = tertiary,
                         survey_end_date = end_date, survey_duration = 30)

  expect_lte(sum(out$event == 1), sum(as.character(murphy$Species) == "Coyote"))
})

test_that("murphy: every survey is well formed", {

  tertiary <- c("Fawn", "Bear", "Bobcat", "Human", "Motorized")
  end_date <- max(murphy$DateTime)
  out <- ct_to_recurrent(murphy, "Deer", "Coyote", tertiary = tertiary,
                         survey_end_date = end_date, survey_duration = 30)

  expect_false(anyNA(out$t.start))
  expect_false(anyNA(out$t.stop))
  expect_true(all(out$t.stop > out$t.start))
  expect_lte(max(out$t.stop), 30 + 1e-8)
  expect_equal(
    as.integer(table(out$survey_id[out$event == 0])),
    rep(1L, dplyr::n_distinct(out$survey_id)))
})
