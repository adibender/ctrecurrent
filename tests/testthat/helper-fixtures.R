## Small, hand-countable camera-trap fixtures.
##
## Every expectation in test-invariants.R is derived from the documented contract of
## ct_to_recurrent() -- "creates a survey after each observation of the primary species" --
## and never from the function's own output. That distinction is the point: the assertion
## dim(recu) == c(221, 11) in test-trafo.R was copied from a run of the implementation, so
## it froze the behaviour instead of checking it.

T0 <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC")

#' Build a one-site fixture from day offsets and species names
#' @param days numeric offsets in days from T0
#' @param species character vector of the same length
#' @param site single site id, or a vector of the same length
ct_fixture <- function(days, species, site = "A") {
  stopifnot(length(days) == length(species))
  data.frame(
    Site     = if (length(site) == 1L) rep(site, length(days)) else site,
    DateTime = T0 + days * 86400,
    Species  = species,
    stringsAsFactors = FALSE)
}

## (1) One event, then the next primary observation ends the survey; a second primary
##     observation with nothing after it; a third whose only secondary lies beyond the window.
fx_mixed <- ct_fixture(
  days    = c(0, 1, 2, 3, 5, 20),
  species = c("Deer", "Coyote", "Deer", "Bear", "Deer", "Coyote"))

## (2) The secondary species never appears at all.
fx_no_secondary <- ct_fixture(
  days    = c(0, 2, 4),
  species = c("Deer", "Deer", "Bear"))

## (3) Two sites, so that survey ids must not run across site boundaries.
fx_two_sites <- rbind(
  ct_fixture(c(0, 1, 3), c("Deer", "Coyote", "Deer"),  site = "A"),
  ct_fixture(c(0, 2, 4), c("Deer", "Deer",   "Coyote"), site = "B"))

## (4) Several observations recorded in the same second.
fx_ties <- ct_fixture(
  days    = c(0, 1, 1, 1, 4),
  species = c("Deer", "Coyote", "Coyote", "Coyote", "Bear"))

## (5) Secondary observations before the first primary one, which have no survey to belong to.
fx_leading_secondary <- ct_fixture(
  days    = c(0, 1, 2, 3),
  species = c("Coyote", "Coyote", "Deer", "Coyote"))

#' Number of surveys the contract requires for a data set
#'
#' One per observation of the primary species, within the survey window.
n_expected_surveys <- function(data, primary, survey_end_date = NULL,
                               species_var = "Species", datetime_var = "DateTime") {
  if (is.null(survey_end_date)) survey_end_date <- max(data[[datetime_var]])
  sum(as.character(data[[species_var]]) %in% primary &
      data[[datetime_var]] <= survey_end_date)
}

#' Run the transformation with the fixture defaults
recu <- function(data, primary = "Deer", secondary = "Coyote", tertiary = "Bear",
                 survey_duration = 10, ...) {
  ct_to_recurrent(data, primary, secondary, tertiary = tertiary,
                  survey_duration = survey_duration, ...)
}
