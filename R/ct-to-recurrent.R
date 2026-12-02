

#' Convert camera trap data into a recurrent event format
#'
#' Takes a camera trap dataset as input (site ID, timestamp and species name) and return a recurrent event dataset.
#' The function creates a survey after each observation of the primary species for a defined maximum duration.
#' Within each survey, all the observations of the secondary species are converted into recurrent events.
#' The returned dataframe can be directly used for recurrent event analysis.
#'
#'
#' @param data A dataframe containing the site, the timestamp and the species information
#' @param primary character A vector of one or several species names considered to affect the secondary species
#' @param secondary character(1) Name of the species affected by the primary (only one name allowed).
#' @param tertiary character Names of the species in \code{species_var} that should not be considere primary or secondary.
#' @param survey_end_date Date Date of study end (e.g. "01-01-2001")
#' @param survey_duration numeric(1) Maximum duration of the survey in the unit specified by \code{time_unit} (e.g. \code{7} for 7 days or \code{48} for 48 hours).
#' @param time_unit character(1) Time unit for \code{survey_duration} and the resulting \code{t.start}/\code{t.stop} columns. One of \code{"days"} (default), \code{"hours"}, \code{"mins"}, \code{"secs"}, or \code{"weeks"}.
#' @param species_var character(1) Name of the variable that contains species information.
#' @param datetime_var Name of the variable that contains date time information.
#' @param site_var Name of the variable that contains Site ID.
#'
#'
#' @return A dataframe with one row per recurrent event or censoring time, and one
#' survey per observation of the primary species. The name of the site column is the
#' one given in \code{site_var}, likewise for \code{datetime_var}. Columns:
#' \describe{
#'   \item{Site}{Camera-trap site ID (named as in \code{site_var})}
#'   \item{survey_id}{Survey ID, \code{<site>-<number of the censoring observation>}}
#'   \item{datetime_primary}{Timestamp of the start of the survey, i.e. of the primary species observation}
#'   \item{primary}{Primary species starting the survey}
#'   \item{secondary}{Secondary species, i.e. the species whose observations are the recurrent events}
#'   \item{DateTime}{Timestamp of the row (named as in \code{datetime_var}): the secondary
#'     observation for an event, the end of the survey for a censoring time}
#'   \item{t.start}{Time since the primary observation at the start of the interval}
#'   \item{t.stop}{Time since the primary observation at the event or censoring time}
#'   \item{event}{Binary, 1 = recurrent event, 0 = censoring}
#'   \item{Event_type}{The name of the secondary species for an event, or the reason for
#'     censoring: \code{"Censoring Species"} when a primary or tertiary observation ends
#'     the survey, \code{"CT removed"} when no further observation follows at the site,
#'     \code{"Survey end"} when \code{survey_duration} is reached}
#'   \item{enum}{Row number within the survey}
#' }
#'
#' Covariates attached to the input are not carried through; join them back on
#' \code{site_var} and \code{datetime_var} if needed.
#'
#' A survey runs over the half-open interval \code{[0, survey_duration)}: an observation
#' of the secondary species falling exactly on \code{survey_duration} is counted as the
#' censoring time, not as an event.
#'
#' @import magrittr
#' @import dplyr
#' @import checkmate
#' @importFrom lubridate ymd_hms
#' @importFrom rlang .data :=
#'
#' @export
#'
ct_to_recurrent <- function(
    data,
    primary,
    secondary,
    survey_duration = 10,
    datetime_var    = "DateTime",
    species_var     = "Species",
    site_var        = "Site",
    tertiary        = NULL,
    survey_end_date = NULL,
    time_unit       = "days") {
  
  # Check inputs
  checkmate::assert_data_frame(data)
  checkmate::assert_character(primary, any.missing = FALSE, min.len = 1, unique = TRUE)
  checkmate::assert_string(secondary)
  checkmate::assert_numeric(survey_duration, len = 1, any.missing = FALSE, lower = 0)
  checkmate::assert_choice(time_unit, choices = c("secs", "mins", "hours", "days", "weeks"))
  checkmate::assert_string(datetime_var)
  checkmate::assert_class(data[[datetime_var]], "POSIXt")
  checkmate::assert_string(species_var)
  checkmate::assert_string(site_var)
  
  # Internal copies: avoids any clash with columns called "primary"/"secondary"
  prim <- primary
  sec  <- secondary
  
  if (is.null(tertiary))
    tertiary <- setdiff(unique(data[[species_var]]), c(prim, sec))
  if (is.null(survey_end_date))
    survey_end_date <- max(data[[datetime_var]])
  
  # One second in the chosen unit, used to separate tied timestamps
  eps <- as.numeric(as.difftime(1, units = "secs"), units = time_unit)
  
  # Minimal frame with fixed internal names
  d <- data %>%
    mutate(across(where(is.factor), as.character)) %>%
    transmute(site = .data[[site_var]],
              time = .data[[datetime_var]],
              sp   = .data[[species_var]]) %>%
    filter(sp %in% c(prim, sec, tertiary), time <= survey_end_date) %>%
    arrange(site, time) %>%
    group_by(site) %>%
    mutate(is_break = sp %in% c(prim, tertiary),   # observations that close a survey
           block    = cumsum(is_break),
           last_obs = max(time)) %>%
    ungroup()
  
  # Survey table: ONE row per observation of the primary species
  surveys <- d %>%
    filter(is_break) %>%
    group_by(site) %>%
    mutate(end_time   = lead(time),
           end_reason = ifelse(is.na(end_time),
                               "CT removed",
                               "Censoring Species"),
           end_time   = dplyr::coalesce(end_time, last_obs)) %>%
    ungroup() %>%
    filter(sp %in% prim) %>%
    transmute(site, block,
              survey_id        = paste0(site, "-", block),
              primary          = sp,
              datetime_primary = time,
              end_time, end_reason)
  
  # Recurrent events: secondary observations attached to their survey
  events <- d %>%
    filter(sp == sec) %>%
    inner_join(surveys, by = c("site", "block"))   # drops secondary observations outside any survey
  
  # Stack: start row (temporary) / events / censoring
  rows <- bind_rows(
    surveys %>% mutate(time = datetime_primary, ord = 0L, event = 0L,
                       Event_type = "start"),
    events  %>% mutate(ord = 1L, event = 1L, Event_type = sec),
    surveys %>% mutate(time = end_time, ord = 2L, event = 0L,
                       Event_type = end_reason)
  ) %>%
    mutate(t = as.numeric(difftime(time, datetime_primary, units = time_unit))) %>%
    # Truncate at the maximum duration: events at or beyond it are dropped and
    # the censoring row is pulled back to survey_duration
    filter(!(ord == 1L & t >= survey_duration)) %>%
    mutate(Event_type = ifelse(ord == 2L & t > survey_duration,
                               "Survey end", Event_type),
           t          = ifelse(ord == 2L, pmin(t, survey_duration), t))
  
  # t.start / t.stop, then tidy up
  rows %>%
    arrange(site, datetime_primary, survey_id, t, ord) %>%
    group_by(survey_id, t) %>%
    mutate(t.stop = t + (row_number() - 1) * eps) %>%   # ties: shift by one second
    group_by(survey_id) %>%
    mutate(t.start = lag(t.stop),
           enum    = row_number() - 1L) %>%
    ungroup() %>%
    filter(ord > 0L) %>%                                # drop the start row
    # Recompute the timestamp of "Survey end" censoring rows, keeping POSIXct
    mutate(time = dplyr::if_else(
      Event_type == "Survey end",
      datetime_primary + as.difftime(survey_duration, units = time_unit),
      time)) %>%
    transmute(!!site_var := site,
              survey_id,
              datetime_primary,
              primary,
              secondary = sec,
              !!datetime_var := time,
              t.start, t.stop, event, Event_type, enum)
}