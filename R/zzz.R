# Column names created inside the dplyr pipelines of ct_to_recurrent(). Declared at
# top level, which is where R CMD check reads them from; a call inside .onLoad() is too
# late to suppress the "no visible binding" note.
utils::globalVariables(c(
  ".", "sp", "time", "site", "is_break", "block", "last_obs",
  "end_time", "end_reason", "ord", "t", "survey_id", "datetime_primary",
  "Event_type", "t.start", "t.stop", "event", "enum"))

.onLoad <- function(libname, pkgname) {
  if (getRversion() >= "2.5.1") {
    utils::globalVariables(".")
  }
  invisible()
}
