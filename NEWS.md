# ctrecurrent 0.2.1

- The example vignette is updated to the corrected `ct_to_recurrent()`. Its
  interpretation was based on the output of 0.1.x and overstated the results: the
  hazard of coyote occurence decreases only slightly after a deer sighting, with wide
  confidence bands, and landscape (`matrix`) shows a moderate effect that weakens once
  site-level differences are taken into account.
- The vignette now reports how surveys end and how long they last. Most surveys end
  with the next primary or tertiary observation long before `survey_duration`, and
  most contain no observation of the secondary species.
- Fixed axis labels in the vignette: the plots show the hazard, not the log-hazard,
  and the hazard-ratio label was missing a parenthesis. Fixed the function name in the
  introduction (`ct_to_recurrent`).

# ctrecurrent 0.2.0

## Surveys without a secondary observation were dropped

`ct_to_recurrent()` returned a survey only for those observations of the primary
species that were followed by an observation of the secondary species before the
survey ended, although the documentation states that a survey is created after each
observation of the primary species.

Dropping those surveys removes exposure time during which no event occurred, without
removing any events, so the event rate can be overestimated; by how much depends on
how often the secondary species did not appear. **Releases 0.1.0 to 0.1.4 are
affected; earlier analyses should be re-run.**

Surveys are now built from the observations of the primary species, and every survey
carries its own censoring row.

## Other changes

- Censoring rows of type "Survey end" carried the timestamp of the discarded late
  observation in the `DateTime` column instead of `datetime_primary + survey_duration`,
  so `DateTime` and `t.stop` contradicted each other. Fixed.
- `Event_type` is returned again. It has been documented since the first release but
  was dropped from the output: `"Censoring Species"` when a primary or tertiary
  observation ends the survey, `"CT removed"` when no further observation follows at
  the site, `"Survey end"` when `survey_duration` is reached, and otherwise the name
  of the secondary species.
- A survey now runs over the half-open interval `[0, survey_duration)`. An observation
  of the secondary species falling exactly on `survey_duration` is the censoring time
  rather than an event.
- Ties in timestamps are separated by one second per additional row, which also works
  for three or more simultaneous observations.
- The `status` column is no longer returned. It was constant zero and carried no
  information; `reda::Recur()` treats an unspecified `terminal` argument the same way.
- `@return` no longer claims that covariates attached to the input are carried
  through; they are not, and never were. Join them back on the site and timestamp
  columns.
- New test file `test-invariants.R` checks the documented contract -- one survey per
  observation of the primary species, one censoring row per survey, contiguous
  intervals within `survey_duration`, `DateTime` consistent with `t.stop`, invariance
  to input row order -- rather than freezing the output of a particular run, which is
  what the previous test did and why the defect went unnoticed.

# ctrecurrent 0.1.4

- Fixed duplicate censoring rows when a secondary observation is immediately followed by a tertiary/censoring species. Censoring rows are now built from a clean pre-computed snapshot (`next_species`/`next_time`) rather than via `lead()` on the mutated data (#10).
- Added regression test for the duplicate censoring row scenario.

# ctrecurrent 0.1.3

- Added `R-CMD-check` GitHub Actions workflow to run tests and `R CMD check` on push/PR across Ubuntu, Windows, and macOS.

# ctrecurrent 0.1.2

- Added `time_unit` argument to `ct_to_recurrent()` to support time scales other than days (e.g. `"hours"`, `"mins"`, `"weeks"`). `survey_duration` and the resulting `t.start`/`t.stop` columns are interpreted in the chosen unit (#8).
- Added input validation via `checkmate` assertions to `ct_to_recurrent()` (#6).
- Added tests for `time_unit` scaling consistency and input validation.
- Fixed clipped x-axis labels in vignette two-panel plot (increased `fig.width`).
- Suppressed package startup messages in vignette.
