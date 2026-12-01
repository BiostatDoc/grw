study_metrics <- function(rc, period) {
  has_event <- !is.na(rc$ae_event) & rc$ae_event != ""
  reported <- rc[has_event & in_period(rc$ae_onset, period, "cumulative"), ]
  adverse_events <- tibble::tibble(
    .key = reported$record_id,
    site = reported$site,
    participant = reported$record_id,
    event = reported$ae_event,
    onset = parse_redcap_date(reported$ae_onset)
  )

  list(
    values = list(
      PERIOD_LABEL = period$label,
      ENROLLED_CUM = count_in_period(rc, .data$enroll_date, period, "cumulative"),
      ENROLLED_MONTH = count_in_period(rc, .data$enroll_date, period, "month"),
      FIRST_ENROLLED = first_date(parse_redcap_date(rc$enroll_date))
    ),
    tables = list(AE = adverse_events)
  )
}
