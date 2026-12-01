# grw implementation plan

Last updated: 2026-12-01

grw fills a tagged Word template with values from REDCap and from one Excel workbook, and
prints new or changed values in red. It is built for a monthly clinical trial safety and
enrollment report, but nothing in the package is specific to one study. Work is tracked as
Jira cards in project GRW; each card is one pull request.

## Decisions

| Topic | Decision |
|---|---|
| Language | An R package, `grw` |
| Red text | Each value is compared with the previous month's saved snapshot. New or changed values are red; on the first report everything is red. Overrides (`always`, `never`) can be set per tag, per row field (`AE.site`) or per table (`AE`). |
| Local inputs | One Excel workbook per study. Wording that never changes goes straight into the template. |
| Study files | Each study's template, workbook, `metrics.R`, credentials, snapshots and outputs live in a private study folder outside this repo. The repo holds only the engine and a made-up example study. |
| REDCap definitions | Each study defines its own metrics in R (`metrics.R`), using grw's helpers. |
| Empty repeating table | One blank row is left. |
| Rounding | Studies round numbers (e.g. percentages) in `metrics.R`; `format_value()` prints them as given. |
| Date locale | Not handled; reports are built on US-locale machines. |
| Check boxes | ☒ (U+2612) and ☐ (U+2610). |

## Study folder

```
<study_dir>/
  template.docx    tagged Word template
  study.xlsx       sheet "values": key | value | color (blank, always, never)
                   one sheet per repeating table, named by table id, with a .key column
                   optional sheet "ae_body_system": ae_key | body_system | preferred_term
                   sheets starting with "_" are ignored
  metrics.R        study_metrics(rc, period) -> list(values = <named list>,
                                                     tables = <named list of tibbles>)
  .Renviron        REDCAP_URI, REDCAP_TOKEN (never committed)
  snapshots/       YYYY-MM.csv written by each run (do not edit by hand)
  output/          the filled reports
```

## Tags

- `{{NAME}}` is a single value. Spaces inside the braces are ignored.
- `{{TABLE.field}}` in a table row makes that row repeat once per row of table `TABLE`.
  The row's tags are rewritten to `{{TABLE[key].field}}` and then filled.
- Keys must be unique, non-blank, and must not contain `]`, `{` or `}`.
- Dates use the workbook's `date_format` (default `%d %b %Y`), `TRUE`/`FALSE` become check
  boxes, missing values are blank, and `\n` becomes a Word line break.
- Only the document body is searched; headers and footers are not.

## Engine cards

| Card | What it adds | Status | PR |
|---|---|---|---|
| GRW-1 | `report_period()`, `previous_period()`, `format_value()` | Done | #3 |
| GRW-2 | `read_study_workbook()` | Done | #4 |
| GRW-3 | `fetch_redcap()` with retries and token redaction | Done | #5 |
| GRW-4 | Metric helpers: `parse_redcap_date()`, `in_period()`, `count_in_period()`, `first_date()`, `last_date()`, `checkbox_any()` | Done | #6 |
| GRW-5 | `find_tags()` and joining tags Word split across runs | Done | #7 |
| GRW-6 | `fill_tags()`: values, red color, line breaks | Done | #8 |
| GRW-7 | `expand_repeating_rows()` for repeating table rows | Done | #9 |
| GRW-8 | Snapshots and `flag_red()` | Done | #10 |
| GRW-9 | Made-up example study in `inst/example-study/` | Done | #11 |
| GRW-10 | `grw_render()` orchestrator, end-to-end test, README usage | To do | |

Scaffold and tooling: PR #1 (package scaffold) and PR #2 (man pages and `document` step in
`make pre-pr`).

### GRW-10 notes carried from earlier cards

- Tests that expect English dates set `withr::local_locale(c(LC_TIME = "C"))`.
- `find_tags()` joins split tags in the document it is given; only the body is filled.
- Leave expanded row values and color-only workbook keys out of the "values not used by any
  tag" warning, and drop `date_format` from the values.
- After `expand_repeating_rows()`, any `{{TABLE.field}}` tag still in the document is outside
  a table row and is an error.
- Pass `flag_red()` and `write_snapshot()` a character vector with a unique, non-blank name
  for every value; build `red` with a name for every value.
- Copy the example study with `system.file("example-study", package = "grw")` and reuse the
  helpers in `tests/testthat/helper-example-study.R`.
- Example study expectations: June 2026 gives 7 enrolled to date and 2 this month; May 2026
  gives 5 and 1. Rendering May then June from the same CSV turns PERIOD_LABEL,
  ENROLLED_CUM, ENROLLED_MONTH and the new AE row red.
- The "metric overrides a workbook value" test needs a modified copy of `metrics.R`.
- The README explains that snapshots hold report text, stay outside git, and should not be
  edited in Excel.

## Study cards (private study folder)

These cards work in the private study folder, not in this repo, so they have no pull request.

| Card | What it covers | Status |
|---|---|---|
| GRW-11 | Retag the study's Word template into one `template.docx` that follows the tag rules above | To do (after GRW-10) |
| GRW-12 | Build the study's `study.xlsx` from its existing settings | To do (after GRW-10) |
| GRW-13 to GRW-18 | The study's `metrics.R`, one card per report section | Not yet written |

GRW-13 to GRW-18 wait on answers from the study's REDCap manager to the open questions in
the metric definitions draft.

## Open questions not yet answered

Reviewer notes left open on merged PRs, kept here so they are not lost:

- Headers and footers are not searched for tags (GRW-5).
- Tables with two template rows for the same data interleave records (GRW-7).
- `fetch_redcap()` does not export data access groups, retries 4xx errors, and has no
  https check (GRW-3).
- A table column mixing dates and text reads dates as Excel serial numbers (GRW-2).
- A damaged snapshot stops the run rather than warning (GRW-8).
- Several helpers repeat tag-parsing code and could be merged in a tidy-up card.

## Workflow

Each card: a worktree under `.claude/worktrees/`, tests first, `make pre-pr` passing, a
self-review, a PR titled `[GRW-N] Card title`, CI green, and a merge after approval. Changes
to later cards found along the way are added to those cards as amendments when the PR merges.
