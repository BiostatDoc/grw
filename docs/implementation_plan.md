# grw implementation plan

Last updated: 2026-12-12

The original specification moved to `c:/Users/James/codespec/old-grw`. The current one is
`docs/Specification.md`.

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
| GRW-10 | `grw_render()` orchestrator, end-to-end test, README usage | Done | #13 |
| GRW-19 | `fetch_redcap()` exports data access groups; `study_metrics()` can receive the workbook | Done | #14 |

Scaffold and tooling: PR #1 (package scaffold) and PR #2 (man pages and `document` step in
`make pre-pr`).

### How `grw_render()` behaves

- `metrics.R` is loaded and checked before REDCap is downloaded. A study's `.Renviron` is read
  only while downloading and removed again afterwards.
- Metric values and tables replace workbook ones with the same name, with a warning.
- A template tag with no value, or a `{{TABLE.field}}` tag outside a table row, stops the run.
  Values no tag uses give a warning; workbook keys that only set a color are not counted.
- Only the template's tags and the expanded rows go into the report and the snapshot.
- The report can't be written over the study's own files; a missing output folder is created.
- The default report is `<study_dir>/output/<study folder name>_YYYY-MM.docx`.

## Study cards (private study folder)

These cards work in the private study folder, not in this repo, so they have no pull request.
`grw_render()` stops on any tag with no value, so a full study render needed GRW-13 to GRW-18.
With those done, the study's report renders end to end (first checked for November 2026).
The template is rebuilt from the funder's original by a script in the study folder, so it can
be regenerated if the original changes; its tag list is saved next to it.

| Card | What it covers | Status |
|---|---|---|
| GRW-11 | Retag the study's Word template into one `template.docx` that follows the tag rules above | Done |
| GRW-12 | Build the study's `study.xlsx` from its existing settings | Done |
| GRW-13 | Study `metrics.R` setup, shared helpers, made-up test data, screen failures | Done |
| GRW-14 | Sites and enrollment | Done |
| GRW-15 | Summary metrics and off study | Done |
| GRW-16 | Visit metrics and first/last participant | Done |
| GRW-17 | Adverse events | Done |
| GRW-18 | Protocol deviations | Done |
| GRW-20 | Reporting month, reporting date and first-participant milestone computed in `metrics.R` | Done |
| GRW-21 | Remaining serious adverse event categories | Done (no change needed) |

The REDCap manager answered the open questions on 2026-12-01; the metric definitions draft
holds the agreed rules. GRW-17 shipped with the two serious adverse event categories REDCap
has today. GRW-21 closed without new fields: the listing already includes every grade 3 or
higher event, and an entry that is not serious is removed by hand. Values typed by hand
that the metrics read (such as anticipated dates and IRB report dates) live in table sheets,
so the render does not warn about them as unused values.

## Open questions not yet answered

Reviewer notes left open on merged PRs, kept here so they are not lost:

- Headers and footers are not searched for tags (GRW-5).
- Tables with two template rows for the same data interleave records (GRW-7).
- `fetch_redcap()` does not export data access groups, retries 4xx errors, and has no
  https check (GRW-3).
- A table column mixing dates and text reads dates as Excel serial numbers (GRW-2).
- A damaged snapshot stops the run rather than warning (GRW-8).
- Several helpers repeat tag-parsing code, folder names and the default date format; they
  could be shared in a tidy-up card.
- `grw_render()` prints nothing before a REDCap download, and engine errors name internal
  helpers (GRW-10).
- A plural in the duplicate-key error in `R/docx-rows.R` is always singular (GRW-10).

## Workflow

Each card: a worktree under `.claude/worktrees/`, tests first, `make pre-pr` passing, a
self-review, a PR titled `[GRW-N] Card title`, CI green, and a merge after approval. Changes
to later cards found along the way are added to those cards as amendments when the PR merges.
