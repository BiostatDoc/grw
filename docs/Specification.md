# grw specification

This is a living document. Update it in the same pull request as any change to what grw does.
Card status and history live in `docs/implementation_plan.md`; this file says what the package
must do.

Last updated: 2026-12-12

The original specification and earlier study material moved to
`c:/Users/James/codespec/old-grw`. That folder is outside this repo, so this file is now the
only specification kept with the code.

## 1. Purpose

grw is an R package that fills a tagged Word template with values from REDCap and from one
Excel workbook, and prints new or changed values in red. It is built for a monthly clinical
trial safety and enrollment report. Nothing in the package is specific to one study.

### Goals

- One command renders a month's report: `grw_render(study_dir, year, month)`.
- Reviewers can see at a glance what changed since the previous report.
- A study is configured by files in a study folder, never by editing the package.

### Non-goals

- Study files, credentials and snapshots are not stored in this repo. The repo holds only the
  engine and a made-up example study.
- Date locale handling. Reports are built on US-locale machines.
- Rounding. Studies round numbers in `metrics.R`; `format_value()` prints them as given.
- Searching headers, footers or footnotes for tags.

## 2. Inputs

### 2.1 Study folder

```
<study_dir>/
  template.docx    tagged Word template (required)
  study.xlsx       hand-typed values and tables (required)
  metrics.R        defines study_metrics() (required)
  .Renviron        REDCAP_URI, REDCAP_TOKEN (optional, never committed)
  snapshots/       YYYY-MM.csv written by each run (created; do not edit by hand)
  output/          filled reports (created)
```

The study folder must live outside any git repository, because snapshots can hold
participant information.

### 2.2 Workbook (`study.xlsx`)

| Sheet | Rules |
|---|---|
| `values` (required) | Columns `key`, `value`, and optionally `color` (blank, `always`, `never`). Keys are unique and non-blank. |
| one sheet per repeating table | Named by the table id. Needs a unique, non-blank `.key` column. |
| `ae_body_system` (optional) | Columns `ae_key`, `body_system`, `preferred_term`, all text. |
| sheets starting with `_` | Ignored. |

Cell conversion in `values`: dates stay dates, `TRUE`/`FALSE` stay logical, whole numbers stay
numeric, everything else is text. A typed `\n` in text becomes a line break. A `date_format`
value (default `%d %b %Y`) sets how dates are written and is not itself a report value.

### 2.3 Metrics (`metrics.R`)

`metrics.R` is ordinary R code run on the user's machine, so only trusted files are used. It
must define:

```r
study_metrics(rc, period, ae_body_system, workbook)
# rc:             tibble of REDCap records
# period:         grw_period from report_period()
# ae_body_system: optional argument; receives the workbook sheet
# workbook:       optional argument; receives values, colors, tables, ae_body_system
# returns:        list(values = <named list, one value per key>,
#                      tables = <named list of tibbles, each with a .key column>)
```

`ae_body_system` and `workbook` are passed only if the function declares them. A metric value
or table replaces a workbook one of the same name, with a warning.

### 2.4 REDCap

- `fetch_redcap()` reads the address and token from environment variables
  (`REDCAP_URI`, `REDCAP_TOKEN` by default) and downloads every record, including
  `redcap_data_access_group`.
- Failed attempts are retried (default 5) with a wait of `2^attempt` seconds.
- The token is replaced by `[redacted]` in every message, warning and error.
- A study's `.Renviron` is read only while downloading, and the environment is restored after.
- Passing `redcap_data` to `grw_render()` skips the download.

## 3. Template tags

- `{{NAME}}` is a single value. Spaces inside the braces are ignored.
- `{{TABLE.field}}` in a table row makes that row repeat once per row of table `TABLE`. The
  row's tags are rewritten to `{{TABLE[key].field}}` and then filled.
- Names start with a letter and use letters, digits and `_`.
- Table keys must be unique, non-blank, and must not contain `]`, `{` or `}`.
- Tags that Word splits across text runs are joined before filling.
- Only the document body is searched.
- A table with no rows leaves one blank row.
- A `{{TABLE.field}}` tag outside a table row stops the run.

### Formatting of values

| Value | Printed as |
|---|---|
| Date | `date_format` (default `%d %b %Y`) |
| `TRUE` / `FALSE` | ☒ (U+2612) / ☐ (U+2610), in the font MS Gothic |
| Whole number | No decimals |
| Missing | Blank |
| `\n` or line break | Word line break |

## 4. Red text

- Each run compares its printed values with the previous month's snapshot.
- A value is red (`FF0000`) when it is new or changed. On the first report every value is red.
- Blank values are never red.
- The `color` column overrides this: `always` or `never`, per tag, per row field
  (`AE.site`) or per table (`AE`). The most specific override wins.
- Rerunning a month compares with the month before, not with the earlier run.

### Snapshots

- One CSV per month, `snapshots/YYYY-MM.csv`, with columns `tag` and `value`, sorted by tag.
- Written after the report, through a temporary file and a rename.
- A previous snapshot that lacks `tag` or `value`, or repeats a tag, stops the run.

## 5. Rendering behavior

`grw_render(study_dir, year, month, redcap_data, output, uri_env, token_env)` runs in this
order:

1. Check the period, the study folder and the output path. Missing `snapshots/` and
   `output/` folders are created.
2. Read the workbook and load and check `metrics.R`, before any REDCap download.
3. Get REDCap data, run `study_metrics()`, and merge its results over the workbook's.
4. Expand repeating rows.
5. Check the template tags (see below).
6. Format values, compare with the previous snapshot, fill the template and save the report.
7. Write this month's snapshot and report the number of red values.

### Errors and warnings

| Condition | Result |
|---|---|
| Study folder or required file missing | Error |
| Workbook lacks a `values` sheet, required column, or has bad or duplicate keys | Error |
| `color` other than `always` or `never` | Error |
| `metrics.R` lacks `study_metrics()`, or returns a bad shape | Error |
| Template tag with no value | Error |
| Row tag outside a table row | Error |
| Output path is one of the study's own files | Error |
| REDCap download fails after all attempts | Error |
| Value or table replaced by `metrics.R` | Warning |
| Value no tag uses (color-only workbook keys excluded) | Warning |
| Date text that is not `YYYY-MM-DD` | Warning |

Only the template's tags and the expanded rows go into the report and the snapshot. The
default report is `<study_dir>/output/<study folder name>_YYYY-MM.docx`.

## 6. Public functions

| Function | Purpose |
|---|---|
| `grw_render()` | Render one month's report. |
| `report_period()`, `previous_period()` | Period with `start`, `end`, `label`, `id`. |
| `format_value()` | Turn values into report text. |
| `read_study_workbook()` | Read `study.xlsx`. |
| `fetch_redcap()` | Download all REDCap records. |
| `parse_redcap_date()` | Read REDCap dates and date-times. |
| `in_period()`, `count_in_period()` | Test or count dates in a month or cumulatively. |
| `first_date()`, `last_date()` | Earliest and latest dates. |
| `checkbox_any()` | Test REDCap checkbox columns. |
| `find_tags()` | List the tags in a Word document. |
| `grw_version()` | Package version. |

Other helpers are internal.

## 7. Example study

`inst/example-study/` holds a made-up study with a template, workbook, metrics and a small
REDCap export. It is used by the end-to-end test and by users to try the package. Tests and
examples use only made-up data.

## 8. Quality requirements

- `make pre-pr` (document, format, lint, test) passes before every push.
- Tests use `testthat` and made-up data; tests come before implementation.
- CI runs lint and tests on every pull request.
- No credentials in the repo. They are read from environment variables.

## 9. Known limitations

- Headers and footers are not searched for tags.
- A table with two template rows for the same data interleaves records.
- `fetch_redcap()` retries 4xx errors and does not require https.
- A table column that mixes dates and text reads dates as Excel serial numbers.
- A damaged snapshot stops the run instead of warning.
- `grw_render()` prints nothing before a REDCap download, and some engine errors name
  internal helpers.
- The duplicate-key error in `R/docx-rows.R` is always singular.
- Several helpers repeat tag-parsing code, folder names and the default date format.

## 10. Change log

| Date | Change |
|---|---|
| 2026-12-12 | Specification recreated from the implementation plan, README and code. |
| 2026-12-12 | Noted that the original specification moved to `c:/Users/James/codespec/old-grw`. |
