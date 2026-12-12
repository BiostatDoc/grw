# grw

grw fills a tagged Word template with values from REDCap and from an Excel workbook, and
prints values that are new or changed since last month's report in red.

## Usage

```r
grw::grw_render("path/to/study", 2026, 6)
```

This writes `path/to/study/output/study_2026-06.docx` and saves this month's values in
`path/to/study/snapshots/2026-06.csv`. To use REDCap data you already have, pass it as
`redcap_data`. A made-up example study ships with the package:
`system.file("example-study", package = "grw")`.

### Study folder

```
study/
  template.docx    the Word template, with tags
  study.xlsx       values typed by hand (see below)
  metrics.R        defines study_metrics(rc, period, ...), computing values from REDCap
  .Renviron        REDCAP_URI and REDCAP_TOKEN, read only while downloading REDCap
                   (never share or commit this file)
  snapshots/       created by grw: one CSV of report values per month
  output/          created by grw: the filled reports
```

`study.xlsx` has a `values` sheet with the columns `key`, `value` and `color`. Every other
sheet is a repeating table named by its sheet name, with a unique `.key` column. Sheets whose
names start with `_` are ignored. A `date_format` value (default `%d %b %Y`) sets how dates
are written; month names follow the computer's language setting. An optional
`ae_body_system` sheet (`ae_key`, `body_system`, `preferred_term`) maps adverse events to body
systems.

`metrics.R` returns `list(values = list(...), tables = list(...))`, with one value per key. A
metric value or table replaces a workbook one with the same name, with a warning. If
`study_metrics()` has an `ae_body_system` argument, it receives that sheet. If it has a
`workbook` argument, it receives the whole workbook (`values`, `colors`, `tables` and
`ae_body_system`), for example to read hand-typed tables. REDCap downloads
include each record's data access group in `redcap_data_access_group`. `metrics.R` is
ordinary R code run on your computer, so only use one you trust.

### Tags

- `{{NAME}}` is replaced by the value named `NAME`.
- `{{TABLE.field}}` tags in a table row make the row repeat once per row of table `TABLE`.
  An empty table leaves one blank row.
- Dates use `date_format`, `TRUE` and `FALSE` become ☒ and ☐, missing values are blank, and
  a line break in a value starts a new line.
- A tag with no value stops the run with an error. A value no tag uses gives a warning.
- Only the body of the document is filled, not headers or footers.

### Red text

Each run compares its values with the previous month's snapshot. A value is red when it is
new or has changed; on the first report every value is red. Blank values are never red. In
the workbook's `color` column, `always` or `never` overrides this for one tag, a table
(`AE`), or one column of a table (`AE.site`). Rerunning a month compares with the month
before, not with the earlier run.

### Snapshots

Snapshots hold the text of each report, which can include participant information. Keep the
study folder outside any git repository, and don't open or save snapshots in Excel. Excel can
change dates and numbers, which makes those values red next month; grw stops if a snapshot
loses its columns or repeats a tag.

## Specification

`docs/Specification.md` says what grw must do. The original specification has moved to
`c:/Users/James/codespec/old-grw`, outside this repo.

## Development

```sh
make pre-pr
```
