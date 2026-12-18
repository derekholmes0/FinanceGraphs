---
name: financegraphs
description: Use the R package FinanceGraphs to chart and annotate financial time series. Use this skill whenever the user is working in R 
and wants interactive dygraphs or ggplot2 graphics of prices, rates, spreads, FX, or other financial series, especially with event markers 
or shaded regimes, forecast overlays, hi/lo bands, rebasing, scatterplots colored by time period, boxplots split by date horizon, or 
event studies around important dates such as FOMC meetings. 
Also use it when the user mentions fgts_dygraph, fg_scatplot, fg_tsboxplot, fg_eventStudy, or "FinanceGraphs", or 
asks for a one-line way to annotate a time series chart in R, even if they do not name the package.
---

# FinanceGraphs (R)

FinanceGraphs is a CRAN package that wraps **dygraphs** (interactive) and **ggplot2** (static) for financial time series. Its design goal is that one 
function call with a few option strings produces a finished, annotated chart, instead of building it up with pipes or many helper calls. 
Prefer that style when writing code for users.

Source and docs: https://github.com/derekholmes0/FinanceGraphs

```r
install.packages("FinanceGraphs")            # CRAN
library(FinanceGraphs)
```

## Before writing code

- Check the real signature with `?fgts_dygraph` (or the relevant function) and the package vignettes. Do not guess argument names or option strings; the strings below are taken from the package README and may not be exhaustive.
- Examples in the package use `data.table`, so `data.table` input is natural, but any data.frame with a date column works.
- Dates are always in the form `yyyy-mm-dd` and date ranges are of the form `yyyy-mm-dd::yyyy-mm-dd` where the date before the `::` is the beginning date and the date after the `::` is the ending date.  If the first date is missing,
the beginning date is assumed to be the first date in the input set.  If the second is missing, the end date is assumed to be `Sys.Date()`

## Main functions

| Function | Purpose |
|---|---|
| `fgts_dygraph()` | Interactive time series graph with events, bands, forecasts, rebasing |
| `fg_scatplot()` | One-line ggplot2 scatterplot, with optional time-period coloring |
| `fg_tsboxplot()` | Boxplots or violins of series split into date-horizon categories |
| `fg_eventStudy()` | Behavior of series in business days before/after a set of event dates |

## Input data

- Long format (`date, series, value`) or wide format (`date, col1, col2, ...`).
- The date column can have any name and be anywhere, but at least one date-coercible column and one numeric column are required. Each other column is a separate series.
- Column-name suffixes are special. For a series `X`: `X.lo` / `X.hi` are lower/upper band series; `X.f` is a forecast; `X.flo` / `X.fhi` are forecast interval bounds.

## `fgts_dygraph()`

```r
fgts_dygraph(eqtypx, title = "Stock Prices", ylab = "Adjusted Close")
```

Common options:

- **Window:** `dtstartfrac` (show only the last `1 - dtstartfrac` of the data), or `dtwindow = "start::end"` where each end is a date or relative string such as `"-6m"`.
- **Smoothing:** `roller` (rolling-average width in points; has a data-length-based default).
- **Per-series styling:** `hilightcols`, `hilightwidth`, `hilightstyle`; `stepcols` (step plot); `hidecols`.
- **Rebasing:** `rebase = "2024-01-01,100"` (date, base value).
- **Horizontal annotations:** `annotations = "last,linevalue"` (line at the last observation of each series).
- **Events:** `events` is a semicolon-separated string. Examples from the README:
  `events = "doi,regm;doi,fedmoves;date,xmas,2025-12-25"`.
  Entries starting with `doi` are predefined "dates of interest"; `date,<label>,<date>` is a custom one-off. Events with an end date shade a region, otherwise they draw a vertical line.
- **Custom events:** `event_ds` takes a data.frame with a start date, text label, and optionally an end date. Events outside the data range are not shown. `events` and `event_ds` are additive.
- **Forecasts:** `forecast_ds` takes a data.frame with `.f`, `.flo`, `.fhi` columns (see `example_fcst_set`). Forecasts are drawn dashed in the series color.

### Event and forecast helpers to create data.tables which are used in the `events` argument

| Function | Description |
|---|---|
| `fg_findTurningPoints()` | Statistically identify turning points in a series |
| `fg_ratingsEvents()` | Colored ranges from analyst credit ratings |
| `fg_cut_to_events()` | Cut a univariate series into colored bands (separate colors for positive/negative) |
| `fg_signal_to_events()` | Map a long/short signal to events |
| `fg_tq_divs()` | Dividend events from tidyquant data |
| `fg_av_earnings()` | Earnings events from AlphaVantage data |
| `fg_sweep()` | Tidy forecast objects to `forecast_ds` form |
| `fg_prophet()` | Prophet output to `forecast_ds` form |

```r
ev <- fg_cut_to_events(consumer_sent, center = "zscore")
fgts_dygraph(smalldta, title = "Equity Prices w Sentiment", event_ds = ev)
```

## `fg_scatplot()`

A concise ggplot2 wrapper driven by a formula-like string. Works with or without dates.

```r
fg_scatplot(dttest, "px_y ~ px_x + color:ccat + doi:recent + point:label",
            "lmone", datecuts = c(60, 182), title = "Splitting dates")
fg_scatplot(dt_mtcars, "disp ~ hp + color:carb + label:id", "lmonenoeqn",
            n_color_switch = 0, title = "Text with color switch")
```

The string maps columns to aesthetics (`color:`, `label:`, `doi:`, `point:`); the second argument selects a model/overlay style (`"lmone"`, `"lmonenoeqn"` appear in the README). 
`datecuts` splits dates into recency buckets. Large numbers of groups switch from discrete to continuous RColorBrewer color scales (controlled by `n_color_switch`).

## `fg_tsboxplot()`

```r
fg_tsboxplot(narrowbydtstr(eqtypx, "-2y::"), breaks = c(7, 90),
             normalize = "byvar", title = "Normalized Equity prices by Date category")
fg_tsboxplot(reerdta, breaks = c(0, 0.2, 0.5, 1), doi = "last", orderby = "value",
             boxtype = "nowhisker", facetform = ". ~ REGION")
```

`breaks` define the date categories (day counts, or fractions of observations); `normalize` normalizes across categories; 
`doi = "last"` marks the last observation; `facetform` is a ggplot2 facet formula. `narrowbydtstr()` subsets data with a date-window string.

## `fg_eventStudy()`

Takes a data set of series and a data.frame of event dates (`DT_ENTRY`, `text`) and plots behavior over business days around each event.

```r
dtset <- fg_get_dates_of_interest("fedmoves")[grepl("F:-", eventid), .(DT_ENTRY, text = eventid2)]
fg_eventStudy(yc_CMSUST, dtset, output = "pathbyvar", title = "UST tenors around Fed cuts")
fg_eventStudy(yc_CMSUST, dtset, output = "scatter", nbd_back = 5, nbd_fwd = 6)
```

`output` selects the view (path by variable, statistics by event or asset, boxplots, or an edge-of-interval scatter). `nbd_back` / `nbd_fwd` set the window in business days. Discrete color scales switch to gradients when there are many events or assets.

## Aesthetics and dates of interest (persistent state)

Colors and the dates-of-interest list are stored in a **persistent user cache** and survive across R sessions.

- Inspect/change: `fg_get_aes()`, `fg_print_aes_list()`, `fg_update_aes()`, `fg_update_line_colors()`. Pass `persist = FALSE` to avoid saving.
- Dates of interest: `fg_list_dates_of_interest()`, `fg_get_dates_of_interest(category)`, `fg_update_dates_of_interest(df)` where `df` has `category`, `eventid`, `DT_ENTRY` (and optionally end date, color, etc.).
- Reset everything (dates, aesthetics, themes, cache dir): `fg_reset_to_default_state("all")`.

Because of this persistence, unexpected colors or events in a user's chart often come from earlier saved customizations. Suggest `fg_reset_to_default_state("all")` or `persist = FALSE` when reproducibility matters (scripts, tests, CI).

## Markdown and Shiny

Dygraphs with the same group id zoom in sync. `fg_sync_group()` returns the current group, `fg_sync_group("name")` sets it, and `fg_sync_group(NULL)` turns synchronization off. Use this when graphs in an R Markdown/Quarto document or Shiny app should (or should not) zoom together.

## Reference files
- `references/fgts_dygraph.md`: full parameter table for `fgts_dygraph()`. Read when the user needs an option not covered above.
- `references/fg_scatplot.md`: formula grammar and model-style strings for `fg_scatplot()`. Read for any non-trivial scatterplot.
- `references/fg_tsboxplot.md`: full parameter table for `fgts_boxplot()`.  Read for any non-trivial time series boxplot.
- `references/fg_eventstudy.md`: full parameter table for `fg_eventstudy()`.  Read for any non-trivial scatterplot.

## Bundled example data

`eqtypx` (equity prices), `reerdta` (real effective exchange rates, long format), `consumer_sent` (consumer sentiment), `example_fcst_set` (forecast columns), `yc_CMSUST` (constant-maturity UST yields). Use these in minimal examples.

## Guidance for answering

1. Start with the simplest single `fgts_dygraph()` / `fg_*()` call that meets the request, then add options.
2. Put annotations in the option strings (`events`, `annotations`, `rebase`) rather than adding separate layers.
3. For events or forecasts coming from other tools, use an event/forecast helper to produce `event_ds` / `forecast_ds`.
4. Point users to the package vignettes for fuller examples, and verify arguments against the installed version's help pages.
