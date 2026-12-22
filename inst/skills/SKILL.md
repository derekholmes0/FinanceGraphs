---
name: r-financegraphs
description: Use when code loads or uses FinanceGraphs (library(FinanceGraphs), FinanceGraphs::, fgts_dygraph,fg_* helpers), or in R when graphing interactive time series with date-based annotions such as event dates, recession periods, regime periods, trade signals or forecast bands.  Use static functions  fg_scatplot, fg_tsboxplot, fg_eventStudy, fg_seasonalstudy, fg_retracegraph) to make time-aware scatterplots, time series boxplots, event studies around predefined dates, seasonal studies, or retracement charts.  Use this skill when the user asks for a one-line way to annotate a time series chart with multiple series in R, even if they do not name the package.  Do not use this skill for plain dygraphs, ggplot2, quantmod, or tidyquant charting that doesn't use FinanceGraphs.
---

# FinanceGraphs

dygraphs (interactive) and ggplot2 (static) wrappers for financial time series. Its design goal is that one 
function call with a few option strings produces a finished, annotated chart, instead of building it up with pipes or many helper calls.
 **Read `references/API.md` before writing code.** Vignettes are in `references/vignette-*.md`.

## Input data

- Wide (`date, S1, S2…`) or long (`date, variable, value`). Date columns are detected by type. Set `meltvar` if the long-format key column isn't named `variable`.
- Bundled data: `eqtypx` (date, EEM, IBM, QQQ, TLT), `eqtypx_melt`, `eqtyrtn` (log returns), `nomfxdta`, `reerdta` (+REGION), `yc_CMSUST`, `consumer_sent`, `recession_indic`, `earnings_ibm`, `ratings_db`, `example_fcst_set`. The data ends 2026-08-24.

## Quick Reference

Marks: `(opt)` optional, `(adv)` advanced.

| Function | Key args | Returns |
|---|---|---|
| `fgts_dygraph(indata)` | `title`, `ylab`; `roller` ("default"/"finest"/int); `dtstartfrac`/`dtwindow`; `rebase="yyyy-mm-dd,100"` (`",100"` = first date); `splitcols`/`stepcols`/`hidecols`/`hilightcols` (`"A;B"` or vector); `hilightwidth`, `hilightstyle`; `events`; `event_ds`; `annotations`; `forecast_ds`; `ylimits` (opt); `bg_opts`, `dylegend`, `colorset`, `groupnm`, `exportevents`, `extraoptions` (adv) | htmlwidget |
| `fg_scatplot(indata, plotform, type)` | `"y ~ x + color:col + label:col + doi:recent + point:label + hull:0.1 + ellipse + xline:0"`; `type`: scatter/density/path + ``/`lm`/`loess`[`one`][`noeqn`][`nofill`]; `datecuts`; `n_color_switch`; `n_hex_switch` (400: more points → hexbins); `boundbox`+`boundboxtype`; `tformula`; `keepcols`; `axislabels="x;y"` | ggplot |
| `fg_tsboxplot(indt)` | `breaks` (days, fractions `c(0,.2,.5,1)`, or doi set); `doi="last"`; `normalize` (byvar/zbyvar/byhistcat); `orderby`; `boxtype`; `facetform=". ~ REGION"`; `hilightcats`; `flip` | ggplot |
| `fg_eventStudy(indata, dtset, output)` | `output`: stats/data/summary/path*/box*/med*/lm*/loess*/scatter; `changeas`; `nbd_back`; `nbd_fwd` | ggplot or data.table |
| `fg_seasonalstudy(indta)` | `yvar` (default "value"); `seasonaltype` or `seasonaldateset`; `graphtype` (line/hex/flex/stat); `normalize` (index/relative); `projectfwd`; `killbad_eop=TRUE` (removes year-end spikes) | ggplot |
| `fg_retracegraph(indt, dtstr)` | long data; `plottype`; `denominator` (needs v0.9.3 or later) | ggplot |

**Event helpers** return `event_ds` tables. Combine them with `rbindlist()`:

| Function | Description |
|---|---|
| `fg_findTurningPoints()` | Statistically identify turning points in a series |
| `fg_ratingsEvents()` | Colored ranges from analyst credit ratings |
| `fg_cut_to_events()` | Cut a univariate series into colored bands (separate colors for positive/negative) |
| `fg_signal_to_events()` | Map a signal (e.g. long/short, recession) to events |
| `fg_tq_divs()` | Dividend events from tidyquant data |
| `fg_av_earnings()` | Earnings events from AlphaVantage data |
| `fg_sweep()` | `sweep` (Tidy forecast objects) to `forecast_ds` form |
| `fg_prophet()` | `prophet` output to `forecast_ds` form |

**Forecasts:** pass `fg_sweep()` or `fg_prophet()` output, or a wide df with `S.f`/`S.flo`/`S.fhi` columns, to `forecast_ds`.

**Bands:** columns `X.lo` and `X.hi` are shaded around `X`.

**Annotations:** `"last,linevalue;hline,100,label,red;range,300,400"`.

## `events=` strings (`;`-separated)

- `doi,<category>`, `dt,<text>,<date>`, `pt,<date>,<series>,<text>`
- `seasonal,optexp,mo|qtr`, `seasonal,rolldates` (the docs say "roll", which doesn't work), `seasonal,doy|doq|bdoy`
- `minmax`, `tp,<n>`, `break`

## Gotchas

- **Range strings:** `dt,text,d1,d2` ignores `d2`. Pass ranges in `event_ds` instead: 2 Date columns (the one whose name contains "end" is the right side of the date interval), plus `text` and `color`.
- **Long ranges lose their text:** a range longer than 3 days is drawn as shading only. To label it, add a 1-day row with `eventonly=TRUE`.
- **See what was drawn:** `exportevents=TRUE` returns `list(graph, events_used)`.
- **Relative date strings** (`narrowbydtstr(x, "-2y::")`) count from `Sys.Date()`, not the last date in the data.
- **`datecuts`** are calendar days. Convert business days yourself.


## Persistence: Aesthetics and dates of interest

Colors and the dates-of-interest list are stored in a **persistent user cache** and survive across R sessions.

- Inspect/change: `fg_get_aes()`, `fg_print_aes_list()`, `fg_update_aes()`, `fg_update_line_colors()` default to `persist=TRUE`, which writes to `tools::R_user_dir("FinanceGraphs","cache")`. For one-off styling, pass `persist=FALSE`.
- Dates of interest: `fg_list_dates_of_interest()`, `fg_get_dates_of_interest(category)`, `fg_update_dates_of_interest(df)` where `df` has `category`, `eventid`, `DT_ENTRY` (and optionally end date, color, etc.). 
- `fg_update_dates_of_interest()` always persists. For one-off events, use `event_ds` instead.
- Reset everything (dates, aesthetics, themes, cache dir): `fg_reset_to_default_state("all")`.
- Never call `fg_reset_to_default_state()` unless the user asks.

Because of this persistence, unexpected colors or events in a user's chart often come from earlier saved customizations. Suggest `fg_reset_to_default_state("all")` or `persist = FALSE` when reproducibility matters (scripts, tests, CI).

## Output

- **dygraph:** `htmlwidgets::saveWidget(g, f, selfcontained=TRUE)`.
- **ggplot:** `ggsave()`.
- **Tooltips:** if `fg_scatplot` uses `tooltips:`, wrap the result in `ggiraph::girafe(ggobj=…)` to display it.
