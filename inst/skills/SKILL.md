---
name: r-financegraphs
description: Use when code loads or uses FinanceGraphs (library(FinanceGraphs), FinanceGraphs::, fgts_dygraph, fg_scatplot, fg_tsboxplot, fg_eventStudy, fg_seasonalstudy, fg_retracegraph, fg_* helpers), or in R when adding Fed/FOMC dates, recessions, regimes, signals, or forecast bands to market time-series charts, or making event-study plots around dates, calendar seasonality studies, retracement charts, or recency-colored scatter plots of returns. Not for plain dygraphs, ggplot2, quantmod, or tidyquant charting that doesn't use FinanceGraphs
---

# FinanceGraphs

dygraphs (interactive) and ggplot2 (static) wrappers for financial time series. **Read `references/API.md` before writing code.** Vignettes are in `references/vignette-*.md`.

## Input data

- Wide (`date, S1, S2…`) or long (`date, variable, value`). Date columns are detected by type. Use `meltvar` if the long-format key column isn't `variable`.
- Bundled data: `eqtypx` (date, EEM, IBM, QQQ, TLT), `eqtypx_melt`, `eqtyrtn` (log returns), `nomfxdta`, `reerdta` (+REGION), `yc_CMSUST`, `consumer_sent`, `recession_indic`, `earnings_ibm`, `ratings_db`, `example_fcst_set`. The data ends 2026-08-24.
- Before using `:=` on bundled data, `copy()` it. The help examples modify it in place.

## Quick Reference

Marks: `(opt)` optional, `(adv)` advanced.

| Function | Key args | Returns |
|---|---|---|
| `fgts_dygraph(indata)` | `title`, `ylab`; `roller` ("default"/"finest"/int); `dtstartfrac`/`dtwindow`; `rebase="yyyy-mm-dd,100"` (`",100"` = first date); `splitcols`/`stepcols`/`hidecols`/`hilightcols` (`"A;B"` or vector); `hilightwidth`, `hilightstyle`; `events`; `event_ds`; `annotations`; `forecast_ds`; `ylimits` (opt); `bg_opts`, `dylegend`, `colorset`, `groupnm`, `exportevents`, `extraoptions` (adv) | htmlwidget |
| `fg_scatplot(indata, plotform, type)` | `"y ~ x + color:col + label:col + doi:recent + point:label + hull:0.1 + ellipse + xline:0"`; `type`: scatter/density/path + `lm`/`loess`[`one`][`noeqn`][`nofill`]; `datecuts`; `n_color_switch`; `n_hex_switch` (400: more points → hexbins); `boundbox`+`boundboxtype`; `tformula`; `keepcols`; `axislabels="x;y"` | ggplot |
| `fg_tsboxplot(indt)` | `breaks` (days, fractions `c(0,.2,.5,1)`, or doi set); `doi="last"`; `normalize` (byvar/zbyvar/byhistcat); `orderby`; `boxtype`; `facetform=". ~ REGION"`; `hilightcats`; `flip` | ggplot |
| `fg_eventStudy(indata, dtset, output)` | `output`: stats/data/summary/path*/box*/med*/lm*/loess*/scatter; `changeas`; `nbd_back`; `nbd_fwd` | ggplot or data.table |
| `fg_seasonalstudy(indta)` | `yvar` (default "value"); `seasonaltype` or `seasonaldateset`; `graphtype` (line/hex/flex/stat); `normalize` (index/relative); `projectfwd`; `killbad_eop=TRUE` (removes year-end spikes) | ggplot |
| `fg_retracegraph(indt, dtstr)` | long data; `plottype`; `denominator` (needs v0.9.3 or later) | ggplot |

**Event helpers** return `event_ds` tables. Combine them with `rbindlist()`:
- `fg_signal_to_events(df, colormap)`: the signal column **must be a factor**. A character column fails with a join error.
- `fg_findTurningPoints`, `fg_cut_to_events`, `fg_drawdowns_to_events`, `fg_addbreakouts`, `fg_RegimeChange`, `fg_ratingsEvents`, `fg_tq_divs`, `fg_av_earnings`.

**Forecasts:** pass `fg_sweep()` or `fg_prophet()` output, or a wide df with `S.f`/`S.flo`/`S.fhi` columns, to `forecast_ds`.

**Bands:** columns `X.lo` and `X.hi` are shaded around `X`.

**Annotations:** `"last,linevalue;hline,100,label,red;range,300,400"`.

## `events=` strings (`;`-separated)

- `doi,<category>`, `dt,<text>,<date>`, `pt,<date>,<series>,<text>`
- `seasonal,optexp,mo|qtr`, `seasonal,rolldates` (the docs say "roll", which doesn't work), `seasonal,doy|doq|bdoy`
- `minmax`, `tp,<n>`, `break`

## Gotchas

- **Range strings:** `dt,text,d1,d2` ignores `d2`. Pass ranges in `event_ds` instead: 2 Date columns (the one whose name contains "end" is the end), plus `text` and `color`.
- **No `NA` end dates:** an `NA` end date errors. For single-day events, set the end date equal to the start date.
- **Long ranges lose their text:** a range longer than 3 days is drawn as shading only. To label it, add a 1-day row with `eventonly=TRUE`.
- **See what was drawn:** `exportevents=TRUE` returns `list(graph, events_used)`.
- **Relative date strings** (`narrowbydtstr(x, "-2y::")`) count from `Sys.Date()`, not the last date in the data.
- **`datecuts`** are calendar days. Convert business days yourself.
- **`hilightcats` with `orderby` or `facetform`** colors the wrong labels. Recolor them with `scale_x_discrete(labels=…)`.

## Persistence

- `fg_update_aes()`, `fg_update_line_colors()`, and `fg_replace_theme()` default to `persist=TRUE`, which writes to `tools::R_user_dir("FinanceGraphs","cache")`. For one-off styling, pass `persist=FALSE`.
- `fg_update_dates_of_interest()` always persists. For one-off events, use `event_ds` instead.
- Never call `fg_reset_to_default_state()` unless the user asks.

## Output

- **dygraph:** `htmlwidgets::saveWidget(g, f, selfcontained=TRUE)`.
- **ggplot:** `ggsave()`.
- **Tooltips:** if `fg_scatplot` uses `tooltips:`, wrap the result in `ggiraph::girafe(ggobj=…)` to display it.
