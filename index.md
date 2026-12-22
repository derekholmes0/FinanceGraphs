# [FinanceGraphs](https://derekholmes0.github.io/FinanceGraphs/index.html)

A flexible wrapper around [dygraphs](https://dygraphs.com/) and
[ggplot2](https://ggplot2.tidyverse.org/) to graph and annotate
financial time series data.  
The package provides several ways to add additional information to a
simple series vs time data, including horizontal annotations (events
highligted by lines and colored bands) and vertical annotations (key
levels or regions). Colors and set of labels can be customized and
persist across invocations of the package, but sensible defaults are
used. To minimize verbiage to get what you want, the package emphasizes
options in the main function call rather than multiple functions or
pipes to build up a graph.

You can install the development version of FinanceGraphs from

``` r

pak::pak("derekholmes0/FinanceGraphs")
# install.packages("FinanceGraphs")  # If from CRAN
```

# Dygraphs for time series

## Input data and Constants

The package is designed to be flexible with input data. The data can
either be in **long** format (e.g. `date`,`series`,`value`) or **wide**
format (`date`,`col1`,`col2`,…).  
The `date` column can be called anything or be anywhere in the input
data.frame, but there must be at least one coercible column with dates
and one numeric column. Each column after the date column is treated as
a separate series to be graphed, but if the column name (series name)
ends in any of ’`.lo`, `.hi`, `.f` (for forecast), `.flo`, `.fhi` then
those columns are treated specially as lower/upper bands or forecast
series associated with the prefix of the name.

Consistent colors used for all series and annotations are kept in a
local (persistent) settings `data.frame`. Default color schemes can be
changed (again persistently) using the
[`fg_update_aes()`](https://derekholmes0.github.io/FinanceGraphs/reference/set_constants.md)
function.

## Simple Examples

``` r

fgts_dygraph(eqtypx, title="Stock Prices", ylab="Adjusted Close")
```

![Simple Graph of a few Equity
Prices](reference/figures/README-simple_example1-1.png)

- All of the data is displayed on the graph by default, but nost of the
  time, we want to focus on recent periods and have the option of
  backing up to all history. The `dtstartfrac` parameter shows just the
  last (1-`dtstartfrac`) percent of the data. Alternatively, a *generic
  date window* of the form “start::end” can be used in the `dtwindow`
  parameter. Each end of the window can be a full date
  (e.g. “2022-01-01”) or a relative date string (e.g. “-6m” for 6 months
  ago.

- One of the most appealing features of
  [dygraphs](https://dygraphs.com/) is the ability to smooth series
  interactively. The `roller` parameter adds a rolling average
  smootherof the specified width (in data points). A default smoothing
  parameter is chosen depending on the length of the underlying data,
  but can be overridden using the `roller` parameter.

- Individual series can be altered in several ways:

  - Highlighted with different stroke patterns and width using the
    `hilightcols` argument with a string (possibly list) of series
    names, `hilightwidth` for a new width, and `hilightstyle` for a new
    stroke pattern.
  - Shown a step plot using the `stepcols` argument with a string
    (possibly list) of series names.
  - Hidden from using the `hidecols` argument with a string (possibly
    list) of series names.
  - Rebased to a given constant at a particular date.

``` r

fgts_dygraph(eqtypx, title="W/ Focused range, highlights, rebasing",
             dtstartfrac=0.6,hilightcols="QQQ",hilightwidth=4,rebase="2024-01-01,100",roller=3)
```

![Graph of Equity Prices showing highlights and date selection
methods](reference/figures/README-simple_example2-1.png)

- Series can be grouped together into bands by adding new columns in the
  data with names ending in ‘`.lo`’ and ‘`.hi`’ for lower and upper
  bounds. Those additional series can represent many things, such as
  statistical extremes, rolling correlations to other variables (as in
  this
  [vignette](https://derekholmes0.github.io/FinanceGraphs/articles/Time-Series-dygraph.html))
  or (as a special case) forecast confidence intervals.

- Horizontal annotations can also be added using the `annotations`
  parameter. The most common example is a horizontal line at the last
  observations of each series.

``` r

toplot <- reerdta[REGION=="LATAM",.(cop=sum(value*(variable=="COL")),
               peers=mean(value),peers.lo=min(value),peers.hi=max(value)),by=.(date)]
fgts_dygraph(toplot,title="COP REER vs Latam peers",ylab="Price",
             roller=1,hilightcols="cop",hilightwidth=4,annotations="last,linevalue")
```

![Hi/Lo series, used to show currency values against local
peers](reference/figures/README-simple_example3-1.png)

## Events

Annotations to a particular date or date range can be added to the graph
using the `events` and `event_ds` parameters.  
The `events` parameter is a string with one or more (separated by
semicolons) event specifications. The `event_ds` parameter is an
optional data.frame with user defined events. See
[Vignette](https://derekholmes0.github.io/FinanceGraphs/articles/Time-Series-dygraph.html)
for examples. Any events specified with either parameter are additive.

### Events in the function call

Events always have a start date and a text label. THey are shown as
vertical lines on the graph unless they also have an End Date, in which
case the entire region is shaded. Event strings starting with `doi`
(date of interest) are predefined events included with the package.
Those are customizable using the
[`fg_update_dates_of_interest()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_dates_of_interest.md)
and can be listed using `fg_list_dates_of_interest()`. Event strings can
be added together with semicolons, as in the following example:

``` r

smalldta <- eqtypx[date>=as.Date("2023-01-01"),.(date,IBM,QQQ)]
fgts_dygraph(smalldta,title="With Events",ylab="Price",events="doi,regm;doi,fedmoves;date,xmas,2025-12-25")
```

![Graph of Equity Prices showing Event
styles](reference/figures/README-Events1-1.png) Several types of events
are predefined in
[`fgts_dygraph()`](https://derekholmes0.github.io/FinanceGraphs/reference/fgts_dygraph.md)
including equity option expirations, IMM CDS roll dates, seasonal events
(e.g. “same day in quarter as last observation”) and series extremes.  
See
[Vignette](https://derekholmes0.github.io/FinanceGraphs/articles/Time-Series-dygraph.html)
for details and examples. Events can also be passed in as a `data.frame`
using the `event_ds` parameter, as shown next.

### Event helpers

Custom events can also be passed in `data.frame` format using the
`event_ds` parameter. The details are in
[`fgts_dygraph()`](https://derekholmes0.github.io/FinanceGraphs/reference/fgts_dygraph.md),
but the basic columns are a start date date, a text label, and if
applicable an end date. Only events within the dates of the original
input data are shown.

The package includes a few “event helpers” to make it easy to generate
the right formats for given more complicated types of events and
exogenous data. See the vignette for examples, but here is an idea of
two that can be done.

``` r

events_consumer_sent <- fg_cut_to_events(consumer_sent,center="zscore")
head(events_consumer_sent,2)
#>    value     color END_DT_ENTRY   DT_ENTRY runlen
#> 1:     3 #9595FFFF   2016-03-02 2016-01-01      3
#> 2:     2 #CACAFFFF   2016-04-02 2016-03-02      1
fgts_dygraph(smalldta,title="Equity Prices w Sentiment",event_ds=events_consumer_sent)
```

![Graph of equity prices showing sentiment
ranges](reference/figures/README-Events2-1.png) Current event helpers
are:

| Function | Description |
|:---|:---|
| [`fg_drawdowns_to_events()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_drawdowns_to_events.md) | Add colored ranges for drawdowns or extreme returns over rolling windows |
| [`fg_findTurningPoints()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_findTurningPoints.md) | Statistically identify turning points in a series |
| [`fg_ratingsEvents()`](https://derekholmes0.github.io/FinanceGraphs/reference/Event_Helpers.md) | Add colored ranges based on analyst credit ratings |
| [`fg_cut_to_events()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_cut_to_events.md) | “Cut” a univariate series into colored bands, with two different colors for positive and negative values |
| [`fg_signal_to_events()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_signal_to_events.md) | Map a long/short signal to events |
| [`fg_tq_divs()`](https://derekholmes0.github.io/FinanceGraphs/reference/Event_Helpers.md) | Add dividend events from TidyQuant dividend data |
| [`fg_av_earnings()`](https://derekholmes0.github.io/FinanceGraphs/reference/Event_Helpers.md) | Add earnings events from AlphaVantage earnings data |

## Forecasts

Forecasts beyond the last day of the dataset can also be added in a
consistent way. For example, forecasts (and confidence intervals) for
the IBM stock price in new `data.frame` can be added as follows. Each
forecast is shown as the same color as the original series, but dashed
to show the transition.

``` r

head(example_fcst_set,2)
#>          date    QQQ.f  QQQ.flo  QQQ.fhi    IBM.f  IBM.flo  IBM.fhi
#> 1: 2026-08-25 706.7582 696.9227 716.5938 231.0405 223.7059 238.3750
#> 2: 2026-08-26 706.7582 693.2780 720.2384 231.0405 220.6668 241.4141
fgts_dygraph(smalldta,title="With Forecasts", dtstartfrac=0.7,forecast_ds=example_fcst_set)
```

![Adding forecasts to original
data](reference/figures/README-Forecasts1-1.png)

Like events, forecasts can be generated from many packages with
different output formats. There is also a “forecast helper” to get their
outputs into the appropriate `forcast_ds` forms

| Function | Description |
|:---|:---|
| [`fg_sweep()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_sweep.md) | Converts [tidy forecast objects](https://business-science.github.io/sweep/) to `forecast_ds` form. |
| [`fg_prophet()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_prophet.md) | Converts [Prophet](https://business-science.github.io/sweep/) to `forecast_ds` form. |

## Changing aesthetics and adding “dates of interest”

Default colors for series and annotations can be changed using
[`fg_update_aes()`](https://derekholmes0.github.io/FinanceGraphs/reference/set_constants.md)
or
[`fg_update_line_colors()`](https://derekholmes0.github.io/FinanceGraphs/reference/set_constants.md).
Any changes made to aesthetics colors will persist across loads of the
package (unless `persist=FALSE` is specified). To see what aesthetics
are used for any particular function, use
[`fg_print_aes_list()`](https://derekholmes0.github.io/FinanceGraphs/reference/get_constants.md)
As an example, to make a graduated set of colors for the first 2 series.

``` r

fg_get_aes("lines",n_max=2)
#>    category variable  type value const used                     helpstr
#> 1:    lines      D01 color black        all Low cardinality line colors
#> 2:    lines      D02 color   red        all Low cardinality line colors
fg_update_line_colors( rev(RColorBrewer::brewer.pal(8,"GnBu"))[1:2] )
#> Saved all aesthetic updates to C:\Users\DFH\AppData\Local/R/cache/R/FinanceGraphs/fg_aes.RD
fg_get_aes("lines",n_max=3)
#>    category variable  type   value const used                     helpstr
#> 1:    lines      D01 color #08589E        all Low cardinality line colors
#> 2:    lines      D02 color #2B8CBE        all Low cardinality line colors
#> 3:    lines      D03 color    blue        all Low cardinality line colors
```

New dates of interest used for the `events` parameter can also be added.
To add (for example) a new FOMC cut of 50bps on 6/16/2026 (after the
development of this package), use
[`fg_update_dates_of_interest()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_dates_of_interest.md).
Resetting the lists (and colors) can also be done.

``` r

newdoi <-data.frame(category="fedmoves",eventid="F:-50",DT_ENTRY=as.Date("6/16/2026",format="%m/%d/%Y"))
fg_update_dates_of_interest(newdoi)
#> Saved dates of interest file to C:\Users\DFH\AppData\Local/R/cache/R/FinanceGraphs/fg_doi.RD
#> NULL
tail(fg_get_dates_of_interest("fedmoves"),2)  |> data.frame()
#>   category eventid eventid2   DT_ENTRY END_DT_ENTRY color strokePattern  loc
#> 1 fedmoves   F:-50     <NA> 2026-06-16   2026-06-16  <NA>          <NA> <NA>
#> 2 fedmoves   F:+25     rt:7 2026-09-16   2026-09-16  <NA>          <NA> <NA>
fg_reset_to_default_state("all")
#> Removing dates file and reverting to defaults of package
#> Removing Aesthetics file and reverting to defaults of package
#> Removing User-made Themes and reverting to defaults of package
#> Removing cache Directory
#> fg_reset_to_default_state(all) completed
```

## Integration into Markdown and Shiny

Dygraphs have the very nice feature of allowing synchronized zoom in
Markdown or Shiny applications. Each graph with a common `group`
identifier is synchronized. There are times, however, when you want to
turn these on or off. The function
[`fg_sync_group()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_sync_group.md)
either returns the current group name if called with no parameters, sets
the group name with a string, or turns off synchronization with a call
`fg_sync_group(NULL)`.

# Static Plots for Time Series

## Scatter Plots with time dimension enhancements

Key to understanding how time series co-move is a simple scatter plot.
The function
[`fg_scatplot()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_scatplot.md)
tries to be a concise wrapper around the very comprehensive
[ggplot2](https://ggplot2.tidyverse.org/) graphics framework.
`ggplot2()` is a great ecosystem, but requires quite a bit of verbiage
to get from idea to presentable graph quickly. The approach used here is
to specify broad categories of aesthetics with a formula, while the
details are kept behind the hood using the aesthetic sets managed by
[`fg_get_aes()`](https://derekholmes0.github.io/FinanceGraphs/reference/get_constants.md)
as above. Fuller explanations and more examples are in the
[Customization](https://derekholmes0.github.io/FinanceGraphs/articles/FinanceGraphs-customization.html)
vignette.

This “one-line” approach can be used with both date-based and non-date
based datasets. For example, suppose we wanted to plot two asset prices
against each other so that we can easily understand both how they
co-move, where they have been recently, and where they are now. We will
start by making a fake dataset of two sets of two assets each.

``` r

set.seed(1)
ndates <- 400;
samp_rw <- function() { 100*(1+cumsum(rnorm(ndates,sd=0.2/sqrt(260)))) }
dts <- seq(as.Date("2021-01-01"),as.Date("2021-01-01")+ndates-1)
dttest <- rbind( data.table(date=dts,ccat="A",px_x=samp_rw(),px_y=samp_rw()),
                 data.table(date=dts,ccat="B",px_x=samp_rw(),px_y=samp_rw()))
```

A scatter plot of where those two assets are and where they have been is
as easy as specifying (in one string!) columns to plot, a column for
color, and a term to split the dates into 2 month and 6 month intervals,
and finally a term to show where the latest observations are. As with
[`fgts_dygraph()`](https://derekholmes0.github.io/FinanceGraphs/reference/fgts_dygraph.md),
date partitions can be custom regimes managed by
[`fg_update_dates_of_interest()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_dates_of_interest.md).

``` r

fg_scatplot(dttest,"px_y ~ px_x + color:ccat + doi:recent + point:label","lmone",datecuts=c(60,182),title="Splitting dates")
```

![Scatterplot with two categories and recent
highlighting.](reference/figures/README-Scatter1-1.png) One important
feature of the static plots in this package to note is that they include
options for switching the colors of large numbers of groups or points
from discrete values to continuous values from the
[RColorBrewer](https://colorbrewer2.org/) package.

[`fg_scatplot()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_scatplot.md)
does not require dates in the input data, and can be useful for
communicating comparative analyses as well. The `mtcars` dataset shows
how we can add a lot of information to a basic text scatterplot.

``` r

dt_mtcars=data.table(datasets::mtcars)[,let(id=lapply(rownames(datasets::mtcars),\(x) last(strsplit(x," ")[[1]])))]
fg_scatplot(dt_mtcars,"disp ~ hp + color:carb + label:id","lmonenoeqn",n_color_switch=0,title="Text with color switch")
```

![Scatterplot with text and linear
models](reference/figures/README-Scatter2-1.png)

Many more examples that encapsulate a large part of the
[ggplot2](https://ggplot2.tidyverse.org/) corpus are in the accompanying
vignette.

## Seasonality Studies

Seasonality around events are manyh times financially relevant. For
example, we may want to understand how returns react around earnings
events, or how commodity prices evolve by during growing or heating
seasons. The function
[`fg_seasonalstudy()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_seasonalstudy.md)
helps to understand those questions. Suppsed we want to see how an
equity reacts around earnings announcements. We just run:

``` r

earnings_dates <- earnings_ibm[,.(reportedDate,divdt=format(reportedDate,"%Y%m%d"))]
prices <- eqtypx |> narrowbydtstr("2024-01-01::")
fg_seasonalstudy(prices,yvar="IBM",seasonaldateset = earnings_dates,normalize="index",
                 projectfwd="mean",title="IBM earnings seasons")
#> Warning: Removed 1 row containing missing values or values outside the scale range
#> (`geom_label_repel()`).
```

![Seasonality of IBM around earnings
dates](reference/figures/README-Seasonality-1.png)

Like
[`fg_scatplot()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_scatplot.md),
the default behavior is to go to density plots if the number of
individual lines grows too large, as would typically be the case for
month or quarter seasonalities over any time period longer than 5 years
or so. Tha behavior can be adjusted with the parameters of the function.

## Time-categorized box plots

One way to visualize multiple time series comparatively with a boxplot
or a violin plot. The function
[`fg_tsboxplot()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_tsboxplot.md)
provides a flexible way to split several time series into time
categories. Usually, those categories are time periods with increasing
horizons, but this function allows for arbitrary periods managed by
[`fg_update_dates_of_interest()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_dates_of_interest.md).
Data can be normalized across historical categories and time series
categories. As an example, suppose we would like to see normalized
equity prices over the past two years, split into categories of the last
week, month (less the last week) and the last quarter.

``` r

fg_tsboxplot(narrowbydtstr(eqtypx,"-2y::"),breaks=c(7,90),normalize="byvar",
             title="Normalized Equity prices by Date category")
```

![Boxplot of relative equity
prices](reference/figures/README-Boxplot1-1.png)

Like
[`fgts_dygraph()`](https://derekholmes0.github.io/FinanceGraphs/reference/fgts_dygraph.md),
the function can take data in both wide and long formats. Longer formats
have the advantage of adding more categorical levels to our graphs. For
example, we can plotting recent ranges of the monthly FX Real Exchange
Rate dataset in the following way. Here, we split the data into buckets
of last 20pct of the months, the first half the months and the last. We
will also show the last observation, hide the boxplot whiskers, and
reorder the currencies by their relative weakness.

``` r

fg_tsboxplot(reerdta,breaks=c(0,0.2,0.5,1),doi="last",orderby="value",boxtype="nowhisker",
             facetform=". ~ REGION",title="Real Eff. Exch Rates")
```

![Boxplot of Real Effective Exchange
Rates](reference/figures/README-Boxplot2-1.png)

## Event Studies

Trying to understand how events or environments may impact prices can be
summarized well by plotting their movements relative to a date against
time relative to the event. The function
[`fg_eventStudy()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_eventStudy.md)
integrates a set of dates with a set of time series to plot their
relative behavior over the business days before and after each event. It
is designed to show reasonably large sets of assets or event dates by
switching discrete color scales to gradient scales after a user
specified number.

There are several ways to show the data, including path-by-path,
statistics by event (i.e. across assets) or by asset (across events),
boxplots, or scatter plots of moves at the edge of the intervals.

For example, to see the behavior of various parts of the US yield curve
around FOMC cuts, just use the following

``` r

dtset <- fg_get_dates_of_interest("fedmoves")[grepl("F:-",eventid),.(DT_ENTRY,text=eventid2)]
fg_eventStudy(yc_CMSUST,dtset,output="pathbyvar",
              title="Constant Maturity UST tenors around Fed Cuts")
```

![Relative rate moves around recent Fed
Cuts](reference/figures/README-EventStudies1-1.png)

We can see that curves reach their peak steepening around a week after
the event. To see this a little more succinctly, we can use

``` r

fg_eventStudy(yc_CMSUST,dtset,output="scatter",nbd_back=5,nbd_fwd=6,
                title="Constant Maturity UST tenors around Fed Cuts at 5 days")
```

![Scatter plot of moves before and after Fed Rate
Cuts](reference/figures/README-EventStudies2-1.png)

## Retracement Graphs (New 12/2026)

What’s lagged? What’s outperformed? A retracement graph easily
identifies outliers when they are generally correlated to each other.
Given a set of assets and a time frame that identifies (e.g.) a peak and
a trough in markets, the idea is to see what the range of each asset was
from the start of the period until now. Starting with the relative
returns from a start date, and end date, and a subsequent date, the
[`fg_retracegraph()`](https://derekholmes0.github.io/FinanceGraphs/reference/fg_retracegraph.md)
function will plot those **and** a fraction that shows where the current
level is as a percentage of the ranges. Taking individual ranges for
each asset automatically controls for relative variances and wildly
different base levels.

There are several options for visualizing these returns, but the
prototypical one is to create a bar graph with the worst and best
returns (per asset) from a starting point and place the current level
within that interval. This concept can be applied to any time series
(including rates or spreads using the `denomninator="nom"` option).
Applying the concept to FX (example), one can identify a large rally in
the COP during the first three quarters of 2023, with the currency
bouncing off a low on 2022-11-22 and putting in a peak on 2023-09-25.
For a comparative analysis a year after that fact, we can plot returns
for that and other currencies relative to the low (starting point) for
the worst levels, the best levels and current levels. We can also add in
arrows for the movement between those dates for each asset, as well as a
**retracement percentage**, which is the percentile of the current level
relative to the extremes.

``` r

fg_retracegraph(nomfxdta,"2022-11-22::2023-09-25",plottype="all,explain,dates,retracevalues,",sorton="retrace",lastdate="2024-08-04",
                title="FX",denominator="start")
```

![FX Retracement](reference/figures/README-Retracement-1.png)

The graph easily shows us that the COP is still the outperformer, while
the BRL (up to that analysis date of 2024-08-04) has severely lagged.
Details are in the documentation for the function. There are several
options that add annotations to help understand the graph.

# LLM Integration

Skills files are now included in the `inst\skills\FinanceGraphs-usage`
directory under the local FinanceGraphs installation. They were created
with `arthurgailes/r-package-skills` and edited to enhance clarity and
accuracy.
