#' fg_tsboxplot:  Boxplots of time series
#' @name fg_tsboxplot
#' @title Boxplots to summarize time series
#' @description
#' Plots static summaries of time series in boxplot form.
#' @usage
#' fg_tsboxplot(indt,title="",xlab="",ylab="",
#'      breaks=c(7,30,90,360), doi="last", normalize="", orderby="",
#'      boxtype= "",
#'      dropset="",hilightcats="",
#'      addline="", #last/mean
#'      facetform="",
#'      ycoord=NULL,trimpctile=0,
#'      legend="insidetop",meltvar="variable",flip=FALSE,ptsize=3)
#'
#' @param indt  Input data.frame with at least one date variable and one or more vategorical variables, if melted.
#' @param title,xlab,ylab  TItles and Labels
#' @param breaks A list or text as follows
#'  * `<doiset>` : A dates of interest category, see [fg_get_dates_of_interest()]
#'  * list of integers: A list of days for which to go back in time, e.g. `c(7,30,360)` creates intervals for the last week, 1 week to 1 month, etc.
#'  * list of reals in `[0,1]` fractions of the dates in each category, e.g `c(0.2,1)` creates intevals with the last 20pct of dates, and any older.
#' @param doi Points or segments to overlay with latest observations, or changes since a particular date.
#' * `"last"` (Default)  Last date as a dot
#' * `"last,<d1>"` Segment from date `d1` to last date in input data.
#' * `"last,n"` Segment from `n`th date from the end to the end.
#' * `"date,<d1>"` Levels as of date `d1`
#' * `"none"`  No points or segments.
#' @param normalize Normalize data in some way prior to plotting.  Choices are
#' * `"byhistcat"`Transform data into percentiles within each variable and historical category
#' * `"byvar","zbyvar"`Transform data into percentiles (or z-scores) within each variable and historical category
#' @param orderby (Default `""`) Underlying categories are by default ordered as in `indt`, unless
#' * `"value","-value"` : Order by last value in series for each category or descending if `"-value"`
#' * `"date,<d1>","-date,<d1>"` : Order by value (or decreasing value) at date `<d1>`
#' * `"alpha","-alpha"` Order alphabetically in ascending or descnding orer.
#' @param boxtype Formatting of boxplots.  If in `"violin`,`"viobycat"` make a violin plot, otherwise show a full boxplot (with outliers turned off by default), with any aspects in `c("nostaple","nomedian","nobox")` taken out.
#' @param dropset  String or list with underlying categories to drop from graph
#' @param hilightcats String or list of underlying categories to highlight with differnt color in label.
#' @param addline in `c("mean","last")` Add a horizontal line across the mean of all observations or a smooth like across last observations
#' @param facetform (Default: "") Any faceting formula which includes text or factor columns in `indt`. See examples and note that facets can also be added using [ggplot2::facet_grid()] to the output graph.
#' @param ycoord (Default NULL) a two element list with limits on y corrdinates
#' @param trimpctile (Default 0) trims data before any plotting to fall within `c(trimpctile,1-trimpctile)` percentiles within each variable.
#' @param legend (Default `"insidetop"`). Where to put legend.  Choices are `c("inside","insidebottomleft","insidebottom","insidebottomright",
#'          "insidetopleft","insidetop","insidetopright","top","topleft","topright","bottom","bottomleft","bottomright","right","left","none")`
#' @param meltvar (Default: `"variable"` Name of variable with unit category.
#' @param flip (Default `FALSE`) If `TRUE` then categories are arranged vertically
#' @param ptsize (Default: 3) Size of points for `doi` parmeter
#' @returns A [ggplot2::ggplot()] object
#' @examples
#' fg_tsboxplot(eqtypx,breaks=c(7,30,360),normalize="byvar",hilightcats="QQQ",
#'        title="Equity prices, within ranges")
#' fg_tsboxplot(narrowbydtstr(eqtypx,"-2y::"),breaks="regm",normalize="byvar",
#'         hilightcats="QQQ",title="Equity prices, in regimes")
#' fg_tsboxplot(reerdta,breaks=c(0,0.2,0.5,1),doi="last",orderby="value",
#'         boxtype="nowhisker",facetform=". ~ REGION",title="Real Eff. Exch Rates")
#' fg_tsboxplot(reerdta,breaks=c(0,0.2,0.5,1),doi="last",orderby="value",
#'         addline="last",boxtype="violin",title="Real Eff. Exch Rates (Violin)")
#' @import data.table
#' @importFrom forcats fct_reorder
#' @importFrom rlang sym
#' @export
fg_tsboxplot<-function(indt,title="",xlab="",ylab="",
                      breaks=c(7,30,90,360), doi="last", normalize="", orderby="",
                      boxtype= "",
                      dropset="",hilightcats="",
                      addline="",
                      facetform="",
                      ycoord=NULL,trimpctile=0,
                      legend="insidetop",meltvar="variable",flip=FALSE,ptsize=3) {
    # Rename if necessary, premelt is if already in melted form, otherwise melt whatever we get
  vmin=vmax=vminalldta=vmaxalldta=normid=xlabel=ii=qlo=qhi=R1=R2=vmn=dtrolled=xo=labcolor=NULL

  # Preprocessing: get into data.table format
  # Create dt and dt_colnames
  list2env(generic_to_melt(indt,"dtm;dt_colnames",meltvar=meltvar),envir=environment(NULL))
  if(is.na(dt_colnames['date'])) {
    stop("fg_tsboxplot must have a date column")
  }

  # Misc date stuff
  alldts <- sort(unique(dtm[[1]]))
  dtlimits <- range(alldts)
  titadd <- list()

  break_set <- form_breakset(alldts,breaks) # reused code!
  break_set <- break_set[,histcolor:= fg_get_aesstring("boxplot",.N)][]
  tcollist <- dt_colnames[setdiff(names(dt_colnames),"date")]
  tcollist <- c("DT_ENTRY","histcat",unname(unlist(tcollist[!is.na(tcollist)])))

  dtm_1 <- break_set[dtm,on=.(BEG_DT_ENTRY<=DT_ENTRY,END_DT_ENTRY>DT_ENTRY)]
  dtm <- dtm_1[!is.na(histcat) & is.finite(value)][,DT_ENTRY:=BEG_DT_ENTRY][,.SD,.SDcols=tcollist]
  # R CMD does not like dots: dtm_good <- break_set[dtm,on=.(BEG_DT_ENTRY<=DT_ENTRY,END_DT_ENTRY>DT_ENTRY),verbose=TRUE][!is.na(histcat) & is.finite(value)]
  dtm <- dtm[,let(variable=fctr(variable),histcat=fctr(histcat))]
  if(grepl("byhistcat|byvar|zbyvar",normalize)) {
    cols_to_keep = names(dtm)
    dtm <- dtm[!is.na(value)][,`:=`(vmin=value,vmax=value)]
    dtmb <- dtm[,`:=`(vminalldta=min(vmin),vmaxalldta=max(vmax)),by=.(variable)]
    dtm  <- dtmb[,`:=`(pctbyhistcat=100*(value-min(vmin))/(max(vmax)-min(vmin)),
                    pctbyvar=100*(value-vminalldta)/(vmaxalldta-vminalldta),
                    pctzbyvar=(value-mean(value))/stats::sd(value) ),by=.(variable,histcat)]
    dtm <- dtm[,value:=NULL]
    dtm <- dtm[,c("value"):=.SD,.SDcols=paste0("pct",normalize)][!is.nan(value)]
    dtm <- dtm[,.SD,.SDcols=cols_to_keep]
    exp_set <- data.table(normid=s("byhistcat;byvar;zbyvar"),normexp=s("Pctile within hist category;Pctile within variable;ZScore by hist cat, variable"))
    #titadd["norm"] <- paste0("Scaled to ",exp_set[normid==normalize]$normexp)
    ylab <- paste0(ylab, exp_set[normid==normalize]$normexp)
    }

  # NEed to get highlights done before doi
  labelcol<-"variable"
  if(length(s(hilightcats))>0) {
    hilightcolor <- fg_get_aesstring("boxplotcat")
    labelcol <- "xlabel"
    labelcolordf <- dtm[,.SD[1],by=.(variable)][,let(labcolor="black")]
    labelcolordf <- labelcolordf[data.table(variable=s(hilightcats)),labcolor:=hilightcolor,on=.(variable)]
    dtm <- dtm[,let(xlabel=variable)] # FOr future expansion if I actually change the text, like before
   }  # COuld combine the two and not get fancy

    # orderby: last;  value,dt: alpha: DEfault order it ins
    orderbyargs <- c(s(tolower(orderby),sep=","),0,0)
    direc <- ifelse(substr(orderbyargs[[1]],1,1)=="-",-1,1)
    orderds <- dtm[,.SD[.N],by=.(variable)][,ii:=.I]
    if(grepl("value",orderbyargs[[1]])) {
      orderds <- orderds[order(direc*value)][,ii:=.I]  # Default: Last
      titadd['order']<-"sorted on last"
    }
    if(grepl("date",orderbyargs[[1]])) {
      bdt <- suppressWarnings(lubridate::as_date(orderbyargs[2]))
      orderds <- dtm[DT_ENTRY<=bdt,.SD[.N],by=.(variable)][order(direc*value)][,ii:=.I]
      titadd['order']<-paste("sorted as of ",format(bdt,"%m-%d-%y"))
    }
    if(grepl("alpha",orderbyargs[[1]])) {
      orderds <- orderds[order(as.character(variable),decreasing=(direc<0))][,ii:=.I]
    }
    # Reduce outliers if desired
    if(trimpctile>0) {
      dtaq = dtm[,.(qlo=stats::quantile(value,trimpctile,na.rm=T),qhi=stats::quantile(value,1-trimpctile,na.rm=T)),by=.(variable)]
      dtm  = dtaq[dtm,on=.(variable)][data.table::between(value,qlo,qhi)]
    }
    dtm <- orderds[,.(variable,ii)][dtm,on=.(variable)]
    tlabels<-break_set$histcat
    dtoi=data.table()

        # doi separate from orderby, just for flexibility
    doiargs = c(s(doi,sep=","),0,0)
    if(!(tolower(doiargs[1]) %in% c("none","nolast"))) {
      bdt <- suppressWarnings(lubridate::as_date(doiargs[2]))
      if( is.na(bdt) ) bdt<-alldts[length(alldts)-as.numeric(doiargs[2])]
      dtoi <- dtm[DT_ENTRY==bdt,][,rno:=1]
      titadd["doi"] <- paste0("Dot: ",ifelse(bdt<dtlimits[2],format(bdt,"%Y-%m-%d"),"Last"))
      if( !doiargs[1]=="date" & bdt<dtlimits[2]) {
        dtoi <- rbindlist(list(dtoi, dtm[,.SD[.N][,rno:=2],by=.(variable)]),use.names=TRUE)
        titadd["doi"] <- paste0("Bar from ",min(dtoi$DT_ENTRY)," to Last")
      }
    }

    # Labels if needed
    boxlist <- s(tolower(boxtype))
    whisker_color=staple_color=box_color=NULL
    median_color <- "gray50"
    outlier_shape <- ifelse("outlier" %in% boxlist, 16,NA_integer_) # default off
    if( "nowhisker" %in% boxlist) { whisker_color  <- NA_character_ }
    if( "nostaple" %in% boxlist) { staple_color <- NA_character_ }
    if( "nomedian" %in% boxlist) { median_color <- NA_character_ }
    if( "nobox" %in% boxlist) { box_color <- NA_character_ }

    # g1 <- ggplot(dtm,aes(x=forcats::fct_relevel(!!sym(labelcol),as.character(orderds$variable)),y=value,fill=histcat))
    dtm <- dtm[,xo:=forcats::fct_reorder(get(labelcol),ii)]
    g1 <- ggplot(dtm,aes(x=xo,y=value,fill=histcat))
    if( any(grepl("violinbycat",boxlist)) ) {
      g1 <- g1 + geom_violin(trim=TRUE)
    }
    else if (any(grepl("vio",boxlist))) {
      g1 <- g1 + geom_violin(aes(x=xo,y=value),inherit.aes=FALSE,trim=TRUE)
    }
    else {
      g1 <- g1+geom_boxplot(outlier.shape=outlier_shape,whisker.color=whisker_color,median.color=median_color,
                            staple.color=staple_color,aes(fill=histcat))
    }
    g1 <- g1+scale_fill_manual(values=with(break_set,stats::setNames(histcolor,histcat)))
    if(nrow(dtoi)>0) {
      last_color <- fg_get_aesstring("boxplotlast")
      ptscast <- dcast(dtoi[,let(rno=paste0("R",rno))], ...  ~ rno)
      ptscast <- ptscast[,xo:=forcats::fct_reorder(get(labelcol),ii)]
      dotvar  <- ifelse("R2" %in% names(ptscast),"R2","R1")
      g1<-g1+geom_point(aes(x=xo,y=!!sym(dotvar)),color=last_color,size=ptsize,data=ptscast)
      if(dotvar=="R2") {   # Line from date
        g1<-g1+geom_segment(aes(x=xo,xend=xo,y=R2,yend=R1),data=ptscast,color=last_color,linewidth=1)
      }
      if(addline=="last") {  # Line through last
        g1<-g1+geom_smooth(aes(x=as.numeric(xo),y=!!sym(dotvar)),color=last_color,data=ptscast,alpha=0.2)
      }
    }
    # Legends
    g1 <- g1+labs(title=title, caption=paste(titadd,collapse="\n"), x=xlab,y=ylab)
    g1 <- g1+fg_current_theme()
    if( labelcol=="xlabel") {  # Gymnastics to avoid ggtext/markdown fixes
      g1 <- g1 + geom_text(data=labelcolordf, aes(x=variable,y=-Inf,label=as.character(variable),color=I(labcolor)),
                           angle = 90, hjust = 1.15, vjust = 0.5,size = 8.8 / ggplot2::.pt,inherit.aes=FALSE)
      g1 <- g1 + coord_cartesian(clip = "off")
      g1 <- g1 + theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, size = 8.8, colour = "transparent"))
    }
    if(nchar(facetform)>0) {
        g1 <- g1+facet_grid(facetform,drop=TRUE,scales="free",space="free")
        g1 <- g1+theme(strip.text.y = element_text(size=11,color="black", face="bold"),
                          strip.background=element_rect(fill=fg_get_aesstring("boxplotfacet")))
        }
    if(addline=="mean") {
        dmn <- dtm[,.(vmn=mean(value,na.rm=T)),by=.(histcat)]
        g1 <- g1+geom_hline(aes(yintercept=vmn),data=dtm[,.(vmn=mean(value,na.rm=T))],
                            color=fg_get_aesstring("boxplotlast"), linewidth=1.5)
    }
    if(flip==TRUE) {
      g1 <- g1+coord_flip(ylim = ycoord)
    }
    else {
      g1 <- g1 + scale_y_continuous(limits=ycoord)
    }
    return(g1)
}


#' @name fg_retracegraph
#' @title Retracement Graphs
#' @description Plots a novel retracement graph capable of normalizing wildly different time series.
#' @param indt A long-form (normalized) time series `data.frame()` with at least one date column and a key (variable) columns.
#' @param dtstr Date string of the form "yyyy-mm-dd::yyyy-mm-dd" with representing beginning and end of retracement periods
#' @param lastdate Last date to consider in retracement analysis, if not latest date in input data.   Default: NULL
#' @param plottype Type of plot to produce, with optional options after commas. Choices are:
#' |`plottype`|Description|
#' |:--------:|:--------------------------------------|
#' |`range`|Lowest and Highest values per symbol within dates `dtstr`|
#' |`all` (Default)|Lowest and Highest values per symbol within dates `begstr::lastdate`|
#' |`dates`|Exact levels at endpoints of `dtstr`|
#'
#' possibly with the following options:
#'
#' |`option`|Alias|Description|
#' |:--------:|:--------------------------------------|
#' |`nopct`||Suppress percent retracement dots|
#' |`normpct`||Normalize percent retracement dots to fill graph|
#' |`dates`|`date`|Add points for values at endpoints of `dtstr`|
#' |`invert`||Display points as (denominator/value)|
#' |`retracelabels`||Adds repeled variable level at retracement percentages|
#' |`titleonly`||Do not decorate title with date information|
#' |`noexplanation`||Suppress explanatory captions and subtitles|
#' |`explain`||Add explanatory notes onto first symbol|
#' |`portrait`||Ensure graph is portrait|
#' |`landscape`||Ensure graph is landscape|
#'
#' Note that the default orientation is landscape unless the number of variable is more than the
#' saved aesthetic `rt_n_to_portrait`.
#'
#' For example, `all,nopct` produces a graph with a line segment representing the lowest and highest percentage moves from the start
#' level for each variable.  It includes the last level, but does not put a retracement percentage point.
#'
#' @param denominator How to normalize data on graph. Changes (e.g. from start to end date) are all divided by this value. Choices are:
#' |`denominator`|Alias|Description|
#' |:--------:|:--------------------------------------|
#' |`start` (Default)||Graph points are shown as percentage changes from start of `dtstr`|
#' |`end`||Graph points are shown as percentage changes from end of `dtstr`|
#' |`avg`||Graph points are shown as percentage changes from average over `dtstr`|
#' |`nom`|`1`|Graph points are not normalized (useful for rates or spreads)|
#'
#' @param sorton How to sort items on graph.  Options are
#' |`sorton`|Description|
#' |:--------:|:--------------------------------------|
#' |`retrace` (Default)|Percentage of retracement|
#' |`alpha`|Alphabetical order|
#' |`nosort`|No sorting applied|
#' @param title Title for Graph, which will have explanatory verbiage appended unless `titleonly` is in `plottype`
#' @param meltvar Grouping variable, typically with asset names. Default: `"variable"`
#' @param centerpct Center of percentage retracements in percentage terms.  (Default 0.5)
#' @param exclude List or Semi-colon delimited string of `group_var` to omit. Default `""`
#' @param meltvar Variable containing levels of time series.
#' @param ycoord Override largest y coordinates for graph.  Default (-Inf,+Inf)
#' @param eliminate_n Excludes `eliminate_n` largest movers from graph. (Default 0)
#' @return `ggplot2` object with retracement graph
#' @details DETAILS
#' @examples
#' require(data.table)
#' dtstr = "2022-11-22::2023-09-25"
#' dtlist <- extenddtstr(dtstr,rtn="list")
#' # Set the stage for what period we are looking at. Assume the data ends at 2024-08-04
#' eventset<-data.table(DT_ENTRY=dtlist[1], END_DT_ENTRY=dtlist[2],color="#9595FFFF")
#' fgts_dygraph(nomfxdta,rebase=",100",
#'          title="FX retracement data, using blue area as reference period",
#'          events="dt,Today/EndofAnalysis,2024-08-04",event_ds=eventset)
#' # Retrace Graph
#' fg_retracegraph(nomfxdta,"2022-11-22::2023-09-25",plottype="all,explain,retracevalues", title="FX")
#' @rdname fg_retracegraph
#' @importFrom rlang sym
#' @export
fg_retracegraph <- function(indt,dtstr,lastdate=NULL,plottype="all",denominator="start",sorton="retrace",
                              exclude="",title="",centerpct=0.5,ycoord=c(-Inf,+Inf),eliminate_n=0,meltvar="variable") {
  str=varstub=pctof=denstub=dentitle=varstub_lo=varstub_hi=varstub_last=denom=NULL
  idx_now=idx_min=idx_max=idx_end=idx_start=pctofrange=tlabel=exp_short=expl=NULL
  plotoptions <- s(tolower(plottype),sep=",")[-1]
  plottype <- s(tolower(plottype),sep=",")[1]
  denominator<-tolower(denominator); sorton<-tolower(sorton)
  list2env(generic_to_melt(indt,"dtm;dt_colnames",meltvar=meltvar),envir=environment(NULL))
  dtm <- dtm[!data.table(variable=s(exclude)),on=.(variable)]
  dttonow <- extenddtstr(dtstr,maxdt=as.Date(lastdate %||% max(dtm$DT_ENTRY)))
  message_if(the_fg$verbose,"fg_retracegraph(",plottype," normd by ",denominator, "sort on ",sorton, ") from ",dtstr," measured at ",dttonow)
  indt_tonow <- narrowbydtstr(dtm,dttonow)[order(variable,DT_ENTRY)]
  indt_todt <- narrowbydtstr(dtm,dtstr)[order(variable,DT_ENTRY)]
  dtlist <- as.character(extenddtstr(dtstr,rtn="list"))

  # variable names
  varmap = data.table(str=s("range;all;dates"),varstub_lo=s("min_todt;min_tonow;start"), varstub_hi=s("max_todt;max_tonow;end"),
                      varstub_last=s("now;now;now"),varstub=s("_todt;_tonow;_todt"), exp_short=s("period ;pdtonow ;period"),
                      expl=c(paste0("Bar is min/max over ",dtstr),paste0("Bar is min/max over ",dttonow),
                             paste0("Bar ends are pts at ",dtlist[1]," and ",dtlist[2])))
  if( nrow(tmplist <- varmap[str==plottype,])<=0 ) { stop("fg_retracegraph: ", plottype," not a valid option")}
  list2env(setNames(as.list(tmplist), s("tstr;varstub_lo;varstub_hi;varstub_last;varstub;exp_short;expl")),envir=environment(NULL))

  # Denominators
  denmap <- data.table(str=s("avg;first;start;end;last;nom;1"),
                       denstub=c(varstub,"","","","","",""),
                       pctof=s("avg;start;start;end;end;n1;n1"),
                       dentitle=c(rep("Pct Change",5),rep("Change",2)),
                       pctstring=c("avg",dtlist[[1]],dtlist[[1]],dtlist[[2]],dtlist[[2]],"",""))
  denmap <- denmap[denominator==str,][,let(pctof=paste0(pctof,denstub),dentitle=paste0(dentitle," from ",pctof))][]
  list2env(denmap,envir=environment(NULL))

    # Sorting variable
  catorder <- dtm[,.SD[1],by=.(variable)][,.(variable,origorder=.I)]
  sorton <- data.table(str=s("retrace;alpha;nosort"), sortvar=s("pctofrange;variable;origorder"))[str==sorton,]$sortvar

  # Statistics and endpoints values
  dtstat_tonow  <- indt_tonow[,.(avg_tonow=mean(value,na.rm=T),min_tonow=min(value,na.rm=T),max_tonow=max(value,na.rm=T),
                                 start=first(value),now=last(value),n1=1 ),by=.(variable)]
  dtstat_range  <- indt_todt[,.(avg_todt=mean(value,na.rm=T),min_todt=min(value,na.rm=T),max_todt=max(value,na.rm=T),
                                end=last(value)),by=.(variable)]
  sdcols <- c("variable","start","end",varstub_lo,varstub_hi,varstub_last,pctof)
  uall <- dtstat_tonow[dtstat_range,on=.(variable)][,.SD,.SDcols=sdcols]
  setnames(uall, s("variable;start;end;min;max;now;denom"))

  bad_vars <- uall[abs(min-max)<=0.001,.(variable)]
  uall <- uall[!bad_vars,on=.(variable)]
  if(nrow(bad_vars)>0) { message("fg_retracegraph: dropping ",bad_vars$variable, " which have no movement") }
  if(nrow(uall)<=0) { stop("fg_retracegraph: No data to plot")}
  vnames <- s("start;min;max;now;end")
  # Invert if requested
  invert <- rep("invert" %in% plotoptions,nrow(uall))
  uall <- uall[, paste0("idx_",vnames) := lapply(.SD,\(x) fifelse(invert, 100*(denom/x-1), 100*(x/denom-1))),  .SDcols=vnames]
  if("invert" %in% plotoptions) {
    uall <- uall[, let(pctofrange=100*(-(idx_now-idx_max)/(idx_max-idx_min)-centerpct), pctofdates=100*(idx_now-idx_end)/(idx_start-idx_end)-centerpct)]
  }
  else {
    uall <- uall[, let(pctofrange=100*((idx_now-idx_min)/(idx_max-idx_min)-centerpct), pctofdates=100*(idx_now-idx_end)/(idx_start-idx_end)-centerpct)]
  }
  uall <- catorder[uall,on=.(variable)][order(get(sorton))]

  # Eliminate top n movers
  if(eliminate_n>0) { uall <- uall[frank(abs(get(sorton)))<=(nrow(uall)-eliminate_n),]  }

  # Normalize pctchange if needed
  ycoord_dta <- range(uall[,.SD,.SDcols=patterns("^idx")])
  ycoord <- c(pmax(ycoord[1],ycoord_dta[1]), pmin(ycoord[2],ycoord_dta[2]))
  if("normpct" %in% plotoptions) {
    mult <- 0.8*(ycoord[2]-ycoord[1])/(max(uall$pctofrange)-min(uall$pctofrange))
    message("Normalizing with mult",mult, "range of prev pctofrange=", range(uall$pctofrange))
    uall <- uall[, pctofrange:=mult*pctofrange][]
  }
  g1=ggplot(uall) + geom_pointrange(aes(x=variable,y=idx_now,ymin=idx_min,ymax=idx_max),
                                    color=fg_get_aesvalue("rt_bar_color"),alpha=1,
                                    size=fg_get_aesvalue("rt_bar_ptsize"),
                                    linewidth=fg_get_aesvalue("rt_bar_size"),
                                    shape=fg_get_aesvalue("rt_bar_shape"))
  if(!("nopct" %in% plotoptions)) {
    g1 <- g1 + geom_point(aes(x=variable, y=pctofrange),color=fg_get_aesvalue("rt_pctrt_color"),size=fg_get_aesvalue("rt_pctrt_size"),
                          shape=fg_get_aesvalue("rt_pctrt_shape"))
  }
  if("retracelabels" %in% plotoptions) {
    g1 <- g1 + ggrepel::geom_text_repel(aes(x=variable, y=pctofrange,label=variable), color=fg_get_aesvalue("rt_label_color"),
                                        size=fg_get_aesvalue("rt_label_size"), fontface="bold")
  }
  if("retracevalues" %in% plotoptions) {
    g1 <- g1 + ggrepel::geom_text_repel(aes(x=variable, y=pctofrange,label= sprintf("%-4.0f",pctofrange)), color=fg_get_aesvalue("rt_label_color"),
                                        size=fg_get_aesvalue("rt_label_size"), fontface="bold")
  }
  if("explain" %in% plotoptions) {
      expldta <- uall[,.SD[1],.SDcols=patterns("^(variable|idx)"),] |> melt(id.vars=c("variable"),variable.name = "stat")
      expldta <- expldta[!data.table(stat=s("idx_start;idx_end")), on=.(stat)]
      expldta <- expldta[, tlabel:=fifelse(stat=="idx_now","now",gsub("idx_",exp_short,as.character(stat)))]
      g1 <- g1 + ggrepel::geom_text_repel(aes(x=variable, y=value,label=tlabel),
                                          color=fg_get_aesvalue("rt_explain_color"),size=fg_get_aesvalue("rt_explain_size"),
                                          fontface=fg_get_aesvalue("rt_explain_face"),data=expldta)
    }
  if(length(intersect(s("dates;date"),plotoptions))>0) {
    g1 <- g1 + geom_segment(aes(x=variable,y=idx_start,yend=idx_end), position=position_nudge(x=fg_get_aesvalue("rt_datearrow_nudge")),
                                color=fg_get_aesvalue("rt_datearrow_color"), linewidth=fg_get_aesvalue("rt_datearrow_width"),
                                arrow=arrow(type="closed"))
  }

  g1 <- g1+geom_hline(yintercept=0,color=fg_get_aesvalue("rt_zeroline"),linewidth=fg_get_aesvalue("rt_zeroline_width"))
  g1 <- g1+theme(panel.grid.major=element_line(color=fg_get_aesvalue("rt_gridcolor")))

  x_title <- fifelse("titleonly" %in% plotoptions,title,paste0(title,fifelse("invert" %in% plotoptions,"(Inverted)","")," Retracement over ",dtstr))
  g1 <- g1+labs(title=x_title, x="",y=dentitle)
  if(!("noexplanation" %in% plotoptions)) {
    subt <- paste0(", Diamond: Last as pct of range ",fifelse(centerpct>0,paste0(" less ",100*centerpct," pct"),""))
    subt <- paste0(expl," as pct chg from ",pctof,". Dot: Latest", fifelse("nopct" %in% plotoptions,"",subt))
    g1 <- g1+labs(subtitle=subt, caption=paste("Sorted by",sorton))
  }
  xorder <- uall$variable
  if(!("landscape" %in% plotoptions)) {
    if("portrait" %in% plotoptions || length(unique(uall$variable))>=fg_get_aesvalue("rt_n_to_portrait")) {
      g1<- g1 + coord_flip()
      xorder=rev(xorder)
    }
  }
  g1 <- g1 + scale_x_discrete(limits=xorder) #  + scale_y_continuous(limits=ycoord)
  g1 <- g1+fg_current_theme()
  return(g1)
}

