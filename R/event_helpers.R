# https://cran.r-project.org/web/packages/RegimeChange/vignettes/introduction.html

#' @title Add Regime change events to time series graphs
#' @name fg_RegimeChange
#' @description Wrapper around the function [RegimeChange::detect_regimes()] to create events for [fgts_dygraph()]
#' @param indta Time series `data.table` with a date as the first column and a value series as the second column.
#' @param series Which series in `indta` to apply changepoints to
#' @param usereturns (default TRUE) LOgical to take log returns before changepoint calculations.
#' @param ... Parameters passed to [RegimeChange::detect_regimes()]
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @details Change points with no avavilable confidence intervals will be shown, but not colored.
#' @examples
#' if (requireNamespace("RegimeChange", quietly = TRUE)) {
#' dta <- tail(eqtypx[,.(date,QQQ,TLT)],260)
#' eventdt = fg_RegimeChange(dta,bootstrap_reps=30)
#' fgts_dygraph(dta,event_ds=eventdt,title="With Breakouts")
#' }
#' @import data.table
#' @import RegimeChange
#' @export
fg_RegimeChange<-function(indta,usereturns=TRUE,series=NULL,...) {
  estimate<-irow<-icol<-NULL
  setnames(dts <- indta[,1][,value:=.I], c("DT_ENTRY","value"))
  icol <-  ifelse(is.null(series),1,which(names(indta)==series))
  if(usereturns) {
    indta <- indta[,lapply(.SD, \(x) c(0,diff(log(x),1))), .SDcols=!1]
  }
  onereg <- function(icol) {
    result <- RegimeChange::detect_regimes(indta[[icol]],...)
    confi<-rbindlist(lapply(result$confidence_intervals,as.data.table))[,let(text=names(indta)[[icol]],irow=.I,estimate=as.numeric(estimate))]
    #  confi<- cbind(indta[confi$estimate,.SD,.SDcols=names(indta)[c(1,icol)]],  confi)
    confimelt <- melt(confi,id.vars=c("text","irow"))[,let(value=as.integer(round(value,1)))]
    confimelt <- dts[confimelt,on=.(value)][order(irow,variable)]
    thiscolor <- fg_get_aesstring("lines")[[icol]]
    eset <- confimelt[,.(text,DT_ENTRY=.SD[variable=="lower",]$DT_ENTRY,END_DT_ENTRY=.SD[variable=="upper",]$DT_ENTRY, color=alpha(thiscolor,0.1)), by=.(irow)]
    eset <- eset[,.SD[1],by=.(irow)][,irow:=NULL]
    eset <- rbindlist(list( confimelt[variable=="estimate"][,.(text=paste(text,format(DT_ENTRY,"%m-%d")),DT_ENTRY,END_DT_ENTRY=DT_ENTRY,
                                                               color=thiscolor,loc="bottom")], eset),use.names=TRUE,fill=TRUE)
    return(eset[!is.na(DT_ENTRY),][])
  }
  return(onereg(icol))
}

#' Event Helpers : fg_addbreakouts
#'
#' @title Add Breakout events to time series plots
#' @name fg_addbreakouts
#' @description Wrapper around the function [ecp::e.divisive()] to create events for [fgts_dygraph()]
#' @param indta Time series `data.table` with a date as the first column and a value series as the second column.
#' @param annotationstyle String in set (`singleasdate`,`singleasvalue`,'breakno')
#' @param ... Parameters passed to [ecp::e.divisive()]
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @examples
#' if (requireNamespace("ecp", quietly = TRUE)) {
#' dta <- tail(eqtypx[,.(date,QQQ,TLT)],2*260)
#' fgts_dygraph(dta,event_ds=fg_addbreakouts(dta,min.size=66,R=40),title="With Breakouts")
#' }
#' @import data.table
#' @export
fg_addbreakouts<-function(indta,annotationstyle="singleasdate",...) {
  indt2 <- indta[stats::complete.cases(indta)]
  res <- ecp::e.divisive(indt2,...) # Takes a while
  bo_only <- indta[res$estimates,]
  thiscolor <- fg_get_aesstring("breakout")
  tortn <- data.frame(DT_ENRY=bo_only[[1]],text="Bad Anotation Style",loc="top",color=thiscolor)
  rtntxt <- switch(annotationstyle,
                   "singleasdate" = paste0("Brk:",lapply(bo_only[[1]],as.character)),
                   "breakno"      = paste0("Brk:",seq(1,nrow(res$loc))),
                   "singleasvalue"= paste0("Brk:",format(bo_only[[2]],digits=3))
  )
  tortn$text <- rtntxt
  return(data.table(tortn))
}

#' Event Helpers : fg_findTurningPoints
#'
#' @name fg_findTurningPoints
#' @title Add turning points to time series graphs
#' @param indta Time series `data.table` with a date as the first column and a value series as the second column,
#' or a [prophet::prophet()] object
#' @param rtn string with what to return ('dates','data','all')
#' @param method string describing method of finding Turning Points
#' * `"pctchg"` : (Default) Find `npts` largest percentage changes with a miniumum window between them
#' * `"cpm"` : Uaw [cpm-package] to find change points
#' @param npts Number of change points to find
#' @param pts_of_interest string in 'change' (default) or 'value'
#' @param pctabovemin Minimum percentage change to look for.
#' @param maxwindow  Integer (default -1) which limits (if positive) the minimum number of observations between change points.
#' @param cpmmethod String (default: "GLM") passed to [cpm::processStream()]
#' @param addlast Logical (default: FALSE) to add an event with final observation.
#' @param ... Additional parameters passed to [cpm-package]
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @examples
#' dta <-eqtypx[,.(date,QQQ,TLT)]
#' fgts_dygraph(dta,event_ds=fg_findTurningPoints(dta),title="With turningPoints")
#' @import data.table
#' @export
fg_findTurningPoints<-function(indta,rtn="dates",
                            method="pctchg",npts=10,pts_of_interest="change",pctabovemin=0.05,maxwindow=-1,addlast=FALSE,cpmmethod="GLR",...) {
  daysfrommin<-goodpt<-ino<-loc<-pctchg_func<-NULL
  pts <- data.table()
  tcolors <- fg_get_aesstring("turningpoints")
  if("prophet" %in% class(indta)) {
      ydta <- data.table(DT_ENTRY=as.Date(indta$history$ds),value=indta$history$y)
      pts <-ydta[data.table(DT_ENTRY=as.Date(indta$changepoints)),on=.(DT_ENTRY)]
      pts <- pts[,.(DT_ENTRY,text="TP",color=tcolors[[2]],loc="bottom")]
      method <- "prophet"
  }
  if(method=="pctchg") { # Not perfect, on values
    v1a <- copy(indta)[,c(1,2)]
    setnames(v1a,c("DT_ENTRY","value"))
    v1a  <- v1a[,let(DT_ENTRY=as.numeric(DT_ENTRY),goodpt=1,daysfrommin=0,origvalue=value,value=value-min(value,na.rm=T))]
    pctchg_func <- function(pts,v1a,dir,npts,maxwindow,pctabovemin) {
      u1a <- copy(v1a);
      for( i in 1:ceiling(npts/2)) {
        thiswindow <- maxwindow
        if(maxwindow<0) { thiswindow <- nrow(indta)/(10*(i/2)**0.7) }
        u2 <- u1a[order(dir*value)][,.SD[1]][,let(dir=dir,ino=i)]
        pts <- DTappend(pts,u2)
        u1a <- u1a[,let(daysfrommin=abs(DT_ENTRY-u2[[1,"DT_ENTRY"]]))][order(daysfrommin)]
        u1a$goodpt <- fifelse(u1a$daysfrommin>thiswindow,1,0)
        u1a$goodpt <- fifelse(u1a$goodpt==1 & (dir*u1a$value/u2$value<dir*(1+dir*pctabovemin)),0,u1a$goodpt)
        u1a <- u1a[goodpt==1,]
        if(nrow(u1a)<=0) { break; }
      }
      return(pts)
    }
    pts <- pctchg_func(pts,v1a,+1,npts,maxwindow,pctabovemin)
    pts <- pctchg_func(pts,v1a,-1,npts,maxwindow,pctabovemin)
    pts <- pts[,let(text=paste0("TP_",ifelse(dir==1,"BOT","TOP"),"_",ino),color=ifelse(dir==1,tcolors[[2]],tcolors[[1]]),loc="bottom")]
  }
  if(grepl("cpm",method)) { # Needs to be on returns
    message("fg_findTurningPoints: Only non-missing values used for cpm")
    indta <- stats::na.omit(indta)
    cpts <- cpm::processStream(indta[[2]],cpmmethod,startup=floor(nrow(indta)/20),...)
    pts_toget <- ifelse(pts_of_interest=="detect","detectionTimes","changePoints")
    pts <- indta[cpts[[pts_toget]]][,1]
    setnames(pts,c("DT_ENTRY"))
    pts <- pts[.(DT_ENTRY,text="TP",color=tcolors[[2]],loc="bottom")]
  }
  if(addlast & !any(grepl("CURR",pts$text))) { 0
    pts <- rbindlist(list(pts,indta[DT_ENTRY==max(DT_ENTRY),][,.(DT_ENTRY,text="CURR",color="black",loc="bottom")]),fill=TRUE)
  }
  if(rtn=="dates") {  tortn <- pts[,.(DT_ENTRY,text,color,loc)] }
  else if(rtn=="data") { tortn  <- pts[,.SD,.SDcols=!s("value;origvalue")][indta,on=.(DT_ENTRY)][order(DT_ENTRY)] }
  else if(rtn=="all") { tortn  <- pts[order(DT_ENTRY)] }
  tortn$DT_ENTRY=as.Date(tortn$DT_ENTRY)
  return(tortn)
}

#' Event Helpers : fg_ratingsEvents
#'
#' @name fg_ratingsEvents
#' @title Add colored ratings levels to time series graphs.
#' @param credit String with name of credit to look up in 'ratings_db'
#' @param ratings_db A 'data.table' or 'data.frame' with the all of the following columns:
#'
#' | column | description | type |
#' |:-----|:-----|:---|
#' | `CREDIT` | Name of credit  | `character` |
#' | `AGENCY` | Name of ratings agency  | `character` |
#' | `RATING`   | Rating assigned  | `character` |
#' | `WATCH`   | Watch denoted by anything with "+" or "-" in the string | `character` |
#' | `DT_ENTRY`  | Date which ratings or ratings change was issued | `Date` |

#' @param agency String (default 'S.P') with 'AGENCY to look up in 'ratings_db'
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @details
#' Investment grade ratings are shaded in blue, High Yield are in red. Darker areas are closest to the cutoff between the two.
#' @examples
#' data("nomfxdta")
#' copdta <- nomfxdta |> dplyr::filter(variable=="COP")
#' fgts_dygraph(copdta,title="COP with Ratings",dtstartfrac=0.3,
#'         event_ds=fg_ratingsEvents("COLOM",ratings_db,agency="S.P"))
#'
#' @import data.table
#' @rdname Event_Helpers
#' @export
fg_ratingsEvents<-function(credit,ratings_db,agency="S.P") { # CERDIT,AGENCY,RATINGS,DT_ENTRY
  CREDIT=AGENCY=WATCH=WATCHNUM=NUMRAT=RATING=NULL
  trats = ratings_db |> dplyr::filter(CREDIT==credit & AGENCY==agency)
  trats = trats |> dplyr::left_join(ratingsmapmelt,by=c("AGENCY",c("RATING"="RATCHAR"))) |> dplyr::mutate(WATCH= stringr::str_extract(WATCH,"(\\-|\\+)"))
  trats = trats |>  dplyr::left_join(dplyr::tibble(WATCH=s("+;-"),WATCHNUM=c(-0.5,+0.5)), by="WATCH") |>
    dplyr::mutate(WATCHNUM=dplyr::coalesce(WATCHNUM,0)) |>
    dplyr::mutate(NUMRAT12=12*(NUMRAT+WATCHNUM)) |> dplyr::arrange(CREDIT,AGENCY,DT_ENTRY)
  trats = trats |> dplyr::group_by(CREDIT,AGENCY) |> dplyr::mutate(END_DT_ENTRY=dplyr::lead(DT_ENTRY,1,default=Sys.Date()))
  ratingscolors = rbindlist(list(
    data.frame(NUMRAT12=12*8+seq(0,3*12,1),color=grDevices::colorRampPalette(c("#ffffff","#6161ff"),alpha=0.4)(37)),
    data.frame(NUMRAT12=12*11+seq(1,5*12,1),color=grDevices::colorRampPalette(c("#f56462","#ffffff"),alpha=0.4)(60))     ))
  trats <- trats |> dplyr::left_join(ratingscolors,by="NUMRAT12") |> dplyr::ungroup()
  tdates <- trats |> dplyr::transmute(category="ratings",text=RATING,DT_ENTRY,END_DT_ENTRY,color,loc="bottom")
  tdates <- data.table(tdates,key=c("DT_ENTRY","END_DT_ENTRY"))
  return(tdates)
}

#' Event Helpers: fg_cut_to_events
#' @name fg_cut_to_events
#' @title Cut a univariate time series into colored event bars.
#' @param indta Time series `data.table` with a date as the first column and a value series as the second column.
#' @param ncutsperside : Integer with number of colors to use on each side of 'center'
#' @param center : String or Double as follows:
#' * Double (default 0) Normalize data by subtracting `center`
#' * `"median"` Normalize data by subtracting median of all observations.
#' * `"zscore"` Normalize data by using standard [scale()] function
#' @param invert Use opposite color schemes for data, i.e. "red" for good outcomes
#' @param extend Logical (Default: TRUE) to extend data to today (`Sys.Date()`)
#'data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAABIAAAASCAYAAABWzo5XAAAAbElEQVR4Xs2RQQrAMAgEfZgf7W9LAguybljJpR3wEse5JOL3ZObDb4x1loDhHbBOFU6i2Ddnw2KNiXcdAXygJlwE8OFVBHDgKrLgSInN4WMe9iXiqIVsTMjH7z/GhNTEibOxQswcYIWYOR/zAjBJfiXh3jZ6AAAAAElFTkSuQmCC
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @examples
#' smalldta <- narrowbydtstr(eqtypx[,.(date,IBM,QQQ)],"-2y::")
#' events <- fg_cut_to_events(consumer_sent,center="zscore")
#' fgts_dygraph(smalldta,title="With Sentiment ranges",event_ds=events)
#' @details
#' Always uses first date column and first numeric columns in data.  If `indta` has multiple series, filter them before calling the function.
#'
#' @import data.table
#' @export
fg_cut_to_events<-function(indta,ncutsperside=4,center=0,extend=TRUE,invert=FALSE) {
  tmpcat<- NULL
  dt_colname <- find_col_bytype(indta,lubridate::is.instant)
  val_colname <- find_col_bytype(indta,is.numeric)
  tmpdta <- data.table(indta)[,.(DT_ENTRY=get(dt_colname), value=get(val_colname))]
  if(extend==TRUE) {
    tmpdta <- rbindlist(list(tmpdta,data.table(DT_ENTRY=Sys.Date(),value=NA_real_)))
    setnafill(tmpdta,"locf")
  }
  tcolors <- fg_get_aesstring("eventset")
  xcenter<-0
  if(is.numeric(center)) { xcenter <-center }
  else if (center=="median") { xcenter <- stats::median(tmpdta[["value"]]) }
  else if (center=="zscore") { tmpdta[["value"]] <- as.vector(scale(tmpdta[["value"]])) }
  else {
    stop("overlay_eventset: dont know how to deal with ",center)
  }
  sgn_mult <- ifelse(invert==TRUE,-1,1)
  tmpp <- tmpdta[value>xcenter,][,tmpcat := sgn_mult*as.numeric(ggplot2::cut_interval(value,ncutsperside))]
  tmpn <- tmpdta[value<=xcenter,][,tmpcat := -1*sgn_mult*( as.numeric(ggplot2::cut_interval(-value,ncutsperside)))]
  tmpall <- DTappend(tmpn,tmpp)[order(DT_ENTRY)]
  colorset <- rbind( data.frame(value=seq(1,ncutsperside),color=grDevices::colorRampPalette(c("#ffffff",tcolors[[2]]),alpha=TRUE)(ncutsperside)),
                    data.frame(value=seq(-ncutsperside,-1),color=grDevices::colorRampPalette(c(tcolors[[1]],"#ffffff"),alpha=TRUE)(ncutsperside)))
  colorset <- data.table(colorset)
  tmpruns <- colorset[tmpall[,fg_runs_from_value(.SD[,.(DT_ENTRY,value=tmpcat)],addrunlength=TRUE)],on=.(value)][,END_DT_ENTRY:=END_DT_ENTRY+1][]
  return(tmpruns)
}

#' Event Helpers: fg_signal_to_events
#'
#' @name fg_signal_to_events
#' @title Add single date signals to time series graphs.
#' @param signal_df A two-column `data.frame` with first being a date and second being any (factor-like) signal parameter.
#' @param colormap A two column `data.frame` with the first being the possible signal (see Example) and the second a color.
#'  description
#' @details This helper applies run-length encoding to match the signal in `signal_df` to the color in `colormap`
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @examples
#' # A simple moving average strategy with threshold
#' require(data.table)
#' ma_signal<-eqtypx[,.(date,sig=cut(frollmean(EEM,5)-frollmean(EEM,20),
#'                     c(-10,-0.5,0.5,10),labels=c("long","flat","short")),EEM)]
#' colormap<-data.frame(sig=c("long","flat","short"),color=c("#f56462","white","#6161ff"))
#' fgts_dygraph(eqtypx[,.(date,EEM)],event_ds=fg_signal_to_events(ma_signal,colormap),
#'     dtstartfrac=0.8,roller=1,title="5/20 MA positions")
#' @import data.table
#' @export
fg_signal_to_events<-function(signal_df,colormap) {
  signal_df <- data.table(signal_df)
  colormap <- data.table(colormap)
  setnames(signal_df,colnames(signal_df)[1:2],c("DT_ENTRY","value")) # May have other columns
  setnames(colormap,colnames(colormap)[1:2],c("value","color"))
  signal_df <- signal_df[!is.na(value),][,value:=as.character(value)][]
  colormap$value <- as.character(colormap$value) # BUg caught by claude
  tmpruns <- colormap[fg_runs_from_value(signal_df,addrunlength=TRUE),on=.(value)]
  return(tmpruns)
}

#' Event Helpers: fg_signal_to_events
#'
#' @name fg_drawdowns_to_events
#' @title Adds drawdown shading to time series graphs
#' @param prices A two-column `data.frame` with first being a date and second being a price time series
#' @param drawdown_type  (default: "nonol_dd,5,10")  Type of drawdown to return. Choices are:
#' |Parameter|Desccription|
#' |:-------:|:----------------------|
#' |`drawdown`|Actual drawdowns until new highs are reached|
#' |`nonol_dd,<window>,<ntoreturn>`|Nonoverlapping `window` drawdowns (up to `ntoreturn` returned) |
#' |`nonol_du,<window>,<ntoreturn>`|Nonoverlapping `window` draw-ups (up to `ntoreturn` returned) |
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @examples
#' # EQuity Prices wih 20 day drawdowns and drawups
#' epx <- eqtypx[,.(date,QQQ)]
#' draws <- data.table::rbindlist(list(
#'    fg_drawdowns_to_events(epx,drawdown_type='nonol_du,20,10'),
#'    fg_drawdowns_to_events(epx,drawdown_type='nonol_dd,20,10')
#'    ))
#' fgts_dygraph(eqtypx[,.(date,QQQ,IBM)],event_ds=draws,title="With 20 day QQQ drawups and downs")
#' @import data.table
#' @export
fg_drawdowns_to_events<-function(prices,drawdown_type="nonol_dd,5,10") {
  rtnwindow=NULL
  ddt_list <- s(drawdown_type,sep=",")
  ddt_list[1] <- fifelse(ddt_list[1]=="drawdown","table",ddt_list[1])
  ddt <- fg_ts_to_drawdowns(prices,stat=fcoalesce(ddt_list[1],"table"),
                            nwindow=fcoalesce(as.numeric(ddt_list[2]),5),ntoget=fcoalesce(as.numeric(ddt_list[3]),10))
  ddt_color <- fg_get_aes("draws")[variable==ddt_list[1],]$value
  return(ddt[,.(category=ddt_list[1],text=format(rtnwindow,digits=2),DT_ENTRY,END_DT_ENTRY,color=ddt_color,location="bottom")])
}

#' Event Helpers: fg_tq_divs
#'
#' @name fg_tq_divs
#' @title Add dividend events to time series plots.
#' @description
#' Calls [tidyquant::tq_get()] to get dividends for a given set of tickers.  A previously created `data.frame` can also be input.
#'
#' @param tickers List of tickers to get dividends for.
#' @param divs_ds Alternatively a `data.frame` previously obtained using [tidyquant::tq_get()] with columns (`symbol`,`date`,`value`)
#' @param ticker_in_label (Default: TRUE) Make label ticker and the dividend.
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @examples
#' if (requireNamespace("tidyquant", quietly = TRUE)) {
#'   fgts_dygraph(eqtypx,title="With divs",dtstartfrac=0.8,event_ds=fg_tq_divs(c("IBM","QQQ")))
#' }
#' @import data.table
#' @rdname Event_Helpers
#' @export
fg_tq_divs<-function(tickers,divs_ds=NULL,ticker_in_label=TRUE) {
  if(!requireNamespace("tidyquant",quietly=TRUE)) {
    stop("Tidyquant not installed, cannot use fg_tq_divs")
  }
  if(is.data.frame(divs_ds)) {
    rtn <- data.table(divs_ds)
  }
  else {
    rtn <- tidyquant::tq_get(tickers,"dividends") |> data.table()
  }
  rtn <-rtn[,.(DT_ENTRY=date,text=format(value,digits=2),color=symbol,loc="bottom",category="series_color")]
  if(ticker_in_label==TRUE) {
    rtn <- rtn[,let(text=paste0(color,":",text))]
  }
  return(rtn[])
}

#' Event Helpers: fg_av_earnings
#'
#' @name fg_av_earnings
#' @title Add earnings events to time series plots using alphavantagepf
#' @description
#' Created `event_ds` from [alphavantagepf::av_get_pf] quarterly earnings data.
#'
#' @param indt `data.frame` obtained from alphavantage earnings data.
#' @param field (Default: `reportedEPS`) String in (`reportedEPS`,`estimatedEPS`,`surprise`,`surprisePercentage`)
#' @param ticker_in_label (Default: TRUE) Make label ticker and the earnings
#' @returns `data.table` suitable for passing into [fgts_dygraph()] via the `event_ds` parameter
#' @examples
#' \dontrun{
#' if (requireNamespace("alphavantagepf", quietly = TRUE)) {
#' earnings = alphavantagepf::av_get_pf("IBM","EARNINGS") |>
#'         alphavantagepf::av_extract_df("quarterlyEarnings") |>
#'         fg_av_earnings()
#' toplot = dplyr::select(eqtypx,date,IBM)
#' fgts_dygraph(toplot,title="With earnings",dtstartfrac=0.8,event_ds=earnings)
#' }
#' }
#' @import data.table
#' @rdname Event_Helpers
#' @export
fg_av_earnings<-function(indt,field="reportedEPS",ticker_in_label=FALSE) {
  reportedDate=NULL
  if(!requireNamespace("alphavantagepf",quietly=TRUE)) {
    stop("alphavantagepf not installed, cannot use fg_av_earnings")
  }
  rtn <- data.table(indt)[,.(DT_ENTRY=reportedDate,text=paste0("E:",format(get(field),digits=2)),
                              color=symbol,loc="top",category="series_color")]
  if(ticker_in_label==TRUE) {
    rtn <- rtn[,let(text=paste0(color,":",text))]
  }
  return(rtn[])
}

