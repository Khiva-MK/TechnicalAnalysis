# Optional live-data integration. Indicators themselves use only core R.
source("load_indicators.R")
load_portfolio <- function(path="portfolio.txt", from="2025-01-01", to="2025-12-31", source="yahoo") {
  if (!requireNamespace("quantmod",quietly=TRUE)) stop("Install quantmod for data retrieval")
  symbols <- scan(path,what="character",quiet=TRUE)
  setNames(lapply(symbols,function(s) {
    z <- quantmod::getSymbols(s,src=source,from=from,to=as.Date(to)+1,auto.assign=FALSE)
    data.frame(Date=as.Date(zoo::index(z)),Open=as.numeric(quantmod::Op(z)),High=as.numeric(quantmod::Hi(z)),Low=as.numeric(quantmod::Lo(z)),Close=as.numeric(quantmod::Cl(z)),Volume=as.numeric(quantmod::Vo(z)))
  }),symbols)
}
filter_stock <- function(d, from=min(d$Date), to=max(d$Date), frame="Daily") {
  d <- d[d$Date>=as.Date(from)&d$Date<=as.Date(to),]; d <- d[order(d$Date),]
  if (!nrow(d)||frame=="Daily") return(d)
  key <- if(frame=="Weekly") format(d$Date,"%G-%V") else if(frame=="Monthly") format(d$Date,"%Y-%m") else stop("Invalid frame")
  out <- do.call(rbind,lapply(split(d,key),function(x) data.frame(Date=max(x$Date),Open=x$Open[1],High=max(x$High),Low=min(x$Low),Close=tail(x$Close,1),Volume=sum(x$Volume))))
  rownames(out)<-NULL; out
}
add_signals <- function(d,short=20,long=50) {
  aligned <- function(n) if(nrow(d)<n) rep(NA_real_,nrow(d)) else c(rep(NA_real_,n-1),sma(d$Close,n))
  d$ShortMA <- aligned(short); d$LongMA <- aligned(long); d$RSI <- rsi(d$Close,14)
  d$Signal <- ifelse(crossover(d$ShortMA,d$LongMA)=="Up","Buy",ifelse(crossunder(d$ShortMA,d$LongMA)=="True","Sell","Hold"))
  d
}
filter_by_rsi <- function(d, threshold=30) d[!is.na(d$RSI)&d$RSI<threshold,]
