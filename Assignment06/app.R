# BDA400 Assignment 6 — AI-assisted reference implementation
# 1. Data collection and setup
library(shiny)
library(ggplot2)
library(quantmod)
sma <- function(data, period) {
  if (length(period) != 1 || !is.finite(period) || period < 1 || period != floor(period)) stop("Invalid period")
  if (length(data) < period) stop("Data length should be greater than or equal to the period")
  vapply(seq_len(length(data)-period+1), function(i) sum(data[i:(i+period-1)])/period, numeric(1))
}

ema <- function(data, period) {
  if (length(period) != 1 || !is.finite(period) || period < 1 || period != floor(period)) stop("Invalid period")
  out <- numeric(length(data))
  if (!length(data)) return(out)
  alpha <- 2/(period+1)
  out[1] <- data[1]
  if (length(data)>1) for (i in 2:length(data)) out[i] <- out[i-1]+alpha*(data[i]-out[i-1])
  out
}

macd <- function(data, short_period, long_period, signal_period) {
  if (short_period >= long_period) stop("Short period must be smaller than long period")
  macd_line <- ema(data, short_period)-ema(data, long_period)
  signal_line <- ema(macd_line, signal_period)
  list(macd_line=macd_line, signal_line=signal_line, histogram=macd_line-signal_line)
}

rsi <- function(data, period) {
  if (length(period) != 1 || !is.finite(period) || period < 1 || period != floor(period)) stop("Invalid period")
  n <- length(data); out <- rep(NA_real_, n)
  if (n <= period) return(out)
  changes <- diff(data); gains <- pmax(changes,0); losses <- pmax(-changes,0)
  avg_gain <- mean(gains[seq_len(period)]); avg_loss <- mean(losses[seq_len(period)])
  # Seed once; subsequent observations receive Wilder smoothing.
  for (i in (period+1):n) {
    if (i > period+1) {
      avg_gain <- (avg_gain*(period-1)+gains[i-1])/period
      avg_loss <- (avg_loss*(period-1)+losses[i-1])/period
    }
    out[i] <- if (avg_loss==0) { if (avg_gain==0) 50 else 100 } else 100-100/(1+avg_gain/avg_loss)
  }
  out
}

crossover <- function(arr1, arr2) {
  if (length(arr1)!=length(arr2)) stop("Both arrays should have the same length")
  out <- rep("None",length(arr1))
  if (length(arr1)>1) for (i in 2:length(arr1)) {
    if (anyNA(c(arr1[i-1],arr1[i],arr2[i-1],arr2[i]))) next
    if (arr1[i]>arr2[i] && arr1[i-1]<=arr2[i-1]) out[i] <- "Up"
    else if (arr1[i]<arr2[i] && arr1[i-1]>=arr2[i-1]) out[i] <- "Down"
  }
  out
}

crossunder <- function(arr1, arr2) {
  if (length(arr1)!=length(arr2)) stop("Both arrays should have the same length")
  out <- rep("False",length(arr1))
  if (length(out)) out[1] <- "None"
  if (length(arr1)>1) for (i in 2:length(arr1)) {
    if (anyNA(c(arr1[i-1],arr1[i],arr2[i-1],arr2[i]))) next
    if (arr1[i]<arr2[i] && arr1[i-1]>=arr2[i-1]) out[i] <- "True"
  }
  out
}

fetch_data <- function(symbol,from,to,frame) {
  z <- quantmod::getSymbols(symbol,src="yahoo",from=as.Date(from),to=as.Date(to)+1,auto.assign=FALSE)
  d <- data.frame(Date=as.Date(zoo::index(z)),Open=as.numeric(Op(z)),High=as.numeric(Hi(z)),Low=as.numeric(Lo(z)),Close=as.numeric(Cl(z)),Volume=as.numeric(Vo(z)))
  d <- d[complete.cases(d),]; d <- d[order(d$Date),]
  if (!nrow(d)) stop("No observations returned for the chosen range")
  if (frame!="Daily") {
    key <- if(frame=="Weekly") format(d$Date,"%G-%V") else format(d$Date,"%Y-%m")
    d <- do.call(rbind,lapply(split(d,key),function(x) data.frame(Date=max(x$Date),Open=x$Open[1],High=max(x$High),Low=min(x$Low),Close=tail(x$Close,1),Volume=sum(x$Volume))))
    rownames(d)<-NULL
  }
  d
}
# 2. Dashboard interface and reactive charts
ui <- fluidPage(
  tags$head(tags$style(HTML("body{background:#f3f6fa;color:#17324d}.well{background:white;border:1px solid #d9e2ec}.navbar{margin-bottom:12px}"))),
  titlePanel("Technical Analysis | Portfolio Dashboard"),
  sidebarLayout(sidebarPanel(
    selectInput("symbol","Stock",c("AAPL","MSFT","NVDA","AMZN","GOOGL")),
    dateRangeInput("date_range","Date range",start="2025-01-01",end="2025-12-31"),
    selectInput("time_frame","Time frame",c("Daily","Weekly","Monthly")),
    selectInput("chart_type","Price chart",c("Line","Candlestick","Area")),
    checkboxGroupInput("technical_indicators","Indicators",c("Moving Averages","RSI","MACD"),selected=c("Moving Averages","RSI","MACD")),
    numericInput("short","Short MA period",20,min=1,step=1),
    numericInput("long","Long MA period",50,min=2,step=1),
    checkboxInput("annotations","Show Buy / Sell annotations",TRUE),
    actionButton("refresh","Refresh market data"),
    downloadButton("csv","Download table"),
    helpText("Yahoo Finance | USD | Educational signals, not investment advice. Periods are measured in selected bars.")),
    mainPanel(textOutput("status"),plotOutput("stock_chart",height="440px"),uiOutput("indicator_panels"),h4("Recent observations"),tableOutput("recent"))))

server <- function(input,output,session) {
  raw <- reactive({
    input$refresh
    req(input$date_range,input$symbol,input$time_frame)
    validate(need(input$date_range[1]<=input$date_range[2],"Select a valid date range"))
    tryCatch(fetch_data(input$symbol,input$date_range[1],input$date_range[2],input$time_frame),error=function(e) {validate(need(FALSE,paste("Yahoo Finance retrieval failed:",conditionMessage(e))))})
  })
  # 3. Technical indicators and 4. crossover event trading rules
  series <- reactive({
    d <- raw(); req(input$short,input$long)
    validate(need(input$short>=1 && input$long>input$short && input$short==floor(input$short) && input$long==floor(input$long),"Use whole-number periods with short < long"))
    align <- function(n) if(nrow(d)<n) rep(NA_real_,nrow(d)) else c(rep(NA_real_,n-1),sma(d$Close,n))
    d$ShortMA <- align(input$short); d$LongMA <- align(input$long)
    d$RSI <- rsi(d$Close,14); m <- macd(d$Close,12,26,9)
    d$MACD <- m$macd_line; d$MACDSignal <- m$signal_line; d$Histogram <- m$histogram
    d$Signal <- ifelse(crossover(d$ShortMA,d$LongMA)=="Up","Buy",ifelse(crossunder(d$ShortMA,d$LongMA)=="True","Sell","Hold"))
    d
  })
  output$status <- renderText({d<-series(); paste(input$symbol,"|",nrow(d),"bars | Latest close:",round(tail(d$Close,1),2),"USD |",tail(d$Signal,1),if(nrow(d)<input$long) "| Not enough bars for long MA" else "")})
  output$stock_chart <- renderPlot({
    d<-series(); p<-ggplot(d,aes(Date,Close))
    if(input$chart_type=="Line") p<-p+geom_line(color="#175b91",linewidth=.7)
    if(input$chart_type=="Area") p<-p+geom_area(fill="#a8cce5",alpha=.8)+geom_line(color="#175b91")
    if(input$chart_type=="Candlestick") {
      d$Direction <- ifelse(d$Close>=d$Open,"Up","Down")
      w <- if(nrow(d)>1) .65*min(as.numeric(diff(d$Date))) else .65
      p<-ggplot(d,aes(Date,Close))+geom_segment(aes(xend=Date,y=Low,yend=High),color="#334155")+geom_rect(aes(xmin=Date-w/2,xmax=Date+w/2,ymin=pmin(Open,Close),ymax=pmax(Open,Close),fill=Direction),color="#334155",linewidth=.2)+scale_fill_manual(values=c(Up="#16856b",Down="#c64f51"))
    }
    if("Moving Averages" %in% input$technical_indicators) p<-p+geom_line(aes(y=ShortMA,color="Short MA"),na.rm=TRUE)+geom_line(aes(y=LongMA,color="Long MA"),na.rm=TRUE)
    if(isTRUE(input$annotations)) {
      events<-d[d$Signal!="Hold",]
      p<-p+geom_point(data=events,aes(shape=Signal),size=3,color="#263746")+geom_text(data=events,aes(label=Signal),vjust=-1,size=3,check_overlap=TRUE)
    }
    p+scale_color_manual(values=c("Short MA"="#e18b17","Long MA"="#7849a8"))+labs(title=paste(input$symbol,"price and trading signals"),x=NULL,y="Price (USD)",color=NULL,shape=NULL)+theme_minimal(base_size=13)+theme(legend.position="bottom")
  })
  # Oscillators use their own synchronized date panels to preserve units.
  output$indicator_panels <- renderUI({
    tagList(if("RSI" %in% input$technical_indicators) plotOutput("rsi_chart",height="210px"),if("MACD" %in% input$technical_indicators) plotOutput("macd_chart",height="230px"))
  })
  output$rsi_chart <- renderPlot({d<-series();ggplot(d,aes(Date,RSI))+geom_line(color="#7849a8",na.rm=TRUE)+geom_hline(yintercept=c(30,70),linetype="dashed",color="#64748b")+coord_cartesian(ylim=c(0,100),xlim=range(d$Date))+labs(title="RSI (14)",x=NULL,y="RSI")+theme_minimal()})
  output$macd_chart <- renderPlot({d<-series();ggplot(d,aes(Date))+geom_col(aes(y=Histogram,fill=Histogram>=0),show.legend=FALSE)+geom_line(aes(y=MACD,color="MACD"))+geom_line(aes(y=MACDSignal,color="Signal"))+scale_fill_manual(values=c("TRUE"="#16856b","FALSE"="#c64f51"))+scale_color_manual(values=c(MACD="#175b91",Signal="#e18b17"))+labs(title="MACD (12, 26, 9)",x=NULL,y="MACD",color=NULL)+theme_minimal()+theme(legend.position="bottom")})
  output$recent <- renderTable({tail(series()[,c("Date","Open","High","Low","Close","Volume","ShortMA","LongMA","RSI","Signal")],12)},digits=2)
  output$csv <- downloadHandler(filename=function() paste0(input$symbol,"-analysis.csv"),content=function(file) write.csv(series(),file,row.names=FALSE))
}
shinyApp(ui,server)
