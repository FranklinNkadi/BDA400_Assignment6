# Franklin Nkadi | BDA400 Assignment 6
# 1. Data collection and setup
library(shiny)
library(ggplot2)
library(quantmod)

fetch_data <- function(symbol, start, end, provider) {
  if (provider == 'Yahoo Finance') {
    x <- quantmod::getSymbols(symbol, src='yahoo', from=start,
                             to=end+1, auto.assign=FALSE)
    d <- data.frame(Date=as.Date(zoo::index(x)), Open=as.numeric(Op(x)),
                    High=as.numeric(Hi(x)), Low=as.numeric(Lo(x)),
                    Close=as.numeric(Cl(x)), Volume=as.numeric(Vo(x)))
  } else {
    d <- read.csv('stocks.csv'); d$Date <- as.Date(d$Date)
    d <- d[d$Symbol == symbol, c('Date','Open','High','Low','Close','Volume')]
  }
  d <- d[!is.na(d$Date) & d$Date >= start & d$Date <= end, ]
  d <- d[complete.cases(d) & apply(d[-1],1,function(x) all(is.finite(x))), ]
  d <- d[order(d$Date), ]; d <- d[!duplicated(d$Date), ]
  if (!nrow(d)) stop('No complete observations. Choose another date range or source.')
  d
}

aggregate_bars <- function(d, frame) {
  if (frame == 'Daily') return(d)
  key <- if (frame == 'Weekly') format(d$Date - (as.POSIXlt(d$Date)$wday+6)%%7, '%Y-%m-%d') else format(d$Date,'%Y-%m')
  do.call(rbind, lapply(split(d,key), function(x) data.frame(
    Date=tail(x$Date,1), Open=x$Open[1], High=max(x$High), Low=min(x$Low),
    Close=tail(x$Close,1), Volume=sum(x$Volume))))
}

# 3. Indicator calculations adapted from Assignment 5.
# SMA is right-aligned; EMA begins at the first price.
rolling_sma <- function(x,n) {
  if(length(x)<n) return(rep(NA_real_,length(x)))
  c(rep(NA_real_,n-1), vapply(seq_len(length(x)-n+1),function(i) mean(x[i:(i+n-1)]),numeric(1)))
}
ema <- function(x,n) {
  y <- x; if(length(x)>1) for(i in 2:length(x)) y[i] <- y[i-1]+2/(n+1)*(x[i]-y[i-1]); y
}
rsi <- function(x,n=14) {
  y <- rep(NA_real_,length(x)); if(length(x)<=n) return(y)
  g <- pmax(diff(x),0); l <- pmax(-diff(x),0)
  ag <- mean(g[seq_len(n)]); al <- mean(l[seq_len(n)])
  for(i in (n+1):length(x)) {
    if(i>n+1) {ag <- (ag*(n-1)+g[i-1])/n; al <- (al*(n-1)+l[i-1])/n}
    y[i] <- if(al==0) {if(ag==0) 50 else 100} else 100-100/(1+ag/al)
  }; y
}
macd <- function(x) {m <- ema(x,12)-ema(x,26); s <- ema(m,9); list(line=m,signal=s,histogram=m-s)}

# 4. Trading rules: event-based crossover, or worksheet comparison rule.
add_indicators <- function(d, short=20, long=50, rule='Crossover') {
  d$Short <- rolling_sma(d$Close,short); d$Long <- rolling_sma(d$Close,long)
  d$RSI <- rsi(d$Close); m <- macd(d$Close)
  d$MACD <- m$line; d$MACDSignal <- m$signal; d$Histogram <- m$histogram
  delta <- d$Short-d$Long; prev <- c(NA_real_,head(delta,-1))
  d$Signal <- 'Hold'
  if(rule=='Crossover') {
    d$Signal[which(delta>0 & prev<=0)] <- 'Buy'
    d$Signal[which(delta<0 & prev>=0)] <- 'Sell'
  } else {
    d$Signal[which(delta>0)] <- 'Buy'; d$Signal[which(delta<0)] <- 'Sell'
  }
  d
}

# 2. Interactive interface and chart controls
ui <- fluidPage(
  tags$head(tags$style(HTML('body{background:#f4f7fa;color:#18344a} .well{background:white;border:1px solid #d9e3eb} h2{font-weight:700} .summary{background:white;padding:12px;border-radius:6px;margin-bottom:12px}'))),
  titlePanel('Portfolio dashboard | Franklin Nkadi'),
  tags$p('BDA400 Assignment 6 - Technical Analysis using R'),
  sidebarLayout(sidebarPanel(
    selectInput('provider','Data source',c('Yahoo Finance','Assignment 5 CSV')),
    selectInput('symbol','Stock symbol',c('AAPL','MSFT','AMZN','GOOGL','TSLA')),
    dateRangeInput('date_range','Date range',start='2025-11-26',end='2026-11-25'),
    selectInput('time_frame','Time frame',c('Daily','Weekly','Monthly')),
    selectInput('chart','Chart type',c('Line','Candlestick','Area')),
    checkboxGroupInput('technical_indicators','Technical indicators',c('Moving Averages','RSI','MACD'),selected='Moving Averages'),
    numericInput('short','Short MA period',20,min=1,max=250,step=1),
    numericInput('long','Long MA period',50,min=2,max=500,step=1),
    selectInput('rule','Trading rule',c('Crossover','Comparison')),
    checkboxInput('annotations','Show trading signal annotations',TRUE),
    checkboxInput('hold','Label Hold bars (may be crowded)',FALSE),
    actionButton('refresh','Fetch / refresh data'),
    tags$hr(),downloadButton('download','Export analysis CSV'),
    tags$p('Periods refer to selected bars. Warm-up bars are Hold. Educational signals only.')
  ), mainPanel(
    div(class='summary',textOutput('summary')),
    plotOutput('stock_chart',height='460px'),
    conditionalPanel("input.technical_indicators.indexOf('RSI') >= 0",plotOutput('rsi_chart',height='220px')),
    conditionalPanel("input.technical_indicators.indexOf('MACD') >= 0",plotOutput('macd_chart',height='240px')),
    h4('Recent observations'),tableOutput('recent')
  ))
)

server <- function(input,output,session) {
  raw <- reactive({
    input$refresh
    req(input$date_range,input$symbol,input$provider)
    validate(need(input$date_range[1]<=input$date_range[2],'Invalid date range.'))
    tryCatch(fetch_data(input$symbol,input$date_range[1],input$date_range[2],input$provider),
      error=function(e) {validate(need(FALSE,paste('Data unavailable:',conditionMessage(e),'Try Assignment 5 CSV or another date range.')))})
  })
  data <- reactive({
    req(input$short,input$long)
    validate(need(input$short>=1 && input$long>input$short && input$short==floor(input$short) && input$long==floor(input$long),'Use whole-number periods with 1 <= short < long.'))
    add_indicators(aggregate_bars(raw(),input$time_frame),input$short,input$long,input$rule)
  })
  output$summary <- renderText({d <- data(); paste(input$symbol,input$provider,input$time_frame,'|',nrow(d),'bars |',sum(d$Signal=='Buy'),'Buy |',sum(d$Signal=='Sell'),'Sell |',sum(d$Signal=='Hold'),'Hold',if(nrow(d)<input$long) '| Not enough bars for long MA' else '')})
  output$stock_chart <- renderPlot({
    d <- data(); p <- ggplot(d,aes(Date,Close))
    width <- if(nrow(d)>1) min(diff(as.numeric(d$Date)))*0.65 else 0.65
    if(input$chart=='Line') p <- p+geom_line(colour='#245c87',linewidth=.7)+geom_point(colour='#245c87',size=.7)
    if(input$chart=='Area') p <- p+geom_area(fill='#a6cbe5',alpha=.7)+geom_line(colour='#245c87')
    if(input$chart=='Candlestick') {
      d$Direction <- ifelse(d$Close>=d$Open,'Up','Down')
      p <- p+geom_segment(data=d,aes(x=Date,xend=Date,y=Low,yend=High),colour='#435464')+
        geom_rect(data=d,aes(xmin=Date-width/2,xmax=Date+width/2,ymin=pmin(Open,Close),ymax=pmax(Open,Close),fill=Direction),inherit.aes=FALSE)+scale_fill_manual(values=c(Up='#16836b',Down='#b94444'))
    }
    if('Moving Averages' %in% input$technical_indicators) p <- p+geom_line(aes(y=Short,colour='Short MA'),na.rm=TRUE)+geom_line(aes(y=Long,colour='Long MA'),na.rm=TRUE)+scale_colour_manual(values=c('Short MA'='#c17b17','Long MA'='#7445a5'))
    if(input$annotations) {
      a <- d[d$Signal!='Hold' | input$hold,]
      p <- p+geom_point(data=a,aes(y=Close,shape=Signal),size=2)+geom_text(data=a,aes(y=Close,label=Signal),vjust=-.8,size=3,check_overlap=TRUE)+scale_shape_manual(values=c(Buy=24,Sell=25,Hold=16))
    }
    p+labs(title=paste(input$symbol,'price and trading signals'),x=NULL,y='Price (USD)',colour=NULL,shape='Signal',fill='Bar')+theme_minimal(base_size=13)+theme(legend.position='bottom')+scale_y_continuous(expand=expansion(mult=c(.05,.16)))
  })
  output$rsi_chart <- renderPlot({d <- data(); ggplot(d,aes(Date,RSI))+geom_line(colour='#7445a5',na.rm=TRUE)+geom_hline(yintercept=c(30,70),linetype='dashed')+coord_cartesian(ylim=c(0,100))+labs(title='RSI (14)',x=NULL,y='RSI')+theme_minimal()})
  output$macd_chart <- renderPlot({d <- data(); ggplot(d,aes(Date))+geom_col(aes(y=Histogram),fill='#9ab8c8')+geom_line(aes(y=MACD,colour='MACD'))+geom_line(aes(y=MACDSignal,colour='Signal'))+scale_colour_manual(values=c(MACD='#245c87',Signal='#c17b17'))+labs(title='MACD (12, 26, 9)',x=NULL,y='MACD',colour=NULL)+theme_minimal()+theme(legend.position='bottom')})
  output$recent <- renderTable({tail(data()[,c('Date','Close','Short','Long','RSI','MACD','Signal')],10)},digits=2)
  output$download <- downloadHandler(filename=function() paste0(input$symbol,'_analysis.csv'),content=function(file) write.csv(data(),file,row.names=FALSE))
}
shinyApp(ui,server)
