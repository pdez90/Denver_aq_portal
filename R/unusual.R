ccnd_latest_date<-max(as.Date(substr(net$h2s$local_time,1,10)))
unusual_ui<-tabPanel("Unusual readings",card(
 h3("Explore unusually high readings"),
 p("Screen hourly H₂S or PM₂.₅ readings in the six-station CCND network near Suncor. A flag means unusually high for that station's recent history; it is not a health alert or proof of a facility impact."),
 div(class="notice",paste("Historical data only: January–March 2026. Latest CCND date:",ccnd_latest_date,". Recent calendar periods may have no measurements. No live alerts or notifications are enabled.")),
 fluidRow(column(4,selectInput("unusual_gas","Pollutant",c("Hydrogen sulfide (ppb)"="h2s","PM₂.₅ (µg/m³)"="pm"))),
 column(5,dateRangeInput("unusual_dates","Period to screen",start=ccnd_latest_date-6,end=ccnd_latest_date)),
 column(3,selectInput("unusual_site","Station for chart",sites,selected="CM2"))),
 actionButton("unusual_week","Last 7 calendar days")," ",actionButton("unusual_month","Last 30 calendar days")," ",actionButton("unusual_latest","Latest available 7 days"),
 textOutput("unusual_baseline"),
 p("Threshold: above the station's 99th percentile during the 30 days BEFORE the selected period. At least 168 finite baseline hours across seven dates are required. The threshold stays fixed for the selected period. Sparse coverage and seasonal changes can affect this exploratory screen."),
 h3("Coverage before conclusions"),tableOutput("unusual_coverage"),
 h3("Selected station and nearby readings"),plotOutput("unusual_plot",height="300px"),
 p("Teal: selected station. Gray: median of at least three other stations. Orange dots: flagged hours. Dashed line: historical threshold. A shared rise across nearby stations suggests shared variation within this local network; a station-only rise needs instrument and meteorological checks."),
 h3("Flagged episodes"),textOutput("unusual_status"),tableOutput("unusual_events"),
 p("Consecutive flagged hours are grouped into episodes. Missing hours break an episode. The table shows the 100 highest peaks; downloads retain every selected hourly record, flags, thresholds and peer context. January selections may lack enough preceding history."),
 downloadButton("unusual_export","Download hourly screen")))
register_unusual<-function(input,output,session){
 observeEvent(input$unusual_week,{today<-as.Date(Sys.time(),tz="America/Denver");updateDateRangeInput(session,"unusual_dates",start=today-6,end=today)})
 observeEvent(input$unusual_month,{today<-as.Date(Sys.time(),tz="America/Denver");updateDateRangeInput(session,"unusual_dates",start=today-29,end=today)})
 observeEvent(input$unusual_latest,updateDateRangeInput(session,"unusual_dates",start=ccnd_latest_date-6,end=ccnd_latest_date))
 screen<-reactive({
  req(input$unusual_gas %in% names(net),length(input$unusual_dates)==2)
  validate(need(input$unusual_dates[2]>=input$unusual_dates[1],"End date must follow start date."))
  flag_unusual(net[[input$unusual_gas]],input$unusual_dates[1],input$unusual_dates[2])
 })
 output$unusual_baseline<-renderText({d<-screen();paste("Baseline:",d$baseline_start,"through",d$baseline_end,". All times follow the source's local MST/MDT labels.")})
 output$unusual_coverage<-renderTable({
  d<-screen()$coverage;names(d)<-c("Station","Hours in period","Baseline hours","Baseline days","99th percentile","Flagged hours","Status");d
 },digits=3,na="Not assessed")
 output$unusual_status<-renderText({
  d<-screen();n<-sum(d$coverage$selected_numeric_hours)
  if(!n)return("No measurements cover this period. Event status is unknown.")
  if(!any(d$coverage$status=="Screened"))return("Measurements exist, but the preceding baseline is insufficient. No event conclusions are available.")
  paste(nrow(d$events),"flagged episodes across",sum(d$coverage$status=="Screened"),"screened stations. An absence of statistical flags does not establish safe air quality.")
 })
 output$unusual_events<-renderTable({d<-screen()$events;d<-head(d[order(-d$peak),],100)
  names(d)<-c("Station","Start","End","Flagged hours","Peak","Threshold","Nearby median at peak");d
 },digits=3,na="Unavailable")
 output$unusual_plot<-renderPlot({
  req(input$unusual_site);d<-screen()$observations;d<-d[d$station==input$unusual_site,]
  validate(need(nrow(d)>0&&any(is.finite(d$value)),"No measurements for this station and period."))
  par(mar=c(4,4.8,1,1));t<-as.POSIXct(d$time,tz="America/Denver")
  plot(t,d$value,type="l",col="#087f78",ylim=range(c(d$value,d$peer_median,d$baseline_p99),finite=TRUE),
   xlab="Local time (MST/MDT)",ylab=if(input$unusual_gas=="pm")"PM2.5 (ug/m3)" else "H2S (ppb)",bty="l")
  lines(t,d$peer_median,col="#919eaa");lines(t,d$value,col="#087f78")
  if(any(is.finite(d$baseline_p99)))abline(h=d$baseline_p99[which(is.finite(d$baseline_p99))[1]],lty=2,col="#ba6c22")
  points(t[which(d$flagged)],d$value[which(d$flagged)],pch=16,col="#ba6c22")
 })
 output$unusual_export<-downloadHandler(function()"CCND_unusual_readings.csv",function(file){
  d<-screen();x<-d$observations
  x$pollutant<-rep(input$unusual_gas,nrow(x));x$unit<-rep(if(input$unusual_gas=="pm")"ug/m3" else "ppb",nrow(x))
  x$baseline_start<-rep(as.character(d$baseline_start),nrow(x));x$baseline_end<-rep(as.character(d$baseline_end),nrow(x))
  x$baseline_hours<-d$coverage$baseline_hours[match(x$station,d$coverage$station)]
  write.csv(x,file,row.names=FALSE,na="")
 })
}
