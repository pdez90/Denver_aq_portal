correlation_ui <- tabPanel("Nearby comparisons",card(
 h3("Nearby monitors: shared patterns and local departures"),
 p("Uses the six CCND monitors with matching hourly labels in Q1 2026. This quantifies shared behavior within a small network; it does not identify a citywide regional contribution or a pollution source."),
 fluidRow(column(3,selectInput("corr_site","Reference station",sites,selected="CM2")),
 column(3,selectInput("corr_gas","Reference pollutant",c("H₂S (ppb)"="h2s","PM₂.₅ (µg/m³)"="pm"))),
 column(3,selectInput("corr_othergas","Comparison pollutant",c("Same pollutant"="same","H₂S (ppb)"="h2s","PM₂.₅ (µg/m³)"="pm"))),
 column(3,selectInput("corr_peer","Comparison station",setdiff(sites,"CM2"),selected="CM6"))),
 dateRangeInput("corr_dates","Matched dates",start="2026-01-01",end="2026-03-31",min="2026-01-01",max="2026-03-31"),
 checkboxInput("corr_detrend","Remove each station's mean hour-of-day profile before correlation",FALSE),
 h3("Nearest stations and matched correlations"),tableOutput("corr_table"),
 p("Distance is straight-line distance using provider station coordinates. Correlations need at least 24 finite paired hours and nonconstant values. No interpolation or missing-value substitution is used. H₂S is a rolling-hour product and PM₂.₅ is an hourly block; matching clock labels does not verify identical interval boundaries, especially for cross-pollutant comparisons. Hourly autocorrelation means paired hours are not independent samples; no significance claims are made."),
 fluidRow(column(6,leafletOutput("corr_map",height="300px")),column(6,plotOutput("corr_scatter",height="300px"))),
 textOutput("corr_pair"),
 h3("Timing of shared variation"),plotOutput("corr_timing",height="250px"),
 p("Both matched series are standardized separately (mean zero, standard deviation one) to compare timing across units. Teal is the reference; orange is the comparison. This chart is not a concentration or exposure scale."),
 h3("Reference minus peer-network median"),plotOutput("corr_residual",height="230px"),
 p("The reference site's own-pollutant residual uses the contemporaneous median of at least three OTHER stations. Positive residuals merit investigation but are not a quantified local-source contribution. Compare meteorology, instrument response and averaging windows before attributing a cause."),
 downloadButton("corr_export","Download matched pair")))
register_correlation <- function(input,output,session) {
 distances <- reactive({
  req(input$corr_site %in% sites)
  loc<-ccnd_stations;ref<-loc[loc$station==input$corr_site,]
  peers<-loc[loc$station!=input$corr_site,]
  peers$distance_km<-haversine_km(ref$latitude,ref$longitude,peers$latitude,peers$longitude)
  peers[order(peers$distance_km),]
 })
 observeEvent(input$corr_site,{
  d<-distances();updateSelectInput(session,"corr_peer",choices=d$station,selected=d$station[1])
 })
 gas2 <- reactive({req(input$corr_othergas);if(input$corr_othergas=="same")input$corr_gas else input$corr_othergas})
 matched <- function(peer) {
  req(input$corr_gas %in% names(net),gas2() %in% names(net),length(input$corr_dates)==2,peer %in% sites)
  match_monitors(net[[input$corr_gas]],net[[gas2()]],input$corr_site,peer,input$corr_dates[1],input$corr_dates[2],isTRUE(input$corr_detrend))
 }
 pair<-reactive(matched(input$corr_peer))
 output$corr_table<-renderTable({
  d<-distances()
  do.call(rbind,lapply(seq_len(nrow(d)),function(i){
   p<-matched(d$station[i]);data.frame(station=d$station[i],distance_km=d$distance_km[i],matched_hours=nrow(p),Pearson=safe_correlation(p$x,p$y),Spearman=safe_correlation(p$x,p$y,"spearman"))
  }))
 },digits=3)
 output$corr_map<-renderLeaflet({
  req(input$corr_peer);d<-ccnd_stations
  chosen<-d$station %in% c(input$corr_site,input$corr_peer)
  m<-leaflet(d)|>addTiles(urlTemplate="https://tile.openstreetmap.org/{z}/{x}/{y}.png",attribution='&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors')|>
   fitBounds(min(d$longitude)-.005,min(d$latitude)-.005,max(d$longitude)+.005,max(d$latitude)+.005)|>
   addCircleMarkers(lng=~longitude,lat=~latitude,radius=ifelse(chosen,10,5),color=ifelse(chosen,"#ba6c22","#087f78"),label=~station,labelOptions=labelOptions(noHide=TRUE,direction="top"))
  z<-d[match(c(input$corr_site,input$corr_peer),d$station),]
  m|>addPolylines(lng=z$longitude,lat=z$latitude,color="#ba6c22",weight=2)
 })
 output$corr_scatter<-renderPlot({
  p<-pair();validate(need(nrow(p)>1,"Insufficient matching observations."))
  label<-function(g)if(g=="pm")"PM2.5 (ug/m3)" else "H2S (ppb)"
  par(mar=c(4.7,4.7,1,1))
  plot(p$x,p$y,pch=16,cex=.55,col=adjustcolor("#087f78",.4),xlab=paste(input$corr_site,label(input$corr_gas)),ylab=paste(input$corr_peer,label(gas2())),bty="l")
 })
 output$corr_timing<-renderPlot({
  p<-pair();validate(need(nrow(p)>=24 && sd(p$x)>0 && sd(p$y)>0,"Need 24 matched hours and nonconstant series."))
  x<-as.numeric(scale(p$x));y<-as.numeric(scale(p$y));t<-as.POSIXct(p$time,tz="America/Denver")
  par(mar=c(4,4.5,1,1));plot(t,x,type="l",col="#087f78",ylim=range(c(x,y)),xlab="Local time (MST/MDT)",ylab="Standard deviations",bty="l")
  lines(t,y,col=adjustcolor("#ba6c22",.7));legend("topright",legend=c(input$corr_site,input$corr_peer),col=c("#087f78","#ba6c22"),lty=1,bty="n")
 })
 output$corr_pair<-renderText({p<-pair();paste(nrow(p),"matched hours; Pearson r =",round(safe_correlation(p$x,p$y),3),"; Spearman rho =",round(safe_correlation(p$x,p$y,"spearman"),3),if(isTRUE(input$corr_detrend))"(hour-of-day adjusted)" else "(unadjusted)")})
 output$corr_residual<-renderPlot({
  req(input$corr_site,input$corr_gas,length(input$corr_dates)==2)
  d<-do.call(rbind,lapply(c("01","02","03"),function(m)compare_station(net[[input$corr_gas]],input$corr_site,m)))
  d<-d[substr(d$time,1,10)>=as.character(input$corr_dates[1])&substr(d$time,1,10)<=as.character(input$corr_dates[2]),]
  validate(need(any(is.finite(d$difference)),"No peer-median comparisons for this period."))
  par(mar=c(4,4.7,1,1));plot(as.POSIXct(d$time,tz="America/Denver"),d$difference,type="l",col="#087f78",xlab="Local time (MST/MDT)",ylab=if(input$corr_gas=="pm")"PM2.5 residual (ug/m3)" else "H2S residual (ppb)",bty="l");abline(h=0,col="#909090",lty=2)
 })
 output$corr_export<-downloadHandler(function()"CCND_matched_pair.csv",function(file){
  d<-pair();d$reference_station<-rep(input$corr_site,nrow(d));d$comparison_station<-rep(input$corr_peer,nrow(d))
  d$reference_measure<-rep(input$corr_gas,nrow(d));d$comparison_measure<-rep(gas2(),nrow(d));d$hour_of_day_adjusted<-rep(isTRUE(input$corr_detrend),nrow(d))
  write.csv(d,file,row.names=FALSE,na="")
 })
}
