fence_daily <- readRDS("data/fenceline_daily.rds")
fence_daily <- rbind(fence_daily,readRDS("data/fenceline_daily_q1.rds"))
fence_locations <- read.csv("data/fenceline_locations.csv",stringsAsFactors=FALSE)
fence_sources <- read.csv("data/fenceline_sources.csv",stringsAsFactors=FALSE)
fence_limits <- read.csv("data/fenceline_monthly_limits.csv",stringsAsFactors=FALSE)
fence_sources <- rbind(fence_sources,read.csv("data/fenceline_sources_q1.csv"))
fence_limits <- rbind(fence_limits,read.csv("data/fenceline_monthly_limits_q1.csv"))
fence_ui <- tabPanel("Fenceline comparison",card(
 h3("Suncor · Phillips 66 · Sinclair / Holly Energy Partners"),
 p("Archive periods: January–March and July–September 2026. April–June is not loaded. Source one-hour concentration products are summarized by reporting date and optical path, in ppb. These are fenceline concentrations, not CEMS emissions or neighborhood exposure."),
 div(class="notice","Detection limits and methods differ substantially. A non-detect is not zero. Daily detected-value summaries exclude censored and invalid readings and cannot be used to rank facilities by pollution burden. Overlapping rolling windows are not independent measurements."),
 fluidRow(column(4,selectInput("fence_pollutant","Pollutant",c("Benzene","Hydrogen cyanide","Hydrogen sulfide"))),
 column(4,dateRangeInput("fence_dates","Source reporting dates",start="2026-07-01",end="2026-09-30",min="2026-01-01",max="2026-09-30")),
 column(4,selectInput("fence_metric","Plot",c("Detected-value daily median (ppb)"="median_detected_ppb","Above-detection fraction (%)"="detection_percent","Detected-value daily maximum (ppb)"="maximum_ppb")))),
 selectInput("fence_path","Monitoring path",c("All paths"="all")),
 p("Choose one monitoring path to separate overlapping points, or keep All paths to see the full facility record. A path is the line along which the instrument measures the air. The daily median is the middle value among detected readings that day; values below detection and missing readings remain gaps rather than zeros."),
 textOutput("fence_detection_context"),plotOutput("fence_plot",height="480px"),
 h3("Coverage and detection by path"),tableOutput("fence_summary"),
 h3("Detection limits from source packets"),tableOutput("fence_mdl"),
 downloadButton("fence_export","Download daily path summaries"),
 tags$details(tags$summary("Source packets and comparison rules"),
 tags$ul(lapply(seq_len(nrow(fence_sources)),function(i)tags$li(tags$a(href=fence_sources$url[i],fence_sources$facility[i])))),
 p("Suncor and Holly ppm values are multiplied by 1,000 to obtain ppb. Their MD-flagged values remain censored. Phillips 66 uses its Valid Data_1h avg sheet; numeric values below its row-specific MDL are counted as censored. The portal does not reproduce provider zero-substituted means."),
 p("Dates preserve provider clock labels. Time zones and precise rolling-window alignment have not been harmonized, so these packets are not included in hourly cross-facility correlation. Coordinates represent instrument locations, not complete optical beam paths. Phillips 66 provides only valid one-hour records in the selected sheet; absent records are not assumed to be valid or non-detects."))))
register_fenceline <- function(input,output,session) {
 selected<-reactive({req(input$fence_pollutant,length(input$fence_dates)==2);d<-fence_daily;if(!is.null(input$facility_site)&&input$facility_site %in% d$facility)d<-d[d$facility==input$facility_site,];d[d$pollutant==input$fence_pollutant & d$date>=as.character(input$fence_dates[1])&d$date<=as.character(input$fence_dates[2]),]})
 observeEvent(input$facility_site,{d<-fence_locations;if(!is.null(input$facility_site))d<-d[d$facility==input$facility_site,];updateSelectInput(session,"fence_path",choices=c("All paths"="all",sort(unique(d$path))),selected="all")})
 output$fence_detection_context<-renderText({d<-selected();if(!is.null(input$fence_path)&&input$fence_path!='all')d<-d[d$path==input$fence_path,];det<-sum(d$detected_records);below<-sum(d$below_detection_records);other<-sum(d$missing_or_other_flags);paste('Detection frequency:',if(det+below>0)paste0(round(100*det/(det+below),2),'%') else 'not assessed','of records classified as detected or below detection;',format(det,big.mark=','),'detected,',format(below,big.mark=','),'below detection, and',format(other,big.mark=','),'missing/other flags. Missing or flagged records are excluded from this percentage; absent source records cannot be counted.')})
 output$fence_plot<-renderPlot({
  d<-selected();if(!is.null(input$fence_path)&&input$fence_path!="all")d<-d[d$path==input$fence_path,];req(input$fence_metric);validate(need(nrow(d)>0,"No records for this selection."))
  d$detection_percent<-ifelse(d$detected_records+d$below_detection_records>0,100*d$detected_records/(d$detected_records+d$below_detection_records),NA_real_)
  y<-d[[input$fence_metric]]
  lim<-if(any(is.finite(y)))range(c(0,y),na.rm=TRUE) else c(0,1)
  if(diff(lim)==0)lim<-lim+c(0,1)
  facilities<-unique(d$facility)
  par(mfrow=c(length(facilities),1),mar=c(3,4.8,2.2,1),las=1)
  for(facility in facilities){
   x<-d[d$facility==facility,];paths<-sort(unique(x$path));cols<-rep(c("#005A70","#A33D00","#523A8A","#00724B","#A1265C","#4F5B00","#153F9C","#783800","#006B70","#6B3D60"),length.out=length(paths));shapes<-rep(c(16,17,15,18,8),length.out=length(paths))
   plot(as.Date(input$fence_dates),c(NA,NA),type="n",ylim=lim,xlab="",ylab=if(input$fence_metric=="detection_percent")"Detected (%)" else "ppb (detected only)",main=facility,bty="l")
   for(i in seq_along(paths)){
    z<-x[x$path==paths[i],];z<-z[order(z$date),]
    lines(as.Date(z$date),z[[input$fence_metric]],col=cols[i],type="o",pch=shapes[i],cex=1.2,lwd=1.6)
   }
   if(!any(is.finite(x[[input$fence_metric]])))text(mean(as.Date(input$fence_dates)),mean(lim),"No uncensored values to plot")
   legend("topright",legend=paths,col=cols,pch=shapes,lty=1,lwd=1.6,pt.cex=1.2,cex=.9,ncol=min(5,length(paths)),bty="n")
  }
 })
 output$fence_summary<-renderTable({
  d<-selected();groups<-split(d,paste(d$facility,d$path))
  do.call(rbind,lapply(groups,function(x){
   valid<-sum(x$detected_records+x$below_detection_records)
   data.frame(facility=x$facility[1],path=x$path[1],days=length(unique(x$date)),source_records=sum(x$source_records),detected=sum(x$detected_records),below_detection=sum(x$below_detection_records),other_missing_or_flagged=sum(x$missing_or_other_flags),detected_percent=if(valid)100*sum(x$detected_records)/valid else NA_real_)
  }))
 },digits=2)
 output$fence_mdl<-renderTable({
  req(input$fence_pollutant);a<-fence_limits[fence_limits$pollutant==input$fence_pollutant & fence_limits$month>=substr(input$fence_dates[1],1,7) & fence_limits$month<=substr(input$fence_dates[2],1,7),];if(!is.null(input$facility_site))a<-a[a$facility==input$facility_site,]
  d<-selected();d<-d[d$facility=="Phillips 66",]
  # P66 row-level MDLs were reduced by day/path; show those medians as ranges,
  # rather than pretending a median of medians is a raw-data monthly median.
  b<-data.frame(facility="Phillips 66",month="Selected dates: daily/path median range",pollutant=input$fence_pollutant,
   median_MDL_ppbv=if(any(is.finite(d$median_MDL_ppb)))paste(round(range(d$median_MDL_ppb,na.rm=TRUE),3),collapse=" to ") else "Unavailable")
  names(a)[names(a)=="median_MDL_ppb"]<-"median_MDL_ppbv"
  if(!nrow(d)||!any(is.finite(d$median_MDL_ppb)))return(a)
  rbind(a,b)
 })
 output$fence_export<-downloadHandler(function()"fenceline_daily_path_comparison.csv",function(file)write.csv(selected(),file,row.names=FALSE,na=""))
}
