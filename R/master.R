master_daily<-readRDS("data/master_daily.rds")
master_networks<-unique(master_daily$network)
master_colors<-c("CCND"="#087f78","CDPHE mobile (approx. 100 m cells)"="#7c52a1","CDPHE stationary"="#bc6328","Facility fenceline"="#276ea1","Love My Air"="#8a6e36")[master_networks]
home_questions<-div(class="quick-questions",
 actionButton("home_near","What has been measured near my home?"),
 actionButton("home_compare","How do nearby monitors compare?"),
 actionButton("home_events","When were readings unusually high?"),
 actionButton("home_facilities","What happened near an industrial facility?"),
 actionButton("home_coverage","Where do we have monitoring gaps?"),
 actionButton("home_download","Where can I download the data?"))
master_ui<-tabPanel("Master map",card(
 fluidRow(column(5,dateRangeInput("master_dates","Reporting dates",start=min(master_daily$date[master_daily$network=="CCND"]),end=max(master_daily$date[master_daily$network=="CCND"]),min=min(master_daily$date),max=max(master_daily$date))),
 column(4,selectInput("master_pollutant","Pollutant",c("All parameters",sort(unique(master_daily$pollutant))),selected="PM2.5")),
 column(3,actionButton("master_compare","Compare selected site"))),

 leafletOutput("master_map",height="380px"),
 checkboxGroupInput("master_networks","Networks",choices=master_networks,selected=master_networks,inline=TRUE),
 uiOutput("home_archive_dates"),
 p(class="muted","Colors identify networks. Numbers on grouped markers count locations, not pollution levels. The starting example shows CCND PM2.5; change the pollutant and dates to explore other measurements."),
 home_questions,
 tags$details(tags$summary("How to use the map"),p("Choose dates and a pollutant, then select a marker or search for a site below. Compare selected site opens its comparison with a nearby monitor. Zoom in to separate grouped locations. An empty selection means no matching records, not clean air.")),
 textOutput("master_count"),
 selectizeInput("master_location","Selected location — click a marker or search",NULL),
 p("To see a chart, select one pollutant rather than All parameters. If no readings appear, check the coverage table below and try dates with available data."),
 selectInput("master_average","How should readings be shown?",c("Original measurement intervals"="native","Daily summaries"="daily")),
 textOutput("master_detail_status"),conditionalPanel("input.master_pollutant != 'All parameters'",plotOutput("master_series",height="280px"),
 downloadButton("master_site_export","Download selected location records")),
 h3("Available coverage in this selection"),tableOutput("master_coverage"),p("Source records count pollutant entries, not independent samples. Numeric values used are the values eligible for numeric summaries under each source’s screening rules. Below-detection fenceline records remain in source counts; see the full breakdown in Data & methods."),
 downloadButton("master_export","Download selected daily spatial summaries"),
 tags$details(tags$summary("What these map summaries represent"),
 p("Fixed monitors retain their source coordinates. Mobile observations are grouped into rounded 0.001-degree cells (approximately 100 m), with questionable GPS omitted. Fenceline markers are instrument locations, not beam footprints. Overlapping co-located markers are clustered; zoom and select a cluster to inspect individual records."),
 p("Colors identify networks, not health risk. Popups show screened numeric counts and ranges separately from total source records. Mobile and stationary numeric summaries use unflagged measurements only; fenceline summaries use uncensored values only. Non-detects and missing readings are never converted to zero. AQI remains separate from PM2.5 concentration."),
 p("Filtering follows each source's reporting date; source clock conventions differ. Love My Air is one network using the provider graph history, with dates in America/Denver. Its overlapping initial snapshot is retained only for quality review in Data & methods; it is not counted again on the map. EPA county AQI, overhead smoke and stack mass emissions are shown in their dedicated views rather than represented as point concentrations."))))
register_master<-function(input,output,session){
 selected<-reactive({
  req(length(input$master_dates)==2,input$master_pollutant)
  d<-master_daily
  d<-d[d$date>=as.character(input$master_dates[1])&d$date<=as.character(input$master_dates[2])&d$network %in% input$master_networks,]
  if(input$master_pollutant!="All parameters")d<-d[d$pollutant==input$master_pollutant,]
  d
 })
 observe({d<-selected();locations<-unique(paste(d$network,d$location,sep="|"));old<-isolate(input$master_location);updateSelectizeInput(session,"master_location",choices=setNames(locations,gsub("|"," · ",locations,fixed=TRUE)),selected=if(length(old)&&old %in% locations)old else locations[1],server=TRUE)})
 observeEvent(input$master_map_marker_click,updateSelectizeInput(session,"master_location",selected=input$master_map_marker_click$id))
 selected_rows<-reactive({req(input$master_location);d<-selected();d[paste(d$network,d$location,sep="|")==input$master_location,]})
 selected_id<-reactive({d<-selected_rows();if(!nrow(d)||input$master_pollutant=="All parameters")return(character());network<-d$network[1];a<-series_catalog[series_catalog$station==d$location[1]&series_catalog$pollutant==d$pollutant[1],];if(network!="Facility fenceline")a<-a[a$network==network,];a$id[1]})
 detail<-reactive({d<-selected_rows();id<-selected_id();if(length(id)&&!is.na(id)&&input$master_average=="native"){
  x<-get_series(id);x<-x[x$date>=as.character(input$master_dates[1])&x$date<=as.character(input$master_dates[2]),];return(x)
 };d$value<-ifelse(d$numeric_records>0,d$value_sum/d$numeric_records,NA_real_);d$time<-paste(d$date,"00:00:00");d})
 output$master_detail_status<-renderText({d<-selected_rows();if(!nrow(d))return("No selected location.");if(input$master_pollutant=="All parameters")return("Choose one pollutant to show a time series with consistent units.");paste(d$location[1],"·",d$pollutant[1],"·",d$unit[1],". Daily summaries average screened numeric values; fenceline values exclude non-detects. Mobile cells reflect intermittent visits, not continuous sampling.")})
 output$master_series<-renderPlot({validate(need(input$master_pollutant!="All parameters","Choose a single pollutant to display the selected location’s time series."));d<-detail();validate(need(nrow(d)>0&&any(is.finite(d$value)),"No screened numeric values in this selection."));par(mar=c(4,4.5,1,1));plot(as.POSIXct(d$time,tz="UTC"),d$value,type="o",pch=16,cex=.85,col="#087f78",xlab="UTC for hourly records; source date for daily summaries",ylab=paste(d$pollutant[1],d$unit[1]),bty="l")})
 output$master_site_export<-downloadHandler(function()"selected_location.csv",function(file)write.csv(detail(),file,row.names=FALSE,na=""))
 observeEvent(input$master_compare,{id<-selected_id();if(!length(id)||is.na(id)){showNotification("Select one pollutant and a fixed site first. Mobile cells do not have a continuous fixed-site history.",type="warning");return()};d<-series_catalog[series_catalog$id==id,];updateTabsetPanel(session,"view",selected="Compare");updateRadioButtons(session,"compare_view",selected="sites");set_comparison_site(input,session,"a",id);peers<-series_catalog[series_catalog$id!=id & series_catalog$pollutant==d$pollutant & series_catalog$unit==d$unit & series_catalog$valid>0,];if(nrow(peers)){peers$km<-haversine_km(d$lat,d$lon,peers$lat,peers$lon);peer<-peers[which.min(peers$km),];set_comparison_site(input,session,"b",peer$id);updateSelectInput(session,"cmp_interval",selected=if(d$interval=="daily"||peer$interval=="daily")"daily" else "hourly")};updateDateRangeInput(session,"cmp_dates",start=input$master_dates[1],end=input$master_dates[2])})
 output$master_map<-renderLeaflet({
  d<-selected();m<-leaflet(options=leafletOptions(preferCanvas=TRUE))|>
   addTiles(urlTemplate="https://tile.openstreetmap.org/{z}/{x}/{y}.png",attribution='&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors')|>setView(-104.94,39.79,11)
  if(!nrow(d))return(m)
  # One popup per network/location; show each parameter separately with its own unit.
  groups<-split(d,paste(d$network,d$location,sep="|"))
  dots<-lapply(groups,function(z){
   parts<-split(z,paste(z$pollutant,z$unit))
   rows<-vapply(parts,function(x){
    n<-sum(x$numeric_records)
    range_text<-if(n>0)paste0(signif(min(x$minimum,na.rm=TRUE),4)," to ",signif(max(x$maximum,na.rm=TRUE),4)," ",htmltools::htmlEscape(x$unit[1])) else "No screened numeric values"
    paste0(htmltools::htmlEscape(x$pollutant[1]),": ",range_text,"; ",format(n,big.mark=",")," screened / ",format(sum(x$records),big.mark=",")," source records")
   },character(1))
   list(id=paste(z$network[1],z$location[1],sep="|"),lat=z$lat[1],lon=z$lon[1],network=z$network[1],popup=paste0("<strong>",htmltools::htmlEscape(z$location[1]),"</strong><br>",htmltools::htmlEscape(z$network[1]),"<br>",min(z$date)," to ",max(z$date),"<br>",paste(rows,collapse="<br>")))
  })
  # Leaflet expects arrays: named vectors serialize to objects and duplicate layer IDs.
  names(dots)<-NULL
  m|>addCircleMarkers(lng=vapply(dots,`[[`,numeric(1),"lon"),lat=vapply(dots,`[[`,numeric(1),"lat"),
   color=unname(master_colors[vapply(dots,`[[`,character(1),"network")]),radius=6,fillOpacity=.75,weight=1,
   popup=vapply(dots,`[[`,character(1),"popup"),layerId=vapply(dots,`[[`,character(1),"id"),clusterOptions=markerClusterOptions(spiderfyOnMaxZoom=TRUE,iconCreateFunction=htmlwidgets::JS("function(cluster){return L.divIcon({html:'<div class=cluster-count><strong>'+cluster.getChildCount()+'</strong><br>locations</div>',className:'neutral-cluster',iconSize:L.point(76,46)});}")))|>
   addLegend(colors=unname(master_colors),labels=names(master_colors),position="bottomleft")
 })
 output$master_count<-renderText({d<-selected();paste(format(nrow(d),big.mark=","),"daily location/parameter summaries from",length(unique(d$network)),"networks. An empty layer means no coverage for these filters, not clean air.")})
 output$master_coverage<-renderTable({
  d<-selected()
  if(!nrow(d))return(data.frame(message="No records match these filters."))
  do.call(rbind,lapply(split(d,d$network),function(x)data.frame(Network=x$network[1],`First date`=min(x$date),`Latest record`=max(x$date),`Locations / route cells`=length(unique(x$location)),`Source records`=sum(x$records),`Numeric values used`=sum(x$numeric_records),check.names=FALSE)))
 },digits=0)
 output$master_export<-downloadHandler(function()"master_map_daily_spatial_summaries.csv",function(file)write.csv(selected(),file,row.names=FALSE,na=""))
}
