master_daily<-readRDS("data/master_daily.rds")
master_networks<-unique(master_daily$network)
master_colors<-setNames(c("#087f78","#7c52a1","#bc6328","#276ea1","#8a6e36"),master_networks)
master_ui<-tabPanel("Master map",card(
 h3("Explore measurements across networks"),
 p("Choose a reporting period and pollutant. Markers summarize available records within that period; they do not imply simultaneous coverage or measurements between sites."),
 fluidRow(column(5,dateRangeInput("master_dates","Reporting dates",start="2025-01-01",end="2026-12-30",min="2025-01-01",max="2026-12-30")),
 column(4,selectInput("master_pollutant","Pollutant",c("All parameters",sort(unique(master_daily$pollutant))))),
 column(3,actionButton("master_ccnd","Open CCND comparisons"))),
 checkboxGroupInput("master_networks","Networks",choices=master_networks,selected=master_networks,inline=TRUE),
 leafletOutput("master_map",height="500px"),textOutput("master_count"),
 h3("Available coverage in this selection"),tableOutput("master_coverage"),
 downloadButton("master_export","Download selected daily spatial summaries"),
 tags$details(tags$summary("What these map summaries represent"),
 p("Fixed monitors retain their source coordinates. Mobile observations are grouped into rounded 0.001-degree cells (approximately 100 m), with questionable GPS omitted. Fenceline markers are instrument locations, not beam footprints. Overlapping co-located markers are clustered; zoom and select a cluster to inspect individual records."),
 p("Colors identify networks, not health risk. Popups show screened numeric counts and ranges separately from total source records. Mobile and stationary numeric summaries use unflagged measurements only; fenceline summaries use uncensored values only. Non-detects and missing readings are never converted to zero. AQI remains separate from PM2.5 concentration."),
 p("Filtering follows each source's reporting date; source clock conventions differ. Love My Air uses each reading's update date, not the archive capture date. EPA county AQI, overhead smoke and stack mass emissions are shown in their dedicated views rather than represented as point concentrations."))))
register_master<-function(input,output,session){
 selected<-reactive({
  req(length(input$master_dates)==2,input$master_pollutant)
  d<-master_daily
  d<-d[d$date>=as.character(input$master_dates[1])&d$date<=as.character(input$master_dates[2])&d$network %in% input$master_networks,]
  if(input$master_pollutant!="All parameters")d<-d[d$pollutant==input$master_pollutant,]
  d
 })
 observeEvent(input$master_ccnd,updateTabsetPanel(session,"view",selected="Nearby comparisons"))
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
   list(lat=z$lat[1],lon=z$lon[1],network=z$network[1],popup=paste0("<strong>",htmltools::htmlEscape(z$location[1]),"</strong><br>",htmltools::htmlEscape(z$network[1]),"<br>",min(z$date)," to ",max(z$date),"<br>",paste(rows,collapse="<br>")))
  })
  m|>addCircleMarkers(lng=vapply(dots,`[[`,numeric(1),"lon"),lat=vapply(dots,`[[`,numeric(1),"lat"),
   color=unname(master_colors[vapply(dots,`[[`,character(1),"network")]),radius=6,fillOpacity=.75,weight=1,
   popup=vapply(dots,`[[`,character(1),"popup"),clusterOptions=markerClusterOptions(spiderfyOnMaxZoom=TRUE))|>
   addLegend(colors=unname(master_colors),labels=names(master_colors),position="bottomleft")
 })
 output$master_count<-renderText({d<-selected();paste(format(nrow(d),big.mark=","),"daily location/parameter summaries from",length(unique(d$network)),"networks. An empty layer means no coverage for these filters, not clean air.")})
 output$master_coverage<-renderTable({
  d<-selected()
  if(!nrow(d))return(data.frame(message="No records match these filters."))
  do.call(rbind,lapply(split(d,d$network),function(x)data.frame(network=x$network[1],first_date=min(x$date),last_date=max(x$date),locations_or_cells=length(unique(x$location)),source_parameter_records=sum(x$records),screened_numeric=sum(x$numeric_records))))
 },digits=0)
 output$master_export<-downloadHandler(function()"master_map_daily_spatial_summaries.csv",function(file)write.csv(selected(),file,row.names=FALSE,na=""))
}
