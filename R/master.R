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
master_filter<-function(d,dates,mode='measurements',pollutant=NULL,unit=NULL,networks=NULL){
 d<-d[d$date>=as.character(dates[1])&d$date<=as.character(dates[2]),]
 if(mode!='coverage'){
  if(length(pollutant)&&pollutant!='All parameters')d<-d[d$pollutant==pollutant,]
  if(length(unit)&&nzchar(unit))d<-d[d$unit==unit,]
 }
 if(!is.null(networks))d<-d[d$network%in%networks,]
 d
}
master_ui<-tabPanel("Master map",card(
 radioButtons("master_mode","Map mode",c("Monitoring coverage"="coverage","Measured concentrations / AQI"="measurements"),inline=TRUE),
 dateRangeInput("master_dates","Reporting dates",start=min(master_daily$date),end=max(master_daily$date),min=min(master_daily$date),max=max(master_daily$date)),
 conditionalPanel("input.master_mode == 'measurements'",fluidRow(
 column(5,selectInput("master_pollutant","Pollutant / measurement",setNames(sort(unique(master_daily$pollutant)),ifelse(sort(unique(master_daily$pollutant))=='PM2.5','PM2.5 concentration (CCND)',ifelse(sort(unique(master_daily$pollutant))=='PM2.5 AQI','PM2.5 AQI (Love My Air)',sort(unique(master_daily$pollutant))))),selected="PM2.5")),
 column(3,selectInput("master_unit","Units",NULL)),column(4,actionButton("master_compare","Compare selected site")))),
 div(class='facility-links',actionButton('master_lma','Show Love My Air AQI'),actionButton('master_ccnd','Show CCND concentrations'),actionButton('master_all','Compare monitors together')),
 textOutput("master_mode_note"),uiOutput('master_filter_note'),
 checkboxGroupInput("master_networks","Networks — gray means filtered out, not missing from the portal",choices=master_networks,selected=master_networks,inline=TRUE),
 leafletOutput("master_map",height="420px"),
 uiOutput("home_archive_dates"),
 home_questions,
 tags$details(tags$summary("How to use the map"),p("Coverage shows imported locations during the selected dates, regardless of pollutant. Measured values filters to one pollutant and unit. Select a marker or search for a site below. Compare selected site opens its comparison with a nearby monitor. An empty selection means no matching records, not clean air.")),
 textOutput("master_count"),
 conditionalPanel("input.master_mode == 'measurements'",
 selectizeInput("master_location","Selected location — click a marker or search",NULL),
 selectInput("master_average","How should readings be shown?",c("Original measurement intervals"="native","Daily summaries"="daily")),
 textOutput("master_detail_status"),plotOutput("master_series",height="280px"),downloadButton("master_site_export","Download selected location records")),
 h3("Available coverage in this selection"),tableOutput("master_coverage"),p("Source records count pollutant entries, not independent samples. Numeric values used are the values eligible for numeric summaries under each source’s screening rules. Below-detection fenceline records remain in source counts; see the full breakdown in Data & methods."),
 downloadButton("master_export","Download selected daily spatial summaries"),
 tags$details(tags$summary("What these map summaries represent"),
 p("Fixed monitors retain source coordinates. Mobile observations are grouped into rounded 0.001-degree cells (approximately 100 m), excluding questionable GPS. Route/instrument entries may share a geographic cell. Fenceline markers are instrument locations, not beam footprints. Grouped badges count location or route-cell entries, never concentrations."),
 p("Measurement colors show the recorded-value mean over the chosen period, weighted by the eligible source-record count. Mobile and stationary summaries use unflagged measurements; fenceline summaries use detected values only. Different sampling dates and methods prevent simple exposure or facility rankings. Non-detects and missing readings are never zero. AQI stays separate from concentration."),
 p("Dates follow each source’s reporting convention. Love My Air’s overlapping original snapshot is not counted twice. Smoke, modeled fields and stack emission mass appear in their dedicated views."))))
register_master<-function(input,output,session){
 mode<-reactive(if(is.null(input$master_mode))'measurements' else input$master_mode)
 observe({req(length(input$master_dates)==2,input$master_pollutant);d<-master_filter(master_daily,input$master_dates,'measurements',input$master_pollutant);units<-sort(unique(d$unit));old<-isolate(input$master_unit);updateSelectInput(session,'master_unit',choices=units,selected=if(length(old)&&old%in%units)old else if(length(units))units[1] else character())})
 available<-reactive({req(length(input$master_dates)==2);master_filter(master_daily,input$master_dates,mode(),input$master_pollutant,input$master_unit)})
 observe({session$sendCustomMessage('master-network-availability',list(available=as.list(unique(available()$network))))})
 selected<-reactive({d<-available();d[d$network%in%input$master_networks,]})
 output$master_filter_note<-renderUI({d<-available();shown<-selected();tagList(
  if(mode()=='measurements'&&identical(input$master_pollutant,'PM2.5'))p(strong('Love My Air is loaded as PM2.5 AQI, not µg/m³. '),'Select Show Love My Air AQI above to display it. Other gray networks do not have this pollutant/unit combination in the selected period.'),
  if(mode()=='measurements'&&identical(input$master_pollutant,'PM2.5 AQI'))p('You are viewing Love My Air’s provider AQI archive. CCND concentrations use different units; switch with Show CCND concentrations. AQI is not converted to concentration.'),
  if(!nrow(shown))div(class='notice',if(nrow(d))'The matching networks are unchecked. Select a network above, or use a Show button to restore its layer.' else 'No records match these dates and measurement. Try a Show button for the network’s available archive dates. This does not mean clean air or a monitor outage.'))})
 set_map_network<-function(network,pollutant){
  d<-master_daily[master_daily$network==network&master_daily$pollutant==pollutant,];req(nrow(d));updateRadioButtons(session,'master_mode',selected='measurements');updateSelectInput(session,'master_pollutant',selected=pollutant);updateSelectInput(session,'master_unit',selected=unique(d$unit)[1]);updateCheckboxGroupInput(session,'master_networks',selected=network)
  dates<-input$master_dates;if(length(dates)!=2||!any(d$date>=as.character(dates[1])&d$date<=as.character(dates[2])))updateDateRangeInput(session,'master_dates',start=min(d$date),end=max(d$date))
 }
 observeEvent(input$master_lma,set_map_network('Love My Air','PM2.5 AQI'))
 observeEvent(input$master_ccnd,set_map_network('CCND','PM2.5'))
 observeEvent(input$master_all,{d<-selected();if(mode()=='coverage'||!nrow(d)||length(unique(d$pollutant))!=1||length(unique(d$unit))!=1){showNotification('Choose Measured concentrations / AQI and one measurement first.',type='warning');return()};unit<-if(unique(d$unit)=='µg/m³')'ug/m3' else unique(d$unit);a<-series_catalog[series_catalog$pollutant==unique(d$pollutant)&series_catalog$unit==unit,];if(!nrow(a)){showNotification('This selection has no fixed-site comparison series. Mobile route cells remain in Explore.',type='warning');return()};open_network_comparison(session,unique(d$pollutant),unit,input$master_dates[1],input$master_dates[2],all(a$interval=='daily'))})
 output$master_mode_note<-renderText({if(mode()=='coverage')'Historical monitoring coverage: colors identify networks. Grouped numbers count location or route-cell entries, not pollution levels. Coverage does not mean continuous or current operation.' else 'Colors show the mean of available numeric records in the selected units and period, not health categories. Fenceline means include detected values only. Gray markers have no eligible numeric values; different sampling coverage and methods limit comparisons.'})
 observe({d<-selected();locations<-unique(paste(d$network,d$location,sep="|"));old<-isolate(input$master_location);usable<-unique(paste(d$network[d$numeric_records>0],d$location[d$numeric_records>0],sep="|"));updateSelectizeInput(session,"master_location",choices=setNames(locations,gsub("|"," · ",locations,fixed=TRUE)),selected=if(length(old)&&old %in% locations)old else if(length(usable))usable[1] else locations[1],server=TRUE)})
 observeEvent(input$master_map_marker_click,updateSelectizeInput(session,"master_location",selected=input$master_map_marker_click$id))
 selected_rows<-reactive({req(input$master_location);d<-selected();d[paste(d$network,d$location,sep="|")==input$master_location,]})
 selected_id<-reactive({if(mode()=="coverage")return(character());d<-selected_rows();if(!nrow(d)||input$master_pollutant=="All parameters")return(character());network<-d$network[1];a<-series_catalog[series_catalog$station==d$location[1]&series_catalog$pollutant==d$pollutant[1],];if(network!="Facility fenceline")a<-a[a$network==network,];a$id[1]})
 detail<-reactive({d<-selected_rows();validate(need(nrow(d)>0,"Select a location with matching records."));id<-selected_id();if(length(id)&&!is.na(id)&&input$master_average=="native"){
  x<-get_series(id);x<-x[x$date>=as.character(input$master_dates[1])&x$date<=as.character(input$master_dates[2]),];return(x)
 };d$value<-ifelse(d$numeric_records>0,d$value_sum/d$numeric_records,NA_real_);d$time<-paste(d$date,"00:00:00");d})
 output$master_detail_status<-renderText({d<-selected_rows();if(!nrow(d))return("No selected location.");if(input$master_pollutant=="All parameters")return("Choose one pollutant to show a time series with consistent units.");paste(d$location[1],"·",d$pollutant[1],"·",d$unit[1],". Daily summaries average screened numeric values; fenceline values exclude non-detects. Mobile cells reflect intermittent visits, not continuous sampling.")})
 output$master_series<-renderPlot({validate(need(mode()!="coverage"&&input$master_pollutant!="All parameters","Choose a single pollutant to display the selected location’s time series."));d<-detail();validate(need(nrow(d)>0&&any(is.finite(d$value)),"No screened numeric values in this selection."));par(mar=c(4,4.5,1,1));plot(as.POSIXct(d$time,tz="UTC"),d$value,type="o",pch=16,cex=.85,col="#087f78",xlab="UTC for hourly records; source date for daily summaries",ylab=paste(d$pollutant[1],d$unit[1]),bty="l")})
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
   list(value=if(sum(z$numeric_records)>0)sum(z$value_sum)/sum(z$numeric_records) else NA_real_,id=paste(z$network[1],z$location[1],sep="|"),lat=z$lat[1],lon=z$lon[1],network=z$network[1],popup=paste0("<strong>",htmltools::htmlEscape(z$location[1]),"</strong><br>",htmltools::htmlEscape(z$network[1]),"<br>",min(z$date)," to ",max(z$date),"<br>",paste(rows,collapse="<br>")))
  })
  # Leaflet expects arrays: named vectors serialize to objects and duplicate layer IDs.
  names(dots)<-NULL
  if(length(dots)<=50){lng<-vapply(dots,`[[`,numeric(1),'lon');lat<-vapply(dots,`[[`,numeric(1),'lat');m<-m|>fitBounds(min(lng)-.005,min(lat)-.005,max(lng)+.005,max(lat)+.005)}
  values<-vapply(dots,`[[`,numeric(1),'value');numeric_mode<-mode()=='measurements'&&length(unique(d$unit))==1&&any(is.finite(values))
  pal<-if(numeric_mode)colorNumeric(c('#dceef1','#78b4be','#286c88','#38244e'),domain=values,na.color='#8b969b') else NULL
  colors<-if(numeric_mode)pal(values) else unname(master_colors[vapply(dots,`[[`,character(1),'network')])
  if(mode()=='measurements')for(i in seq_along(dots))dots[[i]]$popup<-paste0(dots[[i]]$popup,'<br><strong>Recorded-value mean: </strong>',if(is.finite(values[i]))signif(values[i],4) else 'No numeric values',' ',htmltools::htmlEscape(paste(unique(d$unit),collapse=', ')))
  m<-m|>addCircleMarkers(lng=vapply(dots,`[[`,numeric(1),"lon"),lat=vapply(dots,`[[`,numeric(1),"lat"),
   color=colors,radius=8,fillOpacity=.85,weight=1.5,
   popup=vapply(dots,`[[`,character(1),"popup"),layerId=vapply(dots,`[[`,character(1),"id"),clusterOptions=markerClusterOptions(disableClusteringAtZoom=if(length(dots)<=50)0 else 16,spiderfyOnMaxZoom=TRUE,iconCreateFunction=htmlwidgets::JS("function(cluster){return L.divIcon({html:'<div class=cluster-count><strong>'+cluster.getChildCount()+'</strong><br>locations</div>',className:'neutral-cluster',iconSize:L.point(76,46)});}")))
  if(numeric_mode)m|>addLegend(pal=pal,values=values,title=paste('Recorded-value mean',unique(d$unit)),position='bottomleft') else m|>addLegend(colors=unname(master_colors[unique(d$network)]),labels=unique(d$network),position='bottomleft')
 })
 output$master_count<-renderText({d<-selected();paste(format(nrow(d),big.mark=","),"daily location/parameter summaries from",length(unique(d$network)),"network(s). An empty layer means no coverage for these filters, not clean air.")})
 output$master_coverage<-renderTable({
  d<-selected()
  if(!nrow(d))return(data.frame(message="No records match these filters."))
  do.call(rbind,lapply(split(d,d$network),function(x)data.frame(Network=x$network[1],`First date`=min(x$date),`Latest record`=max(x$date),`Locations / route cells`=length(unique(x$location)),`Source records`=sum(x$records),`Numeric values used`=sum(x$numeric_records),check.names=FALSE)))
 },digits=0)
 output$master_export<-downloadHandler(function()"master_map_daily_spatial_summaries.csv",function(file)write.csv(selected(),file,row.names=FALSE,na=""))
}
