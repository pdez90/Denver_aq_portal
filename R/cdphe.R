mobile_data <- readRDS("data/cdphe_mobile.rds")
stationary_data <- readRDS("data/cdphe_stationary.rds")
cdphe_catalog <- read.csv("data/cdphe_catalog.csv",stringsAsFactors=FALSE)
cdphe_sources <- read.csv("data/cdphe_sources.csv",stringsAsFactors=FALSE)
cdphe_flags <- read.csv("data/cdphe_flags.csv",stringsAsFactors=FALSE)
mobile_mdl <- read.csv("data/cdphe_mobile_mdl.csv",stringsAsFactors=FALSE)
mobile_pollutants <- c("Benzene","Hydrogen_Sulfide","Hydrogen_Cyanide","Toluene","Xylene","Trimethylbenzene","Methane")

mobile_ui <- tabPanel("CDPHE mobile", card(
 h3("Mobile measurements around Commerce City facilities"),
 p("Choose a route, a monitoring date and a pollutant to follow measurements collected by CDPHE’s mobile laboratories. The map shows where the vehicle sampled, and the chart shows how readings changed along the trip. The archive contains first- and second-quarter deployments across two routes in January–June 2026; it does not provide continuous neighborhood averages."),
 fluidRow(column(5,selectInput("mobile_route","Route",unique(mobile_data$route))),
  column(3,selectInput("mobile_date","Deployment date (source MST)",sort(unique(mobile_data$date[mobile_data$route==mobile_data$route[1]])))),
  column(4,selectInput("mobile_pollutant","Pollutant (ppbV)",setNames(mobile_pollutants,gsub("_"," ",mobile_pollutants))))),
 checkboxInput("mobile_md","Include values flagged below the method detection limit (MD)",FALSE),
 div(class="notice","Maps show recorded GPS positions. Instrument inlet delays are not corrected in the source packets. Questionable or invalid GPS is excluded from the map; flagged wind is not used for attribution. No facility is assigned responsibility for a measurement."),
 fluidRow(column(6,leafletOutput("mobile_map",height="370px")),column(6,plotOutput("mobile_plot",height="370px"))),
 textOutput("mobile_coverage"),uiOutput("mobile_method_note"),
 tags$details(tags$summary("Repeat sampling and time-of-day coverage for this route"),p("This table uses the selected pollutant and screening options across every loaded date on the selected route. A repeat means the same rounded approximately 100 m cell was sampled on at least two different dates. Multiple passes on one date are not counted as separate visits. Observed hour bins use the source’s fixed MST clock, not summer civil time."),tableOutput("mobile_repeat_coverage")),
 h3("Highest retained observations"),tableOutput("mobile_peaks"),
 downloadButton("mobile_export","Download deployment with all source flags"),
 tags$details(tags$summary("Methods, detection limits and source files"),
 p("The plot keeps finite unflagged pollutant values by default; the optional MD setting also retains MD-only values without substitution. Other pollutant flags are excluded from plots but preserved in downloads. The map additionally excludes QG, XG and null-data GPS flags. Non-ambient headquarters positions (GPS flag SX) are excluded. Map display uses at most 3,000 evenly spaced retained observations; the table and CSV use the full deployment."),
 p("Times retain the provider's explicit UTC−07:00 offset (fixed MST), including summer. UTC is provided in downloads. The map and plot are exploratory and do not establish exposure or a source."),
 tableOutput("mobile_limits"),
 tagList(lapply(which(grepl("read me",cdphe_sources$file)),function(i)tags$p(tags$a(href=cdphe_sources$url[i],cdphe_sources$file[i])))))))

stationary_ui <- tabPanel("CDPHE stationary",card(
 h3("Fixed-site air toxics • 2025"),
 p("Choose Commerce City or Wheat Ridge, then a measurement family and pollutant. These laboratory results describe samples collected on particular dates, rather than continuous readings. The records include several groups of air toxics, with their original units, sampling durations and quality notes. Results below the detection limit are not replaced with zero."),
 fluidRow(column(4,selectInput("tox_site","Station",unique(stationary_data$site))),
 column(3,selectInput("tox_family","Measurement family",unique(stationary_data$family),selected="VOCs")),
 column(5,selectInput("tox_parameter","Parameter",choices="Benzene"))),
 plotOutput("tox_plot",height="270px"),textOutput("tox_coverage"),tableOutput("tox_table"),
 downloadButton("tox_export","Download selected records"),
 tags$details(tags$summary("Qualifier definitions"),tableOutput("tox_flags"))))

catalog_ui <- tabPanel("Source catalog",card(h3("CDPHE data and monitoring programs"),
 p("A snapshot of the linked repository. Integrated datasets can be explored in this portal; other entries link to the provider. Linked data have not all been downloaded or harmonized."),
 fluidRow(column(6,selectInput("catalog_category","Collection",c("All",sort(unique(cdphe_catalog$category))))),column(6,textInput("catalog_search","Search files or facility",""))),
 uiOutput("catalog_links"),
 tags$a(href="https://www.colorado.gov/airquality/air_toxics_repo.aspx","Open the complete CDPHE repository")))

mobile_screen <- function(d,pollutant,include_md=FALSE) {
 value <- d[[paste0(pollutant,"_ppbV")]]
 flag <- d[[paste0(pollutant,"_flag")]]
 flag[is.na(flag)] <- ""
 keep <- is.finite(value) & (flag=="" | (include_md & flag=="MD"))
 d$value <- value; d$pollutant_flag <- flag
 d[keep,,drop=FALSE]
}
mobile_positions<-function(d){
 gps<-ifelse(is.na(d$GPS_flag),'',d$GPS_flag)
 null_codes<-c('QG','XG','SX',cdphe_flags$flag[cdphe_flags$context=='Mobile'&cdphe_flags$type=='Null Data Qualifier'])
 invalid<-grepl(paste0('(^|[, ])(',paste(null_codes,collapse='|'),')([, ]|$)'),gps)
 d[!invalid&is.finite(d$Latitude)&is.finite(d$Longitude),,drop=FALSE]
}
mobile_repeat_summary<-function(d){
 d<-mobile_positions(d);if(!nrow(d))return(data.frame(Status='No records pass pollutant and GPS screening.'))
 do.call(rbind,lapply(split(d,d$asset),function(x){
  cell<-paste(round(x$Latitude,3),round(x$Longitude,3));days<-vapply(split(x$date,cell),function(z)length(unique(z)),integer(1))
  data.frame(Instrument=x$asset[1],`Sampling dates`=length(unique(x$date)),`Distinct map cells`=length(days),`Cells on at least two dates`=sum(days>=2),`Observed hours (fixed MST)`=paste(sort(unique(substr(x$Local_Time_MST,12,13))),collapse=', '),check.names=FALSE)
 }))
}
register_cdphe <- function(input,output,session) {
 observeEvent(input$mobile_route,{
  dates <- sort(unique(mobile_data$date[mobile_data$route==input$mobile_route]))
  updateSelectInput(session,"mobile_date",choices=dates,selected=dates[1])
 })
 mobile_day <- reactive({
  req(input$mobile_route,input$mobile_date,input$mobile_pollutant %in% mobile_pollutants)
  mobile_data[mobile_data$route==input$mobile_route & mobile_data$date==input$mobile_date,,drop=FALSE]
 })
 mobile_selected <- reactive(mobile_positions(mobile_screen(mobile_day(),input$mobile_pollutant,isTRUE(input$mobile_md))))
 output$mobile_map <- renderLeaflet({
  d <- mobile_selected()
  gps <- ifelse(is.na(d$GPS_flag),"",d$GPS_flag)
  null_codes <- c("QG", "XG", "SX",cdphe_flags$flag[cdphe_flags$context=="Mobile" & cdphe_flags$type=="Null Data Qualifier"])
  invalid <- grepl(paste0("(^|[, ])(",paste(null_codes,collapse="|"),")([, ]|$)"),gps)
  d <- d[!invalid & is.finite(d$Latitude) & is.finite(d$Longitude),,drop=FALSE]
  map <- leaflet(options=leafletOptions(preferCanvas=TRUE)) |>
   addTiles(urlTemplate="https://tile.openstreetmap.org/{z}/{x}/{y}.png",attribution='&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors') |>
   setView(-104.94,39.82,12)
  if(!nrow(d)) return(map)
  pal <- colorNumeric(c("#31688e","#35b779","#fde725"),domain=d$value)
  d <- d[unique(round(seq(1,nrow(d),length.out=min(nrow(d),3000)))),,drop=FALSE]
  map |> addCircleMarkers(lng=d$Longitude,lat=d$Latitude,radius=3,stroke=FALSE,
    fillOpacity=0.75,color=pal(d$value),
    popup=paste0(htmltools::htmlEscape(d$Local_Time_MST),"<br>",round(d$value,3)," ppbV<br>",d$asset)) |>
   addLegend(pal=pal,values=d$value,title="Recorded ppbV",position="bottomright")
 })
 output$mobile_plot <- renderPlot({
  d <- mobile_selected();validate(need(nrow(d)>0,"No observations pass these filters."))
  par(mar=c(4,4.5,2,1),las=1)
  plot(as.POSIXct(d$Local_Time_MST,format="%Y-%m-%d %H:%M:%S%z",tz="Etc/GMT+7"),d$value,
   pch=16,cex=0.4,col="#087f78",xlab="Source time (MST, UTC−07)",ylab="ppbV",main=gsub("_"," ",input$mobile_pollutant),bty="l")
 })
 output$mobile_coverage <- renderText(paste(format(nrow(mobile_selected()),big.mark=","),"of",format(nrow(mobile_day()),big.mark=","),"source rows pass the pollutant filter. Map applies additional GPS screening and display sampling."))
 output$mobile_peaks <- renderTable({
  d<-mobile_selected(); d<-head(d[order(-d$value),],10)
  d[,c("Local_Time_MST","asset","value","pollutant_flag","GPS_flag")]
 },digits=3)
 output$mobile_repeat_coverage<-renderTable({req(input$mobile_route,input$mobile_pollutant);d<-mobile_data[mobile_data$route==input$mobile_route,];mobile_repeat_summary(mobile_screen(d,input$mobile_pollutant,isTRUE(input$mobile_md)))},digits=0)
 output$mobile_limits <- renderTable({req(input$mobile_date);q<-paste(substr(input$mobile_date,1,4),paste0('Q',ceiling(as.integer(substr(input$mobile_date,6,7))/3)));mobile_mdl[mobile_mdl$quarter==q,]})
 output$mobile_method_note<-renderUI({d<-mobile_day();if(input$mobile_pollutant=='Hydrogen_Cyanide'&&any(d$asset=='EMU'&d$date<'2026-04-01'))div(class='notice','CDPHE reports that Q1 2026 EMU hydrogen cyanide likely overestimates ambient concentrations by 24–44%. Values are retained as reported; see the Q1 methods note below.')})
 output$mobile_export <- downloadHandler(function()paste0("CDPHE_mobile_",input$mobile_date,".csv"),function(file)write.csv(mobile_day(),file,row.names=FALSE,na=""))
 tox_base <- reactive({req(input$tox_site,input$tox_family);stationary_data[stationary_data$site==input$tox_site & stationary_data$family==input$tox_family,,drop=FALSE]})
 observeEvent(list(input$tox_site,input$tox_family),{
  params<-sort(unique(tox_base()$parameter_name))
  chosen<-if("Benzene" %in% params)"Benzene" else params[1]
  updateSelectInput(session,"tox_parameter",choices=params,selected=chosen)
 })
 tox_selected <- reactive({req(input$tox_parameter);d<-tox_base();d[d$parameter_name==input$tox_parameter,,drop=FALSE]})
 output$tox_plot <- renderPlot({
  d<-tox_selected();validate(need(nrow(d)>0 && any(is.finite(d$parameter_value)),"No numeric observations for this parameter."))
  validate(need(length(unique(d$unit_name))==1,"Select records with a single unit before plotting."))
  par(mar=c(4,4.7,1,1),las=1)
  plot(as.Date(d$datetime),d$parameter_value,pch=16,col="#087f78",ylab=unique(d$unit_name),xlab="Source sampling date",bty="l")
 })
 output$tox_coverage <- renderText(paste(nrow(tox_selected()),"source results; plotted values may have qualifiers. Read the table before interpretation."))
 output$tox_table <- renderTable(tox_selected()[,c("datetime","duration","parameter_value","unit_name","qc_code","qualifier_codes","dl")],digits=4)
 output$tox_flags <- renderTable(unique(cdphe_flags[cdphe_flags$context=="Stationary",c("flag","description","type")]))
 output$tox_export <- downloadHandler(function()"CDPHE_stationary_selection.csv",function(file)write.csv(tox_selected(),file,row.names=FALSE,na=""))
 output$catalog_links <- renderUI({
  d<-cdphe_catalog
  if(!is.null(input$catalog_category) && input$catalog_category!="All")d<-d[d$category==input$catalog_category,]
  if(!is.null(input$catalog_search) && nzchar(input$catalog_search)) d<-d[grepl(tolower(input$catalog_search),tolower(paste(d$label,d$url)),fixed=TRUE),]
  tags$ul(lapply(seq_len(nrow(d)),function(i)tags$li(tags$a(href=d$url[i],d$label[i]),paste0(" — ",d$category[i]," · ",d$availability[i]))))
 })
}
