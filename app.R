library(shiny)
library(leaflet)
source("R/analysis.R", local = TRUE)
read_data <- function(name) read.csv(file.path("data",paste0(name,".csv")), stringsAsFactors=FALSE,na.strings=c("","NA"))
school <- read_data("schools")
county <- read_data("county")
smoke <- read_data("smoke")
benz <- read_data("benzene")
stack <- read_data("stack")
tags_df <- read_data("tags")
src <- read_data("sources")
net <- list(h2s=read_data("h2s"),pm=read_data("pm"))
sites <- names(net$h2s)[-1]
bad <- subset(school,status!="usable")
stopifnot(nrow(school)>0, all(is.na(bad$AQI)), !anyDuplicated(county$date),
          nrow(stack)==744,all(sapply(net,nrow)==2159),nrow(benz)>0)
metric <- function(n,txt) div(class="metric",strong(n),span(txt))
card <- function(...) div(class="cardbox",...)
ui <- fluidPage(
 title = "Denver Air Quality Observatory | Priyanka",
 tags$head(tags$style(HTML("
 body{background:#f4f5ef;color:#153846;font:16px/1.55 system-ui,sans-serif}
 .container-fluid{max-width:1170px;padding:20px} .hero{background:#103c46;color:white;padding:26px 30px;border-radius:15px;margin-bottom:18px}
 h1{font-weight:650;letter-spacing:-1px;margin:8px 0 12px} h3{font-weight:650;font-size:21px}
 .labeltop{color:#a2e4cc;letter-spacing:2px;font-size:12px;font-weight:700}
 .cardbox,.metric{background:white;border-radius:12px;padding:18px 22px;margin:16px 0;overflow:auto;border:1px solid #dce6e1}
 .cardbox h3{margin-top:0}.metrics{display:grid;grid-template-columns:repeat(auto-fit,minmax(145px,1fr));gap:12px}
 .metric strong{display:block;color:#086c61;font-size:32px}.metric span{font-size:14px}
 a{color:#00675e}.nav-tabs>li.active>a{font-weight:bold;color:#103c46}
 .table{font-size:14px} .table th{white-space:nowrap}.btn{border-radius:7px}
 .notice{padding:12px 16px;background:#fff0d5;border-left:4px solid #ba6c22}
 "))),
 div(class="hero",div(class="labeltop","DENVER AIR QUALITY OBSERVATORY  /  RESEARCH PROTOTYPE"),h1("Air quality across Denver"),
 p(style="color:#a2e4cc", "Created and maintained by Priyanka • Independent research resource"),
 "Historical snapshots from Denver and nearby Commerce City. Each view covers a different period. For current conditions, see ",
 tags$a(href="https://www.airnow.gov/",style="color:#a2e4cc", "AirNow"),"."),
 tabsetPanel(id="view",
 tabPanel("Monitor map",
 div(class="metrics",metric(nrow(school),"Love My Air PM₂.₅ sites"),metric(nrow(bad),"Flagged at capture"),
 metric(length(sites),"CCND stations"),metric(sum(!is.na(stack$SO2_lb)),"H-25 hours with data")),
 card(h3("Denver monitoring network"),
 p("Love My Air snapshot captured December 30, 2026, 18:22 UTC. Colors describe screening at capture, not current air quality."),
 leafletOutput("monitor_map", height="420px"),
 p("Select a marker for its timestamp and screening result. The source partner roster also includes Fort Collins High School outside this Denver view; zoom out to see it. No neighborhood exposure estimates are interpolated between sites.")),
 card(h3("Which monitors need attention?"),
 p("Love My Air • ",substr(src$retrieved_utc[1],1,16)," UTC • Denver partner feed"),
 div(class="notice","Network staff should confirm current status, then check power, telemetry and planned maintenance. Flagged AQI values are hidden. A data gap tells us nothing about air quality."),
 checkboxInput("all","Include records that passed screening",FALSE),tableOutput("issues")),
 card(h3("Where should analysts look next?"),p("Use Neighborhoods to identify large site differences. Check instrument logs, nearby monitors and wind before requesting a field visit. Compare the timing with facility records only after confirming both clocks and averaging windows."))),
 tabPanel("Neighborhoods",card(h3("Commerce City and North Denver • January–March 2026"),
 fluidRow(column(4,selectInput("gas","Measure",c("Hydrogen sulfide (ppb)"="h2s","PM₂.₅ (µg/m³)"="pm"))),
 column(4,selectInput("site","Station",sites,"CM2")),column(4,selectInput("month","Month",c(January="01",February="02",March="03")))),
 p("Teal shows the selected station. Gray shows the median of at least three other stations at the same timestamp."),
 plotOutput("trend",height="290px"),textOutput("coverage"),
 h3("Largest positive differences to review"),tableOutput("events"),downloadButton("comparison_export", "Download station comparison"),
 p("H₂S uses one rolling one-hour reading on the hour. PM₂.₅ uses hourly blocks. Differences are screening signals. Station siting and instrument response can affect them. Times follow local MST/MDT."))),
 tabPanel("Facility",card(h3("Suncor • January 2026"),p("H-25 stack SO₂ mass in pounds per hour-long interval, as recorded. The source time zone and interval convention are unverified; this view preserves the source clock labels. These values cannot establish neighborhood concentrations or permit violations."),
 plotOutput("facility",height="265px"),h3("Largest hourly masses"),tableOutput("peaks"),
 h3("CEMS inventory across both exports"),p("The file names reflect February delivery of January data. Only H-25 hourly SO₂ is plotted."),tableOutput("inventory"))),
 tabPanel("Air toxics",card(h3("CDPHE • Commerce City • 2025"),p("Benzene samples from the Adams County station. Check the source qualifiers and detection limits before interpreting values. Blanks remain missing."),tableOutput("voc"))),
 tabPanel("Smoke and AQI",card(h3("Did overhead smoke coincide with PM₂.₅ driving the AQI?"),
 p("NOAA HMS smoke polygons at Denver CAMP, August 4–10, 2025. EPA reports the pollutant defining the Denver County daily AQI. These dates are matched by calendar label only."),
 tableOutput("hms"),p("Smoke aloft may never reach the ground. Review surface PM₂.₅ and weather before attributing an episode to smoke."),
 h3("Denver County daily AQI"),selectInput("yr","Year",2025:2023),plotOutput("annual",height="250px"),tableOutput("drivers"))),
 tabPanel("Data and methods",card(h3("Download the evidence"),
 p("Sole contributor: Priyanka. This is an independent research prototype, not an official City of Denver service. No live feed or automated refresh is enabled."),
 tags$a(href="https://github.com/pdez90/Denver_aq_portal", "Source code and reproducible pipeline"),
 selectInput("dataset","Table",c("schools","county","smoke","benzene","h2s","pm","stack","tags","sources")),
 downloadButton("export","Download CSV"),h3("Source records"),
 p("The sources table contains retrieval times, original URLs and SHA-256 checksums. Historical exports may be revised."),
 tags$ul(lapply(seq_len(nrow(src)),function(i) tags$li(tags$a(href=src$url[i],src$file[i])))),
 p("Love My Air screening excludes offline, maintenance, stale, faulted, negative or missing AQI and updates outside the preceding three hours at capture. The three-hour window is a prototype choice. CCND missing or nonnumeric readings are omitted. H-25 retains Good records without substitution. The dashboard issues no health alerts.")))
 ))
server <- function(input,output,session){
 output$monitor_map <- renderLeaflet({
  d <- school[is.finite(school$lat) & is.finite(school$lon), ]
  popup <- paste0("<strong>", htmltools::htmlEscape(d$site), "</strong><br>",
    "Updated: ", htmltools::htmlEscape(d$updated_utc), "<br>",
    "Screening: ", htmltools::htmlEscape(d$status), "<br>",
    "Snapshot AQI: ", ifelse(is.na(d$AQI), "Withheld", d$AQI))
  leaflet(d) |>
   addTiles(urlTemplate="https://tile.openstreetmap.org/{z}/{x}/{y}.png") |>
   setView(lng=-104.98, lat=39.75, zoom=11) |>
   addCircleMarkers(lng=~lon, lat=~lat, radius=7, stroke=TRUE, weight=1,
     color="#ffffff", fillColor=ifelse(d$status=="usable", "#087f78", "#b56828"),
     fillOpacity=0.85, popup=popup, label=~site) |>
   addLegend(position="bottomright", colors=c("#087f78", "#b56828"),
     labels=c("Passed at capture", "Flagged at capture"), title="Snapshot screening")
 })
 output$issues <- renderTable({d<-if(isTRUE(input$all)) school else bad
 d[order(d$updated_utc),c("site","updated_utc","status","AQI")]},digits=0)
 series <- reactive({
  req(input$gas %in% names(net), input$site %in% sites, input$month)
  compare_station(net[[input$gas]], input$site, input$month)
 })
 chart<-function(t,y,label,peer=NULL,tz="UTC"){
  validate(need(any(is.finite(c(y,peer))), "No usable observations for this selection."))
  par(mar=c(4,4.7,1,1),las=1,fg="#52636b")
  x<-as.POSIXct(t,tz=tz)
  plot(x,y,type="n",ylim=range(c(y,peer),finite=TRUE),xlab="",ylab=label,bty="l")
  grid(nx=NA,col="#e4e9e6")
  if(!is.null(peer))lines(x,peer,col="#919eaa",lwd=1.6)
  lines(x,y,col="#00796c",lwd=1.5)
 }
 output$trend<-renderPlot({d<-series();chart(d$time,d$station,if(input$gas=="pm") "PM2.5 (ug/m3)" else "H2S (ppb)",d$peers,tz="America/Denver")})
 output$coverage<-renderText({d<-series();paste(sum(is.finite(d$difference)),"of",nrow(d),"hours available for comparison")})
 output$events<-renderTable({d<-subset(series(),is.finite(difference)&difference>0);head(d[order(-d$difference),],8)})
 output$facility<-renderPlot(chart(stack$source_time,stack$SO2_lb,"SO2 (lb)"))
 output$peaks<-renderTable(head(stack[order(-stack$SO2_lb,na.last=NA),],5))
 output$inventory<-renderTable(tags_df)
 output$voc<-renderTable(benz,digits=4)
 output$hms<-renderTable(smoke,digits=0)
 year_data<-reactive(county[substr(county$date,1,4)==input$yr,])
 output$annual<-renderPlot({d<-year_data();chart(d$date,d$AQI,"Daily AQI")})
 output$drivers<-renderTable({d<-year_data();as.data.frame(table(Pollutant=d$driver),responseName="Days")})
 output$comparison_export <- downloadHandler(
  function() paste0("CCND_", input$gas, "_", input$site, "_2026-", input$month, ".csv"),
  function(file) write.csv(series(), file, row.names=FALSE, na=""))
 output$export<-downloadHandler(function()paste0(input$dataset,".csv"),function(file){
  stopifnot(input$dataset %in% c("schools","county","smoke","benzene","h2s","pm","stack","tags","sources"))
  file.copy(file.path("data",paste0(input$dataset,".csv")),file)
 })
}
shinyApp(ui,server)
