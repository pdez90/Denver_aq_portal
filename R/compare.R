compare_ui<-card(h3('Compare sites across networks'),
 p('Choose any two fixed-site series. Matching pollutant, units, dates and averaging intervals are checked before calculating correlations. Mobile routes are explored on the map; a moving sensor is not treated as a fixed monitoring station.'),
 fluidRow(column(6,selectInput('cmp_net_a','First network',unique(series_catalog$network),'CCND'),selectizeInput('cmp_a','First site / measure',NULL)),
 column(6,selectInput('cmp_net_b','Second network',unique(series_catalog$network),'CCND'),selectizeInput('cmp_b','Second site / measure',NULL))),
 fluidRow(column(6,dateRangeInput('cmp_dates','Custom comparison dates',start='2026-01-01',end='2026-03-31')),
 column(6,selectInput('cmp_interval','Time matching',c('Hourly UTC labels (hourly series only)'='hourly','Daily reporting dates'='daily')))),
 actionButton('cmp_overlap','Use overlapping dates'), ' ',actionButton('cmp_week','Latest common 7 days'),
 textOutput('cmp_coverage'),tableOutput('cmp_inventory'),
 leafletOutput('cmp_map',height='260px'),
 div(class='notice','Daily matching uses source reporting dates. CCND daily values are means; fenceline values are medians of detected one-hour products. Censored readings are not zero and detection-only statistics are biased toward detections. Provider clocks and averaging windows differ. Correlation is exploratory, not source attribution or evidence of health safety.'),
 textOutput('cmp_status'),p('Correlations require at least 24 hourly pairs or seven daily pairs and nonconstant values. A short, autocorrelated record does not establish general relationships or statistical significance.'),plotOutput('cmp_series',height='280px'),tableOutput('cmp_metrics'),
 fluidRow(column(6,plotOutput('cmp_scatter',height='260px')),column(6,plotOutput('cmp_residual',height='260px'))),
 h3('Nearest compatible sites'),p('Distances use monitor or instrument coordinates. Optical paths cover an area; their instrument-to-station distance is only an approximation.'),tableOutput('cmp_nearby'),
 downloadButton('cmp_export','Download matched measurements'))
register_compare<-function(input,output,session){
 for(side in c('a','b'))local({s<-side
  observeEvent(input[[paste0('cmp_net_',s)]],{
   d<-series_catalog[series_catalog$network==input[[paste0('cmp_net_',s)]],]
   old<-isolate(input[[paste0('cmp_',s)]]);default<-if(s=='a')'CM2' else 'CM6'
   preferred<-d$id[d$station==default & d$pollutant=='Hydrogen sulfide']
   if(input[[paste0('cmp_net_',s)]]=='Love My Air')preferred<-d$id[d$station==if(s=='a')'Bruce Randolph M&H' else 'Swansea Elementary']
   choice<-if(length(old)&&old %in% d$id)old else if(length(preferred))preferred[1] else d$id[1]
   updateSelectizeInput(session,paste0('cmp_',s),choices=series_choices(d),selected=choice,server=TRUE)
  },ignoreNULL=TRUE)
 })
 meta<-reactive({req(input$cmp_a %in% series_catalog$id,input$cmp_b %in% series_catalog$id);series_catalog[match(c(input$cmp_a,input$cmp_b),series_catalog$id),]})
 matched<-reactive({req(length(input$cmp_dates)==2,input$cmp_interval);meta();match_series(input$cmp_a,input$cmp_b,input$cmp_interval=='daily',input$cmp_dates[1],input$cmp_dates[2])})
 set_overlap<-function(week=FALSE){d<-meta();start<-max(as.Date(d$first));end<-min(as.Date(d$last));if(start<=end){if(week)start<-max(start,end-6);updateDateRangeInput(session,'cmp_dates',start=start,end=end)}else showNotification('These archives have no overlapping dates.',type='warning')}
 observeEvent(input$cmp_overlap,set_overlap());observeEvent(input$cmp_week,set_overlap(TRUE))
 output$cmp_inventory<-renderTable({d<-meta();d[c('network','station','pollutant','unit','interval','first','last','valid','method')]},digits=0)
 output$cmp_coverage<-renderText({d<-meta();paste('Site separation:',round(haversine_km(d$lat[1],d$lon[1],d$lat[2],d$lon[2]),2),'km. Coverage below describes the loaded archives, not necessarily current monitoring.')})
 output$cmp_map<-renderLeaflet({d<-meta();leaflet()|>addTiles(urlTemplate='https://tile.openstreetmap.org/{z}/{x}/{y}.png',attribution='© OpenStreetMap contributors')|>fitBounds(min(d$lon)-.01,min(d$lat)-.01,max(d$lon)+.01,max(d$lat)+.01)|>addCircleMarkers(lng=d$lon,lat=d$lat,color=c('#087f78','#ba6c22'),radius=8,label=paste(c('First:','Second:'),d$station))})
 output$cmp_status<-renderText({m<-matched();if(!nrow(m$data))m$reason else paste(nrow(m$data),'finite matched',if(input$cmp_interval=='daily')'reporting dates.' else 'UTC hourly labels.',if(input$cmp_interval=='daily')paste(sum(m$data$censored_a+m$data$censored_b),'censored source readings excluded from detection-only daily summaries.') else '')})
 plotdata<-reactive({m<-matched();validate(need(nrow(m$data)>0,m$reason));m$data})
 output$cmp_series<-renderPlot({d<-plotdata();t<-if(input$cmp_interval=='daily')as.Date(d$time) else as.POSIXct(d$time,tz='UTC');par(mar=c(4,4.5,1,1));plot(t,d$value_a,type='o',pch=16,cex=.35,col='#087f78',ylim=range(c(d$value_a,d$value_b)),xlab=if(input$cmp_interval=='daily')'Source reporting date' else 'UTC',ylab=paste(meta()$pollutant[1],meta()$unit[1]),bty='l');lines(t,d$value_b,type='o',pch=16,cex=.35,col='#ba6c22');legend('topright',c('First site','Second site'),lty=1,col=c('#087f78','#ba6c22'),bty='n')})
 output$cmp_metrics<-renderTable({d<-matched()$data;if(!nrow(d))return(data.frame(Status=matched()$reason));minimum<-if(input$cmp_interval=='daily')7L else 24L;data.frame(Pairs=nrow(d),Pearson=safe_correlation(d$value_a,d$value_b,minimum=minimum),Spearman=safe_correlation(d$value_a,d$value_b,'spearman',minimum),Mean_first=mean(d$value_a),Mean_second=mean(d$value_b),Mean_first_minus_second=mean(d$value_a-d$value_b))},digits=3,na='Insufficient / constant')
 output$cmp_scatter<-renderPlot({d<-plotdata();validate(need(nrow(d)>1,'Need at least two pairs.'));par(mar=c(4.5,4.5,1,1));plot(d$value_a,d$value_b,pch=16,col=adjustcolor('#087f78',.6),xlab='First site',ylab='Second site',bty='l');abline(0,1,lty=2,col='gray')})
 output$cmp_residual<-renderPlot({d<-plotdata();t<-if(input$cmp_interval=='daily')as.Date(d$time) else as.POSIXct(d$time,tz='UTC');par(mar=c(4.5,4.5,1,1));plot(t,d$value_a-d$value_b,type='o',pch=16,cex=.35,xlab=if(input$cmp_interval=='daily')'Source reporting date' else 'UTC',ylab=paste('First - second',meta()$unit[1]),col='#087f78',bty='l');abline(h=0,lty=2,col='gray')})
 output$cmp_nearby<-renderTable({a<-meta()[1,];d<-series_catalog[series_catalog$pollutant==a$pollutant&series_catalog$unit==a$unit&series_catalog$id!=a$id,];d$km<-haversine_km(a$lat,a$lon,d$lat,d$lon);head(d[order(d$km),c('network','station','km','first','last','interval')],12)},digits=2)
 output$cmp_export<-downloadHandler(function()'matched_network_measurements.csv',function(file){d<-matched()$data;if(nrow(d)){d$first_id<-input$cmp_a;d$second_id<-input$cmp_b;d$pollutant<-meta()$pollutant[1];d$unit<-meta()$unit[1];d$matching<-input$cmp_interval};write.csv(d,file,row.names=FALSE,na='')})
}
