# A network update must settle before its dependent server-side selectize choice.
set_comparison_site<-function(input,session,side,id){
 d<-series_catalog[match(id,series_catalog$id),];key<-paste0('cmp_',side)
 session$userData[[paste0(key,'_pending')]]<-id
 updateSelectInput(session,paste0('cmp_net_',side),selected=d$network)
 updateSelectInput(session,paste0('cmp_poll_',side),selected=paste(d$pollutant,d$unit,sep=' | '))
 updateSelectizeInput(session,key,choices=series_choices(series_catalog[series_catalog$network==d$network&series_catalog$pollutant==d$pollutant&series_catalog$unit==d$unit,]),selected=id,server=FALSE)
}
compare_ui<-card(h3('Compare sites across networks'),
 p('Choose a network, pollutant and site for each side of the comparison, then select your dates. To find a shared date range, select Use overlapping dates. Select Latest common 7 days to open the latest shared week. You can compare the same pollutant or explore whether different pollutants change together; different pollutants or units are shown on separate scales with an explanation. For a moving sensor, choose Mobile comparisons above. Love My Air is included as PM2.5 AQI, with its original units.'),
 fluidRow(column(6,selectInput('cmp_net_a','First network',unique(series_catalog$network),'CCND'),selectInput('cmp_poll_a','First pollutant and units',NULL),selectizeInput('cmp_a','First site',NULL)),
 column(6,selectInput('cmp_net_b','Second network',unique(series_catalog$network),'CCND'),selectInput('cmp_poll_b','Second pollutant and units',NULL),selectizeInput('cmp_b','Second site',NULL))),
 fluidRow(column(6,dateRangeInput('cmp_dates','Custom comparison dates',start='2026-01-01',end='2026-03-31')),
 column(6,selectInput('cmp_interval','Time matching',c('Hourly UTC labels (hourly series only)'='hourly','Daily reporting dates'='daily')))),
 actionButton('cmp_suncor','CCND ↔ Suncor H₂S'), ' ',actionButton('cmp_overlap','Use overlapping dates'), ' ',actionButton('cmp_week','Latest common 7 days'),
 p('The CCND–Suncor shortcut selects CM2 and the H₂S path with the most paired first-quarter dates, not the highest correlation.'),textOutput('cmp_coverage'),tableOutput('cmp_inventory'),
 leafletOutput('cmp_map',height='260px'),
 div(class='notice','Daily matching uses source reporting dates. CCND daily values are means; fenceline values are medians of detected one-hour products. Censored readings are not zero and detection-only statistics are biased toward detections. Provider clocks and averaging windows differ. Correlation is exploratory, not source attribution or evidence of health safety.'),
 uiOutput('cmp_warning'),textOutput('cmp_status'),p('Daily matching is automatic when either series is daily. Correlations require at least 24 hourly pairs or seven daily pairs and nonconstant values. A short, autocorrelated record does not establish general relationships or statistical significance.'),plotOutput('cmp_series',height='420px'),tableOutput('cmp_metrics'),
 fluidRow(column(6,plotOutput('cmp_scatter',height='260px')),column(6,conditionalPanel("output.cmp_compatible == 'yes'",plotOutput('cmp_residual',height='260px')),conditionalPanel("output.cmp_compatible == 'no'",h4('How to read this comparison'),p('Use the scatter plot and correlation to explore timing and co-variation. Each time-series panel has its own units and scale. A concentration difference is only meaningful for the same pollutant and units. Similar patterns do not identify a source.')))),
 h3('Nearest compatible sites'),p('Use this table to find nearby monitors measuring the same pollutant in the same units. Choose one in the site controls above to compare its readings.'),p('Distances use monitor or instrument coordinates. Optical paths cover an area; their instrument-to-station distance is only an approximation.'),tableOutput('cmp_nearby'),
 downloadButton('cmp_export','Download matched measurements'))
register_compare<-function(input,output,session){
 for(side in c('a','b'))local({s<-side
  observeEvent(input[[paste0('cmp_net_',s)]],{
   d<-series_catalog[series_catalog$network==input[[paste0('cmp_net_',s)]],]
   choices<-unique(paste(d$pollutant,d$unit,sep=' | '));old<-isolate(input[[paste0('cmp_poll_',s)]])
   pending<-session$userData[[paste0('cmp_',s,'_pending')]];p<-d[d$id%in%pending,]
   choice<-if(nrow(p))paste(p$pollutant[1],p$unit[1],sep=' | ') else if(length(old)&&old%in%choices)old else if('Hydrogen sulfide | ppb'%in%choices)'Hydrogen sulfide | ppb' else choices[1]
   updateSelectInput(session,paste0('cmp_poll_',s),choices=choices,selected=choice)
  })
  observeEvent(list(input[[paste0('cmp_net_',s)]],input[[paste0('cmp_poll_',s)]]),{
   req(input[[paste0('cmp_poll_',s)]])
   d<-series_catalog[series_catalog$network==input[[paste0('cmp_net_',s)]]&paste(series_catalog$pollutant,series_catalog$unit,sep=' | ')==input[[paste0('cmp_poll_',s)]],];req(nrow(d)>0)
   old<-isolate(input[[paste0('cmp_',s)]]);default<-if(s=='a')'CM2' else 'CM6'
   preferred<-d$id[d$station==default]
   if(input[[paste0('cmp_net_',s)]]=='Love My Air')preferred<-d$id[d$station==if(s=='a')'Bruce Randolph M&H' else 'Swansea Elementary']
   pending_key<-paste0('cmp_',s,'_pending');pending<-session$userData[[pending_key]]
   choice<-if(length(pending)&&pending%in%d$id)pending else if(length(old)&&old%in%d$id)old else if(length(preferred))preferred[1] else d$id[1]
   if(length(pending)&&pending%in%d$id)session$userData[[pending_key]]<-NULL
   updateSelectizeInput(session,paste0('cmp_',s),choices=setNames(d$id,d$station),selected=choice,server=FALSE)
  })
 })
 meta<-reactive({req(input$cmp_a %in% series_catalog$id,input$cmp_b %in% series_catalog$id);series_catalog[match(c(input$cmp_a,input$cmp_b),series_catalog$id),]})
 observeEvent(list(input$cmp_a,input$cmp_b),{d<-meta();if(any(d$interval=='daily'))updateSelectInput(session,'cmp_interval',selected='daily')})
 observeEvent(input$cmp_suncor,{
  a<-series_catalog[series_catalog$network=='CCND'&series_catalog$station=='CM2'&series_catalog$pollutant=='Hydrogen sulfide',]
  b<-series_catalog[series_catalog$network=='Suncor fenceline'&series_catalog$pollutant=='Hydrogen sulfide',];counts<-vapply(b$id,function(id)nrow(match_series(a$id,id,TRUE,'2026-01-01','2026-03-31')$data),integer(1));b<-b[which.max(counts),]
  set_comparison_site(input,session,'a',a$id);set_comparison_site(input,session,'b',b$id)
  updateSelectInput(session,'cmp_interval',selected='daily');updateDateRangeInput(session,'cmp_dates',start='2026-01-01',end='2026-03-31')
 })
 compatible<-reactive({d<-meta();d$pollutant[1]==d$pollutant[2] && d$unit[1]==d$unit[2]})
 output$cmp_compatible<-renderText(if(compatible())'yes' else 'no');outputOptions(output,'cmp_compatible',suspendWhenHidden=FALSE)
 output$cmp_warning<-renderUI({m<-matched();if(!compatible())div(class='notice',strong('Different pollutants / units — exploratory comparison'),p(m$warning))})
 effective_daily<-reactive({input$cmp_interval=='daily'||any(meta()$interval=='daily')})
 matched<-reactive({req(length(input$cmp_dates)==2,input$cmp_interval);meta();match_series(input$cmp_a,input$cmp_b,effective_daily(),input$cmp_dates[1],input$cmp_dates[2])})
 set_overlap<-function(week=FALSE){d<-meta();start<-max(as.Date(d$first));end<-min(as.Date(d$last));if(start<=end){if(week)start<-max(start,end-6);updateDateRangeInput(session,'cmp_dates',start=start,end=end)}else showNotification('These archives have no overlapping dates.',type='warning')}
 observeEvent(input$cmp_overlap,set_overlap());observeEvent(input$cmp_week,set_overlap(TRUE))
 output$cmp_inventory<-renderTable({d<-meta();d[c('network','station','pollutant','unit','interval','first','last','valid','method')]},digits=0)
 output$cmp_coverage<-renderText({d<-meta();paste('Site separation:',round(haversine_km(d$lat[1],d$lon[1],d$lat[2],d$lon[2]),2),'km. Coverage below describes the loaded archives, not necessarily current monitoring.')})
 output$cmp_map<-renderLeaflet({d<-meta();leaflet()|>addTiles(urlTemplate='https://tile.openstreetmap.org/{z}/{x}/{y}.png',attribution='© OpenStreetMap contributors')|>fitBounds(min(d$lon)-.01,min(d$lat)-.01,max(d$lon)+.01,max(d$lat)+.01)|>addCircleMarkers(lng=d$lon,lat=d$lat,color=c('#087f78','#ba6c22'),radius=8,label=paste(c('First:','Second:'),d$station))})
 output$cmp_status<-renderText({m<-matched();if(!nrow(m$data))m$reason else paste(nrow(m$data),'finite matched',if(effective_daily())'reporting dates.' else 'UTC hourly labels.',if(effective_daily())paste(sum(m$data$censored_a+m$data$censored_b),'censored source readings excluded from detection-only daily summaries.') else '')})
 plotdata<-reactive({m<-matched();validate(need(nrow(m$data)>0,m$reason));m$data})
 output$cmp_series<-renderPlot({
  d<-plotdata();m<-meta();t<-if(effective_daily())as.Date(d$time) else as.POSIXct(d$time,tz='UTC');xlabel<-if(effective_daily())'Source reporting date' else 'UTC';colors<-c('#087f78','#ba6c22');size<-if(effective_daily())1.2 else .85
  if(compatible()){
   par(mar=c(4,4.5,2,1));plot(t,d$value_a,type='o',pch=16,cex=size,lwd=1.6,col=colors[1],ylim=range(c(d$value_a,d$value_b)),xlab=xlabel,ylab=paste(m$pollutant[1],m$unit[1]),bty='l');lines(t,d$value_b,type='o',pch=17,cex=size,lwd=1.6,col=colors[2]);legend('topright',paste(m$network,m$station),pch=c(16,17),lty=1,col=colors,bty='n')
  }else{
   par(mfrow=c(2,1),mar=c(4.5,4.5,2,1));for(i in 1:2)plot(t,d[[c('value_a','value_b')[i]]],type='o',pch=c(16,17)[i],cex=size,lwd=1.6,col=colors[i],xlab=if(i==2)xlabel else '',ylab=m$unit[i],main=paste(m$network[i],m$station[i],m$pollutant[i],sep=' · '),bty='l')
  }
 })
 output$cmp_metrics<-renderTable({d<-matched()$data;if(!nrow(d))return(data.frame(Status=matched()$reason));minimum<-if(effective_daily())7L else 24L;m<-meta();out<-data.frame(Pairs=nrow(d),Pearson=safe_correlation(d$value_a,d$value_b,minimum=minimum),Spearman=safe_correlation(d$value_a,d$value_b,'spearman',minimum),First_mean=mean(d$value_a),First_unit=m$unit[1],Second_mean=mean(d$value_b),Second_unit=m$unit[2]);if(compatible())out$Mean_first_minus_second<-mean(d$value_a-d$value_b);out},digits=3,na='Insufficient / constant')
 output$cmp_scatter<-renderPlot({d<-plotdata();m<-meta();validate(need(nrow(d)>1,'Need at least two pairs.'));par(mar=c(5,5,1,1));plot(d$value_a,d$value_b,pch=16,cex=1.05,col=adjustcolor('#005A70',.8),xlab=paste(m$station[1],m$pollutant[1],paste0('(',m$unit[1],')')),ylab=paste(m$station[2],m$pollutant[2],paste0('(',m$unit[2],')')),bty='l');if(compatible())abline(0,1,lty=2,col='gray')})
 output$cmp_residual<-renderPlot({req(compatible());d<-plotdata();t<-if(effective_daily())as.Date(d$time) else as.POSIXct(d$time,tz='UTC');par(mar=c(4.5,4.5,1,1));plot(t,d$value_a-d$value_b,type='o',pch=16,cex=if(effective_daily())1.2 else .85,lwd=1.6,xlab=if(effective_daily())'Source reporting date' else 'UTC',ylab=paste('First - second',meta()$unit[1]),col='#087f78',bty='l');abline(h=0,lty=2,col='gray')})
 output$cmp_nearby<-renderTable({a<-meta()[1,];d<-series_catalog[series_catalog$pollutant==a$pollutant&series_catalog$unit==a$unit&series_catalog$id!=a$id,];d$km<-haversine_km(a$lat,a$lon,d$lat,d$lon);head(d[order(d$km),c('network','station','km','first','last','interval')],12)},digits=2)
 output$cmp_export<-downloadHandler(function()'matched_network_measurements.csv',function(file){d<-matched()$data;if(nrow(d)){d$first_id<-input$cmp_a;d$second_id<-input$cmp_b;d$first_pollutant<-meta()$pollutant[1];d$first_unit<-meta()$unit[1];d$second_pollutant<-meta()$pollutant[2];d$second_unit<-meta()$unit[2];d$same_pollutant_and_unit<-compatible();d$interpretation_warning<-matched()$warning;d$matching<-if(effective_daily())'daily' else 'hourly'};write.csv(d,file,row.names=FALSE,na='')})
}
