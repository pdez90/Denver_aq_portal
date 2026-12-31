wind_data<-readRDS('data/wind.rds')
wind_stations<-unique(wind_data[c('station','lat','lon')])
# Nearest report in UTC; no interpolation and no averaging circular angles.
match_event_wind<-function(d,w,tolerance_minutes=30){
 d$wind_time<-rep(NA_character_,nrow(d));d$wind_speed_ms<-d$wind_direction<-d$wind_offset_minutes<-rep(NA_real_,nrow(d))
 if(!nrow(d)||!nrow(w))return(d)
 w<-w[order(w$time_utc),];x<-as.numeric(as.POSIXct(d$time,tz='UTC'));t<-as.numeric(as.POSIXct(w$time_utc,tz='UTC'));left<-findInterval(x,t);a<-pmax(1,pmin(length(t),left));b<-pmax(1,pmin(length(t),left+1));j<-ifelse(abs(x-t[a])<=abs(x-t[b]),a,b);ok<-is.finite(x)&abs(x-t[j])<=tolerance_minutes*60
 d$wind_time[ok]<-w$time_utc[j[ok]];d$wind_speed_ms[ok]<-w$speed_ms[j[ok]];d$wind_direction[ok]<-w$direction[j[ok]];d$wind_offset_minutes[ok]<-(t[j[ok]]-x[ok])/60;d
}
pattern_groups<-function(d,group,levels,minimum=5L){
 do.call(rbind,lapply(levels,function(g){x<-d[group==g&!is.na(group),,drop=FALSE];n<-sum(!is.na(x$flagged));h<-sum(x$flagged,na.rm=TRUE);data.frame(period=g,assessed=n,high=h,unassessed=sum(is.na(x$flagged)),high_percent=if(n>=minimum)100*h/n else NA_real_)}))
}
wind_bins<-function(d,minimum=5L,calm=.5){
 names<-c('N','NNE','NE','ENE','E','ESE','SE','SSE','S','SSW','SW','WSW','W','WNW','NW','NNW')
 ok<-!is.na(d$flagged)&is.finite(d$wind_speed_ms)&d$wind_speed_ms>=calm&is.finite(d$wind_direction)
 x<-d[ok,];sector<-floor(((x$wind_direction+11.25)%%360)/22.5)+1L
 speed<-cut(x$wind_speed_ms,c(calm,2,4,6,Inf),right=FALSE,labels=c('0.5–<2','2–<4','4–<6','≥6'))
 sectors<-do.call(rbind,lapply(1:16,function(i){z<-x[sector==i,];n<-nrow(z);data.frame(direction=names[i],degrees=(i-1)*22.5,n=n,high=sum(z$flagged),high_percent=if(n>=minimum)100*mean(z$flagged) else NA_real_,mean_value=if(n>=minimum)mean(z$value) else NA_real_,wind_percent=if(nrow(x))100*n/nrow(x) else NA_real_)}))
 cells<-do.call(rbind,lapply(1:16,function(i)do.call(rbind,lapply(levels(speed),function(s){z<-x[sector==i&speed==s,];n<-nrow(z);data.frame(direction=names[i],speed=s,n=n,high=sum(z$flagged),high_percent=if(n>=minimum)100*mean(z$flagged) else NA_real_)}))))
 list(sectors=sectors,cells=cells,calm=sum(!is.na(d$flagged)&is.finite(d$wind_speed_ms)&d$wind_speed_ms<calm),directional=nrow(x),unknown_direction=sum(!is.na(d$flagged)&is.finite(d$wind_speed_ms)&d$wind_speed_ms>=calm&!is.finite(d$wind_direction)))
}
plot_pollution_rose<-function(d,column,title,unit){
 v<-d[[column]];maximum<-if(any(is.finite(v)))max(v,na.rm=TRUE) else 1;if(maximum<=0)maximum<-1
 par(mar=c(1,1,3,1));plot(0,0,type='n',xlim=c(-1.35,1.35),ylim=c(-1.35,1.35),asp=1,axes=FALSE,xlab='',ylab='',main=title)
 theta<-seq(0,2*pi,length.out=200);for(r in c(.25,.5,.75,1)){lines(r*sin(theta),r*cos(theta),col='#d3dadd');text(.03,r,sprintf('%.1f',r*maximum),cex=.65,pos=4)}
 for(i in seq_len(nrow(d))){if(!is.finite(v[i]))next;a<-(d$degrees[i]+seq(-10,10,length.out=20))*pi/180;r<-max(0,v[i])/maximum;polygon(c(0,r*sin(a)),c(0,r*cos(a)),col='#005A70',border='white')}
 for(i in c(1,3,5,7,9,11,13,15)){a<-d$degrees[i]*pi/180;text(1.18*sin(a),1.18*cos(a),d$direction[i],cex=.9)};mtext(unit,side=1,line=-.5,cex=.8)
}
event_patterns_ui<-tagList(
 h3('When do high readings occur?'),p('Rates use high readings divided by assessed readings in each time bin. Missing data are excluded, and sparse bins are withheld. A short archive cannot establish a recurring seasonal pattern.'),
 numericInput('pattern_min','Minimum assessed points per bin',5,min=1,max=1000),textOutput('pattern_clock'),
 fluidRow(column(6,plotOutput('pattern_hour',height='260px')),column(6,plotOutput('pattern_weekday',height='260px'))),
 tableOutput('pattern_dates'),downloadButton('pattern_time_export','Download timing counts and rates'),
 h3('Wind conditions during high readings'),
 selectInput('wind_station','Weather station',c('Nearest loaded airport'='nearest','Rocky Mountain Metro (BJC)'='BJC','Denver International (DEN)'='DEN','Centennial (APA)'='APA')),
 textOutput('wind_status'),
 p('Airport winds are off-site context, not winds at the pollution monitor. Match the nearest routine METAR within ±30 minutes of each UTC hourly label. Direction is where wind comes FROM, clockwise from true north. Calm is <0.5 m/s; calm, variable/unknown direction and missing reports are kept out of directional bins. No wind is assigned to a daily summary.'),
 fluidRow(column(6,plotOutput('wind_rose',height='340px')),column(6,plotOutput('wind_frequency',height='340px'))),
 plotOutput('wind_speed_plot',height='320px'),tableOutput('wind_sector_table'),downloadButton('wind_export','Download matched readings and wind'),
 p('The left rose shows the percentage of assessed readings that are high within each direction. The right shows how often each direction was sampled. The speed/direction chart uses the same conditional rate; n is the denominator. Blank bins are sparse, not clean. These are associations, not confirmed plume directions or facility attribution. Adjacent observations are autocorrelated.'),
 tags$a(href='https://mesonet.agron.iastate.edu/request/download.phtml?network=CO_ASOS','Iowa Environmental Mesonet airport archive'))
multi_event_ui<-tagList(h3('Do multiple pollutants rise at the same time?'),
 p('Each pollutant at the selected site is screened against its own preceding baseline. Coincident elevations are candidate multi-pollutant episodes, not proof of a common plume or source. Daily coincidences only mean the same reporting date. Coincidence uses reported clock labels: rolling versus block averaging and instrument inlet delays are not corrected.'),
 selectInput('multi_percentile','Multi-pollutant percentile',c('90th'=.9,'95th'=.95,'99th'=.99),selected=.95),
 fluidRow(column(6,numericInput('multi_baseline','Preceding baseline days',30,min=3,max=365)),column(6,numericInput('multi_minimum','Minimum baseline points',72,min=2,max=8760))),
 p('Uses the selected site, dates and averaging. These settings apply separately from any health-reference or reference-site screen. No mixing of pollutant units and no interpolation.'),
 textOutput('multi_status'),actionButton('multi_compare','Compare this pollutant across sites'),tableOutput('multi_thresholds'),plotOutput('multi_plot',height='310px'),tableOutput('multi_times'),downloadButton('multi_export','Download pollutant flags and thresholds'))
register_event_patterns<-function(input,output,session,result,meta){
 timing<-reactive({d<-result()$data;req(input$pattern_min);validate(need(nrow(d)>0,'No selected records.'));daily<-d$interval[1]=='daily';local<-if(daily)as.POSIXct(paste(d$date,'12:00:00'),tz='UTC') else as.POSIXct(d$time,tz='UTC');tz<-if(daily)'UTC' else 'America/Denver';
  list(hour=if(daily)NULL else pattern_groups(d,format(local,'%H',tz=tz),sprintf('%02d',0:23),input$pattern_min),weekday=pattern_groups(d,format(local,'%u',tz=tz),as.character(1:7),input$pattern_min),dates=pattern_groups(d,d$date,sort(unique(d$date)),input$pattern_min),daily=daily)
 })
 bar_rates<-function(d,labels,xlab){par(mar=c(4,4.3,1,1));barplot(d$high_percent,names.arg=labels,ylim=c(0,100),col='#005A70',border=NA,ylab='High / assessed (%)',xlab=xlab,las=2)}
 output$pattern_clock<-renderText({if(timing()$daily)'Daily series: source reporting date; no hour-of-day inference.' else 'Hourly series: America/Denver civil time, including daylight saving. Repeated fall-back hours count as distinct UTC observations.'})
 output$pattern_hour<-renderPlot({d<-timing();validate(need(!d$daily,'Hour-of-day patterns require hourly data.'));bar_rates(d$hour,d$hour$period,'Local hour')})
 output$pattern_weekday<-renderPlot({d<-timing()$weekday;bar_rates(d,c('Mon','Tue','Wed','Thu','Fri','Sat','Sun'),'Day of week')})
 output$pattern_dates<-renderTable({d<-timing()$dates;head(d[order(-d$high_percent,na.last=TRUE),],20)},digits=1,na='Sparse')
 output$pattern_time_export<-downloadHandler(function()'event_timing.csv',function(file){d<-timing();a<-rbind(if(!is.null(d$hour))cbind(kind='hour',d$hour),cbind(kind='weekday',d$weekday),cbind(kind='date',d$dates));write.csv(a,file,row.names=FALSE,na='')})
 station<-reactive({req(input$wind_station);m<-meta();d<-wind_stations;d$km<-haversine_km(m$lat,m$lon,d$lat,d$lon);if(input$wind_station=='nearest')d[which.min(d$km),] else d[d$station==input$wind_station,]})
 joined<-reactive({d<-result()$data;validate(need(nrow(d)>0,'No selected records.'),need(d$interval[1]=='hourly','Wind roses require hourly data. Daily fenceline/laboratory summaries cannot resolve plume direction; use timestamped source records.'));w<-wind_data[wind_data$station==station()$station,];match_event_wind(d,w)})
 bins<-reactive(wind_bins(joined(),input$pattern_min))
 output$wind_status<-renderText({s<-station();d<-joined();b<-bins();paste(s$station,round(s$km,1),'km from the pollution site;',sum(!is.na(d$wind_time)),'/',nrow(d),'readings matched within 30 minutes;',b$directional,'assessed directional pairs;',b$calm,'calm;',b$unknown_direction,'non-calm with unknown direction. Wind archive:',min(wind_data$time_utc),'to',max(wind_data$time_utc),'UTC.')})
 output$wind_rose<-renderPlot({d<-bins()$sectors;validate(need(any(is.finite(d$high_percent)),'No direction bins meet the minimum count.'));plot_pollution_rose(d,'high_percent','High-reading rate by wind direction','High / assessed (%)')})
 output$wind_frequency<-renderPlot({d<-bins()$sectors;validate(need(any(d$n>0),'No directional wind pairs.'));plot_pollution_rose(d,'wind_percent','How often each direction was sampled','Share of directional pairs (%)')})
 output$wind_speed_plot<-renderPlot({d<-bins()$cells;dirs<-unique(d$direction);speeds<-unique(d$speed);par(mar=c(4,5,2,1));plot(c(.5,16.5),c(.5,4.5),type='n',axes=FALSE,xlab='Wind FROM',ylab='Speed (m/s)',main='High-reading rate by direction and speed');axis(1,at=1:16,labels=dirs,cex.axis=.8);axis(2,at=1:4,labels=speeds,las=1,cex.axis=.8);colors<-colorRampPalette(c('#f0f4f5','#005A70'))(101);for(i in seq_len(nrow(d))){x<-match(d$direction[i],dirs);y<-match(d$speed[i],speeds);v<-d$high_percent[i];rect(x-.49,y-.49,x+.49,y+.49,col=if(is.finite(v))colors[round(v)+1] else '#DDD',border='white');text(x,y,if(is.finite(v))sprintf('%.0f%%\nn=%d',v,d$n[i]) else paste0('—\nn=',d$n[i]),cex=.75,col=if(is.finite(v)&&v>60)'white' else '#153846')}})
 output$wind_sector_table<-renderTable(bins()$sectors,digits=2,na='Sparse')
 output$wind_export<-downloadHandler(function()'event_wind_matches.csv',function(file){d<-joined();d$weather_station<-station()$station;d$weather_distance_km<-station()$km;d$weather_source<-'IEM routine METAR archive';d$match_tolerance_minutes<-30;write.csv(d,file,row.names=FALSE,na='')})
 observeEvent(list(input$screen_id,input$screen_average),{m<-meta();updateNumericInput(session,'multi_minimum',value=if(m$interval=='daily'||identical(input$screen_average,'daily'))14 else 72)})
 multi<-reactive({m<-meta();req(input$multi_percentile,input$multi_baseline,input$multi_minimum);catalog<-series_catalog[series_catalog$network==m$network&series_catalog$station==m$station&series_catalog$interval==m$interval,];daily<-identical(input$screen_average,'daily');results<-lapply(catalog$id,function(id){d<-get_series(id,daily);screen_series(d,input$screen_dates[1],input$screen_dates[2],'percentile',as.numeric(input$multi_percentile),baseline_days=input$multi_baseline,minimum=input$multi_minimum)});names(results)<-catalog$id
  rows<-lapply(seq_along(results),function(i){d<-results[[i]]$data;d$baseline_n<-rep(results[[i]]$baseline_n,nrow(d));d$percentile<-rep(as.numeric(input$multi_percentile),nrow(d));d})
  list(data=do.call(rbind,rows),thresholds=do.call(rbind,lapply(seq_along(results),function(i)data.frame(pollutant=catalog$pollutant[i],unit=catalog$unit[i],threshold=results[[i]]$threshold,baseline_n=results[[i]]$baseline_n,status=results[[i]]$reason))),count=nrow(catalog))
 })
 coincidences<-reactive({d<-multi()$data;validate(need(nrow(d)>0,'No data for these dates.'));x<-do.call(rbind,lapply(split(d,d$time),function(z)data.frame(time=z$time[1],assessed=sum(!is.na(z$flagged)),high=sum(z$flagged,na.rm=TRUE),pollutants=paste(z$pollutant[which(z$flagged)],collapse=' + '))));x<-x[x$high>=2,];if(nrow(x)&&d$interval[1]=='hourly'){s<-station();w<-wind_data[wind_data$station==s$station,];x<-match_event_wind(x,w);x$weather_station<-s$station;x$weather_distance_km<-s$km};x})
 observeEvent(input$multi_compare,{m<-meta();updateTabsetPanel(session,'view',selected='Compare');updateRadioButtons(session,'compare_view',selected='network');updateSelectInput(session,'nc_measure',selected=paste(m$pollutant,m$unit,sep=' | '));updateSelectInput(session,'nc_interval',selected=if(m$interval=='daily'||identical(input$screen_average,'daily'))'daily' else 'hourly');updateDateRangeInput(session,'nc_dates',start=input$screen_dates[1],end=input$screen_dates[2]);updateSelectInput(session,'nc_focus',selected=m$id)})
 output$multi_status<-renderText({m<-multi();paste(m$count,'pollutant series at this site;',nrow(coincidences()),'labels with at least two elevated pollutants.',if(m$count<2)'This site has only one imported pollutant; multi-pollutant coincidence is unavailable.' else 'Compare the same labels with neighboring sites and wind before interpreting.')})
 output$multi_thresholds<-renderTable(multi()$thresholds,digits=3,na='Insufficient baseline')
 output$multi_times<-renderTable(head(coincidences(),50),digits=2,na='No matched wind')
 output$multi_plot<-renderPlot({d<-multi()$data;validate(need(nrow(d)>0,'No data.'));p<-unique(d$pollutant);x<-as.POSIXct(d$time,tz='UTC');y<-match(d$pollutant,p);par(mar=c(4,9,1,1));plot(x,y,type='n',ylim=c(.5,length(p)+.5),yaxt='n',xlab=if(d$interval[1]=='daily')'Source date' else 'UTC',ylab='');axis(2,at=seq_along(p),labels=p,las=1,cex.axis=.8);points(x,y,pch=ifelse(is.na(d$flagged),4,16),col=ifelse(is.na(d$flagged),'#AAA',ifelse(d$flagged,'#A33D00','#b6cece')),cex=ifelse(!is.na(d$flagged)&d$flagged,1,.45));legend('topright',c('Elevated','Assessed, not elevated','Unassessed'),pch=c(16,16,4),col=c('#A33D00','#b6cece','#AAA'),bty='n',cex=.8)})
 output$multi_export<-downloadHandler(function()'coincident_pollutant_screen.csv',function(file){d<-multi()$data;d$baseline_start<-rep(as.character(as.Date(input$screen_dates[1])-input$multi_baseline),nrow(d));d$baseline_end<-rep(as.character(as.Date(input$screen_dates[1])-1),nrow(d));write.csv(d,file,row.names=FALSE,na='')})
}
