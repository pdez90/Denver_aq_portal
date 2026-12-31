# Descriptive common-signal analysis, not source apportionment.
network_matrix<-function(ids,start,end,daily=FALSE,exclude_censored=TRUE){
 stopifnot(length(ids)>0,all(ids %in% series_catalog$id))
 meta<-series_catalog[match(ids,series_catalog$id),]
 stopifnot(length(unique(meta$pollutant))==1,length(unique(meta$unit))==1,daily||all(meta$interval=='hourly'))
 parts<-lapply(ids,function(id){d<-get_series(id,daily);d<-d[d$date>=as.character(start)&d$date<=as.character(end),];if(exclude_censored)d$value[d$censored>0]<-NA_real_;d})
 times<-sort(unique(unlist(lapply(parts,`[[`,'time'))));m<-matrix(NA_real_,length(times),length(ids),dimnames=list(times,ids))
 for(j in seq_along(ids)){d<-parts[[j]];m[match(d$time,times),j]<-d$value}
 list(time=times,values=m,meta=meta,daily=daily)
}
peer_decomposition<-function(m,fraction=1,minimum_peers=3L){
 stopifnot(fraction>0,fraction<=1,minimum_peers>=3)
 background<-matrix(NA_real_,nrow(m),ncol(m),dimnames=dimnames(m));counts<-matrix(0L,nrow(m),ncol(m),dimnames=dimnames(m))
 for(j in seq_len(ncol(m))){p<-m[,-j,drop=FALSE];if(!nrow(p)||!ncol(p))next
  counts[,j]<-rowSums(is.finite(p));need<-max(minimum_peers,ceiling(fraction*ncol(p)))
  good<-which(counts[,j]>=need);if(length(good))background[good,j]<-apply(p[good,,drop=FALSE],1,median,na.rm=TRUE)
 }
 list(background=background,departure=m-background,peers=counts)
}
network_pair_table<-function(z,method='spearman',changes=FALSE){
 m<-z$values;minimum<-if(z$daily)7L else 24L
 if(changes&&nrow(m)){
  previous<-rbind(rep(NA_real_,ncol(m)),head(m,-1));delta<-m-previous
  gap<-c(TRUE,diff(as.numeric(as.POSIXct(z$time,tz='UTC')))!=(if(z$daily)86400 else 3600));delta[gap,]<-NA_real_;m<-delta
 }
 if(ncol(m)<2)return(data.frame())
 pairs<-combn(seq_len(ncol(m)),2)
 do.call(rbind,lapply(seq_len(ncol(pairs)),function(k){a<-pairs[1,k];b<-pairs[2,k];ok<-is.finite(m[,a])&is.finite(m[,b]);n<-sum(ok)
 data.frame(first=a,second=b,first_site=z$meta$station[a],second_site=z$meta$station[b],pairs=n,r=safe_correlation(m[,a],m[,b],method,minimum),
  distance_km=haversine_km(z$meta$lat[a],z$meta$lon[a],z$meta$lat[b],z$meta$lon[b]),median_absolute_difference=if(n)median(abs(m[ok,a]-m[ok,b])) else NA_real_)
 }))
}
# Insert explicit missing rows across absent time labels so plots never bridge archive gaps.
network_plot_grid<-function(z){
 t<-as.POSIXct(z$time,format='%Y-%m-%d %H:%M:%S',tz='UTC');m<-z$values
 if(length(t)>1){i<-which(diff(as.numeric(t))>if(z$daily)86400 else 3600)
  if(length(i)){extra<-t[i]+if(z$daily)43200 else 1800;all<-sort(c(t,extra));out<-matrix(NA_real_,length(all),ncol(m),dimnames=list(NULL,colnames(m)));out[match(t,all),]<-m;t<-all;m<-out}
 };list(time=t,values=m)
}
plot_network_series<-function(z,style='overlay',tz='America/Denver'){
 g<-network_plot_grid(z);t<-g$time;m<-g$values
 if(!length(t)||!any(is.finite(m))){plot.new();text(.5,.5,'No numeric measurements in this period.');return(invisible(NULL))}
 if(!z$daily)attr(t,'tzone')<-tz
 cols<-grDevices::hcl.colors(ncol(m),'Dark 3');labels<-if(length(unique(z$meta$network))==1)z$meta$station else paste(z$meta$network,z$meta$station,sep=' · ');yl<-if(z$meta$unit[1]=='AQI')paste(z$meta$pollutant[1],'(index)') else paste(z$meta$pollutant[1],z$meta$unit[1]);xl<-if(z$daily)'Source reporting date' else paste('Time ·',tz)
 if(style=='panels'){
  par(mfrow=c(ceiling(ncol(m)/2),min(2,ncol(m))),mar=c(3,4,2,1),oma=c(2,0,0,0),mgp=c(2.3,.7,0),cex=.9)
  for(j in seq_len(ncol(m))){plot(t,m[,j],type='o',pch=16,cex=.8,lwd=1.6,col=cols[j],ylim=range(m,finite=TRUE),main=labels[j],xlab='',ylab=yl,cex.main=.9);grid(col='#e9eeee')}
  mtext(xl,side=1,outer=TRUE,line=.5,cex=.85)
 }else{
  layout(matrix(c(1,2),2,1),heights=c(4,max(1,ceiling(ncol(m)/2)*.4)))
  par(mar=c(4,4.5,1,1),mgp=c(2.8,.8,0));plot(t,m[,1],type='n',ylim=range(m,finite=TRUE),xlab=xl,ylab=yl);grid(col='#e9eeee')
  for(j in seq_len(ncol(m)))lines(t,m[,j],type='o',pch=16+(j-1)%%3,cex=.85,lwd=1.8,col=cols[j])
  par(mar=c(0,1,0,1));plot.new();legend('center',legend=labels,col=cols,lty=1,lwd=2,pch=16+(seq_len(ncol(m))-1)%%3,cex=.8,ncol=min(2,ncol(m)),bty='n')
 }
}
open_network_comparison<-function(session,pollutant,unit,start,end,daily=FALSE){
 updateTabsetPanel(session,'view',selected='Compare');updateRadioButtons(session,'compare_view',selected='network');updateSelectInput(session,'nc_measure',selected=paste(pollutant,unit,sep=' | '));updateDateRangeInput(session,'nc_dates',start=start,end=end);updateSelectInput(session,'nc_interval',selected=if(daily)'daily' else 'hourly')
}
network_ui<-card(h3('Do sites rise together?'),
 p('Choose a pollutant and dates, then review the selected sites. The colored grid compares each pair of sites. Farther down, choose one site to see how its readings differ from the other selected monitors. Start with nearby, comparable monitors; distant sites or several paths at one facility can distort the shared pattern.'),
 fluidRow(column(5,selectInput('nc_measure','Pollutant and units',sort(unique(paste(series_catalog$pollutant,series_catalog$unit,sep=' | '))),selected='PM2.5 | ug/m3')),
 column(7,dateRangeInput('nc_dates','Comparison dates',start='2026-03-25',end='2026-03-31'))),
 selectInput('nc_interval','Time matching',c('Hourly UTC labels'='hourly','Daily source reporting dates'='daily')),
 selectizeInput('nc_sites','Sites / paths to compare',NULL,multiple=TRUE,width='100%'),actionButton('nc_select','Select all sites with enough data'),' ',actionButton('nc_latest','Latest available 7 days'),
 p('Changing dates or measurement reselects sites with enough data; you can then edit the selection. Hourly comparisons require 24 pairs; daily comparisons require seven. Daily hourly-monitor means need 18 readings. Censored fenceline summaries are excluded here. Daily source clocks and summary methods still differ.'),
 textOutput('nc_status'),tags$details(tags$summary('Site key, coverage and methods'),tableOutput('nc_inventory')),
 leafletOutput('nc_map',height='270px'),
 h3('Watch the monitors together'),p('Each color is a monitor on the same time and value scales. Look for peaks at similar times. Switch to separate panels if lines overlap. Missing readings break the lines; no values are filled in.'),
 fluidRow(column(6,radioButtons('nc_plot_style','Time-series layout',c('Overlay all selected monitors'='overlay','Separate panels, same scale'='panels'),inline=TRUE)),column(6,selectInput('nc_timezone','Chart times',c('Denver local time (MST / MDT)'='America/Denver','UTC'='UTC')))),
 uiOutput('nc_series_ui'),textOutput('nc_series_method'),
 h3('How closely do the patterns match?'),
 fluidRow(column(6,selectInput('nc_method','Correlation',c('Spearman (rank)'='spearman','Pearson (linear)'='pearson'))),column(6,selectInput('nc_signal','Compare',c('Measured levels'='level','Changes between consecutive hours/dates'='change')))),
 plotOutput('nc_heatmap',height='430px'),
 p('Numbers in cells are correlation and matched count n. Gray cells are unavailable, constant, or too sparse. Differences in pairwise coverage mean correlations may describe different times. Change correlations reduce the influence of persistent levels; they do not remove all weather or daily-cycle effects.'),
 tags$details(tags$summary('All pair results and distances'),tableOutput('nc_pairs')),downloadButton('nc_pair_export','Download every pair'),
 h3('Shared signal and site-specific departures'),
 p('The shared background is estimated from the middle value, or median, of the other selected sites at each time. A site’s departure is its reading minus that background. At least three other sites are needed. This can help you distinguish a change seen across the group from one concentrated at a single site, but it does not measure how much pollution came from local or regional sources.'),
 fluidRow(column(8,selectInput('nc_focus','Site to inspect',NULL)),column(4,selectInput('nc_fraction','Required peer availability',c('100% — fixed peer set'=1,'75% — changing set'=.75,'50% — changing set'=.5),selected=1))),
 textOutput('nc_peer_status'),actionButton('nc_inspect','Inspect this site’s largest departure in Events'),plotOutput('nc_decomposition',height='430px'),tableOutput('nc_departures'),
 p('Positive departures are local-pattern candidates; negative values are retained. Sensor bias, humidity, timing, terrain and a plume affecting several peers can all change this estimate. AQI departures are index-point differences, not pollutant mass or a percent local contribution. No source fractions are calculated.'),
 h3('Largest positive departures to investigate'),tableOutput('nc_episodes'),downloadButton('nc_export','Download site / peer / departure records'),
 tags$details(tags$summary('What would strengthen this analysis?'),p('Use collocated sensor corrections, upwind or urban-background reference monitors, nearby wind and mixing-height measurements, and repeated events across wind sectors and seasons. Correlation alone cannot separate local emissions from common weather. Multiple optical paths at one facility are not independent regional stations.'),tags$a(href='https://www.epa.gov/air-sensor-toolbox/air-sensor-collocation','EPA sensor collocation guidance')))
register_network_compare<-function(input,output,session){
 observeEvent(input$nc_measure,{d<-series_catalog[paste(series_catalog$pollutant,series_catalog$unit,sep=' | ')==input$nc_measure,];if(nrow(d)&&all(d$interval=='daily'))updateSelectInput(session,'nc_interval',selected='daily')})
 candidates<-reactive({req(input$nc_measure,input$nc_interval);d<-series_catalog[paste(series_catalog$pollutant,series_catalog$unit,sep=' | ')==input$nc_measure,];if(input$nc_interval=='hourly')d<-d[d$interval=='hourly',];d})
 inventory<-reactive({req(length(input$nc_dates)==2);d<-candidates();d$selected_finite<-vapply(d$id,function(id){x<-get_series(id,input$nc_interval=='daily');sum(x$date>=as.character(input$nc_dates[1])&x$date<=as.character(input$nc_dates[2])&is.finite(x$value)&x$censored==0)},numeric(1));d})
 observeEvent(list(input$nc_measure,input$nc_interval,input$nc_dates),{d<-inventory();choices<-d$id[d$selected_finite>=if(input$nc_interval=='daily')7 else 24];updateSelectizeInput(session,'nc_sites',choices=series_choices(d),selected=choices,server=FALSE)})
 observeEvent(input$nc_measure,{d<-candidates();x<-observations[observations$id %in% d$id&is.finite(observations$value),];dates<-isolate(input$nc_dates);covered<-length(dates)==2&&any(x$date>=as.character(dates[1])&x$date<=as.character(dates[2]));if(nrow(x)&&!covered){end<-as.Date(max(x$date));updateDateRangeInput(session,'nc_dates',start=end-6,end=end)}})
 observeEvent(input$nc_select,{d<-inventory();updateSelectizeInput(session,'nc_sites',selected=d$id[d$selected_finite>=if(input$nc_interval=='daily')7 else 24])})
 observeEvent(input$nc_latest,{d<-candidates();x<-observations[observations$id %in% d$id&is.finite(observations$value),];if(nrow(x)){end<-as.Date(max(x$date));updateDateRangeInput(session,'nc_dates',start=end-6,end=end)}})
 selected_ids<-reactive(intersect(input$nc_sites,candidates()$id))
 observe({ids<-selected_ids();d<-series_catalog[match(ids,series_catalog$id),];old<-isolate(input$nc_focus);updateSelectInput(session,'nc_focus',choices=setNames(d$id,paste(d$network,d$station,sep=' · ')),selected=if(length(old)&&old %in% ids)old else ids[1])})
 z<-reactive({ids<-selected_ids();validate(need(length(ids)>=2,'Select at least two compatible sites.'));network_matrix(ids,input$nc_dates[1],input$nc_dates[2],input$nc_interval=='daily')})
 pairs<-reactive(network_pair_table(z(),input$nc_method,identical(input$nc_signal,'change')))
 decomposed<-reactive(peer_decomposition(z()$values,as.numeric(input$nc_fraction)))
 long<-reactive({a<-z();validate(need(nrow(a$values)>0,'No selected observations in this period.'));b<-decomposed();do.call(rbind,lapply(seq_len(ncol(a$values)),function(i)data.frame(time=a$time,id=a$meta$id[i],site=a$meta$station[i],network=a$meta$network[i],pollutant=a$meta$pollutant[i],unit=a$meta$unit[i],value=a$values[,i],peer_median=b$background[,i],departure=b$departure[,i],peer_count=b$peers[,i],required_fraction=as.numeric(input$nc_fraction),matching=input$nc_interval)))})
 observeEvent(input$nc_inspect,{
  d<-long();d<-d[d$id==input$nc_focus&is.finite(d$departure)&d$departure>0,];if(!nrow(d)){showNotification('No positive departure available for this site.',type='warning');return()};p<-d[which.max(d$departure),];day<-if(input$nc_interval=='daily')as.Date(p$time) else as.Date(as.POSIXct(p$time,tz='UTC'),tz='America/Denver')
  updateTabsetPanel(session,'view',selected='Events');updateSelectInput(session,'event_view',selected='screen');if(identical(input$screen_network,p$network)){updateSelectizeInput(session,'screen_id',choices=series_choices(series_catalog[series_catalog$network==p$network,]),selected=p$id,server=TRUE)}else{session$userData$screen_pending<-p$id;updateSelectInput(session,'screen_network',selected=p$network)};updateDateRangeInput(session,'screen_dates',start=day-1,end=day+1);updateSelectInput(session,'screen_average',selected=if(input$nc_interval=='daily')'daily' else 'native');updateTabsetPanel(session,'screen_detail_view',selected='Timing & wind');showNotification('Opened a three-day window around the largest departure. Event thresholds use the baseline preceding this new window.',duration=8)
 })
 output$nc_inventory<-renderTable({d<-inventory();d$number<-match(d$id,selected_ids());d[c('number','network','station','interval','first','last','selected_finite','method')]},digits=0,na='Not selected')
 output$nc_status<-renderText({a<-z();paste(ncol(a$values),'selected sites;',nrow(a$values),'time labels;',sum(is.finite(a$values)),'eligible values. Sites with no overlap stay visible as missing. Use the coverage table to remove stale sites.')})
 output$nc_map<-renderLeaflet({d<-z()$meta;leaflet()|>addTiles()|>fitBounds(min(d$lon)-.01,min(d$lat)-.01,max(d$lon)+.01,max(d$lat)+.01)|>addCircleMarkers(lng=d$lon,lat=d$lat,radius=8,color='#005A70',fillOpacity=.85,label=paste(seq_len(nrow(d)),d$network,d$station))})
 output$nc_pairs<-renderTable(pairs(),digits=3,na='Unavailable')
 output$nc_series_ui<-renderUI(plotOutput('nc_series',height=paste0(if(identical(input$nc_plot_style,'panels'))max(450,ceiling(length(selected_ids())/2)*210) else 550,'px')))
 output$nc_series<-renderPlot({plot_network_series(z(),if(is.null(input$nc_plot_style))'overlay' else input$nc_plot_style,if(is.null(input$nc_timezone))'America/Denver' else input$nc_timezone)},res=110)
 output$nc_series_method<-renderText({a<-z();paste('Methods:',paste(unique(a$meta$method),collapse='; '),'. A shared peak does not establish a common source. AQI remains an index; hourly rolling products are not identical to independent block averages.')})
 output$nc_heatmap<-renderPlot({a<-z();p<-pairs();n<-ncol(a$values);m<-matrix(NA_real_,n,n);counts<-matrix(0L,n,n);for(k in seq_len(nrow(p))){i<-p$first[k];j<-p$second[k];m[i,j]<-m[j,i]<-p$r[k];counts[i,j]<-counts[j,i]<-p$pairs[k]};diag(m)<-1;diag(counts)<-colSums(is.finite(a$values))
  par(mar=c(4,4,2,1));plot(c(.5,n+.5),c(.5,n+.5),type='n',xlab='Site number (see site key)',ylab='Site number',axes=FALSE,asp=1);axis(1,at=seq_len(n),labels=if(n<=8)a$meta$station else seq_len(n),cex.axis=.8);axis(2,at=seq_len(n),labels=if(n<=8)a$meta$station else seq_len(n),las=1,cex.axis=.8);cols<-colorRampPalette(c('#9F3300','#FFFFFF','#005A70'))(101)
  for(i in seq_len(n))for(j in seq_len(n)){r<-m[i,j];rect(i-.49,j-.49,i+.49,j+.49,col=if(is.finite(r))cols[round((r+1)*50)+1] else '#DDDDDD',border='white');if(n<=15)text(i,j,if(i==j)'—' else if(is.finite(r))sprintf('%.2f\nn=%d',r,counts[i,j]) else paste0('NA\nn=',counts[i,j]),cex=if(n>8).55 else .8,col=if(is.finite(r)&&abs(r)>.6)'white' else '#153846')};title(paste(input$nc_method,'correlation ·',input$nc_signal))
 })
 output$nc_peer_status<-renderText({a<-z();b<-decomposed();j<-match(input$nc_focus,a$meta$id);req(!is.na(j));paste(sum(is.finite(b$departure[,j])),'matched site/peer labels;',max(3,ceiling(as.numeric(input$nc_fraction)*(ncol(a$values)-1))),'other sites required per label.',if(as.numeric(input$nc_fraction)<1)'Peer composition may change; inspect counts and repeat with 100% availability.' else 'All selected peers must be available. Missing peer data create gaps.')})
 output$nc_decomposition<-renderPlot({a<-z();b<-decomposed();j<-match(input$nc_focus,a$meta$id);req(!is.na(j));validate(need(nrow(a$values)>0&&any(is.finite(b$departure[,j])),'Need at least four selected sites with simultaneous valid readings. Remove stale sites, change dates, or inspect the peer-availability setting.'));t<-as.POSIXct(a$time,tz='UTC');par(mfrow=c(2,1),mar=c(3,4.5,2,1));plot(t,a$values[,j],type='o',pch=16,cex=.6,col='#005A70',ylim=range(c(a$values[,j],b$background[,j]),finite=TRUE),xlab='',ylab=a$meta$unit[j],main=a$meta$station[j]);lines(t,b$background[,j],col='#A33D00',lwd=2);legend('topright',c('Site','Median of other sites'),col=c('#005A70','#A33D00'),lty=1,bty='n');plot(t,b$departure[,j],type='o',pch=16,cex=.65,col='#523A8A',xlab=if(a$daily)'Source date' else 'UTC',ylab='Site − peer median');abline(h=0,lty=2)})
 output$nc_departures<-renderTable({d<-long();do.call(rbind,lapply(split(d,d$id),function(x){v<-x$departure[is.finite(x$departure)];data.frame(Site=x$site[1],Matched=length(v),Median_departure=if(length(v))median(v) else NA_real_,P90_departure=if(length(v))unname(quantile(v,.9)) else NA_real_)}))},digits=3,na='Unavailable')
 output$nc_episodes<-renderTable({d<-long();d<-d[is.finite(d$departure)&d$departure>0,];head(d[order(-d$departure),c('time','network','site','value','peer_median','departure','peer_count')],15)},digits=3)
 output$nc_pair_export<-downloadHandler(function()'all_site_pairs.csv',function(file){d<-pairs();d$pollutant_units<-input$nc_measure;d$correlation_method<-input$nc_method;d$signal<-input$nc_signal;d$start<-as.character(input$nc_dates[1]);d$end<-as.character(input$nc_dates[2]);write.csv(d,file,row.names=FALSE,na='')})
 output$nc_export<-downloadHandler(function()'site_peer_departures.csv',function(file)write.csv(long(),file,row.names=FALSE,na=''))
}
