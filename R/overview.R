# Display clocks never change matching keys or source reporting dates.
display_time<-function(x,tz='America/Denver'){
 stopifnot(tz%in%c('America/Denver','UTC'))
 format(as.POSIXct(x,tz='UTC'),'%Y-%m-%d %H:%M %Z (%z)',tz=tz)
}
display_coincidences<-function(d,tz='America/Denver'){
 if(nrow(d)){d$`UTC time`<-display_time(d$`UTC time`,tz);names(d)[names(d)=='UTC time']<-'Time'};d
}
# Consecutive labels with >=2 elevated sites within ONE network/pollutant/unit.
# A temporal grouping is not an independent physical event or source attribution.
network_elevation_windows<-function(points){
 shared<-coincident_findings(points,'sites');if(!nrow(shared))return(data.frame())
 out<-list()
 for(key in unique(paste(shared$Network,shared$Context,sep='|'))){
  x<-shared[paste(shared$Network,shared$Context,sep='|')==key,];x<-x[order(x$`UTC time`),]
  group<-cumsum(c(TRUE,diff(as.numeric(as.POSIXct(x$`UTC time`,tz='UTC')))>3600*1.5))
  for(g in unique(group)){
   a<-x[group==g,];p<-points[points$network==a$Network[1]&paste(points$pollutant,points$unit)==a$Context[1]&points$time%in%a$`UTC time`&!is.na(points$flagged)&points$flagged,]
   top<-p[which.max(p$screen_value),]
   out[[length(out)+1]]<-data.frame(network=a$Network[1],context=a$Context[1],start=min(a$`UTC time`),end=max(a$`UTC time`),hours=nrow(a),max_sites=max(a$`High count`),sites=paste(sort(unique(p$station)),collapse=', '),peak=top$screen_value,peak_site=top$station,peak_time=top$time,peak_id=top$id)
  }
 }
 do.call(rbind,out)
}
open_event_from_finding<-function(input,session,e,s,timezone='America/Denver',detail='Timing & wind'){
 updateTabsetPanel(session,'view',selected='Events');updateSelectInput(session,'event_view',selected='screen')
 if(identical(input$screen_network,e$network))updateSelectizeInput(session,'screen_id',choices=series_choices(series_catalog[series_catalog$network==e$network,]),selected=e$id,server=TRUE) else {session$userData$screen_pending<-e$id;updateSelectInput(session,'screen_network',selected=e$network)}
 updateDateRangeInput(session,'screen_dates',start=s$start,end=s$end)
 updateSelectInput(session,'screen_method',selected='percentile');updateSelectInput(session,'screen_percentile',selected=.95);updateSelectInput(session,'screen_average',selected='native');updateSelectInput(session,'screen_background',selected='own');updateNumericInput(session,'screen_baseline',value=s$baseline_requested_days);updateNumericInput(session,'screen_minimum',value=72);updateSelectInput(session,'screen_timezone',selected=timezone);updateTabsetPanel(session,'screen_detail_view',selected=detail)
 if(detail=='Multiple pollutants'){updateSelectInput(session,'multi_percentile',selected=.95);updateNumericInput(session,'multi_baseline',value=s$baseline_requested_days)}
 showNotification(paste('Opened',e$site,'for',s$start,'to',s$end,'. The original baseline and threshold settings are retained.'),duration=8)
}
overview_snapshot<-build_findings(observations)
overview_pm<-overview_snapshot$points[overview_snapshot$points$network=='CCND'&overview_snapshot$points$pollutant=='PM2.5',]
overview_windows<-network_elevation_windows(overview_pm)
overview_windows<-overview_windows[order(-overview_windows$max_sites,-overview_windows$peak),]
overview_multi<-coincident_findings(overview_snapshot$points[overview_snapshot$points$network=='CCND',],'pollutants')
overview_peers<-persistent_findings(overview_pm)
overview_peers<-overview_peers[order(-overview_peers$`Median site minus peers`),]
overview_period<-overview_snapshot$status[overview_snapshot$status$network=='CCND',][1,]
overview_ui<-tagList(
 h3('Start with what the measurements show'),
 p(paste('These examples use CCND’s latest saved week:',overview_period$start,'to',overview_period$end,'. They are historical screening findings, not current conditions. Other networks and periods are available below.')),
 div(class='overview-cards',
  card(h3(if(nrow(overview_windows))paste(overview_windows$max_sites[1],'monitors were high together') else 'Shared elevations need sufficient data'),
   if(nrow(overview_windows))p(paste('In the window beginning',display_time(overview_windows$start[1]),', PM2.5 peaked at',round(overview_windows$peak[1],1),'µg/m³ at',overview_windows$peak_site[1],'.')),
   p('Multistation elevation describes timing. It does not identify smoke, dust or an industrial source.'),actionButton('overview_episode','Investigate this episode →')),
  card(h3('Different pollutants rose together'),p(paste(nrow(overview_multi),'site/time combinations had both loaded pollutants above their own 95th-percentile thresholds in this week.')),
   p('At a shared monitor, coincidence connects two measurements; different averaging windows still matter.'),actionButton('overview_multi','Investigate multiple pollutants →')),
  card(h3('Some sites stayed above their peers'),
   if(nrow(overview_peers))p(paste(overview_peers$Site[1],'had a median PM2.5 difference of',round(overview_peers$`Median site minus peers`[1],2),'µg/m³ above its peers across',overview_peers$`Matched hours`[1],'matched hourly labels.')),
   p('This can highlight a site to investigate. Instrument bias and siting can also produce differences.'),actionButton('overview_compare','Compare the sites →'))),
 tags$details(tags$summary('What these findings can and cannot tell us'),
 p('High means above a site-specific historical percentile. Station-specific episodes can overlap. Shared elevation windows group consecutive labels with at least two high sites, but do not establish independent atmospheric events. The screen does not correct for multiple comparisons or temporal dependence.'),
 p('Smoke influence, dust influence, facility-notification overlap and source attribution remain unassessed unless matching evidence is available. The loaded smoke and model archives do not automatically explain an episode on a different date.')))
register_overview<-function(input,output,session){
 observeEvent(input$overview_episode,{
  req(nrow(overview_windows));w<-overview_windows[1,];s<-overview_snapshot$status[overview_snapshot$status$id==w$peak_id,];e<-data.frame(network=s$network,id=w$peak_id,site=w$peak_site)
  open_event_from_finding(input,session,e,s)
 })
 observeEvent(input$overview_multi,{
  req(nrow(overview_multi));m<-overview_multi[order(overview_multi$`UTC time`),][1,];s<-overview_snapshot$status[overview_snapshot$status$network==m$Network&overview_snapshot$status$site==m$Context&overview_snapshot$status$pollutant=='PM2.5',];req(nrow(s));e<-data.frame(network=s$network,id=s$id,site=s$site)
  open_event_from_finding(input,session,e,s,detail='Multiple pollutants')
 })
 observeEvent(input$overview_compare,{
  updateTabsetPanel(session,'view',selected='Compare');updateRadioButtons(session,'compare_view',selected='network');updateSelectInput(session,'nc_measure',selected='PM2.5 | ug/m3');updateDateRangeInput(session,'nc_dates',start=overview_period$start,end=overview_period$end);updateSelectInput(session,'nc_interval',selected='hourly')
  if(nrow(overview_peers))updateSelectInput(session,'nc_focus',selected=overview_peers$id[1])
 })
}
