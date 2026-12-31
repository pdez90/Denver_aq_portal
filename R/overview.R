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
# One shared result powers the selector, headline cards and detailed findings.
overview_ui<-tagList(
 h3('Explore measurements from every network'),
 p('Start with a network below. Love My Air reports PM2.5 AQI; CCND reports concentrations. Each has different archive dates. The findings and monitor chart follow the selected network and measurement.'),
 div(class='facility-links',actionButton('overview_lma','Love My Air · PM2.5 AQI'),actionButton('overview_ccnd','CCND · PM2.5'),actionButton('overview_benzene','CCND · benzene'),actionButton('overview_coverage','All networks on the map')),
 tags$details(tags$summary('What is available in each network?'),tableOutput('overview_networks'),
 p('Mobile routes, stationary laboratory samples and facility fencelines remain available in Explore and Facilities. Their sampling intervals and detection limits differ, so they are not passed through this automatic hourly screen.')),
 fluidRow(column(7,selectInput('finding_group','Network and measurement',NULL)),column(5,selectInput('finding_days','Analysis window',c('Latest available 7 days'=7,'Latest available 30 days'=30)))),
 fluidRow(column(6,selectInput('finding_baseline','Preceding baseline',c('30 days'=30,'60 days'=60,'90 days'=90))),column(6,selectInput('finding_timezone','Display times',c('Denver local time (MST / MDT)'='America/Denver','UTC'='UTC')))),
 uiOutput('overview_period'),uiOutput('overview_cards'),
 h3('See the monitors together'),
 p('The chart includes available readings even when there is too little earlier data to flag unusual events. Peaks at the same time are easier to see on a shared time axis. Missing readings remain gaps.'),
 selectizeInput('overview_sites','Monitors on this chart',NULL,multiple=TRUE,width='100%'),
 radioButtons('overview_plot_style','Monitor chart layout',c('Overlay monitors'='overlay','Separate panels, same scale'='panels'),inline=TRUE),
 uiOutput('overview_chart_ui'),textOutput('overview_chart_method'),actionButton('overview_compare','Open all-site comparisons →'),
 tags$details(tags$summary('CCND benzene: source, timing and downloads'),
 p('Benzene was present in the Q1 2026 workbook but omitted from the earlier portal import. It is now included. Instruments report one-hour rolling values at asynchronous times, usually about ten minutes apart. The comparison series averages reports in each clock hour, requiring at least four valid reports spanning 30 minutes. Its timestamp is the start of that bin; it is not an independent hourly block concentration.'),
 p('The native download retains original timestamps and reported values. Nonexistent local times during the spring daylight-saving transition cannot be aligned reliably and are excluded from summaries. Missing and invalid values are not zero. Other CCND compounds in the source workbook have not yet been imported.'),
 tags$a(href='https://www.ccnd-air.com/Documents/','CCND source documents'),' · ',downloadButton('ccnd_benzene_native_export','Download original benzene reports'),' ',downloadButton('ccnd_benzene_hourly_export','Download hourly benzene summaries')))
register_overview<-function(input,output,session){
 result<-session$userData$findings_result
 group<-reactive({s<-result()$status;key<-if(is.null(input$finding_group))'Love My Air | PM2.5 AQI | AQI' else input$finding_group;s[paste(s$network,s$pollutant,s$unit,sep=' | ')==key,]})
 points<-reactive({s<-group();p<-result()$points;p[p$id%in%s$id,]})
 timezone<-reactive(if(is.null(input$finding_timezone))'America/Denver' else input$finding_timezone)
 windows<-reactive({w<-network_elevation_windows(points());if(nrow(w))w<-w[order(-w$max_sites,-w$peak),];w})
 output$overview_networks<-renderTable({d<-archive_coverage;d[c('Network','First record','Latest record','Locations / route cells')]},digits=0)
 output$overview_period<-renderUI({s<-group();req(nrow(s));p(strong(paste(s$network[1],'·',s$pollutant[1],'·',s$unit[1])),br(),paste('Showing',s$start[1],'to',s$end[1],'. These are saved historical records, not current conditions.'))})
 output$overview_cards<-renderUI({s<-group();req(nrow(s));p<-points();good<-p[is.finite(p$screen_value),];top<-if(nrow(good))good[which.max(good$screen_value),] else NULL;w<-windows();n<-sum(s$assessed)
  peers<-persistent_findings(p)
  div(class='overview-cards',
   card(h3('Measurements are available'),p(paste(nrow(good),'usable readings at',length(unique(good$station)),'monitors in this window.')),
    if(!is.null(top))p(paste('The largest recorded value was',round(top$screen_value,2),s$unit[1],'at',top$station,'on',display_time(top$time,timezone()),'.')),
    p('A recorded peak is not automatically a health-reference crossing or an unusual event.')),
   card(h3(if(n)'Shared high readings' else 'Earlier history is too sparse'),
    if(n)p(paste(nrow(w),'shared elevation windows contain at least two sites above their own preceding 95th percentiles.')) else p(paste('Readings are loaded, but the preceding baseline does not meet the screen’s minimum of 72 valid hours across three dates. This is not a monitor-unavailable message.')),
    if(nrow(w))actionButton('overview_episode','Investigate a shared episode →') else p('Use the monitor chart to inspect peaks without labeling them statistically unusual.')),
   card(h3('Compare spatial patterns'),
    if(nrow(peers)){j<-which.max(peers$`Median site minus peers`);p(paste(peers$Site[j],'had the largest median difference above its peers:',round(peers$`Median site minus peers`[j],2),s$unit[1],'across',peers$`Matched hours`[j],'matched hourly labels.'))} else p('There is too little simultaneous coverage for a fixed set of at least four monitors in this window.'),
    p('Shared timing and site differences can guide investigation; they do not identify local or regional source fractions.'),if(length(unique(result()$status$pollutant[result()$status$network==s$network[1]]))>1)actionButton('overview_multi','Investigate pollutants at one site →') else p('Only PM2.5 AQI is loaded for Love My Air; a multiple-pollutant test is not available.')))
 })
 observe({s<-group();p<-points();ids<-s$id[s$id%in%p$id[is.finite(p$screen_value)]];updateSelectizeInput(session,'overview_sites',choices=setNames(ids,s$site[match(ids,s$id)]),selected=ids,server=FALSE)})
 z<-reactive({s<-group();req(nrow(s));ids<-intersect(input$overview_sites,s$id);validate(need(length(ids)>0,'Choose one or more monitors.'));network_matrix(ids,s$start[1],s$end[1])})
 output$overview_chart_ui<-renderUI(plotOutput('overview_series',height=paste0(if(identical(input$overview_plot_style,'panels'))max(450,ceiling(length(input$overview_sites)/2)*210) else 420+ceiling(length(input$overview_sites)/2)*20,'px')))
 output$overview_series<-renderPlot(plot_network_series(z(),if(is.null(input$overview_plot_style))'overlay' else input$overview_plot_style,timezone()),res=110)
 output$overview_chart_method<-renderText({s<-group();req(nrow(s));paste('Methods:',paste(unique(series_catalog$method[series_catalog$id%in%s$id]),collapse='; '),'. Shared clock labels do not guarantee identical averaging windows.')})
 observeEvent(input$overview_lma,updateSelectInput(session,'finding_group',selected='Love My Air | PM2.5 AQI | AQI'))
 observeEvent(input$overview_ccnd,updateSelectInput(session,'finding_group',selected='CCND | PM2.5 | ug/m3'))
 observeEvent(input$overview_benzene,updateSelectInput(session,'finding_group',selected='CCND | Benzene | ppb'))
 observeEvent(input$overview_coverage,{updateTabsetPanel(session,'view',selected='Explore');updateSelectInput(session,'explore_view',selected='map');updateRadioButtons(session,'master_mode',selected='coverage');updateDateRangeInput(session,'master_dates',start=min(master_daily$date),end=max(master_daily$date));updateCheckboxGroupInput(session,'master_networks',selected=master_networks)})
 observeEvent(input$overview_episode,{w<-windows();req(nrow(w));s<-group();s<-s[s$id==w$peak_id[1],];e<-data.frame(network=s$network,id=s$id,site=s$site);open_event_from_finding(input,session,e,s,timezone())})
 observeEvent(input$overview_multi,{s<-group();p<-points();p<-p[is.finite(p$screen_value),];req(nrow(p));s<-s[s$id==p$id[which.max(p$screen_value)],];e<-data.frame(network=s$network,id=s$id,site=s$site);open_event_from_finding(input,session,e,s,timezone(),detail='Multiple pollutants')})
 observeEvent(input$overview_compare,{s<-group();req(nrow(s));open_network_comparison(session,s$pollutant[1],s$unit[1],s$start[1],s$end[1])})
 output$ccnd_benzene_native_export<-downloadHandler(function()'ccnd_benzene_original_reports.csv',function(file)write.csv(readRDS('data/ccnd_benzene_native.rds'),file,row.names=FALSE,na=''))
 output$ccnd_benzene_hourly_export<-downloadHandler(function()'ccnd_benzene_hourly_summaries.csv',function(file)write.csv(readRDS('data/ccnd_benzene_hourly.rds'),file,row.names=FALSE,na=''))
}
