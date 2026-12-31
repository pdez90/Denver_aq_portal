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
 p('Choose any network and pollutant in the loaded archive. The available dates and charts follow your choices. Love My Air reports PM2.5 AQI; other networks report concentrations or laboratory samples. Mobile measurements follow a moving vehicle.'),
 div(class='facility-links',actionButton('overview_coverage','All networks on the map'),actionButton('overview_mobile','Mobile routes and comparisons'),actionButton('overview_model','Ground versus NCAR model'),actionButton('overview_rules','Colorado air toxics laws and refinery rulemaking')),
 fluidRow(column(6,selectInput('overview_network','Network',c('Love My Air',setdiff(unique(series_catalog$network),'Love My Air'),'CDPHE mobile'),selected='Love My Air')),column(6,selectInput('overview_measure','Pollutant and units',c('PM2.5 AQI | AQI')))),
 tags$div(style='display:none',selectInput('finding_group','Internal measurement group','Love My Air | PM2.5 AQI | AQI')),
 tags$details(tags$summary('What is measured in each network?'),tableOutput('overview_networks'),
 p('The Q1 CCND community-sensor workbook contains PM2.5, hydrogen sulfide, benzene, carbon monoxide, nitrogen dioxide, sulfur dioxide, total VOCs, toluene, ethylbenzene and xylenes. All ten are loaded. Wind speed and direction are available for event analysis. Total VOCs is an aggregate instrument measure, not a sum that can be substituted for the individual compounds. The provider also publishes separate canister and mobile reports; those are not this fixed-sensor archive.'),tags$a(href='https://www.ccnd-air.com/Documents/','See all CCND source collections')),
 conditionalPanel("input.overview_network == 'CDPHE mobile'",card(h3('Mobile measurements'),p('Seven gas measurements are loaded for two CDPHE routes in January–June 2026. Open the selected pollutant on its route map, or compare pollutants measured together during a trip.'),actionButton('overview_mobile_explore','Explore selected mobile pollutant'),actionButton('overview_mobile_compare','Compare selected mobile pollutant'))),
 conditionalPanel("input.overview_network != 'CDPHE mobile'",
 selectInput('finding_days','Analysis window',c('Latest available 7 days'=7,'Latest available 30 days'=30)),
 fluidRow(column(6,selectInput('finding_baseline','Preceding baseline',c('30 days'=30,'60 days'=60,'90 days'=90))),column(6,selectInput('finding_timezone','Display times',c('Denver local time (MST / MDT)'='America/Denver','UTC'='UTC')))),
 uiOutput('overview_period'),uiOutput('overview_cards'),
 h3('See the monitors together'),
 p('The chart includes available readings even when there is too little earlier data to flag unusual events. Peaks at the same time are easier to see on a shared time axis. Missing readings remain gaps.'),
 selectizeInput('overview_sites','Monitors on this chart',NULL,multiple=TRUE,width='100%'),
 radioButtons('overview_plot_style','Monitor chart layout',c('Overlay monitors'='overlay','Separate panels, same scale'='panels'),inline=TRUE),
 uiOutput('overview_chart_ui'),textOutput('overview_chart_method'),actionButton('overview_compare','Open all-site comparisons →')
 ),
 tags$details(tags$summary('CCND methods, source and downloads'),
 p('All ten pollutant measures are included. PM2.5 retains the hourly block series; H2S retains the rolling-hour value sampled at each hour. Other rolling-hour products are averaged within clock-hour bins with minimum report counts and a 30-minute span: 45 reports for NO2 and SO2, nine for CO and total VOCs, and four for BTEX compounds. These summaries have different effective averaging windows and are not independent hourly block concentrations.'),
 downloadButton('ccnd_all_hourly_export','Download all CCND hourly series'),
 selectInput('ccnd_native_compound','Original timestamp reports',c('Benzene'='benzene','Carbon monoxide'='CO','Nitrogen dioxide'='NO2','Sulfur dioxide'='SO2','Total VOCs'='tVOC','Toluene'='Toluene','Ethylbenzene'='Ethylbenzene','Xylenes'='Xylenes')),downloadButton('ccnd_native_export','Download selected original reports'),
 p('Benzene was present in the Q1 2026 workbook but omitted from the earlier portal import. It is now included. Instruments report one-hour rolling values at asynchronous times, usually about ten minutes apart. The comparison series averages reports in each clock hour, requiring at least four valid reports spanning 30 minutes. Its timestamp is the start of that bin; it is not an independent hourly block concentration.'),
 p('The native download retains original timestamps and reported values. Nonexistent local times during the spring daylight-saving transition cannot be aligned reliably and are excluded from summaries. Missing and invalid values are not zero. Source 24-hour versions are not counted as additional pollutants; the comparisons use the hourly series described above.'),
 tags$a(href='https://www.ccnd-air.com/Documents/','CCND source documents'),' · ',downloadButton('ccnd_benzene_native_export','Download original benzene reports'),' ',downloadButton('ccnd_benzene_hourly_export','Download hourly benzene summaries')))
register_overview<-function(input,output,session){
 result<-session$userData$findings_result
 observeEvent(input$overview_network,{
  n<-input$overview_network
  choices<-if(n=='CDPHE mobile')paste(gsub('_',' ',mobile_pollutants),'ppb',sep=' | ') else {d<-series_catalog[series_catalog$network==n,];unique(paste(d$pollutant,d$unit,sep=' | '))}
  old<-isolate(input$overview_measure);updateSelectInput(session,'overview_measure',choices=choices,selected=if(length(old)&&old%in%choices)old else choices[1])
 })
 observeEvent(list(input$overview_network,input$overview_measure),{
  req(input$overview_network,input$overview_measure)
  d<-unique(paste(series_catalog$network,series_catalog$pollutant,series_catalog$unit,sep=' | '));mobile<-paste('CDPHE mobile',paste(gsub('_',' ',mobile_pollutants),'ppb',sep=' | '),sep=' | ')
  key<-paste(input$overview_network,input$overview_measure,sep=' | ');req(key%in%c(d,mobile));updateSelectInput(session,'finding_group',choices=c(d,mobile),selected=key)
 })
 group<-reactive({
  s<-result()$status;key<-if(is.null(input$finding_group))'Love My Air | PM2.5 AQI | AQI' else input$finding_group
  s<-s[paste(s$network,s$pollutant,s$unit,sep=' | ')==key,];if(nrow(s))return(s)
  d<-series_catalog[paste(series_catalog$network,series_catalog$pollutant,series_catalog$unit,sep=' | ')==key,];if(!nrow(d))return(d)
  d$site<-d$station;d$end<-max(as.Date(d$last));days<-if(is.null(input$finding_days))7L else as.integer(input$finding_days);d$start<-d$end-days+1L;d
 })
 points<-reactive({s<-group();p<-result()$points;p<-p[p$id%in%s$id,];if(nrow(p)||!nrow(s))return(p);d<-observations[observations$id%in%s$id&observations$date>=s$start[1]&observations$date<=s$end[1],];d$screen_value<-d$value;d$flagged<-rep(NA,nrow(d));d})
 timezone<-reactive(if(is.null(input$finding_timezone))'America/Denver' else input$finding_timezone)
 windows<-reactive({w<-network_elevation_windows(points());if(nrow(w))w<-w[order(-w$max_sites,-w$peak),];w})
 output$overview_networks<-renderTable({d<-do.call(rbind,lapply(split(series_catalog,series_catalog$network),function(x)data.frame(Network=x$network[1],Pollutants=paste(sort(unique(x$pollutant)),collapse=', '),First=min(x$first),Last=max(x$last))));rbind(d,data.frame(Network='CDPHE mobile',Pollutants=paste(gsub('_',' ',mobile_pollutants),collapse=', '),First=min(mobile_data$date),Last=max(mobile_data$date)))})
 output$overview_period<-renderUI({s<-group();req(nrow(s));p(strong(paste(s$network[1],'·',s$pollutant[1],'·',s$unit[1])),br(),paste('Showing',s$start[1],'to',s$end[1],'. These are saved historical records, not current conditions.'))})
 output$overview_cards<-renderUI({s<-group();req(nrow(s));if(!'assessed'%in%names(s))return(card(h3('Samples and daily summaries'),p('These measurements are collected or summarized by reporting date. The chart shows available values; automatic hourly event findings do not apply. Fenceline values include detected readings only, and missing or censored values are not zero.')));p<-points();good<-p[is.finite(p$screen_value),];top<-if(nrow(good))good[which.max(good$screen_value),] else NULL;w<-windows();n<-sum(s$assessed)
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
 z<-reactive({s<-group();req(nrow(s));ids<-intersect(input$overview_sites,s$id);validate(need(length(ids)>0,'Choose one or more monitors.'));network_matrix(ids,s$start[1],s$end[1],daily=any(series_catalog$interval[match(ids,series_catalog$id)]=='daily'),exclude_censored=FALSE)})
 output$overview_chart_ui<-renderUI(plotOutput('overview_series',height=paste0(if(identical(input$overview_plot_style,'panels'))max(450,ceiling(length(input$overview_sites)/2)*210) else 420+ceiling(length(input$overview_sites)/2)*20,'px')))
 output$overview_series<-renderPlot(plot_network_series(z(),if(is.null(input$overview_plot_style))'overlay' else input$overview_plot_style,timezone()),res=110)
 output$overview_chart_method<-renderText({s<-group();req(nrow(s));paste('Methods:',paste(unique(series_catalog$method[series_catalog$id%in%s$id]),collapse='; '),'. Shared clock labels do not guarantee identical averaging windows.')})
 observeEvent(input$overview_coverage,{updateTabsetPanel(session,'view',selected='Explore');updateSelectInput(session,'explore_view',selected='map');updateRadioButtons(session,'master_mode',selected='coverage');updateDateRangeInput(session,'master_dates',start=min(master_daily$date),end=max(master_daily$date));updateCheckboxGroupInput(session,'master_networks',selected=master_networks)})
 observeEvent(input$overview_episode,{w<-windows();req(nrow(w));s<-group();s<-s[s$id==w$peak_id[1],];e<-data.frame(network=s$network,id=s$id,site=s$site);open_event_from_finding(input,session,e,s,timezone())})
 observeEvent(input$overview_multi,{s<-group();p<-points();p<-p[is.finite(p$screen_value),];req(nrow(p));s<-s[s$id==p$id[which.max(p$screen_value)],];e<-data.frame(network=s$network,id=s$id,site=s$site);open_event_from_finding(input,session,e,s,timezone(),detail='Multiple pollutants')})
 observeEvent(input$overview_compare,{s<-group();req(nrow(s));open_network_comparison(session,s$pollutant[1],s$unit[1],s$start[1],s$end[1],daily=any(series_catalog$interval[match(s$id,series_catalog$id)]=='daily'))})
 observeEvent(input$overview_model,{updateTabsetPanel(session,'view',selected='Compare');updateRadioButtons(session,'compare_view',selected='model')})
 observeEvent(input$overview_rules,{updateTabsetPanel(session,'view',selected='Data & methods');updateSelectInput(session,'data_view',selected='regulations')})
 open_mobile<-function(compare=TRUE){
  p<-if(identical(input$overview_network,'CDPHE mobile'))gsub(' ','_',strsplit(input$overview_measure,' | ',fixed=TRUE)[[1]][1]) else 'Benzene'
  if(compare){updateTabsetPanel(session,'view',selected='Compare');updateRadioButtons(session,'compare_view',selected='mobile');updateSelectInput(session,'mc_pollutant',selected=p)}else{updateTabsetPanel(session,'view',selected='Explore');updateSelectInput(session,'explore_view',selected='mobile');updateSelectInput(session,'mobile_pollutant',selected=p)}
 }
 observeEvent(input$overview_mobile,open_mobile());observeEvent(input$overview_mobile_compare,open_mobile());observeEvent(input$overview_mobile_explore,open_mobile(FALSE))
 output$ccnd_all_hourly_export<-downloadHandler(function()'CCND_all_pollutants_hourly.csv',function(file)write.csv(observations[observations$network=='CCND',],file,row.names=FALSE,na=''))
 output$ccnd_native_export<-downloadHandler(function()paste0('CCND_',input$ccnd_native_compound,'_native.csv'),function(file){req(input$ccnd_native_compound%in%c('benzene','CO','NO2','SO2','tVOC','Toluene','Ethylbenzene','Xylenes'));write.csv(readRDS(paste0('data/ccnd_',input$ccnd_native_compound,'_native.rds')),file,row.names=FALSE,na='')})
 output$ccnd_benzene_native_export<-downloadHandler(function()'ccnd_benzene_original_reports.csv',function(file)write.csv(readRDS('data/ccnd_benzene_native.rds'),file,row.names=FALSE,na=''))
 output$ccnd_benzene_hourly_export<-downloadHandler(function()'ccnd_benzene_hourly_summaries.csv',function(file)write.csv(readRDS('data/ccnd_benzene_hourly.rds'),file,row.names=FALSE,na=''))
}
