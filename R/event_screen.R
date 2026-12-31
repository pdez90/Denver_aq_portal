# A statistical anomaly and a health reference crossing are different tests.
screen_series<-function(d,start,end,method='percentile',percentile=.99,k=3,baseline_days=30,minimum=72,reference=NULL,custom=NA_real_,health_id='auto'){
 start<-as.Date(start);end<-as.Date(end);stopifnot(start<=end,percentile>0,percentile<1,k>0,baseline_days>0,minimum>=2)
 d$screen_value<-d$value
 # Detection-only daily medians are not an unbiased background distribution.
 d$screen_value[d$censored>0]<-NA_real_
 d$reference_value<-NA_real_
 if(!is.null(reference)){
  stopifnot(d$unit[1]==reference$unit[1],d$pollutant[1]==reference$pollutant[1],d$interval[1]==reference$interval[1])
  j<-match(d$time,reference$time);r<-reference$value[j];r[!is.na(j)&reference$censored[j]>0]<-NA_real_
  d$reference_value<-r;d$screen_value<-d$screen_value-r
 }
 base<-d$date>=as.character(start-baseline_days)&d$date<as.character(start)&is.finite(d$screen_value)
 n<-sum(base);days<-length(unique(d$date[base]));x<-d$screen_value[base]
 minimum_days<-if(d$interval[1]=='hourly')3L else min(14L,minimum)
 threshold<-NA_real_;reason<-''
 if(method=='health'){
  h<-health_reference_for(d,health_id);threshold<-h$threshold;if(!is.finite(threshold))reason<-h$note
 }else if(method=='custom')threshold<-custom
 else if(n<minimum||days<minimum_days)reason<-paste('Insufficient preceding baseline:',n,'finite points across',days,'dates; requires',minimum,'points and',minimum_days,'dates.')
 else if(method=='percentile')threshold<-as.numeric(quantile(x,percentile,type=7))
 else if(method=='sd'){
  scale<-sd(x);if(is.finite(scale)&&scale>0)threshold<-mean(x)+k*scale else reason<-'Baseline spread is zero or undefined; deviation screening is not assessed.'
 }else if(method=='mad'){
  scale<-mad(x,constant=1.4826);if(is.finite(scale)&&scale>0)threshold<-median(x)+k*scale else reason<-'Baseline robust spread is zero or undefined; deviation screening is not assessed.'
 }
 d<-d[d$date>=as.character(start)&d$date<=as.character(end),]
 d$threshold<-rep(threshold,nrow(d));d$flagged<-ifelse(is.finite(d$screen_value)&is.finite(threshold),d$screen_value>threshold,NA)
 if(!nrow(d)||!any(is.finite(d$screen_value)))reason<-'No eligible measurements for this selection. Missing, censored or non-overlapping data are unassessed, not evidence of clean air.'
 flagged<-d[which(d$flagged),];episodes<-data.frame(start=character(),end=character(),points=integer(),peak=numeric())
 if(nrow(flagged)){
  step<-if(flagged$interval[1]=='daily')86400 else 3600
  group<-cumsum(c(TRUE,diff(as.numeric(as.POSIXct(flagged$time,tz='UTC')))>step*1.5))
  episodes<-do.call(rbind,lapply(split(flagged,group),function(x)data.frame(start=x$time[1],end=tail(x$time,1),points=nrow(x),peak=max(x$screen_value))))
 }
 list(data=d,episodes=episodes,baseline_n=n,baseline_days=days,baseline_start=start-baseline_days,baseline_end=start-1,threshold=threshold,reason=reason,health=if(method=='health')h else NULL)
}
event_ui<-card(h3('High readings: choose what “high” means'),
 p('Choose a network, site and pollutant, then enter the dates you want to investigate. Definition of high lets you compare readings with earlier measurements, a published health reference, or a threshold you enter yourself. A flag is a reason to look more closely; it does not identify a source or prove a regulatory violation.'),
 div(class='notice','This view checks saved measurements when you change the settings. It does not send alerts or check for new data in the background. Last 7 or 30 calendar days counts back from today and may include dates with no saved readings. Choose Latest available 7 days to start with the most recent week in the selected record.'),
 fluidRow(column(4,selectInput('screen_network','Network',unique(series_catalog$network),'CCND')),
 column(8,selectizeInput('screen_id','Site / pollutant',NULL))),
 fluidRow(column(6,dateRangeInput('screen_dates','Custom period to screen — type or choose any dates',start='2026-03-25',end='2026-03-31')),
 column(6,selectInput('screen_average','Averaging',c('Native interval'='native','Daily mean (hourly series: ≥18 values)'='daily')))),
 actionButton('screen_week','Last 7 calendar days'),' ',actionButton('screen_month','Last 30 calendar days'),' ',actionButton('screen_latest','Latest available 7 days'),' ',actionButton('screen_day','Latest available day'),
 textOutput('screen_available'),actionButton('screen_all_monitors','See this pollutant at multiple monitors'),selectInput('screen_timezone','High-readings chart and episode times',c('Denver local time (MST / MDT)'='America/Denver','UTC'='UTC')),
 tags$details(tags$summary('Advanced screening settings: thresholds and background'),
 fluidRow(column(6,selectInput('screen_method','Definition of high',c('Above historical percentile'='percentile','Above mean + k standard deviations'='sd','Above median + k robust deviations (MAD)'='mad','Health reference / published AQI category'='health','User-defined concentration/index threshold'='custom'))),
 column(3,conditionalPanel("input.screen_method == 'percentile'",selectInput('screen_percentile','Historical percentile',c('90th'=.90,'95th'=.95,'99th'=.99),selected=.99))),
 column(3,conditionalPanel("input.screen_method == 'sd' || input.screen_method == 'mad'",numericInput('screen_k','Number of deviations (k)',3,min=1,max=10,step=.5)))),
 conditionalPanel("input.screen_method == 'percentile' || input.screen_method == 'sd' || input.screen_method == 'mad'",fluidRow(column(6,numericInput('screen_baseline','Preceding baseline days',30,min=3,max=365)),column(6,numericInput('screen_minimum','Minimum baseline points',72,min=2,max=8760))),
 selectInput('screen_background','Statistical background',c('This site’s preceding history'='own','First subtract a reference site at each matching time'='reference')),
 conditionalPanel("input.screen_background == 'reference'",selectizeInput('screen_reference','Reference series (same pollutant, units and interval)',NULL))),
 conditionalPanel("input.screen_method == 'health'",selectInput('screen_health','Published reference',health_choices('PM2.5')),actionButton('screen_health_catalog','Compare health references and standards')),
 conditionalPanel("input.screen_method == 'custom'",numericInput('screen_custom','User-defined threshold (selected units)',10)),
 conditionalPanel("input.screen_method == 'percentile'",p('A percentile compares each reading with earlier readings in the baseline period. For example, the 90th percentile is the level at or below which about 90% of those earlier readings fall. Crossing it means unusually high relative to that history, not a 90% chance of harm.')),
 conditionalPanel("input.screen_method == 'sd' || input.screen_method == 'mad'",p('These methods compare readings with the earlier baseline and allow for its usual spread. Increasing k raises the threshold. The median-based MAD method is less affected by a few very large baseline readings.')),
 conditionalPanel("input.screen_method == 'health'",p('Choose a published reference. The portal checks whether the pollutant, units and averaging period match the selected measurements. A reference that does not match is left unassessed.'))
 ),
 tags$details(tags$summary('How the statistical baseline is chosen'),p('The baseline is the earlier period used to describe what was usual at this site. If a screen says there is not enough baseline data, choose a later period within the archive or check the available dates.'),
 p('Baseline dates always precede the selected period. Hourly statistical screens need at least three baseline dates; daily screens need at least 14 dates (or the chosen point minimum if lower). Baselines should represent comparable season, hour and weather. k standard deviations is an exploratory threshold, not a plume probability; air pollution is often skewed and autocorrelated. MAD is less sensitive to extreme baseline readings.')),
 textOutput('screen_current'),p('Open Advanced screening settings to change the threshold or background comparison.'),
 p('Use High readings to review the chart and episodes. Timing & wind shows when high readings occurred and the accompanying weather. Multiple pollutants checks whether pollutants at the selected site were elevated together.'),
 tabsetPanel(id='screen_detail_view',
 tabPanel('High readings',textOutput('screen_effective'),textOutput('screen_status'),tableOutput('screen_summary'),plotOutput('screen_plot',height='300px'),
 p('Orange points cross the selected threshold; gray/missing points are not assumed safe. When a reference is selected, the chart is the site-minus-reference difference and the threshold applies to that difference. A reference monitor is not automatically regional background or upwind.'),
 h3('Flagged episodes'),tableOutput('screen_episodes'),downloadButton('screen_export','Download screen and baseline settings')),
 tabPanel('Timing & wind',event_patterns_ui),tabPanel('Multiple pollutants',multi_event_ui)),
 tags$details(tags$summary('Health references and limits'),
 p('PM2.5: a daily concentration above 35 µg/m³ is shown as a screening-level reference crossing. At least 18 hourly values are required. EPA’s 24-hour standard uses the three-year average of annual 98th-percentile daily concentrations at eligible regulatory monitors; a single day at a community sensor does not determine attainment. The annual 9 µg/m³ benchmark must not be applied to individual hours.'),
 p('Love My Air: its published PM2.5 AQI greater than 100 enters the Unhealthy for Sensitive Groups-or-higher range. This uses the provider’s AQI/NowCast; it is not recalculated from concentration. AQI daily averages are not assigned health categories. CCND H2S also supports the OEHHA acute reference and California hourly standard. Open Compare health references for their units, conversion and scope.'),
 tags$a(href='https://www.epa.gov/criteria-air-pollutants/naaqs-table','EPA ambient standards'),' · ',tags$a(href='https://www.airnow.gov/aqi/aqi-basics/','AirNow AQI categories')))
register_event_screen<-function(input,output,session){
 screen_tz<-reactive(if(is.null(input$screen_timezone))'America/Denver' else input$screen_timezone)
 output$screen_current<-renderText({req(input$screen_method);switch(input$screen_method,percentile=paste('Active screen: above the',paste0(as.numeric(input$screen_percentile)*100,'th'),'percentile of the preceding',input$screen_baseline,'days.'),sd=paste('Active screen: baseline mean plus',input$screen_k,'standard deviations.'),mad=paste('Active screen: baseline median plus',input$screen_k,'robust deviations.'),health='Active screen: selected published health reference; compatibility is checked below.',custom=paste('Active screen: user-defined threshold',input$screen_custom,'in the selected units.'))})
 observeEvent(input$screen_network,{d<-series_catalog[series_catalog$network==input$screen_network,];preferred<-d$id[d$station=='CM2'&d$pollutant=='PM2.5'];if(input$screen_network=='Love My Air')preferred<-d$id[d$station=='Bruce Randolph M&H'];old<-isolate(input$screen_id);pending<-session$userData$screen_pending;session$userData$screen_pending<-NULL;updateSelectizeInput(session,'screen_id',choices=series_choices(d),selected=if(length(pending)&&pending %in% d$id)pending else if(length(old)&&old %in% d$id)old else if(length(preferred))preferred[1] else d$id[1],server=TRUE)})
 meta<-reactive({req(input$screen_id %in% series_catalog$id);series_catalog[match(input$screen_id,series_catalog$id),]})
 observeEvent(input$screen_all_monitors,{m<-meta();req(length(input$screen_dates)==2);open_network_comparison(session,m$pollutant,m$unit,input$screen_dates[1],input$screen_dates[2],m$interval=='daily'||identical(input$screen_average,'daily'))})
 observeEvent(input$screen_id,{m<-meta();updateSelectInput(session,'screen_health',choices=health_choices(m$pollutant),selected='auto');d<-series_catalog[series_catalog$unit==m$unit&series_catalog$pollutant==m$pollutant&series_catalog$interval==m$interval&series_catalog$id!=m$id,];updateSelectizeInput(session,'screen_reference',choices=series_choices(d),server=TRUE);updateNumericInput(session,'screen_minimum',value=if(m$interval=='daily')14 else 72)})
 observeEvent(list(input$screen_id,input$screen_average),{m<-meta();updateNumericInput(session,'screen_minimum',value=if(m$interval=='daily'||identical(input$screen_average,'daily'))14 else 72)})
 observeEvent(input$screen_week,{today<-as.Date(Sys.time(),tz='America/Denver');updateDateRangeInput(session,'screen_dates',start=today-6,end=today)})
 observeEvent(input$screen_month,{today<-as.Date(Sys.time(),tz='America/Denver');updateDateRangeInput(session,'screen_dates',start=today-29,end=today)})
 latest<-function(n){d<-get_series(meta()$id);good<-d$date[is.finite(d$value)];if(length(good)){last<-as.Date(max(good));updateDateRangeInput(session,'screen_dates',start=last-n+1,end=last)}else showNotification('No screened numeric readings at this site.',type='warning')}
 observeEvent(input$screen_latest,latest(7));observeEvent(input$screen_day,latest(1))
 output$screen_available<-renderText({m<-meta();paste('Loaded coverage:',m$first,'to',m$last,';',m$valid,'finite readings;',m$unit,';',m$method,'. Choose latest available dates if calendar periods are empty.')})
 result<-reactive({m<-meta();req(length(input$screen_dates)==2,input$screen_method,input$screen_average,input$screen_background,input$screen_percentile,input$screen_k,input$screen_minimum,input$screen_baseline)
  validate(need(input$screen_dates[2]>=input$screen_dates[1],'End date must follow start date.'))
  daily<-input$screen_average=='daily'||(input$screen_method=='health'&&m$pollutant=='PM2.5'&&m$unit=='ug/m3')
  d<-get_series(m$id,daily);ref<-NULL
  if(input$screen_background=='reference'&&input$screen_method %in% c('percentile','sd','mad')){
   validate(need(input$screen_reference %in% series_catalog$id,'Choose a compatible reference series.'));ref<-get_series(input$screen_reference,daily)
   validate(need(ref$unit[1]==d$unit[1]&&ref$pollutant[1]==d$pollutant[1]&&ref$interval[1]==d$interval[1],'Reference units, pollutant and interval must match.'))
  }
  screen_series(d,input$screen_dates[1],input$screen_dates[2],input$screen_method,as.numeric(input$screen_percentile),input$screen_k,input$screen_baseline,input$screen_minimum,ref,input$screen_custom,if(is.null(input$screen_health))'auto' else input$screen_health)
 })
 register_event_patterns(input,output,session,result,meta)
 output$screen_effective<-renderText({m<-meta();if(identical(input$screen_method,'health'))result()$health$note else paste('Screening units:',m$unit,paste('. Hourly episode times:',screen_tz(),'; daily series retain source reporting dates. Downloads preserve UTC matching keys.'))})
 output$screen_status<-renderText({r<-result();if(nzchar(r$reason))r$reason else paste(sum(r$data$flagged,na.rm=TRUE),'flagged points in',nrow(r$episodes),'episodes. These are screening results; inspect instrument flags, neighboring sites, wind and source records before interpretation.')})
 output$screen_summary<-renderTable({r<-result();d<-data.frame(Threshold=r$threshold,Units=meta()$unit,Averaging=if(nrow(r$data))r$data$interval[1] else 'No selected records',Eligible_points=sum(is.finite(r$data$screen_value)),Unassessed_points=sum(is.na(r$data$flagged)));if(input$screen_method%in%c('percentile','sd','mad'))d<-cbind(d,data.frame(Baseline_points=r$baseline_n,Baseline_dates=r$baseline_days,Baseline_start=as.character(r$baseline_start),Baseline_end=as.character(r$baseline_end)));d},digits=3,na='Not assessed')
 output$screen_plot<-renderPlot({r<-result();d<-r$data;validate(need(nrow(d)>0&&any(is.finite(d$screen_value)),r$reason));t<-as.POSIXct(d$time,tz='UTC');if(d$interval[1]!='daily')attr(t,'tzone')<-screen_tz();par(mar=c(4,4.5,1,1));plot(t,d$screen_value,type='o',pch=16,cex=.8,lwd=1.5,col='#087f78',xlab=if(d$interval[1]=='daily')'Source reporting date' else screen_tz(),ylab=meta()$unit,ylim=range(c(d$screen_value,r$threshold),finite=TRUE),bty='l');if(is.finite(r$threshold))abline(h=r$threshold,lty=2,col='#ba6c22');points(t[which(d$flagged)],d$screen_value[which(d$flagged)],col='#ba6c22',pch=16)})
 output$screen_episodes<-renderTable({r<-result();d<-r$episodes;if(nrow(d)&&nrow(r$data)&&r$data$interval[1]=='hourly'){d$start<-display_time(d$start,screen_tz());d$end<-display_time(d$end,screen_tz())};head(d[order(-d$peak),],100)},digits=3)
 output$screen_export<-downloadHandler(function()'event_screen.csv',function(file){r<-result();d<-r$data;d$display_time<-if(nrow(d)&&d$interval[1]=='hourly')display_time(d$time,screen_tz()) else d$date;d$display_timezone<-rep(if(nrow(d)&&d$interval[1]=='hourly')screen_tz() else 'Source reporting date',nrow(d));d$screen_method<-rep(input$screen_method,nrow(d));d$percentile<-rep(input$screen_percentile,nrow(d));d$k<-rep(input$screen_k,nrow(d));d$baseline_start<-rep(as.character(r$baseline_start),nrow(d));d$baseline_end<-rep(as.character(r$baseline_end),nrow(d));d$baseline_points<-rep(r$baseline_n,nrow(d));d$minimum_baseline_points<-rep(input$screen_minimum,nrow(d));d$reference_id<-rep(if(input$screen_background=='reference'&&input$screen_method %in% c('percentile','sd','mad'))input$screen_reference else '',nrow(d));if(!is.null(r$health)){d$health_reference_id<-rep(r$health$id,nrow(d));d$health_reference_note<-rep(r$health$note,nrow(d));d$health_reference_url<-rep(r$health$url,nrow(d))};write.csv(d,file,row.names=FALSE,na='')})
}
