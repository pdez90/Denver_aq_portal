# Findings are recomputed from the loaded archive, never from headline record counts.
# No live-data, notification, source-attribution or health-risk inference is made.
coverage_counts<-function(d){
 do.call(rbind,lapply(split(d,d$network),function(x)data.frame(
  Network=x$network[1],`First record`=min(x$date),`Latest record`=max(x$date),
  `Locations / route cells`=length(unique(x$location)),`Source records`=sum(x$records),
  `Numeric values used`=sum(x$numeric_records),check.names=FALSE)))
}
archive_coverage<-coverage_counts(master_daily)
fence_audit<-rbind(readRDS('data/fenceline_daily_q1.rds'),readRDS('data/fenceline_daily.rds'))
fenceline_breakdown<-function(d){
 stopifnot(all(d$source_records==d$detected_records+d$below_detection_records+d$missing_or_other_flags))
 out<-data.frame(Classification=c('Detected numeric values','Below detection limits','Missing or other flags'),
  Records=c(sum(d$detected_records),sum(d$below_detection_records),sum(d$missing_or_other_flags)))
 out$Percent<-round(100*out$Records/sum(out$Records),2);out
}
fence_breakdown<-fenceline_breakdown(fence_audit)
mobile_cells<-master_daily[grepl('CDPHE mobile',master_daily$network),]
archive_metrics<-div(class='metrics home-metrics',
 metric(format(sum(master_daily$records),big.mark=','),'Source pollutant records'),
 metric(format(length(unique(paste(mobile_cells$lat,mobile_cells$lon))),big.mark=','),'Distinct mobile map cells'),
 metric(sum(archive_coverage$`Locations / route cells`[!grepl('mobile',archive_coverage$Network)]),'Fixed / fenceline locations'),
 metric(nrow(archive_coverage),'Monitoring categories'))
archive_dates<-div(class='coverage-strip',strong('Latest loaded dates: '),paste(paste(sub(' \\(.*','',archive_coverage$Network),archive_coverage$`Latest record`,sep=' · '),collapse='  |  '))

# Use one common latest date per network so coincident events share the same window.
# All thresholds use a separate, selected preceding baseline and strict >95th percentile.
build_findings<-function(obs,days=7L,baseline_days=30L){
 stopifnot(days%in%c(7L,30L),baseline_days%in%c(30L,60L,90L))
 hourly<-obs[obs$interval=='hourly',];pieces<-list();status<-list();episodes<-list();gaps<-list()
 for(network in unique(hourly$network)){
  nd<-hourly[hourly$network==network,];finite<-is.finite(nd$value)&nd$censored==0
  if(!any(finite))next
  end<-as.Date(max(nd$date[finite]));start<-end-days+1
  for(id in unique(nd$id)){
   d<-nd[nd$id==id,];d<-d[order(d$time),]
   r<-screen_series(d,start,end,percentile=.95,baseline_days=baseline_days,minimum=72)
   x<-r$data;pieces[[id]]<-x
   status[[id]]<-data.frame(id=id,network=network,site=d$station[1],pollutant=d$pollutant[1],unit=d$unit[1],
    start=as.character(start),end=as.character(end),baseline_start=as.character(r$baseline_start),baseline_end=as.character(r$baseline_end),
    baseline_points=r$baseline_n,baseline_observed_days=r$baseline_days,baseline_requested_days=baseline_days,assessed=sum(!is.na(x$flagged)),high=sum(x$flagged,na.rm=TRUE),threshold=r$threshold,
    status=if(nzchar(r$reason))r$reason else 'Assessed')
   e<-r$episodes
   if(nrow(e)){e$peak_time<-vapply(seq_len(nrow(e)),function(i){y<-x[x$time>=e$start[i]&x$time<=e$end[i]&is.finite(x$screen_value),];y$time[which.max(y$screen_value)]},character(1));e$id<-id;e$network<-network;e$site<-d$station[1];e$pollutant<-d$pollutant[1];e$unit<-d$unit[1];e$threshold<-r$threshold;episodes[[id]]<-e}
   v<-x$time[is.finite(x$screen_value)];hours<-sort(unique(as.numeric(as.POSIXct(v,tz='UTC'))))
   gaps[[id]]<-data.frame(Network=network,Site=d$station[1],Pollutant=d$pollutant[1],From=as.character(start),To=as.character(end),
    `Usable records`=length(hours),`Dates with readings`=length(unique(x$date[is.finite(x$screen_value)])),
    `Longest interval between readings (hours)`=if(length(hours)>1)max(diff(hours))/3600 else NA_real_,check.names=FALSE)
  }
 }
 bind<-function(x)if(length(x))do.call(rbind,x) else data.frame()
 list(points=bind(pieces),status=bind(status),episodes=bind(episodes),gaps=bind(gaps))
}
# Match exact UTC labels, and count assessed as well as high sites/pollutants.
coincident_findings<-function(points,kind=c('sites','pollutants')){
 kind<-match.arg(kind);if(!nrow(points))return(data.frame())
 p<-points[!is.na(points$flagged),];if(!nrow(p))return(data.frame())
 key<-if(kind=='sites')paste(p$network,p$pollutant,p$unit,p$time,sep='|') else paste(p$network,p$station,p$time,sep='|')
 rows<-lapply(split(p,key),function(x){
  label<-if(kind=='sites')x$station else x$pollutant
  high<-unique(label[x$flagged]);assessed<-unique(label)
  if(length(high)<2)return(NULL)
  data.frame(Network=x$network[1],`UTC time`=x$time[1],Context=if(kind=='sites')paste(x$pollutant[1],x$unit[1]) else x$station[1],
   `Elevated together`=paste(high,collapse=', '),`High count`=length(high),`Assessed count`=length(assessed),check.names=FALSE)
 })
 rows<-Filter(Negate(is.null),rows);if(length(rows))do.call(rbind,rows) else data.frame()
}
persistent_findings<-function(points){
 p<-points[is.finite(points$screen_value),];if(!nrow(p))return(data.frame())
 groups<-split(p,paste(p$network,p$pollutant,p$unit,sep=' | '));rows<-list()
 for(g in names(groups)){
  d<-groups[[g]];counts<-table(d$id);ids<-names(counts)[counts>=24]
  if(length(ids)<4)next
  times<-sort(unique(d$time));m<-matrix(NA_real_,length(times),length(ids),dimnames=list(times,ids))
  for(j in seq_along(ids)){x<-d[d$id==ids[j],];m[match(x$time,times),j]<-x$screen_value}
  peer<-peer_decomposition(m,fraction=1,minimum_peers=3)
  for(j in seq_along(ids)){
   x<-d[d$id==ids[j],];v<-peer$departure[,j];ok<-is.finite(v);n<-sum(ok)
   if(n<24)next
   rows[[ids[j]]]<-data.frame(id=ids[j],Group=g,Site=x$station[1],`Matched hours`=n,`Other sites required`=length(ids)-1,
    `Median site minus peers`=median(v[ok]),`Hours above peers (%)`=100*mean(v[ok]>0),check.names=FALSE)
  }
 }
 if(length(rows))do.call(rbind,rows) else data.frame()
}
findings_ui<-card(h3('What do the measurements show together?'),
 p('These findings are calculated from the saved archive when this app starts or you change the analysis window. Each network uses its own latest available dates. They are starting points for investigation, not live alerts or identified pollution sources.'),
 fluidRow(column(5,selectInput('finding_days','Analysis window',c('Latest available 7 days'=7,'Latest available 30 days'=30))),
 column(7,selectInput('finding_group','Network and measurement',NULL))),
 fluidRow(column(6,selectInput('finding_baseline','Preceding baseline',c('30 days'=30,'60 days'=60,'90 days'=90))),column(6,selectInput('finding_timezone','Display times',c('Denver local time (MST / MDT)'='America/Denver','UTC'='UTC')))),
 uiOutput('finding_summary'),
 h3('Station-specific episodes to investigate'),p('Each episode joins consecutive high hourly readings at one station, using its selected preceding baseline. The table shows up to six episodes and orders peaks only within the selected network, pollutant and units.'),
 tableOutput('finding_episodes'),selectInput('finding_episode','Choose an episode to investigate',NULL),actionButton('finding_open','Open episode, timing and wind'),
 h3('Shared elevation windows'),textOutput('finding_window_summary'),tableOutput('finding_windows'),p('A shared window joins consecutive hourly labels with at least two high sites for the same pollutant and units. It is a descriptive time grouping, not a confirmed independent atmospheric event. Missing data can split windows; separate sources can overlap.'),
 h3('Did other monitors rise together?'),textOutput('finding_shared_summary'),tags$details(tags$summary('See coincident sites and time labels'),tableOutput('finding_shared')),
 p('Tables show up to 15 coincident time labels; download the readings for the complete results. Counts include only sites with an assessable baseline and a reading at the same UTC label. This tests a shared pattern within a network, not a citywide or regional pollution contribution.'),
 h3('Did different pollutants rise together?'),textOutput('finding_multi_summary'),tags$details(tags$summary('See pollutants, sites and time labels'),tableOutput('finding_multi')),
 p('Each pollutant must exceed its own historical threshold at the same site and UTC label. For CCND, H2S rolling-hour values and PM2.5 hourly blocks have different temporal support. Coincidence does not establish a single plume or source.'),
 h3('Which sites stayed above their peers?'),textOutput('finding_peer_summary'),tags$details(tags$summary('See every site’s matched differences'),tableOutput('finding_persistent')),actionButton('finding_compare','Explore all-site patterns'),
 p('The reference is the median of all other eligible sites in the same network and measurement group. At least three peers and 24 matched hours are required; all selected peers must be present. Positive differences may reflect local conditions, instrument bias or siting. They are not source fractions. AQI differences are index points.'),
 h3('Where are the records incomplete?'),textOutput('finding_gap_summary'),tags$details(tags$summary('See record counts and intervals by site'),tableOutput('finding_gaps')),
 p('These are gaps in the imported archive, not confirmed monitor outages. The longest interval uses consecutive usable records within the selected window; it does not measure missing time before the first or after the last reading. Sparse sampling, missing exports and telemetry can all produce gaps.'),
 div(class='notice',strong('Facility notifications: not assessed. '),'No time-stamped notification archive is loaded. We cannot distinguish episodes with notifications from episodes without notifications.'),
 tags$details(tags$summary('Compare 30-, 60- and 90-day baselines'),p('The screen window stays fixed. Longer requested baselines may extend beyond the archive; check the actual observed dates and points. Results with too little baseline remain unassessed. This table is a sensitivity check, not a significance test.'),tableOutput('finding_sensitivity')),
 tags$details(tags$summary('Methods, exclusions and reproducible results'),
 p('Hourly CCND and Love My Air series are screened using at least 72 valid baseline readings across at least three dates. The baseline precedes the entire analysis window, so selected high readings never raise their own threshold. Missing and censored values are unassessed. Ties at the percentile are not flagged. Episodes can recur by chance, and successive values are not independent.'),
 p('Fenceline detection-only daily summaries, intermittent laboratory samples and moving mobile measurements are excluded from this automatic hourly screen. Their sampling and detection limits require separate analyses; they remain available in Explore, Compare and Facilities. This is not a ranking of all pollutants or monitoring networks.'),
 p('The readings download includes every loaded hourly pollutant in the selected network, with baseline settings, so both site and pollutant coincidences can be reproduced.'),tableOutput('finding_status'),downloadButton('finding_export','Download assessed and unassessed readings'),downloadButton('finding_status_export','Download screening settings and coverage')))

about_ui<-card(h3('About this observatory'),
 p(strong('Dr Priyanka deSouza'),br(),'University of Colorado Denver'),
 p('Sole contributor and maintainer. ',tags$a(href='mailto:priyanka.desouza@ucdenver.edu','priyanka.desouza@ucdenver.edu')),
 p('This is an independent research resource, not an official City of Denver, CDPHE or facility service. The affiliation identifies the contributor; it does not imply institutional endorsement. The portal displays saved archives; it does not continuously collect data or send health alerts.'),
 p('Suggested citation: deSouza, Priyanka. Denver Air Quality Observatory. Include the date you accessed the portal and the source dataset, reporting period and downloaded settings used in your analysis.'),
 tags$a(href='https://github.com/pdez90/Denver_aq_portal','Code and reproducible pipeline'),' · ',tags$a(href='https://github.com/pdez90/Denver_aq_portal/issues','Report a problem or suggest an improvement'),
 h3('Where to begin'),p('Overview highlights findings from the saved archive. Explore shows monitoring coverage or measured values. Compare lets you examine individual sites and shared patterns. Events adds thresholds and wind. Facilities connects nearby measurements with public records.'),
 p('A network is a group of monitors. AQI is an index, while concentration measures the amount of a pollutant in air. Stack emissions measure releases from a facility. These quantities are not interchangeable. Blank charts indicate missing coverage, not clean air.'))

register_findings<-function(input,output,session){
 output$home_archive_dates<-renderUI(archive_dates)
 result<-reactive(build_findings(observations,if(is.null(input$finding_days))7L else as.integer(input$finding_days),if(is.null(input$finding_baseline))30L else as.integer(input$finding_baseline)))
 timezone<-reactive(if(is.null(input$finding_timezone))'America/Denver' else input$finding_timezone)
 timed<-function(x)display_time(x,timezone())
 observe({s<-result()$status;choices<-unique(paste(s$network,s$pollutant,s$unit,sep=' | '));old<-isolate(input$finding_group);updateSelectInput(session,'finding_group',choices=choices,selected=if(length(old)&&old%in%choices)old else 'CCND | PM2.5 | ug/m3')})
 chosen<-reactive({req(input$finding_group);s<-result()$status;s[paste(s$network,s$pollutant,s$unit,sep=' | ')==input$finding_group,]})
 points<-reactive({r<-result();s<-chosen();r$points[r$points$id%in%s$id,]})
 episodes<-reactive({e<-result()$episodes;s<-chosen();if(!nrow(e))return(e);e<-e[e$id%in%s$id,];e[order(-e$peak,e$start,e$id),]})
 output$finding_summary<-renderUI({s<-chosen();req(nrow(s));e<-episodes();p<-points();shared<-coincident_findings(p,'sites');assessed<-sum(s$assessed)
  if(!assessed)return(div(class='finding-lead',strong(paste(s$start[1],'to',s$end[1],'· High readings not assessed')),p('There is not enough preceding baseline data for this automatic screen. Zero assessed readings must not be interpreted as zero high events. Check the coverage and screening settings below, or choose another period in Events.')))
  top<-if(nrow(e))paste('The largest flagged peak in this measurement group was',round(e$peak[1],2),e$unit[1],'at',e$site[1],'on',timed(e$peak_time[1]),'.') else 'No readings exceeded the threshold among the assessed records.'
  div(class='finding-lead',strong(paste(s$start[1],'to',s$end[1],'· source reporting dates')),p(paste(sum(s$high),'readings crossed their site-specific 95th percentile in',nrow(e),'station-specific episodes, among',assessed,'assessed readings at',sum(s$assessed>0),'sites.')),p(top),p(paste('A 95th-percentile screen would flag roughly',round(.05*assessed,1),'of these readings if the earlier distribution stayed representative. This is an expected exceedance count, not a false-alarm estimate or a significance test. Ties, changing weather, many comparisons and correlated observations affect it.')),p(paste('At least two monitors were high together at',nrow(shared),'hourly labels.')),p(paste('Requested baseline:',s$baseline_requested_days[1],'days; usable baseline dates per site range from',min(s$baseline_observed_days),'to',max(s$baseline_observed_days),'.')),p(paste('Baseline:',s$baseline_start[1],'to',s$baseline_end[1],'. The threshold describes this archive, not a health standard.')))
 })
 output$finding_episodes<-renderTable({e<-episodes();if(!nrow(e))return(data.frame(Status=if(sum(chosen()$assessed))'No flagged episodes in the assessed records. Check coverage below.' else 'Not assessed: insufficient preceding baseline.'));{d<-head(e[c('site','start','end','points','peak','unit','threshold')],6);d$start<-timed(d$start);d$end<-timed(d$end);setNames(d,c('Site','Start','End','High readings','Peak','Units','95th percentile'))}},digits=3)
 observe({e<-episodes();updateSelectInput(session,'finding_episode',choices=if(nrow(e))setNames(seq_len(nrow(e)),paste(e$site,timed(e$start),'· peak',round(e$peak,2),e$unit)) else character())})
 show_or_note<-function(d,note){if(nrow(d))head(d,15) else data.frame(Status=note)}
 output$finding_window_summary<-renderText({s<-chosen();if(!sum(s$assessed))return('Not assessed: insufficient baseline.');paste(nrow(episodes()),'station-specific episodes include',nrow(network_elevation_windows(points())),'shared elevation windows. These counts describe different things and should not be added together.')})
 output$finding_windows<-renderTable({d<-network_elevation_windows(points());if(!nrow(d))return(data.frame(Status='No shared windows among assessable records.'));d<-d[order(-d$max_sites,-d$peak),];d$start<-timed(d$start);d$end<-timed(d$end);setNames(head(d[c('start','end','hours','max_sites','sites')],8),c('Start','End','Hourly labels','Most sites high together','Sites involved'))})
 output$finding_sensitivity<-renderTable({s<-chosen();req(nrow(s));do.call(rbind,lapply(c(30L,60L,90L),function(b){x<-build_findings(observations,if(is.null(input$finding_days))7L else as.integer(input$finding_days),b)$status;x<-x[x$id%in%s$id,];setNames(x[c('site','baseline_requested_days','baseline_observed_days','baseline_points','threshold','assessed','high','status')],c('Site','Requested days','Observed days','Baseline points','95th percentile','Assessed readings','High readings','Status'))}))},digits=2,na='Not assessed')
 output$finding_shared_summary<-renderText({s<-chosen();req(nrow(s));if(!sum(s$assessed))return('Not assessed: insufficient preceding baseline.');d<-coincident_findings(points(),'sites');paste(nrow(d),'time labels had high readings at two or more assessable sites.')})
 output$finding_multi_summary<-renderText({s<-chosen();req(nrow(s));p<-result()$points;p<-p[p$network==s$network[1],];if(length(unique(p$pollutant))<2)return('Not assessed: this network has only one loaded hourly pollutant.');if(!any(!is.na(p$flagged)))return('Not assessed: insufficient preceding baseline.');d<-coincident_findings(p,'pollutants');paste(nrow(d),'site/time combinations had at least two pollutants above their own thresholds.')})
 output$finding_peer_summary<-renderText({d<-persistent();if(!nrow(d))return('Not assessed: too few simultaneously observed sites.');x<-d[which.max(d$`Median site minus peers`),];s<-chosen();paste(x$Site,'had the highest median site-minus-peer difference in this window:',round(x$`Median site minus peers`,2),s$unit[1],'across',x$`Matched hours`,'matched hours. This is a descriptive comparison, not an attribution.')})
 output$finding_gap_summary<-renderText({s<-chosen();req(nrow(s));g<-result()$gaps;g<-g[g$Network==s$network[1]&g$Pollutant==s$pollutant[1],];p<-g$`Longest interval between readings (hours)`;if(!any(is.finite(p)))return('Not enough consecutive records to calculate an interval.');paste('The longest interval between usable imported readings was',round(max(p,na.rm=TRUE),1),'hours. See the site-level table for coverage.')})
 output$finding_shared<-renderTable(show_or_note(display_coincidences(coincident_findings(points(),'sites'),timezone()),'No simultaneous highs among assessable sites in this selection. This does not rule out a shared episode during missing periods.'))
 output$finding_multi<-renderTable({s<-chosen();req(nrow(s));p<-result()$points;p<-p[p$network==s$network[1],];show_or_note(display_coincidences(coincident_findings(p,'pollutants'),timezone()),'No assessable simultaneous highs across two pollutants at a site. Networks with only one loaded pollutant cannot be assessed.')})
 persistent<-reactive(persistent_findings(points()))
 output$finding_persistent<-renderTable({d<-persistent();if(nrow(d)){d<-d[order(-d$`Median site minus peers`),];d$id<-NULL;d$Group<-NULL};show_or_note(d,'Insufficient simultaneous coverage for a fixed set of at least four sites.')},digits=2)
 output$finding_gaps<-renderTable({s<-chosen();r<-result()$gaps;r<-r[r$Network%in%s$network&r$Site%in%s$site&r$Pollutant%in%s$pollutant,];r$Network<-NULL;r$Pollutant<-NULL;r},digits=1,na='Not assessable')
 output$finding_status<-renderTable(chosen(),digits=3)
 output$finding_export<-downloadHandler(function()'automatic_findings_readings.csv',function(file){selected<-chosen();req(nrow(selected));r<-result();d<-r$points[r$points$network==selected$network[1],];s<-r$status;d<-merge(d,s[c('id','baseline_start','baseline_end','baseline_points','baseline_observed_days','baseline_requested_days')],by='id');d$screen_method<-paste('Above preceding',unique(s$baseline_requested_days),'day 95th percentile; minimum 72 baseline points across 3 dates');d$display_time<-timed(d$time);d$display_timezone<-timezone();write.csv(d,file,row.names=FALSE,na='')})
 output$finding_status_export<-downloadHandler(function()'automatic_findings_settings.csv',function(file)write.csv(chosen(),file,row.names=FALSE,na=''))
 observeEvent(input$finding_open,{
  e<-episodes();i<-suppressWarnings(as.integer(input$finding_episode));req(length(i)==1,!is.na(i),i>=1,i<=nrow(e));e<-e[i,];s<-chosen();s<-s[s$id==e$id,]
  open_event_from_finding(input,session,e,s,timezone())
 })
 observeEvent(input$finding_compare,{s<-chosen();req(nrow(s));updateTabsetPanel(session,'view',selected='Compare');updateRadioButtons(session,'compare_view',selected='network');updateSelectInput(session,'nc_measure',selected=paste(s$pollutant[1],s$unit[1],sep=' | '));updateDateRangeInput(session,'nc_dates',start=s$start[1],end=s$end[1]);updateSelectInput(session,'nc_interval',selected='hourly')})
 output$archive_coverage<-renderTable(archive_coverage,digits=0)
 output$fence_audit<-renderTable(fence_breakdown,digits=2)
 output$fence_audit_export<-downloadHandler(function()'fenceline_record_classification.csv',function(file)write.csv(fence_audit,file,row.names=FALSE,na=''))
 for(key in c('near','compare','events','facilities','coverage','download','findings','about'))local({k<-key;observeEvent(input[[paste0('home_',k)]],{
  destination<-switch(k,near='Explore',compare='Compare',events='Events',facilities='Facilities',coverage='Data & methods',download='Data & methods',findings='Overview',about='Data & methods')
  updateTabsetPanel(session,'view',selected=destination)
  if(k=='near')updateSelectInput(session,'explore_view',selected='map')
  if(k%in%c('coverage','download','about'))updateSelectInput(session,'data_view',selected=if(k=='about')'about' else 'coverage')
  if(k=='compare')updateRadioButtons(session,'compare_view',selected='network')
  if(k=='events')updateSelectInput(session,'event_view',selected='screen')
  if(k=='near')showNotification('Choose a pollutant and dates, then select a nearby marker. Locations without monitors are not assigned an estimated concentration.')
 })})
}
