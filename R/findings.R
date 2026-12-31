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
# All thresholds use a separate, preceding 30-day baseline and strict >95th percentile.
build_findings<-function(obs,days=7L){
 stopifnot(days%in%c(7L,30L))
 hourly<-obs[obs$interval=='hourly',];pieces<-list();status<-list();episodes<-list();gaps<-list()
 for(network in unique(hourly$network)){
  nd<-hourly[hourly$network==network,];finite<-is.finite(nd$value)&nd$censored==0
  if(!any(finite))next
  end<-as.Date(max(nd$date[finite]));start<-end-days+1
  for(id in unique(nd$id)){
   d<-nd[nd$id==id,];d<-d[order(d$time),]
   r<-screen_series(d,start,end,percentile=.95,baseline_days=30,minimum=72)
   x<-r$data;pieces[[id]]<-x
   status[[id]]<-data.frame(id=id,network=network,site=d$station[1],pollutant=d$pollutant[1],unit=d$unit[1],
    start=as.character(start),end=as.character(end),baseline_start=as.character(r$baseline_start),baseline_end=as.character(r$baseline_end),
    baseline_points=r$baseline_n,assessed=sum(!is.na(x$flagged)),high=sum(x$flagged,na.rm=TRUE),threshold=r$threshold,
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
 uiOutput('finding_summary'),
 h3('Episodes to investigate'),p('Episodes join consecutive hourly readings above this site’s preceding 30-day 95th percentile. The table shows up to six episodes and orders peaks only within the selected network, pollutant and units.'),
 tableOutput('finding_episodes'),selectInput('finding_episode','Choose an episode to investigate',NULL),actionButton('finding_open','Open episode, timing and wind'),
 h3('Did nearby monitors rise together?'),textOutput('finding_shared_summary'),tags$details(tags$summary('See coincident sites and time labels'),tableOutput('finding_shared')),
 p('Tables show up to 15 coincident time labels; download the readings for the complete results. Counts include only sites with an assessable baseline and a reading at the same UTC label. This tests a shared pattern within a network, not a citywide or regional pollution contribution.'),
 h3('Did different pollutants rise together?'),textOutput('finding_multi_summary'),tags$details(tags$summary('See pollutants, sites and time labels'),tableOutput('finding_multi')),
 p('Each pollutant must exceed its own historical threshold at the same site and UTC label. For CCND, H2S rolling-hour values and PM2.5 hourly blocks have different temporal support. Coincidence does not establish a single plume or source.'),
 h3('Which sites stayed above their peers?'),textOutput('finding_peer_summary'),tags$details(tags$summary('See every site’s matched differences'),tableOutput('finding_persistent')),actionButton('finding_compare','Explore all-site patterns'),
 p('The reference is the median of all other eligible sites in the same network and measurement group. At least three peers and 24 matched hours are required; all selected peers must be present. Positive differences may reflect local conditions, instrument bias or siting. They are not source fractions. AQI differences are index points.'),
 h3('Where are the records incomplete?'),textOutput('finding_gap_summary'),tags$details(tags$summary('See record counts and intervals by site'),tableOutput('finding_gaps')),
 p('These are gaps in the imported archive, not confirmed monitor outages. The longest interval uses consecutive usable records within the selected window; it does not measure missing time before the first or after the last reading. Sparse sampling, missing exports and telemetry can all produce gaps.'),
 div(class='notice',strong('Facility notifications: not assessed. '),'No time-stamped notification archive is loaded. We cannot distinguish episodes with notifications from episodes without notifications.'),
 tags$details(tags$summary('Methods, exclusions and reproducible results'),
 p('Hourly CCND and Love My Air series are screened using at least 72 valid baseline readings across at least three dates. The baseline precedes the entire analysis window, so selected high readings never raise their own threshold. Missing and censored values are unassessed. Ties at the percentile are not flagged. Episodes can recur by chance, and successive values are not independent.'),
 p('Fenceline detection-only daily summaries, intermittent laboratory samples and moving mobile measurements are excluded from this automatic hourly screen. Their sampling and detection limits require separate analyses; they remain available in Explore, Compare and Facilities. This is not a ranking of all pollutants or monitoring networks.'),
 p('The readings download includes every loaded hourly pollutant in the selected network, with baseline settings, so both site and pollutant coincidences can be reproduced.'),tableOutput('finding_status'),downloadButton('finding_export','Download assessed and unassessed readings'),downloadButton('finding_status_export','Download screening settings and coverage')))

about_ui<-card(h3('About this observatory'),
 p('Created and maintained by Priyanka, the sole contributor. This is an independent research resource, not an official City of Denver, CDPHE or facility service. The portal displays saved archives; it does not continuously collect data or send health alerts.'),
 p('Suggested citation: Priyanka. Denver Air Quality Observatory. Include the date you accessed the portal and the source dataset, reporting period and downloaded settings used in your analysis.'),
 tags$a(href='https://github.com/pdez90/Denver_aq_portal','Code and reproducible pipeline'),' · ',tags$a(href='https://github.com/pdez90/Denver_aq_portal/issues','Report a problem or suggest an improvement'),
 radioButtons('guide_language','Quick-start guide / Guía rápida',c('English'='en','Español'='es'),inline=TRUE),
 conditionalPanel("input.guide_language == 'en'",p('Start in Explore. The map opens with a saved PM2.5 example; choose another pollutant and dates to change it. Automatic findings highlights episodes and shared patterns. Compare opens two-site or all-site analyses. Events adds thresholds and wind. Facilities connects nearby measurements with public records.'),p('A network is a group of monitors. AQI is an index, while concentration measures the amount of a pollutant in air. Stack emissions measure releases from a facility. These quantities are not interchangeable. Blank charts indicate missing coverage, not clean air.')),
 conditionalPanel("input.guide_language == 'es'",div(lang='es',p('Empiece en Explore (Explorar). El mapa muestra un ejemplo de PM2.5 guardado en el archivo. Seleccione otro contaminante y otras fechas para cambiar la vista. Automatic findings (Hallazgos automáticos) muestra episodios y patrones compartidos. Compare (Comparar) permite comparar estaciones. Events (Eventos) añade umbrales y datos del viento. Facilities (Instalaciones) conecta mediciones cercanas con documentos públicos.'),p('Una red es un conjunto de monitores. El AQI es un índice; la concentración mide la cantidad de contaminante en el aire. Las emisiones de una chimenea miden lo que libera una instalación. No son medidas equivalentes. Un gráfico vacío indica falta de datos, no aire limpio. Esta guía está en español; los controles y resultados científicos siguen en inglés.'))))

register_findings<-function(input,output,session){
 output$home_archive_dates<-renderUI(archive_dates)
 result<-reactive(build_findings(observations,if(is.null(input$finding_days))7L else as.integer(input$finding_days)))
 observe({s<-result()$status;choices<-unique(paste(s$network,s$pollutant,s$unit,sep=' | '));old<-isolate(input$finding_group);updateSelectInput(session,'finding_group',choices=choices,selected=if(length(old)&&old%in%choices)old else 'CCND | PM2.5 | ug/m3')})
 chosen<-reactive({req(input$finding_group);s<-result()$status;s[paste(s$network,s$pollutant,s$unit,sep=' | ')==input$finding_group,]})
 points<-reactive({r<-result();s<-chosen();r$points[r$points$id%in%s$id,]})
 episodes<-reactive({e<-result()$episodes;s<-chosen();if(!nrow(e))return(e);e<-e[e$id%in%s$id,];e[order(-e$peak,e$start,e$id),]})
 output$finding_summary<-renderUI({s<-chosen();req(nrow(s));e<-episodes();p<-points();shared<-coincident_findings(p,'sites');assessed<-sum(s$assessed)
  if(!assessed)return(div(class='finding-lead',strong(paste(s$start[1],'to',s$end[1],'· High readings not assessed')),p('There is not enough preceding baseline data for this automatic screen. Zero assessed readings must not be interpreted as zero high events. Check the coverage and screening settings below, or choose another period in Events.')))
  top<-if(nrow(e))paste('The largest flagged peak in this measurement group was',round(e$peak[1],2),e$unit[1],'at',e$site[1],'on',e$peak_time[1],'UTC.') else 'No readings exceeded the threshold among the assessed records.'
  div(class='finding-lead',strong(paste(s$start[1],'to',s$end[1],'· source reporting dates')),p(paste(sum(s$high),'readings crossed their site-specific 95th percentile in',nrow(e),'episodes, among',assessed,'assessed readings at',sum(s$assessed>0),'sites.')),p(top),p(paste('At least two monitors were high together at',nrow(shared),'hourly labels.')),p(paste('Baseline:',s$baseline_start[1],'to',s$baseline_end[1],'. The threshold describes this archive, not a health standard.')))
 })
 output$finding_episodes<-renderTable({e<-episodes();if(!nrow(e))return(data.frame(Status=if(sum(chosen()$assessed))'No flagged episodes in the assessed records. Check coverage below.' else 'Not assessed: insufficient preceding baseline.'));setNames(head(e[c('site','start','end','points','peak','unit','threshold')],6),c('Site','Start (UTC)','End (UTC)','High readings','Peak','Units','95th percentile'))},digits=3)
 observe({e<-episodes();updateSelectInput(session,'finding_episode',choices=if(nrow(e))setNames(seq_len(nrow(e)),paste(e$site,e$start,'UTC · peak',round(e$peak,2),e$unit)) else character())})
 show_or_note<-function(d,note){if(nrow(d))head(d,15) else data.frame(Status=note)}
 output$finding_shared_summary<-renderText({s<-chosen();req(nrow(s));if(!sum(s$assessed))return('Not assessed: insufficient preceding baseline.');d<-coincident_findings(points(),'sites');paste(nrow(d),'time labels had high readings at two or more assessable sites.')})
 output$finding_multi_summary<-renderText({s<-chosen();req(nrow(s));p<-result()$points;p<-p[p$network==s$network[1],];if(length(unique(p$pollutant))<2)return('Not assessed: this network has only one loaded hourly pollutant.');if(!any(!is.na(p$flagged)))return('Not assessed: insufficient preceding baseline.');d<-coincident_findings(p,'pollutants');paste(nrow(d),'site/time combinations had at least two pollutants above their own thresholds.')})
 output$finding_peer_summary<-renderText({d<-persistent();if(!nrow(d))return('Not assessed: too few simultaneously observed sites.');x<-d[which.max(d$`Median site minus peers`),];s<-chosen();paste(x$Site,'had the highest median site-minus-peer difference in this window:',round(x$`Median site minus peers`,2),s$unit[1],'across',x$`Matched hours`,'matched hours. This is a descriptive comparison, not an attribution.')})
 output$finding_gap_summary<-renderText({s<-chosen();req(nrow(s));g<-result()$gaps;g<-g[g$Network==s$network[1]&g$Pollutant==s$pollutant[1],];p<-g$`Longest interval between readings (hours)`;if(!any(is.finite(p)))return('Not enough consecutive records to calculate an interval.');paste('The longest interval between usable imported readings was',round(max(p,na.rm=TRUE),1),'hours. See the site-level table for coverage.')})
 output$finding_shared<-renderTable(show_or_note(coincident_findings(points(),'sites'),'No simultaneous highs among assessable sites in this selection. This does not rule out a shared episode during missing periods.'))
 output$finding_multi<-renderTable({s<-chosen();req(nrow(s));p<-result()$points;p<-p[p$network==s$network[1],];show_or_note(coincident_findings(p,'pollutants'),'No assessable simultaneous highs across two pollutants at a site. Networks with only one loaded pollutant cannot be assessed.')})
 persistent<-reactive(persistent_findings(points()))
 output$finding_persistent<-renderTable({d<-persistent();if(nrow(d)){d<-d[order(-d$`Median site minus peers`),];d$id<-NULL;d$Group<-NULL};show_or_note(d,'Insufficient simultaneous coverage for a fixed set of at least four sites.')},digits=2)
 output$finding_gaps<-renderTable({s<-chosen();r<-result()$gaps;r<-r[r$Network%in%s$network&r$Site%in%s$site&r$Pollutant%in%s$pollutant,];r$Network<-NULL;r$Pollutant<-NULL;r},digits=1,na='Not assessable')
 output$finding_status<-renderTable(chosen(),digits=3)
 output$finding_export<-downloadHandler(function()'automatic_findings_readings.csv',function(file){selected<-chosen();req(nrow(selected));r<-result();d<-r$points[r$points$network==selected$network[1],];s<-r$status;d<-merge(d,s[c('id','baseline_start','baseline_end','baseline_points')],by='id');d$screen_method<-'Above preceding 30-day 95th percentile; minimum 72 baseline points across 3 dates';write.csv(d,file,row.names=FALSE,na='')})
 output$finding_status_export<-downloadHandler(function()'automatic_findings_settings.csv',function(file)write.csv(chosen(),file,row.names=FALSE,na=''))
 observeEvent(input$finding_open,{
  e<-episodes();i<-suppressWarnings(as.integer(input$finding_episode));req(length(i)==1,!is.na(i),i>=1,i<=nrow(e));e<-e[i,];s<-chosen();s<-s[s$id==e$id,]
  updateTabsetPanel(session,'view',selected='Events');updateSelectInput(session,'event_view',selected='screen')
  if(identical(input$screen_network,e$network))updateSelectizeInput(session,'screen_id',choices=series_choices(series_catalog[series_catalog$network==e$network,]),selected=e$id,server=TRUE) else {session$userData$screen_pending<-e$id;updateSelectInput(session,'screen_network',selected=e$network)}
  updateDateRangeInput(session,'screen_dates',start=s$start,end=s$end);updateSelectInput(session,'screen_method',selected='percentile');updateSelectInput(session,'screen_percentile',selected=.95);updateSelectInput(session,'screen_average',selected='native');updateSelectInput(session,'screen_background',selected='own');updateNumericInput(session,'screen_baseline',value=30);updateNumericInput(session,'screen_minimum',value=72);updateTabsetPanel(session,'screen_detail_view',selected='Timing & wind')
  showNotification(paste('Selected episode:',e$start,'UTC. The full analysis window is retained so its baseline and threshold stay the same.'),duration=10)
 })
 observeEvent(input$finding_compare,{s<-chosen();req(nrow(s));updateTabsetPanel(session,'view',selected='Compare');updateRadioButtons(session,'compare_view',selected='network');updateSelectInput(session,'nc_measure',selected=paste(s$pollutant[1],s$unit[1],sep=' | '));updateDateRangeInput(session,'nc_dates',start=s$start[1],end=s$end[1]);updateSelectInput(session,'nc_interval',selected='hourly')})
 output$archive_coverage<-renderTable(archive_coverage,digits=0)
 output$fence_audit<-renderTable(fence_breakdown,digits=2)
 output$fence_audit_export<-downloadHandler(function()'fenceline_record_classification.csv',function(file)write.csv(fence_audit,file,row.names=FALSE,na=''))
 for(key in c('near','compare','events','facilities','coverage','download','findings','about'))local({k<-key;observeEvent(input[[paste0('home_',k)]],{
  destination<-switch(k,near='Explore',compare='Compare',events='Events',facilities='Facilities',coverage='Data & methods',download='Data & methods',findings='Explore',about='Data & methods')
  updateTabsetPanel(session,'view',selected=destination)
  if(k%in%c('near','findings'))updateSelectInput(session,'explore_view',selected=if(k=='near')'map' else 'findings')
  if(k%in%c('coverage','download','about'))updateSelectInput(session,'data_view',selected=if(k=='about')'about' else 'coverage')
  if(k=='compare')updateRadioButtons(session,'compare_view',selected='network')
  if(k=='events')updateSelectInput(session,'event_view',selected='screen')
  if(k=='near')showNotification('Choose a pollutant and dates, then select a nearby marker. Locations without monitors are not assigned an estimated concentration.')
 })})
}
