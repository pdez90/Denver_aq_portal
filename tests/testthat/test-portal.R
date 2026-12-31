old_wd<-getwd();setwd('../..');withr::defer(setwd(old_wd),envir=teardown_env())
env<-new.env(parent=globalenv());sys.source('app.R',env)

testthat::test_that('shared series preserve units and require compatible temporal coverage',{
 ids<-env$series_catalog
 pick<-function(network,station,pollutant)ids$id[ids$network==network&ids$station==station&ids$pollutant==pollutant][1]
 a<-pick('CCND','CM2','Hydrogen sulfide');b<-ids$id[ids$network=='Phillips 66 fenceline'&ids$pollutant=='Hydrogen sulfide'][1]
 testthat::expect_match(env$match_series(a,b,FALSE)$reason,'daily')
 matched<-env$match_series(a,b,TRUE,'2026-01-01','2026-03-31')
 testthat::expect_gt(nrow(matched$data),0)
 lma<-pick('Love My Air','Bruce Randolph M&H','PM2.5 AQI')
 other<-pick('Love My Air','Swansea Elementary','PM2.5 AQI')
 testthat::expect_gt(nrow(env$match_series(lma,other,FALSE)$data),24)
 testthat::expect_match(env$match_series(a,lma,TRUE)$warning,'AQI is an index')
 testthat::expect_false(env$match_series(a,lma,TRUE)$compatible)
 testthat::expect_equal(nrow(env$match_series(lma,other,FALSE,'2020-01-01','2020-01-31')$data),0)
 testthat::expect_false(anyDuplicated(paste(env$observations$id,env$observations$time))>0)
})

testthat::test_that('event methods exclude selected dates, preserve unknowns and distinguish health duration',{
 t<-as.POSIXct('2026-01-01',tz='UTC')+0:239*3600
 d<-data.frame(time=format(t,'%Y-%m-%d %H:%M:%S',tz='UTC'),date=as.character(as.Date(t)),value=rep(1:24,10),censored=0,pollutant='PM2.5',unit='ug/m3',interval='hourly')
 d$value[217:240]<-100
 r<-env$screen_series(d,'2026-01-10','2026-01-10','percentile',.90,minimum=72)
 testthat::expect_equal(r$baseline_n,216)
 testthat::expect_equal(r$threshold,22)
 testthat::expect_equal(sum(r$data$flagged),24)
 testthat::expect_equal(nrow(r$episodes),1)
 r<-env$screen_series(d,'2026-01-10','2026-01-10','sd',k=3,minimum=72)
 testthat::expect_equal(r$threshold,mean(rep(1:24,9))+3*sd(rep(1:24,9)))
 r<-env$screen_series(d,'2026-01-10','2026-01-10','mad',k=3,minimum=72)
 testthat::expect_equal(r$threshold,median(rep(1:24,9))+3*mad(rep(1:24,9)))
 early<-env$screen_series(d,'2026-01-01','2026-01-02');testthat::expect_true(all(is.na(early$data$flagged)))
 censored<-d;censored$censored<-1;r<-env$screen_series(censored,'2026-01-10','2026-01-10');testthat::expect_true(all(is.na(r$data$flagged)))
 ref<-d;ref$value<-d$value-2;r<-env$screen_series(d,'2026-01-10','2026-01-10','sd',reference=ref);testthat::expect_true(is.na(r$threshold));testthat::expect_match(r$reason,'spread is zero')
 r<-env$screen_series(d,'2026-01-10','2026-01-10','health');testthat::expect_match(r$reason,'No health reference')
 d<-d[1,];d$interval<-'daily';d$value<-40;r<-env$screen_series(d,'2026-01-01','2026-01-01','health');testthat::expect_true(r$data$flagged);testthat::expect_equal(r$threshold,35)
 d$pollutant<-'PM2.5 AQI';d$unit<-'AQI';d$interval<-'hourly';d$value<-101;r<-env$screen_series(d,'2026-01-01','2026-01-01','health');testthat::expect_true(r$data$flagged)
 d$interval<-'daily';r<-env$screen_series(d,'2026-01-01','2026-01-01','health');testthat::expect_true(is.na(r$data$flagged))
})

testthat::test_that('overview and shared app outputs work with multiple networks',{
 html<-htmltools::renderTags(env$ui)$html
 for(label in c('Overview','Explore','Compare','Events','Facilities','Data &amp; methods'))testthat::expect_true(grepl(label,html,fixed=TRUE))
 testthat::expect_false(grepl('Open CCND comparisons',html,fixed=TRUE))
 ids<-env$series_catalog
 lma_a<-ids$id[ids$network=='Love My Air'&ids$station=='Bruce Randolph M&H'][1]
 lma_b<-ids$id[ids$network=='Love My Air'&ids$station=='Swansea Elementary'][1]
 ccnd<-ids$id[ids$network=='CCND'&ids$station=='CM2'&ids$pollutant=='PM2.5'][1]
 shiny::testServer(env$server,{
  session$setInputs(cmp_net_a='Love My Air',cmp_net_b='Love My Air',cmp_a=lma_a,cmp_b=lma_b,cmp_interval='hourly',cmp_dates=as.Date(c('2026-12-23','2026-12-30')),
   screen_network='CCND',screen_id=ccnd,screen_average='native',screen_background='own',screen_dates=as.Date(c('2026-03-25','2026-03-31')),screen_method='percentile',screen_percentile='.90',screen_k=3,screen_baseline=30,screen_minimum=72,screen_custom=10,
   cems_unit='5',cems_pollutant='NOx Mass (lbs)',cems_dates=as.Date(c('2025-01-01','2025-01-31')),
   master_dates=as.Date(c('2026-01-01','2026-03-31')),master_pollutant='PM2.5',master_networks='CCND',master_location='CCND|CM2',master_average='native',model_network='Love My Air')
  map_json<-jsonlite::fromJSON(output$master_map,simplifyVector=FALSE)
  circles<-Filter(function(x)x$method=='addCircleMarkers',map_json$x$calls)[[1]]
  testthat::expect_null(names(circles$args[[4]]))
  testthat::expect_equal(length(unique(unlist(circles$args[[4]]))),6L)
  for(id in c('cmp_status','cmp_metrics','cmp_inventory','cmp_nearby','screen_status','screen_summary','screen_episodes','cems_coverage','cems_indicators','portal_coverage','model_network_reason','master_detail_status'))testthat::expect_true(nzchar(output[[id]]),info=id)
  for(id in c('cmp_map','cmp_series','cmp_scatter','cmp_residual','screen_plot','cems_plot','master_series'))testthat::expect_false(is.null(output[[id]]),info=id)
  session$setInputs(screen_method='health');testthat::expect_false(is.null(output$screen_plot));testthat::expect_match(output$screen_summary,'35')
  session$setInputs(screen_network='Love My Air',screen_id=lma_a,screen_dates=as.Date(c('2026-12-30','2026-12-30')),screen_method='percentile')
  testthat::expect_true(nzchar(output$screen_status))
  session$setInputs(facility_site='Phillips 66',fence_pollutant='Hydrogen sulfide',fence_dates=as.Date(c('2026-01-01','2026-03-31')),fence_metric='median_detected_ppb')
  testthat::expect_false(is.null(output$fence_plot));testthat::expect_match(output$fence_summary,'Phillips 66');testthat::expect_false(grepl('Suncor',output$fence_summary))
 })
})


testthat::test_that('Love My Air is one network with the same records across views',{
 h<-read.csv('data/lma_history.csv');s<-read.csv('data/schools.csv')
 d<-env$master_daily[env$master_daily$network=='Love My Air',]
 testthat::expect_equal(env$master_networks[grepl('Love My Air',env$master_networks)],'Love My Air')
 testthat::expect_equal(length(unique(d$location)),28L)
 testthat::expect_equal(sum(d$records),nrow(h))
 testthat::expect_equal(sum(d$numeric_records),sum(is.finite(h$value)))
 testthat::expect_equal(sum(d$value_sum),sum(h$value,na.rm=TRUE))
 o<-env$observations[env$observations$network=='Love My Air',]
 testthat::expect_equal(nrow(o),sum(d$records))
 testthat::expect_equal(sort(unique(o$date)),sort(unique(d$date)))
 usable<-s[is.finite(s$AQI),]
 testthat::expect_true(all(paste(usable$id,substr(gsub('T',' ',usable$updated_utc),1,13)) %in% paste(h$station_id,substr(h$time_utc,1,13))))
 testthat::expect_true(all(nzchar(h$source_url)))
 testthat::expect_false(anyNA(env$master_colors))
 html<-htmltools::renderTags(env$ui)$html
 testthat::expect_false(grepl('Love My Air history|Love My Air snapshot',html))
})
