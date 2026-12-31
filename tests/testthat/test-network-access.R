old_wd<-getwd();setwd('../..');withr::defer(setwd(old_wd),envir=teardown_env())
e<-new.env(parent=globalenv());sys.source('app.R',e);sys.source('scripts/benzene_summary.R',e)
testthat::test_that('benzene preserves station columns, missing flags and unresolvable clocks',{
 d<-readRDS('data/ccnd_benzene_native.rds');h<-readRDS('data/ccnd_benzene_hourly.rds')
 testthat::expect_setequal(unique(d$station),e$ccnd_stations$station)
 first<-d[!duplicated(d$station),];testthat::expect_equal(first$value[match(c('CM1','CM2','CM6','CM7','CM8','CM10'),first$station)],c(.3,.4,.3,.4,.49,.1))
 testthat::expect_equal(sum(d$station=='CM2'),12822)
 bad<-is.na(d$time_utc);testthat::expect_gt(sum(bad),0);testthat::expect_true(all(is.na(d$value[bad])));testthat::expect_true(all(grepl('2026-03-08 02:',d$local_time[bad])))
 testthat::expect_true(all(!is.finite(h$value[h$valid_reports<4|h$span_minutes<30])))
 testthat::expect_equal(sum(e$master_daily$records[e$master_daily$network=='CCND'&e$master_daily$pollutant=='Benzene']),nrow(d))
 testthat::expect_equal(sum(e$observations$network=='CCND'&e$observations$pollutant=='Benzene'),nrow(h))
})
testthat::test_that('hourly benzene bins require enough reports and temporal span',{
 d<-data.frame(station='A',time_utc=paste('2026-01-01',c('00:02:00','00:12:00','00:22:00','00:32:00','01:02:00','01:03:00','01:04:00','01:05:00','02:02:00')),value=c(1,2,3,4,5,6,7,8,9))
 h<-e$summarize_ccnd_benzene(d);testthat::expect_equal(h$value,c(2.5,NA_real_,NA_real_));testthat::expect_equal(h$records,c(4L,4L,1L));testthat::expect_equal(h$span_minutes,c(30,3,0))
 d$value[1]<-NA;testthat::expect_true(is.na(e$summarize_ccnd_benzene(d)$value[1]))
 testthat::expect_error(e$summarize_ccnd_benzene(rbind(d,d[1,])))
})
testthat::test_that('monitor charts preserve gaps, peaks and units',{
 z<-list(time=c('2026-01-01 00:00:00','2026-01-01 01:00:00','2026-01-03 01:00:00'),values=cbind(a=c(1,50,2),b=c(2,40,3)),daily=FALSE)
 g<-e$network_plot_grid(z);testthat::expect_equal(nrow(g$values),4);testthat::expect_true(all(is.na(g$values[3,])));testthat::expect_equal(g$values[2,],z$values[2,],ignore_attr=TRUE)
})
testthat::test_that('Love My Air remains visible with sparse baseline and shortcuts restore its map',{
 shiny::testServer(e$server,{
  sent<-list();session$sendInputMessage<-function(inputId,message){sent[[inputId]]<<-message}
  ids<-e$series_catalog$id[e$series_catalog$network=='Love My Air'&e$series_catalog$valid>0]
  session$setInputs(finding_group='Love My Air | PM2.5 AQI | AQI',finding_days='7',finding_baseline='30',finding_timezone='America/Denver',overview_sites=ids,overview_plot_style='overlay')
  testthat::expect_match(output$overview_period$html,'Love My Air');testthat::expect_match(output$overview_cards$html,'Measurements are available');testthat::expect_match(output$overview_cards$html,'Earlier history is too sparse');testthat::expect_false(is.null(output$overview_series))
  session$setInputs(overview_compare=1);testthat::expect_equal(sent$nc_measure$value,'PM2.5 AQI | AQI');testthat::expect_equal(sent$nc_dates$value$end,'2026-12-30')
  session$setInputs(master_dates=as.Date(c('2026-01-01','2026-01-07')),master_mode='measurements',master_pollutant='PM2.5',master_unit='µg/m³',master_networks=character())
  testthat::expect_match(output$master_filter_note$html,'matching networks are unchecked')
  session$setInputs(master_lma=1);testthat::expect_equal(sent$master_pollutant$value,'PM2.5 AQI');testthat::expect_equal(sent$master_networks$value,'Love My Air');testthat::expect_equal(sent$master_dates$value$end,'2026-12-30')
  session$setInputs(master_dates=as.Date(c('2025-01-01','2026-12-30')),master_pollutant='PM2.5 AQI',master_unit='AQI',master_networks='Love My Air')
  testthat::expect_match(sent$master_location$value,'Bruce Randolph',fixed=TRUE)
  session$setInputs(finding_group='CCND | Benzene | ppb',overview_sites=e$series_catalog$id[e$series_catalog$network=='CCND'&e$series_catalog$pollutant=='Benzene'])
  testthat::expect_match(output$overview_period$html,'Benzene');testthat::expect_match(output$overview_chart_method,'rolling-hour benzene');testthat::expect_false(is.null(output$overview_series))
 })
})
