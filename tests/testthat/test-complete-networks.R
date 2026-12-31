old_wd<-getwd();setwd('../..');withr::defer(setwd(old_wd),envir=teardown_env())
e<-new.env(parent=globalenv());sys.source('app.R',e)
testthat::test_that('all ten CCND pollutant measures retain units and coverage',{
 d<-e$series_catalog[e$series_catalog$network=='CCND',]
 testthat::expect_setequal(unique(d$pollutant),c('PM2.5','Hydrogen sulfide','Benzene','Carbon monoxide','Nitrogen dioxide','Sulfur dioxide','Total VOCs','Toluene','Ethylbenzene','Xylenes'))
 testthat::expect_true(all(table(d$pollutant)==6));testthat::expect_true(all(d$unit[d$pollutant%in%c('Carbon monoxide','Total VOCs')]=='ppm'))
 h<-readRDS('data/ccnd_remaining_hourly.rds');spec<-read.csv('data/ccnd_pollutant_import.csv');minimum<-spec$minimum[match(h$pollutant,spec$pollutant)]
 testthat::expect_true(all(is.na(h$value[h$valid_reports<minimum|h$span_minutes<30])))
 testthat::expect_false(anyDuplicated(paste(h$station,h$pollutant,h$time))>0)
 for(name in c('CO','NO2','SO2','tVOC','Toluene','Ethylbenzene','Xylenes')){
  n<-readRDS(paste0('data/ccnd_',name,'_native.rds'));testthat::expect_setequal(unique(n$station),e$ccnd_stations$station)
  testthat::expect_true(all(is.na(n$value[is.na(n$time_utc)])))
  testthat::expect_equal(sum(e$master_daily$records[e$master_daily$network=='CCND'&e$master_daily$pollutant==n$pollutant[1]]),nrow(n))
 }
})
testthat::test_that('mobile time bins screen flags and coordinates without interpolating',{
 d<-e$mobile_data[1:7,];d$time_utc<-paste('2026-04-03',c('14:00:01','14:00:20','14:01:00','14:05:01','14:05:20','14:06:00','15:00:00'));d$Latitude<-39.8;d$Longitude<--104.95;d$GPS_flag<-'';d$Benzene_ppbV<-1:7;d$Benzene_flag<-''
 b<-e$mobile_comparison_bins(d,'Benzene');testthat::expect_equal(b$value,c(2,5,NA_real_));testthat::expect_equal(b$records,c(3L,3L,1L))
 d$Benzene_flag[1]<-'MD';d$GPS_flag[4]<-'SX';b<-e$mobile_comparison_bins(d,'Benzene');testthat::expect_true(all(is.na(b$value)))
 b<-e$mobile_comparison_bins(d,'Benzene',3600L,10L,10);testthat::expect_true(all(is.na(b$value)))
})
testthat::test_that('network and pollutant selectors expose all measures and mobile comparisons',{
 shiny::testServer(e$server,{
  sent<-list();session$sendInputMessage<-function(inputId,message){sent[[inputId]]<<-message}
  session$setInputs(overview_network='CCND',overview_measure='Carbon monoxide | ppm')
  testthat::expect_match(sent$overview_measure$options,'Nitrogen dioxide');testthat::expect_match(sent$overview_measure$options,'Xylenes');testthat::expect_equal(sent$finding_group$value,'CCND | Carbon monoxide | ppm')
  session$setInputs(cmp_net_a='CCND',cmp_poll_a='Toluene | ppb');testthat::expect_match(sent$cmp_a$options,'CM10');testthat::expect_false(grepl('Benzene',sent$cmp_a$options))
  session$setInputs(overview_network='CDPHE mobile',overview_measure='Benzene | ppb',overview_mobile_compare=1);testthat::expect_equal(sent$compare_view$value,'mobile');testthat::expect_equal(sent$mc_pollutant$value,'Benzene')
  session$setInputs(mc_route='Suncor / Phillips 66',mc_dates=as.Date(c('2026-04-01','2026-06-09')),mc_asset='CAT',mc_pollutant='Benzene',mc_second='Toluene',mc_mode='mobile')
  testthat::expect_false(is.null(output$mc_plot));testthat::expect_match(output$mc_status,'finite matched');d<-read.csv(output$mc_export);testthat::expect_gt(nrow(d),24);testthat::expect_true(all(d$asset=='CAT'))
  session$setInputs(mc_network='CCND',mc_measure='PM2.5 AQI | AQI') # transient old pollutant during a network change
  session$setInputs(mc_mode='fixed',mc_network='CCND',mc_measure='Benzene | ppb',mc_site=e$series_catalog$id[e$series_catalog$network=='CCND'&e$series_catalog$station=='CM2'&e$series_catalog$pollutant=='Benzene'],mc_radius='Inf')
  testthat::expect_match(output$mc_status,'0 finite matched');testthat::expect_match(output$mc_status,'No simultaneous pairs');testthat::expect_false(is.null(output$mc_plot))
  session$setInputs(mc_dates=as.Date(c('2026-01-01','2026-03-31')))
  paired<-read.csv(output$mc_export);testthat::expect_gt(nrow(paired),24);testthat::expect_true(all(substr(paired$time,1,10)<='2026-03-31'));testthat::expect_true(all(is.finite(paired$value_mobile)&is.finite(paired$value_second)))
  session$setInputs(mc_mode='mobile',mc_pollutant='Hydrogen_Cyanide',mc_asset='EMU');testthat::expect_match(output$mc_method_note$html,'24–44%')
  session$setInputs(overview_model=1);testthat::expect_equal(sent$compare_view$value,'model');session$setInputs(overview_rules=1);testthat::expect_equal(sent$data_view$value,'regulations')
 })
})
