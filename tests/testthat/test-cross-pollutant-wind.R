old_wd<-getwd();setwd('../..');withr::defer(setwd(old_wd),envir=teardown_env())
e<-new.env(parent=globalenv());sys.source('app.R',e);sys.source('scripts/wind_summary.R',e)
testthat::test_that('cross-pollutant pairs retain original units and render without subtraction',{
 ids<-e$series_catalog; a<-ids$id[ids$network=='CCND'&ids$station=='CM2'&ids$pollutant=='PM2.5'];b<-ids$id[ids$network=='CCND'&ids$station=='CM2'&ids$pollutant=='Hydrogen sulfide']
 z<-e$match_series(a,b,FALSE,'2026-03-25','2026-03-31')
 testthat::expect_false(z$compatible);testthat::expect_match(z$warning,'different pollutants or units');testthat::expect_gt(nrow(z$data),24)
 raw<-e$get_series(a);testthat::expect_equal(z$data$value_a,raw$value[match(z$data$time,raw$time)])
 shiny::testServer(e$server,{
  session$setInputs(cmp_a=a,cmp_b=b,cmp_interval='hourly',cmp_dates=as.Date(c('2026-03-25','2026-03-31')))
  testthat::expect_equal(output$cmp_compatible,'no');testthat::expect_match(output$cmp_warning$html,'exploratory comparison');testthat::expect_false(grepl('Mean_first_minus_second',output$cmp_metrics,fixed=TRUE));testthat::expect_match(output$cmp_metrics,'ug/m3');testthat::expect_match(output$cmp_metrics,'ppb')
  testthat::expect_false(is.null(output$cmp_series));testthat::expect_false(is.null(output$cmp_scatter))
  sent<-list();session$sendInputMessage<-function(inputId,message){sent[[inputId]]<<-message};session$setInputs(facility_site='Cherokee');testthat::expect_equal(sent$facility_kind$value,'stack')
 })
})
testthat::test_that('local wind handles circular angles, sparse data and sentinel values',{
 t<-format(as.POSIXct('2026-01-01',tz='UTC')+0:59*60,'%Y-%m-%d %H:%M:%S',tz='UTC')
 d<-data.frame(station='CM2',time_utc=t,speed_mph=2,direction_raw=rep(c(359,1),30))
 z<-e$summarize_ccnd_wind(d);testthat::expect_equal(z$time_utc,'2026-01-01 01:00:00');testthat::expect_equal(z$speed_ms,.89408);testthat::expect_lt(min(z$direction,360-z$direction),.001);testthat::expect_equal(z$valid_direction_minutes,60L)
 d$direction_raw<-rep(c(0,180),30);z<-e$summarize_ccnd_wind(d);testthat::expect_true(is.na(z$direction));testthat::expect_lt(z$resultant,.2)
 d$direction_raw<-0;d$speed_mph[1:16]<- -1;z<-e$summarize_ccnd_wind(d);testthat::expect_true(is.na(z$speed_ms));testthat::expect_true(is.na(z$direction));testthat::expect_equal(z$invalid_speed_minutes,16L)
 d$speed_mph<-0;z<-e$summarize_ccnd_wind(d);testthat::expect_equal(z$speed_ms,0);testthat::expect_true(is.na(z$direction))
 testthat::expect_error(e$summarize_ccnd_wind(rbind(d,d[1,])))
})
testthat::test_that('automatic wind uses the local site without silently filling gaps',{
 m<-e$series_catalog[e$series_catalog$network=='CCND'&e$series_catalog$station=='CM2',][1,]
 s<-e$choose_event_station(m);testthat::expect_equal(s$station,'CM2');testthat::expect_equal(s$km,0)
 d<-data.frame(time=c('2026-03-26 11:00:00','2026-03-26 11:01:00','2026-12-01 11:00:00'))
 z<-e$join_station_wind(d,s);testthat::expect_true(is.finite(z$wind_speed_ms[1]));testthat::expect_true(all(is.na(z$wind_speed_ms[2:3])));testthat::expect_true(all(z$match_tolerance_minutes==0));testthat::expect_match(z$wind_north_reference[1],'magnetic')
 testthat::expect_equal(e$choose_event_station(m,'nearest')$station,'BJC')
 testthat::expect_equal(length(unique(e$ccnd_wind$station)),6L)
 testthat::expect_equal(sum(e$ccnd_wind$station=='CM2'),2159L)
})
