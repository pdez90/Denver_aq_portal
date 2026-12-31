old_wd<-getwd();setwd('../..');withr::defer(setwd(old_wd),envir=teardown_env())
env<-new.env(parent=globalenv());sys.source('app.R',env)
testthat::test_that('source classifications reconcile without treating censored values as zero',{
 testthat::expect_equal(sum(env$fence_breakdown$Records),sum(env$fence_audit$source_records))
 bad<-env$fence_audit[1,];bad$source_records<-bad$source_records+1
 testthat::expect_error(env$fenceline_breakdown(bad))
 testthat::expect_equal(sum(env$archive_coverage$`Source records`),sum(env$master_daily$records))
 testthat::expect_lt(length(unique(paste(env$mobile_cells$lat,env$mobile_cells$lon))),length(unique(env$mobile_cells$location)))
})
testthat::test_that('automatic screening keeps baseline independent and sparse history unassessed',{
 template<-env$observations[1,];times<-seq(as.POSIXct('2026-01-01',tz='UTC'),by='hour',length.out=24*40)
 d<-template[rep(1,length(times)),];d$time<-format(times,tz='UTC',format='%Y-%m-%d %H:%M:%S');d$date<-substr(d$time,1,10);d$value<-rep(1:24,40);d$censored<-0
 r<-env$build_findings(d,7);s<-r$status
 testthat::expect_equal(s$start,'2026-02-03');testthat::expect_equal(s$baseline_end,'2026-02-02');testthat::expect_equal(s$baseline_points,720)
 selected<-d$date>=s$start;d$value[selected]<-100000;d$value[nrow(d)]<-200000
 r2<-env$build_findings(d,7);testthat::expect_equal(r2$status$threshold,s$threshold);testthat::expect_equal(r2$status$high,168);testthat::expect_equal(r2$episodes$peak_time,tail(d$time,1))
 sparse<-d[selected,];r3<-env$build_findings(sparse,7)
 testthat::expect_equal(r3$status$assessed,0);testthat::expect_true(all(is.na(r3$points$flagged)))
 d$censored[selected]<-1;r4<-env$build_findings(d,7);testthat::expect_true(all(is.na(r4$points$flagged[r4$points$date>=s$start])))
})
testthat::test_that('coincidence requires same network and time and counts unique stations or pollutants',{
 p<-data.frame(network=c('A','A','A','B','A'),station=c('one','two','three','four','one'),pollutant=c('PM','PM','PM','PM','H2S'),unit=c('ug','ug','ug','ug','ppb'),time='2026-01-01 00:00:00',flagged=c(TRUE,TRUE,NA,TRUE,TRUE))
 s<-env$coincident_findings(p,'sites');testthat::expect_equal(nrow(s),1);testthat::expect_equal(s$`High count`,2);testthat::expect_equal(s$`Assessed count`,2)
 m<-env$coincident_findings(p,'pollutants');testthat::expect_equal(nrow(m),1);testthat::expect_equal(m$Context,'one')
 p$time[2]<-'2026-01-01 01:00:00';testthat::expect_equal(nrow(env$coincident_findings(p,'sites')),0)
})
testthat::test_that('fixed peers retain missing coverage and do not silently change the reference set',{
 t<-format(seq(as.POSIXct('2026-01-01',tz='UTC'),by='hour',length.out=48),tz='UTC',format='%Y-%m-%d %H:%M:%S')
 p<-do.call(rbind,lapply(1:4,function(i)data.frame(id=paste0('s',i),network='A',station=paste0('s',i),pollutant='PM',unit='ug',time=t,screen_value=i)))
 x<-env$persistent_findings(p);testthat::expect_equal(nrow(x),4);testthat::expect_true(all(x$`Matched hours`==48));testthat::expect_equal(x$`Median site minus peers`[x$Site=='s4'],2)
 p$screen_value[p$id=='s1'&p$time%in%t[1:12]]<-NA_real_;x<-env$persistent_findings(p);testthat::expect_true(all(x$`Matched hours`==36))
})
testthat::test_that('findings render with explicit exclusions and preserve screening settings on drilldown',{
 shiny::testServer(env$server,{
  sent<-list();session$sendInputMessage<-function(inputId,message){sent[[inputId]]<<-message}
  session$setInputs(finding_days='7',finding_group='CCND | PM2.5 | ug/m3',finding_episode='1',screen_network='CCND')
  for(id in c('finding_summary','finding_episodes','finding_shared','finding_multi','finding_persistent','finding_gaps','finding_status','finding_shared_summary','finding_multi_summary','finding_peer_summary','finding_gap_summary','archive_coverage','fence_audit'))testthat::expect_false(is.null(output[[id]]),info=id)
  exported<-read.csv(output$finding_export);testthat::expect_setequal(unique(exported$pollutant),c('PM2.5','Hydrogen sulfide'));testthat::expect_true(all(c('method','screen_method','baseline_start')%in%names(exported)))
  session$setInputs(finding_open=1)
  testthat::expect_equal(sent$screen_percentile$value,'0.95');testthat::expect_equal(sent$screen_dates$value$start,'2026-03-25');testthat::expect_equal(sent$screen_dates$value$end,'2026-03-31')
  testthat::expect_equal(sent$screen_background$value,'own');testthat::expect_equal(sent$screen_baseline$value,"30")
  session$setInputs(finding_group='Love My Air | PM2.5 AQI | AQI')
  testthat::expect_match(output$finding_summary$html,'not assessed')
  session$setInputs(home_findings=1);testthat::expect_equal(sent$explore_view$value,'findings')
  session$setInputs(home_coverage=1);testthat::expect_equal(sent$data_view$value,'coverage')
 })
})
