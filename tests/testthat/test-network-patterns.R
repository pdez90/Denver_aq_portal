old_wd<-getwd();setwd('../..');withr::defer(setwd(old_wd),envir=teardown_env())
e<-new.env(parent=globalenv());sys.source('app.R',e)

testthat::test_that('peer decomposition excludes the target and preserves missingness',{
 m<-cbind(a=1:10+8,b=1:10,c=1:10,d=1:10)
 z<-e$peer_decomposition(m)
 testthat::expect_equal(unname(z$background[,'a']),as.numeric(1:10))
 testthat::expect_equal(unname(z$departure[,'a']),rep(8,10))
 m[1,'b']<-NA;z<-e$peer_decomposition(m);testthat::expect_true(is.na(z$background[1,'a']))
 testthat::expect_true(all(is.na(e$peer_decomposition(m[,1:3])$background)))
 m<-cbind(m,e=1:10);z<-e$peer_decomposition(m,.75);testthat::expect_equal(unname(z$background[1,'a']),1)
 z<-e$peer_decomposition(m,1);testthat::expect_true(is.na(z$background[1,'a']))
})
testthat::test_that('wind joins respect UTC, tolerance, calm and north wraparound',{
 d<-data.frame(time=c('2026-01-01 00:00:00','2026-01-01 01:00:00','2026-01-01 02:00:00'),value=1:3,flagged=c(TRUE,FALSE,NA))
 w<-data.frame(time_utc=c('2025-12-31 23:53:00','2026-01-01 01:31:00'),speed_ms=c(2,3),direction=c(359,180))
 z<-e$match_event_wind(d,w)
 testthat::expect_equal(z$wind_offset_minutes,c(-7,NA,-29));testthat::expect_true(is.na(z$wind_speed_ms[2]))
 d<-data.frame(value=1:6,flagged=c(TRUE,FALSE,TRUE,FALSE,NA,TRUE),wind_speed_ms=c(2,2,.1,3,2,2),wind_direction=c(359,1,0,NA,180,360))
 b<-e$wind_bins(d,minimum=1)
 testthat::expect_equal(b$sectors$n[1],3L);testthat::expect_equal(b$sectors$high_percent[1],200/3)
 testthat::expect_equal(b$calm,1);testthat::expect_equal(b$unknown_direction,1);testthat::expect_equal(b$directional,3)
 b<-e$wind_bins(d,minimum=4);testthat::expect_true(all(is.na(b$sectors$high_percent)))
})
testthat::test_that('event rates use assessed denominators and retain unknowns',{
 d<-data.frame(flagged=c(TRUE,FALSE,NA,TRUE))
 z<-e$pattern_groups(d,c('a','a','a','b'),c('a','b','c'),2)
 testthat::expect_equal(z$assessed,c(2L,1L,0L));testthat::expect_equal(z$high_percent,c(50,NA,NA));testthat::expect_equal(z$unassessed,c(1L,0L,0L))
})
testthat::test_that('matrix excludes censored values and incompatible units',{
 ids<-e$series_catalog$id[e$series_catalog$network=='CCND'&e$series_catalog$pollutant=='PM2.5']
 z<-e$network_matrix(ids,'2026-03-25','2026-03-31');p<-e$network_pair_table(z)
 testthat::expect_equal(nrow(p),15L);testthat::expect_true(all(p$pairs<=168));testthat::expect_true(any(is.finite(p$r)))
 lma<-e$series_catalog$id[e$series_catalog$network=='Love My Air'][1]
 testthat::expect_error(e$network_matrix(c(ids[1],lma),'2026-03-25','2026-03-31'))
})
testthat::test_that('new comparison and event views render real archives',{
 ids<-e$series_catalog$id[e$series_catalog$network=='CCND'&e$series_catalog$pollutant=='PM2.5'];focus<-ids[1]
 shiny::testServer(e$server,{
 session$setInputs(nc_measure='PM2.5 | ug/m3',nc_interval='hourly',nc_dates=as.Date(c('2026-03-25','2026-03-31')),nc_sites=ids,nc_focus=focus,nc_method='spearman',nc_signal='level',nc_fraction='1',
 screen_network='CCND',screen_id=focus,screen_average='native',screen_background='own',screen_dates=as.Date(c('2026-03-25','2026-03-31')),screen_method='percentile',screen_percentile='.90',screen_k=3,screen_baseline=30,screen_minimum=72,screen_custom=10,
 pattern_min=5,wind_station='nearest',multi_percentile='.95',multi_baseline=30,multi_minimum=72,model_site='CM2',model_dates=as.Date(c('2026-03-25','2026-03-31')),model_average='hourly')
 for(id in c('nc_status','nc_inventory','nc_pairs','nc_peer_status','nc_departures','nc_episodes','pattern_clock','pattern_dates','wind_status','wind_sector_table','multi_status','multi_thresholds','multi_times'))testthat::expect_true(nzchar(output[[id]]),info=id)
 for(id in c('nc_map','nc_heatmap','nc_decomposition','pattern_hour','pattern_weekday','wind_rose','wind_frequency','wind_speed_plot','multi_plot','model_all_series'))testthat::expect_false(is.null(output[[id]]),info=id)
 session$setInputs(nc_signal='change');testthat::expect_true(nzchar(output$nc_pairs))
 session$setInputs(cmp_a=e$series_catalog$id[e$series_catalog$network=='CCND'&e$series_catalog$pollutant=='Hydrogen sulfide'][1],cmp_b=e$series_catalog$id[e$series_catalog$network=='Suncor fenceline'&e$series_catalog$pollutant=='Hydrogen sulfide'][1],cmp_interval='hourly',cmp_dates=as.Date(c('2026-01-01','2026-03-31')))
 testthat::expect_false(grepl('Select daily',output$cmp_status));testthat::expect_false(is.null(output$cmp_series))
 })
})

testthat::test_that('Suncor shortcut survives the dependent network selector update',{
 shiny::testServer(e$server,{
  sent<-list();session$sendInputMessage<-function(inputId,message){sent[[inputId]]<<-message}
  session$setInputs(cmp_net_a='CCND',cmp_net_b='CCND',cmp_poll_a='Hydrogen sulfide | ppb',cmp_poll_b='Hydrogen sulfide | ppb')
  session$setInputs(cmp_suncor=1)
  pending<-session$userData$cmp_b_pending
  testthat::expect_match(pending,'Suncor D2.*Hydrogen sulfide')
  session$setInputs(cmp_net_b='Suncor fenceline')
  testthat::expect_equal(sent$cmp_b$value,pending)
  testthat::expect_null(session$userData$cmp_b_pending)
 })
})
