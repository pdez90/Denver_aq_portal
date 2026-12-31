old_wd<-getwd();setwd('../..');withr::defer(setwd(old_wd),envir=teardown_env())
env<-new.env(parent=globalenv());sys.source('app.R',env)
testthat::test_that('health references never substitute exposure durations or summary methods',{
 id<-env$series_catalog$id[env$series_catalog$network=='CCND'&env$series_catalog$station=='CM2'&env$series_catalog$pollutant=='Hydrogen sulfide']
 d<-env$get_series(id);h<-env$health_reference_for(d,'oehha_h2s_1_hour')
 testthat::expect_equal(h$threshold,42*24.45/34.08)
 testthat::expect_equal(env$health_reference_for(d,'carb_h2s')$threshold,30)
 for(ref in c('texas_h2s','oehha_h2s_Chronic','iris_0061','epa_pm25_year'))testthat::expect_true(is.na(env$health_reference_for(d,ref)$threshold))
 daily<-env$get_series(id,TRUE);testthat::expect_true(is.na(env$health_reference_for(daily,'oehha_h2s_1_hour')$threshold))
 fake<-d;fake$network<-'Suncor fenceline';testthat::expect_true(is.na(env$health_reference_for(fake,'oehha_h2s_1_hour')$threshold))
 fake<-d;fake$method<-'Instantaneous sample';testthat::expect_true(is.na(env$health_reference_for(fake,'oehha_h2s_1_hour')$threshold))
 d$value[1]<-100;r<-env$screen_series(d,d$date[1],d$date[1],'health',health_id='carb_h2s');testthat::expect_true(r$data$flagged[1]);testthat::expect_equal(r$health$id,'carb_h2s')
 testthat::expect_equal(anyDuplicated(env$health_references$id),0)
 testthat::expect_true(all(nzchar(env$health_references$source_url)))
})
testthat::test_that('facility identities retain official source scope and do not merge penalties',{
 r<-env$facility_registry
 testthat::expect_equal(r$registry_id[r$facility=='Sinclair / Holly'],'110000467600')
 testthat::expect_true(all(r$lat>39.7&r$lat<40&r$lon< -104.8&r$lon> -105))
 testthat::expect_true(any(env$facility_nearby('Cherokee')$network=='CCND'))
 testthat::expect_match(env$echo_records[['Sinclair / Holly']]$Permits[[1]]$FacilityStreet,'8581')
 a<-env$echo_actions(env$echo_records[['Phillips 66']]);testthat::expect_equal(a$Penalty,'$19,250')
 testthat::expect_match(env$echo_actions(env$echo_records[['Sinclair / Holly']])$Note,'No formal')
 testthat::expect_equal(unique(env$echo_tri(env$echo_records[['Suncor']])$TRI_ID),'80022CNCDN5801B')
})
testthat::test_that('satellite rows preserve actual date and geography and never become flare labels',{
 for(f in env$facility_registry$facility){
  d<-env$satellite_nearby(f,'2026-12-23','2026-12-30',5)
  testthat::expect_true(all(d$distance_km<=5))
  testthat::expect_equal(nrow(env$satellite_nearby(f,'2020-01-01','2020-01-02',5)),0)
 }
 testthat::expect_true(all(c('noaa20','noaa21','landsat')%in%env$satellite_sources$product))
 testthat::expect_true(all(nchar(env$satellite_sources$sha256)==64))
 testthat::expect_false(anyNA(as.POSIXct(env$satellite_detections$time_utc,tz='UTC')))
})
testthat::test_that('new linked outputs render for each facility and health source selection',{
 cc<-env$series_catalog$id[env$series_catalog$network=='CCND'&env$series_catalog$station=='CM2'&env$series_catalog$pollutant=='Hydrogen sulfide']
 shiny::testServer(env$server,{
  session$setInputs(facility_site='Suncor',facility_kind='context',facility_radius=10,facility_series=cc,facility_context_dates=as.Date(c('2026-01-01','2026-03-31')),health_pollutant='Hydrogen sulfide',health_agencies=unique(env$health_references$agency),satellite_dates=as.Date(c('2026-12-23','2026-12-30')),satellite_radius=5)
  for(id in c('facility_context_map','facility_context_series','health_table','satellite_map','satellite_facilities','satellite_status'))testthat::expect_false(is.null(output[[id]]),info=id)
  for(f in env$facility_registry$facility){session$setInputs(facility_site=f);for(id in c('facility_compliance','facility_actions','facility_plans','facility_permit_detail','facility_record_detail','facility_tri'))testthat::expect_false(is.null(output[[id]]),info=paste(f,id))}
  session$setInputs(health_agencies=character());testthat::expect_match(output$health_table$html,'Select at least one source')
 })
})

testthat::test_that('facility investigation keeps a chosen different pollutant and links to records and rules',{
 ids<-env$series_catalog
 a<-ids$id[ids$network=='CCND'&ids$station=='CM2'&ids$pollutant=='Hydrogen sulfide']
 b<-ids$id[ids$network=='CCND'&ids$station=='CM2'&ids$pollutant=='PM2.5']
 shiny::testServer(env$server,{
  sent<-list();session$sendInputMessage<-function(inputId,message){sent[[inputId]]<<-message}
  session$setInputs(facility_site='Suncor',facility_kind='context',facility_radius=10,facility_series=a,facility_pair=b,
   facility_context_dates=as.Date(c('2026-01-01','2026-03-31')),cmp_net_a='CCND',cmp_net_b='CCND')
  testthat::expect_match(output$facility_pair_note$html,'Different pollutants or units')
  session$setInputs(facility_compare=1)
  testthat::expect_equal(sent$cmp_a$value,a)
  testthat::expect_equal(sent$cmp_b$value,b)
  testthat::expect_equal(sent$cmp_dates$value$start,'2026-01-01')
  testthat::expect_equal(sent$cmp_dates$value$end,'2026-03-31')
  testthat::expect_equal(sent$view$value,'Compare')
  session$setInputs(cmp_a=a,cmp_b=b,cmp_dates=as.Date(c('2026-01-01','2026-03-31')),cmp_interval='hourly')
  testthat::expect_equal(output$cmp_compatible,'no')
  testthat::expect_false(grepl('Mean_first_minus_second',output$cmp_metrics,fixed=TRUE))
  session$setInputs(facility_open_records=1);testthat::expect_equal(sent$facility_kind$value,'records')
  session$setInputs(facility_open_permits=1);testthat::expect_equal(sent$facility_kind$value,'permits')
  session$setInputs(facility_open_rules=1);testthat::expect_equal(sent$data_view$value,'regulations');testthat::expect_equal(sent$view$value,'Data & methods')
  session$setInputs(facility_open_context=1);testthat::expect_equal(sent$facility_kind$value,'context')
 })
})
