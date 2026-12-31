old_wd <- getwd()
setwd("../..")
withr::defer(setwd(old_wd), envir = teardown_env())
source("R/analysis.R", local = TRUE)

testthat::test_that("comparison excludes the selected station and requires three peers", {
 d <- data.frame(local_time=c("2026-01-01 00:00:00", "2026-01-01 01:00:00"),
                 CM1=c(100,100), CM2=c(1,NA), CM6=c(3,3), CM7=c(5,5))
 out <- compare_station(d, "CM1", "01")
 testthat::expect_equal(out$peers, c(3,NA))
 testthat::expect_equal(out$difference, c(97,NA))
 testthat::expect_equal(nrow(compare_station(d,"CM1","02")), 0L)
})

testthat::test_that("supplied snapshot retains gaps and flagged values are withheld", {
 d <- read.csv("data/schools.csv", na.strings=c("","NA"))
 testthat::expect_equal(nrow(d),28L)
 testthat::expect_true(all(is.na(d$AQI[d$status!="usable"])))
 testthat::expect_equal(sum(d$status!="usable"),12L)
 for (name in c("h2s","pm")) {
  x <- read.csv(paste0("data/",name,".csv"))
  testthat::expect_equal(nrow(x),2159L)
  testthat::expect_false(anyDuplicated(x$local_time)>0)
  testthat::expect_true(anyNA(x))
 }
 testthat::expect_equal(nrow(read.csv("data/stack.csv")),744L)
})

testthat::test_that("all app outputs and filter combinations render", {
 env <- new.env(parent=globalenv())
 sys.source("app.R", envir=env)
 shiny::testServer(env$server, {
  session$setInputs(all=FALSE, gas="h2s",site="CM2",month="01",yr="2025",dataset="schools")
  for (gas in c("h2s","pm")) for (site in env$sites) for (month in c("01","02","03")) {
   session$setInputs(gas=gas,site=site,month=month)
   testthat::expect_true(nrow(series())>0)
   testthat::expect_true(nzchar(output$coverage))
   testthat::expect_true(nzchar(output$events))
  }
  for (id in c("issues","inventory","voc","hms","drivers"))
   testthat::expect_true(nzchar(output[[id]]))
  for (id in c("trend","facility","annual","monitor_map"))
   testthat::expect_false(is.null(output[[id]]))
  session$setInputs(all=TRUE)
  testthat::expect_match(output$issues,"Garden Place")
 })
})

testthat::test_that("matched correlations omit gaps and reject undersized or constant series", {
 t<-format(as.POSIXct("2026-01-01",tz="UTC")+0:47*3600,"%Y-%m-%d %H:%M:%S",tz="UTC")
 a<-data.frame(local_time=t,A=seq_along(t));b<-data.frame(local_time=t,B=2*seq_along(t))
 b$B[5]<-NA
 p<-match_monitors(a,b,"A","B","2026-01-01","2026-01-02")
 testthat::expect_equal(nrow(p),47L)
 testthat::expect_equal(safe_correlation(p$x,p$y),1)
 testthat::expect_true(is.na(safe_correlation(1:23,1:23)))
 testthat::expect_true(is.na(safe_correlation(rep(1,24),1:24)))
 z<-match_monitors(a,b,"A","B","2026-01-01","2026-01-02",TRUE)
 testthat::expect_equal(as.numeric(tapply(z$x,substr(z$time,12,13),mean)),rep(0,24))
 testthat::expect_equal(haversine_km(39,-105,39,-105),0)
 testthat::expect_gt(haversine_km(39,-105,40,-105),110)
})

testthat::test_that("unusual-event baseline excludes the selected episode and unknowns remain unknown", {
 t<-format(as.POSIXct("2026-01-01",tz="America/Denver")+0:959*3600,"%Y-%m-%d %H:%M:%S",tz="America/Denver")
 d<-data.frame(local_time=t,A=1,B=2,C=3,D=4)
 d$A[721:724]<-c(10,11,NA,12)
 r<-flag_unusual(d,"2026-01-31","2026-02-09")
 testthat::expect_equal(r$coverage$threshold_p99,c(1,2,3,4))
 testthat::expect_equal(r$coverage$baseline_hours,rep(720L,4))
 testthat::expect_equal(r$events$flagged_hours,c(2L,1L))
 testthat::expect_equal(r$events$peak,c(11,12))
 testthat::expect_equal(r$events$peer_median_at_peak,c(3,3))
 early<-flag_unusual(d,"2026-01-01","2026-01-07")
 testthat::expect_true(all(is.na(early$observations$flagged)))
 testthat::expect_true(all(is.na(early$coverage$flagged_hours)))
 empty<-flag_unusual(d,"2026-12-01","2026-12-07")
 testthat::expect_equal(nrow(empty$observations),0L)
 testthat::expect_true(all(empty$coverage$status=="No measurements in selected period"))
})

testthat::test_that("fenceline censoring counts and master-map coordinates remain consistent", {
 d<-readRDS("data/fenceline_daily.rds")
 testthat::expect_equal(nrow(unique(d[c("facility","pollutant")])),9L)
 testthat::expect_equal(d$source_records,d$detected_records+d$below_detection_records+d$missing_or_other_flags)
 testthat::expect_true(all(is.na(d$median_detected_ppb[d$detected_records==0])))
 testthat::expect_equal(sum(d$source_records[d$facility=="Phillips 66"]),433967)
 m<-readRDS("data/master_daily.rds")
 testthat::expect_true(all(is.finite(m$lat)&is.finite(m$lon)))
 testthat::expect_true(all(m$numeric_records<=m$records))
 testthat::expect_equal(sum(m$records[m$network=="Facility fenceline"]),sum(d$source_records)+sum(readRDS("data/fenceline_daily_q1.rds")$source_records))
 testthat::expect_true(all(is.na(m$minimum[m$numeric_records==0])))
})

testthat::test_that("new module outputs render for normal and empty selections", {
 env<-new.env(parent=globalenv());sys.source("app.R",env)
 shiny::testServer(env$server,{
  session$setInputs(corr_site="CM2",corr_peer="CM6",corr_gas="h2s",corr_othergas="same",corr_dates=as.Date(c("2026-01-01","2026-03-31")),corr_detrend=FALSE,
    master_dates=as.Date(c("2026-01-01","2026-01-31")),master_pollutant="Hydrogen sulfide",master_networks="CCND",
    fence_pollutant="Benzene",fence_dates=as.Date(c("2026-07-01","2026-09-30")),fence_metric="median_detected_ppb",
    unusual_gas="h2s",unusual_dates=as.Date(c("2026-03-25","2026-03-31")),unusual_site="CM2",
    mobile_route=env$mobile_data$route[1],mobile_date=env$mobile_data$date[1],mobile_pollutant="Benzene",mobile_md=FALSE,
    tox_site=env$stationary_data$site[1],tox_family="VOCs",tox_parameter="Benzene",catalog_category="All",catalog_search="")
  for(id in c("corr_table","corr_pair","master_coverage","master_count","fence_summary","fence_mdl","unusual_coverage","unusual_status","mobile_coverage","mobile_peaks","tox_coverage","tox_table","exceptional_events"))testthat::expect_true(nzchar(output[[id]]),info=id)
  for(id in c("corr_map","corr_scatter","corr_residual","corr_timing","master_map","fence_plot","unusual_plot","mobile_map","mobile_plot","tox_plot"))testthat::expect_false(is.null(output[[id]]),info=id)
  for(p in c("Hydrogen cyanide","Hydrogen sulfide")){
   session$setInputs(fence_pollutant=p,fence_metric="detection_percent")
   testthat::expect_false(is.null(output$fence_plot))
   testthat::expect_match(output$fence_summary,"Phillips 66")
  }
  session$setInputs(corr_othergas="pm",corr_detrend=TRUE)
  testthat::expect_match(output$corr_pair,"hour-of-day adjusted")
  session$setInputs(unusual_dates=as.Date(c("2026-12-01","2026-12-07")),master_networks=character())
  testthat::expect_match(output$unusual_status,"No measurements")
  testthat::expect_match(output$master_coverage,"No records")
  testthat::expect_false(is.null(output$master_map))
 })
})


testthat::test_that("Shiny directory startup uses explicit module initialization", {
 testthat::expect_s3_class(shiny::shinyAppDir("."),"shiny.appobj")
})

testthat::test_that("ground/model pairing uses UTC and common-hour daily coverage", {
 local<-format(as.POSIXct("2026-03-25",tz="America/Denver")+0:47*3600,"%Y-%m-%d %H:%M:%S",tz="America/Denver")
 observed<-data.frame(local_time=local,CM1=seq_along(local))
 model<-data.frame(cell_id="cell1",valid_utc=format(as.POSIXct(local,tz="America/Denver"),"%Y-%m-%d %H:%M:%S",tz="UTC"),model_pm25=seq_along(local)+2,lead_hours=rep(1:24,2))
 map<-data.frame(station="CM1",cell_id="cell1")
 model$model_pm25[1:7]<-NA
 hourly<-pair_ground_model(observed,model,map,"CM1","2026-03-25","2026-03-26")
 testthat::expect_equal(nrow(hourly),41L)
 testthat::expect_true(all(hourly$residual== -2))
 daily<-pair_ground_model(observed,model,map,"CM1","2026-03-25","2026-03-26",TRUE)
 testthat::expect_equal(nrow(daily),1L)
 testthat::expect_equal(daily$date,"2026-03-26")
 testthat::expect_equal(daily$paired_hours,24L)
 testthat::expect_equal(daily$observed,mean(25:48))
 metrics<-model_metrics(hourly)
 testthat::expect_equal(metrics$bias_model_minus_observed,2)
 testthat::expect_equal(metrics$MAE,2)
 testthat::expect_equal(metrics$RMSE,2)
 testthat::expect_equal(metrics$Pearson,1)
 testthat::expect_equal(substr(model$valid_utc[1],12,13),"06")
 testthat::expect_equal(nrow(pair_ground_model(observed,model,map,"CM1","2026-01-01","2026-01-02")),0L)
})

testthat::test_that("NCAR archive preserves valid/run times, units and shared grid cell", {
 m<-read.csv("data/ncar_pm25.csv");loc<-read.csv("data/ncar_station_cells.csv")
 testthat::expect_equal(nrow(m),168L)
 testthat::expect_equal(length(unique(m$cell_id)),1L)
 testthat::expect_equal(length(unique(loc$station)),6L)
 testthat::expect_equal(length(unique(loc$cell_id)),1L)
 testthat::expect_true(all(m$unit=="ug/m3" & m$grid_km==12))
 testthat::expect_false(anyDuplicated(m$valid_utc)>0)
 lead<-as.numeric(difftime(as.POSIXct(m$valid_utc,tz="UTC"),as.POSIXct(m$initialization_utc,tz="UTC"),units="hours"))
 testthat::expect_equal(lead,m$lead_hours)
 testthat::expect_true(all(lead>=0 & lead<=48))
 testthat::expect_equal(m$model_pm25[m$valid_utc=="2026-03-25 10:00:00"],3.3988202,tolerance=1e-6)
})

testthat::test_that("ground/model UI renders hourly, daily and short-period selections", {
 env<-new.env(parent=globalenv());sys.source("app.R",env)
 shiny::testServer(env$server,{
  session$setInputs(model_site="CM2",model_dates=as.Date(c("2026-03-25","2026-03-31")),model_average="hourly")
  for(id in c("model_location","model_coverage","model_metrics"))testthat::expect_true(nzchar(output[[id]]),info=id)
  for(id in c("model_map","model_series","model_scatter","model_residual"))testthat::expect_false(is.null(output[[id]]),info=id)
  session$setInputs(model_site="CM6",model_average="daily")
  testthat::expect_match(output$model_coverage,"daily means")
  testthat::expect_false(is.null(output$model_series))
  session$setInputs(model_dates=as.Date(c("2026-03-25","2026-03-25")))
  testthat::expect_match(output$model_metrics,"Unavailable")
  testthat::expect_false(is.null(output$model_series))
 })
})
