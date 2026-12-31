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
