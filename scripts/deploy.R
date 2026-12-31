# Uses the account already configured in rsconnect; never put tokens here.
options(repos = c(CRAN = "https://cloud.r-project.org"))
files <- c("app.R", list.files("R", full.names=TRUE, recursive=TRUE),
           list.files("data", full.names=TRUE, recursive=TRUE))
rsconnect::deployApp(appDir=".", appFiles=files, appPrimaryDoc="app.R",
  appId="01a2c9f5-6804-f9f1-7373-3652f8f572c8",
  appName="denver-air-quality-observatory", appTitle="Denver Air Quality Observatory",
  account="pdez90", server="connect.posit.cloud", launch.browser=FALSE,
  appMode="shiny")
