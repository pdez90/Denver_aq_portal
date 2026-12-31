# Run from repository root after changing runtime code or dependencies.
options(repos = c(CRAN = "https://cloud.r-project.org"))
files <- c("app.R", list.files("R", full.names=TRUE, recursive=TRUE),
           list.files("data", full.names=TRUE, recursive=TRUE))
rsconnect::writeManifest(appDir=".", appFiles=files, appPrimaryDoc="app.R", appMode="shiny")
