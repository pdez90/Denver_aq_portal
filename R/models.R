models_ui<-tabPanel("Models & forecasts",card(
 h3("NCAR forecasts and modeled regional context"),
 p("NCAR publishes experimental chemical-weather products covering Colorado. These can support regional-pattern and transport analysis alongside monitors. Model grid cells are estimates over an area, not additional measuring stations."),
 tags$table(class="table",tags$thead(tags$tr(tags$th("Product"),tags$th("Scale"),tags$th("Use in this portal"))),tags$tbody(
 tags$tr(tags$td("CONUS-AQ / WRF-Chem"),tags$td("4 km Colorado chemistry; 12 km continental US"),tags$td("Open official forecast maps for ozone, PM2.5 and related fields.")),
 tags$tr(tags$td("Front Range WRF"),tags$td("1.3 km; meteorology only"),tags$td("Wind and mixing context; this grid does not provide 1.3 km chemical concentrations.")),
 tags$tr(tags$td("WACCM"),tags$td("0.9° × 1.25° global grid; six-hour subset output"),tags$td("Broad transport/background context, with downloadable output through NCAR.")))),
 tags$ul(
 tags$li(tags$a(href="https://www.acom.ucar.edu/firex-aq/forecast.shtml",target="_blank",rel="noopener","Open NCAR WRF-Chem forecast maps")),
 tags$li(tags$a(href="https://www.acom.ucar.edu/melodies/forecast.shtml",target="_blank",rel="noopener","Open MELODIES-MONET model/observation evaluation")),
 tags$li(tags$a(href="https://www.acom.ucar.edu/waccm/forecast/",target="_blank",rel="noopener","Open WACCM chemistry and aerosol forecasts")),
 tags$li(tags$a(href="https://gdex.ucar.edu/datasets/d340000/",target="_blank",rel="noopener","NCAR GDEX: WRF-Chem numerical archive")),
 tags$li(tags$a(href="https://www.acom.ucar.edu/waccm/download",target="_blank",rel="noopener","WACCM regional subset request"))),
 div(class="notice","The Ground vs model tab compares an archived week of 12 km NCAR surface PM₂.₅ with CCND observations using public THREDDS subsets. Other model products and current forecast fields are external links. They are not included in the master measurement map or unusual-reading flags. GDEX account-based custom requests and WACCM requests have separate access requirements. Check current forecast availability and issue time on the provider page."),
 h3("How a model comparison should be interpreted"),
 p("Match the pollutant, surface level, units and averaging period, then pair a monitor with the appropriate model cell at the same valid time. Retain the model run time and lead time so a forecast is not confused with a later analysis. Evaluate bias and error against observations as well as correlation."),
 p("A monitor-minus-model difference includes model and measurement error, siting and unresolved variability. It is not a direct estimate of a local facility contribution. CO fire tracers can provide transport context but cannot be treated as the smoke fraction of measured PM2.5."),
 p("NCAR products are experimental research forecasts. For current public air-quality guidance, use ",tags$a(href="https://www.airnow.gov/","AirNow"),"."),
 tags$a(href="https://www2.acom.ucar.edu/model/wrf-chem-and-wrf-configuration-and-specifics","NCAR model configuration and grid documentation")," · ",
 tags$a(href="https://www2.acom.ucar.edu/gcm/waccm","WACCM documentation"),
 p("Product documentation checked December 30, 2026. Forecast products remain attributed to NCAR/UCAR; the portal's sole contributor is Dr Priyanka deSouza.")))
