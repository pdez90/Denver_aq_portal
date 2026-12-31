# Overview plus five task-oriented sections; networks are filters, not parallel top-level tabs.
portal_navigation<-function(...){
 panels<-list(...);names(panels)<-vapply(panels,function(p)p$attribs$title,character(1))
 body<-function(name)tagList(panels[[name]]$children)
 tabsetPanel(id='view',
  tabPanel('Overview',overview_ui,conditionalPanel("input.overview_network == 'CCND' || input.overview_network == 'Love My Air'",findings_ui)),
  tabPanel('Explore',archive_metrics,p(class='muted','Saved archive counts; fixed and fenceline locations may include colocated monitors.'),
   fluidRow(column(6,selectInput('explore_view',tags$span(class='sr-only','Explore the archive'),c('Map and selected site'='map','Mobile routes and measurements'='mobile','Stationary laboratory samples'='stationary'))),column(6,div(class='facility-links',actionButton('home_findings','See automatic findings'),actionButton('home_about','About and contact')))),
   conditionalPanel("input.explore_view == 'map'",div(class='home-map',body('Master map'))),
   conditionalPanel("input.explore_view == 'mobile'",body('CDPHE mobile')),
   conditionalPanel("input.explore_view == 'stationary'",body('CDPHE stationary'))),
  tabPanel('Compare',p(class='section-intro','Choose All sites to overlay monitor time series and look for shared peaks. Two sites / pollutants lets you choose each network and pollutant separately. Mobile comparisons includes measurements collected together along a route, or a route and a fixed site. Ground vs NCAR model compares measurements with the model data currently available.'),radioButtons('compare_view','Comparison',c('All sites · time series and shared patterns'='network','Two sites / pollutants'='sites','Mobile comparisons'='mobile','Ground vs NCAR model'='model'),selected='network',inline=TRUE),
   conditionalPanel("input.compare_view == 'network'",network_ui),
   conditionalPanel("input.compare_view == 'sites'",compare_ui),
   conditionalPanel("input.compare_view == 'mobile'",mobile_compare_ui),
   conditionalPanel("input.compare_view == 'model'",card(selectInput('model_network','Ground network',c('CCND','Love My Air','Facility fencelines','CDPHE stationary','CDPHE mobile')),
    conditionalPanel("input.model_network != 'CCND'",div(class='notice',textOutput('model_network_reason')))),
    conditionalPanel("input.model_network == 'CCND'",body('Ground vs model')))),
  tabPanel('Events',p(class='section-intro','Start by choosing a site and dates, then decide what should count as a high reading. Below the settings, you can explore the flagged readings, their timing and wind conditions, or several pollutants together.'),selectInput('event_view','What would you like to investigate?',c('Find and investigate high readings'='screen','Smoke and regulatory exceptional events'='context')),
   conditionalPanel("input.event_view == 'screen'",event_ui),conditionalPanel("input.event_view == 'context'",body('Smoke & events'))),
  tabPanel('Facilities',card(h3('Explore a facility'),
   p('Choose a facility, then use the Show menu or the buttons below to open the information you need. Start with the map to connect the facility with nearby measurements and compare readings.'),
   fluidRow(column(6,radioButtons('facility_site','Facility',c('Suncor'='Suncor','Phillips 66'='Phillips 66','Sinclair / Holly'='Sinclair / Holly','Cherokee power station · CEMS'='Cherokee'),inline=TRUE)),
   column(6,selectInput('facility_kind','Show',c('Fenceline concentrations'='fence','Stack emissions / CEMS'='stack','Map, plans and nearby measurements'='context','Permits and annual emissions'='permits','Compliance and enforcement'='records','Satellite thermal evidence'='satellite'),selected='context'))),
   div(class='facility-links',actionButton('facility_open_context','Connect measurements and wind'),actionButton('facility_open_records','Violations and enforcement'),actionButton('facility_open_permits','Permits and emissions'),actionButton('facility_open_rules','Air toxics laws and refinery rules')),
   p('Fenceline monitors measure pollutants in the air near a facility boundary. Continuous emissions monitoring systems, or CEMS, report emissions from stacks. A nearby air measurement alone cannot tell us which facility or other source caused it.')),
   conditionalPanel("input.facility_kind == 'context'",facility_context_ui),
   conditionalPanel("input.facility_kind == 'permits'",facility_permits_ui),
   conditionalPanel("input.facility_kind == 'records'",facility_records_ui),
   conditionalPanel("input.facility_kind == 'satellite'",satellite_ui),
   conditionalPanel("input.facility_kind == 'fence' && input.facility_site != 'Cherokee'",body('Fenceline comparison')),
   conditionalPanel("input.facility_kind == 'fence' && input.facility_site == 'Cherokee'",card(p('No Cherokee fenceline dataset is loaded. Select Stack emissions / CEMS for its EPA hourly emissions archive.'))),
   conditionalPanel("input.facility_kind == 'stack' && input.facility_site == 'Suncor'",body('Facility')),
   conditionalPanel("input.facility_kind == 'stack' && input.facility_site == 'Cherokee'",cherokee_ui),
   conditionalPanel("input.facility_kind == 'stack' && (input.facility_site == 'Phillips 66' || input.facility_site == 'Sinclair / Holly')",card(p('Fenceline data are loaded for this facility. No stack CEMS time series is loaded here; this is a portal coverage limitation, not a conclusion that monitoring or emissions do not exist.')))),
  tabPanel('Data & methods',p(class='section-intro','Use this section to understand the data behind a chart. Start with Coverage and downloads to check available dates, or choose health references, Colorado rules, and source information from the menu.'),selectInput('data_view','What would you like to learn about?',c('Health references and standards'='health','Colorado air toxics and rulemaking'='regulations','Coverage and downloads'='coverage','Additional source catalog'='catalog','Model products and forecasts'='models','Love My Air data quality'='quality','About, citation and contact'='about'),selected='coverage'),
   conditionalPanel("input.data_view == 'about'",about_ui),
   conditionalPanel("input.data_view == 'health'",health_ui),
   conditionalPanel("input.data_view == 'regulations'",regulation_ui),
   conditionalPanel("input.data_view == 'coverage'",card(h3('Coverage of the imported archive'),tableOutput('archive_coverage'),p('Headline counts describe this imported archive, not independent samples or citywide coverage. Fixed and fenceline locations have not been deduplicated for colocation.'),
    p('Source records count pollutant entries, not independent samples. Numeric values used are eligible for numeric summaries under source-specific screening rules. Dates span imported records and may include gaps; these are not claims about current operating status.'),
    p(paste('Mobile coverage includes',format(nrow(unique(mobile_cells[c('location')])),big.mark=','),'route/instrument cells within',format(length(unique(paste(mobile_cells$lat,mobile_cells$lon))),big.mark=','),'distinct rounded geographic cells. Repeat visits and different instruments may share a cell. Fixed-site counts include the full loaded partner roster, which extends beyond Denver.')),
    h3('Why are so few fenceline records used in numeric summaries?'),tableOutput('fence_audit'),
    p('Most source records are below the instrument’s detection limit. They remain in the archive counts but do not have an uncensored concentration for the detected-value summaries. They are not zero and have not been silently dropped from coverage. The remaining category includes missing values and other source flags. Detection limits and overlapping rolling windows differ across facilities.'),downloadButton('fence_audit_export','Download fenceline classification by day and path'),
    tags$details(tags$summary('What passes numeric screening in each network?'),p('CCND: finite exported measurements. Love My Air: finite values retained in the normalized provider history; historical quality flags are limited. CDPHE mobile: acceptable coordinates and unflagged pollutant values. CDPHE stationary: QC code zero and no qualifiers. Fenceline: detected numeric values under the source-specific parser. These screening rules differ; a higher retained fraction does not mean a network has cleaner air or better instruments.')),
    h3('Can we identify under-monitored neighborhoods?'),p('The map shows where imported measurements exist, and Automatic findings shows temporal gaps in the hourly archives. Neighborhood-level monitoring equity has not yet been assessed. Census populations, demographic indicators and cumulative-burden layers are not loaded, so this portal cannot yet rank neighborhoods by monitoring adequacy.'),
    h3('Additional analytical coverage'),tableOutput('portal_coverage')),body('Data and methods')),
   conditionalPanel("input.data_view == 'catalog'",body('Source catalog')),
   conditionalPanel("input.data_view == 'models'",body('Models & forecasts')),
   conditionalPanel("input.data_view == 'quality'",card(h3('Love My Air data quality'),p('Love My Air is one network across Explore, Compare and Events. These views use the provider graph history; all usable readings from the initial capture fall within site-hours already represented there and are not counted twice. This table preserves status flags from the original capture on December 30, 2026 at 18:22 UTC. Historic graph points have limited quality metadata; capture-time site status is not applied retroactively.'),checkboxInput('all','Include snapshot records that passed screening',FALSE),tableOutput('issues'))))
 )
}
register_portal<-function(input,output,session){
 observeEvent(input$facility_open_context,updateSelectInput(session,'facility_kind',selected='context'))
 observeEvent(input$facility_open_records,updateSelectInput(session,'facility_kind',selected='records'))
 observeEvent(input$facility_open_permits,updateSelectInput(session,'facility_kind',selected='permits'))
 observeEvent(input$facility_open_rules,{updateTabsetPanel(session,'view',selected='Data & methods');updateSelectInput(session,'data_view',selected='regulations')})
 observeEvent(input$facility_site,{if(is.null(input$facility_kind)||input$facility_kind%in%c('fence','stack'))updateSelectInput(session,'facility_kind',selected=if(input$facility_site=='Cherokee')'stack' else 'fence')})
 output$model_network_reason<-renderText({req(input$model_network);switch(input$model_network,
  'Love My Air'='Love My Air is now available in site-to-site comparisons and high-reading screens as provider PM2.5 AQI history. The public history endpoint supplies AQI/NowCast, not PM2.5 mass concentration. The NCAR field is µg/m³, so a defensible model comparison requires the underlying concentration history and matching model dates/grid cells. We do not invert AQI into concentration.',
  'Facility fencelines'='Loaded fenceline compounds are benzene, H2S and HCN; the imported NCAR field is PM2.5. These are different pollutants. Choose Two sites above to compare CCND hydrogen sulfide with first-quarter fenceline hydrogen sulfide daily summaries.',
  'CDPHE stationary'='The loaded CDPHE samples measure air toxics in 2025. The imported NCAR field is PM2.5 for March 25–31, 2026. Pollutant and date coverage do not match.',
  'CDPHE mobile'='The loaded mobile routes contain gases sampled in January–June 2026, not the PM2.5 field currently imported from NCAR. A moving-sensor comparison also requires sampling the model along its route.', 'Choose a ground network.')})
 output$portal_coverage<-renderTable({
  d<-do.call(rbind,lapply(split(observations,observations$network),function(x)data.frame(Network=x$network[1],First=min(x$date),Last=max(x$date),Sites=length(unique(x$station)),Loaded_measurements=paste(unique(x$pollutant),collapse=', '))))
  # Keep the full parameter inventory in downloads; avoid a wall of chemical names here.
  d$Loaded_measurements[nchar(d$Loaded_measurements)>150]<-'Multiple laboratory analytes; see stationary sample details and downloads'
  rbind(d,data.frame(Network=c('CDPHE mobile','Cherokee CEMS','NCAR PM2.5'),First=c(min(mobile_data$date),'2025-01-01',as.character(ncar_start)),Last=c(max(mobile_data$date),'2025-12-31',as.character(ncar_end)),Sites=c(NA,1,1),Loaded_measurements=c('Route-based gas measurements','Unit 4, 5 and 6 stack SO2, NOx and CO2 mass','Surface dry PM2.5; one 12 km cell')))
 },na='Routes',digits=0)
}
