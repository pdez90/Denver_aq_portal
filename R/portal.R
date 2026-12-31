# Five task-oriented sections; networks are filters, not parallel top-level tabs.
portal_navigation<-function(...){
 panels<-list(...);names(panels)<-vapply(panels,function(p)p$attribs$title,character(1))
 body<-function(name)tagList(panels[[name]]$children)
 tabsetPanel(id='view',
  tabPanel('Explore',selectInput('explore_view','Explore',c('Master map and selected site'='map','Mobile routes and measurements'='mobile','Stationary laboratory samples'='stationary')),
   conditionalPanel("input.explore_view == 'map'",body('Master map')),
   conditionalPanel("input.explore_view == 'mobile'",body('CDPHE mobile')),
   conditionalPanel("input.explore_view == 'stationary'",body('CDPHE stationary'))),
  tabPanel('Compare',radioButtons('compare_view','Comparison',c('Two sites'='sites','All sites · regional / local patterns'='network','Ground vs NCAR model'='model'),inline=TRUE),
   conditionalPanel("input.compare_view == 'network'",network_ui),
   conditionalPanel("input.compare_view == 'sites'",compare_ui),
   conditionalPanel("input.compare_view == 'model'",card(selectInput('model_network','Ground network',c('CCND','Love My Air','Facility fencelines','CDPHE stationary','CDPHE mobile')),
    conditionalPanel("input.model_network != 'CCND'",div(class='notice',textOutput('model_network_reason')))),
    conditionalPanel("input.model_network == 'CCND'",body('Ground vs model')))),
  tabPanel('Events',selectInput('event_view','Event analysis',c('High-reading screens'='screen','Smoke and regulatory exceptional events'='context')),
   conditionalPanel("input.event_view == 'screen'",event_ui),conditionalPanel("input.event_view == 'context'",body('Smoke & events'))),
  tabPanel('Facilities',card(h3('Facility evidence'),
   fluidRow(column(6,radioButtons('facility_site','Facility',c('Suncor'='Suncor','Phillips 66'='Phillips 66','Sinclair / Holly'='Sinclair / Holly','Cherokee power station · CEMS'='Cherokee'),inline=TRUE)),
   column(6,selectInput('facility_kind','Show',c('Fenceline concentrations'='fence','Stack emissions / CEMS'='stack','Map, plans and nearby measurements'='context','Permits and annual emissions'='permits','Compliance and enforcement'='records','Satellite thermal evidence'='satellite')))),
   p('Fenceline monitors measure ambient concentrations near facility boundaries. CEMS/Part 75 data describe stack emissions. These answer different questions and do not imply that a facility caused a nearby ambient reading.')),
   conditionalPanel("input.facility_kind == 'context'",facility_context_ui),
   conditionalPanel("input.facility_kind == 'permits'",facility_permits_ui),
   conditionalPanel("input.facility_kind == 'records'",facility_records_ui),
   conditionalPanel("input.facility_kind == 'satellite'",satellite_ui),
   conditionalPanel("input.facility_kind == 'fence' && input.facility_site != 'Cherokee'",body('Fenceline comparison')),
   conditionalPanel("input.facility_kind == 'fence' && input.facility_site == 'Cherokee'",card(p('No Cherokee fenceline dataset is loaded. Select Stack emissions / CEMS for its EPA hourly emissions archive.'))),
   conditionalPanel("input.facility_kind == 'stack' && input.facility_site == 'Suncor'",body('Facility')),
   conditionalPanel("input.facility_kind == 'stack' && input.facility_site == 'Cherokee'",cherokee_ui),
   conditionalPanel("input.facility_kind == 'stack' && (input.facility_site == 'Phillips 66' || input.facility_site == 'Sinclair / Holly')",card(p('Fenceline data are loaded for this facility. No stack CEMS time series is loaded here; this is a portal coverage limitation, not a conclusion that monitoring or emissions do not exist.')))),
  tabPanel('Data & methods',selectInput('data_view','Information',c('Health references and standards'='health','Colorado air toxics and rulemaking'='regulations','Coverage and downloads'='coverage','Additional source catalog'='catalog','Model products and forecasts'='models','Love My Air data quality'='quality'),selected='coverage'),
   conditionalPanel("input.data_view == 'health'",health_ui),
   conditionalPanel("input.data_view == 'regulations'",regulation_ui),
   conditionalPanel("input.data_view == 'coverage'",card(h3('What is loaded — and what is missing'),tableOutput('portal_coverage'),p('First and last dates are bounds, not a promise of complete coverage. Use comparison and event controls to see matched counts and gaps. Stationary samples are intermittent; mobile measurements follow routes. AQI and concentration are kept separate.')),body('Data and methods')),
   conditionalPanel("input.data_view == 'catalog'",body('Source catalog')),
   conditionalPanel("input.data_view == 'models'",body('Models & forecasts')),
   conditionalPanel("input.data_view == 'quality'",card(h3('Love My Air data quality'),p('Love My Air is one network across Explore, Compare and Events. These views use the provider graph history; all usable readings from the initial capture fall within site-hours already represented there and are not counted twice. This table preserves status flags from the original capture on December 30, 2026 at 18:22 UTC. Historic graph points have limited quality metadata; capture-time site status is not applied retroactively.'),checkboxInput('all','Include snapshot records that passed screening',FALSE),tableOutput('issues'))))
 )
}
register_portal<-function(input,output,session){
 observeEvent(input$facility_site,{if(is.null(input$facility_kind)||input$facility_kind%in%c('fence','stack'))updateSelectInput(session,'facility_kind',selected=if(input$facility_site=='Cherokee')'stack' else 'fence')})
 output$model_network_reason<-renderText({req(input$model_network);switch(input$model_network,
  'Love My Air'='Love My Air is now available in site-to-site comparisons and high-reading screens as provider PM2.5 AQI history. The public history endpoint supplies AQI/NowCast, not PM2.5 mass concentration. The NCAR field is µg/m³, so a defensible model comparison requires the underlying concentration history and matching model dates/grid cells. We do not invert AQI into concentration.',
  'Facility fencelines'='Loaded fenceline compounds are benzene, H2S and HCN; the imported NCAR field is PM2.5. These are different pollutants. Use Sites and networks to compare CCND H2S with first-quarter fenceline H2S daily summaries.',
  'CDPHE stationary'='The loaded CDPHE samples measure air toxics in 2025. The imported NCAR field is PM2.5 for March 25–31, 2026. Pollutant and date coverage do not match.',
  'CDPHE mobile'='The loaded mobile routes contain gases sampled in April–June 2026, not the PM2.5 field and dates currently imported from NCAR. A moving-sensor comparison also requires sampling the model along its route.', 'Choose a ground network.')})
 output$portal_coverage<-renderTable({
  d<-do.call(rbind,lapply(split(observations,observations$network),function(x)data.frame(Network=x$network[1],First=min(x$date),Last=max(x$date),Sites=length(unique(x$station)),Loaded_measurements=paste(unique(x$pollutant),collapse=', '))))
  # Keep the full parameter inventory in downloads; avoid a wall of chemical names here.
  d$Loaded_measurements[nchar(d$Loaded_measurements)>150]<-'Multiple laboratory analytes; see stationary sample details and downloads'
  rbind(d,data.frame(Network=c('CDPHE mobile','Cherokee CEMS','NCAR PM2.5'),First=c('2026-04-01','2025-01-01',as.character(ncar_start)),Last=c('2026-06-09','2025-12-31',as.character(ncar_end)),Sites=c(NA,1,1),Loaded_measurements=c('Route-based gas measurements','Unit 4, 5 and 6 stack SO2, NOx and CO2 mass','Surface dry PM2.5; one 12 km cell')))
 },na='Routes',digits=0)
}
