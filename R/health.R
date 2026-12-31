health_references<-read.csv('data/health_references.csv',stringsAsFactors=FALSE,check.names=FALSE)
health_choices<-function(pollutant){d<-health_references[health_references$pollutant==pollutant,];c('Automatic compatible reference'='auto',setNames(d$id,paste(d$agency,d$duration,paste(d$value,d$unit),sep=' · ')))}
health_reference_for<-function(d,id='auto'){
 fail<-function(reason)list(threshold=NA_real_,id=id,note=reason,url='')
 if(!nrow(d))return(fail('No health reference can be assessed without measurements.'))
 if(is.null(id)||!length(id)||id=='auto')id<-if(d$pollutant[1]=='PM2.5')'epa_pm25_day' else if(d$pollutant[1]=='PM2.5 AQI')'aqi_100' else if(d$pollutant[1]=='Hydrogen sulfide')'oehha_h2s_1_hour' else ''
 h<-health_references[health_references$id==id,]
 if(nrow(h)!=1)return(fail('No health reference implemented for this selection. Browse Health references for other duration-specific values.'))
 ok<-identical(d$pollutant[1],h$pollutant)&&identical(d$unit[1],h$screen_unit)
 rule<-h$screen_rule
 ok<-ok&&switch(rule,pm25_daily=d$interval[1]=='daily'&&(!'method'%in%names(d)||grepl('Daily mean',d$method[1])),lma_aqi=d$interval[1]=='hourly',ccnd_h2s_hourly=d$interval[1]=='hourly'&&'network'%in%names(d)&&d$network[1]=='CCND'&&'method'%in%names(d)&&grepl('Rolling one-hour',d$method[1]),FALSE)
 if(!ok)return(fail(paste('No health reference screening for this combination:',h$agency,h$duration,'requires matching pollutant, units, averaging method and coverage. Chronic, 8-hour and 30-minute references are context only; detected-value daily medians are not exposure means.')))
 list(threshold=h$screen_value,id=h$id,note=paste(h$agency,h$duration,'reference:',h$value,h$unit,'.',h$note),url=h$source_url)
}
health_ui<-card(h3('Health references: compare like exposure periods'),
 p('Choose a pollutant to see published reference levels from different agencies. Read the exposure period and purpose alongside each value: a one-hour reference answers a different question from a long-term reference. Use Open high-reading screens below to explore whether compatible measurements cross a reference.'),
 p('A reference crossing calls for closer evaluation; it does not predict an individual health effect or establish a violation. Values below a reference do not establish zero risk. Noncancer RELs and RfCs do not quantify cancer risk or mixture effects.'),
 fluidRow(column(5,selectInput('health_pollutant','Pollutant',sort(unique(health_references$pollutant)),'Hydrogen sulfide')),column(7,checkboxGroupInput('health_agencies','Sources',unique(health_references$agency),selected=unique(health_references$agency),inline=TRUE))),
 uiOutput('health_table'),
 p('Keep averaging time and purpose alongside the number: an annual or lifetime reference cannot be tested against a single hour, and a 30-minute standard cannot be assessed from hourly summaries. State references are shown for context; they do not automatically apply as Colorado legal limits. This is a curated selection, not an inventory of every state standard.'),
 p('For a direct comparison in mass units: EPA IRIS H2S 0.002 mg/m³ = 2 µg/m³; benzene 0.03 mg/m³ = 30 µg/m³. Compare those chronic noncancer references with OEHHA chronic values, not acute RELs. Differences reflect assessments and endpoints, not a ranking of agency quality.'),
 downloadButton('health_export','Download references and sources'),actionButton('health_events','Open high-reading screens'),
 tags$details(tags$summary('Which measurements can be screened here?'),p('CCND hourly H2S can be screened against OEHHA acute REL (approximately 30.1 ppb under the stated conversion) or the California 30 ppb hourly standard. CCND PM2.5 uses daily means with at least 18 hourly values against the EPA 35 µg/m³ level. Love My Air retains the provider AQI category. Other durations remain reference information until compatible measurement processing is available.')))
register_health<-function(input,output,session){
 output$health_table<-renderUI({req(input$health_pollutant);d<-health_references[health_references$pollutant==input$health_pollutant&health_references$agency%in%input$health_agencies,];if(!nrow(d))return(p('Select at least one source.'))
  div(style='overflow-x:auto',tags$table(class='table table-striped',tags$thead(tags$tr(lapply(c('Source / purpose','Exposure period','Published level','How to interpret / source'),tags$th))),tags$tbody(lapply(seq_len(nrow(d)),function(i){r<-d[i,];tags$tr(tags$td(strong(r$agency),br(),r$kind),tags$td(r$duration),tags$td(strong(paste(r$value,r$unit))),tags$td(r$form,br(),r$note,br(),tags$a(href=r$source_url,target='_blank',rel='noopener','Primary source'),paste(' · checked',r$reviewed)))}))))})
 output$health_export<-downloadHandler(function()'health_references.csv',function(file)write.csv(health_references,file,row.names=FALSE,na=''))
 observeEvent(input$health_events,updateTabsetPanel(session,'view',selected='Events'))
 observeEvent(input$screen_health_catalog,{updateTabsetPanel(session,'view',selected='Data & methods');updateSelectInput(session,'data_view',selected='health');m<-series_catalog[series_catalog$id==input$screen_id,];if(nrow(m))updateSelectInput(session,'health_pollutant',selected=m$pollutant[1])})
}
