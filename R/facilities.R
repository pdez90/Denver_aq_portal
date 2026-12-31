cherokee<-readRDS('data/cherokee_cems.rds')
cherokee_ui<-card(h3('Cherokee — EPA facility 469'),
 p('2025 hourly unit-level emissions from EPA CAMPD. Units 4, 5 and 6 are present. These are stack mass emissions, not ambient concentrations. Part 75 reporting includes measured, calculated and substitute data; the source indicators remain available below and in the download. Missing values are never treated as zero.'),
 fluidRow(column(4,selectInput('cems_unit','Generating unit',sort(unique(cherokee[['Unit ID']])),'5')),
 column(4,selectInput('cems_pollutant','Reported mass',c('NOx (lb)'='NOx Mass (lbs)','SO2 (lb)'='SO2 Mass (lbs)','CO2 (short tons)'='CO2 Mass (short tons)'))),
 column(4,dateRangeInput('cems_dates','Reporting dates',start='2025-01-01',end='2025-01-31',min='2025-01-01',max='2025-12-31'))),
 p('Source hours are local standard time (MST, UTC−07), without daylight saving changes. This graph preserves those source clock labels. Emissions are reported per unit and must not be added to fenceline or community concentrations.'),
 plotOutput('cems_plot',height='300px'),tableOutput('cems_coverage'),tableOutput('cems_indicators'),downloadButton('cems_export','Download Cherokee unit-hour records'),
 tags$a(href='https://campd.epa.gov/data/bulk-data-files','EPA CAMPD source and newer releases'))
register_facilities<-function(input,output,session){
 selected<-reactive({req(input$cems_unit,input$cems_pollutant,length(input$cems_dates)==2);cherokee[cherokee[['Unit ID']]==input$cems_unit&cherokee$Date>=as.character(input$cems_dates[1])&cherokee$Date<=as.character(input$cems_dates[2]),]})
 output$cems_plot<-renderPlot({d<-selected();v<-d[[input$cems_pollutant]];validate(need(any(is.finite(v)),'No reported numeric mass for this unit and period. A gap is not zero.'));t<-as.POSIXct(paste(d$Date,sprintf('%02d:00:00',d$Hour)),tz='Etc/GMT+7');par(mar=c(4,4.5,1,1));plot(t,v,type='l',col='#087f78',xlab='Source local standard time (MST)',ylab=input$cems_pollutant,bty='l')})
 output$cems_coverage<-renderTable({d<-selected();v<-d[[input$cems_pollutant]];data.frame(Unit=input$cems_unit,Reported_rows=nrow(d),Numeric_mass_hours=sum(is.finite(v)),Missing_mass_hours=sum(!is.finite(v)),Positive_operating_hours=sum(d[['Operating Time']]>0,na.rm=TRUE))},digits=0)
 output$cems_indicators<-renderTable({d<-selected();p<-sub(' Mass.*','',input$cems_pollutant);as.data.frame(table(Indicator=d[[paste(p,'Mass Measure Indicator')]],useNA='ifany'))})
 output$cems_export<-downloadHandler(function()'Cherokee_CAMPD_unit_hours.csv',function(file)write.csv(selected(),file,row.names=FALSE,na=''))
}
