ncar_pm<-read_data("ncar_pm25")
ncar_cells<-read_data("ncar_station_cells")
ncar_outline<-read_data("ncar_cell_outline")
ncar_start<-min(as.Date(substr(ncar_pm$local_time,1,10)))
ncar_end<-max(as.Date(substr(ncar_pm$local_time,1,10)))
model_ui<-tabPanel("Ground vs model",card(
 h3("Ground PM₂.₅ versus NCAR WRF-Chem"),
 p("Choose a ground station, dates and an hourly or daily comparison. The first chart shows all six CCND stations together; the charts below focus on your selected station. Look for times when measurements and the model rise together, then inspect their differences. Those differences can reflect model or instrument limitations as well as spatial variation."),
 p(paste("Compare CCND ground observations with archived NCAR CONUS-AQ surface dry PM₂.₅ estimates. Available local dates:",ncar_start,"to",ncar_end,". This is a historical exploratory comparison, not a current forecast or a formal assessment of forecast performance.")),
 div(class="notice","All six CCND stations map to the same 12 km model cell. The model provides one regional-scale time series here, not six independent estimates or fenceline-scale predictions. The finer 4 km product is not imported in this comparison."),
 fluidRow(column(3,selectInput("model_site","Ground station",sites,selected="CM2")),
 column(5,dateRangeInput("model_dates","Local dates",start=max(ncar_start,ncar_end-6),end=ncar_end,min=ncar_start,max=ncar_end)),
 column(4,selectInput("model_average","Comparison",c("Hourly clock-label match"="hourly","Daily means: at least 18 paired hours"="daily")))),
 p("Ground hourly blocks are matched to model valid-time labels after converting local MST/MDT to UTC. Model output is a surface diagnostic at the valid time; identical averaging intervals are not verified. Dry modeled aerosol may differ from the ground instrument's response. Daily means use only hours available in BOTH series."),
 h3("All six stations and the NCAR cell"),plotOutput("model_all_series",height="350px"),downloadButton("model_all_export","Download all six matched station series"),
 h3("Station and model-cell coverage"),leafletOutput("model_map",height="300px"),textOutput("model_location"),
 h3("Measured and modeled concentrations"),plotOutput("model_series",height="280px"),textOutput("model_coverage"),
 p("Teal: ground measurement. Orange: NCAR modeled surface dry PM₂.₅. Units: µg/m³. Lines connect available paired observations; a gap is not a zero."),
 h3("Agreement across stations"),tableOutput("model_metrics"),
 p("Bias is MODEL minus OBSERVED; positive bias means the model is higher. MAE is mean absolute error; RMSE gives greater weight to large errors. Correlations require 24 hourly pairs or three daily pairs and nonconstant values. Each station is scored on its own available paired hours. Short, serially correlated records cannot establish statistical significance or general model skill."),
 fluidRow(column(6,plotOutput("model_scatter",height="260px")),column(6,plotOutput("model_residual",height="260px"))),
 p("The residual shown is OBSERVED minus MODEL. It combines unresolved spatial variability, instrument differences, timing mismatch and model error; it is not a quantified local-source contribution."),
 downloadButton("model_export","Download matched comparison")," ",downloadButton("model_raw_export","Download archived model cell values"),
 tags$details(tags$summary("Model provenance and limitations"),
 p("NCAR GDEX dataset d340000; WRF-Chem V4.1.2, d01, 12 km spacing; variable PM2_5_DRY_SFC, native units ug/m3. The nearest cell center is selected by great-circle distance using the saved CCND coordinate roster. The outline is approximated from neighboring grid centers. Historical station relocations remain unverified."),
 p("Each hourly record retains valid time, initialization time, lead hours, grid coordinates and source URL through ncar_sources. The archive combines the available daily forecast runs; it is not a single run's trajectory. Initialization time is not publication time: this archive does not establish when a forecast was publicly available. Source checksums cover the provider NCSS NetCDF subsets, not the entire upstream NetCDF file. Observations are preserved, never interpolated or zero-filled."),
 tags$a(href="https://gdex.ucar.edu/datasets/d340000/","NCAR dataset and citation (DOI 10.5065/7J5P-MC95)")," · ",tags$a(href="https://www2.acom.ucar.edu/model/wrf-chem-and-wrf-configuration-and-specifics","Model configuration"))))
register_model_comparison<-function(input,output,session){
 daily<-reactive(identical(input$model_average,"daily"))
 paired<-function(station){req(station %in% sites,length(input$model_dates)==2,input$model_average);pair_ground_model(net$pm,ncar_pm,ncar_cells,station,input$model_dates[1],input$model_dates[2],daily())}
 pair<-reactive(paired(input$model_site))
 all_pairs<-reactive(do.call(rbind,lapply(sites,function(s){d<-paired(s);d$station<-rep(s,nrow(d));d})))
 output$model_all_series<-renderPlot({
  d<-all_pairs();validate(need(nrow(d)>0,"No overlapping model and ground data."));t<-if(daily())as.Date(d$date) else as.POSIXct(d$valid_utc,tz="UTC");cols<-setNames(c("#005A70","#00724B","#523A8A","#A1265C","#4F5B00","#153F9C"),sites)
  par(mar=c(4,4.7,2,1));plot(range(t),range(c(d$observed,d$model_pm25)),type="n",xlab=if(daily())"Local date" else "UTC",ylab="PM2.5 (ug/m3)")
  for(s in sites){z<-d[d$station==s,];tt<-if(daily())as.Date(z$date) else as.POSIXct(z$valid_utc,tz="UTC");points(tt,z$observed,pch=16,col=cols[s],cex=.85)}
  if(!daily()){model<-unique(d[c("valid_utc","model_pm25")]);model<-model[order(model$valid_utc),];lines(as.POSIXct(model$valid_utc,tz="UTC"),model$model_pm25,col="#A33D00",lwd=2.5)}else{for(s in sites){z<-d[d$station==s,];points(as.Date(z$date),z$model_pm25,col="#A33D00",pch=4,cex=1)}}
  legend("topright",c(sites,if(daily())"NCAR matched-hour daily means" else "NCAR cell"),col=c(cols,"#A33D00"),pch=c(rep(16,6),if(daily())4 else NA),lty=c(rep(NA,6),if(daily())NA else 1),bty="n",ncol=3,cex=.85)
 })
 output$model_all_export<-downloadHandler(function()"all_CCND_vs_NCAR.csv",function(file)write.csv(all_pairs(),file,row.names=FALSE,na=""))
 output$model_map<-renderLeaflet({
  req(input$model_site);d<-ncar_cells;outline<-ncar_outline
  m<-leaflet()|>addTiles(urlTemplate="https://tile.openstreetmap.org/{z}/{x}/{y}.png",attribution='&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors')|>
   fitBounds(min(outline$lon),min(outline$lat),max(outline$lon),max(outline$lat))
  for(cell in unique(outline$cell_id)){
   z<-outline[outline$cell_id==cell,];m<-m|>addPolygons(lng=z$lon,lat=z$lat,color="#ba6c22",fillOpacity=.12,weight=2,popup=paste("Approximate 12 km cell footprint:",cell))
  }
  centers<-unique(d[c("grid_lon","grid_lat","cell_id")])
  m|>addCircleMarkers(lng=centers$grid_lon,lat=centers$grid_lat,radius=8,color="#ba6c22",label="NCAR grid center")|>
   addCircleMarkers(lng=d$station_lon,lat=d$station_lat,radius=ifelse(d$station==input$model_site,9,5),color="#087f78",label=d$station,labelOptions=labelOptions(noHide=TRUE,direction="top"))
 })
 output$model_location<-renderText({req(input$model_site);d<-ncar_cells[ncar_cells$station==input$model_site,];paste(d$station,"is",round(d$distance_km,2),"km from cell",d$cell_id,"center.")})
 output$model_metrics<-renderTable({
  d<-do.call(rbind,lapply(sites,function(station)cbind(station=station,model_metrics(paired(station),if(daily())3L else 24L))))
  names(d)<-c("Station","Pairs","Ground mean","Model mean","Bias","MAE","RMSE","Pearson r","Spearman rho");d
 },digits=3,na="Unavailable")
 output$model_coverage<-renderText({
  d<-pair();if(!nrow(d))return("No finite matched observations meet this selection.")
  lead<-if(daily())c(d$minimum_lead_hours,d$maximum_lead_hours) else d$lead_hours
  paste(nrow(d),if(daily())"paired daily means from" else "paired hourly labels from",sum(d$paired_hours),"common hours; model lead time",min(lead),"to",max(lead),"hours.")
 })
 output$model_series<-renderPlot({
  d<-pair();validate(need(nrow(d)>0,"No matched observations for this selection."))
  t<-if(daily())as.Date(d$date) else as.POSIXct(d$valid_utc,tz="UTC")
  par(mar=c(4,4.7,1,1));plot(t,d$observed,type="o",pch=16,cex=.85,lwd=1.6,col="#087f78",ylim=range(c(d$observed,d$model_pm25)),xlab=if(daily())"Local date" else "Valid time (UTC)",ylab="PM2.5 (ug/m3)",bty="l")
  lines(t,d$model_pm25,type="o",pch=16,cex=.85,lwd=1.6,col="#ba6c22")
  legend("topright",legend=c("Ground","NCAR"),col=c("#087f78","#ba6c22"),lty=1,bty="n")
 })
 output$model_scatter<-renderPlot({
  d<-pair();validate(need(nrow(d)>1,"Need at least two pairs."));lim<-range(c(d$observed,d$model_pm25))
  par(mar=c(4.7,4.7,1,1));plot(d$observed,d$model_pm25,pch=16,col=adjustcolor("#087f78",.6),xlab="Observed PM2.5 (ug/m3)",ylab="Modeled PM2.5 (ug/m3)",xlim=lim,ylim=lim,bty="l");abline(0,1,lty=2,col="#777777")
 })
 output$model_residual<-renderPlot({
  d<-pair();validate(need(nrow(d)>0,"No matched observations."));t<-if(daily())as.Date(d$date) else as.POSIXct(d$valid_utc,tz="UTC")
  par(mar=c(4.7,4.7,1,1));plot(t,d$residual,type="o",pch=16,cex=.85,lwd=1.6,col="#087f78",xlab=if(daily())"Local date" else "Valid time (UTC)",ylab="Observed - model (ug/m3)",bty="l");abline(h=0,lty=2,col="#777777")
 })
 output$model_export<-downloadHandler(function()"ground_vs_NCAR_PM25.csv",function(file){d<-pair();d$station<-rep(input$model_site,nrow(d));d$comparison<-rep(input$model_average,nrow(d));d$unit<-rep("ug/m3",nrow(d));d$pollutant<-rep("PM2.5",nrow(d));d$model_variable<-rep("PM2_5_DRY_SFC",nrow(d));write.csv(d,file,row.names=FALSE,na="")})
 output$model_raw_export<-downloadHandler(function()"NCAR_PM25_archived_cell.csv",function(file)file.copy("data/ncar_pm25.csv",file))
}
