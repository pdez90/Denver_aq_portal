# Summarize one-minute records over [label - 60 minutes, label), in UTC.
# Direction is speed-weighted circular mean, never an arithmetic angle mean.
summarize_ccnd_wind<-function(d,minimum=45L,resultant_min=.2){
 d<-data.table::as.data.table(d)
 stopifnot(!anyDuplicated(paste(d$station,d$time_utc)))
 d[,label:=format(as.POSIXct((floor(as.numeric(as.POSIXct(time_utc,tz='UTC'))/3600)+1)*3600,origin='1970-01-01',tz='UTC'),'%Y-%m-%d %H:%M:%S',tz='UTC')]
 out<-d[,{
  speed_ok<-is.finite(speed_mph)&speed_mph>=0;direction_ok<-is.finite(direction_raw)&direction_raw>=0&direction_raw<=360
  paired<-speed_ok&direction_ok;n<-sum(paired);ns<-sum(speed_ok);v<-speed_mph[paired]*.44704;a<-direction_raw[paired]*pi/180
  mean_speed<-if(ns>=minimum)mean(speed_mph[speed_ok])*.44704 else NA_real_
  east<-if(n)mean(v*sin(a)) else NA_real_;north<-if(n)mean(v*cos(a)) else NA_real_
  strength<-if(n&&sum(v)>0)sqrt(east^2+north^2)/mean(v) else NA_real_
  direction<-if(n>=minimum&&is.finite(strength)&&strength>=resultant_min&&is.finite(mean_speed)&&mean_speed>=.5)(atan2(east,north)*180/pi)%%360 else NA_real_
  list(time_utc=label[1],speed_ms=mean_speed,direction=direction,source_minutes=.N,valid_speed_minutes=ns,valid_direction_minutes=n,resultant=strength,invalid_speed_minutes=sum(!speed_ok),invalid_direction_minutes=sum(!direction_ok))
 },by=.(station,label)]
 out$label<-NULL;as.data.frame(out)
}
