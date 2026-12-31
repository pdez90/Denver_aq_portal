# Run from the repository root. Optional first argument selects an existing raw cache.
# install.packages(c("readxl", "xml2", "digest"))
options(timeout=180)
args <- commandArgs(trailingOnly=TRUE)
raw_dir <- if(length(args)) args[[1]] else "pipeline/cdphe_raw"
dir.create(raw_dir, recursive=TRUE, showWarnings=FALSE)
repo_url <- "https://www.colorado.gov/airquality/air_toxics_repo.aspx"
files <- c("2026_Q2_Commerce City-Suncor & Phillips 66.xlsx",
 "2026_Q2_N. Commerce City-HEP Terminal.xlsx",
 "ADCO_AQDxLite_annualfile_2025_v3.xlsx", "JFCO_AQDxLite_annualfile_2025_v2.xlsx",
 "HB21-1189 Q2 2026  read me.pdf")
source_url <- function(name) paste0(repo_url,"?action=open&file=",utils::URLencode(name,reserved=TRUE))
provenance <- data.frame(file=files, url=vapply(files,source_url,character(1)), stringsAsFactors=FALSE)
for (f in files) {
 path <- file.path(raw_dir,f)
 if(!file.exists(path)) download.file(source_url(f),path,mode="wb",quiet=TRUE)
}
provenance$sha256 <- vapply(file.path(raw_dir,files),digest::digest,character(1),algo="sha256",file=TRUE)
provenance$retrieved_utc <- format(file.info(file.path(raw_dir,files))$mtime,tz="UTC",format="%Y-%m-%dT%H:%M:%SZ")
# Retain the first recorded retrieval time on rebuild; reject silently revised inputs.
pinned <- "data/cdphe_sources.csv"
if(file.exists(pinned)) {
 old <- read.csv(pinned,stringsAsFactors=FALSE)
 idx <- match(provenance$file,old$file)
 stopifnot(all(is.na(idx) | provenance$sha256==old$sha256[idx]))
 provenance$retrieved_utc[!is.na(idx)] <- old$retrieved_utc[idx[!is.na(idx)]]
}
mobile <- list()
for(i in 1:2) {
 for (month in c("April","May","June")) {
  d <- as.data.frame(readxl::read_excel(file.path(raw_dir,files[i]),sheet=month,col_types="text"))
  names(d)[1] <- "asset"
  numeric_names <- grep("ppbV$|ppm$|^Latitude$|^Longitude$|mph$|deg$|percent$|_mb$|_F$",names(d),value=TRUE)
  for(n in numeric_names) d[[n]] <- as.numeric(d[[n]])
  d$route <- c("Suncor / Phillips 66","Holly Energy Partners")[i]
  d$source_file <- files[i]
  d$source_sheet <- month
  d$source_row <- seq_len(nrow(d))+1L
  d$date <- substr(d$Local_Time_MST,1,10)
  stopifnot(all(grepl("-0700$",d$Local_Time_MST)))
  d$time_utc <- format(as.POSIXct(d$Local_Time_MST,format="%Y-%m-%d %H:%M:%S%z",tz="UTC"),tz="UTC",usetz=FALSE)
  stopifnot(!anyNA(d$time_utc))
  mobile[[paste(i,month)]] <- d
  message(d$route[1]," / ",month,": ",nrow(d)," rows")
 }
}
mobile <- do.call(rbind,mobile); rownames(mobile)<-NULL
saveRDS(mobile,"data/cdphe_mobile.rds",compress="xz")
stationary <- list()
for(i in 3:4) for(sheet in grep("_data$",readxl::excel_sheets(file.path(raw_dir,files[i])),value=TRUE)) {
 d <- as.data.frame(readxl::read_excel(file.path(raw_dir,files[i]),sheet=sheet))
 d$datetime <- format(d$datetime, "%Y-%m-%d %H:%M:%S",tz="UTC")
 d$site <- c("Commerce City (Adams County)","Wheat Ridge (Jefferson County)")[i-2]
 d$family <- sub("_data$","",sheet)
 d$source_file <- files[i]
 d$source_sheet <- sheet
 d$source_row <- seq_len(nrow(d))+1L
 stationary[[paste(i,sheet)]] <- d
}
stationary <- do.call(rbind,stationary);rownames(stationary)<-NULL
saveRDS(stationary,"data/cdphe_stationary.rds",compress="xz")
flags <- do.call(rbind,lapply(c(1,3,4),function(i) {
 d <- as.data.frame(readxl::read_excel(file.path(raw_dir,files[i]),sheet="Qualifier Flags",skip=1,col_types="text",.name_repair="minimal"))[,1:3]
 names(d)<-c("flag","description","type")
 d$context <- if(i==1) "Mobile" else "Stationary"
 d[!is.na(d$flag),]
}))
write.csv(unique(flags),"data/cdphe_flags.csv",row.names=FALSE,na="")
# Preserve quarterly method detection limits by instrument platform and pollutant.
mdl <- as.data.frame(readxl::read_excel(file.path(raw_dir,files[1]),sheet="Quarterly Summary",range="B6:F12",col_names=FALSE,col_types="text",.name_repair="minimal"))
names(mdl) <- c("pollutant","CAT_LOD","EMU_LOD","CAT_MDL_ppbv","EMU_MDL_ppbv")
write.csv(mdl,"data/cdphe_mobile_mdl.csv",row.names=FALSE,na="")
# Index the provider's other downloads. Indexed is distinct from integrated.
html_file <- file.path(raw_dir,"repository.html")
if(!file.exists(html_file)) download.file(repo_url,html_file,quiet=TRUE)
doc <- xml2::read_html(html_file)
a <- xml2::xml_find_all(doc,"//a[@href]")
links <- data.frame(label=trimws(xml2::xml_text(a)),url=xml2::url_absolute(xml2::xml_attr(a,"href"),repo_url),stringsAsFactors=FALSE)
keep <- grepl("action=open&file=|drive.google.com/file/|fenceline|suncor.data.spectrumenvsoln|holly.data.spectrumenvsoln",links$url)
links <- unique(links[keep,])
links$category <- ifelse(grepl("20[0-9]{2}_Q[1-4]",links$label),"Mobile community monitoring",
 ifelse(grepl("MOOSE",links$label),"MOOSE mobile studies",
 ifelse(grepl("annualfile|AnnualFile",links$label,ignore.case=TRUE),"COATTS stationary monitoring",
 ifelse(grepl("fenceline|spectrumenvsoln",links$url),"Facility fenceline portals",
 ifelse(grepl("read me",links$label,ignore.case=TRUE),"Mobile methods",
 "Other studies, stationary data and reports")))))
links$availability <- ifelse(links$label %in% files,"Integrated in this release","Source link only")
write.csv(links,"data/cdphe_catalog.csv",row.names=FALSE,na="")
write.csv(provenance,pinned,row.names=FALSE,na="")
message("Saved ",nrow(mobile)," mobile records, ",nrow(stationary)," stationary results, ",nrow(links)," source links.")
