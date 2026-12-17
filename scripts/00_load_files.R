#########################################
# loadCache:                            #
#   pairs with toCache                  #
#     takes base name                   #
# loadGTFSGroup:                        #
#   for GTFS cache files specifically   #
#     takes full name with dir          #
#########################################

library(arrow)
library(qs2)
library(data.table)

loadParquet <- function(obj, dir = "raw_data/MBTA_GTFS") {
  file_path <- file.path(dir, paste0(obj, ".parquet"))
  if (file.exists(file_path)){
    parquet <- setDT(read_parquet(file_path))
    assign(obj, parquet, envir = globalenv())
    return(invisible(TRUE))
  } else return(invisible(FALSE))
}

toCache <- function(obj, dir = "cache", overwrite = T, str = F) {
  obj_name <- if (str) obj else deparse1(substitute(obj))
  file_path <- file.path(dir, paste0(obj_name, ".qdata"))
  if (!file.exists(file_path) || overwrite) {
    if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
    qd_save(obj, file_path, warn_unsupported_types = FALSE)
  }
  invisible(file_path)
}

loadCache <- function(obj, dir = "cache", str = F) {
  obj_name <- if (str) obj else deparse1(substitute(obj))
  file_path <- file.path(dir, paste0(obj_name, ".qdata"))
  if (file.exists(file_path)){
    cache <- qd_read(file_path)
    if (is.data.frame(cache)) {
      setDT(cache)
    }
    assign(obj_name, cache, envir = globalenv())
    return(invisible(TRUE))
  } else return(invisible(FALSE))
}

loadGTFSGroup <- function(objs) {
  vec <- file.exists(objs)
  res <- objs[vec]
  if (length(res) == 0) return(data.table())
  dts <- vector("list", length(res))
  for (i in 1:length(res)) {
    dts[[i]] <- qs_read(res[i])
  }
  out <- rbindlist(dts, fill = TRUE)
  invisible(out)
}

loadGTFS <- function() {
  gtfsStaticFiles <- c("stops", "trips", "transfers", "stop_times", "calendar", "calendar_dates")
  for (f in gtfsStaticFiles) loadParquet(f)
}

selectRT <- function(RTStart, RTEnd) {
  startDate <- as.IDate(RTStart)
  endDate   <- as.IDate(RTEnd)
  if (startDate > endDate) stop("Start Date must be on or before End Date")
  seq     <- unique(format(seq(startDate, endDate, by = "days"), "%Y-%m"))
  
  dataType <- c("bus", "subway_hw", "subway_tt")
  fileDir  <- file.path("GTFS_cache", dataType)
  res <- grepv(paste0(seq, collapse = "|"), list.files(fileDir, full.names = T))

  busRes <- grepv("Bus", res)
  subwayHWRes <- grepv("Headways", res)
  subwayTTRes <- grepv("TravelTimes", res)
  
  if (!length(busRes) > 0 || !length(subwayHWRes) > 0 || !length(subwayTTRes) > 0) return(invisible(FALSE))
  
  bus <<- loadGTFSGroup(busRes)[service_date >= startDate & service_date <= endDate]
  subway_hw <<- loadGTFSGroup(subwayHWRes)[service_date >= startDate & service_date <= endDate]
  subway_tt <<- loadGTFSGroup(subwayTTRes)[service_date >= startDate & service_date <= endDate]
  invisible(TRUE)
}
