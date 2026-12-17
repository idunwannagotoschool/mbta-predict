dataPrep <- function(RTStart, RTEnd,
                     tt = subway_tt,
                     hw = subway_hw,
                     bus = bus,
                     stopTimesDt = stop_times,
                     overwrite = F) {
  
  selectRT(RTStart, RTEnd)
  
  if (!loadCache(delay) || overwrite) {
    delay <<- computeDelay(stopTimesDt, hw)
    toCache(delay, overwrite = overwrite)
  }
  
  if (!loadCache(dwell) || overwrite) {
    dwell <<- computeDwell(tt)
    toCache(dwell, overwrite = overwrite)
  }
  
  if (!loadCache(distr) || overwrite) {
    distr <<- buildDist(tt, hw, bus, dwell, delay)
    toCache(distr, overwrite = overwrite)
  }
}  

findStopsByName <- function(regexString) {
  if (!exists("stops")) stop("Load stops.txt first!")
  stops[grepl(regexString, stops$stop_name, ignore.case = TRUE),
        c("stop_id", "stop_name", "parent_station", "platform_name")] |> head(20)
}

findStopsById <- function(regexString) {
  if (!exists("stops")) stop("Load stops.txt first!")
  stops[grepl(regexString, stops$stop_id, ignore.case = TRUE),
        c("stop_id", "stop_name", "parent_station", "platform_name")] |> head(20)
}
