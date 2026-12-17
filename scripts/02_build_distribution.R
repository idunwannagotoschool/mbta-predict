###########################################################
# distribution$pool_list[[key]]                           #
#                                                         #
# Keys format:                                            #
#   tt:                                                   #
#     route_id|direction_id|from_stop_id|to_stop_id|tod   #
#   hw_branch:                                            #
#     branch_route_id|direction_id|stop_id|tod            #
#   hw_trunk:                                             #
#     trunk_route_id|direction_id|stop_id|tod             #
#   dwell:                                                #
#     route_id|direction_id|stop_id|tod                   #
#   delay:                                                #
#     route_id|stop_id|tod                                #
#                                                         #
# - FUTURE:                                               #
#   - build more pools                                    #
#   - dynamic caps with poolStats()                       #
#                                                         #
###########################################################


timeOfDay <- function(sec) {
  
  # FUTURE: may include early morning, midday, late night labels #
  
  tod <- rep("off_peak", length(sec))
  tod[sec >= 6.5 * 3600 & sec <= 9 * 3600] <- "am_peak"
  tod[sec >= 15.5 * 3600 & sec <= 18.5 * 3600] <- "pm_peak"
  tod
}

computeDelay <- function(stopTimesDt, hwDt) {
  st <- stopTimesDt[, .(trip_id, stop_id, departure_time)]
  hw <- hwDt[, .(service_date, route_id, trip_id, stop_id, stop_departure_sec)]
  dt <- merge(hw, st, by = c("trip_id", "stop_id"))
  dt[, trip_id := NULL]
  dt[, sched_dep_sec := toSec(departure_time)]
  dt[, departure_time := NULL]
  setnames(dt, "stop_departure_sec", "real_dep_sec")
  dt[, delay_sec := (real_dep_sec - sched_dep_sec)]
  return(dt)
}

computeDwell <- function(tt) {
  arrDt <- tt[!is.na(to_stop_arrival_sec), 
              .(service_date, route_id, trip_id, direction_id, 
                stop_id = to_stop_id, arr_sec = to_stop_arrival_sec)]
  
  depDt <- tt[!is.na(from_stop_departure_sec), 
              .(service_date, route_id, trip_id, direction_id, 
                stop_id = from_stop_id, dep_sec = from_stop_departure_sec)]
  
  dwell <- merge(arrDt, depDt,
                 by = c("service_date", "route_id", "trip_id", "direction_id", "stop_id"),
                 allow.cartesian = TRUE)
  dwell <- unique(dwell)
  dwell[, dwell_sec := dep_sec - arr_sec]
  dwell <- dwell[dwell_sec > 0 & dwell_sec <= 600,]
  return(dwell)
}

buildDist <- function(tt, hw, bus, dwellDt = dwell, delayDt = delay) {
  tt_clean <- tt[!is.na(travel_time_sec) & travel_time_sec > 0 & from_stop_id != to_stop_id]
  tt_clean$tod <- timeOfDay(tt_clean$from_stop_departure_sec)
  tt_bucket <- split(tt_clean[, .(travel_time_sec, route_id, direction_id, from_stop_id, to_stop_id, tod)], 
                     by = c("route_id", "direction_id", "from_stop_id", "to_stop_id", "tod"), 
                     keep.by = F, 
                     sep = "|")
  
  hw_clean <- hw[!is.na(headway_trunk_seconds) & headway_trunk_seconds > 0 & headway_trunk_seconds <= 3600]
  hw_clean$tod <- timeOfDay(hw_clean$stop_departure_sec)
  hw_all <- rbindlist(list(
    hw_clean[!is.na(headway_branch_seconds) & headway_branch_seconds > 0 & headway_branch_seconds <= 3600,
             .(headway_seconds = headway_branch_seconds,
               route_id = branch_route_id, 
               direction_id, stop_id, tod)],
    hw_clean[!is.na(headway_trunk_seconds), 
             .(headway_seconds = headway_trunk_seconds, 
               route_id = trunk_route_id,
               direction_id, stop_id, tod)]
  ))
  hw_bucket <- split(hw_all, 
                     by = c("route_id", "direction_id", "stop_id", "tod"), 
                     keep.by = F, 
                     sep = "|")
  
  d <- copy(dwellDt)
  d$tod <- timeOfDay(d$arr_sec)
  dwell_bucket <- split(d[, .(dwell_sec, route_id, direction_id, stop_id, tod)],
                        by = c("route_id", "direction_id", "stop_id", "tod"),
                        keep.by = F,
                        sep = "|")
  
  dly <- copy(delayDt)
  dly$tod <- timeOfDay(dly$sched_dep_sec)
  delay_bucket <- split(dly[, .(delay_sec, route_id, stop_id, tod)],
                        by = c("route_id", "stop_id", "tod"),
                        keep.by = F,
                        sep = "|")
  
  
  list(tt = tt_bucket,
       hw = hw_bucket,
       dwell = dwell_bucket,
       delay = delay_bucket
  )
}