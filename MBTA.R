###########################################################
# MBTA Monte Carlo Model                                  #
#                                                         #
# Calculate the probability that you make your transfer,  #
# and find your worst-case commute time.                  #
#                                                         #
# Concept Reference:                                      #
#   https://youtu.be/4XuoO_lw-u0?si=VaPyY51fqytLF5Sl      #
#                                                         #
# Procedure:                                              #
#   1. Select the time frame for historical data.         #
#   2. Enter the details for the target trip.             #
#   3. Select the itinerary sort method. (TODO)           #
#   4. Set the number of replicates. (TODO)               #
#                                                         #
# ------------------------------------------------------- #
#                                                         #
# Date Format: YYYY-MM-DD                                 #
# Time Format: HH:mm:ss                                   #
#                                                         #
# Stop ID Search:                                         #
#   findStopsByName("Northeastern University")            #
#   findStopsById("70244")                                #
#                                                         #
# Sort options for getItin:                               #
#   0: Default (sort by the trip ID of leg 1?)            #
#   1: Earliest arrival time                              #
#   2: Shortest trip duration                             #
#                                                         #
# ------------------------------------------------------- #
#                                                         #
# IMPORTANT: This function is not implemented.            #
#                                                         #
###########################################################

###########################################################
#                       !IMPORTANT!                       #
#                  check GTFS_cache dir                   #
#              use scripts/_setup.R to setup              #
###########################################################

source("scripts/_helpers.R")
source("scripts/00_load_files.R")
source("scripts/01_get_itin.R")
source("scripts/02_build_distribution.R")
source("scripts/03_simulate_route.R")
source("scripts/04_plotting.R")

loadGTFS()

RTStart <- "2026-08-01"
RTEnd <- "2026-10-31"

dataPrep(RTStart, RTEnd, overwrite = T)

itin <- getItin(
  targetDate     = "2026-12-02",
  orig_stop_id   = "70244",
  orig_sister    = F,
  orig_max_walk  = 0,
  dest_stop_id   = "70233",
  dest_sister    = T,
  dest_max_walk  = 50,
  dep_start_hms  = "18:00:00",
  dep_end_hms    = "18:10:00",
  max_xfer_sec   = 900,
  sort           = 1,
)
itin[1, ]

if (nrow(itin) == 0) stop("No itinerary found!")

#res <- simItin(itin[1,])
runs <- simItinRepl(itin[1, ], nSims = 600, seed = 42)
sched <- getSchedItin(itin[1, ])

plotTimeElapsed(itin[1, ])


# TODOs:
#   - dynamic cap
#   - change default_sec to real average
#   - min_n for valid pools, headway for waitng
#   - upgrade xfer wait
#
#   - add external factor
#   - interactive prompts instead of manual changing variables
#   - add readable route description
#   - stop_times pickup type?
#   - add proximity stops to valid_xfers
#

