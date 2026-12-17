#################################
# Maintenance & Caching         #
# for Historical GTFS-Realtime  #
#                               #
# File Names Format:            #
# - YYYY-mm_dataType            #
#################################
library(arrow)
library(qs2)
library(data.table)

renameData <- function(fileDir, dataType) {
  res <- list.files(fileDir) |> grepv("^[a-zA-Z]", x = _)
  if (length(res) > 0) {
    date <- gsub(".*(\\d{4}-\\d{2}).*", "\\1", res)
    newName <- paste0(date, "_", dataType, ".csv")
    oldPath <- file.path(fileDir, res)
    newPath <- file.path(fileDir, newName)
    file.rename(oldPath, newPath)
    invisible(TRUE)
  }
}

readAndCache <- function(fileName, fileDir, cacheDir = "cache", overwrite = F, ...) {
  baseName <- gsub("\\.[^.]*$", "", fileName)
  freadPath <- file.path(fileDir, fileName)
  cachePath <- file.path(cacheDir, paste0(baseName, ".qdata"))
  if (!file.exists(cachePath) || overwrite) {
    res <- fread(freadPath, ...)
    if (!dir.exists(cacheDir)) dir.create(cacheDir, recursive = TRUE)
    qs_save(res, cachePath)
  }
  invisible(NULL)
}

setup <- function(overwrite = F) {
  renameData("raw_data/Bus_2026", "Bus")

  # GTFS-Realtime: Bus
  fileDir <- "raw_data/Bus_2026"
  fileNames <- list.files(fileDir, pattern = "\\.csv$")
  for (f in fileNames) readAndCache(f, fileDir, "GTFS_cache/bus", overwrite)
  
  # GTFS-Realtime: Subway Headway
  fileDir <- "raw_data/Headways_2026"
  fileNames <- list.files(fileDir, pattern = "\\.csv$")
  for (f in fileNames) readAndCache(f, fileDir, "GTFS_cache/subway_hw", overwrite)
  
  # GTFS-Realtime: Subway Travel Times
  fileDir <- "raw_data/TravelTimes_2026"
  fileNames <- list.files(fileDir, pattern = "\\.csv$")
  for (f in fileNames) readAndCache(f, fileDir, "GTFS_cache/subway_tt", overwrite)
}


# overwrite = T when rebuilding #
setup()
