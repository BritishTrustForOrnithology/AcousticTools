#' Organise files by date
#' 
#' @description
#' Organise audio files into date folders.
#' 
#' @details
#' Take a folder of audio files and move into folders named by date. By default 
#' organises into days of the year, but can organise into nights (splitting 
#' recordings at noon rather than midnight). Only works if files start with format
#' YYYYMMDD-HHMMSS.
#' 
#' 
#' @param folder, string. Optional. Path to the audio files to be renamed. Can 
#' be omitted and GUI pop-up used instead
#' @param split_by_night, bool, whether rather than by day to split by night.
#' 
#' @import rstudioapi
#' @import lubridate
#' 
#' @export
#' 
organise_by_date <- function(folder, split_by_night = FALSE) {
  if(!is.null(folder)) {
    if(!dir.exists(folder)) stop('selected folder does not exist')
  } 
  
  #GUI select folder to scan 
  if(is.null(folder)) folder <- rstudioapi::selectDirectory()


  #get the list of audio files
  audios <- list.files(path = folder, pattern = "*.flac|*.mp3|*.wav|*.WAV", full.names = TRUE)
  
  #iterate over files
  for(i in 1:length(audios)) {
    #i <- 1
    
    #get the file datetime
    this_file <- audios[i]
    
    #check it has a datetime start
    prefix <- substr(basename(this_file), 1, 15)
    datecheck <- !is.na(as.POSIXct(prefix, format = "%Y%m%d-%H%M%S", tz = "UTC")) &
      grepl("^\\d{8}-\\d{6}", basename(this_file))
    if(datecheck!=TRUE) {
      warning('Filename does not start with a datetime: ', basename(this_file))
      next
    }
    
    #deduce folder according to day or night mode
    if(split_by_night==FALSE) day <- substr(basename(this_file),1,8)
    if(split_by_night==TRUE) {
      dt <- as.POSIXct(substr(basename(this_file),1,15), format = "%Y%m%d-%H%M%S")
      if(pm(dt) == TRUE)  day <- substr(basename(this_file),1,8)
      if(am(dt) == TRUE)  day <- strftime(dt-(60*60*24), format = "%Y%m%d")
    }
    
    #make folder if required
    if(!dir.exists(file.path(folder, day))) dir.create(file.path(folder, day))
    
    #move the file
    path_to <- file.path(folder, day, basename(this_file))
    file.rename(this_file, path_to)
  }
}
