# Download station SWE from cdec ad snotel inside the extent 
# 
# 2020-02-15
# Kehan Yang


#' @param Model_domain coodinations represent modeling domain 
#' @param PILLOW_NETWORK 'cdec' or 'snotel'
#' @param start_date the first date to download station SWE
#' @param end_date the last date to download station SWE
#' @param file_output save data to this file
#' @param file_temp folder to save downloaded files
#' @export


# clean station obse 
# KH 20200419


# source('D:/GoogleDrive/Github/R/0usefulltools/usefulltools/get_stationswe_data.R')
# PILLOW_NETWORK = 'cdec'
# PATH_SNOTEL <- paste0('D:/GoogleDrive/Research/P2_LRM_test/input/res500/station/',datestr)

# EXTENT_NORTH = 41.375
# EXTENT_EAST = -117.625
# EXTENT_SOUTH = 35.125
# EXTENT_WEST = -122.375
# datestr <- '20210405'

# download station data ---------------------------------------------------

download_clean_station_swe <- function(Model_domain, PILLOW_NETWORK, start_date, end_date, file_output, file_temp){
  
  
  #cdec (for CA) or snotel (for other locations)
  EXTENT_NORTH = Model_domain[1]
  EXTENT_EAST = Model_domain[2]
  EXTENT_SOUTH = Model_domain[3]
  EXTENT_WEST = Model_domain[4]
  
  # get station metadata ----
  # filter stations by bounding box using latitude and longitude.
  
  station_locations <- get_inv(PILLOW_NETWORK) %>%
    filter(Latitude>=EXTENT_SOUTH, Latitude<=EXTENT_NORTH, Longitude<= EXTENT_EAST, Longitude>= EXTENT_WEST)
  # station_locations <- station_locs
  
  simdate <- as.Date(datestr, '%Y%m%d')
  
  if(!file.exists(file_temp)){ dir.create(file_temp, recursive = T)}
   
  # download station data
  stationswe <- get_stationswe_data(station_locations, PILLOW_NETWORK,file_temp, simdate, datestr, start_date = start_date)
  
  # clearn data 
  fn_ori <- list.files(file_temp, '.csv', full.names = T)
  e_num <- NA
  station_all <- NA
  fn_ori <- fn_ori[substr(fn_ori, nchar(fn_ori)-14, nchar(fn_ori)-12) != 'TES']
  length(fn_ori)
  for(i in 1:length(fn_ori)){
    data <- read.csv(fn_ori[i], stringsAsFactors = F)
    subdata <- data[as.numeric(substr(data$DATE.TIME,1,4)) > 1984,] # start from 2000-01-01
    ogz_data <- cbind.data.frame(Site_ID = subdata$STATION_ID, dte = substr(subdata$DATE.TIME,1,8), 
                                 pillowswe = as.numeric(subdata$VALUE) * 0.0254,
                                 flag = subdata$DATA_FLAG)
    e_data <- ogz_data[ogz_data$flag == 'e',]  
    e_num <- rbind(e_num, cbind.data.frame(Site_ID = subdata$STATION_ID[1], num = dim(e_data)[1]))
    r_data <- ogz_data[ogz_data$flag != 'e',]
    station_all <- rbind(station_all, r_data)
  }
  
  # reorgnize data
  station_all <- station_all[!is.na(station_all$pillowswe),]
  dim(station_all)
  summary(station_all)
  corloc <- station_locations[,c('Site_ID','Longitude','Latitude')]
  corloc <- unique(corloc)
  
  station_all2 <- merge(corloc, station_all,by = 'Site_ID')
  summary(station_all2)
  station_all2$pillowswe[station_all2$pillowswe<0] <- NA
  station_all2 <- station_all2[complete.cases(station_all2),]
  station_all2 <- station_all2[,-6]
  summary(station_all2)
  write.csv(station_all2,file_output, row.names=F)
  
}



# get_stationswe_data---------------------------------

#' download and combine station data
#'
#' @param station_locs tbl_df of site metadata
#' @param network default snotel
#' @param PATH_SNOTEL the snotel file location
#' @param simdate the simulation day
#' @param datestr the simulation day
#' @param startdate the start date of data download, after 1990-01-01
#'
#' @export
#' @return tibble with station data from nrcs

get_stationswe_data <- function(station_locs,network, PATH_SNOTEL,simdate, datestr){
  # PATH_SNOTEL <- file.path('Run100_input','snoteldownloads')
  
  #define import functions for different networks
  if(network=='snotel'){
    station_locs <- station_locs %>%#some additional filtering possible with snotel network
      filter(start_date<simdate) %>%
      filter(end_date>simdate)
    
    import_data <- function(fn){
      tryCatch({
        read_csv(fn,
                 comment='#',
                 col_types = list(
                   col_date('%Y-%m-%d'),
                   col_number()
                 ),
                 skip=1,
                 col_names = c('dte','pillowswe')
        )}, error = function(e){
          data_frame()
        })
    }
    
  } else if(network=='cdec'){
    
    import_data <- function(fn){
      tryCatch({
        read_csv(fn,quote="\'",
                 na='m',
                 col_types = list(
                   # col_date(format='%Y%m%d'),
                   col_character(),
                   col_character(),
                   col_character(),
                   col_character(),
                   col_character(),
                   col_character(),
                   # col_time(format='%H%M'),
                   col_number(),
                   col_character(),
                   col_character()
                 ),
                 col_names = c('Site_ID','DURATION','SENSOR_NUMBER','SENSOR_TYPE','dte','obsdate','pillowswe','datef','units')
        )}, error = function(e){
          data_frame()
        })
    }
    
  } else {
    
    stop('the network you specified for downloading pillow data is not supported.')
    
  }
  
  
  # cycle through stations to download if necessary. will not download the data again if a file already exists with an equal or later date than the simulation date.
  
  
  iloc=1
  for(iloc in 1:nrow(station_locs)){# use loop with index isntead of value so you can access State for the same row later
    site_id <- station_locs$Site_ID[iloc]
    
    # site_yr <- paste0(site_id,'_',yr,'CY')
    new_file=file.path(PATH_SNOTEL,paste0(network,'_',site_id,'_',datestr,'.csv'))
    old_files=dir(path=file.path(getwd(),PATH_SNOTEL),glob2rx(paste0(network,'_',site_id,'*.csv')),full.names=T)
    
    if(length(old_files)>0){
      existingDates <- as.Date(sapply(strsplit(x=basename(old_files),split='[._]',fixed=F),'[',3),'%Y%m%d')
      oldestDateind <- which.max(existingDates)
      oldestDate <- existingDates[oldestDateind]
      
    } else {
      oldestDate <- NA
    }
    # newDate <- as.Date(datestr,format='%Y%m%d')
    
    if(!isTRUE(oldestDate >= simdate )){
      
      if(network=='snotel'){
        state_id <- station_locs$State[iloc]
        downloadURL <- paste0('https://wcc.sc.egov.usda.gov/reportGenerator/view_csv/customMultiTimeSeriesGroupByStationReport/daily/start_of_period/',site_id,':',state_id,':SNTL|id=%22%22|name/POR_BEGIN,POR_END/WTEQ::value')
        
      } else if(network=='cdec'){
        # downloadURL=paste0('http://cdec.water.ca.gov/cgi-progs/queryCSV?station_id=',site_id,'&dur_code=D&sensor_num=82&start_date=1/1/1900&end_date=',strftime(simdate,'%m/%d/%Y'))
        downloadURL=paste0('http://cdec.water.ca.gov/dynamicapp/req/CSVDataServlet?Stations=',site_id,'&SensorNums=82&dur_code=D&Start=1900-01-01&End=',strftime(simdate,'%Y-%m-%d'))
        #http://cdec.water.ca.gov/dynamicapp/req/CSVDataServlet?Stations=BGP&SensorNums=82&dur_code=D&Start=1900-01-01&End=2019-01-03
        # http://cdec.water.ca.gov/cgi-progs/queryCSV?station_id=BGP&dur_code=D&sensor_num=82&start_date=1/1/1900&end_date=10/1/2018
        
      }
      
      file.remove(old_files)
      dstatus <- download.file(downloadURL,new_file,method="auto")
      
    }
    
  }
  
  PATH_SNOTEL_out <- paste0(PATH_SNOTEL,'/org')
  dir.create(PATH_SNOTEL_out, showWarnings = F, recursive = T)
  # network = 'cdec'
  fns = list.files(path = PATH_SNOTEL, pattern = glob2rx(paste0(network,'*.csv')),full.names=T)
  fnnames = list.files(path = PATH_SNOTEL, pattern = glob2rx(paste0(network,'*.csv')),full.names=F)
  
  dat <- NA
  #orgnize the data
  for(i in 1:length(fns)){
    data <- read.csv(fns[i])
    data <- as.data.frame(data)
    wdata <- cbind.data.frame(data$STATION_ID,data$DATE.TIME,data$VALUE)
    wdata$`data$STATION_ID` <- as.character(levels(wdata$`data$STATION_ID`)[wdata$`data$STATION_ID`])
    wdata$`data$DATE.TIME` <- as.character(levels(wdata$`data$DATE.TIME`)[wdata$`data$DATE.TIME`])
    wdata$`data$VALUE` <- as.numeric(levels(wdata$`data$VALUE`)[wdata$`data$VALUE`])
    
    wdata$dte <- substr(wdata$`data$DATE.TIME`,1,8)
    wdata$dte <-as.Date(wdata$dte,'%Y%m%d')
    names(wdata) <- c('Site_ID','Date','pillowswe','dte')
    outname <- paste0(PATH_SNOTEL_out, '/',fnnames[i])
    write.csv(wdata,outname, row.names = F)
    
    dat <- rbind.data.frame(dat,wdata)
    
  }
  
  
  print(' - done reading files')
  
  dat2=full_join(station_locs,
                 dat,by=c('Site_ID'))
  
  pillowdata=dat2 %>%
    dplyr::select(Site_ID, Longitude, Latitude, dte, pillowswe) %>%
    mutate(
      pillowswe=replace(pillowswe,pillowswe<0,  NA),
      pillowswe=pillowswe*2.54/100)#convert inches to meters
  
  
  return(pillowdata)
  
}



# get_inv ---------------------------

#' setup and clean station inventory
#'
#' @param network which station network are you using. default 'snotel'. currently only option

#' @return tibble with (at least) column names Site_ID, site_name, Latitude, Longitude.
#' @export
#' @details There is a snotel inventory included with the package from Jan 2017. It can be updated from https://wcc.sc.egov.usda.gov/nwcc/inventory or theoretically replaced with that of a different network

get_inv <- function(network='snotel'){
  if(network=='cdec'){
    pillowlocs.df=read_csv(system.file("extdata","cdec_swe_inventory.csv",package='stationsweRegression'))
  }
  if(network == 'local'){
    pillowlocs.df= read.csv('D:/GoogleDrive/Github/R/StationSWERegressionV2/inst/extdata/local_swe_inventory.csv')
  }
  if(network=='snotel'){
    nwccinv=read_csv(system.file("extdata","nwcc_snotel_inventory.csv",package='stationsweRegression'))
    nwccinv <- nwccinv %>%
      rename(stationid=`station id`) %>%
      mutate(stationid=as.character(stationid))
    
    ## ---- read more accurate locations, fix station names and create spatial points dF
    snotellocs=read_csv(system.file("extdata","SNOTEL_MASTER.csv",package='stationsweRegression')) %>%
      mutate(Site_ID=as.character(Site_ID))
    
    snotellocs=inner_join(snotellocs,nwccinv,by=c("Site_ID" = "stationid"))
    
    pillowlocs.df=snotellocs %>%
      dplyr::select(Station_ID,Site_ID,site_name,State,Latitude,Longitude,Elevation_m,start_date,end_date) %>%
      mutate(
        site_name=as.character(site_name),
        site_name=gsub('#','no.',site_name,fixed=T),#ifelse(grepl('#',site_name),gsub('#','no.',site_name,fixed=T),site_name),
        site_name=gsub('-',' ',site_name,fixed=T), #site_name=ifelse(grepl('-',site_name),gsub('-',' ',site_name,fixed=T),site_name),
        site_name=gsub('\'','',site_name,fixed=T),# site_name=ifelse(grepl('\'',site_name),gsub('\'','',site_name,fixed=T),site_name),
        Station_ID=gsub(' ','',Station_ID))
  }
  
  return(pillowlocs.df)
}


