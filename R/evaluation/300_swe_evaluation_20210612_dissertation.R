rm(list = ls())
library(raster)
library(mosaic)
library(rasterVis)
library(hydroGOF)
library(ggpubr)
source('D:/GoogleDrive/Github/R/0usefulltools/usefulltools/validation_by_ASO_V4.R')


# the dir of the putput file
PATH_OUT <- 'D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation'
# resampled ASO data as the ground truth, removed at the beginning
PATH_ASO <- 'D:/GoogleDrive/Research/P4_biascorrection/data/test/input/ASOUTM500'

# the lable used to describe this test, better to name it as the output
labels <- c('20210529_dissertation')

# do you need to run the evaluation?  For LRM in the TU -- generally NO if already have LRM on stations
if(F){
  PATH_stat <- c('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/temp')
  # evaluate using station data in TU to select the best statistic model ------------------------------
  # get station data 
  PATH_Root <- 'D:/GoogleDrive/Research/P4_biascorrection/data/'
  File_stationSWE <- paste0(PATH_Root,'test/input/station_20200526.txt')
  Data_StationSWE <- read.csv(File_stationSWE, stringsAsFactors = F)
  # only use stations in TU
  StationID_TU <- c('PDS','SLI','TUM','DAN')
  Data_StationSWE <- Data_StationSWE[Data_StationSWE$Site_ID %in% StationID_TU,]
  df_station <- cbind.data.frame(Site_ID = Data_StationSWE$Site_ID, Latitude = Data_StationSWE$Latitude, Longitude = Data_StationSWE$Longitude)
  df_station <- unique(df_station)
  pt_station <- df_station
  coordinates(pt_station) <- ~ Longitude + Latitude
  proj4string(pt_station) <- '+proj=longlat +datum=WGS84'
  PATH_Station <- 'D:/Data/SWE/dataset/med/LRM/LRM-FSCA_v1'
  
  res_SP_validation <- data.frame()
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('TU*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,nchar(datelist)-11, nchar(datelist)-4))
    
    for(i in 1:length(datelist)){
      
      fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0('TU*',datelist[i],'*.tif')), full.names = T)
      fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0('TU*',datelist[i],'*.tif')), full.names = FALSE)
      
      fstation <- list.files(PATH_Station, glob2rx(paste0('modeldata*',datelist[i],'*txt')), full.names = TRUE)
      data_station <- read.table(fstation, header = T)
      # swe = pillowswe * fsca/100, so use scaled value (swe)
      sweobs <- data_station[data_station$Site_ID %in% StationID_TU,]
      
      if(nrow(sweobs)>1) {
        
        for(j in 1:length(fn_lrm)){
          
          r_lrm <- raster(fn_lrm[j])
          r_lrm[r_lrm<0] <- 0
          
          swesim <- raster::extract(r_lrm, pt_station)
          df <- cbind.data.frame(Site_ID = pt_station$Site_ID, SWE=swesim) # 'SWE' is pp bias-corrected
          df = merge(sweobs, df, by = 'Site_ID')
          
          res_SP_validation <- rbind(res_SP_validation, 
                                     cbind.data.frame(TargetDate = datelist[i], HistDate = sapply(strsplit(fnname_lrm[j],'_'),'[',2),
                                                      method = sapply(strsplit(fnname_lrm[j],'_'),'[',3),
                                                      label = labels[k],
                                                      rmse =hydroGOF::rmse(df$swe, df$SWE),
                                                      mae = hydroGOF::mae(df$swe, df$SWE)))
        }
      }
    }
    
  }
  write.csv(res_SP_validation,paste0(PATH_OUT,'/',labels,'_TU_station_evaluation_LRM.txt'), row.names = F)
  
}

# do you need to run the evaluation? -
if(F){
  # results of bias-corrected SWE data 
  PATH_stat <- c('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/model_test/20210529_dissertation')
  
  # evaluate using station data in TU to select the best statistic model ------------------------------
  # get station data 
  PATH_Root <- 'D:/GoogleDrive/Research/P4_biascorrection/data/'
  File_stationSWE <- paste0(PATH_Root,'test/input/station_20200526.txt')
  Data_StationSWE <- read.csv(File_stationSWE, stringsAsFactors = F)
  # only use stations in TU
  StationID_TU <- c('PDS','SLI','TUM','DAN')
  Data_StationSWE <- Data_StationSWE[Data_StationSWE$Site_ID %in% StationID_TU,]
  df_station <- cbind.data.frame(Site_ID = Data_StationSWE$Site_ID, Latitude = Data_StationSWE$Latitude, Longitude = Data_StationSWE$Longitude)
  df_station <- unique(df_station)
  pt_station <- df_station
  coordinates(pt_station) <- ~ Longitude + Latitude
  proj4string(pt_station) <- '+proj=longlat +datum=WGS84'
  PATH_Station <- 'D:/Data/SWE/dataset/med/LRM/LRM-FSCA_v1'
  
  res_SP_validation <- data.frame()
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,1,8))
    
    for(i in 1:length(datelist)){
      
      fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0(datelist[i],'*TU.tif')), full.names = T)
      fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0(datelist[i],'*TU.tif')), full.names = FALSE)
      
      fstation <- list.files(PATH_Station, glob2rx(paste0('modeldata*',datelist[i],'*txt')), full.names = TRUE)
      data_station <- read.table(fstation, header = T)
      # swe = pillowswe * fsca/100, so use scaled value (swe)
      sweobs <- data_station[data_station$Site_ID %in% StationID_TU,]
      
      if(length(fn_lrm) == 8 & nrow(sweobs)>1) {
        
        for(j in 1:length(fn_lrm)){
          
          r_lrm <- raster(fn_lrm[j])
          r_lrm[r_lrm<0] <- 0
          
          swesim <- raster::extract(r_lrm, pt_station)
          df <- cbind.data.frame(Site_ID = pt_station$Site_ID, SWE=swesim) # 'SWE' is pp bias-corrected
          df = merge(sweobs, df, by = 'Site_ID')
          
          res_SP_validation <- rbind(res_SP_validation, 
                                     cbind.data.frame(TargetDate = datelist[i], HistDate = sapply(strsplit(fnname_lrm[j],'_'),'[',2),
                                                      method = sapply(strsplit(fnname_lrm[j],'_'),'[',3),
                                                      label = labels[k],
                                                      rmse =hydroGOF::rmse(df$swe, df$SWE),
                                                      mae = hydroGOF::mae(df$swe, df$SWE)))
        }
      }
    }
    
  }
  write.csv(res_SP_validation,paste0(PATH_OUT,'/',labels,'_TU_station_evaluation.txt'), row.names = F)
  
}

################## select one statistic model with minimal rmse #####################
# read station evaluation results 
stat_data <- read.csv(paste0(PATH_OUT,'/',labels,'_TU_station_evaluation.txt'))
stat_LRM_data <- read.csv(paste0(PATH_OUT,'/',labels,'_TU_station_evaluation_LRM.txt'))
# select one model with lowest  
methodused <- 
  stat_data %>%
  group_by(TargetDate) %>%
  summarise(TargetDate = TargetDate[which.min(rmse)], HistDate = HistDate[which.min(rmse)], method = method[which.min(rmse)], rmse = min(rmse))

# select one model with lowest  
methodused_mae <- 
  stat_data %>%
  group_by(TargetDate) %>%
  summarise(TargetDate = TargetDate[which.min(mae)], HistDate = HistDate[which.min(mae)], method = method[which.min(mae)], rmse = min(mae))



comp <- merge(methodused, stat_LRM_data, by = 'TargetDate')
comp$diff <- comp$rmse.x - comp$rmse.y
t.test(comp$rmse.x, comp$rmse.y)
plot(comp$rmse.x - comp$rmse.y)
comp[comp$diff > 0, ]
print(sum((comp$rmse.x - comp$rmse.y)<0))

selected_method <- paste0(methodused$TargetDate,'_', methodused$HistDate,'_', methodused$method)
selected_method_mae <- paste0(methodused_mae$TargetDate,'_', methodused_mae$HistDate,'_', methodused_mae$method)

# write.csv(cbind.data.frame(method = selected_method), paste0(PATH_OUT,'/',labels,'_method_selected.txt'))

################################## evaluate the bias correction results using ASO data removed (LOOCV) ###########################################
# data frame to save the model evaluation resoluts 
# do you need to run the evaluation ?
if(F){
  res_ASO_validation <- data.frame()
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,1,8))
    
    for(i in 1:length(selected_method)){
      # get TU SWE (post-proccessed)
      # fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method[i],'*TU.tif')), full.names = TRUE)
      # fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method[i],'*TU.tif')), full.names = FALSE)
      
      fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method_mae[i],'*TU.tif')), full.names = TRUE)
      fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method_mae[i],'*TU.tif')), full.names = FALSE)
      
      for(j in 1:length(fn_lrm)){
        
        r_lrm <- raster(fn_lrm[j])
        r_lrm[r_lrm<0] <- 0 # set the negative values to 0
        # find the ASO data 
        f_aso <- list.files(PATH_ASO, glob2rx(paste0('ASO*', datelist[i],'*.tif')), full.names = TRUE)
        
        if(length(f_aso)==0){
          next('No ASO data')
        }else{
          r_aso <- raster(f_aso)
          res_ASO_validation <- rbind(res_ASO_validation, cbind.data.frame(TargetDate = datelist[i], HistDate = sapply(strsplit(fnname_lrm[j],'_'),'[',2),
                                                                           method = sapply(strsplit(fnname_lrm[j],'_'),'[',3),
                                                                           label = labels[k],
                                                                           validation_by_ASO(r_lrm, r_aso)))# r_aso needs to * 1000 if evaluating SNODAS
        }
      }
    }
  }
  
  write.csv(res_ASO_validation,paste0(PATH_OUT, '/', labels, '_TU_ASO_evaluation.txt'), row.names = F)
  
}

# evaluate final BB methods -- three land covers -------------------
if(F){
  
  PATH_stat <- c('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/model_test/20210529_dissertation')
  land <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU_landcover_500m.tif')
  selected_method <- read.csv('D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation/20210529_dissertation_method_selected.txt')
  rtem <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU500.tif')
  
  land <- land*rtem
  landlist <- c('Other','Alpine','Forest')
  
  res_ASO_validation <- data.frame()
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,1,8))
    
    for(i in 1:nrow(selected_method)){
      # get TU SWE (post-proccessed)
      fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method[i,2],'*TU.tif')), full.names = TRUE)
      fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method[i,2],'*TU.tif')), full.names = FALSE)
      
      for(j in 1:length(fn_lrm)){
        
        r_lrm <- raster(fn_lrm[j])
        r_lrm[r_lrm<0] <- 0 # set the negative values to 0
        r_lrm <- r_lrm * rtem
        # find the ASO data 
        f_aso <- list.files(PATH_ASO, glob2rx(paste0('ASO*', datelist[i],'*.tif')), full.names = TRUE)
        
        if(length(f_aso)==0){
          next('No ASO data')
        }else{
          r_aso <- raster(f_aso)
          r_aso[r_aso<0] <- 0
          r_aso <- r_aso * rtem
          
          # evaluate for three different land covers
          for(m in 1:3){
            tem <- land
            tem[tem!=m] <- NA
            tem[!is.na(tem)] <- 1
            r_lrm_tem = r_lrm * tem
            r_aso_tem = r_aso * tem
            res_ASO_validation <- rbind(res_ASO_validation, 
                                        cbind.data.frame(TargetDate = datelist[i], HistDate = sapply(strsplit(fnname_lrm[j],'_'),'[',2),
                                                         method = sapply(strsplit(fnname_lrm[j],'_'),'[',3),
                                                         label = labels[k],
                                                         land = landlist[m],
                                                         validation_by_ASO(r_lrm_tem, r_aso_tem)))# r_aso needs to * 1000 if evaluating SNODAS
            
          }
        }
      }
    }
  }
  
  write.csv(res_ASO_validation,paste0(PATH_OUT, '/', labels, '_TU_ASO_evaluation_final_method_three_land.txt'), row.names = F)
  
}


# evaluate rf methods -- three land covers -------------------
if(F){
  
  PATH_stat <- c('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/model_test/20210529_dissertation')
  land <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU_landcover_500m.tif')
  selected_method <- read.csv('D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation/20210529_dissertation_method_selected.txt')
  rtem <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU500.tif')
  
  land <- land*rtem
  landlist <- c('Other','Alpine','Forest')
  
  res_ASO_validation <- data.frame()
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,1,8))
    
    # get TU SWE (post-proccessed)
    fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0('*rf*TU.tif')), full.names = TRUE)
    fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0('*rf*TU.tif')), full.names = FALSE)
    
    for(j in 1:length(fn_lrm)){
      
      r_lrm <- raster(fn_lrm[j])
      r_lrm[r_lrm<0] <- 0 # set the negative values to 0
      r_lrm <- r_lrm * rtem
      # find the ASO data 
      f_aso <- list.files(PATH_ASO, glob2rx(paste0('ASO*', datelist[j],'*.tif')), full.names = TRUE)
      
      if(length(f_aso)==0){
        next('No ASO data')
      }else{
        r_aso <- raster(f_aso)
        r_aso[r_aso<0] <- 0
        r_aso <- r_aso * rtem
        
        # evaluate for three different land covers
        for(m in 1:3){
          tem <- land
          tem[tem!=m] <- NA
          tem[!is.na(tem)] <- 1
          r_lrm_tem = r_lrm * tem
          r_aso_tem = r_aso * tem
          res_ASO_validation <- rbind(res_ASO_validation, 
                                      cbind.data.frame(TargetDate = datelist[j], HistDate = sapply(strsplit(fnname_lrm[j],'_'),'[',2),
                                                       method = sapply(strsplit(fnname_lrm[j],'_'),'[',3),
                                                       label = labels[k],
                                                       land = landlist[m],
                                                       validation_by_ASO(r_lrm_tem, r_aso_tem)))# r_aso needs to * 1000 if evaluating SNODAS
          
        }
      }
    }
  }
  
  write.csv(res_ASO_validation,paste0(PATH_OUT, '/', labels, '_TU_ASO_evaluation_final_method_three_land_rf.txt'), row.names = F)
  
}





# evaluate LRM -- three land covers -------------------
if(F){
  
  PATH_stat <- c('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/temp')
  land <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU_landcover_500m.tif')
  selected_method <- read.csv('D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation/20210529_dissertation_method_selected.txt')
  rtem <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU500.tif')
  
  land <- land*rtem
  landlist <- c('Other','Alpine','Forest')
  
  res_ASO_validation <- data.frame()
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('TU*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,nchar(datelist)-11, nchar(datelist)-4))
    for(i in 1:length(datelist)){
      # get TU SWE (post-proccessed)
      fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0('TU*',datelist[i],'*.tif')), full.names = TRUE)
      fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0('TU*',datelist[i],'*.tif')), full.names = FALSE)
      
      for(j in 1:length(fn_lrm)){
        
        r_lrm <- raster(fn_lrm[j])
        r_lrm[r_lrm<0] <- 0 # set the negative values to 0
        r_lrm <- r_lrm * rtem
        # find the ASO data 
        f_aso <- list.files(PATH_ASO, glob2rx(paste0('ASO*', datelist[i],'*.tif')), full.names = TRUE)
        
        if(length(f_aso)==0){
          next('No ASO data')
        }else{
          r_aso <- raster(f_aso)
          r_aso[r_aso<0] <- 0
          r_aso <- r_aso * rtem
          
          # evaluate for three different land covers
          for(m in 1:3){
            tem <- land
            tem[tem!=m] <- NA
            tem[!is.na(tem)] <- 1
            r_lrm_tem = r_lrm * tem
            r_aso_tem = r_aso * tem
            res_ASO_validation <- rbind(res_ASO_validation, 
                                        cbind.data.frame(TargetDate = datelist[i], HistDate = sapply(strsplit(fnname_lrm[j],'_'),'[',2),
                                                         method = sapply(strsplit(fnname_lrm[j],'_'),'[',3),
                                                         label = labels[k],
                                                         land = landlist[m],
                                                         validation_by_ASO(r_lrm_tem, r_aso_tem)))# r_aso needs to * 1000 if evaluating SNODAS
            
          }
        }
      }
    }
  }
  
  write.csv(res_ASO_validation,paste0(PATH_OUT, '/', labels, '_TU_ASO_evaluation_LRM_three_land.txt'), row.names = F)
  
}


# evaluate all bb methods -- three land covers -------------------
if(F){
  
  PATH_stat <- c('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/model_test/20210529_dissertation')
  land <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU_landcover_500m.tif')
  selected_method <- read.csv('D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation/20210529_dissertation_method_selected.txt')
  rtem <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU500.tif')
  
  land <- land*rtem
  landlist <- c('Other','Alpine','Forest')
  
  res_ASO_validation <- data.frame()
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,1,8))
    
    for(i in 1:length(datelist)){
      # get TU SWE (post-proccessed)
      fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0(datelist[i],'*TU.tif')), full.names = TRUE)
      fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0(datelist[i],'*TU.tif')), full.names = FALSE)
      
      for(j in 1:length(fn_lrm)){
        
        r_lrm <- raster(fn_lrm[j])
        r_lrm[r_lrm<0] <- 0 # set the negative values to 0
        r_lrm <- r_lrm * rtem
        # find the ASO data 
        f_aso <- list.files(PATH_ASO, glob2rx(paste0('ASO*', datelist[i],'*.tif')), full.names = TRUE)
        
        if(length(f_aso)==0){
          next('No ASO data')
        }else{
          r_aso <- raster(f_aso)
          r_aso[r_aso<0] <- 0
          r_aso <- r_aso * rtem
          
          # evaluate for three different land covers
          for(m in 1:3){
            tem <- land
            tem[tem!=m] <- NA
            tem[!is.na(tem)] <- 1
            r_lrm_tem = r_lrm * tem
            r_aso_tem = r_aso * tem
            res_ASO_validation <- rbind(res_ASO_validation, 
                                        cbind.data.frame(TargetDate = datelist[i], HistDate = sapply(strsplit(fnname_lrm[j],'_'),'[',2),
                                                         method = sapply(strsplit(fnname_lrm[j],'_'),'[',3),
                                                         label = labels[k],
                                                         land = landlist[m],
                                                         validation_by_ASO(r_lrm_tem, r_aso_tem)))# r_aso needs to * 1000 if evaluating SNODAS
            
          }
        }
      }
    }
  }
  
  write.csv(res_ASO_validation,paste0(PATH_OUT, '/', labels, '_TU_ASO_evaluation_all_methods_three_land.txt'), row.names = F)
  
}

# evaluate all methods --------------- LOO
if(T){
  res_ASO_validation <- data.frame()
  rtem <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU500.tif')
  PATH_stat <- c('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/model_test/20210529_dissertation')
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,1,8))
    
    for(i in 1:length(datelist)){
      # get TU SWE (post-proccessed)
      # fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method[i],'*TU.tif')), full.names = TRUE)
      # fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method[i],'*TU.tif')), full.names = FALSE)
      
      fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0(datelist[i],'*TU.tif')), full.names = TRUE)
      fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0(datelist[i],'*TU.tif')), full.names = FALSE)
      
      for(j in 1:length(fn_lrm)){
        
        r_lrm <- raster(fn_lrm[j])
        r_lrm[r_lrm<0] <- 0 # set the negative values to 0
        r_lrm <- r_lrm*rtem
        # find the ASO data 
        f_aso <- list.files(PATH_ASO, glob2rx(paste0('ASO*', datelist[i],'*.tif')), full.names = TRUE)
        
        if(length(f_aso)==0){
          next('No ASO data')
        }else{
          r_aso <- raster(f_aso)
          r_aso[r_aso<0] <- 0
          r_aso <- r_aso*rtem
          res_ASO_validation <- rbind(res_ASO_validation, cbind.data.frame(TargetDate = datelist[i], HistDate = sapply(strsplit(fnname_lrm[j],'_'),'[',2),
                                                                           method = sapply(strsplit(fnname_lrm[j],'_'),'[',3),
                                                                           label = labels[k],
                                                                           validation_by_ASO(r_lrm, r_aso)))# r_aso needs to * 1000 if evaluating SNODAS
        }
      }
    }
  }
  
  write.csv(res_ASO_validation,paste0(PATH_OUT, '/', labels, '_TU_ASO_evaluation_AllMethods.txt'), row.names = F)
  
}

# evaluate LRM using new v4 function including open air 
if(F){
  PATH_stat <- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/temp/'
  res_ASO_validation <- data.frame()
  rtem <- raster('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU500.tif')
  for(k in 1:length(PATH_stat)){
    # get the data list of the post-proccessed datalist
    datelist <- list.files(PATH_stat[k], glob2rx(paste0('TU*.tif')), full.names = FALSE)
    datelist <- unique(substr(datelist,nchar(datelist)-11,nchar(datelist)-4))
    
    for(i in 1:length(datelist)){
      # get TU SWE (post-proccessed)
      # fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method[i],'*TU.tif')), full.names = TRUE)
      # fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0(selected_method[i],'*TU.tif')), full.names = FALSE)
      
      fn_lrm <- list.files(PATH_stat[k], glob2rx(paste0('TU*',datelist[i],'*.tif')), full.names = TRUE)
      fnname_lrm <- list.files(PATH_stat[k], glob2rx(paste0('TU*',datelist[i],'*.tif')), full.names = FALSE)
      
      for(j in 1:length(fn_lrm)){
        
        r_lrm <- raster(fn_lrm[j])
        r_lrm[r_lrm<0] <- 0 # set the negative values to 0
        r_lrm <- r_lrm*rtem
        # find the ASO data 
        f_aso <- list.files(PATH_ASO, glob2rx(paste0('ASO*', datelist[i],'*.tif')), full.names = TRUE)
        
        if(length(f_aso)==0){
          next('No ASO data')
        }else{
          r_aso <- raster(f_aso)
          r_aso[r_aso<0] <- 0
          r_aso <- r_aso*rtem
          res_ASO_validation <- rbind(res_ASO_validation, cbind.data.frame(TargetDate = datelist[i], 
                                                                           HistDate = NA,
                                                                           method = 'LRM',
                                                                           label = labels[k],
                                                                           validation_by_ASO(r_lrm, r_aso)))# r_aso needs to * 1000 if evaluating SNODAS
        }
      }
    }
  }
  
  write.csv(res_ASO_validation,paste0(PATH_OUT, '/LRM_TU_ASO_evaluation.txt'), row.names = F)
  
}

# compare with the orginal resulst -----------------------
LRM_ASO_validation <- read.csv('D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/LOO_LRM_20210408.txt')
# most recent ASO, run
MR_ASO_validation <- read.csv(paste0(PATH_OUT, '/', labels, '_TU_ASO_evaluation.txt'))
MR_ASO_validation_mae <- read.csv(paste0(PATH_OUT, '/', labels, '_TU_ASO_evaluation_mae.txt'))

df <- merge(LRM_ASO_validation, MR_ASO_validation, by = 'TargetDate')
df <- merge(df, MR_ASO_validation_mae, by = 'TargetDate')
df$Date <- as.Date(as.character(df$TargetDate),'%Y%m%d')

p1<-ggplot(df)+
  geom_line(aes(x = as.factor(Date) , y = R2.x, color = 'LRM', group = 1), show.legend = F)+
  geom_line(aes(x = as.factor(Date), y = R2.y, color = 'PP_LRM', group = 1), show.legend = F)+
  geom_line(aes(x = as.factor(Date), y = R2, color = 'PP_LRM_mae', group = 1), show.legend = F)+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 90))


p2<-ggplot(df)+
  geom_line(aes(x = as.factor(Date), y = RMSE.x, color = 'LRM', group = 1), show.legend = F)+
  geom_line(aes(x = as.factor(Date), y = RMSE.y, color = 'PP_LRM', group = 1), show.legend = F)+
  geom_line(aes(x = as.factor(Date), y = RMSE, color = 'PP_LRM_mae', group = 1), show.legend = F)+
  # geom_abline(intercept = 0, slope = 1)+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 90))


p3<-ggplot(df)+
  geom_line(aes(x = as.factor(Date), y = abs(PBIAS_old.x), color = 'LRM', group = 1))+
  geom_line(aes(x = as.factor(Date), y = abs(PBIAS_old.y), color = 'PP_LRM', group = 1))+
  geom_line(aes(x = as.factor(Date), y = abs(PBIAS_old), color = 'PP_LRM_mae', group = 1))+
  ylim(c(0,100))+
  theme_bw()+
  theme(axis.text.x = element_text(angle = 90))

print(nrow(df))
print(sum((abs(df$PBIAS_old.x)-abs(df$PBIAS_old.y))>0))
print(sum((abs(df$R2.x)-abs(df$R2.y))<0))
print(sum((abs(df$RMSE.x)-abs(df$RMSE.y))>0))
print(df[(abs(df$RMSE.x)-abs(df$RMSE.y)<0),])

t.test(df$R2.x[5:33], df$R2.y[5:33])
t.test(df$R2, df$R2.x)
t.test(df$RMSE.x, df$RMSE.y)
t.test(df$RMSE, df$RMSE.x)



ggarrange(p1, p2, p3,
          widths = c(4,4,4.5),
          nrow = 1,ncol = 3)
Path_fig <- 'D:/GoogleDrive/Research/P4_biascorrection/stat/test2021'
outname <- paste0(Path_fig,'/LOOCV_most_recent_ASO.jpg')
ggsave(outname, width = 16, height=5, units='in',dpi = 600)


##### plot basin-mean for LRM and LRM-pp
# orgnize data 
psdata <-rbind(cbind.data.frame(date = df$TargetDate, r2 = df$R2.x, PBIAS = df$PBIAS_old.x, RMSE = df$RMSE.x, ID = "LRM"),
               cbind.data.frame(date = df$TargetDate, r2 = df$R2.y,  PBIAS = df$PBIAS_old.y, RMSE = df$RMSE.y, ID = "LRM_PP_RMSE"),
               cbind.data.frame(date = df$TargetDate, r2 = df$R2, PBIAS = df$PBIAS_old, RMSE = df$RMSE, ID = "LRM_PP_mae"))

df %>%
  ggplot(aes(x = R2.x, y=R2.y)) +
  geom_point(size=2, alpha=dfalpha, show.legend = T)+
  geom_abline(slope = 1, intercept = 0, color = 'black', linetype = 'dashed')+
  geom_smooth(method="lm", show.legend = T) 

df %>%
  ggplot(aes(x = abs(PBIAS.x), y=abs(PBIAS.y))) +
  geom_point(size=2, alpha=dfalpha, show.legend = T)+
  geom_abline(slope = 1, intercept = 0, color = 'black', linetype = 'dashed')+
  geom_smooth(method="lm", show.legend = T) 

df %>%
  ggplot(aes(x = abs(RMSE.x), y=abs(RMSE.y))) +
  geom_point(size=2, alpha=dfalpha, show.legend = T)+
  geom_abline(slope = 1, intercept = 0, color = 'black', linetype = 'dashed')+
  geom_smooth(method="lm", show.legend = T) 




# plot ASO, LRM and LRM_PP togethere 
PATH_ASO <- "D:/GoogleDrive/Research/P4_biascorrection/data/test/input/ASOUTM500"
PATH_LRM <- 'Z:/Kehan/P4_biascorrection/data/test/output_LOO_SS/temp'
PATH_LRM_PP <- 'E:/GoogleDrive/Research/P4_biascorrection/data/output/test/output_LOO_LL_MB_RT_sameyear_mostrecent'
PATH_OUTFIG <- 'D:/GoogleDrive/Research/P4_biascorrection/stat/test2021/spatialmap_mostrecent'
matlabTheme <- rasterTheme(region = rev(colorRamps::matlab.like(n=10)))
for(i in 1:nrow(methodused)){
  f_ASO <- list.files(PATH_ASO,glob2rx(paste0('*',methodused$TargetDate[i],'*.tif')), full.names = T)
  f_LRM <- list.files(PATH_LRM,glob2rx(paste0('TU*',methodused$TargetDate[i],'*.tif')), full.names = T)
  f_LRM_PP <- list.files(PATH_LRM_PP,glob2rx(paste0(methodused$TargetDate[i],'_',methodused$HistDate[i],'_',methodused$method[i],'*TU.tif')), full.names = T)
  
  r_LRM_PP <- raster(f_LRM_PP)
  r_LRM_PP[r_LRM_PP<0] <- 0
  
  r_ASO <- raster(f_ASO)
  r_LRM <- raster(f_LRM)
  # remove regions outside TU
  r_LRM[is.na(r_LRM_PP)] <- NA
  r_ASO[is.na(r_LRM_PP)] <- NA
  
  rall <- stack(r_ASO, r_LRM, r_LRM_PP)
  names(rall) <- c('ASO','LRM','LRM_PP')
  p <-
    levelplot(rall, 
              par.settings = matlabTheme,
              main  = as.character(methodused$TargetDate[i]))
  # outname <- paste0(PATH_OUTFIG,'/',methodused$TargetDate[i],'_',methodused$HistDate[i],'_',methodused$method[i],'_TU.jpg')
  # jpeg(filename = outname, width = 8, height = 8, units = 'in', res = 600)
  print(p)
  # dev.off()
  
}
