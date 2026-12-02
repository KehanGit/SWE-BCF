# This lib is created for SWE real-time bias-correction model
# It includes the libraries required by the model and the functions used in the model
# Kehan Yang first version created in 2021-05-17


##### Load required library #####

library(caret)
library(foreach)
library(doParallel)
library(raster)
library(hydroGOF)
library(sjstats)
library(pracma)
# library(readr)




##### Load functions #####

# validation_by_ASO_V2 ---------------------------------------------------------------
# function use ASO data on the same day to validate the results of bias-correction
# version 2, account for the geolocation, use 3*3 closest value
# @ pixel scale
# RMSE
# MAE
# PBIAS (each pixel)
# R2
# NSE nash sutcliffe efficiency
# SPAEF spatial efficiency

# @ basin scale
# MB mean bias (sim - obs)
# PMB percentage of mean bias (sim-obs)/obs
# AMB absolute mean bias
# PAMB percentage of absolute mean bias

# @ input
# two rasters that have same extent
# folder that to store the output file


# Kehan Yang, 2019-03-20

#' @param  rsim
#' @param robs
#' @export

validation_by_ASO_V2 <- function(rsim, robs){
  
  NRow <- nrow(robs)
  NCol <- ncol(robs)
  
  mobs <- as.matrix(robs)
  msim <- as.matrix(rsim)
  
  msimout <- as.matrix(rsim)
  for(i in 2:(NRow-1)){
    for(j in 2:(NCol-1)){
      sim_window <- c(msim[i-1,j-1],msim[i-1,j],msim[i-1,j+1],
                      msim[i,j-1],msim[i,j],msim[i,j-1],
                      msim[i+1,j-1],msim[i+1,j],msim[i+1,j+1])
      if(sum(!is.na(sim_window)) != 0 && !is.na(mobs[i,j])){
        clos_sim <- sim_window[which.min(abs(sim_window - mobs[i,j]))]
        msimout[i,j] <- clos_sim
      }
      
    }
  }
  rsimout <- rsim
  values(rsimout) <- msimout
  
  df <- cbind.data.frame(sim = getValues(rsimout), obs = getValues(robs),simold = getValues(rsim))
  df <- df[complete.cases(df),]
  
  Mean_sim <- mean(df$sim)
  Mean_obs <- mean(df$obs)
  Mean_simold <- mean(df$simold)
  RMSE <- hydroGOF::rmse(df$sim, df$obs)
  NRMSE <- hydroGOF::nrmse(df$sim, df$obs,norm="sd") # rmse normalized by sd of obs
  MAE <- hydroGOF::mae(df$sim, df$obs)
  PBIAS <- hydroGOF::pbias(df$sim, df$obs)
  R2 <- as.numeric(cor.test(df$sim, df$obs)$estimate)^2
  NSE <- hydroGOF::NSE(df$sim, df$obs)
  
  # for each pixel
  RMAE <- mean(abs(df$sim-df$obs)/df$obs * 100, na.rm=T)
  RME <- mean((df$sim-df$obs)/df$obs * 100, na.rm=T)
  
  
  
  # basin scale
  MB <- mean(df$sim) - mean(df$obs)
  PMB <- MB/mean(df$obs)*100
  AMB <- abs(MB)
  PAMB <- abs(PMB)*100
  
  
  
  alpha <- as.numeric(cor.test(df$obs, df$sim, method ='pearson')$estimate)
  bata <- cv(df$sim)/cv(df$obs)
  
  #HISTOmatch
  x1 <- df$obs
  x2 <- df$sim
  
  x1=(x1-mean(x1))/sd(x1)
  x2=(x2-mean(x2))/sd(x2)
  
  h1 <- hist(x1, breaks=100, freq=T, plot=TRUE)
  h2 <- hist(x2, breaks=100, freq=T, plot=TRUE) #False makes Density instead of frequency, try it
  
  a=pracma::histc(x1, h1$breaks)
  b=pracma::histc(x2, h1$breaks)
  c=cbind(a$cnt, b$cnt)
  d <- pmin(c[,1],c[,2])
  overlap=sum(d)
  histogram_match=overlap/sum(a$cnt)
  
  SPAEF = 1- sqrt( (alpha-1)^2 + (bata-1)^2 + (histogram_match-1)^2 )
  
  
  
  metrics <- cbind.data.frame(Mean_obs,
                              Mean_sim,
                              Mean_simold,
                              RMSE,
                              MAE,
                              PBIAS,
                              R2,
                              NSE,
                              SPAEF,
                              MB,
                              PMB,
                              AMB,
                              PAMB,
                              RMAE,
                              RME,
                              NRMSE)
  
  return(metrics)
  
}


# bias_correction ---------------------------------------------------------------
# bias-correction models
# type = 1, linear scalingl ls
# type = 2, methods available in caret

# library(caret)
# kehan yang 20191113

#' @param Raster_LandCover_TU raster of landcover data for the TU
#' @param Raster_LandCover_Sierra raster of landcover data for the Sierra
#' @param Raster_TUTarget raster of the image that need to be corrected for the TU on the target date
#' @param Raster_SierraTarget raster of the image that need to be corrected for the Sierra on the target dare
#'
#' @param Raster_TUHistorical LRM output on the historical day
#' @param Raster_ASOTUHistoric ASO data on selected historical day
#' @param type the method used for bias-correction
#' @param method regression method, related to type
#' @param Predictor_variables a list of predictor variables to create the formular of the model
#'
#' @param df_TUPredictorScaled df of predictor variables for the TU
#' @param df_SierraPredictorScaled df of predictor variables for the Sierra
#' @param is_relative which formulate is used in the model training,
# if is_relative = 0, lrm - aso = f(phv, lrm) do not consider relative values 
# if is_relative = 1, model relative values lrm/aso = f(phv, lrm), remove outliers (1/N, N), N = 20, remove aso = 0
# if is_relative = 2, scale the lrm_pp by the lrm_target/lrm_his
# if is_relative= 3, factor = lrm_targe / lrm_his, factor * (lrm_his-aso_his) = f(phv, factor * lrm_his)


#' @export
#'
#'

# Raster_LandCover_TU = TU_LandCover
# Raster_LandCover_Sierra = Sierra_LandCover
# Raster_TUTarget = Raster_TUTarget
# Raster_SierraTarget = Raster_SierraTarget 
# Raster_ASOTUHistoric = Raster_ASOTUHistoric
# Raster_TUHistorical = Raster_TUHistorical
# Predictor_variables = Predictor_variables
# type = type
# df_TUPredictorScaled = df_TUPredictorScaled
# df_SierraPredictorScaled = df_SierraPredictorScaled
# method = Model_TUTrainingUsed
# is_relative = 0

bias_correction <- function(Raster_LandCover_TU, Raster_LandCover_Sierra,Raster_TUTarget, Raster_SierraTarget, Raster_TUHistorical, Raster_ASOTUHistoric,
                            type, method, df_TUPredictorScaled, df_SierraPredictorScaled, Predictor_variables,is_relative){
  
  N <- max(getValues(Raster_LandCover_TU), na.rm=T)
  # creat output files for TU and Sierra
  Raster_PostBiasCorrection_TU <- Raster_TUTarget
  Raster_PostBiasCorrection_Sierra <- Raster_SierraTarget
  # fill in with NA value
  Raster_PostBiasCorrection_TU[] <- NA
  Raster_PostBiasCorrection_Sierra[] <- NA
  
  ############################################ Method one - linear scaling ###########################################
  if(type == 1){ # linear scaling
    # get the scale factor for the TU
    Scale_Mean_EntireTU <- NA
    # get the scale factors for all three land covers
    for(i in 1:N){
      # get samples for land cover type i
      rSamplesOneLC_TU <- Raster_LandCover_TU
      rSamplesOneLC_TU[rSamplesOneLC_TU[] != i] <- NA
      rSamplesOneLC_TU[!is.na(rSamplesOneLC_TU)] <- 1
      
      # get prediction pixels for land cover type i
      rSamplesOneLC_Sierra <- Raster_LandCover_Sierra
      rSamplesOneLC_Sierra[rSamplesOneLC_Sierra[] != i] <- NA
      rSamplesOneLC_Sierra[!is.na(rSamplesOneLC_Sierra)] <- 1
      
      Scale_Mean_EntireTU[i] <- mean(getValues(Raster_ASOTUHistoric*rSamplesOneLC_TU),na.rm=T)/mean(getValues(Raster_TUHistorical*rSamplesOneLC_TU),na.rm=T)
      
      
      # write the results back to the post bias-correction raster for each land cover
      rPostBiasCorrection_TUOneLC <- Raster_TUTarget * Scale_Mean_EntireTU[i]
      rPostBiasCorrection_SierraOneLC <- Raster_SierraTarget * Scale_Mean_EntireTU[i]
      
      Raster_PostBiasCorrection_TU[Raster_LandCover_TU == i] <- rPostBiasCorrection_TUOneLC[Raster_LandCover_TU == i]
      Raster_PostBiasCorrection_Sierra[Raster_LandCover_Sierra == i] <- rPostBiasCorrection_SierraOneLC[Raster_LandCover_Sierra == i]
      
    }
    return(list(Raster_PostBiasCorrection_TU, Raster_PostBiasCorrection_Sierra, Scale_Mean_EntireTU))
  }
  
  if(type == 2){ # bias correction -- model bias
    
    Model_trains <- list()
    for(i in 1:N){
      
      # get samples for land cover type i
      rSamplesOneLC_TU <- Raster_LandCover_TU
      rSamplesOneLC_TU[rSamplesOneLC_TU[] != i] <- NA
      rSamplesOneLC_TU[!is.na(rSamplesOneLC_TU)] <- 1
      
      # get prediction pixels for land cover type i
      rSamplesOneLC_Sierra <- Raster_LandCover_Sierra
      rSamplesOneLC_Sierra[rSamplesOneLC_Sierra[] != i] <- NA
      rSamplesOneLC_Sierra[!is.na(rSamplesOneLC_Sierra)] <- 1
      
      
      df_train <- df_TUPredictorScaled
      df_train$lrm <- getValues(Raster_TUHistorical)
      df_train$aso <- getValues(Raster_ASOTUHistoric)
      df_train$class <- getValues(rSamplesOneLC_TU)
      
      
      # initialize
      df_TUPredictorOut <- df_TUPredictorScaled
      # the lrm variable is the LRM SWE on the target day
      df_TUPredictorOut$lrm <- getValues(Raster_TUTarget)
      df_TUPredictorOut$class <- getValues(rSamplesOneLC_TU)
      # remove NA
      df_TUPredictorOut <- df_TUPredictorOut[complete.cases(df_TUPredictorOut),]
      
      # try relative values 
      if (is_relative == 1){
        N = 20
        df_train <- df_train[df_train$aso > 0,]
        df_train$error <- df_train$lrm / df_train$aso
        df_train <- df_train[df_train$error > 1/N,]
        df_train <- df_train[df_train$error < N,]
        
      }else if (is_relative == 3){
        # lrm_historical relative to lrm_target, so error_historic relative to error_target
        # the output prediction is the same
        df_train$error <- df_train$lrm - df_train$aso
        relative_factor <- mean(df_TUPredictorOut$lrm, na.rm = T)/mean(df_train$lrm, na.rm = T)
        df_train$error <- df_train$error * relative_factor
        df_train$lrm <- df_train$lrm * relative_factor
      } else{
        df_train$error <- df_train$lrm - df_train$aso
      }
      
      
      
      
      df_train <- df_train[complete.cases(df_train),]
      print(dim(df_train))
      
      # full model:
      #  PHV_VARS = ~lon+lat+dem+eastness+northness+regionaleastness+regionalnorthness+regionalzness+
      #   zness+wbDistance+wbHeight+wd2coast+nwbDistance+nwbHeight+nwd2ocean+swbDistance+swbHeight+
      #   swd2ocean+TreeCover+lrm
      #
      myformula <- as.formula(paste0('error ~ ',paste(as.character(Predictor_variables)[2],sep=' + ')))
      
      # Set up a 10-fold cross validation (run 10 times) -
      # this is more efficient then the default boosting (OOB) method which runs 25 + 1 times
      # both of this methods are designed to control overfitting problem
      tc <- trainControl(method = "cv", number = 10)
      
      Model_trains[[i]] <- train(myformula, data = df_train,
                                 method = method, trControl = tc)
      
      # a <- train(myformula, data = df_train,
      #                            method = 'nnet', trControl = tc)
      #
      
      # Model_TUTraining <- c(#
      #   'LinearScale',
      #   'neuralnet', # neural network
      #   'rf', # random forest
      #   'gbm', # stochastic Gradient Tree Boosting, similar to random forest but more advance and time consuming
      #   'svmRadialSigma', # SVM regression
      #   'glmbet'
      # )
      
      
      # apply the model over TU
      
      
      # model predict
      vPredictSWE_TU = predict(Model_trains[[i]],df_TUPredictorOut, na.action=na.pass)
      # fill in the predicted SWE for the regions with land cover i
      Raster_PostBiasCorrection_TU[!is.na(rSamplesOneLC_TU[])] <- vPredictSWE_TU
      
      # apply the model over Sierra
      df_SierraPredictorOut <- df_SierraPredictorScaled
      df_SierraPredictorOut$class <- getValues(rSamplesOneLC_Sierra)
      
      # remove the regions with NA predictor variables
      Raster_SierraTarget_fillNA <- Raster_SierraTarget
      Raster_SierraTarget_fillNA[is.na(Raster_SierraTarget_fillNA)] <- 0
      df_SierraPredictorOut$lrm <- getValues(Raster_SierraTarget_fillNA)
      df_SierraPredictorOut <- df_SierraPredictorOut[complete.cases(df_SierraPredictorOut),]
      
      # model predict
      vPredictSWE_Sierra <- predict(Model_trains[[i]], df_SierraPredictorOut, na.action = na.pass)
      Raster_PostBiasCorrection_Sierra[!is.na(rSamplesOneLC_Sierra[])] <- vPredictSWE_Sierra
    }
    Raster_PostBiasCorrection_Sierra[is.na(Raster_SierraTarget)] <- NA # this is bias = lrm - aso
    
    if(is_relative == 1){
      # use N to control outliers, if factor is less than 1/N, than = 1/N; if higher than N, then = N
      # if 0, then = 0, while will be 1/N finally
      Raster_PostBiasCorrection_Sierra[Raster_PostBiasCorrection_Sierra < 0] <- 0
      Raster_PostBiasCorrection_TU[Raster_PostBiasCorrection_TU < 0] <- 0
      Raster_PostBiasCorrection_Sierra[Raster_PostBiasCorrection_Sierra < 1/N] <- 1/N
      Raster_PostBiasCorrection_Sierra[Raster_PostBiasCorrection_Sierra > N] <- N
      Raster_PostBiasCorrection_TU[Raster_PostBiasCorrection_TU < 1/N] <- N
      Raster_PostBiasCorrection_TU[Raster_PostBiasCorrection_TU > N] <- N
      
      # error = lrm/aso, then aso = lrm/error
      Raster_PostBiasCorrection_Sierra <- Raster_SierraTarget / Raster_PostBiasCorrection_Sierra
      Raster_PostBiasCorrection_TU <- Raster_TUTarget / Raster_PostBiasCorrection_TU
      
    }else if(is_relative == 2){
      relative_factor <- mean(df_TUPredictorOut$lr, na.rm=T)/mean(df_train$lrm, na.rm=T)
      
      Raster_PostBiasCorrection_Sierra <- Raster_SierraTarget - Raster_PostBiasCorrection_Sierra * relative_factor
      Raster_PostBiasCorrection_TU <- Raster_TUTarget - Raster_PostBiasCorrection_TU * relative_factor
    }
    else{
      Raster_PostBiasCorrection_Sierra <- Raster_SierraTarget - Raster_PostBiasCorrection_Sierra
      Raster_PostBiasCorrection_TU <- Raster_TUTarget - Raster_PostBiasCorrection_TU
    }
    
    
    return(list(Raster_PostBiasCorrection_TU, Raster_PostBiasCorrection_Sierra, Model_trains))
    
  }
  
}



# reprojection_raster ---------------------------------------------------------------
# reproject image to the projection of tempolate image

# function
# Kehan Yang 20190319

#' @param  fimage input  raster
#' @param  ftemp tempolate image
#' @param  dir folder to store temp file
#' @param method the method used to resample with default 'bilinear'
#' @param prefix
#' @export
#'
#'
#'
#'

# setwd('D:/GoogleDrive/Data/Sierra_Karl/del')
# fn <- list.files('.','.tif', full.names = T)
# fimage <- fn[1]
# ftemp <- fn[2]
# dir <- 'WGS500'
reprojection_raster <- function(fimage, ftemp, dir, method = 'bilinear', prefix){
  
  temp <- raster(ftemp)
  temp_extent <- extent(temp)
  xmin <- temp_extent[1]
  xmax <- temp_extent[2]
  ymin <- temp_extent[3]
  ymax <- temp_extent[4]
  
  
  outname <- prefix#substr(fimage, nchar(fimage)-14, nchar(fimage)-4)
  outname <- paste0(dir, '/', outname,'.tif')
  
  gdalUtils::gdalwarp(srcfile = fimage,
                      dstfile = outname,
                      t_srs = crs(temp),
                      tr = c(res(temp)),
                      r = method,
                      te = c(xmin, ymin, xmax, ymax),
                      overwrite = T,
                      output_Raster = T
  )
  
  return(outname)
}



# validation_by_snowpillow_bc ---------------------------------------------------------------

# function use ASO data on the same day to validate the results of bias-correction

# version 2, account for the geolocation, use 3*3 closest value
# @ pixel scale
# RMSE
# MAE
# PBIAS (each pixel)
# R2
# NSE nash sutcliffe efficiency
# SPAEF spatial efficiency

# @ basin scale
# MB mean bias (sim - obs)
# PMB percentage of mean bias (sim-obs)/obs
# AMB absolute mean bias
# PAMB percentage of absolute mean bias

# @ input
# two rasters that have same extent
# folder that to store the output file


# Kehan Yang, 2019-03-20

#' @param  df_SWEEvaluation data frame with three variables 1 lrm swe,  2, snow pillow swe scaled by fsca data
#' @export

library(raster)
library(hydroGOF)
library(sjstats)
library(pracma)

#del
# aso <- raster('D:/GoogleDrive/Research/P1_REC_Compare/ValidationByASO/SWEProdsV2/ASO/ASO_UTM1000/20130403.tif')
# sim <- raster('D:/GoogleDrive/Research/P1_REC_Compare/ValidationByASO/SWEProdsV2/SNODAS/ASO_UTM1000/20130403.tif')
# tem_tu <- raster('D:/GoogleDrive/Research/P1_REC_Compare/template/TU/version2/TU1000.tif')
# robs <- aso*tem_tu*1000
# rsim <- sim*tem_tu
#

validation_by_snowpillow_bc <- function(df_SWEEvaluation){
  
  
  df <- cbind.data.frame(sim = df_SWEEvaluation[,2], obs = df_SWEEvaluation[,1])
  df <- df[complete.cases(df),]
  
  Mean_sim <- mean(df$sim)
  Mean_obs <- mean(df$obs)
  
  RMSE <- hydroGOF::rmse(df$sim, df$obs)
  
  NRMSE_sd <- hydroGOF::nrmse(df$sim, df$obs,norm="sd") # rmse normalized by sd of obs
  NRMSE_mean <- RMSE/Mean_obs # rmse normalized by mean of obs
  
  MAE <- hydroGOF::mae(df$sim, df$obs)
  
  PBIAS <- hydroGOF::pbias(df$sim, df$obs)
  
  if(nrow(df)>2){
    R2 <- as.numeric(cor.test(df$sim, df$obs)$estimate)^2  # Multiple R-squared   
  }else{
    R2=NA
  }
  
  
  NSE <- hydroGOF::NSE(df$sim, df$obs)
  
  
  
  metrics <- cbind.data.frame(Mean_obs,
                              Mean_sim,
                              R2,
                              RMSE,
                              MAE,
                              PBIAS,
                              NSE,
                              NRMSE_sd, # scaled by sd of obs
                              NRMSE_mean # scaled by mean of obs
  )
  
  return(metrics)
  
}

# f_pattern_match ---------------------------------------------------------------
# find the data with the most similar SWE pattern for bias-correction
# the historic date should be inside the ASO datelist

# test 1: compare snow pillow with snow pillow directly

# nrow(df)>20 & sum(df$sim)>0, with more than 20 records, and the summation of all SWE measurment is not zero
# the differences in numbers of snow pillows with above 0 SWE is less than 10%
# use the highest r2

#kehan Yang 20210215



#' @param Reference_data the file with all station SWE after bc, if is_TU == 3, then this is the folder with all original LRM data
#' @param TargetDateListStr the target days for bias-correction
#' @param PATH_ASO the folder with all available ASO SWE
#' @param PATH_statout the output folder for statistic calculation each day
#' @param f_template_TU the tempolate used for TU
#' @param PATH_LRMresa the output folder for LRM TU resample, the same as the output temp
#' @param method the method used to pick the best historic ASO date
#' @param is_TU if 1, only get the MAE for the model, Labeled TUSS, if is_TU = 2, then full comparison between Stations across Sierra, labeled SS


# fstationSWE <- 'D:/GoogleDrive/Research/P2_LRM_test/input/snotel/station_20200526.txt'
# PATH_statout <- 'D:/GoogleDrive/Research/P4_biascorrection/stat/patternmatch/besthisday/SS_stat_test/'
# PATH_ASO <- 'D:/GoogleDrive/Research/P4_biascorrection/data/test/input/ASO'



#load functions -------------
f_get_spaef <- function(df){
  
  alpha <- as.numeric(cor.test(df$obs, df$sim, method ='pearson')$estimate)
  bata <- cv(df$sim)/cv(df$obs)
  
  #HISTOmatch
  x1 <- df$obs
  x2 <- df$sim
  
  x1=(x1-mean(x1))/sd(x1)
  x2=(x2-mean(x2))/sd(x2)
  
  h1 <- hist(x1, breaks=100, freq=T, plot=TRUE)
  h2 <- hist(x2, breaks=100, freq=T, plot=TRUE) #False makes Density instead of frequency, try it
  
  a=pracma::histc(x1, h1$breaks)
  b=pracma::histc(x2, h1$breaks)
  c=cbind(a$cnt, b$cnt)
  d <- pmin(c[,1],c[,2])
  overlap=sum(d)
  histogram_match=overlap/sum(a$cnt)
  
  SPAEF = 1- sqrt( (alpha-1)^2 + (bata-1)^2 + (histogram_match-1)^2 )
  return(SPAEF)
}




# Reference_data = path_ls$original_sierra_swe
# PATH_ASO <- path_ls$input_ASO
# PATH_statout <-  path_ls$output_hist_stat
# PATH_LRMresa <- path_ls$temporary
# f_template_TU = file_ls$template_tu
# method = 'bilinear'
# is_TU = 3

f_pattern_match <- function(Reference_data, TargetDateListStr, PATH_ASO, PATH_statout, PATH_LRMresa,f_template_TU,method, is_TU){
  start_time <- Sys.time()
  # Time difference of 1.000327 mins
  print(paste0('start f_pattern_match function at ----- ',start_time))
  #get availabel ASO date from a folder
  faso <- list.files(PATH_ASO,'.tif', full.names = F)
  #extract date list when ASO SWE data are availabel
  ASODateListStr <- sapply(strsplit(substr(faso, 1, nchar(faso)-4), '_'),'[',2)
  
  if(is_TU == 1){# compare Station with station across the TU with only four sites
    
    # get the SWE observations for ASO date
    StationData_ASODate <- Reference_data[Reference_data$dte %in% ASODateListStr,]
    
    # get the length of historic ASO dates
    N <-length(TargetDateListStr)
    
    for(i in 1:N){
      
      #get the tearge date
      TargetDateStr<- TargetDateListStr[i]
      
      # get the station SWE on the target date
      SNOTELTargetDay <-
        Reference_data %>%
        dplyr::filter(!is.na(Longitude),!is.na(Latitude)) %>%
        dplyr::filter_(~dte == TargetDateStr)#
      
      wout <- data.frame() # the output file with all statistical metrics
      ndate <- length(ASODateListStr) # the number of target days
      
      # loop through ASO date to get the best historic ASO input
      for(j in 1:ndate){
        
        hisday <- ASODateListStr[j]
        
        #get station SWE on the historic ASO date
        StationData_ASOHisDay <-
          StationData_ASODate %>%
          dplyr::filter(!is.na(Longitude),!is.na(Latitude)) %>%
          dplyr::filter_(~dte == hisday)#
        
        # merge the station SWE on target day and historic ASO date
        StationData_TwoDay <- merge(SNOTELTargetDay, StationData_ASOHisDay,by='Site_ID')
        # organize data, here sim is the historic ASO SWE, obs is the SWE on the target day
        df <- cbind.data.frame(Site_ID = StationData_TwoDay$Site_ID, obs = StationData_TwoDay$pillowswe.x,
                               sim = StationData_TwoDay$pillowswe.y,Targetdate=StationData_TwoDay$dte.x, HisASODate = StationData_TwoDay$dte.y)
        # remove NA records
        df <- df[complete.cases(df),]
        
        NObsZero <- sum(df$obs > 0.00001) # here use 0.00001 to represent zero SWE, with the unit of meter
        NSimZero <- sum(df$sim > 0.00001)
        NObs <- NROW(df)
        
        if(nrow(df)>0){
          meanobs <- mean(df$obs)
          meansim <- mean(df$sim)
          rmse <- hydroGOF::rmse(sim = df$sim, obs = df$obs)
          # r2 <- as.numeric(summary(lm(df$obs~df$sim))[8])
          # spaef <- f_get_spaef(df)
          wout <- rbind(wout,cbind.data.frame(Today=TargetDateStr, hisday = hisday, meanobs,meansim,
                                              sdobs = sd(df$obs),
                                              sdsim = sd(df$sim),
                                              rmse))
        }
        
        
      }
      outname <- paste0(PATH_statout,'SS_', TargetDateStr,'_TU.txt')
      write.csv(wout,outname, row.names = F)
    }
  }
  if(is_TU == 2){# compare Station with station across the Sierra
    
    # read all available snow pillow SWE from file, the unite of SWE is meter
    # Reference_data <- read.csv(fstationSWE, stringsAsFactors = F)
    #get availabel ASO date from a folder
    faso <- list.files(PATH_ASO, '.tif',full.names = F)
    #extract date list when ASO SWE data are availabel
    ASODateListStr <- sapply(strsplit(substr(faso, 1, nchar(faso)-4), '_'),'[',2)
    
    # get the SWE observations for ASO date
    StationData_ASODate <- Reference_data[Reference_data$dte %in% ASODateListStr,]
    
    # get the length of historic ASO dates
    N <-length(TargetDateListStr)
    
    
    # run the model in parallel
    cores <- detectCores()
    # determine cores needed, use the the smaller numbers in the number of target days and the system limitation.
    cores <- min(N, cores-1)
    cl <- makeCluster(cores)
    registerDoParallel(cl)
    
    foreach(i = N:1,
            .packages = c('StationSWERegressionV2','lubridate','hydroGOF','sjstats','pracma'),
            .export = c("N", "Reference_data","ASODateListStr","StationData_ASODate","PATH_statout",'f_get_spaef'))%dopar%{#simulate in rev
              
              
              #get the tearge date
              TargetDateStr<- TargetDateListStr[i]
              
              # get the station SWE on the target date
              SNOTELTargetDay <-
                Reference_data %>%
                dplyr::filter(!is.na(Longitude),!is.na(Latitude)) %>%
                dplyr::filter_(~dte == TargetDateStr)#
              
              wout <- data.frame() # the output file with all statistical metrics
              ndate <- length(ASODateListStr) # the number of target days
              
              # loop through ASO date to get the best historic ASO input
              for(j in 1:ndate){
                
                hisday <- ASODateListStr[j]
                
                #get station SWE on the historic ASO date
                StationData_ASOHisDay <-
                  StationData_ASODate %>%
                  dplyr::filter(!is.na(Longitude),!is.na(Latitude)) %>%
                  dplyr::filter_(~dte == hisday)#
                
                # merge the station SWE on target day and historic ASO date
                StationData_TwoDay <- merge(SNOTELTargetDay, StationData_ASOHisDay,by='Site_ID')
                # organize data, here sim is the historic ASO SWE, obs is the SWE on the target day
                df <- cbind.data.frame(Site_ID = StationData_TwoDay$Site_ID, obs = StationData_TwoDay$pillowswe.x,
                                       sim = StationData_TwoDay$pillowswe.y,Targetdate=StationData_TwoDay$dte.x, HisASODate = StationData_TwoDay$dte.y)
                # remove NA records
                df <- df[complete.cases(df),]
                
                NObsZero <- sum(df$obs > 0.00001) # here use 0.00001 to represent zero SWE, with the unit of meter
                NSimZero <- sum(df$sim > 0.00001)
                NObs <- NROW(df)
                
                if(nrow(df)>20 & sum(df$sim)>0 & abs(NObsZero-NSimZero)<(0.1*NObs)){
                  meanobs <- mean(df$obs)
                  meansim <- mean(df$sim)
                  rmse <- hydroGOF::rmse(sim = df$sim, obs = df$obs)
                  r2 <- as.numeric(summary(lm(df$obs~df$sim))[8])
                  spaef <- f_get_spaef(df)
                  wout <- rbind(wout,cbind.data.frame(Today=TargetDateStr, hisday = hisday, meanobs,meansim,
                                                      sdobs = sd(df$obs),
                                                      sdsim = sd(df$sim),
                                                      rmse, r2, spaef))
                }
                
                
              }
              outname <- paste0(PATH_statout,'SS_', TargetDateStr,'_Sierra.txt')
              write.csv(wout,outname, row.names = F)
            }
    
    stopCluster(cl)
  }
  
  if(is_TU == 3){ # compare LRM with LRM in the TU 
    # run the model in parallel
    PATH_originalLRM <- Reference_data  # not a good name
    
    # get the length of historic ASO dates
    N <-length(TargetDateListStr)
    
    cores <- detectCores()
    # determine cores needed, use the the smaller numbers in the number of target days and the system limitation.
    cores <- min(N, cores-1)
    cl <- makeCluster(cores)
    registerDoParallel(cl)
    
    foreach(i = N:1,
            .packages = c('StationSWERegressionV2','lubridate','hydroGOF','sjstats','pracma'),
            .export = c("N", "Reference_data","ASODateListStr","PATH_statout",
                        'f_get_spaef','PATH_LRMresa', 'f_template_TU'))%dopar%{#simulate in rev
                          
                          
                          #get the tearge date
                          TargetDateStr <- TargetDateListStr[i]
                          
                          # output statistical results:
                          outname <- paste0(PATH_statout,'LL_', TargetDateStr,'_TU.txt')
                          if(!file.exists(outname)){
                            # get the LRM SWE on the target date
                            f_TargetLRM <- list.files(PATH_originalLRM, glob2rx(paste0('*',TargetDateStr,'*.tif')), full.names = T)
                            if(length(f_TargetLRM)==1){
                              
                              wout <- data.frame() # the output file with all statistical metrics
                              ndate <- length(ASODateListStr) # the number of target days
                              
                              # loop through ASO date to get the best historic ASO input
                              for(j in 1:ndate){
                                outname <- paste0(PATH_statout,'LL_', TargetDateStr,'_TU.txt')
                                hisday <- ASODateListStr[j]
                                
                                #get LRM SWE on the historic ASO date
                                f_HistLRM <- list.files(PATH_originalLRM, glob2rx(paste0('*',hisday,'*.tif')), full.names = T)
                                
                                # merge the station SWE on target day and historic ASO date
                                if(length(f_HistLRM)==1){
                                  # resample the target LRM and historic LRM to the TU extent using tempolate TU
                                  
                                  # Datestr_Target <- substr(fn_Model[i], nchar(fn_Model[i])-11, nchar(fn_Model[i])-4)
                                  print(paste0('The targe modeling date: ', TargetDateStr))
                                  # resample SWE on the target day for the TU and Sierra using the original model output (LRM)
                                  if(!file.exists(paste0(PATH_LRMresa,'/TU_resample_',hisday,'.tif'))){
                                    File_LRMHist_TUResample <- reprojection_raster(f_HistLRM,f_template_TU,dir = PATH_LRMresa, method = method, prefix =  paste0('TU_resample_',hisday))
                                    Raster_TUHist <- raster(File_LRMHist_TUResample)
                                  }else{
                                    Raster_TUHist <- raster(list.files(PATH_LRMresa, glob2rx(paste0("TU*", hisday,'*tif')), full.names = T))
                                  }
                                  if(!file.exists(paste0(PATH_LRMresa,'/TU_resample_',TargetDateStr,'.tif'))){
                                    File_LRMTarget_TUResample <- reprojection_raster(f_TargetLRM,f_template_TU,dir = PATH_LRMresa, method = method, prefix =  paste0('TU_resample_',TargetDateStr))
                                    Raster_TUTarget <- raster(File_LRMTarget_TUResample)
                                  }else{
                                    Raster_TUTarget <- raster(list.files(PATH_LRMresa, glob2rx(paste0("TU*", TargetDateStr,'*tif')), full.names = T))
                                  }
                                  
                                  Raster_TUTarget <- Raster_TUTarget*raster(f_template_TU)
                                  Raster_TUHist <- Raster_TUHist*raster(f_template_TU)
                                  df <- cbind.data.frame(obs=getValues(Raster_TUTarget),sim=getValues(Raster_TUHist),
                                                         Targetdate=TargetDateStr, HisASODate = hisday)
                                  # organize data, here sim is the historic ASO SWE, obs is the SWE on the target day
                                  # df <- cbind.data.frame(Site_ID = StationData_TwoDay$Site_ID, obs = StationData_TwoDay$pillowswe.x,
                                  # sim = StationData_TwoDay$pillowswe.y,Targetdate=StationData_TwoDay$dte.x, HisASODate = StationData_TwoDay$dte.y)
                                  # remove NA records
                                  df <- df[complete.cases(df),]
                                  
                                  NObsZero <- sum(df$obs > 0.00001) # here use 0.00001 to represent zero SWE, with the unit of meter
                                  NSimZero <- sum(df$sim > 0.00001)
                                  NObs <- NROW(df)
                                  
                                  if(nrow(df)>20 & sum(df$sim)>0 & abs(NObsZero-NSimZero)<(0.20*NObs)){
                                    meanobs <- mean(df$obs)
                                    meansim <- mean(df$sim)
                                    rmse <- hydroGOF::rmse(sim = df$sim, obs = df$obs)
                                    r2 <- as.numeric(summary(lm(df$obs~df$sim))[8])
                                    spaef <- f_get_spaef(df)
                                    wout <- rbind(wout,cbind.data.frame(Today=TargetDateStr, hisday = hisday, meanobs,meansim,
                                                                        sdobs = sd(df$obs),
                                                                        sdsim = sd(df$sim),
                                                                        rmse, r2, spaef))
                                  }
                                  
                                  
                                }
                              }
                              outname <- paste0(PATH_statout,'LL_', TargetDateStr,'_TU.txt')
                              write.csv(wout,outname, row.names = F)
                            }
                          }
                        }
    
    stopCluster(cl)
  }
  
  
  end_time <- Sys.time()
  print("Time used of f_pattern_match function:")
  print(end_time-start_time)
  
}

# get the best historic ASO date for bias-correction on the target day
# step after running f_best_ASO_input

# 2020-02-15
# Kehan Yang


#' @param PATH_statout the folder with all station v.s. station statisctial estimates
#' @param method the method used to pick the best historic ASO date
#' @export


f_get_ASO_date <- function(PATH_statout, method){
  # read all the files in PATH_statout to get the list of best historic ASO date based on the specific method (maximum r2)
  fn_stat <- list.files(PATH_statout, '.txt', full.names = T)
  Date_BestHis <- data.frame()
  for(i in 1:length(fn_stat)){
    data <- read.csv(fn_stat[i], stringsAsFactors = FALSE)
    # # remove the days that on and after the target date
    data <- data[data$hisday != data$Today,]
    data <- data[data$hisday < data$Today,]
    
    if(nrow(data) > 0){
      
      if(method == 'R2'){
        Date_BestHis <- rbind(Date_BestHis, cbind.data.frame(TargetDate = data$Today[1],
                                                             HisASODate = data$hisday[which.max(data$r2)],
                                                             method = method, value = data$r2[which.max(data$r2)]))
      }
      if(method == 'RMSE'){
        Date_BestHis <- rbind(Date_BestHis, cbind.data.frame(TargetDate = data$Today[1],
                                                             HisASODate = data$hisday[which.min(data$rmse)], method = method,
                                                             value = data$rmse[which.min(data$rmse)]))
      }
      if(method == 'SPAEF'){
        Date_BestHis <- rbind(Date_BestHis, cbind.data.frame(TargetDate = data$Today[1], HisASODate = data$hisday[which.max(data$spaef)],
                                                             method = method, value = data$spaef[which.max(data$spaef)]))
      }
    }
  }
  return(Date_BestHis)
}



# download_clean_station_swe -------------
# Download station SWE from cdec ad snotel inside the extent 
# 
# 2020-02-15
# Kehan Yang


#' @param Model_domain coodinations represent modeling domain 
#' @param PILLOW_NETWORK 'cdec' or 'snotel'
#' @param start_date the first date to download station SWE
#' @param end_datestr the last date to download station SWE
#' @param file_output save data to this file
#' @param file_temp folder to save downloaded files
#' @param file_inventory station file_inventory
#' @export


# clean station obse 
# KH 20200419


# datestr <- '20210405'
# Model_domain = c(41.375,-117.625,35.125,-122.375)
# PILLOW_NETWORK = 'cdec'
# 
# start_date = '2000-01-01'
# end_datestr = end_date_str
# file_output = file_ls$station_SWE
# file_temp = path_ls$station


# download station data ---------------------------------------------------

download_clean_station_swe <- function(Model_domain, PILLOW_NETWORK, start_date, end_datestr, file_output, file_temp, file_inventory){
  
  
  #cdec (for CA) or snotel (for other locations)
  EXTENT_NORTH = Model_domain[1]
  EXTENT_EAST = Model_domain[2]
  EXTENT_SOUTH = Model_domain[3]
  EXTENT_WEST = Model_domain[4]
  
  # get station metadata ----
  # filter stations by bounding box using latitude and longitude.
  station_locations <- get_inv(PILLOW_NETWORK, file_inventory) %>%
    dplyr::filter(Latitude>=EXTENT_SOUTH, Latitude<=EXTENT_NORTH, Longitude<= EXTENT_EAST, Longitude>= EXTENT_WEST)
  # station_locations <- station_locs
  
  simdate <- as.Date(end_datestr, '%Y%m%d')
  
  if(!file.exists(file_temp)){ dir.create(file_temp, recursive = T)}
  
  # download station data
  start_date <- '1900-01-01'
  stationswe <- get_stationswe_data(station_locations, PILLOW_NETWORK,file_temp, simdate, end_datestr, startdate = start_date)
  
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
  
  # re-organize data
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
#'
#' @export
#' @return tibble with station data from nrcs

get_stationswe_data <- function(station_locs,network, PATH_SNOTEL,simdate, datestr, startdate){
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
        downloadURL=paste0('http://cdec.water.ca.gov/dynamicapp/req/CSVDataServlet?Stations=',site_id,'&SensorNums=82&dur_code=D&Start=',startdate,'&End=',strftime(simdate,'%Y-%m-%d'))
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



# get_inv_ori ---------------------------

#' setup and clean station inventory
#'
#' @param network which station network are you using. default 'snotel'. currently only option

#' @return tibble with (at least) column names Site_ID, site_name, Latitude, Longitude.
#' @export
#' @details There is a snotel inventory included with the package from Jan 2017. It can be updated from https://wcc.sc.egov.usda.gov/nwcc/inventory or theoretically replaced with that of a different network

get_inv_ori <- function(network='snotel'){
  if(network=='cdec'){
    pillowlocs.df=read.csv(system.file("extdata","cdec_swe_inventory.csv",package='stationsweRegression'))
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


# get_inv ---------------------------

#' setup and clean station inventory
#'
#' @param network which station network are you using. default 'snotel'. currently only option
#' @param file_inventory station inventory
#' @return tibble with (at least) column names Site_ID, site_name, Latitude, Longitude.
#' @export
#' @details There is a snotel inventory included with the package from Jan 2017. It can be updated from https://wcc.sc.egov.usda.gov/nwcc/inventory or theoretically replaced with that of a different network

get_inv<- function(network='snotel', file_inventory){
  if(network=='cdec'){
    pillowlocs.df=read.csv(file_inventory)
  }
  if(network == 'local'){
    pillowlocs.df= read.csv(file_inventory)
  }
  if(network=='snotel'){
    nwccinv=read_csv(file_inventory)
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



