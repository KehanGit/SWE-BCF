# test version one to Leanne 

# Model description:
# Model SWE residuals in the Tuolumne River Basin, California using statistical algorithms 
# The independent variables include physiography variables used in the LRM real-time 
# SWE modeling, canopy density and the LRM SWE
# The dependent variable is the SWE residuals on a historical day when ASO data and 
# LRM data are both available.
# The hypothesis are 1) the relationships between SWE residuals on a historical day 
# can be modeled by statistical algorithms and,
# 2) this model can be transformed over time and space, so that we can use a few ASO
# flight to bias-correct LRM SWE when the ASO SWE 
# data are not available.

# Model evaluation:
# The post processed LRM SWE (after bias-correction) have been evaluated by snow pillow
# SWE observations (scaled by FSCA data) for Sierra wide and for TU.
# To evaluate the bias-correction, a leave one out cross evaluation method (leave one 
# ASO SWE before bias-correction) is also used to evaluate the accuracy of the spatially 
# distributed SWE (LRM_PP - post bias corrected). 

# Some problems: 
# The model shows high uncertainty when applied over the Sierra 

# 20210528 Kehan Yang


##### Step 0: load libraries, functions and inputs/outputs ########################

# remove all existing variables
rm(list = ls())

# define the path_ls and file_ls to include all the paths and files used in this script
path_ls <- list()
file_ls <- list()

path_ls$root<- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/'
# load all related libraries and functions
suppressPackageStartupMessages(source(paste0(path_ls$root,'lib/lib_project_post_processing.R')))

Model_run = '20210529_dissertation'


# get input information ----------------------
path_ls$data <- paste0(path_ls$root,'data/')
path_ls$in_root <- paste0(path_ls$data,'input/')

# where the original LRM data are for bias-correction
path_ls$original_sierra_swe <- paste0(path_ls$in_root,'LRM_ori/')
# The original ASO data (at 50 meter resolution)
path_ls$input_ASO <- paste0(path_ls$in_root,'ASO_ori/')

# where the independent variables are for TU and for Sierra
path_ls$predictor_TU <- paste0(path_ls$in_root,'template/TU_vars/UTM500') 
path_ls$predictor_Sierra <-  paste0(path_ls$in_root,'template/SNM_vars')

# create output folders ------------------------ 
path_ls$out_root <- paste0(path_ls$data, 'output/')
# out put of the LRM-PP (post processed, aka post bias-correction)
path_ls$output <-  paste0(path_ls$out_root,'model_test/',Model_run,'/')#first day of year
# to save all resampled data -- you can keep this folder the same for all runs
path_ls$temporary <- paste0(path_ls$out_root,'temp')
# save station data downloaded from cdec or snotel
path_ls$station <- paste0(path_ls$out_root,'temp/download_station')
# Save statistical files in the comparison of target LRM with historical LRM to select best historical ASO data
path_ls$output_hist_stat <- paste0(path_ls$out_root,'HistASO_LL_TU_stat/')


# get all input files ----------------------------
# A file included all available ASO dates
file_ls$file_target_date <- paste0(path_ls$in_root,'TargetDateList_ASODates.txt')
# A file included the best historical ASO dates that will be used for residual modeling.
# If not available, this script will create this file in step 0.
file_ls$best_historical_date <- paste0(path_ls$out_root,'/besthistday.csv')

# read the templates of Sierra and TU for data resampling, water bodies have been removed
# Currently, the model is only available to run for these two extents. 
# In the future, I will create the input files for the entire western US so that the model 
# can be run for any subset of Western US (20210528 KY)
# TU is 1, outside TU boundary is NA

file_ls$template_tu <- paste0(path_ls$in_root,'template/TU500.tif')
file_ls$template_Sierra <- paste0(path_ls$in_root,'template/SNM_500.tif')
# get land cover classification with value 1 = Other, 2 = Alpine, 3 = Forest 
file_ls$landcover_TU <- paste0(path_ls$in_root, 'template/TU_landcover_500m.tif')
file_ls$landcover_TU <- paste0(path_ls$in_root, 'template/Landcover_SNM_500m_t3.tif')

end_date_str = '20210501' # the last day to download station data 
file_ls$station_SWE <- paste0(path_ls$in_root, 'station_SWE', end_date_str,'.txt')
file_ls$station_inventory <- paste0(path_ls$data, 'extdata/cdec_swe_inventory.csv')




if(!file.exists(path_ls$output)) {dir.create(path_ls$output , recursive = TRUE)}
if(!file.exists(path_ls$temporary)) {dir.create(path_ls$temporary, recursive = T)}
if(!file.exists(path_ls$output_hist_stat)) {dir.create(path_ls$output_hist_stat, recursive = T)}
if(!file.exists(path_ls$station)) {dir.create(path_ls$station, recursive = T)}


##### END Step 0 ##################################################################



############# Step 1: Select the best historical ASO date #########################
# Select the best historical ASO data for SWE residual modeling, this step can be removed if 
# you already know which ASO data you want to use

# Pattern match ----------------
# read template for the two regions
Template_TU <- raster(file_ls$template_tu)
Template_Sierra <- raster(file_ls$template_Sierra) 

# Get the date list of all available ASO flights
TargetDateListStr <- read.csv(file_ls$file_target_date, stringsAsFactors = F, header = T)
TargetDateListStr <- TargetDateListStr$Date
# The statistical results in the selection of which historical ASO flight will be used in the bias-correction


# get the list of best historic ASO date on the target days based
# calculate the statistical metrics r2, rmse, spaef, between target days with the historical ASO days 
# the output file will be stored in path_ls$output_hist_stat 
# is_TU = 1, compare station SWE on the target day with station SWE on the historical day over Sierra
# is_TU =2, compare station SWE on the target day with station SWE on the historical day in TU
# is_TU = 3, compare LRM on the target day with LRM on the historical day 
# In the offline test, comparing LRM on the target with LRM on the historical day is the most appropriate and accurate methods 
# So the default is is_TU = 3.

is_TU = 3
# if choose is_TU = 1, station v.s. station
# download station SWE + QA/QC

if(is_TU == 1){
  # EXTENT_NORTH = 41.375
  # EXTENT_EAST = -117.625
  # EXTENT_SOUTH = 35.125
  # EXTENT_WEST = -122.375
  # datestr <- '20210405'
  download_clean_station_swe(Model_domain = c(41.375,-117.625,35.125,-122.375),PILLOW_NETWORK = 'cdec',
                            start_date = '2000-01-01', end_datestr = end_date_str, 
                            file_output = file_ls$station_SWE, file_temp = path_ls$station,
                            file_inventory = file_ls$station_inventory)
}


# if you have already run this step, the statistical result can be read directly from path_ls$output_hist_stat
if(!file.exists(file_ls$best_historical_date)){
  f_pattern_match(Reference_data = path_ls$original_sierra_swe,
                  TargetDateListStr = TargetDateListStr,
                  PATH_ASO = path_ls$input_ASO , 
                  PATH_LRMresa =  path_ls$temporary,
                  f_template_TU = file_ls$template_tu,
                  PATH_statout = path_ls$output_hist_stat , 
                  method = 'bilinear',
                  is_TU=3)
  
  # select the date with highest R2 (default), other metrics - RMSE, SPAEF are also available to try
  Date_ModelRun <- f_get_ASO_date(path_ls$output_hist_stat , "R2")
  Date_ModelRun <- Date_ModelRun[Date_ModelRun$TargetDate %in% TargetDateListStr,] # only run the target date
  
  # write the a file
  write.csv(Date_ModelRun,file_ls$best_historical_date)
}else{
  # if the file exist, read the target date with the best historical date
  Date_ModelRun <- read.csv(file_ls$best_historical_date)
}


##### END Step 1 ##################################################################



############# Step 2: Read independent variables ####################################

# the variables that used as predictor in model training 
# this can be changed if some variables does not show significant impacts -- a function has not been plugged in yet
# Full_model include all available independent variables
Full_model = ~lon+lat+dem+eastness+northness+regionaleastness+regionalnorthness+regionalzness+zness+wbDistance+wbHeight+wd2coast+
  nwbDistance+nwbHeight+nwd2ocean+swbDistance+swbHeight+swd2ocean+TreeCover+lrm
# Predictor_variables include variables show significant impacts on SWE residuals in 
# the TU accessed by ASO from 2013-2019 with 52 flights
Predictor_variables = ~lon+lat+dem+northness+regionalzness+
  wbDistance+wbHeight+wd2coast+nwbDistance+nwbHeight+nwd2ocean+swbDistance+swbHeight+
  swd2ocean+TreeCover+lrm


# read the predictor variables for the TU for Training 
filenames_TUPredictor <- dir(path_ls$predictor_TU,pattern='.tif$',full.names=TRUE)
stack_TUPredictor <- stack(filenames_TUPredictor)
names(stack_TUPredictor) <- sapply(strsplit(names(stack_TUPredictor),'_'),'[',2)

# scale all the variables to 0 mean and 1 standard deviation, x'=(x-u)/sd, where x is the original value, and x' is the scaled value
# so that only the patterns of each variables accounts, the magnitudes won't impacts the model
stack_TUPredictorScaled <- scale(stack_TUPredictor) 
# fill the pixels outside the TU boundary with NA
stack_TUPredictorScaled <- stack_TUPredictorScaled * Template_TU

# convert the raters to data frame
df_TUPredictorScaled <- as.data.frame(stack_TUPredictorScaled)
names(df_TUPredictorScaled) <- names(stack_TUPredictor)


# read the predictor variables for the Sierra -- extent model over space
filenames_SierraPredictor <- dir(path_ls$predictor_Sierra,pattern='.tif$',full.names=TRUE)
stack_SierraPredictor <- stack(filenames_SierraPredictor)
names(stack_SierraPredictor) <- sapply(strsplit(names(stack_SierraPredictor),'_'),'[',2)

# Because the NA for some variables have not filled, so, here we fill in NA with 0
# if the variable has no NA values, this is not necessary 
# because the NA values are mostly located in the boarder of the modeling domain, it does not impact the result
# here we fill these pixels with 0 directly
stack_SierraPredictor_fillNA <- stack_SierraPredictor
stack_SierraPredictor_fillNA[is.na(stack_SierraPredictor_fillNA)] <- 0

# similarly, scale the predictor variables, only consider the patterns of the predictors 
stack_SierraPredictor_scaled <- scale(stack_SierraPredictor_fillNA)

df_SierraPredictorScaled <- as.data.frame(stack_SierraPredictor_scaled)
names(df_SierraPredictorScaled) <- names(stack_SierraPredictor)

##### END Step 2 ##################################################################


############# Step 3: Read other information ######################################

# Read Land Cover classification 

# Because SWE residuals show distinguish difference for the alpine, forest and non-alpine non-forested regions
# Here we run the model separately for these three regions
# We used the NLCD - National Land Cover Data (2011) and DEM to classier the study area into 
# these three types for the TU and Sierra

TU_LandCover <- raster(file_ls$landcover_TU)
Sierra_LandCover <- raster(file_ls$landcover_TU)
TU_LandCover <- TU_LandCover * Template_TU  # get the region inside the boundary
Sierra_LandCover <- Sierra_LandCover * Template_Sierra


# read original LRM SWE -- output of LRM real-time SWE model -- the input of bias-correction model 
fn_LRMALL <- list.files(path_ls$original_sierra_swe,'.tif', full.names = T)
# select the original LRM SWE data across Sierra for bias-correction
fn_Model <- fn_LRMALL[as.numeric(substr(fn_LRMALL, nchar(fn_LRMALL)-11, nchar(fn_LRMALL)-4)) %in% Date_ModelRun$TargetDate]


# the statistical algorithms that can be used to model SWE residuals
Model_TUTraining <- c(#
  'LinearScale',
  #'brnn', # neural network
  #'neuralnet', # neural network -- super time consuming 
  "brnn",#Bayesian Regularized Neural Networks
  # # 'bartMachine',#Baysian additive regression tree)
  'rf', # random forest
  'gbm', # stochastic Gradient Tree Boosting, similar to random forest but more advance and time consuming
  'svmRadialSigma', # SVM regression
  'glmnet',
  'gaussprLinear',# Gaussian process
  'bayesglm'# ,
  #'bag' # Bagged model
  #'randomGLM' # ensembles of generalized linear models
)

##### END Step 3 ##################################################################


############# Step 4: Model SWE residuals for each target day #####################

ncl <- detectCores()
Num_TargetDays <- nrow(Date_ModelRun)
cl <- makeCluster(min(ncl-1, Num_TargetDays))
registerDoParallel(cl)

foreach(i = 1:length(TargetDateListStr),
        .packages = c('raster','caret'),
        .export = c('fn_Model','Model_TUTraining','df_TUPredictorScaled','df_SierraPredictorScaled','stack_SierraPredictor_scaled',
                    'Sierra_LandCover','TU_LandCover', 'Template_Sierra', 'Template_TU','Date_ModelRun','path_ls'))%dopar%{
                      
                      
                      # Resample target LRM to the modeling domain based on templates for TU and Sierra ########################################
                      print('Start resampling target LRM to the modeling domian based on templates for TU and Sierra ------------')
                      # Because the original data may have different projection, we need to resample the data first to the Sierra Template
                      Datestr_Target <- substr(fn_Model[i], nchar(fn_Model[i])-11, nchar(fn_Model[i])-4)
                      print(paste0('The targe modeling date: ', Datestr_Target))
                      
                      # resample SWE on the target day for the TU and Sierra using the original model output (LRM)
                      # once you have the resampled data in path_ls$temporary folder, this step will be skipped
                      if(!file.exists(paste0(path_ls$temporary,'/TU_resample_',Datestr_Target,'.tif'))){
                        File_LRMTarget_TUResample <- reprojection_raster(fn_Model[i],Template_TU,dir = path_ls$temporary, method = 'bilinear', prefix =  paste0('TU_resample_',Datestr_Target)) 
                        Raster_TUTarget <- raster(File_LRMTarget_TUResample)
                      }else{
                        Raster_TUTarget <- raster(list.files(path_ls$temporary, glob2rx(paste0("TU*", Datestr_Target,'*tif')), full.names = T))
                      }
                      
                      if(!file.exists(paste0(path_ls$temporary,'/Sierra_resample_',Datestr_Target,'.tif'))){
                        File_LRMTarget_SierraResample <- reprojection_raster(fn_Model[i],Template_Sierra,dir = path_ls$temporary, method = 'bilinear', prefix =  paste0('Sierra_resample_',Datestr_Target)) 
                        Raster_SierraTarget <- raster(File_LRMTarget_SierraResample)
                      }else{
                        Raster_SierraTarget <- raster(list.files(path_ls$temporary, glob2rx(paste0("Sierra*", Datestr_Target,'*tif')), full.names = T))
                      }
                      
                      # double check the extent of the original SWE data 
                      Raster_SierraTarget <- Raster_SierraTarget * Template_Sierra
                      Raster_TUTarget <- Raster_TUTarget * Template_TU
                      
                      print('END LRM resampling on the target day------------')
                      
                      
                      
                      
                      # Resample historical LRM to the modeling domain based on templates for TU and Sierra  ########################################
                      print('Start resampling historical LRM to the modeling domian based on templates for TU and Sierra ------------')
                      # get the ASO data for model training, the historical date 
                      Date_Historical <- Date_ModelRun$HisASODate[Date_ModelRun$TargetDate == Datestr_Target]
                      print(paste0('The historical date used: ', Date_Historical))
                      
                      # get the historical LRM output as predictor for model training 
                      File_HistoricalLRM <- list.files(path_ls$original_sierra_swe, glob2rx(paste0('*', Date_Historical,'*tif')), full.names = T)
                      if(length(File_HistoricalLRM) == 1){
                        if(!file.exists(paste0(path_ls$temporary,'/Sierra_resample_',Date_Historical,'.tif'))){
                          File_LRMHistorical_SierraResample <- reprojection_raster(File_HistoricalLRM,Template_Sierra,dir = path_ls$temporary, method = 'bilinear', prefix =  paste0('Sierra_resample_',Date_Historical)) 
                          Raster_SierraHistorical <- raster(File_LRMHistorical_SierraResample)
                        }else{
                          Raster_SierraHistorical <- raster(list.files(path_ls$temporary, glob2rx(paste0("Sierra*", Date_Historical,'*tif')), full.names = T))
                        }
                        
                        if(!file.exists(paste0(path_ls$temporary,'/TU_resample_',Date_Historical,'.tif'))){
                          File_LRMHistorical_TUResample <- reprojection_raster(File_HistoricalLRM,Template_TU,dir = path_ls$temporary, method = 'bilinear', prefix =  paste0('TU_resample_',Date_Historical)) 
                          Raster_TUHistorical <- raster(File_LRMHistorical_TUResample)
                        }else{
                          Raster_TUHistorical <- raster(list.files(path_ls$temporary, glob2rx(paste0("TU*", Date_Historical,'*tif')), full.names = T))
                        }
                        
                      }else{
                        stop(paste0('The historical LRM SWE data are not available on ', Date_Historical))
                      }
                      
                      # double check the extent of the original SWE data 
                      Raster_SierraHistorical <- Raster_SierraHistorical * Template_Sierra
                      Raster_TUHistorical <- Raster_TUHistorical * Template_TU
                      # remove negative values 
                      Raster_TUHistorical[Raster_TUHistorical<0] <- 0
                      print('END LRM resampling on the historical day------------')
                      
                      
                      
                      # Resample historical ASO to the modeling domain based on templates for TU ########################################
                      # get the ASO data for the TU
                      File_ASOHistoric <- list.files(path_ls$input_ASO, glob2rx(paste0("*",Date_Historical,'*.tif')), full.names = T)
                      if(length(File_ASOHistoric) == 1){
                        if(!file.exists(paste0(path_ls$temporary,'/ASOTU_resample_',Date_Historical,'.tif'))){
                          File_ASOHistorical_TUResample <- reprojection_raster(File_ASOHistoric,Template_TU,dir = path_ls$temporary, method = 'bilinear', prefix =  paste0('ASOTU_resample_',Date_Historical)) 
                          Raster_ASOTUHistoric <- raster(File_ASOHistorical_TUResample)
                        }else{
                          Raster_ASOTUHistoric <- raster(list.files(path_ls$temporary, glob2rx(paste0("ASOTU*", Date_Historical,'*tif')), full.names = T))
                        }
                      }else{
                        stop(paste0('The historical LRM SWE data are not available on ', Date_Historical))
                      }
                      # double check the extent of the ASO data 
                      Raster_ASOTUHistoric <- Raster_ASOTUHistoric * Template_TU
                      
                      
                      
                      
                      # Model training ##########################################################################
                      # model is designed to use multiple statistical models and choose one that shows the best results when compared with the snow pillow observations 
                      print('Start model trainning ------------')
                      
                      for(j in 1:length(Model_TUTraining)){
                        Model_TUTrainingUsed = Model_TUTraining[j]
                        if(Model_TUTrainingUsed == 'LinearScale'){
                          type = 1
                        }else{
                          type = 2
                        }
                        
                        File_PostBiasCorrection_TU <- paste0(path_ls$output,'/',Datestr_Target,'_',Date_Historical,'_',Model_TUTrainingUsed,'_ThreeLandCovers_TU.tif')
                        # run the model 
                        if(!file.exists(File_PostBiasCorrection_TU)){
                          
                          start_time <- Sys.time()
                          Raster_PostBiasCorrection <- bias_correction(Raster_LandCover_TU = TU_LandCover,Raster_LandCover_Sierra = Sierra_LandCover,
                                                                       Raster_TUTarget = Raster_TUTarget, Raster_SierraTarget = Raster_SierraTarget, 
                                                                       Raster_ASOTUHistoric = Raster_ASOTUHistoric, Raster_TUHistorical = Raster_TUHistorical, Predictor_variables = Predictor_variables,
                                                                       type = type, df_TUPredictorScaled = df_TUPredictorScaled, df_SierraPredictorScaled = df_SierraPredictorScaled, 
                                                                       method = Model_TUTrainingUsed, is_relative = 0) # 0 represent the default model lrm - aso = f(phv, lrm)
                          
                          # the results contain three variables
                          # the first one is post bias-corrected SWE for TU and the second one is post bias-corrected SWE for the Sierra
                          # the last one are three models for different land cover types 1 -- other, 2 -- alpine, 3 -- forest
                          writeRaster(Raster_PostBiasCorrection[[1]],File_PostBiasCorrection_TU, overwrite=T)
                          
                          # write the Sierra post bias-correction raster
                          # fill NA to the regions that outside the modeling domain where predictors are available (not NA)
                          Raster_PostBiasCorrection[[2]][is.na(df_SierraPredictorScaled[])] <- NA
                          writeRaster(Raster_PostBiasCorrection[[2]],paste0(path_ls$output,'/',Datestr_Target,'_',Date_Historical,'_',Model_TUTrainingUsed,'_ThreeLandCovers_Sierra.tif'), overwrite=T)
                          
                          # decide whether need to save the statistic models. This need extra space ~ 7G in total for 7 type 2 methods.
                          is_save = F
                          if(is_save == F){
                            if(type == 1){ # linear scaling
                              write.csv(cbind(Class=c('other','alpine','forest'),Factor = Raster_PostBiasCorrection[[3]]),
                                        paste0(path_ls$output,'/',Datestr_Target,'_',Date_Historical,'_',Model_TUTrainingUsed,'.txt'), row.names = FALSE)
                            }
                            if(type == 2){ # caret methods
                              # Save the fitting models 
                              saveRDS(Raster_PostBiasCorrection[[3]][[1]], paste0(path_ls$output,'/',Datestr_Target,'_',Date_Historical,'_',Model_TUTrainingUsed,'_other.rds'))
                              saveRDS(Raster_PostBiasCorrection[[3]][[2]], paste0(path_ls$output,'/',Datestr_Target,'_',Date_Historical,'_',Model_TUTrainingUsed,'_alpine.rds'))
                              saveRDS(Raster_PostBiasCorrection[[3]][[3]], paste0(path_ls$output,'/',Datestr_Target,'_',Date_Historical,'_',Model_TUTrainingUsed,'_forest_.rds'))
                            }
                          }
                          
                          end_time <- Sys.time()
                          writelog <- paste0(Datestr_Target, " | ","Start Time: ", start_time,' | ', "End Time: ", end_time,' | ', 'Time for runing ', Model_TUTrainingUsed,': ',
                                             round(as.numeric(difftime(end_time, start_time, units = c( "mins"))),2),' mins')
                          write(writelog,paste0(path_ls$output,'/ModelRunTiming.txt'), append=TRUE)
                        }
                      }
                      
                      ##### END Step 4 ##################################################################
                      
                      ############# Step 5: Evaluate model performance using snow pillow observations #####################
                      is_evaluate = T
                      if(is_evaluate){ 
                        # all the LRM results 
                        fn_LRMModelData <- list.files(path_ls$original_sierra_swe,glob2rx(paste0('modeldata_',Datestr_Target,'.txt')), full.names = T)
                        if(length(fn_LRMModelData)==1){
                          # get station data, fsca data and fsca_scaled SWE data from the LRM modeldata file
                          df_ModelData <- read.table(fn_LRMModelData, header =TRUE)
                          # get station locations
                          df_station <- cbind.data.frame(Site_ID = df_ModelData$Site_ID, Latitude = df_ModelData$latitude, Longitude = df_ModelData$longitude)
                          pt_station <- df_station
                          coordinates(pt_station) <- ~ Longitude + Latitude
                          proj4string(pt_station) <- '+proj=longlat +datum=WGS84'
                          
                          
                          # extract SWE from the original model 
                          # issue -- > not in the same projection, temporary using UTM zone 11.
                          LRMSWE_Original <- raster::extract(Raster_SierraTarget, pt_station)
                          # write observed snow pillow data (scaled by fsca) and original LRM data to one df
                          df_SWEEvaluation <- cbind.data.frame(snowpillow_scaled = df_ModelData$swe, LRM_original = LRMSWE_Original) 
                          # Evaluate the original LRM SWE -- compare observed snow pillow SWE with LRM
                          Evaluation_metrics <- cbind.data.frame(validation_by_snowpillow_bc(df_SWEEvaluation), label = 'LRM')
                          # save all the SWE in one data frame 
                          df_StationSWEAllModels <- cbind(df_station, df_SWEEvaluation)
                          
                          
                          # evaluate post bias-correction SWE for the Sierra
                          File_PostBias_Sierra_AllMethod <- list.files(path_ls$output, glob2rx(paste0('*',Datestr_Target,'*Sierra.tif')), full.names = T)
                          Filename_PostBias_Sierra_AllMethod <- list.files(path_ls$output, glob2rx(paste0('*',Datestr_Target,'*Sierra.tif')), full.names = F)
                          
                          if(length(File_PostBias_Sierra_AllMethod) > 0 ){
                            for(k in 1:length(File_PostBias_Sierra_AllMethod)){
                              Raster_PostBias <- raster(File_PostBias_Sierra_AllMethod[k])
                              # fill negative pixels by 0
                              Raster_PostBias[Raster_PostBias<0] <- 0
                              
                              # extract post bias-corrected SWE at snow pillow locations
                              LRMSWE_PostBias <- raster::extract(Raster_PostBias, pt_station)
                              # write observed snow pillow data (scaled by fsca) and LRM_PP data to one df
                              df_SWEEvaluation <- cbind.data.frame( obs = df_ModelData$swe, sim = LRMSWE_PostBias) 
                              # read the name of the statistical method
                              Label_method <- strsplit(Filename_PostBias_Sierra_AllMethod[k],'_')[[1]][3]
                              
                              # combine evaluation results 
                              Evaluation_metrics <- rbind(Evaluation_metrics, cbind.data.frame(validation_by_snowpillow_bc(df_SWEEvaluation), label = Label_method))
                              # save all observations and grided SWE into one file
                              df_StationSWEAllModels[,Label_method] <- df_SWEEvaluation$sim
                            }
                          }
                          
                          # write evaluation results in one file 
                          write.csv(Evaluation_metrics, paste0(path_ls$output,'/',Datestr_Target,'_',Date_Historical,'_SnowPillowEvaluation.txt'))
                          write.csv(df_StationSWEAllModels, paste0(path_ls$output,'/',Datestr_Target,'_',Date_Historical,'_SnowPillowSWE_ALLModels_Sierra.txt'))
                          
                          
                          
                          # Evalueate the model in the TU, for most of the days, only two stations have measurements, so R2 is NA
                          StationID_TU <- c('PDS','SLI','TUM','DAN')
                          pt_station_TU <- pt_station[pt_station@data$Site_ID %in% StationID_TU,]
                          # issue -- > not in the same projection, temporary using UTM zone 11.
                          LRMSWE_Original_TU <- raster::extract(Raster_TUTarget, pt_station_TU)
                          # write observed snow pillow data (scaled by fsca) and LRM_PP data to one df
                          df_SWEEvaluation_TU <- cbind.data.frame(snowpillow_scaled = df_ModelData$swe[df_ModelData$Site_ID %in% StationID_TU], LRM_original = LRMSWE_Original_TU) # obs SnowPillowSWE_FSCAScaled
                          # evaluate with snow pillows
                          Evaluation_metrics_TU <- cbind.data.frame(validation_by_snowpillow_bc(df_SWEEvaluation_TU), label = 'LRM')
                          # save all the SWE in one data frame 
                          df_StationSWEAllModels_TU <- cbind(df_station[df_station$Site_ID %in% StationID_TU,], df_SWEEvaluation_TU)
                          
                          # get LRM_PP for TU
                          File_PostBias_TU_AllMethod <- list.files(path_ls$output, glob2rx(paste0('*',Datestr_Target,'*TU.tif')), full.names = T)
                          Filename_PostBias_TU_AllMethod <- list.files(path_ls$output, glob2rx(paste0('*',Datestr_Target,'*TU.tif')), full.names = F)
                          
                          if(length(File_PostBias_TU_AllMethod) > 0 ){
                            for(k in 1:length(File_PostBias_TU_AllMethod)){
                              Raster_PostBias <- raster(File_PostBias_TU_AllMethod[k])
                              # fill pixels with negative values by 0
                              Raster_PostBias[Raster_PostBias<0] <- 0
                              LRMSWE_PostBias_TU <- raster::extract(Raster_PostBias, pt_station_TU)
                              # write observed snow pillow data (scaled by fsca) and LRM_PP data to one df
                              df_SWEEvaluation_TU <- cbind.data.frame(obs = df_ModelData$swe[df_ModelData$Site_ID %in% StationID_TU], sim = LRMSWE_PostBias_TU) # obs SnowPillowSWE_FSCAScaled
                              Label_method_TU <- strsplit(Filename_PostBias_TU_AllMethod[k],'_')[[1]][3]
                              
                              Evaluation_metrics_TU <- rbind(Evaluation_metrics_TU, cbind.data.frame(validation_by_snowpillow_bc(df_SWEEvaluation_TU), label = Label_method_TU))
                              df_StationSWEAllModels_TU[,Label_method_TU] <- df_SWEEvaluation_TU$sim
                            }
                          }
                          
                          write.csv(Evaluation_metrics_TU, paste0(PATH_OUTPUT,'/',Datestr_Target,'_',Date_Historical,'_SnowPillowEvaluation_TU.txt'))
                          write.csv(df_StationSWEAllModels_TU, paste0(PATH_OUTPUT,'/',Datestr_Target,'_',Date_Historical,'_SnowPillowSWE_ALLModels_TU.txt'))
                          
                        }
                      }
                      
                      ##### END Step 5 ##################################################################
                    }




stopCluster(cl)











