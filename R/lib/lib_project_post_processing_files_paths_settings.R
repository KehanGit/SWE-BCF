path_ls <- list()
file_ls <- list()

path_ls$root<- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/'
# review 2025-01-16
path_ls$root<- '/Volumes/new_8t/GoogleDrive/GitHub/R/p4_swe_post_processing/'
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

# figure out put --------------

path_ls$fig <- 'D:/GoogleDrive/Research/P4_biascorrection/figures/dissertation/'
# review 2025-01-16
path_ls$fig <- '/Volumes/EI/Kehan_data/RSEreview/'


# default settings for plot --------------------------------------------------------
colors <- c('#FF0000','#FFD300','#3914AF','#00CC00','#0B61A4','#FF4900')
colors_out <- c('#FF0000','#FFD300','#3914AF','#00CC00','#0B61A4')
ProdIDs <- c('REC-INT','REC-ParBal','REC-DA','SNODAS','NWM-SWE','ASO') #initial
ProdID_out <- c('REC-INT','REC-ParBal','REC-DA','SNODAS','NWM-SWE') #initial
shapes <- c(16, 17,15,3,7,23)
dfalpha <- 0.7
dfsize <- 0.7
axis_x_size <- 13
axis_y_size <- 13
axis_labx_size <- 11
axis_laby_size <- 11
legend_size <- 9

dfalpha <- 0.1
dfsize <- 250
axis_x_size <- 13
axis_y_size <- 13
axis_labx_size <- 12
axis_laby_size <- 12
legend_size <- 4.2
dflinecolor <- 'red'
out_full_id <-c('LRM','Linear Scale','Gaussian Process Regression',
                'Bidirectional Recurrent Neural Networks','Support vector machine',
                'Random Forest','Gradient Boosting Machine')

out_id<-c('LRM','LS','GPR','BRNN','SVM','RF','GBM') # red, orange, light green, dark green, purple, light blue, dark blue.
out_colors <- c('#e0001e', '#efa933','#99c639',"#9c882f",'#ae7cb2','#4ac0ed','#4554a0')


