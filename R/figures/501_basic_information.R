# summary of ASO data used in this test 


path_ls <- list()
path_ls$root<- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/'
# load all related libraries and functions
suppressPackageStartupMessages(source(paste0(path_ls$root,'lib/lib_project_post_processing.R')))

path_ls$aso_ori <- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/ASO_ori'
path_ls$aso_resampled <- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/output/temp'

fn_ori <- list.files(path_ls$aso_ori, glob2rx('*tif'), full.names = T)
fnname_ori <- list.files(path_ls$aso_ori, glob2rx('*tif'), full.names = F)

ftemp <- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/TU500.tif'
for(i in 1:length(fn_ori)){
  if(!file.exists(paste0(path_ls$aso_resampled,'/ASOTU_resample_', substr(fnname_ori[i], 4, 11),'.tif'))){
    print(fn_ori[i])
    reprojection_raster(fn_ori[i], ftemp = ftemp, dir = path_ls$aso_resampled, method = 'bilinear', 
                        prefix = paste0('ASOTU_resample_', substr(fnname_ori[i], 4, 11)))
  }

}


fn <- list.files(path_ls$aso_resampled, glob2rx('ASO*tif'), full.names = T)
fnname <- list.files(path_ls$aso_resampled, glob2rx('ASO*tif'), full.names = F)
rsumary <- data.frame()

for(i in 1:length(fn)){
  r <- raster(fn[i])
  r <- r* raster(ftemp)
  r[r<0] <- 0
  rsumary <- rbind(rsumary,cbind.data.frame(Date = substr(fnname[i],16,23), mean = cellStats(r,'mean', na.rm=T),
                              sd = cellStats(r,'sd', na.rm = T),
                              max = max(getValues(r), na.rm=T),
                              min = min(getValues(r), na.rm=T)))
}


fn <- list.files(path_ls$aso_resampled, glob2rx('TU*tif'), full.names = T)
fnname <- list.files(path_ls$aso_resampled, glob2rx('TU*tif'), full.names = F)
r_LRM <- data.frame()

for(i in 1:length(fn)){
  r <- raster(fn[i])
  r <- r* raster(ftemp)
  r[r<0] <- 0
  r_LRM <- rbind(r_LRM,cbind.data.frame(Date = substr(fnname[i],13,20), mean = cellStats(r,'mean', na.rm=T),
                                            sd = cellStats(r,'sd', na.rm = T),
                                            max = max(getValues(r), na.rm=T),
                                            min = min(getValues(r), na.rm=T)))
}


# select used data 
# the dir of the putput file
PATH_OUT <- 'D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation'
write.csv(r_LRM, paste0(paste0(PATH_OUT,'/',labels,'_LRM_summary.txt')))


