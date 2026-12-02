# plot high, low, SWE and bias-correction performance 

library(rasterVis)
# load all related libraries and functions
suppressPackageStartupMessages(source('../../lib/lib_project_post_processing_files_paths_settings.R'))
# for high, median and low SWE dates, respectively with 1316, 277, and 111 m basin-average SWE
dates <- c('20170502','20190613','20150409')
in_tag <- c('LinearScale','gaussprLinear','brnn','svmRadialSigma','rf','gbm')
out_full_id <-c('Linear Scaling','Gaussian Process Regression',
                'Bidirectional Recurrent Neural Networks','Support vector machine',
                'Random Forest','Gradient Boosting Machine')
out_id<-c('LS','GPR','BRNN','SVM','RF','GBM') # red, orange, light green, dark green, purple, light blue, dark blue.
out_colors <- c('#e0001e', '#efa933','#99c639',"#9c882f",'#ae7cb2','#4ac0ed','#4554a0')

rtem <- raster(file_ls$template_tu)

cols <- colorRampPalette(brewer.pal(9,"YlGnBu"))
# cols <- colorRampPalette(brewer.pal(9,"RdBu"))
# create a level plot - plot
# levelplot(NDVI_HARV_stack,
#           main="Landsat NDVI -- Improved Colors \nNEON Harvard Forest Field Site",
#           col.regions=cols)

layer_names <- c('ASO','LRM', out_id)
N <- c(2200, 1000, 300)
for(i in 1:length(dates)){
  
  fn_aso <- list.files(path_ls$temporary, glob2rx('ASO*TU*.tif'), full.names = T)
  fn_aso <-fn_aso[substr(fn_aso, nchar(fn_aso)-11, nchar(fn_aso)-4) %in% dates[i]]
  
  fn_lrm <- list.files(path_ls$temporary, glob2rx('TU*.tif'), full.names = T)
  fn_lrm <-fn_lrm[substr(fn_lrm, nchar(fn_lrm)-11, nchar(fn_lrm)-4) %in% dates[i]]
  
  fn_pp <- NA
  for(j in 1:length(in_tag)){
    temp <- list.files(path_ls$output, glob2rx(paste0('*',in_tag[j],'*TU.tif')), full.names = T)
    temp_name <- list.files(path_ls$output, glob2rx(paste0('*',in_tag[j],'*TU.tif')), full.names = F)
    fn_pp <- c(fn_pp,temp[substr(temp_name,1,8) %in% dates[i]])
  }
  fn_pp <- fn_pp[-1]
  fn_all <- c(fn_aso, fn_lrm, fn_pp)
  r <- stack(fn_all)*rtem
  r[r<0] <- 0
  r <- r* 1000 # m to mm
  # r[r>N[i]]<-N[i]
  names(r) <- layer_names
  
  p <-
    levelplot(r,
              layout=c(8, 1),
              par.settings = matlabTheme,
              # axis.line = list(col='transparent')
              # col.regions=cols# create a 5x3 layout for the data
              # par.settings=mapTheme, # add a color ramp
              # at=my.breaks,
              # scales=list(draw=FALSE )
    )  
  outname <- paste0(path_ls$fig,'fig3_low_med_high_SWE_map/', dates[i], '.jpg')
  jpeg(filename = outname, width = 20, height = 3, units = 'in', res = 600)
  print(p)
  dev.off() 
  
  
}
fn <- list.files(path_ls$temporary, glob2rx('TU*.tif'), full.names = F)
dates <- substr(fn, nchar(fn)-11, nchar(fn)-4)
dates <- dates[-1]
for(i in 1:length(dates)){
  
  fn_aso <- list.files(path_ls$temporary, glob2rx('ASO*TU*.tif'), full.names = T)
  fn_aso <-fn_aso[substr(fn_aso, nchar(fn_aso)-11, nchar(fn_aso)-4) %in% dates[i]]
  
  fn_lrm <- list.files(path_ls$temporary, glob2rx('TU*.tif'), full.names = T)
  fn_lrm <-fn_lrm[substr(fn_lrm, nchar(fn_lrm)-11, nchar(fn_lrm)-4) %in% dates[i]]
  
  fn_pp <- NA
  for(j in 1:length(in_tag)){
    temp <- list.files(path_ls$output, glob2rx(paste0('*',in_tag[j],'*TU.tif')), full.names = T)
    temp_name <- list.files(path_ls$output, glob2rx(paste0('*',in_tag[j],'*TU.tif')), full.names = F)
    fn_pp <- c(fn_pp,temp[substr(temp_name,1,8) %in% dates[i]])
  }
  fn_pp <- fn_pp[-1]
  fn_all <- c(fn_aso, fn_lrm, fn_pp)
  r <- stack(fn_all)*rtem
  r[r<0] <- 0
  r <- r* 1000 # m to mm
  # r[r>N[i]]<-N[i]
  names(r) <- layer_names
  
  p <- levelplot(r,
                 layout=c(8, 1),
                 par.settings = matlabTheme
                 # col.regions=cols# create a 5x3 layout for the data
                 # par.settings=mapTheme, # add a color ramp
                 # at=my.breaks,
                 # scales=list(draw=FALSE )
  )  
  outname <- paste0(path_ls$fig,'fig3_low_med_high_SWE_map/all/', dates[i], '.jpg')
  jpeg(filename = outname, width = 20, height = 3, units = 'in', res = 600)
  print(p)
  dev.off() 
  
  
}


cols <- colorRampPalette(brewer.pal(9,"RdBu"))
matlabTheme <- rasterTheme(region = rev(colorRamps::matlab.like(n=10)))
for(i in 1:length(dates)){
  
  fn_aso <- list.files(path_ls$temporary, glob2rx('ASO*TU*.tif'), full.names = T)
  fn_aso <-fn_aso[substr(fn_aso, nchar(fn_aso)-11, nchar(fn_aso)-4) %in% dates[i]]
  
  fn_lrm <- list.files(path_ls$temporary, glob2rx('TU*.tif'), full.names = T)
  fn_lrm <-fn_lrm[substr(fn_lrm, nchar(fn_lrm)-11, nchar(fn_lrm)-4) %in% dates[i]]
  
  fn_pp <- NA
  for(j in 1:length(in_tag)){
    temp <- list.files(path_ls$output, glob2rx(paste0('*',in_tag[j],'*TU.tif')), full.names = T)
    temp_name <- list.files(path_ls$output, glob2rx(paste0('*',in_tag[j],'*TU.tif')), full.names = F)
    fn_pp <- c(fn_pp,temp[substr(temp_name,1,8) %in% dates[i]])
  }
  fn_pp <- fn_pp[-1]
  fn_all <- c(fn_aso, fn_lrm, fn_pp)
  r <- stack(fn_all)*rtem
  r[r<0] <- 0
  diff <- r[[1]]
  for(j in 1:7){
    diff <- stack(diff,r[[j+1]]- r[[1]])
  }
  
  diff <- diff* 1000 # m to mm
  # r[r>N[i]]<-N[i]
  names(diff) <- layer_names
  diff <- dropLayer(diff,1)
  
  p <-
    levelplot(diff,
              layout=c(7, 1),
              par.settings = matlabTheme
              # col.regions=cols# create a 5x3 layout for the data
              # par.settings=mapTheme, # add a color ramp
              # at=my.breaks,
              # scales=list(draw=FALSE )
    )  
  p <- plot(diff)
  # outname <- paste0(path_ls$fig,'fig3_low_med_high_SWE_map/', dates[i], '.jpg')
  # jpeg(filename = outname, width = 20, height = 3, units = 'in', res = 600)
  print(p)
  # dev.off() 
  
  
}



