# create distance to barrier and height difference to barrier -------------
#resample dem to study area

library(raster)
library(StationSWERegressionV2)
library(geosphere)
library(lava)

Pathin <- '/scratch/summit/keya6539/LRM_test/input/Barrier/'
fdem <- fdem <- raster(paste0(Pathin,'SNM_DEM_notscaled.tif'))#'D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_DEM_notscaled.tif'
Dem <- raster(fdem)
# vdem <- as.matrix(Dem)

wd2ocean <- raster(paste0(Pathin,'SNM_dist2coast.tif'))
#raster('D:/GoogleDrive/Research/LRM_test/input/res500/phv/SNM_dist2coast.tif')
nwd2ocean <-  raster(paste0(Pathin,'nd2ocean.tif'))
swd2ocean <- raster(paste0(Pathin,'sd2ocean.tif'))
nwd2ocean[is.na(nwd2ocean)] <- 0
swd2ocean[is.na(swd2ocean)] <- 0
wd2ocean[is.na(wd2ocean)] <- 0



vdem <- raster::as.matrix(fdem)


vwd2ocean <-  raster::as.matrix(raster(paste0(Pathin,'SNM_dist2coast.tif')))
vnwd2ocean <- raster::as.matrix(raster(paste0(Pathin,'nd2ocean.tif')))
vswd2ocean <-  raster::as.matrix(raster(paste0(Pathin,'sd2ocean.tif')))

wbdistance <-  matrix(data=0, nrow=nrow(Dem), ncol=ncol(Dem))
wbheight <-  matrix(data=0, nrow=nrow(Dem), ncol=ncol(Dem))
nwbdistance <-  matrix(data=0, nrow=nrow(Dem), ncol=ncol(Dem))
nwbheight <-  matrix(data=0, nrow=nrow(Dem), ncol=ncol(Dem))
swbdistance <-  matrix(data=0, nrow=nrow(Dem), ncol=ncol(Dem))
swbheight <-  matrix(data=0, nrow=nrow(Dem), ncol=ncol(Dem))

Pathout <- Pathin


# # west  -------------------------------------------------------------------
# for(i in 1:nrow(Dem)){
#   a <- vdem[i,]
#   for(j in 2:ncol(Dem)){
#     suba <- a[1:j]
#     # find peak location that closer to the pixel
#     Peak <- which(suba==max(suba,na.rm=TRUE))[length(which(suba==max(suba,na.rm=TRUE)))]
#     #get barrier height
#     if(j == Peak){
#       wbdistance[i,j] <- dvocean[i,j]
#       wbheight[i,j] <- 0
#     }else if(j > Peak){
#       wbdistance[i,j] <- dvocean[i,Peak]- dvocean[i,j]# + dvocean[i,Peak]
#       wbheight[i,j] <- vdem[i,j] - vdem[i,Peak]
#     }
#   }
# }
#
# routwdbdistance <- Dem
# routwdbdistance[] <- NA
# values(routwdbdistance) <- wbdistance
#
# routwbheight <- Dem
# routwbheight[] <- NA
# values(routwbheight) <- wbheight
#
# # plot(routnwbheight)
# # plot(routnwdbdistance)
#
# outname <- paste0(Pathout,'wb_Height.tif')
# writeRaster(routwbheight,outname, overwrite=T)
# outname <- paste0(Pathout,'wb_Distance.tif')
# writeRaster(routwdbdistance,outname, overwrite=T)
#
# # north west  -------------------------------------------------------------------
# for(i in 2:nrow(Dem)){
#   for(j in 2:ncol(Dem)){
#     if(i > j){
#       suba <- vdem[(i-j+1):i,1:j]
#       subnw2ocean <- vnwd2ocean[(i-j+1):i,1:j]
#     }else{
#       suba <- vdem[1:i,(j-i+1):j]
#       subnw2ocean <- vnwd2ocean[1:i,(j-i+1):j]
#     }
#     # find peak location that closer to the pixel
#     Peak <- which(suba==max(diag(suba),na.rm=TRUE))[length(which(suba==max(diag(suba),na.rm=TRUE)))]
#     loc <- min(i,j)*min(i,j)
#     #get barrier height
#     # col first
#     if(loc == Peak){
#       nwbdistance[i,j] <- subnw2ocean[Peak]
#       nwbheight[i,j] <- 0
#     }else if(loc > Peak){
#       nwbdistance[i,j] <- subnw2ocean[loc]-  subnw2ocean[Peak]# + dvocean[i,Peak]
#       nwbheight[i,j] <- suba[loc] - suba[Peak]
#     }
#   }
# }
#
#
# routnwdbdistance <- Dem
# routnwdbdistance[] <- NA
# values(routnwdbdistance) <- nwbdistance
#
# routnwbheight <- Dem
# routnwbheight[] <- NA
# values(routnwbheight) <- nwbheight
#
# # plot(routnwbheight)
# # plot(routnwdbdistance)
#
# outname <- paste0(Pathout,'nwb_Height.tif')
# writeRaster(routnwbheight,outname, overwrite=T)
# outname <- paste0(Pathout,'nwb_Distance.tif')
# writeRaster(routnwdbdistance,outname, overwrite=T)


# south west  -------------------------------------------------------------------
# for(i in 2:nrow(Dem)){
#   for(j in 2:ncol(Dem)){
#     if((1500-i+1) > j){
#       suba <- vdem[i:(i+j-1),1:j]
#       subsw2ocean <- vswd2ocean[i:(i+j-1),1:j]
#       loc <- min((1500-i+1),j)*min((1500-i+1),j)-(j-1)
#     }else{
#       suba <- vdem[i:1500,(j+i-1500):j]
#       subsw2ocean <- vswd2ocean[i:1500,(j+i-1500):j]
#       loc <- min((1500-i+1),j)*min((1500-i+1),j)-(1500-i)
#     }
#     # find peak location that closer to the pixel
#     Peak <- which(suba==max(revdiag(suba),na.rm=TRUE))[length(which(suba==max(revdiag(suba),na.rm=TRUE)))]
# 
#     #get barrier height
#     if(loc == Peak){
#       swbdistance[i,j] <- subsw2ocean[Peak]
#       swbheight[i,j] <- 0
# 
#     }else if(loc > Peak){
#       swbdistance[i,j] <- subsw2ocean[loc]-  subsw2ocean[Peak]# + dvocean[i,Peak]
#       swbheight[i,j] <- suba[loc] - suba[Peak]
#       if(swbheight[i,j]>0){
#         stop('wrong!')
#       }
#     }
#   }
# }



# south west  -------------------------------------------------------------------
for(i in 2:nrow(Dem)){
  for(j in 2:ncol(Dem)){
    if((1500-i+1) > j){
      suba <- vdem[i:(i+j-1),1:j]
      subsw2ocean <- vswd2ocean[i:(i+j-1),1:j]
      loc <- min((1500-i+1),j)*min((1500-i+1),j)-(j-1)
    }else{
      suba <- vdem[i:1500,(j+i-1500):j]
      subsw2ocean <- vswd2ocean[i:1500,(j+i-1500):j]
      loc<- min((1500-i+1),j)*min((1500-i+1),j)-(1500-i)
    }
    # find peak location that closer to the pixel
    Peak <- which(revdiag(suba)==max(revdiag(suba),na.rm=TRUE))[length(which(revdiag(suba)==max(revdiag(suba),na.rm=TRUE)))]
    peakloc <- min((1500-i+1),j)*(Peak-1)+(min((1500-i+1),j)-Peak+1)
    
    #get barrier height
    if(loc == peakloc){
      swbdistance[i,j] <- subsw2ocean[peakloc]
      swbheight[i,j] <- 0
      
    }else if(loc > peakloc){
      swbdistance[i,j] <- subsw2ocean[loc]-  subsw2ocean[peakloc]# + dvocean[i,Peak]
      swbheight[i,j] <- suba[loc] - suba[peakloc]
      if(swbheight[i,j]>0){
        stop('wrong!')
      }
    }
    
  }
}


routswdbdistance <- Dem
routswdbdistance[] <- NA
values(routswdbdistance) <- swbdistance

routswbheight <- Dem
routswbheight[] <- NA
values(routswbheight) <- swbheight

# plot(routswbheight)
# plot(routswdbdistance)

outname <- paste0(Pathout,'swb_Height.tif')
writeRaster(routswbheight,outname, overwrite=T)
outname <- paste0(Pathout,'swb_Distance.tif')
writeRaster(routswdbdistance,outname, overwrite=T)

