
library(raster)
library(StationSWERegressionV2)
library(geosphere)
library(lava)
# source('D:/GoogleDrive/Github/R/StationSWERegressionV2/R/Ffill_NA.R')

# read coaste line raster -------------------------------------------------
rdem <- raster('D:/GoogleDrive/Research/P2_LRM_test/data/template/SNM_500_DEM.tif')
r_shoreline_arcgis <- raster('D:/GoogleDrive/Research/P2_LRM_test/input/Barrier/SNMCoastlines_PolylineToRast_WGS.tif')
r_shoreline_crop <- crop(r_shoreline_arcgis,extent( extent(rdem)[1],
																										extent(rdem)[2],
																										extent(rdem)[3]-15/3600*nrow(rdem)/2,
																										extent(rdem)[4]+15/3600*nrow(rdem)/2))
r_shoreline_crop[!is.na(r_shoreline_crop)] <- 1
# plot(r_shoreline_crop)
dfshoreline <- as.matrix(r_shoreline_crop)

Pathout <- 'D:/GoogleDrive/Research/P2_LRM_test/input/Barrier/'
# read distance to ocean tempolate ----------------------------------------

ocean_ori <- raster('D:/GoogleDrive/Research/P2_LRM_test/input/res500/phv/SNM_wbDistance.tif')
plot(ocean_ori,add=T)
d2ocean <- rasterToPoints(ocean_ori)
nd2ocean <- d2ocean
sd2ocean <- d2ocean

Lat <- NA
Lon <- NA


# loop to calculate northwest and south west distance to ocean ------------

for(i in 1:nrow(ocean_ori)){
	for(j in 1:ncol(ocean_ori)){
		# for the northwest distance to the ocean
		m = 1500 +i
		n = 630+ j
		while (is.na(dfshoreline[m,n]) && m>0 && n >0){
			m = m-1
			n = n-1
		}
		if(m==0 || n==0){
			index <- (i-1)*ncol(ocean_ori)+j
			nd2ocean[index,3] <- NA

		}else{
			Lat <- 47.62662 - 0.004166667*m
			Lon <- -124.9984 + 0.004166667*n

			index <- (i-1)*ncol(ocean_ori)+j
			nd2ocean[index,3] <- distm(c(d2ocean[index,1], d2ocean[index,2]), c(Lon, Lat), fun = distHaversine)
		}

		# for the sorthwest distance to the ocean
		m = 1500 +i
		n = 630+ j
		while (is.na(dfshoreline[m,n]) && m>0 && n >0){
			m = m+1
			n = n-1
		}
		if(m>4500 || n==0){
			index <- (i-1)*ncol(ocean_ori)+j
			sd2ocean[index,3] <- NA

		}else{
			Lat <- 47.62662 - 0.004166667*m
			Lon <- -124.9984 + 0.004166667*n

			index <- (i-1)*ncol(ocean_ori)+j
			sd2ocean[index,3] <- distm(c(d2ocean[index,1], d2ocean[index,2]), c(Lon, Lat), fun = distHaversine)
		}

	}
}


# setvalues to raster -----------------------------------------------------

rnd2ocean <- ocean_ori
rsd2ocean <- ocean_ori
values(rnd2ocean)<- nd2ocean[,3]
values(rsd2ocean) <- sd2ocean[,3]
plot(rnd2ocean)
plot(rsd2ocean)
#need resample? no

# remove NA values, smooth
sum(is.na(nd2ocean[,3]))
sum(is.na(sd2ocean[,3]))

fill_NA <- function(x, i=5) {
	if( is.na(x)[i] ) {
		return( round(mean(x, na.rm=TRUE),0) )
	} else {
		return( round(x[i],0) )
	}
}

rnd2ocean_nafill <- focal(rnd2ocean, w = matrix(1,3,3), fun = fill_NA,
						pad = TRUE, na.rm = FALSE )
plot(rnd2ocean_nafill)

#give ocean NA 0
rnd2ocean_nafill[is.na(rnd2ocean_nafill)] <- 0
rsd2ocean[is.na(rsd2ocean)] <- 0


outname <- paste0(Pathout,'nd2ocean.tif', overwrite=T)
writeRaster(rnd2ocean_nafill, outname)
outname <- paste0(Pathout,'sd2ocean.tif', overwrite=T)
writeRaster(rsd2ocean, outname)



# create distance to barrier and height difference to barrier -------------
#resample dem to study area
fdem <- 'D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_DEM_notscaled.tif'
Dem <- raster(fdem)
vdem <- as.matrix(Dem)

wd2ocean <-  raster('D:/GoogleDrive/Research/LRM_test/input/res500/phv/SNM_dist2coast.tif')
nwd2ocean <-  raster('D:/GoogleDrive/Research/LRM_test/input/Barrier/nd2ocean.tif')
swd2ocean <-  raster('D:/GoogleDrive/Research/LRM_test/input/Barrier/sd2ocean.tif')

vwd2ocean <- as.matrix(wd2ocean)
vnwd2ocean <- as.matrix(nwd2ocean)
vswd2ocean <- as.matrix(swd2ocean)

wbdistance <- as.matrix(Dem)
wbheight <- as.matrix(Dem)
nwbdistance <- as.matrix(Dem)
nwbheight <- as.matrix(Dem)
swbdistance <- as.matrix(Dem)
swbheight <- as.matrix(Dem)


# west  -------------------------------------------------------------------
for(i in 1:nrow(Dem)){
	a <- vdem[i,]
	for(j in 2:ncol(Dem)){
		suba <- a[1:j]
		# find peak location that closer to the pixel
		Peak <- which(suba==max(suba,na.rm=TRUE))[length(which(suba==max(suba,na.rm=TRUE)))]
		#get barrier height
		if(j == Peak){
			bdistance[i,j] <- dvocean[i,j]
		}else if(j > Peak){
			bdistance[i,j] <- dvocean[i,Peak]- dvocean[i,j]# + dvocean[i,Peak]
		}
	}
}

# north west  -------------------------------------------------------------------
for(i in 2:nrow(Dem)){
	for(j in 2:ncol(Dem)){
		if(i > j){
			suba <- vdem[(i-j+1):i,1:j]
			subnw2ocean <- vnwd2ocean[(i-j+1):i,1:j]
		}else{
			suba <- vdem[1:i,(j-i+1):j]
			subnw2ocean <- vnwd2ocean[1:i,(j-i+1):j]
		}
		# find peak location that closer to the pixel
		Peak <- which(diag(suba)==max(diag(suba),na.rm=TRUE))[length(which(diag(suba)==max(diag(suba),na.rm=TRUE)))]
		loc <- min(i,j)*min(i,j)
		peakloc <- min(i,j)*(Peak-1)+Peak
		#get barrier height
		# col first
		if(loc == peakloc){
			nwbdistance[i,j] <- subnw2ocean[peakloc]
			nwbheight[i,j] <- 0
		}else if(loc > peakloc){
			nwbdistance[i,j] <- subnw2ocean[loc]-  subnw2ocean[peakloc]# + dvocean[i,Peak]
			nwbheight[i,j] <- suba[loc] - suba[peakloc]
		}
	}
}



routnwdbdistance <- Dem
routnwdbdistance[] <- NA
values(routnwdbdistance) <- nwbdistance

routnwbheight <- Dem
routnwbheight[] <- NA
values(routnwbheight) <- nwbheight

plot(routnwbheight)
plot(routnwdbdistance)

outname <- paste0(Pathout,'nwb_Height.tif')
writeRaster(routnwbheight,outname, overwrite=T)
outname <- paste0(Pathout,'nwb_Distance.tif')
writeRaster(routnwdbdistance,outname, overwrite=T)

Peak <- NA
loc <- NA
peakloc <- NA
k=1
# south west  -------------------------------------------------------------------
for(i in 2:nrow(Dem)){
	for(j in 2:ncol(Dem)){
		if((1500-i+1) > j){
			suba <- vdem[i:(i+j-1),1:j]
			subsw2ocean <- vswd2ocean[i:(i+j-1),1:j]
			loc[k] <- min((1500-i+1),j)*min((1500-i+1),j)-(j-1)
		}else{
			suba <- vdem[i:1500,(j+i-1500):j]
			subsw2ocean <- vswd2ocean[i:1500,(j+i-1500):j]
			loc[k] <- min((1500-i+1),j)*min((1500-i+1),j)-(1500-i)
		}
		# find peak location that closer to the pixel
		Peak[k] <- which(revdiag(suba)==max(revdiag(suba),na.rm=TRUE))[length(which(revdiag(suba)==max(revdiag(suba),na.rm=TRUE)))]
		peakloc[k] <- min((1500-i+1),j)*(Peak[k]-1)+(min((1500-i+1),j)-Peak[k]+1)

		#get barrier height
		if(loc[k] == Peak[k]){
			swbdistance[i,j] <- subsw2ocean[peakloc[k]]
			swbheight[i,j] <- 0

		}else if(loc[k] > Peak[k]){
			swbdistance[i,j] <- subsw2ocean[loc[k]]-  subsw2ocean[peakloc[k]]# + dvocean[i,Peak]
			swbheight[i,j] <- suba[loc[k]] - suba[peakloc[k]]
			if(swbheight[i,j]>0){
				stop('wrong!')
			}
		}
		k <- k+1
	}
}


routswdbdistance <- Dem
routswdbdistance[] <- NA
values(routswdbdistance) <- swbdistance

routswbheight <- Dem
routswbheight[] <- NA
values(routswbheight) <- swbheight

plot(routswbheight)
plot(routswdbdistance)

outname <- paste0(Pathout,'swb_Height2.tif')
writeRaster(routswbheight,outname, overwrite=T)
outname <- paste0(Pathout,'swb_Distance2.tif')
writeRaster(routswdbdistance,outname, overwrite=T)
