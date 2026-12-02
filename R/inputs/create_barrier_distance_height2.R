# create barrier distance and barrier height
# Kehan Yang 20190401

library(raster)

#resample dem to study area
sample_dem <- 'D:/GoogleDrive/Data/DEM/us_gmted_geo_wgs84.tif'
outname <- 'D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_DEM_notscaled.tif'
tag <- raster('D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_dem.tif')

gdalUtils::gdalwarp(sample_dem,dstfile = outname,
										overwrite = T,
										t_srs = crs(tag),
										output_Raster = T,
										tr = c(0.004166667,0.004166667),
										r = 'bilinear',
										te = c(-122.375, 35.125, -117.625, 41.375))



Dem <- raster(outname)
plot(Dem)

tem_dem <- Dem
tem_dem[] <- 0
plot(tem_dem)

#rasterize shoreline
library('rgdal')
shoreline <- readOGR(dsn = "D:/GoogleDrive/Data/UScoastline/California_shoreline.shp", layer = "California_shoreline")
shoreline_NAD <- spTransform(shoreline, CRS("+init=epsg:4296"))
plot(shoreline_NAD)

# r_shoreline <- rasterize(shoreline_NAD, tem_dem, fun='count', background=NA,
												 # mask=FALSE, update=FALSE, updateValue='all', filename="", na.rm=TRUE)

r_shoreline_arcgis <- raster('D:/GoogleDrive/Data/UScoastline/California_shoreline_raster.tif')
plot(r_shoreline_arcgis)
extent(r_shoreline_arcgis)


#get the maximum elevation line
Dem_ori <- raster('D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_DEM_notscaled.tif')

plot(Dem_ori)
Dem=Dem_ori
Dem1 <- Dem
Dem1[] <- 225
writeRaster(Dem1,'D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_DEM_temp_SW.tif')
require(rgeos)
spDem <- rasterToPoints(Dem1)
snotellocs=as.data.frame(spDem[,1:3])
coordinates(snotellocs)= ~x+y
coordnames(snotellocs)=c('x','y')
proj4string(snotellocs)='+proj=longlat +datum=WGS84'
dd = gDistance(shoreline, as(snotellocs,"SpatialPoints"), byid=TRUE)


# resample dem to 4 km
path <-'D:/GoogleDrive/Github/R/run_snm/input/dem'
dem4km=aggregate(Dem_ori,8,na.rm=F,filename=paste0(path,'/SNM_dem4km.tif'),NAflag=-99,overwrite=T)
Dem <- dem4km

ocean_ori <- raster('D:/GoogleDrive/Research/LRM_test/input/res500/phv/SNM_dist2coast.tif')
docean4km=aggregate(ocean_ori,8,na.rm=F,filename=paste0(path,'/SNM_docean4km.tif'),NAflag=-99,overwrite=T)
docean <- docean4km
docean <- ocean_ori

tem_dem <- Dem
tem_dem[] <- 0
plot(tem_dem)
tem_dem
vtem_dem <- as.matrix(tem_dem)
vdem <- as.matrix(Dem)
maximum_eleline <- NA

vDEM <- as.matrix(Dem)
bdistance <- as.matrix(tem_dem)
bheight <- as.matrix(Dem)

plot(docean)
dvocean <- as.matrix(docean)

# one method
for(i in 1:nrow(Dem)){
	a <- vdem[i,]
	for(j in 2:ncol(Dem)-2){
		suba <- a[1:j]
		# find peak location that closer to the pixel
		Peak <- which(suba==max(suba,na.rm=TRUE))[length(which(suba==max(suba,na.rm=TRUE)))]
		#get barrier height
		# BarrierHeight <- Dem[i,Peak]

		if(j == Peak){
			bdistance[i,j] <- dvocean[i,j]
		}else if(j > Peak){
			# if decrease
			if(Dem[i,j] > Dem[i,j+1]){
				bdistance[i,j] <- dvocean[i,Peak] - dvocean[i,j] + dvocean[i,Peak]
				tagpin <- F
				pin <- j
			}else if(Dem[i,j] <= Dem[i,j+1]){
				# if increase
				tagpin <- T
				bdistance[i,j] <- dvocean[i,Peak] + dvocean[i,j] - dvocean[i,pin]

			}

		}

	}
}


#method two
# one method
for(i in 1:nrow(Dem)){
	a <- vdem[i,]
	for(j in 2:ncol(Dem)-2){
		suba <- a[1:j]
		# find peak location that closer to the pixel
		Peak <- which(suba==max(suba,na.rm=TRUE))[length(which(suba==max(suba,na.rm=TRUE)))]
		#get barrier height
		# BarrierHeight <- Dem[i,Peak]

		if(j == Peak){
			bdistance[i,j] <- dvocean[i,j]
		}else if(j > Peak){
			bdistance[i,j] <- dvocean[i,Peak]- dvocean[i,j]# + dvocean[i,Peak]
			# if decrease
			# if(Dem[i,j] > Dem[i,j+1]){
			# 	bdistance[i,j] <- dvocean[i,Peak] - dvocean[i,j] + dvocean[i,Peak]
			# 	tagpin <- F
			# 	pin <- j
			# }else if(Dem[i,j] <= Dem[i,j+1]){
			# 	# if increase
			# 	tagpin <- T
			# 	bdistance[i,j] <- dvocean[i,Peak] + dvocean[i,j] - dvocean[i,pin]
			#
			# }

		}

	}
}



bheight[i,j] <- vdem[i,j] - sort(suba,partial=j-1)[j-1]#vdem[i,j]-max(suba)
bdistance[i,j] <- j - which(suba==max(suba,na.rm=TRUE))[1]

# if(bdistance[i,j] == 0){
#   # bheight[i,j] <- vdem[i,j] - sort(suba,partial=j-1)[j-1]
#   loc <- which(suba == sort(suba,partial=j-1)[j-1])
#   if(length(loc)>1){
#     bdistance[i,j] <- j - loc[length(loc)]
#   }else{
#     bdistance[i,j] <- j -loc
#   }
# }

}

}
bheight[1,] <- 0
bdistance[1,] <- 0

#  maximum_eleline[i] <- which(a==max(a,na.rm=TRUE))
#  for(j in 1:ncol(Dem)){
#    bdistance[i,j] <- j - maximum_eleline[i]
#    bheight[i,j] <- max(a,na.rm=TRUE)- vDEM[i,j]
#  }
#
# }
# out <- tem_dem
# values(out) <- vtem_dem
# plot(out)
# out[out==0] <- NA
#
# writeRaster(out,'D:/GoogleDrive/Github/R/run_snm/input/dem/barrier.tif',overwrite=T)

tag <- 'SO'

out <- tem_dem
values(out) <- bdistance
plot(out)
writeRaster(out,paste0('D:/GoogleDrive/Github/R/run_snm/input/barrier/04SNM_wdistance_',tag,'.tif'),overwrite=T)
# out_scale <- scale(out)
# writeRaster(out,paste0('D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_wdistance_',tag,'_scale.tif'),overwrite=T)

out <- tem_dem
values(out) <- bheight
plot(out)
writeRaster(out,paste0('D:/GoogleDrive/Github/R/run_snm/input/barrier/SNM_wheight_',tag,'.tif'),overwrite=T)
# out_scale <- scale(out)
# writeRaster(out,paste0('D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_wheight_',tag,'_scale.tif'),overwrite=T)







#calculate western barrier distance

tag <- raster('D:/GoogleDrive/Research/Comparison/template/Tem_TU_WM_outline.tif')

gdalUtils::gdalwarp('D:/GoogleDrive/Github/R/run_snm/input/dem/barrier.tif',
										dstfile = 'D:/GoogleDrive/Github/R/run_snm/input/dem/barrier_UTM11.tif',
										overwrite = T,
										t_srs = crs(tag),
										output_Raster = T,
										tr = c(500,500),
										r = 'bilinear')


gdalUtils::gdalwarp('D:/GoogleDrive/Data/UScoastline/California_shoreline_raster.tif',
										dstfile = 'D:/GoogleDrive/Data/UScoastline/California_shoreline_raster_UTM11.tif',
										overwrite = T,
										t_srs = crs(tag),
										output_Raster = T,
										tr = c(500,500),
										r = 'bilinear')

barrier <- raster('D:/GoogleDrive/Github/R/run_snm/input/dem/barrier_UTM11.tif')
ocean <- raster('D:/GoogleDrive/Data/UScoastline/California_shoreline_raster_UTM11.tif')
plot(barrier)
plot(ocean)



# create distance and height files with 100 dem
#get the maximum elevation line


input100 <- raster('D:/GoogleDrive/Research/Comparison/Run100/input/phv/scaled_dem_resa.tif')

gdalUtils::gdalwarp('D:/GoogleDrive/Data/DEM/SNM_dem_30m.tif',
										dstfile = 'D:/GoogleDrive/Data/DEM/SNM_dem_100m.tif',
										overwrite = T,
										t_srs = crs(input100),
										output_Raster = T,
										tr = c(0.001,0.001),
										r = 'bilinear',
										te = c(-123.3, 35.4, -117.599, 42.001))

Dem <- raster('D:/GoogleDrive/Data/DEM/SNM_dem_100m.tif')
plot(Dem)

tem_dem <- Dem
tem_dem[] <- 0
plot(tem_dem)
tem_dem
vtem_dem <- as.matrix(tem_dem)
vdem <- as.matrix(Dem)
maximum_eleline <- NA

vDEM <- as.matrix(Dem)
bdistance <- as.matrix(tem_dem)
bheight <- as.matrix(Dem)

for(i in 1:nrow(Dem)){
	a <- vdem[i,]
	maximum_eleline[i] <- which(a==max(a,na.rm=TRUE))
	for(j in 1:ncol(Dem)){
		bdistance[i,j] <- j - maximum_eleline[i]
		bheight[i,j] <- max(a,na.rm=TRUE)- vDEM[i,j]
	}

}
# out <- tem_dem
# values(out) <- vtem_dem
# plot(out)
# out[out==0] <- NA
#
# writeRaster(out,'D:/GoogleDrive/Github/R/run_snm/input/dem/barrier.tif',overwrite=T)


out <- tem_dem
values(out) <- bdistance
plot(out)
writeRaster(out,'D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_wdistance_100m.tif',overwrite=T)
out_scale <- scale(out)
writeRaster(out,'D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_wdistance_scale_100m.tif',overwrite=T)

out <- tem_dem
values(out) <- bheight
plot(out)
writeRaster(out,'D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_wheight_100m.tif',overwrite=T)
out_scale <- scale(out)
writeRaster(out,'D:/GoogleDrive/Github/R/run_snm/input/dem/SNM_wheight_scale_100m.tif',overwrite=T)



# distance to ocean -------------------------------------------------------

ocean <- raster('D:/GoogleDrive/Github/R/run_snm/input/dem/CA_shoreline_edit4barrier2_R22.tif')
plot(ocean)

out[] <- 1
vocean <- getValues(ocean)
summary(vocean)

library(geosphere)
distm(c(lon1, lat1), c(lon2, lat2), fun = distHaversine)

# r <- raster(myfile)
data_matrix_ocean <- rasterToPoints(ocean)
head(data_matrix_ocean)
data_matrix_ocean_re <- NA
# n = 1
for(i in 1:length(data_matrix_ocean)){
	if(data_matrix_ocean[i,2] != data_matrix_ocean[i+1,2]){
		data_matrix_ocean_re <- rbind.data.frame(data_matrix_ocean_re,data_matrix_ocean[i,])
	}
}

length(data_matrix_ocean_re$c.NA...124.2125.)
names(data_matrix_ocean_re) <- c('lon','lat','num')
data_matrix_ocean_re <- data_matrix_ocean_re[-1,]
distance2ocean <- as.matrix(out)

point_out <- rasterToPoints(out)
head(point_out)
point_out <- as.data.frame(point_out)
names(point_out) <- c('lon','lat','num')
for(i in 1:nrow(out)){
	for(j in 1:ncol(out)){

		distance2ocean[i,j] <- distm(c(point_out$lon[(i-1)*5701+j], point_out$lat[(i-1)*5701+j]), c(data_matrix_ocean_re$lon[i], data_matrix_ocean_re$lat[i]), fun = distHaversine)
	}
}

out <-  raster('D:/GoogleDrive/Research/Comparison/Run100/input/phv/scaled_dem_resa.tif')
out[] <- NA
values(out) <- distance2ocean
plot(out)
writeRaster(out,'D:/GoogleDrive/Research/Comparison/Run100/input/phv/distance2ocean.tif')
# oceancrop <- crop(ocean, c(-124.6132, -117.0932,35.4, 42.001))
#
# gdalUtils::gdalwarp('D:/GoogleDrive/Github/R/run_snm/input/dem/CA_shoreline_edit4barrier2.tif',
#                     dstfile = 'D:/GoogleDrive/Github/R/run_snm/input/dem/CA_shoreline_edit4barrier2_resa.tif',
#                     overwrite = T,
#                     t_srs = crs(input100),
#                     output_Raster = T,
#                     tr = c(0.001,0.001),
#                     r = 'nearest',
#                     te = c(-124.6132, 35.4, -117.0932, 42.001))
