library(RSAGA)#need to have saga installed
library(tidyverse)
library(rgdal)
library(rgeos)
library(raster)

# 1. This file creates most of the input files based on the dem file 
# 2. The spatial resolution and the extent of created files are the same as the input dem file
# 3. Compute slope and aspect at local scale and regional scale. In this case, 
# the regional scale is ~4km which should account for more generic weather patterns 
# and is the max scale at which WRF simulations suggest are needed to reproduce weather 
# patterns in complex terrain. see rasmussen et al 2011.
# 4. Dissaggregate the 4km slope and aspect back to native dem resolution
# 5. Derive x,y components for all slope and aspect
# 6. Also computed distance to coast and distance to continental divide. 
# These are more complicated and required "burniing" the coastline and divide line into the dem of 
# the entire western US using gdal_rasterize. Then I used r.grow.distance in GRASS to compute the distance 
# to those features. in the case of the distance to divide, pixels west of the divide are negative and pixels 
# east of the divide are positive. see "create mask east/west divide" section below.


source('D:/GoogleDrive/Github/R/0usefulltools/usefulltools/reprojection_raster.R')

# setup workding dir ----
# setwd('/Users/dosc3612/CUDrive/IDWY')
label_region <- 'ucrb'
path_root <- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/data/input/template/UCRB_vars'
file_dem <- paste0(path_root,'/ucrb_dem.tif')
dem <- raster(file_dem)


# lat/long variables ----
coords=coordinates(dem)
lat <- setValues(dem,coords[,2])
writeRaster(lat,paste0(path_root,'/', label_region, '_lat.tif'),NAflag=-99,overwrite=TRUE)
lon <- setValues(dem,coords[,1])
writeRaster(lon,paste0(path_root,'/', label_region, '_lon.tif'),NAflag=-99,overwrite=TRUE)


# local slope and slope derivatives ----
# s= Ratio of vertical units to horizontal. If the horizontal unit of the source DEM is degrees (e.g Lat/Long WGS84 projection), 
# you can use scale=111120 if the vertical units are meters (or scale=370400 if they are in feet).
slope=gdalUtils::gdaldem('slope',file_dem, paste0(path_root,'/',label_region,'slope.tif'),'GTiff',
                         compute_edges = TRUE, s=111120,output_Raster=TRUE)
zness=sin(slope*pi/180)
writeRaster(zness,paste0(path_root,'/',label_region,'_zness.tif'),NAflag=-99,overwrite=T)

# local aspect and aspect derivatives ----
aspect=gdalUtils::gdaldem('aspect',file_dem ,paste0(path_root,'/',label_region,'_aspect.tif'),'GTiff',compute_edges = TRUE, s=111120,output_Raster=TRUE)

northness=cos(aspect*pi/180)
writeRaster(northness,paste0(path_root,'/',label_region,'_northness.tif'),NAflag=-99,overwrite=T)

eastness=sin(aspect*pi/180)
writeRaster(eastness,paste0(path_root,'/',label_region,'_eastness.tif'),NAflag=-99,overwrite=T)

# regional slope and derviatives
dem4km=aggregate(objdem,8,na.rm=F,filename=paste0(path,'/SNM_dem4km_30m.tif'),NAflag=-99,overwrite=T)

slope=gdalUtils::gdaldem('slope',paste0(path,'/SNM_dem4km_30m.tif'),paste0(path,'/SNM_slope4km_30m.tif'),'GTiff',compute_edges = TRUE, s=111120,output_Raster=TRUE)
zness=sin(slope*pi/180)
writeRaster(zness,paste0(path,'/SNM_zness4km_30m.tif'),NAflag=-99,overwrite=T)
disaggregate(zness,8,filename=paste0(path,'/SNM_regionalzness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_regionalzness.tif',file.path(modeldir,'IDWY_regionalzness.tif'))

# regional aspect and derivatives ----

aspect=gdalUtils::gdaldem('aspect',paste0(path,'/SNM_dem4km_30m.tif'),paste0(path,'/SNM_aspect4km_30m.tif'),'GTiff',compute_edges = TRUE, s=111120,output_Raster=TRUE)
northness=cos(aspect*pi/180)
writeRaster(northness,paste0(path,'/SNM_northness4km_30m.tif'),NAflag=-99,overwrite=T)
disaggregate(northness,8,filename=paste0(path,'/SNM_regionalnorthness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_regionalnorthness.tif',file.path(modeldir,'IDWY_regionalnorthness.tif'))

eastness=sin(aspect*pi/180)
writeRaster(eastness,paste0(path,'/SNM_eastness4km_30m.tif'),NAflag=-99,overwrite=T)
disaggregate(eastness,8,filename=paste0(path,'/SNM_regionaleastness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_regionaleastness.tif',file.path(modeldir,'IDWY_regionaleastness.tif'))

# create mask for east/west of continental divide ----

# read polygon of modeling extent. save as shapefile for saga
ogrInfo(paste0(path,'/SNM_30m.gpkg'))
box=readOGR(paste0(path,'/SNM_30m.gpkg'),layer='snm')
writeOGR(box,dsn=paste0(path,'/SNM_polygon_30m.shp'),layer='SNM_polygon',drive='ESRI Shapefile',overwrite_layer=TRUE)

# read reprojected Continental Divide file.
ogrInfo('ContDiv2m_wgs84.gpkg')
contdiv=readOGR('ContDiv2m_wgs84.gpkg',layer='ContDiv2m_wgs84')
# merge multilines as a single line for intersection to work
contdiv2=gLineMerge(contdiv)
contdiv2$ID=1
contdiv2
plot(contdiv2)
# save as shapefile for saga
writeOGR(contdiv2,dsn='ContDiv2m.shp',layer='ContDiv',drive='ESRI Shapefile')

plot(contdiv2)
plot(box,add=T)

# use saga-gis through r to find intersection of line and polygon and split polygon into multiple parts
RSAGA::rsaga.geoprocessor("shapes_polygons",
                          "Polygon-Line Intersection",
                          list(POLYGONS="IDWY_polygon.shp",
                               LINES="ContDiv2m.shp",
                               INTERSECT="IDWY-ContDivPolygons.shp"))

# read the split polygon file and assign different IDs for each polygon. -1 west of divide. 0 for the closed basin.
pli=readOGR('IDWY-ContDivPolygons.shp','IDWY-ContDivPolygons')
pli$FID=c(-1,1,0)
plot(pli,col=c('red','blue','green'))

# rasterize the split polygon with the FID values
rpoly=raster::rasterize(pli,dem,field='FID')
writeRaster(rpoly,'IDWY_ContDivPolygons_rasterized.tif',NAflag=-99,overwrite=T)

# mask distance to divide for west and east of barrier ----
dist2divide=raster('dist_to_contdiv.tif')#created in grassgis
dtd=crop(dist2divide,rpoly)
dist_to_contdiv_withdirection=dtd*rpoly
plot(dist_to_contdiv_withdirection)

writeRaster(dist_to_contdiv_withdirection,'IDWY_dist-to-contdiv_withdirection.tif',NAflag=-99,overwrite=TRUE)
file.copy('IDWY_dist-to-contdiv_withdirection.tif',file.path(modeldir,'IDWY_dist2contdiv.tif'))

# crop distance to coast to domain----
dist2coast=raster('dist_to_coast.tif')#created in grassgis
dtc=crop(dist2coast,dem)
writeRaster(dtc,'IDWY_dist-to-coast.tif',NAflag=-99,overwrite=TRUE)
file.copy('IDWY_dist-to-coast.tif',file.path(modeldir,'IDWY_dist2coast.tif'))













# create polygon of domain extent
# polys <- as(extent(objdem),'SpatialPolygons')
# proj4string(polys) <- projection(objdem)
# polys$ID=1
# writeOGR(polys,paste0(path,'/SNM_30m.gpkg'),layer='snm',driver='GPKG',overwrite_layer=TRUE)

# lat/long variables ---- 
# two big to read in May 21 2018 KH
# divid the extent 
dempath <- 'C:/Users/Kehan Yang/Desktop/srtm/slide'
path <- 'C:/Users/Kehan Yang/Desktop/srtm/latlon'
demlist <- list.files(dempath, '.tif', full.names = T)
demname <- list.files(dempath, '.tif', full.names = F)
demlist
for (i in 1:length(demlist)){
  objdem <- raster(demlist[i])
  coords=coordinates(objdem)
  lat <- setValues(objdem,coords[,2])
  lname <- substr(demname[i],1,nchar(demname[i])-4)
  writeRaster(lat,paste0(path,'/',lname,'_lat_30m.tif'),NAflag=-99,overwrite=TRUE)
  # file.copy('IDWY_lat.tif',file.path(modeldir,'IDWY_lat.tif'),overwrite=TRUE)
  lon <- setValues(objdem,coords[,1])
  writeRaster(lon,paste0(path,'/',lname,'_lon_30m.tif'),NAflag=-99,overwrite=TRUE)
  # file.copy('IDWY_lon.tif',file.path(modeldir,'IDWY_lon.tif'))
}

latlist <- list.files(path, pattern = glob2rx('*lat*'), full.names = T)
latlist
latstack <- stack(latlist)
latlist$
  mm <- do.call(merge, latlist)



west <- -123.8
east <- -117.099
north <- 42.501
south <- 34.625
demext <- extent(-123.8,-117.099,34.625,42.501)
n <- 16
nc <- (-west + east)/n
nr <- (north - south)/n
dext1 <- extent(west,west+16*nc,south,south+16*nr)
objdem <- raster('C:/D/SNM_regression/SWE_SNM30/input/SNM_SRTM.tif')
dpoly1 <- as(dext1,'SpatialPolygons')
plot(dpoly1,col = 'red')
outpath <- 'Z:/Kehan/dem/'
foreach(i = 1:n)%do%{
  foreach (j = 1:n)%do%{
    dext <- extent(west,west+i*nc,south,south+j*nr)
    dpoly <- as(dext,'SpatialPolygons')
    plot(dpoly,add = T)
    # tar <- list.files(outpath, pattern = glob2rx(paste0('SNM_SRTM_',as.character(i),'_',as.character(j),'.tif')),full.names = T)
    # if (length(tar)=0){
    ndem <- mask(objdem, dpoly)
    ndem <- crop(objdem, extent(dpoly))
    writeRaster(ndem, paste0(outpath,'SNM_SRTM_',as.character(i),'_',as.character(j),'.tif'))
    # }
    # tmppath <- 'C:/Users/Kehan Yang/AppData/Local/Temp/RtmpGe8MnT/raster'
    # do.call(file.remove,list(list.files(tmppath,full.names = T)))
    
    # plot(ndem)
  }
  
  
}


objdem <- raster('Z:/Kehan/phv_100/scaled_dem_resa.tif')
coords=coordinates(objdem)
lat <- setValues(objdem,coords[,2])
# writeRaster(lat,paste0(path,'/SNM_lat_30m.tif'),NAflag=-99,overwrite=TRUE)
writeRaster(lat,'Z:/Kehan/phv_100/SNM_lat_resa.tif', NAflag = -99, overwrite = T)
# file.copy('IDWY_lat.tif',file.path(modeldir,'IDWY_lat.tif'),overwrite=TRUE)
lon <- setValues(objdem,coords[,1])
# writeRaster(lon,paste0(path,'/SNM_lon_30m.tif'),NAflag=-99,overwrite=TRUE)
writeRaster(lon,'Z:/Kehan/phv_100/SNM_lon_resa.tif', NAflag = -99, overwrite = T)
# file.copy('IDWY_lon.tif',file.path(modeldir,'IDWY_lon.tif'))


# local slope and slope derivatives ----
slope=gdalUtils::gdaldem('slope',paste0(path,'/SNM_dem_30m.tif'),paste0(path,'/SNM_slope_30m.tif'),'GTiff',compute_edges = TRUE, s=111120,output_Raster=TRUE)
zness=sin(slope*pi/180)
writeRaster(zness,paste0(path,'/SNM_zness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_zness.tif',file.path(modeldir,'IDWY_zness.tif'))

# local aspect and aspect derivatives ----
aspect=gdalUtils::gdaldem('aspect',paste0(path,'/SNM_dem_30m.tif'),paste0(path,'/SNM_aspect_30m.tif'),'GTiff',compute_edges = TRUE, s=111120,output_Raster=TRUE)

northness=cos(aspect*pi/180)
writeRaster(northness,paste0(path,'/SNM_northness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_northness.tif',file.path(modeldir,'IDWY_northness.tif'))

eastness=sin(aspect*pi/180)
writeRaster(eastness,paste0(path,'/SNM_eastness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_eastness.tif',file.path(modeldir,'IDWY_eastness.tif'))

# regional slope and derviatives
dem4km=aggregate(objdem,8,na.rm=F,filename=paste0(path,'/SNM_dem4km_30m.tif'),NAflag=-99,overwrite=T)

slope=gdalUtils::gdaldem('slope',paste0(path,'/SNM_dem4km_30m.tif'),paste0(path,'/SNM_slope4km_30m.tif'),'GTiff',compute_edges = TRUE, s=111120,output_Raster=TRUE)
zness=sin(slope*pi/180)
writeRaster(zness,paste0(path,'/SNM_zness4km_30m.tif'),NAflag=-99,overwrite=T)
disaggregate(zness,8,filename=paste0(path,'/SNM_regionalzness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_regionalzness.tif',file.path(modeldir,'IDWY_regionalzness.tif'))

# regional aspect and derivatives ----

aspect=gdalUtils::gdaldem('aspect',paste0(path,'/SNM_dem4km_30m.tif'),paste0(path,'/SNM_aspect4km_30m.tif'),'GTiff',compute_edges = TRUE, s=111120,output_Raster=TRUE)
northness=cos(aspect*pi/180)
writeRaster(northness,paste0(path,'/SNM_northness4km_30m.tif'),NAflag=-99,overwrite=T)
disaggregate(northness,8,filename=paste0(path,'/SNM_regionalnorthness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_regionalnorthness.tif',file.path(modeldir,'IDWY_regionalnorthness.tif'))

eastness=sin(aspect*pi/180)
writeRaster(eastness,paste0(path,'/SNM_eastness4km_30m.tif'),NAflag=-99,overwrite=T)
disaggregate(eastness,8,filename=paste0(path,'/SNM_regionaleastness_30m.tif'),NAflag=-99,overwrite=T)
# file.copy('IDWY_regionaleastness.tif',file.path(modeldir,'IDWY_regionaleastness.tif'))

# create mask for east/west of continental divide ----

# read polygon of modeling extent. save as shapefile for saga
ogrInfo(paste0(path,'/SNM_30m.gpkg'))
box=readOGR(paste0(path,'/SNM_30m.gpkg'),layer='snm')
writeOGR(box,dsn=paste0(path,'/SNM_polygon_30m.shp'),layer='SNM_polygon',drive='ESRI Shapefile',overwrite_layer=TRUE)

# read reprojected Continental Divide file.
ogrInfo('ContDiv2m_wgs84.gpkg')
contdiv=readOGR('ContDiv2m_wgs84.gpkg',layer='ContDiv2m_wgs84')
# merge multilines as a single line for intersection to work
contdiv2=gLineMerge(contdiv)
contdiv2$ID=1
contdiv2
plot(contdiv2)
# save as shapefile for saga
writeOGR(contdiv2,dsn='ContDiv2m.shp',layer='ContDiv',drive='ESRI Shapefile')

plot(contdiv2)
plot(box,add=T)

# use saga-gis through r to find intersection of line and polygon and split polygon into multiple parts
RSAGA::rsaga.geoprocessor("shapes_polygons",
                          "Polygon-Line Intersection",
                          list(POLYGONS="IDWY_polygon.shp",
                               LINES="ContDiv2m.shp",
                               INTERSECT="IDWY-ContDivPolygons.shp"))

# read the split polygon file and assign different IDs for each polygon. -1 west of divide. 0 for the closed basin.
pli=readOGR('IDWY-ContDivPolygons.shp','IDWY-ContDivPolygons')
pli$FID=c(-1,1,0)
plot(pli,col=c('red','blue','green'))

# rasterize the split polygon with the FID values
rpoly=raster::rasterize(pli,dem,field='FID')
writeRaster(rpoly,'IDWY_ContDivPolygons_rasterized.tif',NAflag=-99,overwrite=T)

# mask distance to divide for west and east of barrier ----
dist2divide=raster('dist_to_contdiv.tif')#created in grassgis
dtd=crop(dist2divide,rpoly)
dist_to_contdiv_withdirection=dtd*rpoly
plot(dist_to_contdiv_withdirection)

writeRaster(dist_to_contdiv_withdirection,'IDWY_dist-to-contdiv_withdirection.tif',NAflag=-99,overwrite=TRUE)
file.copy('IDWY_dist-to-contdiv_withdirection.tif',file.path(modeldir,'IDWY_dist2contdiv.tif'))

# crop distance to coast to domain----
dist2coast=raster('dist_to_coast.tif')#created in grassgis
dtc=crop(dist2coast,dem)
writeRaster(dtc,'IDWY_dist-to-coast.tif',NAflag=-99,overwrite=TRUE)
file.copy('IDWY_dist-to-coast.tif',file.path(modeldir,'IDWY_dist2coast.tif'))
