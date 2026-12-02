
path_ls <- list()
path_ls$root<- 'E:/GoogleDrive/GitHub/R/p4_swe_post_processing/'
suppressPackageStartupMessages(source(paste0(path_ls$root,'lib/lib_project_post_processing.R')))


# forest id: 41, 42, 43
# alpine = 2, forest = 3, other = 1

##### version 1, UTM 11
reprojection_raster(fimage = 'D:/GoogleDrive/Research/P1_REC_Compare/template/Landcover/Landcover_SNM_30m_t3.tif',
                    ftemp = 'D:/GoogleDrive/Research/P1_REC_Compare/template/SNM_500_DEM.tif',
                    dir = 'D:/GoogleDrive/Research/P1_REC_Compare/template/Landcover/',
                    prefix = 'Landcover_SNM_500m_t3',
                    method = 'near')

data <- raster('D:/GoogleDrive/Research/P1_REC_Compare/template/Landcover/Landcover_SNM_500m_t3.tif')
dem <- raster('D:/GoogleDrive/Research/P1_REC_Compare/template/SNM_500_DEM.tif')
tem <- raster('D:/GoogleDrive/Research/P1_REC_Compare/template/SNM_500.tif')

temp <- data

# three steps
# 1, all pixels set to other, if below 1500, then NA
# 2, if higher than 2450, then alpine, # wiki: The Sierra Nevada subalpine zone occurs between 2,450-3,660 metres
# 3, if forest, then forest 
values(temp) <- 1
temp[dem < 1500] <- NA
temp[dem > 2450] <- 2
temp[data[] %in% c(41,42,43)] <- 3

summary(getValues(temp))
temp <- temp * tem
plot(temp)
writeRaster(temp, 'D:/GoogleDrive/Research/P1_REC_Compare/template/Landcover/Landcover_SNM_500m_t3_temp.tif', overwrite = T)


########## version 2 for WGS84, larger extent 
reprojection_raster(fimage = 'D:/Data/VegCover/NLCD_2011_Land_Cover_L48_20190424/NLCD_2011_Land_Cover_L48_20190424.img',
                    ftemp = 'D:/GoogleDrive/Research/P2_LRM_test/output/20200510_LRM_V1_pl_wofsca/phvrcn_20200510.tif',
                    dir = 'D:/GoogleDrive/Research/P1_REC_Compare/template/Landcover',
                    prefix = 'Landcover_SNM_500m_WGS84_alltype',
                    method = 'near')

data <- raster('D:/GoogleDrive/Research/P1_REC_Compare/template/Landcover/Landcover_SNM_500m_WGS84_alltype.tif')
dem <- raster('D:/GoogleDrive/Research/P2_LRM_test/data/template/SNM_dem.tif')
tem <- raster('D:/GoogleDrive/Research/P2_LRM_test/output/20200510_LRM_V1_pl_wofsca/phvrcn_20200510.tif')
tem[!is.na(tem)]<-1

temp <- data

# three steps
# 1, all pixels set to other, if below 1500, then NA
# 2, if higher than 2450, then alpine, # wiki: The Sierra Nevada subalpine zone occurs between 2,450-3,660 metres
# 3, if forest, then forest 
values(temp) <- 1
temp[dem < 1500] <- NA
temp[dem > 2450] <- 2
temp[data[] %in% c(41,42,43)] <- 3

summary(getValues(temp))
temp <- temp * tem
plot(temp)
writeRaster(temp, 'D:/GoogleDrive/Research/P1_REC_Compare/template/Landcover/Landcover_SNM_500m_t3_WGS.tif', overwrite = T)
