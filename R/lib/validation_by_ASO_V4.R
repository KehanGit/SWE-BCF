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


# version 3, include the PBIAS, MB and PMB for the original data, without considering
# of geolocation miss-match -- 9 pixel; In the paper, consider the geolocation missmatch
# for all comparison at pixel-scale, while do not consider 3*3 pixels when doing basin-wide
# anlaysis, such as basin-wide PBIAS

# version 4, include more statistical metircs from openair library 
# simialrly, the _old mean using original resampled data (not 3*3)
# the -geo mean using the closest value inside 3*3

# Kehan Yang, updated on 2021-06_04





#' @param  rsim
#' @param robs
#' @export

library(raster)
library(hydroGOF)
library(sjstats)
library(pracma)
library(openair)

#del
# aso <- raster('D:/GoogleDrive/Research/P1_REC_Compare/ValidationByASO/SWEProdsV2/ASO/ASO_UTM1000/20130403.tif')
# sim <- raster('D:/GoogleDrive/Research/P1_REC_Compare/ValidationByASO/SWEProdsV2/SNODAS/ASO_UTM1000/20130403.tif')
# tem_tu <- raster('D:/GoogleDrive/Research/P1_REC_Compare/template/TU/version2/TU1000.tif')
# robs <- aso*tem_tu*1000
# rsim <- sim*tem_tu
#

validation_by_ASO <- function(rsim, robs){
  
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
  NRMSE_mean <- RMSE/Mean_obs # rmse normalized by sd of obs
  
  MAE <- hydroGOF::mae(df$sim, df$obs)
  
  PBIAS <- hydroGOF::pbias(df$sim, df$obs)
  PBIAS_old <- hydroGOF::pbias(df$simold, df$obs)
  
  R2 <- as.numeric(cor.test(df$sim, df$obs)$estimate)^2
  NSE <- hydroGOF::NSE(df$sim, df$obs)
  
  # for each pixel
  RMAE <- mean(abs(df$sim-df$obs)/df$obs * 100, na.rm=T)
  RME <- mean((df$sim-df$obs)/df$obs * 100, na.rm=T)
  
  
  
  # basin scale
  MB <- mean(df$sim) - mean(df$obs)
  MB_old <- mean(df$simold) - mean(df$obs)
  
  PMB <- MB/mean(df$obs)*100
  PMB_old <- MB_old/mean(df$obs)*100
  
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
  
  modstat_old <- modStats(df, obs = 'obs', mod = 'simold')
  modstat_geo <- modStats(df, obs = 'obs', mod = 'sim')
  
  names(modstat_old) <- paste0(names(modstat_old),'_old')
  names(modstat_geo) <- paste0(names(modstat_geo),'_geo')
  
  
  metrics <- cbind.data.frame(Mean_obs,
                              Mean_sim,
                              Mean_simold,
                              RMSE,
                              MAE,
                              PBIAS,
                              PBIAS_old,
                              R2,
                              NSE,
                              SPAEF,
                              MB_old,
                              PMB,
                              PMB_old,
                              AMB,
                              PAMB,
                              RMAE,
                              RME,
                              NRMSE,
                              NRMSE_mean,
                              modstat_old,
                              modstat_geo)
  
  return(metrics)
  
}










