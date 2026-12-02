# 
# library(rasterVis)
# # load all related libraries and functions
# suppressPackageStartupMessages(source('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/lib/lib_project_post_processing_files_paths_settings.R'))
# # for high, median and low SWE dates, respectively with 1316, 277, and 111 m basin-average SWE
# dates <- c('20170502','20190613','20150409')
# in_tag <- c('LinearScale','gaussprLinear','brnn','svmRadialSigma','rf','gbm')
# out_full_id <-c('Linear Scaling','Gaussian Process Regression',
#                 'Bidirectional Recurrent Neural Networks','Support vector machine',
#                 'Random Forest','Gradient Boosting Machine')
# out_id<-c('LRM','LS','GPR','BRNN','SVM','RF','GBM') # red, orange, light green, dark green, purple, light blue, dark blue.
# out_colors <- c('#e0001e', '#efa933','#99c639',"#9c882f",'#ae7cb2','#4ac0ed','#4554a0')
# 
# rtem <- raster(file_ls$template_tu)
# 
# 
# path <- 'D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation/'
# data <- read.csv(paste0(path,'20210529_dissertation_TU_ASO_evaluation_AllMethods.txt'))
# data_lrm <- read.csv(paste0(path,'LRM_TU_ASO_evaluation.txt'))
# data <- rbind(data, data_lrm)
# 
# data <- data[data$method %in% in_tag,]
# 
# ggplot(data)+
#   geom_boxplot(aes(x=method, y = R2, fill = method))+
#   scale_fill_manual(values = out_colors[-1], labels = out_full_id)

# 20210405 create the results of model intercomparison 
library(mosaic)
library(ggpubr)

dfalpha <- 0.1
dfsize <- 250
axis_x_size <- 13
axis_y_size <- 13
axis_labx_size <- 12
axis_laby_size <- 12
legend_size <- 4.2
dflinecolor <- 'red'
out_full_id <-c('LRM','Linear Scaling','Gaussian Process Regression',
                # 'Bidirectional Recurrent Neural Networks',
                'Bayesian Regularized Neural Networks',
                'Support vector machine',
                'Random Forest','Gradient Boosting Machine')
# Path_plotout <- 'D:/GoogleDrive/Research/P4_biascorrection/plots/fv_1'
Path_plotout <- 'D:/GoogleDrive/Research/P4_biascorrection/figures/dissertation/f2_boxplot_all_methods/'

out_id<-c('LRM','LS','GPR','BRNN','SVM','RF','GBM') # red, orange, light green, dark green, purple, light blue, dark blue.
out_colors <- c('#e0001e', '#efa933','#99c639',"#9c882f",'#ae7cb2','#4ac0ed','#4554a0')
in_tag <- c('LRM','LinearScale','gaussprLinear','brnn','svmRadialSigma','rf','gbm')
############################### plot all six models #########################

# read evaluation results,  maximum R2, in the leave one out validation, including all station v.s. station and LRM v.s. LRM 
# mimic real-time simulation
path <- 'D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation/'
p_validation <- read.csv(paste0(path,'20210529_dissertation_TU_ASO_evaluation_AllMethods.txt'))
# Evaluation_ASO_LRM <- read.csv('D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/LOO_LRM_station.txt')
Evaluation_ASO_LRM <- read.csv(paste0(path,'LRM_TU_ASO_evaluation.txt'))


# model used rf, gbm, svm, brnn, gaussprliner, linear scale
# rf and bgm are tree related, brnn is nueral newtwork, svm, commonly used in classification and regression, 
#gaussprliner and liner scale are two simple linear model/
modelused <- c('rf','gbm','brnn','svmRadialSigma','gaussprLinear','LinearScale')
# because LRM model bias shows the best results overall, here we only used LL_MB, meaning, the maximum r2, between
# target LRM and historical LRM, and, modeling bias using all the predictors that show significant impacts on the SWE residuals
sum1 <- p_validation[p_validation$method %in% modelused & p_validation$label == '20210529_dissertation',]

# compare only for the overlapping days
Evaluation_ASO_LRM_overlap <- Evaluation_ASO_LRM[Evaluation_ASO_LRM$TargetDate %in% unique(sum1$TargetDate),]
sum1 <- sum1[sum1$TargetDate %in% unique(Evaluation_ASO_LRM_overlap$TargetDate),]

sum2 <- rbind(sum1, Evaluation_ASO_LRM_overlap)
summary(sum2)
sum2$method[sum2$label == 'LRM'] <- 'LRM'
# overall statistics 
sum3 <- sum2 %>%
  group_by(label, method) %>%
  summarise(r2 = mean(R2), rmse = mean(RMSE), pbias = mean(PBIAS),pbiasabs = mean(abs(PBIAS)), r2_median = median(R2), rmse_median = median(RMSE), 
            pbias_median = median(PBIAS), mae = mean(MAE), mae_median = median(MAE))

sum3 <- sum2 %>%
  group_by(label,method) %>%
  summarise(r2 = mean(R2), r2_sd = sd(R2),r2_median = median(R2),
            mae = mean(MAE)*1000, mae_sd = sd(MAE)*1000,
            rmse = mean(RMSE)*1000, rmse_sd = sd(RMSE)*1000, rmse_median = median(RMSE)*1000,# 
            coe = mean(COE_geo), coe_sd = sd(COE_geo),
            nnmse = mean(NRMSE), nrmse_sd = sd(NRMSE),#%
            fac2 = mean(FAC2_geo)*100, fac2_sd = sd(FAC2_geo)*100, #%,
            pbias = mean(PBIAS_old), pbias_sd = sd(PBIAS_old),pbias_median = median(PBIAS_old),
            abspbias = mean(abs(PBIAS_old)), absPbias_sd = sd(abs(PBIAS_old)),abspbias_median = median(abs(PBIAS_old)))


sum3 <- sum2[sum2$method != 'LRM',] %>%
  group_by(TargetDate) %>%
  summarise(r2 = mean(R2), r2_sd = sd(R2),r2_median = median(R2),
            mae = mean(MAE)*1000, mae_sd = sd(MAE)*1000,
            rmse = mean(RMSE)*1000, rmse_sd = sd(RMSE)*1000, rmse_median = median(RMSE)*1000,# 
            coe = mean(COE_geo), coe_sd = sd(COE_geo),
            nnmse = mean(NRMSE), nrmse_sd = sd(NRMSE),#%
            fac2 = mean(FAC2_geo)*100, fac2_sd = sd(FAC2_geo)*100, #%,
            pbias = mean(PBIAS_old), pbias_sd = sd(PBIAS_old),
            abspbias = mean(abs(PBIAS_old)), absPbias_sd = sd(abs(PBIAS_old)),abspbias_median = median(abs(PBIAS_old)))
data.frame(sum3)



sum5 <- sum2[sum2$method != 'LRM',] %>%
  group_by(TargetDate) %>%
  summarise(r2 = mean(R2), r2_sd = sd(R2),r2_median = median(R2),
            mae = mean(MAE)*1000, mae_sd = sd(MAE)*1000,
            rmse = mean(RMSE)*1000, rmse_sd = sd(RMSE)*1000, rmse_median = median(RMSE)*1000,# 
            coe = mean(COE_geo), coe_sd = sd(COE_geo),
            nnmse = mean(NRMSE), nrmse_sd = sd(NRMSE),#%
            fac2 = mean(FAC2_geo)*100, fac2_sd = sd(FAC2_geo)*100, #%,
            pbias = mean(PBIAS_old), pbias_sd = sd(PBIAS_old),
            abspbias = mean(abs(PBIAS_old)), absPbias_sd = sd(abs(PBIAS_old)),abspbias_median = median(abs(PBIAS_old)),
            id_r2 = method[which.max(R2)],
            id_mae = method[which.min(MAE)],
            id_rmse = method[which.min(RMSE)],
            id_coe = method[which.max(COE_geo)],
            id_nnmse = method[which.min(NRMSE)],
            id_fac2 = method[which.max(FAC2_geo)],
            id_abspbias = method[which.min(abs(PBIAS_old))])

data.frame(sum5)

# reorder the output colors based on the names of the variable
label_breaks <- c('LRM', modelused)
label_breaks <- label_breaks[order(out_full_id)]
# reorder data 

sum2$order[sum2$method == 'LRM'] = 1
sum2$order[sum2$method == 'LinearScale'] = 2
sum2$order[sum2$method == 'gaussprLinear'] = 3
sum2$order[sum2$method == 'brnn'] = 4
sum2$order[sum2$method == 'svmRadialSigma'] = 5
sum2$order[sum2$method == 'rf'] = 6
sum2$order[sum2$method == 'gbm'] = 7
sum2 <- sum2[order(sum2$order),]
summary(sum2)
ylabels <- c(expression(~R^2),'RMSE (mm)','Basin-wide PBIAS (%)')
ycolnums <- c(12,8,11)
names(sum2)[ycolnums]
p1 <- list()
pbox = list()
p1[[1]] <-
  sum2 %>%
  ggplot()+
  geom_point(aes(x= as.factor(TargetDate), y = sum2[, ycolnums[1]], color = as.factor(order)), 
             alpha=1, size = 2, show.legend = F)+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  xlab(paste('Dates'))+
  ylab(ylabels[1])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )

pbox[[1]] <-
  sum2 %>%
  ggplot()+
  geom_boxplot(aes(x= order, y = sum2[, ycolnums[1]], fill = as.factor(order)), alpha=1, show.legend = F)+
  scale_fill_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  xlab(paste('Dates'))+
  ylab(ylabels[1])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )

p1[[2]] <-
  sum2 %>%
  ggplot()+
  geom_point(aes(x= as.factor(TargetDate), y = sum2[, ycolnums[2]]*1000, color = as.factor(order)), 
             alpha=1, size = 2, show.legend = F)+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  xlab(paste('Dates'))+
  ylab(ylabels[2])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
pbox[[2]] <-
  sum2 %>%
  ggplot()+
  geom_boxplot(aes(x= order, y = sum2[, ycolnums[2]]*1000, fill = as.factor(order)), alpha=1, show.legend = F)+
  scale_fill_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,50))+
  xlab(paste('Dates'))+
  ylab(ylabels[2])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
p1[[3]] <-
  sum2 %>%
  ggplot()+
  geom_point(aes(x= as.factor(TargetDate), y = sum2[, ycolnums[3]], color = as.factor(order)), 
             alpha=1, size = 2, show.legend = F)+
  geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  xlab(paste('Dates'))+
  ylab(ylabels[3])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
pbox[[3]] <-
  sum2 %>%
  ggplot()+
  geom_boxplot(aes(x= order, y = sum2[, ycolnums[3]], fill = as.factor(order)), alpha=1, show.legend = F)+
  geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  scale_fill_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,50))+
  xlab(paste('Dates'))+
  ylab(ylabels[3])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )

ggarrange(p1[[1]]+rremove("xlab"),
          pbox[[1]]+rremove("ylab")+rremove("xlab")+rremove("y.text"),
          p1[[2]]+rremove("xlab"),
          pbox[[2]]+rremove("ylab")+rremove("xlab")+rremove("y.text"),
          p1[[3]],
          pbox[[3]]+rremove("ylab")+rremove("y.text"),
          # p1[[5]]+rremove("ylab"),
          # align = 'hv',
          heights = c(4,4,4),
          widths = c(6,2),
          nrow = 3,ncol = 2)
outname <-  paste0(Path_plotout,'bc_6models_time_series_33days_600dpi_corrected.jpg')
ggsave(outname, width = 9, height=7, units='in',dpi = 600)

# plot legend
sum2 %>%
  ggplot()+
  geom_boxplot(aes(x= order, y = sum2[, ycolnums[3]], fill = as.factor(order)), alpha=1, show.legend = T)+
  geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  scale_fill_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,50))+
  xlab(paste('Dates'))+
  ylab(ylabels[3])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    # legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_blank(),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )

outname <-  paste0(Path_plotout,'legend2.jpg')
ggsave(outname, width = 6, height=4, units='in',dpi = 600)
# pbox[[3]] <-
sum2 %>%
  ggplot()+
  geom_point(aes(x= as.factor(TargetDate), y = sum2[, ycolnums[3]], color = as.factor(order)), 
             alpha=1, size = 2, show.legend = T)+
  geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  xlab(paste('Dates'))+
  ylab(ylabels[3])+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    # legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x =  element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black', angle = 90),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'legend1.jpg')
ggsave(outname, width = 6, height=4, units='in',dpi = 600)


## scatter of three metrics ------------------
pdata <- sum2
pdata <- merge(pdata, Evaluation_ASO_LRM[-1,], by = 'TargetDate', all=T)
# f <- list()
# f[[1]]<-
ylabs <- c(expression(paste(~R^2,'- LRM')),'RMSE (mm) - LRM','Basin-wide absolute PBIAS (%) - LRM')
xlabs <- c(expression(paste(~R^2,'- LRM-PP')),'RMSE (mm) - LRM-PP','Basin-wide absolute PBIAS (%) - LRM-PP')

ylabs <- c(expression(paste(~R^2,'- LRM')),'RMSE (mm) - LRM','Basin-wide absolute PBIAS (%) - LRM')
xlabs <- c(expression(paste(~R^2,'- LRM-PP')),'RMSE (mm) - LRM-PP','Basin-wide absolute PBIAS (%) - LRM-PP')

ylabs <- c(expression(paste(~R^2)),'RMSE (mm)','Basin-wide absolute PBIAS (%)')
xlabs <- c(expression(paste(~R^2)),'RMSE (mm)','Basin-wide absolute PBIAS (%)')

# summary ----
psum <- pdata[pdata$method.x != 'LRM',]
# improved percentage
sum(psum$R2.y > psum$R2.x)/nrow(psum)
# decreased percentage
sum(psum$R2.y < psum$R2.x)/nrow(psum)

# improved percentage
sum(psum$RMSE.y > psum$RMSE.x)/nrow(psum)
# decreased percentage
sum(psum$RMSE.y < psum$RMSE.x)/nrow(psum)


# improved percentage
sum(abs(psum$PBIAS_old.x) > abs(psum$PBIAS_old.y))/nrow(psum)
# decreased percentage
sum(abs(psum$PBIAS_old.x) < abs(psum$PBIAS_old.y))/nrow(psum)



pdata %>%
  arrange(R2.x) %>%
  mutate(method.x = factor(method.x, levels=in_tag)) %>%
  ggplot()+
  geom_point(aes(x= R2.x, y = R2.y, color = method.x), 
             alpha=0.8, size = 2, show.legend = F)+
  # geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  # geom_smooth(aes(x= R2.y, y = R2.x, color = method.x, group = method.x),se = F, method = 'lm', show.legend = F)+
  geom_abline(slope = 1,intercept = 0, color = 'black',linetype = 'dashed')+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  ylim(c(0,1))+
  xlim(c(0,1))+
  xlab(xlabs[1])+
  ylab(ylabs[1])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'scatter_33days_r2.jpg')
ggsave(outname, width = 4.5, height=4.5, units='in',dpi = 600)




# f[[2]]<-
pdata %>%
  arrange(R2.x) %>%
  mutate(method.x = factor(method.x, levels=in_tag)) %>%
  ggplot()+
  geom_point(aes(x= RMSE.x*1000, y = RMSE.y*1000, color = method.x), 
             alpha=0.8, size = 2, show.legend = F)+
  geom_abline(slope = 1,intercept = 0, color = 'black',linetype = 'dashed')+
  # geom_smooth(aes(x= RMSE.y*1000, y = RMSE.x*1000, color = method.x, group = method.x),se = F, method = 'lm', show.legend = F)+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  # xlim(c(0,1))+
  xlab(xlabs[2])+
  ylab(ylabs[2])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'scatter_33days_rmse.jpg')
ggsave(outname, width = 4.5, height=4.5, units='in',dpi = 600)


# f[[3]]<-
pdata %>%
  arrange(R2.x) %>%
  mutate(method.x = factor(method.x, levels=in_tag)) %>%
  ggplot()+
  geom_point(aes(x= abs(PBIAS_old.x), y = abs(PBIAS_old.y), color = method.x), 
             alpha=0.8, size = 2, show.legend = F)+
  geom_abline(slope = 1,intercept = 0, color = 'black',linetype = 'dashed')+
  # geom_boxplot(aes(x=))
  
  # geom_smooth(aes(x= abs(PBIAS_old.y), y = abs(PBIAS_old.x), color = method.x, group = method.x),se = F , method = 'lm', show.legend = F)+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  # xlim(c(0,1))+
  xlab(xlabs[3])+
  ylab(ylabs[3])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'scatter_33days_pbias.jpg')
ggsave(outname, width = 4.5, height=4.5, units='in',dpi = 600)

# ggarrange(f[[1]],f[[2]],f[[3]],
#           # p1[[5]]+rremove("ylab"),
#           # align = 'hv',
#           heights = c(4,4,4),
#           widths = c(5),
#           nrow = 1,ncol = 3)
# outname <-  paste0(Path_plotout,'scatter_33days.jpg')
# ggsave(outname, width = 12, height=5, units='in',dpi = 600)


# summarize table --------------
lrm_date_40 <- read.csv('D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation/LRM_date_th40_v2.txt')
sum_table <- sum2[sum2$TargetDate %in% lrm_date_40$x,] # the estimates are very close to the values in LRM chapter2 - 20210614
table_sum <- 
  sum_table %>%
  group_by(method) %>%
  summarise(r2 = mean(R2), r2_sd = sd(R2),r2_median = median(R2),
            mae = mean(MAE)*1000, mae_sd = sd(MAE)*1000,
            rmse = mean(RMSE)*1000, rmse_sd = sd(RMSE)*1000, # mm
            coe = mean(COE_geo), coe_sd = sd(COE_geo),
            nnmse = mean(NRMSE), nrmse_sd = sd(NRMSE),#%
            fac2 = mean(FAC2_geo)*100, fac2_sd = sd(FAC2_geo)*100, #%,
            pbias = mean(PBIAS_old), pbias_sd = sd(PBIAS_old),
            abspbias = mean(abs(PBIAS_old)), absPbias_sd = sd(abs(PBIAS_old)))
table_sum <- 
  sum2 %>%
  group_by(method) %>%
  summarise(r2 = mean(R2), r2_sd = sd(R2),r2_median = median(R2),
            mae = mean(MAE)*1000, mae_sd = sd(MAE)*1000,
            rmse = mean(RMSE)*1000, rmse_sd = sd(RMSE)*1000, # mm
            coe = mean(COE_geo), coe_sd = sd(COE_geo),
            nnmse = mean(NRMSE), nrmse_sd = sd(NRMSE),#%
            fac2 = mean(FAC2_geo)*100, fac2_sd = sd(FAC2_geo)*100, #%,
            pbias = mean(PBIAS_old), pbias_sd = sd(PBIAS_old),
            abspbias = mean(abs(PBIAS_old)), absPbias_sd = sd(abs(PBIAS_old)))


write.csv(table_sum, paste0(Path_plotout,'all_method_summary.csv'), row.names = F)

# t.test----------------------
in_tag <- c('LRM','LinearScale','gaussprLinear','brnn','svmRadialSigma','rf','gbm')
# for R2, all significantly better *** p-value <- 0.001
t.test(sum2$R2[sum2$method=='LRM'],sum2$R2[sum2$method=='gaussprLinear'])
t.test(sum2$R2[sum2$method=='LRM'],sum2$R2[sum2$method=='rf'])
t.test(sum2$R2[sum2$method=='LRM'],sum2$R2[sum2$method=='LinearScale'])
t.test(sum2$R2[sum2$method=='LRM'],sum2$R2[sum2$method=='brnn'])
t.test(sum2$R2[sum2$method=='LRM'],sum2$R2[sum2$method=='svmRadialSigma'])
t.test(sum2$R2[sum2$method=='LRM'],sum2$R2[sum2$method=='gbm'])

# P < 0.05 *
# P < 0.01 **
# P < 0.001 ***
# RMSE 
# p-value = 0.1991, 0.05223, 0.09051,  0.1319, 0.05741, 0.07024, all not significant
for(i in 1:length(in_tag)){
  print( t.test(sum_table$RMSE[sum2$method=='LRM'],sum_table$RMSE[sum2$method==in_tag[i]]) )
}
#all not significant
for(i in 1:length(in_tag)){
  print( t.test(sum2$MAE[sum2$method=='LRM'],sum2$MAE[sum2$method==in_tag[i]]) )
}
#all not significant
for(i in 1:length(in_tag)){
  print( t.test(sum2$PBIAS_old[sum2$method=='LRM'],sum2$PBIAS_old[sum2$method==in_tag[i]]) )
}

# all significant,***, except LS, **
for(i in 1:length(in_tag)){
  print( t.test(sum2$COE_geo[sum2$method=='LRM'],sum2$COE_geo[sum2$method==in_tag[i]]) )
}
# all significant,***, except LS, **
for(i in 1:length(in_tag)){
  print( t.test(sum2$FAC2_geo[sum2$method=='LRM'],sum2$FAC2_geo[sum2$method==in_tag[i]]) )
}



#################################### plot LRM with one best model #########################################
Evaluation_Station <- read.csv(paste0(path,'20210529_dissertation_TU_station_evaluation.txt'))
modelused <- c('rf','gbm','brnn','svmRadialSigma','gaussprLinear','LinearScale')
Evaluation_Station <- Evaluation_Station[Evaluation_Station$method %in% modelused,]
summary(Evaluation_Station)

# select the method with minimum rmse compared with station data 
Evaluation_one <- Evaluation_Station %>%
  group_by(TargetDate) %>%
  summarise(HistDate = HistDate[which.min(rmse)], method = method[which.min(rmse)], rmse = min(rmse))

Evaluation_one <- Evaluation_one[Evaluation_one$TargetDate %in% unique(Evaluation_ASO_LRM_overlap$TargetDate),]

method_tag <- paste0(Evaluation_one$TargetDate, Evaluation_one$HistDate, Evaluation_one$method)
sum2$tag <- paste0(sum2$TargetDate,sum2$HistDate,sum2$method)

fsum <- sum2[sum2$method %in% 'rf' | sum2$method == 'LRM',]

dim(fsum) # 66 rows, 33 LRM_pp, 33 LRM
summary(fsum)
fsum <- as.data.frame(fsum)
fsum$label[fsum$method == 'LRM'] = 'LRM'

fsum1 <- fsum %>%
  group_by(label) %>%
  summarise(r2 = mean(R2), r2_sd = sd(R2),r2_median = median(R2),
            mae = mean(MAE)*1000, mae_sd = sd(MAE)*1000,
            rmse = mean(RMSE)*1000, rmse_sd = sd(RMSE)*1000, rmse_median = median(RMSE)*1000,# 
            coe = mean(COE_geo), coe_sd = sd(COE_geo),
            nnmse = mean(NRMSE), nrmse_sd = sd(NRMSE),#%
            fac2 = mean(FAC2_geo)*100, fac2_sd = sd(FAC2_geo)*100, #%,
            pbias = mean(PBIAS_old), pbias_sd = sd(PBIAS_old),
            abspbias = mean(abs(PBIAS_old)), absPbias_sd = sd(abs(PBIAS_old)),abspbias_median = median(abs(PBIAS_old)))
fsum2<-fsum %>%
  group_by(method) %>%
  summarise(num = sum(!is.na(R2)),
            r2 = mean(R2), r2_sd = sd(R2),r2_median = median(R2),
            mae = mean(MAE)*1000, mae_sd = sd(MAE)*1000,
            rmse = mean(RMSE)*1000, rmse_sd = sd(RMSE)*1000, # mm
            coe = mean(COE_geo), coe_sd = sd(COE_geo),
            nnmse = mean(NRMSE), nrmse_sd = sd(NRMSE),#%
            fac2 = mean(FAC2_geo)*100, fac2_sd = sd(FAC2_geo)*100, #%,
            pbias = mean(PBIAS_old), pbias_sd = sd(PBIAS_old),
            abspbias = mean(abs(PBIAS_old)), absPbias_sd = sd(abs(PBIAS_old)))

# finel model selected 
write.csv(fsum1, paste0(Path_plotout,'final_pp_summary.csv'), row.names = F)
write.csv(fsum2, paste0(Path_plotout,'final_pp_summary_method.csv'), row.names = F)

fsum <- data.frame(fsum)
fsum$order2[!is.na(fsum$label)] = 2
fsum$order2[is.na(fsum$label)] = 1
# out_id<-c('LRM','LS','GPR','BRNN','SVM','RF','GBM') # red, orange, light green, dark green, purple, light blue, dark blue.
# out_colors <- c('#e0001e', '#efa933','#99c639',"#9c882f",'#ae7cb2','#4ac0ed','#4554a0')
# 
if(T){
  p2 <- list()
  pbox2 <- list()
  p2[[1]] <-
    fsum %>%
    ggplot()+
    geom_point(aes(x= as.factor(TargetDate), y = fsum[, ycolnums[1]], color = as.factor(order2),shape = as.factor(order2)), 
               alpha=1, size = 2, show.legend = F)+
    # geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
    scale_color_manual(values=c('#e0001e','#5B84B1FF'), labels=c('1, LRM_bias_corrected'))+
    # ylim(c(0,1))+
    xlab(paste('Dates'))+
    ylab(ylabels[1])+
    theme_bw()+
    theme(
      legend.text = element_text(size=legend_size+5),
      legend.title = element_blank(),
      legend.position = 'top',
      legend.key = element_rect(colour = NA, fill = NA),
      axis.title.x = element_blank(),
      axis.title.y = element_text(size=axis_y_size, color = 'black'),
      axis.text.x = element_blank(),
      axis.text.y = element_text(size = axis_laby_size, color = 'black'),
      # panel.background = element_blank(),
      # panel.border = element_blank(),
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # Change axis line
      axis.line = element_line(colour = "black")
    )
  pbox2[[1]] <-
    fsum %>%
    ggplot()+
    geom_boxplot(aes(x= order2, y = fsum[, ycolnums[1]], fill = as.factor(order2)), alpha=1, show.legend = F)+
    scale_fill_manual(values=c('#e0001e','#5B84B1FF'), labels=c('LRM, LRM_bias_corrected'))+
    # ylim(c(0,50))+
    xlab(paste('Data'))+
    ylab(ylabels[1])+
    theme_bw()+
    theme(
      legend.text = element_text(size=legend_size+5),
      legend.title = element_blank(),
      legend.position = 'top',
      legend.key = element_rect(colour = NA, fill = NA),
      axis.title.x = element_blank(),
      axis.title.y = element_text(size=axis_y_size, color = 'black'),
      axis.text.x = element_blank(),
      axis.text.y = element_text(size = axis_laby_size, color = 'black'),
      # panel.background = element_blank(),
      # panel.border = element_blank(),
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # Change axis line
      axis.line = element_line(colour = "black")
    )
  p2[[2]] <-
    fsum %>%
    ggplot()+ # transform unit from m to cm
    geom_point(aes(x= as.factor(TargetDate), y = fsum[, ycolnums[2]]*1000, color = as.factor(order2),shape = as.factor(order2)), 
               alpha=1, size = 2, show.legend = F)+
    # geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
    scale_color_manual(values=c('#e0001e','#5B84B1FF'), labels=c('1, LRM_bias_corrected'))+
    # ylim(c(0,1))+
    xlab(paste('Dates'))+
    ylab(ylabels[2])+
    theme_bw()+
    theme(
      legend.text = element_text(size=legend_size+5),
      legend.title = element_blank(),
      legend.position = 'top',
      legend.key = element_rect(colour = NA, fill = NA),
      axis.title.x = element_blank(),
      axis.title.y = element_text(size=axis_y_size, color = 'black'),
      axis.text.x = element_blank(),
      axis.text.y = element_text(size = axis_laby_size, color = 'black'),
      # panel.background = element_blank(),
      # panel.border = element_blank(),
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # Change axis line
      axis.line = element_line(colour = "black")
    )
  pbox2[[2]] <-
    fsum %>%
    ggplot()+ # transform unit from m to cm
    geom_boxplot(aes(x= order2, y = fsum[, ycolnums[2]]*1000, fill = as.factor(order2)), alpha=1, show.legend = F)+
    scale_fill_manual(values=c('#e0001e','#5B84B1FF'), labels=c('LRM, LRM_bias_corrected'))+
    # ylim(c(0,50))+
    xlab(paste('Data'))+
    ylab(ylabels[2])+
    theme_bw()+
    theme(
      legend.text = element_text(size=legend_size+5),
      legend.title = element_blank(),
      legend.position = 'top',
      legend.key = element_rect(colour = NA, fill = NA),
      axis.title.x = element_blank(),
      axis.title.y = element_text(size=axis_y_size, color = 'black'),
      axis.text.x = element_blank(),
      axis.text.y = element_text(size = axis_laby_size, color = 'black'),
      # panel.background = element_blank(),
      # panel.border = element_blank(),
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # # Change axis line
      axis.line = element_line(colour = "black")
    )
  
  p2[[3]] <-
    fsum %>%
    ggplot()+
    geom_point(aes(x= as.factor(TargetDate), y = fsum[, ycolnums[3]], color = as.factor(order2),shape = as.factor(order2)), 
               alpha=1, size = 2, show.legend = F)+
    geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
    scale_color_manual(values=c('#e0001e','#5B84B1FF'), labels=c('1, LRM_bias_corrected'))+
    # ylim(c(0,1))+
    xlab(paste('Dates'))+
    ylab(ylabels[3])+
    theme_bw()+
    theme(
      legend.text = element_text(size=legend_size+5),
      legend.title = element_blank(),
      legend.position = 'top',
      legend.key = element_rect(colour = NA, fill = NA),
      axis.title.x = element_blank(),
      axis.title.y = element_text(size=axis_y_size, color = 'black'),
      axis.text.x = element_blank(),
      axis.text.y = element_text(size = axis_laby_size, color = 'black'),
      # panel.background = element_blank(),
      # panel.border = element_blank(),
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # Change axis line
      axis.line = element_line(colour = "black")
    )
  pbox2[[3]] <-
    fsum %>%
    ggplot()+
    geom_boxplot(aes(x= order2, y = fsum[, ycolnums[3]], fill = as.factor(order2)), alpha=1, show.legend = F)+
    geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
    scale_fill_manual(values=c('#e0001e','#5B84B1FF'), labels=c('LRM, LRM_bias_corrected'))+
    # ylim(c(0,50))+
    xlab(paste('Data'))+
    ylab(ylabels[3])+
    theme_bw()+
    theme(
      legend.text = element_text(size=legend_size+5),
      legend.title = element_blank(),
      legend.position = 'top',
      legend.key = element_rect(colour = NA, fill = NA),
      axis.title.x = element_blank(),
      axis.title.y = element_text(size=axis_y_size, color = 'black'),
      axis.text.x = element_blank(),
      axis.text.y = element_text(size = axis_laby_size, color = 'black'),
      # panel.background = element_blank(),
      # panel.border = element_blank(),
      # panel.grid.major = element_blank(),
      # panel.grid.minor = element_blank(),
      # Change axis line
      axis.line = element_line(colour = "black")
    )
}

#save final 
ggarrange(p2[[1]]+rremove("xlab"),
          pbox2[[1]]+rremove("ylab")+rremove("xlab")+rremove("y.text"),
          p2[[2]]+rremove("xlab"),
          pbox2[[2]]+rremove("ylab")+rremove("xlab")+rremove("y.text"),
          p2[[3]],
          pbox2[[3]]+rremove("ylab")+rremove("y.text"),
          # p1[[5]]+rremove("ylab"),
          # align = 'hv',
          heights = c(4,4,4),
          widths = c(6,2),
          nrow = 3,ncol = 2)
outname <-  paste0(Path_plotout,'bc_LRM_time_series_33days_600dpi_corrected_rf.jpg')
ggsave(outname, width = 9, height=7, units='in',dpi = 600)





################### create legend ###################
p2[[3]] <-
  fsum %>%
  ggplot()+
  geom_point(aes(x= as.factor(TargetDate), y = fsum[, ycolnums[3]], color = as.factor(order2),shape = as.factor(order2)), 
             alpha=1, size = 2, show.legend = T)+
  geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  scale_color_manual(values=c('#e0001e','#5B84B1FF'), labels=c('LRM','LRM_PP'))+
  scale_shape_manual(values=c(16,17), labels=c('LRM','LRM_PP'))+
  # ylim(c(0,1))+
  xlab(paste('Dates'))+
  ylab(ylabels[3])+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = 'top',
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size-4, color = 'black', angle = 90),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    panel.background = element_blank(),
    panel.border = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
ggarrange(p2[[1]]+rremove("xlab"),
          pbox2[[1]]+rremove("ylab")+rremove("xlab"),
          p2[[2]]+rremove("xlab"),
          pbox2[[2]]+rremove("ylab")+rremove("xlab"),
          p2[[3]],
          pbox2[[3]]+rremove("ylab"),
          # p1[[5]]+rremove("ylab"),
          align = 'hv',
          heights = c(4,4,6),
          widths = c(4,2),
          nrow = 3,ncol = 2)
outname <-  paste0(Path_plotout,'/bc_LRM_time_series_28days_600dpi_lengend.jpg')
ggsave(outname, width = 6, height=6, units='in',dpi = 600)

sum3 <- fsum %>%
  group_by(label, method) %>%
  summarise(r2 = mean(R2), rmse = mean(RMSE), pbias = mean(PBIAS),pbiasabs = mean(abs(PBIAS)), r2_median = median(R2), rmse_median = median(RMSE), 
            pbias_median = median(PBIAS), mae = mean(MAE), mae_median = median(MAE))


sum4 <- fsum[fsum$method != 'LRM',] %>%
  group_by(TargetDate) %>%
  summarise(r2 = mean(R2), rmse = mean(RMSE), pbias = mean(PBIAS),pbiasabs = mean(abs(PBIAS)), r2_median = median(R2), rmse_median = median(RMSE), 
            pbias_median = median(PBIAS), mae = mean(MAE), mae_median = median(MAE))


# scatter plot with one file model
fpdata <- merge(fsum,Evaluation_ASO_LRM_overlap, by='TargetDate',all=T)
fsum <- data.frame(fsum)
fpdata <- rbind(cbind.data.frame(metric = fsum$R2[!fsum$method == 'LRM'], label = 'R2', ID = 'LRM+RF', LRM = Evaluation_ASO_LRM_overlap$R2),
                cbind.data.frame(metric = fsum$PBIAS_old[!fsum$method == 'LRM'], label = 'PBIAS', ID = 'LRM+RF', LRM= Evaluation_ASO_LRM_overlap$PBIAS_old),
                cbind.data.frame(metric = fsum$RMSE[!fsum$method == 'LRM'], label = 'RMSE', ID = 'LRM+RF',LRM = Evaluation_ASO_LRM_overlap$RMSE),
                cbind.data.frame(metric = Evaluation_ASO_LRM_overlap$R2, label = 'R2', ID = 'LRM', LRM = Evaluation_ASO_LRM_overlap$R2),
                cbind.data.frame(metric = Evaluation_ASO_LRM_overlap$PBIAS_old, label = 'PBIAS', ID = 'LRM', LRM = Evaluation_ASO_LRM_overlap$PBIAS_old),
                cbind.data.frame(metric = Evaluation_ASO_LRM_overlap$RMSE, label = 'RMSE', ID = 'LRM', LRM = Evaluation_ASO_LRM_overlap$RMSE))
dim(fpdata)


out_colors <- c('#e0001e','#5B84B1FF')
out_full_id=c('LRM', 'LRM+RF')
ylabs <- c(expression(paste(~R^2,'- LRM')),'RMSE (mm) - LRM','Basin-wide absolute PBIAS (%) - LRM')
xlabs <- c(expression(paste(~R^2,'- LRM-PP')),'RMSE (mm) - LRM-PP','Basin-wide absolute PBIAS (%) - LRM-PP')

ylabs <- c(expression(paste(~R^2)),'RMSE (mm)','Basin-wide absolute PBIAS (%)')
xlabs <- c(expression(paste(~R^2)),'RMSE (mm)','Basin-wide absolute PBIAS (%)')

fpdata$ID[fpdata$method.x == 'LRM'] <- 'LRM'
fpdata$ID[!fpdata$method.x == 'LRM'] <- 'LRM+RF'
# 
fpdata$grp[fpdata$R2.x > fpdata$R2.y] <- 1
fpdata$grp[fpdata$R2.x < fpdata$R2.y] <- 2

ggplot(new_data, aes(X, Y, group = grp)) +
  geom_point() + geom_line()

PairNumber <- matrix(data = NA, nrow = 1, ncol =66)
for(i in 1:33){
  PairNumber[2*i] <- i
}
for(i in 1:33){
  PairNumber[2*i-1] <- i
}
fpdata$PairNumber <- as.numeric(PairNumber)

fpdata %>%
  # arrange(R2.x) %>%
  # mutate(R2.x = factor(label.x, levels=out_full_id)) %>%
  ggplot(aes(x= R2.x, y = R2.y, color = ID))+
  geom_point(alpha=1, size = 2, show.legend = T)+
  geom_line(aes(group = PairNumber), size = 0.5, show.legend = F) +
  # geom_line(aes(x= R2.y, y = R2.x,  group = ID), 
  #            alpha=1, size = 2, show.legend = T)
  # geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  # geom_smooth(aes(x= R2.x, y = R2.y, color = ID, group = ID),se = F, method = 'lm', show.legend = T)+
  geom_abline(slope = 1,intercept = 0, color = 'black',linetype = 'dashed')+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  ylim(c(0,1))+
  xlim(c(0,1))+
  xlab(xlabs[1])+
  ylab(ylabs[1])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = c(0.2,0.85),
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'scatter_33days_r2_final+rf.jpg')
ggsave(outname, width = 4.5, height=4.5, units='in',dpi = 600)

a<-fpdata[fpdata$R2.x < fpdata$R2.y, ]
write.csv(a,paste0(Path_plotout,'rf_r2_lower_summary.csv'), row.names = F)

# f[[2]]<-
fpdata %>%
  # arrange(R2.x) %>%
  # mutate(R2.x = factor(label.x, levels=out_full_id)) %>%
  ggplot(aes(x= RMSE.x*1000, y = RMSE.y*1000, color = ID))+
  geom_point(alpha=1, size = 2, show.legend = T)+
  geom_line(aes(group = PairNumber), size = 0.5, show.legend = F) +
  # geom_line(aes(x= R2.y, y = R2.x,  group = ID), 
  #            alpha=1, size = 2, show.legend = T)
  # geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  # geom_smooth(aes(x= R2.x, y = R2.y, color = ID, group = ID),se = F, method = 'lm', show.legend = T)+
  geom_abline(slope = 1,intercept = 0, color = 'black',linetype = 'dashed')+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  # xlim(c(0,1))+
  xlab(xlabs[2])+
  ylab(ylabs[2])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = c(0.2,0.85),
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'scatter_33days_rmse_final+rf.jpg')
ggsave(outname, width = 4.5, height=4.5, units='in',dpi = 600)

fpdata$diff <- (fpdata$RMSE.x-fpdata$RMSE.y)*1000
print(fpdata[fpdata$RMSE.x > fpdata$RMSE.y, ])

a<-fpdata[fpdata$RMSE.x > fpdata$RMSE.y, ]
write.csv(a,paste0(Path_plotout,'rf_rmse_lower_summary.csv'), row.names = F)



# f[[3]]<-
fpdata %>%
  # arrange(R2.x) %>%
  # mutate(R2.x = factor(label.x, levels=out_full_id)) %>%
  ggplot(aes(x= abs(PBIAS_old.x), y = abs(PBIAS_old.y), color = ID))+
  geom_point(alpha=1, size = 2, show.legend = T)+
  geom_line(aes(group = PairNumber), size = 0.5, show.legend = F) +
  # geom_line(aes(x= R2.y, y = R2.x,  group = ID), 
  #            alpha=1, size = 2, show.legend = T)
  # geom_hline(yintercept = 0, color = 'black',linetype = 'dashed')+
  # geom_smooth(aes(x= R2.x, y = R2.y, color = ID, group = ID),se = F, method = 'lm', show.legend = T)+
  geom_abline(slope = 1,intercept = 0, color = 'black',linetype = 'dashed')+
  scale_color_manual(values=out_colors, labels=out_full_id)+
  # ylim(c(0,1))+
  # xlim(c(0,1))+
  xlab(xlabs[3])+
  ylab(ylabs[3])+
  theme_bw()+
  theme(
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = c(0.2,0.85),
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    # panel.background = element_blank(),
    # panel.border = element_blank(),
    # panel.grid.major = element_blank(),
    # panel.grid.minor = element_blank(),
    # Change axis line
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'scatter_33days_PBIAS_final+rf.jpg')
ggsave(outname, width = 4.5, height=4.5, units='in',dpi = 600)



fpdata$diff_pbias <- abs(fpdata$PBIAS_old.x)-abs(fpdata$PBIAS_old.y)
fpdata <- fpdata[order(-fpdata$diff_pbias),]
print(fpdata[fpdata$diff_pbias>0,])
a <- fpdata[fpdata$diff_pbias>0,]
write.csv(a,paste0(Path_plotout,'pbias_higher.csv'))



# summary final model --------
fpsum <- fpdata[fpdata$method.x != 'LRM',]
sum(abs(fpsum$PBIAS_old.x)<abs(fpsum$PBIAS_old.y))
sum(abs(fpsum$R2.x)>abs(fpsum$R2.y))
sum(abs(fpsum$RMSE.x)<abs(fpsum$RMSE.y))

