
# summary of the model performance over three land covers 

out_id<-c('LRM','LS','GPR','BRNN','SVM','RF','GBM') # red, orange, light green, dark green, purple, light blue, dark blue.
out_colors <- c('#e0001e', '#efa933','#99c639',"#9c882f",'#ae7cb2','#4ac0ed','#4554a0')
in_tag <- c('LRM','LinearScale','gaussprLinear','brnn','svmRadialSigma','rf','gbm')
############################### plot all six models #########################

# model used rf, gbm, svm, brnn, gaussprliner, linear scale
# rf and bgm are tree related, brnn is nueral newtwork, svm, commonly used in classification and regression, 
#gaussprliner and liner scale are two simple linear model/
modelused <- c('rf','gbm','brnn','svmRadialSigma','gaussprLinear','LinearScale')


if(!exists('path_ls')){path_ls <- list()}
path_ls$stat_files <- 'D:/GoogleDrive/Research/P4_biascorrection/stat/LOO/dissertation/'

ASO_eva_LRM <- read.csv(paste0(path_ls$stat_files, '20210529_dissertation_TU_ASO_evaluation_LRM_three_land.txt'))
ASO_eva_PP <- read.csv(paste0(path_ls$stat_files, '20210529_dissertation_TU_ASO_evaluation_final_method_three_land_rf.txt'))
ASO_eva_PP_all <- read.csv(paste0(path_ls$stat_files, '20210529_dissertation_TU_ASO_evaluation_all_methods_three_land.txt'))

# remove 20130403
ASO_eva_LRM <- ASO_eva_LRM[ASO_eva_LRM$TargetDate != '20130403',]
# remove other methods
# ASO_eva_PP_all <- ASO_eva_PP_all[ASO_eva_PP_all$method %in% modelused,]
ASO_eva_PP_all <- ASO_eva_PP_all[ASO_eva_PP_all$method == 'rf',]

#for three land cover, final v.s. LRM------


landlist <- c('Forest','Alpine','Other')
lc_data <- data.frame()
for(i in 1:3){
  ASO_eva_LRM_LC = ASO_eva_LRM[ASO_eva_LRM$land == landlist[i],]
  ASO_eva_PP_all_LC = ASO_eva_PP_all[ASO_eva_PP_all$land == landlist[i],]
  ASO_eva_PP_LC = ASO_eva_PP[ASO_eva_PP$land == landlist[i],]
  
  lc_data <- rbind(lc_data,
                   cbind.data.frame(date = ASO_eva_LRM_LC$TargetDate, ID = 'LRM',method = 'LRM', R2 = ASO_eva_LRM_LC$R2, MAE = ASO_eva_LRM_LC$MAE, 
                                    RMSE = ASO_eva_LRM_LC$RMSE, COE = ASO_eva_LRM_LC$COE_geo, FAC2 = ASO_eva_LRM_LC$FAC2_geo,
                                    NRMSE = ASO_eva_LRM_LC$NRMSE, PBIAS = ASO_eva_LRM_LC$PBIAS_old, Land = landlist[i]),
                   
                   cbind.data.frame(date = ASO_eva_PP_LC$TargetDate, ID = 'LRM+RF', method = 'LRM+RF',R2 = ASO_eva_PP_LC$R2, MAE = ASO_eva_PP_LC$MAE, 
                                    RMSE = ASO_eva_PP_LC$RMSE,COE = ASO_eva_PP_LC$COE_geo, FAC2 = ASO_eva_PP_LC$FAC2_geo,
                                    NRMSE = ASO_eva_PP_LC$NRMSE, PBIAS = ASO_eva_PP_LC$PBIAS_old,Land = landlist[i]),
                   
                   cbind.data.frame(date = ASO_eva_PP_all_LC$TargetDate, ID = 'LRM_PP-all', method = ASO_eva_PP_all_LC$method,
                                    R2 = ASO_eva_PP_all_LC$R2, MAE = ASO_eva_PP_all_LC$MAE, 
                                    RMSE = ASO_eva_PP_all_LC$RMSE,COE = ASO_eva_PP_all_LC$COE_geo, FAC2 = ASO_eva_PP_all_LC$FAC2_geo,
                                    NRMSE = ASO_eva_PP_all_LC$NRMSE, PBIAS = ASO_eva_PP_all_LC$PBIAS_old,Land = landlist[i]))
}


# boxplot of improvements
out_colors <- c('#e0001e','#5B84B1FF')
out_full_id=c('LRM', 'LRM+RF')
dfalpha <- 0.1
dfsize <- 250
axis_x_size <- 13
axis_y_size <- 13
axis_labx_size <- 12
axis_laby_size <- 12
legend_size <- 4.2

Path_plotout <- 'D:/GoogleDrive/Research/P4_biascorrection/figures/dissertation/f2_boxplot_all_methods/'

plc <- lc_data[lc_data$ID %in% c('LRM','LRM+RF'),]
print(plc[is.na(plc$R2),])
# fill 0 to the NA for LRM, 20150409, Alpine
plc$R2[plc$date == 20150409 & plc$Land == 'Alpine' & plc$method == 'LRM'] = 0

ylabs <- c(expression(paste(~R^2)),'RMSE (mm)','Basin-wide absolute PBIAS (%)')
# xlabs <- c(expression(paste(~R^2)),'RMSE (mm)','Basin-wide absolute PBIAS (%)')

plc_sum <-
  plc %>%
  group_by(method, Land) %>%
  summarise(R21 = mean(R2),
            MAE1 = mean(MAE),
            RMSE1 = mean(RMSE),
            COE1 = mean(COE),
            FAC21 = mean(FAC2),
            NRMSE1 = mean(NRMSE),
            PBIAS1 = mean(PBIAS),
            R22 = median(R2),
            MAE2 = median(MAE),
            RMSE2 = median(RMSE),
            COE2 = median(COE),
            FAC22 = median(FAC2),
            NRMSE2 = median(NRMSE),
            PBIAS2 = median(PBIAS),
            R2sd = sd(R2),
            MAEsd = sd(MAE),
            RMSEsd = sd(RMSE),
            COEsd = sd(COE),
            FAC2sd = sd(FAC2),
            NRMSEsd = sd(NRMSE),
            PBIASsd = sd(PBIAS))


write.csv(plc_sum,paste0(Path_plotout,'evaluation_three_landcover_rf.csv'), row.names = F)

means <-
  plc %>%
  group_by(method, Land) %>%
  summarise(R2 = mean(R2))

medians <- 
  plc %>%
  group_by(method, Land) %>%
  summarise(R2 = median(R2))


ggplot(plc,aes(y = R2, x = method, fill = method)) +
  geom_boxplot(show.legend = F)+
  facet_wrap(~Land)+
  scale_fill_manual(values=out_colors, labels=out_full_id)+
  stat_summary(fun=mean, geom="point", shape = 18, color = 'gray', show.legend = F, size = 5) +
  # geom_text(data = means, aes(label = format(round(R2,2), nsmall = 2), y = R2 + 0.03), color = 'yellow')+
  # geom_text(data = medians, aes(label = format(round(R2,2), nsmall = 2), y = R2 + 0.03))+
  # ylim(c(0,1))+
  # xlim(c(0,1))+
  xlab('')+
  ylab(ylabs[1])+
  theme_bw()+
  theme(
    strip.background = element_rect(fill="white"),
    strip.text = element_text(size = legend_size+10),
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = c(0.2,0.85),
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'scatter_33days_r2_final_three_landcover_rf.jpg')
ggsave(outname, width = 5, height=5, units='in',dpi = 600)

plc$RMSE <- plc$RMSE * 1000

means <-
  plc %>%
  group_by(method, Land) %>%
  summarise(RMSE = mean(RMSE))

medians <- 
  plc %>%
  group_by(method, Land) %>%
  summarise(RMSE = median(RMSE))


ggplot(plc,aes(y = RMSE, x = method, fill = method)) +
  geom_boxplot(show.legend = F)+
  facet_wrap(~Land)+
  scale_fill_manual(values=out_colors, labels=out_full_id)+
  stat_summary(fun=mean, geom="point", shape = 18, color = 'gray', show.legend = F, size = 5) +
  # geom_text(data = means, aes(label = format(round(RMSE), nsmall = 0), y = RMSE + 20), color = 'yellow')+
  # geom_text(data = medians, aes(label = format(round(RMSE), nsmall = 0), y = RMSE - 12))+
  ylim(c(0,500))+
  # xlim(c(0,1))+
  xlab('')+
  ylab(ylabs[2])+
  theme_bw()+
  theme(
    strip.background = element_rect(fill="white"),
    strip.text = element_text(size = legend_size+10),
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = c(0.2,0.85),
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    axis.line = element_line(colour = "black")
  )
outname <-  paste0(Path_plotout,'scatter_33days_RMSE_final_landcover_rf.jpg')
ggsave(outname, width = 4.5, height=4.5, units='in',dpi = 600)

ggplot(plc,aes(y = abs(PBIAS), x = method, fill = method)) +
  geom_boxplot(show.legend = F)+
  facet_wrap(~Land)+
  scale_fill_manual(values=out_colors, labels=out_full_id)+
  stat_summary(fun=mean, geom="point", shape = 18, color = 'gray', show.legend = F, size = 5) +
  # geom_text(data = means, aes(label = format(round(RMSE), nsmall = 0), y = RMSE + 20), color = 'yellow')+
  # geom_text(data = medians, aes(label = format(round(RMSE), nsmall = 0), y = RMSE - 12))+
  ylim(c(0,100))+
  # xlim(c(0,1))+
  xlab('')+
  ylab(ylabs[3])+
  theme_bw()+
  theme(
    strip.background = element_rect(fill="white"),
    strip.text = element_text(size = legend_size+10),
    legend.text = element_text(size=legend_size+5),
    legend.title = element_blank(),
    legend.position = c(0.2,0.85),
    legend.key = element_rect(colour = NA, fill = NA),
    axis.title.x = element_text(size=axis_x_size, color = 'black'),
    axis.title.y = element_text(size=axis_y_size, color = 'black'),
    axis.text.x = element_text(size = axis_labx_size, color = 'black'),
    axis.text.y = element_text(size = axis_laby_size, color = 'black'),
    axis.line = element_line(colour = "black")
  )


outname <-  paste0(Path_plotout,'scatter_33days_absPBIAS_final_landcover_rf.jpg')
ggsave(outname, width = 4.5, height=4.5, units='in',dpi = 600)


