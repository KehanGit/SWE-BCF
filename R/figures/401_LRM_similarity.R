# plot RMSE and R2 to show the similarity of SWE between year to year estimates

# load all related libraries and functions
suppressPackageStartupMessages(source('E:/GoogleDrive/GitHub/R/p4_swe_post_processing/lib/lib_project_post_processing_files_paths_settings.R'))
fn <- list.files(path_ls$output_hist_stat,'.txt', full.names = T)
fnname <- list.files(path_ls$output_hist_stat,'.txt', full.names = F)

# controls if(nrow(df)>20 & sum(df$sim)>0 & abs(NObsZero-NSimZero)<(0.20*NObs)){
all_data <- data.frame()
for(i in 1:length(fn)){
  data <- read.csv(fn[i])
  data <- data[data$hisday < data$Today,]
  all_data <- rbind(all_data, data)
}

all_data$Date <- as.Date(as.character(all_data$Today),'%Y%m%d')
print(length(unique(all_data$Date))) # 33 days

temp <-
  all_data %>%
  group_by(Today) %>%
  summarise(max = max(r2))

all_data <- merge(all_data, temp, by = 'Today', all = T)

ggplot(all_data) +
  geom_boxplot(aes(x = reorder(as.factor(Date), r2, FUN = median), y = r2,group = Date))+
  geom_point(aes(x = reorder(as.factor(Date), r2, FUN = median), y = max,group = Date), shape = 18, color = 'red')+
  # coord_polar()+
  guides(fill=guide_legend(title="Dataset"))+
  # scale_fill_manual(values=colors, labels=ProdID_out)+
  # scale_y_continuous(name="Residual (%)", limits=c(-30, 30), breaks = c(-30,-15,0,15,30))+
  xlab("")+
  ylab(expression(R^2))+
  theme_bw()+
  theme(legend.text = element_text(size=legend_size+2, color = 'black'),
        legend.title = element_text(size = legend_size+4),
        legend.position = c(0.8,0.30),
        strip.background = element_blank(),
        strip.text = element_text(color = 'black', size = axis_labx_size+3),
        axis.title.x =element_text(size = axis_x_size+3),
        axis.title.y = element_text(size=axis_y_size+3),
        axis.text.x = element_text(size = axis_labx_size+1, angle = 90, vjust = 0.5, color = 'black'),
        axis.text.y = element_text(size = axis_laby_size+2, color = 'black'),
        panel.background = element_blank(),
        panel.border = element_rect(linetype = "solid", fill = NA),
        axis.line = element_line(colour = "black")
  )

outname <-  paste0(path_ls$fig,'fig1_similarity/fig1_similarity_r2.jpg')
ggsave(outname, width = 8, height=6, units='in',dpi = 600)


ggplot(all_data) +
  geom_boxplot(aes(x = as.factor(Date), y = r2,group = Date))+
  geom_point(aes(x = reorder(as.factor(Date), r2, FUN = median), y = max,group = Date), shape = 18, color = 'red')+
  # coord_polar()+
  guides(fill=guide_legend(title="Dataset"))+
  # scale_fill_manual(values=colors, labels=ProdID_out)+
  # scale_y_continuous(name="Residual (%)", limits=c(-30, 30), breaks = c(-30,-15,0,15,30))+
  xlab("")+
  ylab(expression(R^2))+
  theme_bw()+
  theme(legend.text = element_text(size=legend_size+2, color = 'black'),
        legend.title = element_text(size = legend_size+4),
        legend.position = c(0.8,0.30),
        strip.background = element_blank(),
        strip.text = element_text(color = 'black', size = axis_labx_size+3),
        axis.title.x =element_text(size = axis_x_size+3),
        axis.title.y = element_text(size=axis_y_size+3),
        axis.text.x = element_text(size = axis_labx_size+1, angle = 90, vjust = 0.5, color = 'black'),
        axis.text.y = element_text(size = axis_laby_size+2, color = 'black'),
        panel.background = element_blank(),
        panel.border = element_rect(linetype = "solid", fill = NA),
        axis.line = element_line(colour = "black")
  )

outname <-  paste0(path_ls$fig,'fig1_similarity/fig1_similarity_r2_TS.jpg')
ggsave(outname, width = 8, height=6, units='in',dpi = 600)







# selected historical date 
select_data <- all_data %>%
  group_by(Today) %>%
  summarise(Today = Today[which.max(r2)], hisday = hisday[which.max(r2)], r2 = max(r2))

nrow(select_data[select_data$r2>0.8,])/nrow(select_data)

summary(select_data)



yline <- median(select_data$r2)
mean(select_data$r2)
yline_lable = as.character(round(yline, 2))

ggplot(select_data) +
  geom_violin(aes(x = 'All', y = r2))+
  geom_point(aes(x = 'All', y = mean(r2)), color = 'red', shape = 16, size = 4)+
  geom_hline(yintercept = yline, linetype = 'dashed') +
  annotate('text',x = 'All',y = yline, label = yline_lable, size = legend_size-2) +
  # coord_polar()+
  guides(fill=guide_legend(title="Dataset"))+
  # scale_fill_manual(values=colors, labels=ProdID_out)+
  # scale_y_continuous(name="Residual (%)", limits=c(-30, 30), breaks = c(-30,-15,0,15,30))+
  xlab("")+
  ylab(expression(R^2))+
  theme_bw()+
  theme(legend.text = element_text(size=legend_size+2, color = 'black'),
        legend.title = element_text(size = legend_size+4),
        legend.position = c(0.8,0.30),
        strip.background = element_blank(),
        strip.text = element_text(color = 'black', size = axis_labx_size+3),
        axis.title.x =element_text(size = axis_x_size+3),
        axis.title.y = element_text(size=axis_y_size+3),
        axis.text.x = element_text(size = axis_labx_size+1, angle = 0, vjust = 0, color = 'black'),
        axis.text.y = element_text(size = axis_laby_size+2, color = 'black'),
        panel.background = element_blank(),
        panel.border = element_rect(linetype = "solid", fill = NA),
        axis.line = element_line(colour = "black")
  )

outname <-  paste0(path_ls$fig,'fig1_similarity/fig1_similarity_r2_box.jpg')
ggsave(outname, width = 3, height=4, units='in',dpi = 600)


ggplot(select_data) +
  geom_violin(aes(x = 'All', y = r2))+
  geom_point(aes(x = 'All', y = mean(r2)), color = 'red', shape = 16, size = 4)+
  geom_hline(yintercept = yline, linetype = 'dashed') +
  annotate('text',x = 'All',y = yline, label = yline_lable, size = legend_size-2) +
  # coord_polar()+
  guides(fill=guide_legend(title="Dataset"))+
  # scale_fill_manual(values=colors, labels=ProdID_out)+
  # scale_y_continuous(name="Residual (%)", limits=c(-30, 30), breaks = c(-30,-15,0,15,30))+
  xlab("")+
  ylab(expression(R^2))+
  theme_cowplot()+
  theme(legend.text = element_text(size=legend_size+2, color = 'black'),
        legend.title = element_text(size = legend_size+4),
        legend.position = c(0.8,0.30),
        strip.background = element_blank(),
        strip.text = element_text(color = 'black', size = axis_labx_size+3),
        axis.title.x =element_text(size = axis_x_size+3),
        axis.title.y = element_text(size=axis_y_size+3),
        axis.text.x = element_text(size = axis_labx_size+1, angle = 0, vjust = 0, color = 'black'),
        axis.text.y = element_text(size = axis_laby_size+2, color = 'black'),
        panel.background = element_blank(),
        panel.border = element_rect(linetype = "solid", fill = NA),
        axis.line = element_line(colour = "black")
  )


outname <-  paste0(path_ls$fig,'fig1_similarity/fig1_similarity_r2_box_TS.jpg')
ggsave(outname, width = 3, height=4, units='in',dpi = 600)

