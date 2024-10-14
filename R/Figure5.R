library(ggplot2)
library(cowplot)
library(viridis)
library(hrbrthemes)


data_week_allcities_age <- read.xlsx("data_raw/AlterStädteV2.xlsx",detectDates = TRUE)


data_week_allcities_age <- data_week_allcities_age %>%
  mutate(Agegroup = factor(Agegroup, levels=c("0-1","1-4", "5-19", "20-39","40-59","60-79", "80+")))



# Plot parameters
size_axis <- 15
size_title <- 15
size_axis_title <- 15
size_legend <- 10
lwd_line <- 1.2
size_shape <- 3.5




Figure1a <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_males_60-79"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_males_60-79"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_males_60-79"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_males_60-79"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_males_60-79"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,5)+
  ggtitle("Males aged 60-79") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1a

Figure1b <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_females_60-79"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_females_60-79"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_females_60-79"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_females_60-79"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_females_60-79"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,5)+
  ggtitle("Females aged 60-79") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1b

Figure1c <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_males_80+"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_males_80+"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_males_80+"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_males_80+"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_males_80+"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,20)+
  ggtitle("Males aged 80+") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1c

Figure1d <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_females_80+"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_females_80+"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_females_80+"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_females_80+"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_females_80+"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,20)+
  ggtitle("Females aged 80+") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"), 
    legend.background = element_rect(fill='transparent'))
Figure1d


Figure1e <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_males_40-59"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_males_40-59"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_males_40-59"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_males_40-59"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_males_40-59"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,2.5)+
  ggtitle("Males aged 40-59") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1e

Figure1f <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_females_40-59"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_females_40-59"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_females_40-59"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_females_40-59"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_females_40-59"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,2.5)+
  ggtitle("Females aged 40-59") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1f


Figure1g <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_males_20-39"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_males_20-39"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_males_20-39"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_males_20-39"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_males_20-39"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,1)+
  ggtitle("Males aged 20-39") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1g

Figure1h <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_females_20-39"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_females_20-39"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_females_20-39"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_females_20-39"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_females_20-39"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,1)+
  ggtitle("Females aged 20-39") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1h


Figure1i <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_males_5-19"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_males_5-19"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_males_5-19"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_males_5-19"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_males_5-19"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,0.5)+
  ggtitle("Males aged 5-19") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1i

Figure1j <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_females_5-19"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_females_5-19"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_females_5-19"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_females_5-19"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_females_5-19"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,0.5)+
  ggtitle("Females aged 5-19") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1j

Figure1k <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_males_1-4"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_males_1-4"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_males_1-4"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_males_1-4"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_males_1-4"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,3)+
  ggtitle("Males aged 1-4") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1k

Figure1l <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_females_1-4"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_females_1-4"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_females_1-4"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_females_1-4"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_females_1-4"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,3)+
  ggtitle("Females aged 1-4") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1l

Figure1m <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_males_0-1"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_males_0-1"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_males_0-1"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_males_0-1"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_males_0-1"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,10)+
  ggtitle("Males aged 0-1") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1m

Figure1n <- ggplot()+
  #annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1891_females_0-1"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1892_females_0-1"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1893_females_0-1"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1894_females_0-1"), aes(y=Overall1000,x=WeekNr,colour="1891-94"), lwd=lwd_line) +
  geom_line(data = subset(data_week_allcities_age, data_week_allcities_age$ID %in% "1890_females_0-1"), aes(y=Overall1000,x=WeekNr,colour="1890"), lwd=lwd_line) +
  scale_color_manual(name ="", values = c( "1890" = "red","1891-94" = "grey")) +
  xlab("Calendar weeks")+
  ylab("Deaths per 1,000")+
  ylim(0,10)+
  ggtitle("Females aged 0-1") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14, 18, 23, 27, 31, 36, 40, 44, 49),
    label = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))+
  #theme(axis.text.x = element_text(size=10, angle=30))+
  theme(
    plot.margin=unit(c(1,1.5,1,1), "cm"),
    axis.text = element_text(size=size_axis),
    axis.title.x = element_text(size=size_axis_title,vjust=-2),
    legend.text=element_text(size=size_axis),
    axis.title.y =  element_text(size=size_axis_title),
    axis.title.y.right = element_text(vjust=2.5),
    title =  element_text(size=size_title),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = c(.85, .85),
    legend.key.size = unit(0.5, "cm"),
    legend.background = element_rect(fill='transparent'))
Figure1n


AgeLinesComb <- plot_grid(Figure1m, Figure1n,Figure1k, Figure1l,Figure1i, Figure1j, Figure1g, Figure1h, Figure1e, Figure1f, Figure1a, Figure1b, Figure1c, Figure1d, ncol = 2, align = "v")
cowplot::save_plot("output/Figure5.png", AgeLinesComb, base_height=30,base_width=15)

