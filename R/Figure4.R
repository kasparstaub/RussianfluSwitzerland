data_week_allcities <- read.xlsx("data_raw/WochenStädteDemographics.xlsx",detectDates = TRUE)


# plot

Figure_1 <- ggplot(data_week_allcities, aes(x = WeekNew))+
  geom_line(aes(y = LivebirthsOverall), color = "black")+
  geom_point(aes(y = LivebirthsOverall), color = "black", size=4)+
  annotate("rect",xmin=36,xmax=48,ymin=-Inf,ymax=Inf,alpha=0.1,fill="red")+
  theme_bw()+
  xlab("Weeks")+
  ylab("Births per 1000")+
  ggtitle("A) Livebirths")+
  scale_x_continuous(
    breaks = c(1, 40, 92, 145, 197, 250),
    label = c("Mar 1889", "Jan 1890", "Jan 1891", "Jan 1892", "Jan 1893", "Jan 1894"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())
Figure_1

Figure_2 <- ggplot(data_week_allcities, aes(x = WeekNew))+
  geom_line(aes(y = DeathsOverall), color = "black")+
  geom_point(aes(y = DeathsOverall), color = "black", size=4)+
  annotate("rect",xmin=36,xmax=48,ymin=-Inf,ymax=Inf,alpha=0.1,fill="red")+
  theme_bw()+
  xlab("Weeks")+
  ylab("Deaths per 1000")+
  ggtitle("B) Deaths (all causes)")+
  scale_x_continuous(
    breaks = c(1, 40, 92, 145, 197, 250),
    label = c("Mar 1889", "Jan 1890", "Jan 1891", "Jan 1892", "Jan 1893", "Jan 1894"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())
Figure_2

Figure_3 <- ggplot(data_week_allcities, aes(x = WeekNew))+
  geom_line(aes(y = StillbirthsOverall), color = "black")+
  geom_point(aes(y = StillbirthsOverall), color = "black", size=4)+
  annotate("rect",xmin=36,xmax=48,ymin=-Inf,ymax=Inf,alpha=0.1,fill="red")+
  theme_bw()+
  xlab("Weeks")+
  ylab("Stillbirths per 1000")+
  ggtitle("C) Stillbirths")+
  scale_x_continuous(
    breaks = c(1, 40, 92, 145, 197, 250),
    label = c("Mar 1889", "Jan 1890", "Jan 1891", "Jan 1892", "Jan 1893", "Jan 1894"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())
Figure_3


Figure_4 <- ggplot(data_week_allcities, aes(x = WeekNew))+
  geom_line(aes(y = InfantdeathsOverall), color = "black")+
  geom_point(aes(y = InfantdeathsOverall), color = "black", size=4)+
  annotate("rect",xmin=36,xmax=48,ymin=-Inf,ymax=Inf,alpha=0.1,fill="red")+
  theme_bw()+
  xlab("Weeks")+
  ylab("Infant deaths per 1000")+
  ggtitle("D) Infant deaths")+
  scale_x_continuous(
    breaks = c(1, 40, 92, 145, 197, 250),
    label = c("Mar 1889", "Jan 1890", "Jan 1891", "Jan 1892", "Jan 1893", "Jan 1894"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())
Figure_4

Figure_5 <- ggplot(data_week_allcities, aes(x = WeekNew))+
  geom_line(aes(y = TbOverall), color = "black")+
  geom_point(aes(y = TbOverall), color = "black", size=4)+
  annotate("rect",xmin=36,xmax=48,ymin=-Inf,ymax=Inf,alpha=0.1,fill="red")+
  theme_bw()+
  xlab("Weeks")+
  ylab("Tb deaths per 1000")+
  ggtitle("E) Deaths from Tb")+
  scale_x_continuous(
    breaks = c(1, 40, 92, 145, 197, 250),
    label = c("Mar 1889", "Jan 1890", "Jan 1891", "Jan 1892", "Jan 1893", "Jan 1894"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())
Figure_5

Figure_6 <- ggplot(data_week_allcities, aes(x = WeekNew))+
  geom_line(aes(y = RespiratoryOverall), color = "black")+
  geom_point(aes(y = RespiratoryOverall), color = "black", size=4)+
  annotate("rect",xmin=36,xmax=48,ymin=-Inf,ymax=Inf,alpha=0.1,fill="red")+
  theme_bw()+
  xlab("Weeks")+
  ylab("Respiratory deaths per 1000")+
  ggtitle("F) Deaths from respiratory causes")+
  scale_x_continuous(
    breaks = c(1, 40, 92, 145, 197, 250),
    label = c("Mar 1889", "Jan 1890", "Jan 1891", "Jan 1892", "Jan 1893", "Jan 1894"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())
Figure_6

Figure_7 <- ggplot(data_week_allcities, aes(x = WeekNew))+
  geom_line(aes(y = HeartOverall), color = "black")+
  geom_point(aes(y = HeartOverall), color = "black", size=4)+
  annotate("rect",xmin=36,xmax=48,ymin=-Inf,ymax=Inf,alpha=0.1,fill="red")+
  theme_bw()+
  xlab("Weeks")+
  ylab("Heart deaths per 1000")+
  ggtitle("G) Deaths from heart conditions")+
  scale_x_continuous(
    breaks = c(1, 40, 92, 145, 197, 250),
    label = c("Mar 1889", "Jan 1890", "Jan 1891", "Jan 1892", "Jan 1893", "Jan 1894"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())
Figure_7

Figure_8 <- ggplot(data_week_allcities, aes(x = WeekNew))+
  geom_line(aes(y = InfluenzaOverall), color = "black")+
  geom_point(aes(y = InfluenzaOverall), color = "black", size=4)+
  annotate("rect",xmin=36,xmax=48,ymin=-Inf,ymax=Inf,alpha=0.1,fill="red")+
  theme_bw()+
  xlab("Weeks")+
  ylab("Flu deaths per 1000")+
  ggtitle("H) Deaths from/with flu")+
  scale_x_continuous(
    breaks = c(1, 40, 92, 145, 197, 250),
    label = c("Mar 1889", "Jan 1890", "Jan 1891", "Jan 1892", "Jan 1893", "Jan 1894"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())
Figure_8



FigureWochenAll <- plot_grid(Figure_1, Figure_2, Figure_3, Figure_4, Figure_5, Figure_6, Figure_7, Figure_8, ncol = 2)

cowplot::save_plot("output/FigureWochenAll.png", FigureWochenAll,base_height=45,base_width=35)

