library(ggplot2)
library(cowplot)

### Import data
# dat <- read.delim("/Users/kaspst/Desktop/JuraArmee2.csv",sep=",")


dat <- read.xlsx("data_raw/Parameters_v2.xlsx")


# Plot parameters
size_axis <- 17
size_title <- 30
size_axis_title <- 30
size_legend <- 15
lwd_line <- 1.2
size_shape <- 3.5


# Grösse für 2 Achsen
coeff_zuerich <- 1
coeff_bern <- 0.2
coeff_basel <- 2
coeff_luzern <- 1
coeff_biel <- 0.2
coeff_winti <- 1

Figure1a <- ggplot()+
  annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(dat, dat$City %in% "Zürich "), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), lwd=lwd_line) +
  geom_line(data = subset(dat, dat$City %in% "Zürich "), aes(y=NewCasesPer100Empl*coeff_zuerich,x=WeekID,colour="New cases postal offices (per 100)"),lwd=lwd_line) +
  geom_point(data = subset(dat, dat$City %in% "Zürich "), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), size=size_shape) +
  geom_point(data = subset(dat, dat$City %in% "Zürich "), aes(y=NewCasesPer100Empl*coeff_zuerich,x=WeekID,colour="New cases postal offices (per 100)"), shape=0,size=size_shape) +
  scale_color_manual(name ="", values = c( "New cases population (per 1000)" = "red","New cases postal offices (per 100)" = "blue")) +
  scale_y_continuous(
    name = "New cases population",
    sec.axis = sec_axis(~./coeff_zuerich, name = "New cases postal offices")) + 
  xlab("Weeks 1889/1890")+
  ggtitle("City of Zurich") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14),
    label = c("Dec", "Jan", "Feb", "Mar"))+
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
    legend.position = c(.7, .85),
    legend.key.size = unit(1.5, "cm"))
Figure1a


Figure1b <- ggplot()+
  annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(dat, dat$City %in% "Bern"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), lwd=lwd_line) +
  geom_line(data = subset(dat, dat$City %in% "Bern"), aes(y=NewCasesPer100Empl*coeff_bern,x=WeekID,colour="New cases postal offices (per 100)"),lwd=lwd_line) +
  geom_point(data = subset(dat, dat$City %in% "Bern"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), size=size_shape) +
  geom_point(data = subset(dat, dat$City %in% "Bern"), aes(y=NewCasesPer100Empl*coeff_bern,x=WeekID,colour="New cases postal offices (per 100)"), shape=0,size=size_shape) +
  scale_color_manual(name ="", values = c( "New cases population (per 1000)" = "red","New cases postal offices (per 100)" = "blue")) +
  scale_y_continuous(
    name = "New cases population",
    sec.axis = sec_axis(~./coeff_bern, name = "New cases postal offices")) + 
  xlab("Weeks 1889/1890")+
  ggtitle("City of Bern") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14),
    label = c("Dec", "Jan", "Feb", "Mar"))+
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
    legend.position = c(.7, .85),
    legend.key.size = unit(1.5, "cm"))
Figure1b


Figure1c <- ggplot()+
  annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(dat, dat$City %in% "Basel"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), lwd=lwd_line) +
  geom_line(data = subset(dat, dat$City %in% "Basel"), aes(y=NewCasesPer100Empl*coeff_basel,x=WeekID,colour="New cases postal offices (per 100)"),lwd=lwd_line) +
  geom_point(data = subset(dat, dat$City %in% "Basel"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), size=size_shape) +
  geom_point(data = subset(dat, dat$City %in% "Basel"), aes(y=NewCasesPer100Empl*coeff_basel,x=WeekID,colour="New cases postal offices (per 100)"), shape=0,size=size_shape) +
  scale_color_manual(name ="", values = c( "New cases population (per 1000)" = "red","New cases postal offices (per 100)" = "blue")) +
  scale_y_continuous(
    name = "New cases population",
    sec.axis = sec_axis(~./coeff_basel, name = "New cases postal offices")) + 
  xlab("Weeks 1889/1890")+
  ggtitle("City of Basel") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14),
    label = c("Dec", "Jan", "Feb", "Mar"))+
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
    legend.position = c(.7, .85),
    legend.key.size = unit(1.5, "cm"))
Figure1c


Figure1d <- ggplot()+
  annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(dat, dat$City %in% "Luzern"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), lwd=lwd_line) +
  geom_line(data = subset(dat, dat$City %in% "Luzern"), aes(y=NewCasesPer100Empl*coeff_luzern,x=WeekID,colour="New cases postal offices (per 100)"),lwd=lwd_line) +
  geom_point(data = subset(dat, dat$City %in% "Luzern"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), size=size_shape) +
  geom_point(data = subset(dat, dat$City %in% "Luzern"), aes(y=NewCasesPer100Empl*coeff_luzern,x=WeekID,colour="New cases postal offices (per 100)"), shape=0,size=size_shape) +
  scale_color_manual(name ="", values = c( "New cases population (per 1000)" = "red","New cases postal offices (per 100)" = "blue")) +
  scale_y_continuous(
    name = "New cases population",
    sec.axis = sec_axis(~./coeff_luzern, name = "New cases postal offices")) + 
  xlab("Weeks 1889/1890")+
  ggtitle("City of Luzern") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14),
    label = c("Dec", "Jan", "Feb", "Mar"))+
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
    legend.position = c(.7, .85),
    legend.key.size = unit(1.5, "cm"))
Figure1d


Figure1e <- ggplot()+
  annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(dat, dat$City %in% "Biel"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), lwd=lwd_line) +
  geom_line(data = subset(dat, dat$City %in% "Biel"), aes(y=NewCasesPer100Empl*coeff_biel,x=WeekID,colour="New cases postal offices (per 100)"),lwd=lwd_line) +
  geom_point(data = subset(dat, dat$City %in% "Biel"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), size=size_shape) +
  geom_point(data = subset(dat, dat$City %in% "Biel"), aes(y=NewCasesPer100Empl*coeff_biel,x=WeekID,colour="New cases postal offices (per 100)"), shape=0,size=size_shape) +
  scale_color_manual(name ="", values = c( "New cases population (per 1000)" = "red","New cases postal offices (per 100)" = "blue")) +
  scale_y_continuous(
    name = "New cases population",
    sec.axis = sec_axis(~./coeff_biel, name = "New cases postal offices")) + 
  xlab("Weeks 1889/1890")+
  ggtitle("City of Biel") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14),
    label = c("Dec", "Jan", "Feb", "Mar"))+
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
    legend.position = c(.7, .85),
    legend.key.size = unit(1.5, "cm"))
Figure1e

Figure1f <- ggplot()+
  annotate("rect",xmin=5,xmax=9,ymin=-Inf,ymax=Inf,alpha=0.5,fill="grey")+
  geom_line(data = subset(dat, dat$City %in% "Winterthur"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), lwd=lwd_line) +
  geom_line(data = subset(dat, dat$City %in% "Winterthur"), aes(y=NewCasesPer100Empl*coeff_winti,x=WeekID,colour="New cases postal offices (per 100)"),lwd=lwd_line) +
  geom_point(data = subset(dat, dat$City %in% "Winterthur"), aes(y=NewCases1000,x=WeekID,colour="New cases population (per 1000)"), size=size_shape) +
  geom_point(data = subset(dat, dat$City %in% "Winterthur"), aes(y=NewCasesPer100Empl*coeff_winti,x=WeekID,colour="New cases postal offices (per 100)"), shape=0,size=size_shape) +
  scale_color_manual(name ="", values = c( "New cases population (per 1000)" = "red","New cases postal offices (per 100)" = "blue")) +
  scale_y_continuous(
    name = "New cases population",
    sec.axis = sec_axis(~./coeff_winti, name = "New cases postal offices")) + 
  xlab("Weeks 1889/1890")+
  ggtitle("City of Winterthur") +
  theme_bw()+
  scale_x_continuous(
    breaks = c(1, 5, 10, 14),
    label = c("Dec", "Jan", "Feb", "Mar"))+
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
    legend.position = c(.7, .85),
    legend.key.size = unit(1.5, "cm"))
Figure1f


FigureIncidenceAll <- plot_grid(Figure1a, Figure1b, Figure1c, Figure1d, Figure1e, Figure1f, ncol = 3)
cowplot::save_plot("output/Figure6.png", FigureIncidenceAll,base_height=20,base_width=45)





