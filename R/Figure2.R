library(ggplot2)
library(cowplot)

### Import data
dat <- read.xlsx("data_raw/Bez_Korrel_v2.xlsx")


cols <- c("#EF6F6A","#1170AA")

Corr1 <- ggplot(dat, aes(x=Y1889_90, y=Y1893_94, color=Staedte, shape=Staedte)) +
  geom_point(size=1) + 
  geom_smooth(method=lm, se=FALSE, fullrange=TRUE)+
  scale_color_manual(values = cols)+
  theme_bw()+
  ylim(0, 50)+
  xlim(0, 50)+
  xlab("Flu deaths 1890 / 10,000 inhab.")+
  ylab("Flu deaths 1894 / 10,000 inhab.")+
  ggtitle("A) Flu deaths 1890 vs. 1894") +
  theme(legend.position = c(0.8, 0.8), legend.title=element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank())
Corr1


Corr2 <- ggplot(dat, aes(x=Y1889_93, y=Y1893_94, color=Staedte, shape=Staedte)) +
  geom_point(size=1) + 
  geom_smooth(method=lm, se=FALSE, fullrange=TRUE)+
  scale_color_manual(values = cols)+
  theme_bw()+
  ylim(0, 50)+
  xlim(0, 50)+
  xlab("Flu deaths 1890-93 / 10,000 inhab.")+
  ylab("Flu deaths 1894 / 10,000 inhab.")+
  ggtitle("B) Flu deaths 1890-93 vs. 1894") +
  theme(legend.position = c(0.8, 0.8), legend.title=element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank())
Corr2


Corr3 <- ggplot(dat, aes(x=MorbidityPerc, y=Y1893_94, color=Staedte, shape=Staedte)) +
  geom_point(size=1) + 
  geom_smooth(method=lm, se=FALSE, fullrange=TRUE)+
  scale_color_manual(values = cols)+
  theme_bw()+
  ylim(0, 50)+
  xlim(0, 100)+
  ylab("Flu deaths 1894 / 10,000 inhab.")+
  xlab("Est. percentage pop. sick 1890")+
  ggtitle("C) Est. percentage pop. sick 1890 vs. flu deaths 1894") +
  theme(legend.position = c(0.8, 0.8), legend.title=element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank())
Corr3


CorrComb <- plot_grid(Corr1, Corr2, Corr3, ncol = 3)
cowplot::save_plot("output/Figure2.png", CorrComb,base_height=5,base_width=15)
