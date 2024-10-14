data_monat_excess <- read.xlsx("data/expected_death_all_cities.xlsx",detectDates = TRUE)
population <- read.xlsx("data_raw/PopulationCities.xlsx")

data_monat_excess <- merge(data_monat_excess, population, by =c("City","Year"))

data_monat_excess$Deaths1000 <- data_monat_excess$Deaths / data_monat_excess$Population * 1000
data_monat_excess$pred1000 <- data_monat_excess$pred / data_monat_excess$Population * 1000
data_monat_excess$lower1000 <- data_monat_excess$lower / data_monat_excess$Population * 1000
data_monat_excess$upper1000 <- data_monat_excess$upper / data_monat_excess$Population * 1000



# Reihenfolge der Städte ändern

data_monat_excess <- data_monat_excess %>%
  mutate(City = factor(City, levels=c("Schweiz","All cities", "Basel", "Bern", "Biel","Chaux de Fonds", "Freiburg", "Genf", "Lausanne", "Locle", "Luzern",
                                      "Neuenburg", "Schaffhausen", "St. Gallen", "Winterthur", "Zürich")))


data_monat_excess$City <- data_monat_excess$City
levels(data_monat_excess$City) <- c("Switzerland","All cities", "Basel", "Berne","Biel/Bienne","Chaux de Fonds", "Fribourg", "Geneva", "Lausanne", "Locle", "Lucerne",
                                    "Neuchatel", "Schaffhausen", "St. Gall", "Winterthur", "Zurich")

# plot

Figure_Excess1comp <- ggplot(data_monat_excess, aes(x = Month2))+
  geom_line(aes(y = lower1000), color = "gray90")+
  geom_line(aes(y = upper1000), color = "gray90")+
  geom_ribbon(aes(x = Month2,
                  ymin = lower1000,
                  ymax = upper1000),
              fill = "gray90")+
  geom_line(aes(y = pred1000), color = "darkgrey")+
  geom_line(aes(y = Deaths1000), color = "darkorange")+
  geom_point(aes(y = Deaths1000), color = "darkorange", size=4)+
  annotate("rect",xmin=12,xmax=14,ymin=-Inf,ymax=Inf,alpha=0.05,fill="red")+
  theme_bw()+
  #ylim(0, 5)+
  xlab("Months & years")+
  ylab("Deaths per 1000")+
    scale_x_continuous(
    breaks = c(1, 13, 25, 37, 49, 61, 73),
    label = c("1889", "1890", "1891", "1892", "1893", "1894", "1895"))+
  theme(axis.text.x = element_text(size=30, angle=90))+
  theme(text = element_text(size = 40))+
  theme(
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_blank())+
  facet_wrap(~City, nrow = 8, dir = "v")
Figure_Excess1comp


cowplot::save_plot("output/Figure3.png", Figure_Excess1comp,base_height=40,base_width=15)
