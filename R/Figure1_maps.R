dat <- read.xlsx("data_raw/Daten_alle_Bezirke_Jahre.xlsx")

# Mean by new districts

dat_mean1889_90 <- dat %>%
  dplyr::group_by(Bezirk) %>%
  dplyr::summarise(Y1889_90 = mean(Y1889_90))%>%
dplyr::ungroup()%>%
filter(!is.na(Bezirk))

dat_mean1890_91 <- dat %>%
  dplyr::group_by(Bezirk) %>%
  dplyr::summarise(Y1890_91 = mean(Y1890_91))%>%
  dplyr::ungroup()%>%
  filter(!is.na(Bezirk))

dat_mean1891_92 <- dat %>%
  dplyr::group_by(Bezirk) %>%
  dplyr::summarise(Y1891_92 = mean(Y1891_92))%>%
  dplyr::ungroup()%>%
  filter(!is.na(Bezirk))

dat_mean1892_93 <- dat %>%
  dplyr::group_by(Bezirk) %>%
  dplyr::summarise(Y1892_93 = mean(Y1892_93))%>%
  dplyr::ungroup()%>%
  filter(!is.na(Bezirk))

dat_mean1893_94 <- dat %>%
  dplyr::group_by(Bezirk) %>%
  dplyr::summarise(Y1893_94 = mean(Y1893_94))%>%
  dplyr::ungroup()%>%
  filter(!is.na(Bezirk))

dat_mean1889_90 <- merge(dat_mean1889_90, dat_mean1890_91, by = "Bezirk")
dat_mean1889_90 <- merge(dat_mean1889_90, dat_mean1891_92, by = "Bezirk")
dat_mean1889_90 <- merge(dat_mean1889_90, dat_mean1892_93, by = "Bezirk")
dat_mean1889_90 <- merge(dat_mean1889_90, dat_mean1893_94, by = "Bezirk")


dat_mean1889_90$Kum18891893 <- dat_mean1889_90$Y1889_90 + dat_mean1890_91$Y1890_91 + dat_mean1891_92$Y1891_92 + dat_mean1892_93$Y1892_93

dat_mean1889_90 <- dat_mean1889_90 %>%
  gather(.,Year,Death,Y1889_90:Y1893_94)

# Gruppen definieren
jenks_breaks <- c(0,natural_breaks(k=6, dat_mean1889_90['Death']))
  
dat_mean1889_90 <- dat_mean1889_90 %>%
mutate(death_group = cut(Death,
                           breaks=jenks_breaks,
                           include.lowest = TRUE, right = FALSE)) 
  

  

UniGEExcessBezirke <- read.xlsx("data_raw/UniGEExcessBezirke.xlsx")

dat_mean1889_90 <- merge(dat_mean1889_90, UniGEExcessBezirke, by = "Bezirk")



# sf::sf_use_s2(TRUE)

bezirk_geo <- read_sf("data/Maps_dissolved/Maps_dissolved_2020.shp") %>%
  filter(!(  BEZIRKSNUM=="1110" |BEZIRKSNUM=="1101" | BEZIRKSNUM=="1102"  | BEZIRKSNUM=="1103" | BEZIRKSNUM=="1104" | BEZIRKSNUM=="1105"
             | BEZIRKSNUM=="1107"  | BEZIRKSNUM=="1106"| BEZIRKSNUM=="1108"| BEZIRKSNUM=="1109"| BEZIRKSNUM=="2225" | BEZIRKSNUM=="2229"
             | BEZIRKSNUM=="1401"  | BEZIRKSNUM=="1402"| BEZIRKSNUM=="1403"| BEZIRKSNUM=="1404"| BEZIRKSNUM=="1405" | BEZIRKSNUM=="1406"
             | BEZIRKSNUM=="311"  | BEZIRKSNUM=="312" | BEZIRKSNUM=="112" | BEZIRKSNUM=="111")) %>%
  dplyr::rename(Bezirk = NAME) %>%
  dplyr::mutate(Bezirk = as.factor(Bezirk)) %>%
  dplyr::mutate(Bezirk = str_replace(Bezirk, "Cant. de Neuchâtel", "Neuchatel")) %>%
  dplyr::select(Bezirk, geometry)%>%
  full_join(dat_mean1889_90) 

# Die Städte die du brauchst raussuchen

data_centroiod <-st_as_sf(read_sf("data/Maps_dissolved/centroids.shp")) %>%
  filter(District == "Biel"  | District == "Chaux-de-Fonds" 
         | District == "Basel"  | District == "Bern"  
         |  District == "Zürich"  |  District == "Geneve"
         |  District == "Neuchatel"  |  District == "Lausanne"
         |  District == "Schaffhausen"  |  District == "Luzern"
         |  District == "Locle" |  District == "St. Gallen"
         |  District == "Hinterland"  |  District == "Sarine"
         |  District == "Winterthur")



plot_map1 <- tm_shape( bezirk_geo  ) + 
  tm_fill("ExcessRate", 
          title = "Excess deaths (all causes) per 1000 (Jan 1890 to Dec 1890",
          palette = "YlOrBr", 
          style = "jenks")+
  tm_borders(alpha = 1, lwd=0.8, lty="solid",col="grey20") +
  tm_shape(data_centroiod ) + 
  tm_dots(title = "Cantonal capital",col = "blue", size = 0.2, legend.show = TRUE)+
  tm_layout(
    frame =TRUE,
    main.title.size = 1.5,
    main.title.position = c(0.32),
    legend.position = c("left", "top"), 
    title= 'Excess deaths year 1890', 
    title.position = c('left', 'top'), 
    legend.title.size=0.6,
    legend.text.size =0.6)
# legend.text.size = legend_size_map)
plot_map1

plot_map2 <-  bezirk_geo %>%
  filter(Year=="Y1889_90") %>%
  tm_shape(.) + 
  tm_fill("death_group",
          title = "Deaths from/with flu per 1000 (Nov 1889 to Oct 1890)",
          palette = "YlOrBr", 
          style = "fixed") +
  tm_borders(alpha = 1, lwd=0.8, lty="solid",col="grey20") +
  tm_shape(data_centroiod ) + 
  tm_dots(title = "Cantonal capital", col = "blue", size = 0.2, legend.show = TRUE)+
  tm_layout(
    frame =TRUE,
    main.title.size = 1.5,
    main.title.position = c(0.32),
    legend.position = c("left", "top"), 
    title= 'Flu deaths 1889/1890', 
    title.position = c('left', 'top'), 
    legend.title.size=0.6,
    legend.text.size =0.6)
# legend.text.size = legend_size_map)
plot_map2

plot_map3 <- bezirk_geo %>%
  filter(Year=="Y1890_91") %>%
  tm_shape(.) + 
  tm_fill("death_group",
          title = "Deaths from/with flu per 1000 (Nov 1890 to Oct 1891)",
          palette = "YlOrBr", 
          style = "fixed") +
  tm_borders(alpha = 1, lwd=0.8, lty="solid",col="grey20") +
  tm_shape(data_centroiod ) + 
  tm_dots(title = "Cantonal capital", col = "blue", size = 0.2, legend.show = TRUE)+
  tm_layout(
    frame =TRUE,
    main.title.size = 1.5,
    main.title.position = c(0.32),
    legend.position = c("left", "top"), 
    title= 'Flu deaths 1890/1891', 
    title.position = c('left', 'top'), 
    legend.title.size=0.6,
    legend.text.size =0.6)
# legend.text.size = legend_size_map)
plot_map3

plot_map4 <-  bezirk_geo %>%
  filter(Year=="Y1891_92") %>%
  tm_shape(.) + 
  tm_fill("death_group",
          title = "Deaths from/with flu per 1000 (Nov 1891 to Oct 1892)",
          palette = "YlOrBr", 
          style = "fixed") +
  tm_borders(alpha = 1, lwd=0.8, lty="solid",col="grey20") +
  tm_shape(data_centroiod ) + 
  tm_dots(title = "Cantonal capital", col = "blue", size = 0.2, legend.show = TRUE)+
  tm_layout(
    frame =TRUE,
    main.title.size = 1.5,
    main.title.position = c(0.32),
    legend.position = c("left", "top"), 
    title= 'Flu deaths 1891/1892', 
    title.position = c('left', 'top'), 
    legend.title.size=0.6,
    legend.text.size =0.6)
# legend.text.size = legend_size_map)
plot_map4

plot_map5 <- bezirk_geo %>%
  filter(Year=="Y1892_93") %>%
  tm_shape(.) + 
  tm_fill("death_group",
          title = "Deaths from/with flu per 1000 (Nov 1892 to Oct 1893)",
          palette = "YlOrBr", 
          style = "fixed") +
  tm_borders(alpha = 1, lwd=0.8, lty="solid",col="grey20") +
  tm_shape(data_centroiod ) + 
  tm_dots(title = "Cantonal capital", col = "blue", size = 0.2, legend.show = TRUE)+
  tm_layout(
    frame =TRUE,
    main.title.size = 1.5,
    main.title.position = c(0.32),
    legend.position = c("left", "top"), 
    title= 'Flu deaths 1892/1893', 
    title.position = c('left', 'top'), 
    legend.title.size=0.6,
    legend.text.size =0.6)
# legend.text.size = legend_size_map)
plot_map5

plot_map6 <- bezirk_geo %>%
  filter(Year=="Y1893_94") %>%
  tm_shape(.) + 
  tm_fill("death_group",
          title = "Deaths from/with flu per 1000 (Nov 1893 to Oct 1894)",
          palette = "YlOrBr", 
          style = "fixed") +
  tm_borders(alpha = 1, lwd=0.8, lty="solid",col="grey20") +
  tm_shape(data_centroiod ) + 
  tm_dots(title = "Cantonal capital", col = "blue", size = 0.2, legend.show = TRUE)+
  tm_layout(
    frame =TRUE,
    main.title.size = 1.5,
    main.title.position = c(0.32),
    legend.position = c("left", "top"), 
    title= 'Flu deaths 1893/1894', 
    title.position = c('left', 'top'), 
    legend.title.size=0.6,
    legend.text.size =0.6)
# legend.text.size = legend_size_map)
plot_map6


plot_map_comb <-tmap_arrange(plot_map2, plot_hotspot_1, plot_map3, plot_hotspot_3, plot_map4, plot_hotspot_4, plot_map5, plot_hotspot_5, plot_map6, plot_hotspot_6, nrow=5)

tmap_save(plot_map_comb, "output/Figure1.png", width=3000, height=6000, asp=0)







