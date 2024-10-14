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
  full_join(dat_mean1892_93) 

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

# Y1889_90

neighbours <- poly2nb(bezirk_geo$geometry)
listw <- nb2listw(neighbours)
gi.fixed <- localG(bezirk_geo$Y1892_93, listw)


# dnb_lw <- nb2listw(neighbours, style = 'B')
# gi.adapted <- localG(bezirk_geo$excess_percentage, dnb_lw)



bezirk_geo.gi <- cbind(bezirk_geo, as.matrix(gi.fixed)) %>%
  rename(gstat=as.matrix.gi.fixed.)


plot_hotspot_1 <- 
  tm_shape(bezirk_geo.gi) +
  tm_fill(col = "gstat", 
          style = "pretty",
          palette="-RdBu",
          title = "z-Score",
          midpoint = 0) +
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
plot_hotspot_1


plot_hotspot_2 <- 
  tm_shape(bezirk_geo.gi) +
  tm_fill(col = "gstat", 
          style = "pretty",
          palette="-RdBu",
          title = "z-Score",
          midpoint = 0) +
  tm_borders(alpha = 1, lwd=0.8, lty="solid",col="grey20") +
  tm_shape(data_centroiod ) + 
  tm_dots(title = "Cantonal capital", col = "blue", size = 0.2, legend.show = TRUE)+
  tm_layout(
    frame =TRUE,
    main.title.size = 1.5,
    main.title.position = c(0.32),
    legend.position = c("left", "top"), 
    title= 'Excess deaths year 1890', 
    title.position = c('left', 'top'), 
    legend.title.size=0.6,
    legend.text.size =0.6)
plot_hotspot_2


plot_hotspot_3 <- 
  tm_shape(bezirk_geo.gi) +
  tm_fill(col = "gstat", 
          style = "pretty",
          palette="-RdBu",
          title = "z-Score",
          midpoint = 0) +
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
plot_hotspot_3

plot_hotspot_4 <- 
  tm_shape(bezirk_geo.gi) +
  tm_fill(col = "gstat", 
          style = "pretty",
          palette="-RdBu",
          title = "z-Score",
          midpoint = 0) +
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
plot_hotspot_4

plot_hotspot_5 <- 
  tm_shape(bezirk_geo.gi) +
  tm_fill(col = "gstat", 
          style = "pretty",
          palette="-RdBu",
          title = "z-Score",
          midpoint = 0) +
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
plot_hotspot_5

plot_hotspot_6 <- 
  tm_shape(bezirk_geo.gi) +
  tm_fill(col = "gstat", 
          style = "pretty",
          palette="-RdBu",
          title = "z-Score",
          midpoint = 0) +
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
plot_hotspot_6
