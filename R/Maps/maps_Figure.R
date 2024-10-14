your_data <- "load your data"
    
# sf::sf_use_s2(TRUE)

bezirk_geo <- read_sf("data_raw/Map_2020/Maps_dissolved/Maps_dissolved_2020.shp") %>%
  filter(!(  BEZIRKSNUM=="1110" |BEZIRKSNUM=="1101" | BEZIRKSNUM=="1102"  | BEZIRKSNUM=="1103" | BEZIRKSNUM=="1104" | BEZIRKSNUM=="1105"
           | BEZIRKSNUM=="1107"  | BEZIRKSNUM=="1106"| BEZIRKSNUM=="1108"| BEZIRKSNUM=="1109"| BEZIRKSNUM=="2225" | BEZIRKSNUM=="2229"
           | BEZIRKSNUM=="1401"  | BEZIRKSNUM=="1402"| BEZIRKSNUM=="1403"| BEZIRKSNUM=="1404"| BEZIRKSNUM=="1405" | BEZIRKSNUM=="1406"
           | BEZIRKSNUM=="311"  | BEZIRKSNUM=="312" | BEZIRKSNUM=="112" | BEZIRKSNUM=="111")) %>%
  dplyr::rename(Bezirk = BEZIRKSNUM) %>%
  dplyr::mutate(Bezirk = as.factor(Bezirk)) %>%
  dplyr::select(Bezirk, geometry) %>%
  full_join(your_data) 



plot_map <- tm_shape( bezirk_geo  ) + 
  tm_fill("incidence", 
          title = "Incidence 1890",
           palette = "YlOrBr", 
          style = "jenks")+
  tm_borders(alpha = 1, lwd=0.8, lty="dashed",col="grey20") +
 tm_layout(
    frame =TRUE,
    main.title.size = 2,
    main.title.position = c(0.32),
    legend.outside = TRUE,
    legend.outside.position = "left",
    # legend.outside.size = 2,
    legend.position = c(0.4,0.1),
    legend.title.size=2.0,
    legend.text.size =1.6)
    # legend.text.size = legend_size_map)


