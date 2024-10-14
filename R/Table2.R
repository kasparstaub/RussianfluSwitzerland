function_city <- function(City_var, Year_Pan) {
  
data_monat <- read.xlsx("data_raw/MonthsDeathsExcess18841894.xlsx",detectDates = TRUE)
population <- read.xlsx("data_raw/PopulationCities.xlsx")


year_smooth <- 5 # Anzahl der Jahre vor dem Jahr, was geschätzt werden soll
year_from <- min(data_monat$Year)
year_reg <- year_from + year_smooth
year_max <- max(data_monat$Year)

data_monat <- data_monat %>%
  left_join(population) %>%
  dplyr::rename(Month_name = Month,
         Month = Month2) %>%
  mutate(si_one = sin(2*pi*Month/12),
         si_two = sin(4*pi*Month/12),
         co_one = cos(2*pi*Month/12),
        co_two = cos(4*pi*Month/12),
        Deaths = as.integer(round(Deaths, 0))) %>%
  filter(City == City_var)


expected_deaths <- list()

for (YEAR in year_reg:year_max) {
  print(YEAR)
    
    if (YEAR==Year_Pan) {
      # Daten fürs Pandemiejahr
      reg_data <-  data_monat %>% 
        filter(Year >= YEAR+1 - year_smooth & Year < YEAR+1) 
    }
    
    else {
      # nehme nicht das Pandemiejahr mit rein
      reg_data <-  data_monat %>% 
        filter(Year >= YEAR+1 - year_smooth & Year < YEAR+1) %>%
        filter(!Year == Year_Pan)
    }
    


Model_year <- glm(Deaths ~  Year + si_one + si_two + co_one + co_two,
                  family=poisson,offset=log(Population), data=  reg_data )

pred_data <-  data_monat %>% 
  filter(Year==YEAR) 

boot_pi <- function(model, pdata, n, p) {
  set.seed(20230712)
  odata <- model$data
  lp <- (1 - p) / 2
  up <- 1 - lp
  boot_y <- foreach(i = 1:n, .combine = rbind) %dopar% {
    bdata <- odata[sample(seq(nrow(odata)), size = nrow(odata), replace = TRUE), ]
    bpred <- predict(update(model, data = bdata), type = "response", newdata = pdata)
    rpois(length(bpred), lambda = bpred)
  }
  boot_ci <- t(apply(boot_y, 2, quantile, c(lp, up)))
  return(data.frame(pred = predict(model, newdata = pdata, type = "response"), 
                    lower = boot_ci[, 1], upper = boot_ci[, 2]))
}

predict <- boot_pi( Model_year , pred_data, 1000, 0.95)

pred_results <- pred_data %>%
  mutate(
    pred = predict$pred,
    lower = predict$lower,
    upper = predict$upper) %>%
  select(Year, Month, Deaths, pred, lower, upper) %>%
  filter(Year==YEAR) %>%
  arrange(Year, Month) 


expected_deaths[[YEAR]] <-  pred_results
expected_deaths <- expected_deaths[-which(sapply(expected_deaths, is.null))] 

}

expected_deaths <- expected_deaths %>%
  bind_rows(., .id = "column_label") %>%
  mutate(City=City_var)

return(expected_deaths)
}

Basel <- function_city("Basel" , 1890)
Bern <- function_city("Bern" , 1890)
Biel <- function_city("Biel" , 1890)
Chaux_de_Fonds <- function_city("Chaux de Fonds" , 1890)
Freiburg <- function_city("Freiburg" , 1890)
Genf <- function_city("Genf" , 1890)
Lausanne <- function_city("Lausanne" , 1890)
Locle <- function_city("Locle" , 1890)
Luzern <- function_city("Luzern", 1890)
Neuenburg <- function_city("Neuenburg" , 1890)
Schaffhausen <- function_city("Schaffhausen" , 1890)
St_Gallen <- function_city("St. Gallen" , 1890)
All_cities <- function_city("All cities" , 1890)
Winterthur <- function_city("Winterthur" , 1890)
Zuerich <- function_city("Zürich" , 1890)
Schweiz <- function_city("Schweiz" , 1890)

all_cities <- rbind(Basel, Bern, Biel,Chaux_de_Fonds, Freiburg, Genf, Lausanne, Locle, Luzern,
             Neuenburg, Schaffhausen, St_Gallen, Winterthur, Zuerich, All_cities, Schweiz)


write.xlsx(all_cities,"data/expected_death_all_cities.xlsx", rowNames=FALSE, overwrite = TRUE)


