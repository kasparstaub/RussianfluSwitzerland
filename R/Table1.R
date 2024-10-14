### Import data
dat <- read.xlsx("data_raw/Bez_Korrel_v2.xlsx")

modelmorb <- rlm(Y1889_90 ~ MorbidityPerc,data=dat)
summary(modelmorb)
f.robftest(modelmorb, var = "MorbidityPerc")

model1 <- rlm(Y1893_94 ~ PopDensity,data=dat)
summary(model1)
f.robftest(model1, var = "PopDensity")

modela <- rlm(Y1893_94 ~ Altitude,data=dat)
summary(modela)
f.robftest(modela, var = "Altitude")

model2 <- rlm(Y1893_94 ~ StationsPerKm1890,data=dat)
summary(model2)
f.robftest(model2, var = "StationsPerKm1890")

model2a <- rlm(Y1893_94 ~ StationsPerKm1894,data=dat)
summary(model2a)
f.robftest(model2a, var = "StationsPerKm1894")

model3 <- rlm(Y1893_94 ~ Hosp1000,data=dat)
summary(model3)
f.robftest(model3, var = "Hosp1000")

model4 <- rlm(Y1893_94 ~ ShareOver60,data=dat)
summary(model4)
f.robftest(model4, var = "ShareOver60")


model5 <- rlm(Y1893_94 ~ GDPpC1888,data=dat)
summary(model5)
f.robftest(model5, var = "GDPpC1888")

model6 <- rlm(Y1893_94 ~ ShareIndustry1888,data=dat)
summary(model6)
f.robftest(model6, var = "ShareIndustry1888")


model7 <- rlm(Y1893_94 ~ ShareAgriculture1888,data=dat)
summary(model7)
f.robftest(model7, var = "ShareAgriculture1888")

model8 <- rlm(Y1893_94 ~ Städte,data=dat)
summary(model8)
f.robftest(model8, var = "StädteUrban districts")


model9 <- rlm(Y1889_90 ~ Fläche,data=dat)
summary(model9)
f.robftest(model9, var = "Fläche")

model10 <- rlm(Y1893_94 ~ RailwayStations1890p1000,data=dat)
summary(model10)
f.robftest(model10, var = "RailwayStations1890p1000")

model11 <- rlm(Y1893_94 ~ RailwayStations1894p1000,data=dat)
summary(model11)
f.robftest(model11, var = "RailwayStations1894p1000")

modelaa <- rlm(Y1893_94 ~ Y1889_90,data=dat)
summary(modelaa)
f.robftest(modelaa, var = "Y1889_90")

modelab <- rlm(Y1893_94 ~ Y1889_93,data=dat)
summary(modelab)
f.robftest(modelab, var = "Y1889_93")