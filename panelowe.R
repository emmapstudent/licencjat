#Ustawianie working directory
setwd("/Users/emmapanasiuk/Licencjat_WNE/dane")
#Biblioteki
if(!require(tidyverse)){install.packages("tidyverse")}
if(!require(zoo)){install.packages("zoo")}
if(!require(haven)){install.packages("haven")}
if(!require(fixest)){install.packages("fixest")}
library(tidyverse) 
library(dplyr)
library(zoo)
library(haven)
library(tidyr)
library(ggplot2)
library(lmtest)
library(tseries)
library(stringr)
library(fixest)
library(lmtest)
library(stargazer)
library(corrplot)
library(slider)
library(olsrr)
library(modelsummary)
library(robust)
library(sandwich)
library(car)

#Wczytanie danych
dane_model_ts <- read.csv("IVS.csv",
                          header=T,
                          sep=",",
                          dec=".")

#Sprawdzenie poprawności zmiennej polaryzacji
albania_1998 <- filter(dane_model_ts, Country.Code == "ALB" & year == "1998")
sum(albania_1998$E036, na.rm=TRUE)
albania_1998 <- albania_1998 %>%
  mutate(sd = (E036-3.511512)^2)
sum(albania_1998$sd)

#Dodanie brakujących kodów ALPHA-3
miss <- filter(dane_model_ts, is.na(Country.Code))
print(unique(miss$COW_NUM))
impute_alpha3 <- function(df){
  cow_to_iso <- c(
    "2"="USA",
    "20"="CAN",
    "200"="GBR",
    "201"="GBR",
    "202"="GBR",
    "205"="IRL",
    "210"="NLD",
    "211"="BEL",
    "212"="LUX",
    "220"="FRA",
    "225"="CHE",
    "230"="ESP",
    "235"="PRT",
    "255"="DEU",
    "290"="POL",
    "305"="AUT",
    "310"="HUN",
    "316"="CZE",
    "317"="SVK",
    "325"="ITA",
    "338"="MLT",
    "339"="ALB",
    "341"="MNE",
    "343"="MKD",
    "344"="HRV",
    "346"="BIH",
    "347"="XKX",
    "348"="SRB",
    "349"="SVN",
    "350"="GRC",
    "352"="CYP",
    "353"="CYP",
    "355"="BGR",
    "359"="MDA",
    "360"="ROU",
    "365"="RUS",
    "366"="EST",
    "367"="LVA",
    "368"="LTU",
    "369"="UKR",
    "370"="BLR",
    "371"="ARM",
    "372"="GEO",
    "373"="AZE",
    "375"="FIN",
    "380"="SWE",
    "385"="NOR",
    "390"="DNK",
    "395"="ISL",
    "640"="TUR"
  )
  missing <- is.na(df$Country.Code) & !is.na(df$COW_NUM)
  df$Country.Code[missing] <- cow_to_iso[as.character(df$COW_NUM[missing])]
  return(df)
}

dane_model_ts <- impute_alpha3(dane_model_ts)

dane_model_ts <- filter(dane_model_ts, E035 != -4 & E036 != -4 & E037 != -4)
dane_model_ts <- subset(dane_model_ts, select = -c(X))

#Dodanie zmiennej polaryzacji
country_sd_ts <- dane_model_ts %>%
  group_by(Country.Code,year) %>%
  summarise(across(E035:E037, \(x) sd(x, na.rm = TRUE)))

dane_model_ts_pol <- dane_model_ts %>%
  left_join(country_sd_ts, by = c('Country.Code'='Country.Code', 'year'='year'))
dane_model_ts_pol <- select(dane_model_ts_pol, -c(weight, eq_weight, E035.x:E037.x))

#Dodanie zmiennej zaufania
trust_df <- dane_model_ts_pol %>%
  group_by(Country.Code, year) %>%
  summarise(trust = 1/(mean(A165[A165 > 0], na.rm = TRUE)), .groups = "drop")


dane_model_ts_pol <- left_join(dane_model_ts_pol, trust_df,
                               by = c("Country.Code", "year"))

dane_model_ts_pol <- select(dane_model_ts_pol, -c(A165, COW_NUM))
dane_model2_ts_pol <- distinct(dane_model_ts_pol)


#Wczytanie reszty danych
zmienne_ts <- read.csv("zmienne2.csv",
                    header=T,
                    sep=",",
                    dec=".")
zmienne_ts <- subset(zmienne_ts, select = -c(X))

#Dodanie danych dla migrantów
zmienne_ts <- zmienne_ts %>%
  group_by(Country.Code) %>%
  mutate(Migrants_interp = na.approx(Migrants, Year, na.rm = FALSE))

#Dodanie jakości mediów
#media <- read.csv("press.freedom.csv",
#                  header=T,
#                  sep=",",
#                  dec=".")
#media <- select(media, -c(Entity))
#media$Code <- str_trim(media$Code)

#zmienne_ts <- zmienne_ts %>%
#  left_join(media, by = c('Country.Code'='Code', 'Time'='Year'))

zmienne_ts <- zmienne_ts %>%
  group_by(Country.Code) %>%
  arrange(Year) %>%
  mutate(GDP.per.capita_av = slide_dbl(
    GDP.per.capita,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE 
  ),
  Expenditure_av = slide_dbl(
    Expenditure,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  Unemployment.modeled_av = slide_dbl(
    Unemployment.modeled,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  )

#Połączenie 
dane_model2_ts_pol <- dane_model2_ts_pol %>%
  left_join(zmienne_ts, by = c('Country.Code'='Country.Code', 'year'='Year'))

dane_model2_ts_pol <- select(dane_model2_ts_pol, -c(Country))

dane_model2_ts_pol <- rename(dane_model2_ts_pol, INCOME=E035.y, 
                             BUSINESS=E036.y, RESPONS=E037.y)

cols <- which(names(dane_model2_ts_pol) == "trust"):
  which(names(dane_model2_ts_pol) == "Unemployment.modeled_av")

for (i in cols) {
  cat(names(dane_model2_ts_pol)[i], ":", sum(is.na(dane_model2_ts_pol[[i]])), "\n")
}


model_short <- subset(dane_model2_ts_pol, select = c(Country.Code:Unemployment.modeled_av))
model_short <- subset(model_short, select = -c(Migrants, Gini))
model_short <- na.omit(model_short)
model_short <- rename(model_short, Gini = Gini2,
                      Trust = trust,
                      Migrants = Migrants_interp)

length(unique(model_short$Country.Code))
print(unique(model_short$year))
length(unique(model_short$year))

#Rozklad zmiennych objasnianych
jarque.bera.test(model_short$INCOME)
jarque.bera.test(model_short$BUSINESS)
jarque.bera.test(model_short$RESPONS) #maja rozklad normalny

par(mfrow = c(2,3))

hist(model_short$INCOME,
     col="lightblue",
     border="black",
     xlab = " ",
     main = "Income equality, E035")

hist(model_short$BUSINESS,
     col="lightblue",
     border="black",
     xlab = " ",
     main = "Private vs state ownership of business, E036")

hist(model_short$INCOME,
     col="lightblue",
     border="black",
     xlab = " ",
     main = "Personal responsibility, E037")

par(mfrow = c(1,1))

objasniana <- subset(model_short, select = c(INCOME:RESPONS))
stargazer(
  objasniana,
  type = "html",
  out  = "questions.html",
  covariate.labels = c("Income equality, E035",
                       "Private vs state ownership of business, E036",
                       "Personal responsibility, E037"))


objasniajace <- subset(model_short, 
                       select =
                         c(Trust:Migrants))
objasniajace <- mutate(objasniajace, log.GDP.per.capita = log(GDP.per.capita))
objasniajace <- subset(objasniajace, select = 
                     -c(GDP.per.capita))

stargazer(
  objasniajace,
  type = "html",
  out  = "objasniajace.html",
  covariate.labels = c("Trust",
                       "Expenditure",
                       "Population density",
                       "Unemployment rate",
                       "Internet access",
                       "Population aged 65+",
                       "Liberal democracy score",
                       "Years of schooling",
                       "Gini coefficient",
                       "Share of migrants",
                       "Log GDP per capita"))

#Macierz korelacji zmiennych
#cor(dane_model3_ts_pol$Press.Freedom.Index, dane_model3_ts_pol$Liberal.Dem,
#    method = "spearman")

M<-cor(objasniajace, method = "spearman")
corrplot(M, method = "circle", tl.cex = 0.5)
corrplot(M, method = "number", tl.cex = 0.5)

M2 <- cor(objasniana, method = "spearman")
corrplot(M2, method="circle", tl.cex = 0.5)

length(unique(model_short$Country.Code))
length(unique(model_short$year))
print(unique(model_short$year))

#Mapka
years <- c(2017, 2018, 2019, 2020, 2022)
map <- subset(dane_model2_ts_pol, select = c(RESPONS, Country.Code, year))
map <- filter(map, year %in% years)
write.csv(map, "/Users/emmapanasiuk/Licencjat_WNE/dane/map.csv")

################
#REGRESJE
reg_as <- feols(INCOME ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
               Expenditure + Pop.Density + Unemployment.modeled + Internet + 
               Pop.65.Plus + Schooling.Years + Gini + Migrants | 
               Country.Code + year, 
               vcov = ~Country.Code + year, data = model_short)
summary(reg_as)
model_short <- model_short[obs(reg_as), ]

r1 <- lm(INCOME ~ Trust + log(GDP.per.capita) + 
                Expenditure + Pop.Density + Unemployment.modeled + Internet + 
                Pop.65.Plus + Schooling.Years +
                Gini + Migrants + 
                factor(Country.Code) + factor(year), data = model_short)
resettest(r1, power = 2:3, type = "fitted")

reg_asl <- lm(INCOME ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
              Expenditure + Pop.Density + Unemployment.modeled + Internet + 
              Pop.65.Plus + Schooling.Years +
              Gini + Migrants + 
              factor(Country.Code) + factor(year), data = model_short)
resettest(reg_asl, power = 2:3, type = "fitted")
summary(reg_asl)
bptest(reg_asl)

macierz_a = vcovHC(reg_asl, type="HC3")
white1 = coeftest(reg_asl, vcov.=vcovHC(reg_asl, type="HC3"))
show(white1)

#WMNK
plot(reg_asl, which=1)

plot(model_short$GDP.per.capita, reg_asl$residuals,
     xlab = "Log GDP per capita",
     ylab = "Standard errors")
abline(h = 0, col = "red")

bptest(reg_asl, ~log(GDP.per.capita) + I(log(GDP.per.capita)^2), 
       data=model_short, studentize = T) 

model_wmnk <- lm(INCOME ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
                 Expenditure + Pop.Density + Unemployment.modeled + Internet + 
                 Pop.65.Plus + Schooling.Years +
                 Gini + Migrants + 
                 factor(Country.Code) + factor(year), 
                 weights = 1/log(GDP.per.capita), data = model_short)
bptest(model_wmnk)
#SUMNK
e = reg_asl$residuals
e2 = e^2
ln_e2 = log(e2)
regresja_pomocnicza = lm(ln_e2 ~
                           log(model_short$GDP.per.capita) + 
                           I(log(model_short$GDP.per.capita)^2) + 
                           model_short$Expenditure +
                           model_short$Pop.Density +
                           model_short$Unemployment.modeled +
                           model_short$Internet +
                           model_short$Pop.65.Plus +
                           model_short$Schooling.Years +
                           model_short$Gini +
                           model_short$Migrants +
                           model_short$Country.Code +
                           model_short$year)
ln_e2_hat = fitted(regresja_pomocnicza)
e2_hat = exp(ln_e2_hat)
model_sumnk <- lm(INCOME ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
                Expenditure + Pop.Density + Unemployment.modeled + Internet + 
                Pop.65.Plus + Schooling.Years +
                Gini + Migrants + 
                factor(Country.Code) + factor(year), 
                data = model_short, weights=1/e2_hat)
bptest(model_sumnk, studentize = T) #nie pomogło

reg_bs <- feols(BUSINESS ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
                Expenditure + Pop.Density + Unemployment.modeled + Internet + 
                Pop.65.Plus + Schooling.Years + Gini + Migrants | 
                Country.Code + year, vcov = ~Country.Code + year, data = model_short)
summary(reg_bs)

reg_bsl <- lm(BUSINESS ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
               Expenditure + Pop.Density + Unemployment.modeled + Internet + 
               Pop.65.Plus + Schooling.Years +
               Gini + Migrants +
               factor(Country.Code) + factor(year), data = model_short)
resettest(reg_bsl, power = 2:3, type = "fitted")
summary(reg_bsl)
bptest(reg_bsl)

r2 <- lm(BUSINESS ~ Trust + log(GDP.per.capita) + 
           Expenditure + Pop.Density + Unemployment.modeled + Internet + 
           Pop.65.Plus + Schooling.Years +
           Gini + Migrants + 
           factor(Country.Code) + factor(year), data = model_short)
resettest(r2, power = 2:3, type = "fitted")

macierz_b = vcovHC(reg_bsl, type="HC3")
white2 = coeftest(reg_bsl, vcov.=vcovHC(reg_bsl, type="HC3"))
show(white2)

reg_cs <- feols(RESPONS ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
                Expenditure + Pop.Density + Unemployment.modeled + Internet + 
                Pop.65.Plus + Schooling.Years + Gini + Migrants | 
                Country.Code + year, vcov = ~Country.Code + year, data = model_short)
summary(reg_cs)

reg_csl <- lm(RESPONS ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
               Expenditure + Pop.Density + Unemployment.modeled + Internet + 
               Pop.65.Plus + Schooling.Years +
               Gini + Migrants +
               factor(Country.Code) + factor(year), data = model_short)
resettest(reg_csl, power = 2:3, type = "fitted")
summary(reg_csl)
bptest(reg_csl)

r3<- lm(RESPONS ~ Trust + log(GDP.per.capita) + 
           Expenditure + Pop.Density + Unemployment.modeled + Internet + 
           Pop.65.Plus + Schooling.Years +
           Gini + Migrants + 
           factor(Country.Code) + factor(year), data = model_short)
resettest(r3, power = 2:3, type = "fitted")

macierz_c = vcovHC(reg_csl, type="HC3")
white3 = coeftest(reg_csl, vcov.=vcovHC(reg_csl, type="HC3"))
show(white3)

modelsummary(list("INCOME"=reg_as, "BUSINESS"=reg_bs, "RESPONSIBILITY"=reg_cs), 
             statistic = "p.value", stars = TRUE, 
             gof_omit = "IC|R2 Within|RMSE", 
             output = "general.html")

modelsummary(list("INCOME"=white1, "BUSINESS"=white2, "RESPONSIBILITY"=white3), 
             statistic = "p.value", stars = TRUE, 
             gof_omit = "IC|R2 Within|RMSE", coef_omit = "year|Country.Code",
             output = "general2.html")

#Specyfikacja
linearHypothesis(model = reg_asl, c("Trust", "Expenditure", "Unemployment.modeled",
                                   "Pop.65.Plus", "Schooling.Years","Migrants"), vcov.=macierz_a)

linearHypothesis(model = reg_bsl, c("Trust", "Expenditure", "Unemployment.modeled",
                                   "Pop.65.Plus", "Schooling.Years","Migrants"), vcov.=macierz_b)

linearHypothesis(model = reg_csl, c("Trust", "Expenditure", "Unemployment.modeled",
                                   "Pop.65.Plus", "Schooling.Years","Migrants"), vcov.=macierz_c)

reg_a <- feols(INCOME ~ log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
               Pop.Density + Internet + Gini + 
               Liberal.Dem:Internet + Liberal.Dem:Gini | 
               Country.Code + year, 
               vcov = ~Country.Code + year, data = model_short)
summary(reg_a)
reg_la <- lm(INCOME ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
                 Pop.Density + Internet + Gini + 
                 Liberal.Dem:Internet + Liberal.Dem:Gini +
                 factor(Country.Code) + factor(year), data = model_short)
resettest(reg_la, power = 2:3, type = "fitted")

macierz1s = vcovHC(reg_la, type="HC3")
white1s = coeftest(reg_la, vcov.=vcovHC(reg_la, type="HC3"))
show(white1s)

reg_b <- feols(BUSINESS ~ log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
               Pop.Density + Internet + Gini + 
               Liberal.Dem:Internet + Liberal.Dem:Gini | 
               Country.Code + year, 
               vcov = ~Country.Code + year, data = model_short)
summary(reg_b)
reg_lb <- lm(BUSINESS ~  Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
               Pop.Density + Internet + Gini + 
               Liberal.Dem:Internet + Liberal.Dem:Gini +
               factor(Country.Code) + factor(year), data = model_short)
resettest(reg_lb, power = 2:3, type = "fitted")

macierz = vcovHC(reg_lb, type="HC3")
white2s = coeftest(reg_lb, vcov.=vcovHC(reg_lb, type="HC3"))
show(white2s)

reg_c <- feols(RESPONS ~ log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
               Pop.Density + Internet + Gini + 
               Liberal.Dem:Internet + Liberal.Dem:Gini | 
               Country.Code + year, 
               vcov = ~Country.Code + year, data = model_short)
summary(reg_c)
reg_lc <- lm(RESPONS ~ Trust + log(GDP.per.capita) + I(log(GDP.per.capita)^2) + 
               Pop.Density + Internet + Gini + 
               Liberal.Dem:Internet + Liberal.Dem:Gini +
               factor(Country.Code) + factor(year), data = model_short)
resettest(reg_lc, power = 2:3, type = "fitted")

macierz = vcovHC(reg_lc, type="HC3")
white3s = coeftest(reg_lc, vcov.=vcovHC(reg_lc, type="HC3"))
show(white3s)

modelsummary(list("INCOME"=reg_a, "BUSINESS"=reg_b, "RESPONSIBILITY"=reg_c), 
             statistic = "p.value", stars = TRUE, 
             gof_omit = "IC|R2 Within|RMSE", 
             output = "specific.html")

modelsummary(list("INCOME"=white1s, "BUSINESS"=white2s, "RESPONSIBILITY"=white3s), 
             statistic = "p.value", stars = TRUE, 
             gof_omit = "IC|R2 Within|RMSE", coef_omit = "year|Country.Code",
             output = "specific2.html")

jarque.bera.test(reg_asl$residuals)
jarque.bera.test(reg_bsl$residuals)
jarque.bera.test(reg_csl$residuals)

jarque.bera.test(reg_a$residuals)
jarque.bera.test(reg_b$residuals)
jarque.bera.test(reg_c$residuals)

plot(reg_asl, which=2)

residuals1 <- residuals(reg_asl)
residuals2 <- residuals(reg_bsl)
residuals3 <- residuals(reg_csl)

Box.test(residuals1, type = "Ljung-Box", lag = 10)
Box.test(residuals2, type = "Ljung-Box", lag = 10)
Box.test(residuals3, type = "Ljung-Box", lag = 10)

residuals4 <- residuals(reg_la)
residuals5 <- residuals(reg_lb)
residuals6 <- residuals(reg_lc)

Box.test(residuals4, type = "Ljung-Box", lag = 10)
Box.test(residuals5, type = "Ljung-Box", lag = 10)
Box.test(residuals6, type = "Ljung-Box", lag = 10)

plot(reg_asl, which=4)
plot(reg_asl, which=5)

plot(reg_bsl, which=4)
plot(reg_bsl, which=5)

plot(reg_csl, which=4)
plot(reg_csl, which=5)