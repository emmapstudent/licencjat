#Ustawianie working directory
setwd("/Users/emmapanasiuk/Licencjat_WNE/dane")
#Biblioteki
if(!require(tidyverse)){install.packages("tidyverse")}
if(!require(zoo)){install.packages("zoo")}
if(!require(haven)){install.packages("haven")}
if(!require(fixest)){install.packages("fixest")}
if(!require(slider)){install.packages("slider")}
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

#Wczytanie danych
dane_model_ts <- read.csv("IVS.csv",
                          header=T,
                          sep=",",
                          dec=".")

#Dodanie brakujących kodów ALPHA-3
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

#Dodanie zmiennej polaryzacji
country_sd_ts <- dane_model_ts %>%
  group_by(COW_NUM,year) %>%
  summarise(across(E035:E037, sd, na.rm = TRUE))
country_sd_ts
dane_model_ts_pol <- dane_model_ts %>%
  left_join(country_sd_ts, by = c('COW_NUM'='COW_NUM', 'year'='year'))
dane_model_ts_pol <- select(dane_model_ts_pol, -c(X, weight, eq_weight, E035.x:E037.x))

#Dodanie zmiennej zaufania
trust_df <- dane_model_ts_pol %>%
  group_by(COW_NUM, year) %>%
  summarise(trust = mean(1 / A165[A165 > 0], na.rm = TRUE), .groups = "drop")

dane_model_ts_pol <- left_join(dane_model_ts_pol, trust_df,
                               by = c("COW_NUM", "year"))

dane_model_ts_pol <- select(dane_model_ts_pol, -c(A165))
dane_model2_ts_pol <- distinct(dane_model_ts_pol)

#Wczytanie reszty danych
zmienne_ts <- read.csv("Zmienne2.csv",
                       header=T,
                       sep=",",
                       dec=".")

# Zmiana nazw
new_names <- c("Time", "Time.Code", "Country.Name",
               "Country.Code", "GDP.per.capita", "GDP.per.capita.PPP", "Gini",
               "Expenses", "FDI", "Pop.Density", "Unemployment.modeled",
               "Unemployment.national", "Migrants", "Internet", "Education")
zmienne_ts <- zmienne_ts %>% set_names(new_names)

#Usuwanie braków
zmienne_ts <- select(zmienne_ts, -c("Gini"))

#Dodanie Giniego
Gini <- read.csv("Gini_post.csv",
                 header=F,
                 sep=";",
                 dec=".")
Gini <- select(Gini, c(V1, V4, V5))
Gini <- na.omit(Gini)
Gini <- rename(Gini, Country.Name = V1, Time = V4, Gini = V5)
Gini$Country.Name <- str_trim(Gini$Country.Name)
zmienne_ts$Time <- as.integer(zmienne_ts$Time)
zmienne_ts <- zmienne_ts %>%
  left_join(Gini, by = c('Country.Name'='Country.Name', 'Time'='Time'))

#Dodanie danych dla migrantów
zmienne_ts <- zmienne_ts %>%
  group_by(Country.Name) %>%
  mutate(Migrants_interp = na.approx(Migrants, Time, na.rm = FALSE))

#Dodanie jakości mediów i demokracji
media <- read.csv("press.freedom.csv",
                  header=T,
                  sep=",",
                  dec=".")
media <- select(media, -c(Entity))
media$Code <- str_trim(media$Code)

zmienne_ts <- zmienne_ts %>%
  left_join(media, by = c('Country.Code'='Code', 'Time'='Year'))

zmienne_ts <- zmienne_ts %>%
  left_join(media, by = c('Country.Code'='Code', 'Time'='Year'))

democracy <- read.csv("V_Dem2.csv",
                      header=T,
                      sep=",",
                      dec=".")

zmienne_ts <- zmienne_ts %>%
  left_join(democracy, by = c('Country.Code'='country_text_id', 'Time'='year'))

#Dodanie danych demograficznych
demographic <- read.csv("demographic.csv",
                        header=T,
                        sep=",",
                        dec=".")
zmienne_ts <- zmienne_ts %>%
  left_join(demographic, by = c('Country.Name'='country', 'Time'='year'))

zmienne_ts <- rename(zmienne_ts, Population.65 = pop_65_plus, 
                     Electoral.Dem = v2x_polyarchy,
                     Liberal.Dem = v2x_libdem)

school_years <- read.csv("Schooling_years.csv",
                         header=T,
                         sep=",",
                         dec=".")

zmienne_ts <- zmienne_ts %>%
  left_join(school_years, by = c('Country.Code'='Code', 'Time'='Year'))

zmienne_av <- select(zmienne_ts, -c(Country.Name, Time.Code,
                                       GDP.per.capita.PPP,
                                       FDI, Unemployment.national,
                                       Migrants, Press.Freedom.Index.x, 
                                       Press.Freedom.Index.y,
                                       X.x, X.y,
                                       iso3c, post_secondary, 
                                       bachelors, Entity, country_name))

zmienne_av <- zmienne_av %>%
  group_by(Country.Code) %>%
  arrange(Time) %>%
  mutate(GDP.per.capita_av = slide_dbl(
    GDP.per.capita,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE 
  ),
  Expenses_av = slide_dbl(
    Expenses,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  Pop.Density_av = slide_dbl(
    Pop.Density,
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
  Internet_av = slide_dbl(
    Internet,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  Education_av = slide_dbl(
    Education,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  Gini_av = slide_dbl(
    Gini,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  Migrants_interp_av = slide_dbl(
    Migrants_interp,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  Population.65_av = slide_dbl(
    Population.65,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  Schooling.year_av = slide_dbl(
    Both.genders,
    mean,
    .before = 1,
    .after = 1,
    .complete = FALSE),
  )

#Połączenie 
dane_model2_ts_pol <- dane_model2_ts_pol %>%
  left_join(zmienne_av, by = c('Country.Code'='Country.Code', 'year'='Time'))

dane_model2_ts_pol <- rename(dane_model2_ts_pol, INCOME=E035.y, 
                             BUSINESS=E036.y, RESPONS=E037.y, 
                             Schooling.Years = Both.genders)

dane_model3_ts_pol <- na.omit(dane_model2_ts_pol)

model_short <- subset(dane_model2_ts_pol, select=c(Country.Code, year, 
                                                   INCOME, BUSINESS, RESPONS, trust,
                                                   GDP.per.capita, GDP.per.capita_av, 
                                                   Expenses, Expenses_av, 
                                                   Pop.Density, Pop.Density_av,
                                                   Unemployment.modeled, Unemployment.modeled_av, 
                                                   Internet, Internet_av,
                                                   Gini, Gini_av, 
                                                   Migrants_interp, Migrants_interp_av, 
                                                   Liberal.Dem, 
                                                   Population.65, Population.65_av,
                                                   Schooling.Years, Schooling.year_av))

model_short <- na.omit(model_short)

#Determinanty ekonomiczne
reg_economic <- lm(
  INCOME ~ log(GDP.per.capita_av) + Expenses_av + Unemployment.modeled_av + 
    factor(Country.Code) + factor(year),
  data = model_short
)
summary(reg_economic) #nic
resettest(reg_economic, power=2:3, type = "fitted") #0.23

reg_economic_b <- lm(
  BUSINESS ~ log(GDP.per.capita_av) + Expenses_av + Unemployment.modeled_av + 
    factor(Country.Code) + factor(year),
  data = model_short
)
summary(reg_economic_b) #nic
resettest(reg_economic_b, power=2:3, type = "fitted") #0.05

reg_economic_c <- lm(
  RESPONS ~ log(GDP.per.capita_av) + Expenses_av + Unemployment.modeled_av +
    factor(Country.Code) + factor(year),
  data = model_short
)
summary(reg_economic_c) #nic
resettest(reg_economic_c, power=2:3, type = "fitted") #0.1

#Determinanty instytucjonalne
reg_institutional <- lm(INCOME ~ Gini_av + Internet + Schooling.Years + Liberal.Dem +
                          Gini_av:Liberal.Dem +
                        + factor(Country.Code) + factor(year), data = model_short)
summary(reg_institutional) #nic
resettest(reg_institutional, power=2:3, type = "fitted") #0.1

reg_institutional_b <- lm(BUSINESS ~ Gini_av + Internet + Schooling.Years + Liberal.Dem +
                            Gini_av:Liberal.Dem +
                          + factor(Country.Code) + factor(year), data = model_short)
summary(reg_institutional_b) #nic
resettest(reg_institutional_b, power=2:3, type = "fitted") #0.16

reg_institutional_c <- lm(RESPONS ~ Gini_av + Internet + Schooling.Years + Liberal.Dem +
                            Gini_av:Liberal.Dem +
                          + factor(Country.Code) + factor(year), data = model_short)
summary(reg_institutional_c) #Schooling.Years 
resettest(reg_institutional_c, power=2:3, type = "fitted") #0.06

#Determinanty spoleczne
reg_social<- lm(INCOME ~ trust + Pop.Density + Migrants_interp + Population.65 +
                  factor(Country.Code) + factor(year), data = model_short)
summary(reg_social) #nic
resettest(reg_social, power=2:3, type = "fitted") #0.1

reg_social_b<- lm(BUSINESS ~ trust + Pop.Density + Migrants_interp + Population.65 +
                    factor(Country.Code) + factor(year), data = model_short)
summary(reg_social_b) #trust
resettest(reg_social_b, power=2:3, type = "fitted") #0.01

reg_social_c<- lm(RESPONS ~ trust + Pop.Density + Migrants_interp + Population.65 +
                    factor(Country.Code) + factor(year), data = model_short)
summary(reg_social_c) #nic
resettest(reg_social_c, power=2:3, type = "fitted") #0.06

reg_final_a <- lm(INCOME ~ trust + GDP.per.capita_av + Expenses_av + Pop.Density +
                Unemployment.modeled_av + Internet + Gini + Migrants_interp +
                  Liberal.Dem + Population.65 + Schooling.Years, data = model_short)
summary(reg_final_a) #trust, pop.density, szkolnictwo
resettest(reg_final_a, power=2:3, type = "fitted") #0.08

reg_final_b <- lm(BUSINESS ~ trust + GDP.per.capita_av + Expenses_av + Pop.Density +
                    Unemployment.modeled_av + Internet + Gini + Migrants_interp +
                    Liberal.Dem + Population.65 + Schooling.Years, data = model_short)
summary(reg_final_b) #trust, GDP, pop.density, population.65, schooling.years
resettest(reg_final_b, power=2:3, type = "fitted") #0.03

reg_final_c <- lm(RESPONS ~ trust + GDP.per.capita_av + Expenses_av + Pop.Density +
                    Unemployment.modeled_av + Internet + Gini + Migrants_interp +
                    Liberal.Dem + Population.65 + Schooling.Years, data = model_short)
summary(reg_final_c) #trust, GDP, expenses, schooling
resettest(reg_final_c, power=2:3, type = "fitted") #0.36


#Dodanie brakujących kodów ALPHA-3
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