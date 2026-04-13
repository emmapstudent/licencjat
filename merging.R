setwd("/Users/emmapanasiuk/Licencjat_WNE/dane")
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
library(readxl)
library(WDI)

WVS <- read.csv("Time_series.csv",
                  header=T,
                  sep=",",
                  dec=".")
#Dobór danych z WVS (rok, kraj, odpowiedzi na pytania)
WVS2 <- select(WVS, 
               Country.Code=COUNTRY_ALPHA, 
               COW_NUM=COW_NUM, 
               weight=S017, 
               eq_weight=S018, 
               year=S020, 
               E035:E037,
               A165)
WVS2 <- na.omit(WVS2)
#WVS2 <- rename(WVS2, Country.Code = COUNTRY_ALPHA)
write.csv(WVS2, "/Users/emmapanasiuk/Licencjat_WNE/dane/Time_series_WVS.csv")

evs <- read_dta("EVS.dta")
EVS2 <- select(evs, 
               COW_NUM,
               weight=S017,
               eq_weight=S018,
               year=S020,
               E035:E037,
               A165)

ivs <- bind_rows(WVS2, EVS2)
write.csv(ivs, "/Users/emmapanasiuk/Licencjat_WNE/dane/IVS.csv")

#Pobranie danych z World Bank

#data <- WDI(
#  country = "all",
#  indicator = c(
#    GDP.per.capita = "NY.GDP.PCAP.KD",
#    Expenditure      = "NE.CON.GOVT.ZS",
#    Pop.Density    = "EN.POP.DNST",
#    Unemployment.modeled = "SL.UEM.TOTL.ZS",
#    Migrants = "SM.POP.TOTL.ZS",
#    Internet = "IT.NET.USER.ZS",
#    Pop.65.Plus = "SP.POP.65UP.TO.ZS"
#  ),
#  start = 1981,
#  end = 2022,
#)
data <- read.csv("daneloool.csv",
                 header=T,
                 sep=",",
                 dec=".")
zmienne <- select(data, c(country, iso3c, year, GDP.per.capita:Pop.65.Plus))
#write.csv(data, "/Users/emmapanasiuk/Licencjat_WNE/dane/daneloool.csv")

#Wskaźnik demokracji
democracy <- read.csv("V_Dem2.csv",
                      header=T,
                      sep=",",
                      dec=".")

democracy <- subset(democracy, select = -c(v2x_polyarchy))
anti <- anti_join(zmienne, democracy, by = c("iso3c" = "country_text_id"))

zmienne2 <- zmienne %>%
  left_join(democracy, by = c('iso3c'='country_text_id', 'year'='year'))

zmienne2 <- subset(zmienne2, select = -c(X, country_name))
zmienne2 <- rename(zmienne2, Liberal.Dem = v2x_libdem,
                  Country.Code = iso3c, Country = country, Year = year)
zmienne2 <- filter(zmienne2, Country.Code != "")

#Edukacja
school_years <- read.csv("Schooling_years.csv",
                         header=T,
                         sep=",",
                         dec=".")
anti <- anti_join(zmienne2, school_years, by = c("Country.Code" = "Code"))

zmienne2 <- zmienne2 %>%
  left_join(school_years, by = c('Country.Code'='Code', 'Year'='Year'))
zmienne2 <- subset(zmienne2, select = -c(Entity))
zmienne2 <- rename(zmienne2, Schooling.Years = Both.genders)

#Dodanie Giniego
Gini <- read.csv("Gini_post.csv",
                 header=F,
                 sep=";",
                 dec=".")

Gini <- select(Gini, c(V1, V4, V5))
Gini <- rename(Gini, Country.Name = V1, Time = V4, Gini = V5)
Gini$Country.Name <- str_trim(Gini$Country.Name)
Gini <- Gini[-1,]
zmienne2 <- zmienne2 %>%
  left_join(Gini, by = c('Country'='Country.Name', 'Year'='Time'))

#Drugi Gini
Gini2 <- read_excel("Gini2.xlsx")

Gini2_clean <- Gini2 %>%
  filter(
    resource == "Income (net)",  
    scale == "Equivalized",        
    reference_unit == "Person",    
    areacovr == "All",                        
  )

Gini2_clean <- Gini2 %>%
  mutate(
    priority = case_when(
      resource == "Income (net)" &
        scale == "Equivalized" &
        sharing_unit == "Household" ~ 1,  # najlepsze
      
      resource == "Income (net)" ~ 2,   # drugie najlepsze
      
      TRUE ~ 3                         # fallback (np. consumption)
    )
  ) %>%
  group_by(country, year) %>%
  arrange(priority, desc(quality)) %>%
  slice(1) %>%
  ungroup()

Gini2_clean <- subset(Gini2_clean, select = c(country, c3, year, gini))
zmienne2 <- zmienne2 %>%
  left_join(Gini2_clean, by = c('Country'='country', 'Year'='year'))
zmienne2 <- subset(zmienne2, select = -c(c3))
zmienne2 <- rename(zmienne2, Gini2 = gini)

cols <- which(names(zmienne2) == "GDP.per.capita"):
  which(names(zmienne2) == "Gini2")

for (i in cols) {
  cat(names(zmienne2)[i], ":", sum(is.na(zmienne2[[i]])), "\n")
}

write.csv(zmienne2, "/Users/emmapanasiuk/Licencjat_WNE/dane/zmienne2.csv")