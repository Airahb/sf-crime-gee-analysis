#import files
library(readr)
SF_arson_byhood <- read_csv("Data/SF_arson_byhood.csv")
SF_ndvi_mean <- read_csv("Data/sfcrime_ndvi_mean.csv")
SF_stddev <- read_csv("Data/sfcrime_stddev.csv")

#select variables
library(dplyr)

ndvi <- SF_ndvi_mean %>%
  select(name, mean)

elev_sd <- SF_stddev %>%
  select(name, stdDev)

crime <- SF_arson_byhood %>%
  select(name, Crime_Density)

#rename
colnames(ndvi)[2] <- "NDVI_mean"
colnames(elev_sd)[2] <- "elevation_sd"

#merge
ndvi_stdv <- inner_join(ndvi, elev_sd, by = "name")

crime_ndvi_stdv <- inner_join(ndvi_stdv, crime, by = "name")

#regressions
library(lmtest)
library(sandwich)

# Model 1
m1 <- lm(Crime_Density ~ elevation_sd, data = crime_ndvi_stdv)
coeftest(m1, vcov = vcovHC(m1, type = "HC1"))

# Model 2
m2 <- lm(Crime_Density ~ elevation_sd + NDVI_mean, data = crime_ndvi_stdv)
coeftest(m2, vcov = vcovHC(m2, type = "HC1"))

#summary
summary(m1)
summary(m2)