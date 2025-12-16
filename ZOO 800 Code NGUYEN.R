# J. Nguyen
# 15 Dec 2025
# ZOO 800 Final Code

#set working directory
#if using MacOS, right click folder and click "copy" -- this will give you the chain to get to the folder needed

#### Load Packages and Data ####

#load packages
library(dplyr)
library(ggplot2)
library(dplyr)
library(stringr)
library(tidyr)
library(tidyverse)
library(lme4)
library(lmerTest)  # for t-values (close to 2 significant)
library(dplyr)

#read in .csv files from folder
#YaharaMaster is project name... this also includes non-Yahara survey data. 
#This is processed GC data: conc, percent sat, etc
YaharaMaster <- read.csv("YaharaGasMasterData.csv")
YaharaMaster$sample_date <- as.Date(YaharaMaster$sample_date, format = "%m/%d/%y")
YaharaMaster$sample_date <- format(YaharaMaster$sample_date, "%Y-%m-%d")

# Subset Yahara (Site == "YR")
Yahara <- YaharaMaster %>%
  filter(River == "YR")

# Subset Survey data AKA everything else (excluding "YR")
Survey <- YaharaMaster %>%
  filter(River != "YR")

#Site data is additional collected data: depth, DO, temp, velocity, etc.
SiteDataAll <- read.csv("Site Data - Site Data.csv")

#add sediment depth variable column
SiteDataAll$SedDepth <- SiteDataAll$depthToRefusal - SiteDataAll$depth
SiteData <- SiteDataAll %>% 
  filter(sample_date >= as.Date("2025-06-14"))

#now subset to be Yahara or Survey site data

# Subset Yahara (Site == "YR")
SiteDataYahara <- SiteDataAll %>%
  filter(River == "YR")

# macrophyte data for Yahara 
Macrophyte <- read.csv("Macrophyte Data -  Macrophytes.csv")
Macrophyte$sample_date <- as.Date(Macrophyte$sample_date, format = "%d%b%y")
Macrophyte$sample_date <- format(Macrophyte$sample_date, "%Y-%m-%d")
Macrophyte$sample_date <- as.Date(Macrophyte$sample_date)

MacrophyteCombinedOnly <- Macrophyte %>%
  filter(Species == "Combined")



#### Data Cleaning ####

#filter out post-removal dates
YaharaRemoved <- Yahara %>%
  filter(is.na(SampleType), sample_date >= as.Date("2025-06-14")) 

# Remove top 2.5% of values for outlier control
upper_cutoff <- quantile(YaharaRemoved$CH4PercSat, probs = 0.975, na.rm = TRUE)
YaharaRemoved_clean <- YaharaRemoved %>%
  filter(CH4PercSat <= upper_cutoff)

#### Presence/Absence Analysis ####

# presence/absence difference between clear and veg
t.test(YaharaRemoved_clean$CH4PercSat[YaharaRemoved_clean$Reach=="Clear"], YaharaRemoved_clean$CH4PercSat[YaharaRemoved_clean$Reach=="Veg"])

# summary for mean and standard deviation
YaharaRemoved_clean %>%
  group_by(Reach) %>%
  summarise(
    mean_CH4 = mean(CH4PercSat, na.rm = TRUE),
    sd_CH4   = sd(CH4PercSat, na.rm = TRUE),
    n        = sum(!is.na(CH4PercSat)) )

# plot differences between reaches
ggplot(filter(YaharaRemoved_clean, is.na(SampleType), sample_date >= as.Date("2025-06-14")), 
       aes(x = Reach, y = CH4PercSat, fill = Reach)) +
  geom_boxplot() +
  labs(
    title = "CH4 Percent Sat",
    x = "Macrophyte Exclusion Treatment",
    y = "CH4 Percent Saturation") 




#### Macrophyte influence on GHGs ####

YaharaExperimental <- filter(Yahara, is.na(SampleType))
YaharaExperimental$sample_date <- as.Date(YaharaExperimental$sample_date)

# combine Gas and Macrophyte data into one dataframe
GasAndMacrophyte <- YaharaExperimental %>%
  left_join(MacrophyteCombinedOnly, by = c("Site", "sample_date"))

# remove those two crazy outliers from Veg_3 on July 7 (this was covered in outlier analysis earlier also)
GasAndMacrophyteCleaned <- GasAndMacrophyte %>%
  filter(!row_number() %in% c(52, 54)) 

# summary statistics (mean and standard dev)
GasAndMacrophyteCleaned %>%
  group_by(Reach.x) %>%
  summarise(
    mean_dry_weight = mean(DryWeightGrams, na.rm = TRUE),
    n = sum(!is.na(DryWeightGrams))
  )

ggplot(GasAndMacrophyteCleaned, aes(x = DryWeightGrams, y = CH4PercSat)) +
  geom_point(aes(color = Site), size = 3) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  labs(
    title = "CH4 vs Combined Macrophyte Biomass",
    x = "Macrophyte Biomass (g dry weight)",
    y = "CH4 Percent Saturation"
  )

mixed_model_CH4_biomass_ReachOnly <- lmer(CH4PercSat ~ DryWeightGrams + (1 | Reach.x), data = GasAndMacrophyteCleaned)
summary(mixed_model_CH4_biomass_ReachOnly) # not significant relationship


# interaction model 

model_interaction <- lmer(
  CH4PercSat ~ DryWeightGrams * Reach.x + (1 | Reach.x),
  data = GasAndMacrophyteCleaned)

summary(model_interaction)

ggplot(GasAndMacrophyteCleaned, aes(x = DryWeightGrams, y = CH4PercSat, color = Reach.x)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "CH4 vs Biomass with Reach-Specific Trends",
    x = "Macrophyte Biomass (g dry weight)",
    y = "CH4 Percent Saturation"
  ) +
  scale_color_discrete(name = "Reach")

qqnorm(resid(model_interaction))
qqline(resid(model_interaction))

resid_interaction <- residuals(model_interaction)
fitted_interaction <- fitted(model_interaction)

plot(fitted_interaction, resid_interaction,
     xlab = "Fitted values",
     ylab = "Residuals",
     main = "Residuals vs Fitted (Interaction Model)")
abline(h = 0, col = "red", lty = 2)
