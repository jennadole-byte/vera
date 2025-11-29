# File Information###################################################
#
# Script File Name: Vera_Assignment_JDole
# Office: San Francisco District Attorney's office
# Project: Hiring Assignment for Senior Research Associate

# R Version: 4.1.0 (2021-05-18 ucrt) -- "Camp Pontanezen"
# File Creation Date: 28 November 2025
# File Author: Jenna Dole
#
# Files Used/Required:
#   RP_SRA_Candidate_Assignment_Data.xlsx 
#
# Set Up #######################################################################

gc(rm(list=ls()))
Sys.setenv(TZ='EST') 
options(scipen=999)

## Install and Load Packages ===================================================
install.packages(tidyverse)
install.packages(readxl)
install.packages(lubridate)
install.packages(dplyr)
install.packages(data.table)
install.packages(ggplot2)

library(tidyverse)
library(readxl)
library(lubridate)
library(dplyr)
library(data.table)
library(ggplot2)

# also set the table function default to be including NAs in output
table <- purrr::partial(base::table, exclude = FALSE)

## Set file path ###############################

file_path <- "/Users/jennadole/Library/CloudStorage/Box-Box/Jobs/Vera"

## Upload Data File ===========================================================

dao_df <- read_xlsx(paste0(file_path, "/RP_SRA_Candidate_Assignment_Data.xlsx")) 
colnames(dao_df)

# Initial Checks of the Data ==================================================

## Missing and Ids ####
# check missingness      
sapply(dao_df, function(x) sum(is.na(x)))
# filing_date = 3; crime_type = 8

# check n for all ID variables
n_distinct(dao_df$incident_number) # 3054
n_distinct(dao_df$court_number) # 3223 
# Note: each line represents a unique court number, but there could be multiple court numbers per incident number
# court_number = SF Superior Court case number, unique to each defendant per incident

# do some check of the rows with more than one incident_number
check_multi_incid <- (dao_df %>% count(incident_number)) %>% # count rows per incident_number
  filter(n > 1)
table(check_multi_incid$n)
# 137 obs. 2=117; 3=17; 6=2; 9=1

check_multi_incid <- check_multi_incid %>%
  left_join(dao_df %>% select(incident_number, court_number, arrest_date))
# Note: multiple defendants per incident with same or different arrest dates

## Dates ####
class(dao_df$arrest_date)
class(dao_df$filing_date)
class(dao_df$disposition_date)

summary(dao_df$arrest_date) # all 2024
summary(dao_df$filing_date) # ranges from May 2020 to June 2025
summary(dao_df$disposition_date) # ranges from Jan 2024 to Nov 2025

## Crime Type ####
table(dao_df$crime_type)
# 34 different crime types - most serious type among charges filed by SFDA
table(dao_df$filed_case_type)
# fel=1555; misd=1668
table(dao_df$dv_case)
# no=2930; yes=293

## Disposition ####
table(dao_df$disposition_code)
table(dao_df$disposition_description) #30 different codes
table(dao_df$case_status)
# Acquittal, Conviction, Dismissal, Pled Guilty to Other Case or Other DA Action, Successful Diversion
table(dao_df$disposition_code, dao_df$disposition_description)
table(dao_df$disposition_description, dao_df$case_status)

# Analyses=====================================================================

## Crime type ####

crime_type<-dao_df %>%
  group_by(crime_type) %>%
  summarise(Percentage = n()/nrow(dao_df)*100) # create percentage for each crime type

### Top 5 charges ####
top_five<-crime_type %>%
  arrange(desc(Percentage))%>% # sort by highest percentages
  slice(1:5) # limit to top 5 charges
table(dao_df$crime_type)

### Overarching crime type ####

# roll 34 crime types up into violent, drug, property, public order, other
table(dao_df$crime_type)

dao_df$crime_type_ov <- NA
dao_df$crime_type_ov[dao_df$crime_type =="Annoy/Molest Children"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Arson"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Assault"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Assault and Battery"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Burglary"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Disorderly Conduct"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="Disturbing Peace"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="DUI"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="Forcible Rape"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Forgery, Checks, Access Cards"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Hit-and-Run"] <- "Violent" 
dao_df$crime_type_ov[dao_df$crime_type =="Indecent Exposure"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="Kidnapping"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Lewd Conduct"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="Lewd or Lascivious"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="Liquor Laws"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="Local SF Ordinance"] <- "Public Order" # or other
dao_df$crime_type_ov[dao_df$crime_type =="Malicious Mischief"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Manslaughter - Vehicular"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Marijauana"] <- "Drug"
dao_df$crime_type_ov[dao_df$crime_type =="Motor Vehicle Theft"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Narcotics"] <- "Drug"
dao_df$crime_type_ov[dao_df$crime_type =="Motor Vehicle Theft"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Other"] <- "Other"
dao_df$crime_type_ov[dao_df$crime_type =="Other Sex Law Violations"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Other Theft"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Petty Theft"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Prostitution"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="Robbery"] <- "Violent"
dao_df$crime_type_ov[dao_df$crime_type =="Selected Traffic"] <- "Public Order"
dao_df$crime_type_ov[dao_df$crime_type =="Theft"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Trespassing"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Vandalism"] <- "Property"
dao_df$crime_type_ov[dao_df$crime_type =="Weapons"] <- "Other"
dao_df$crime_type_ov[dao_df$crime_type =="Willful Homicide (Att.)"] <- "Violent"

table(dao_df$crime_type_ov)

# Create new variable with percent of charges that are violent, property, etc.
crime_type2<-dao_df %>%
  group_by(crime_type_ov) %>%
  summarise(Percentage = n()/nrow(dao_df)*100) # create percentage for each overall crime type
crime_type2<-crime_type2 %>%
  mutate(Percentage = round(Percentage, digits = 1))

# Bar graph of most serious filing charge types
# drop missing row (missing 8 or .2%)
crime_bar <- crime_type2 %>%
  filter(!is.na(crime_type_ov))

crimetype_bar_graph <- 
  ggplot(crime_bar,aes(x = (crime_type_ov), y = Percentage, fill = crime_type_ov)) +
  geom_bar(stat = "identity", position = "dodge") +
  ylim(0, 100)+
  labs(
    title = "Overarching Crime Type",
    x = "Type of Filing Charge",
    y = "Percent of Cases",
  )+
  scale_fill_brewer(palette = "Dark2")+
  geom_text(aes(label = paste0(Percentage, "%"), vjust = -2))+
  theme_classic()+
  theme(text = element_text(family = "Times", face="bold", size =15)) +
  theme(axis.title.x = element_text(vjust = -0.5))+
  theme(legend.position = "none") 
  
ggsave("crimetype_bar_graph.png",width = 12, height = 6, dpi = 300)

### Case Type - felony, misdemeanor ####
table(dao_df$filed_case_type)

case_type<-dao_df %>%
  group_by(filed_case_type) %>%
  summarise(Percentage = n()/nrow(dao_df)*100) # create percentage for each case type

### Domestic Violence cases by crime and case type ####
table(dao_df$dv_case, dao_df$crime_type)
addmargins(table(dao_df$dv_case, dao_df$crime_type_ov))

addmargins(table(dao_df$dv_case, dao_df$filed_case_type))

## Disposition ####
table(dao_df$case_status)

disp_type<-dao_df %>%
  group_by(case_status) %>%
  summarise(Percentage = n()/nrow(dao_df)*100) # create percentage for each case type

## Time to disposition ####
# create a time to disposition variable
dao_df <- dao_df %>%
  mutate(days_file_disp = as.numeric(difftime(as.Date(disposition_date), as.Date(filing_date), units = "days")))
# check
summary(dao_df$days_file_disp) 
# range of 1 to 1869; 3 missing

### Average time to disposition for all cases (and other descriptives) ####
days_file_disp <- dao_df %>%
  summarise(
    count = n(),
    mean = mean(days_file_disp, na.rm = TRUE),
    median = median(days_file_disp, na.rm = TRUE),
    sd = sd(days_file_disp, na.rm = TRUE),
    min = min(days_file_disp, na.rm = TRUE),
    max = max(days_file_disp, na.rm = TRUE),
    missing = sum(is.na(days_file_disp))
  )

### Average time to disposition by crime type (and other descriptives) ####

days_file_disp_crime <- dao_df %>%
  group_by(crime_type_ov) %>%
  summarise(
    count = n(),
    mean = mean(days_file_disp, na.rm = TRUE),
    median = median(days_file_disp, na.rm = TRUE),
    sd = sd(days_file_disp, na.rm = TRUE),
    min = min(days_file_disp, na.rm = TRUE),
    max = max(days_file_disp, na.rm = TRUE),
    missing = sum(is.na(days_file_disp))
  )


