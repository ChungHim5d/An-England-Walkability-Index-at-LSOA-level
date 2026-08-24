setwd("~/R_project/England walkability index/")

#======================================================
#packages
#======================================================
library(dplyr)
library(stringr)
library(tidygraph)
library(tidyverse)
library(tmap)
library(janitor)
library(readxl)

#======================================================
#read the BRES extract
#======================================================
BRES_raw = read_csv("data/walkability index/D2bEmploymentmix/BRES.csv",
                    skip = 8, col_names = FALSE,
                    col_types = cols(.default = col_character()))

# Columns containing employment counts
industry_cols = seq(2, 176, by = 2)

# Industry names are stored in the first row
industries = BRES_raw[1, industry_cols] %>% 
  unlist(use.names = FALSE)

# Keep LSOA rows and employment-count columns
bres = BRES_raw %>% 
  filter(str_detect(X1, "^[EW]01\\d{6}\\s*:")) %>% 
  select(1, all_of(industry_cols))

# Give the columns meaningful names
names(bres) = c("area", industries)

# Separate LSOA code/name and convert employment counts to numbers
bres = bres %>% 
  mutate(lsoa21cd = str_extract(area, "^[EW]01\\d{6}"),
         lsoa21nm = str_remove(area, "^[EW]01\\d{6}\\s*:\\s*"),
         .before = 1) %>% 
  select(-area) %>% 
  mutate(across(-c(lsoa21cd, lsoa21nm), as.integer))

#------------------------------------------------------
#clean the col names
#------------------------------------------------------
bres_clean = bres %>% 
  clean_names() %>% 
  pivot_longer(cols = c(-lsoa21cd, -lsoa21nm),
               names_to = "Employment_type", values_to = "Count") %>% 
  filter(str_starts(lsoa21cd, "E"))

#======================================================
##mapping the employment group to 8 tiers and 5 tiers employment categories
#======================================================
bres_share = bres_clean %>% 
  mutate(
    # Extract 2-digit SIC division from Employment_type
    sic_division = as.integer(str_extract(Employment_type, "\\d{2}")),
    
    # EPA-style 8-tier employment grouping
    employment_group_E8 = case_when(
      sic_division %in% c(45, 47)                                        ~ "Retail",
      sic_division %in% c(58:61, 63, 64:66, 68, 70, 77)                  ~ "Office",
      sic_division %in% c(1:3, 5:9, 10:33, 35:37, 41:43, 46, 49:53)      ~ "Industrial",
      sic_division %in% c(38:39, 62, 69, 71:75, 78:82, 94:98)            ~ "Services",
      sic_division %in% c(55:56, 90:93)                                  ~ "Entertainment",
      sic_division == 85                                                 ~ "Education",
      sic_division %in% 86:88                                            ~ "Health",
      sic_division %in% c(84, 99)                                        ~ "Public",
      TRUE                                                               ~ NA_character_
    )
  ) %>% 
  mutate(
    employment_group_E5 = case_when(
      employment_group_E8 == "Retail"                                    ~ "Retail",
      employment_group_E8 == "Industrial"                                ~ "Industrial",
      employment_group_E8 == "Entertainment"                             ~ "Entertainment",
      employment_group_E8 %in% c("Services", "Education", "Health")      ~ "Services",
      employment_group_E8 %in% c("Office", "Public")                     ~ "Office",
      TRUE                                                               ~ NA_character_
    )
  )

#======================================================
#for D2b_E8MixA of 8 tiers
#======================================================
bres_E8mixA = bres_share %>% 
  select(-employment_group_E5) %>% 
  group_by(lsoa21cd, lsoa21nm, employment_group_E8) %>% 
  summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>% 
  group_by(lsoa21cd, lsoa21nm) %>% 
  mutate(TotalEmp     = sum(Count, na.rm = TRUE),
         E8_share     = Count/TotalEmp,
         log_E8_share = log(E8_share),
         E            = if_else(E8_share > 0, E8_share * log(E8_share), 0)) %>% 
  ungroup() %>% 
  group_by(lsoa21cd, lsoa21nm) %>% 
  summarise(E = sum(E, na.rm = TRUE), .groups = "drop") %>% 
  mutate(D2b_E8MixA = -E/log(8))

#======================================================
#for D2a_EpHHm
#======================================================
CensusHousehold = read_excel("data/walkability index/D2bEmploymentmix/CensusHousehold.xlsx",
                             skip = 6)

CensusHousehold_clean = CensusHousehold %>% 
  clean_names() %>% 
  rename(area  = x2021_super_output_area_lower_layer,
         Count = x2021) %>% 
  mutate(employment_group_E5 = "Household",
         lsoa21cd            = str_extract(area, "^[EW]01\\d{6}"),
         lsoa21nm            = str_remove(area, "^[EW]01\\d{6}\\s*:\\s*")) %>% 
  select(lsoa21cd, lsoa21nm, employment_group_E5, Count) %>% 
  filter(str_starts(lsoa21cd, "E"))

bres_EpHHm = bres_share %>% 
  select(-employment_group_E8) %>% 
  group_by(lsoa21cd, lsoa21nm, employment_group_E5) %>% 
  summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>% 
  rbind(CensusHousehold_clean) %>% 
  arrange(lsoa21cd, employment_group_E5) %>% 
  mutate(N = ifelse(Count > 0, 1, 0)) %>% 
  group_by(lsoa21cd, lsoa21nm) %>% 
  mutate(TotalAct     = sum(Count, na.rm = TRUE),
         E5_share     = Count/TotalAct,
         log_E5_share = log(E5_share),
         A            = if_else(E5_share > 0, E5_share * log(E5_share), 0)) %>% 
  ungroup() %>% 
  group_by(lsoa21cd, lsoa21nm) %>% 
  summarise(A = sum(A, na.rm = TRUE),
            N = sum(N, na.rm = TRUE),
            .groups = "drop") %>% 
  mutate(D2a_EpHHm = -A/log(N))

#------------------------------------------------------
#combine and save
#------------------------------------------------------
D2_employment_household = bres_E8mixA %>% 
  left_join(bres_EpHHm, by = c("lsoa21cd", "lsoa21nm")) %>% 
  select(-E, -A, -N)

write_rds(D2_employment_household, "data/processed/03_England_emply_HH_mix.rds")
