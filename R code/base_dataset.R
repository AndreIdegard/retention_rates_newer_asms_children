library(haven)
library(tidyverse)
library(readxl)
library(survival)
library(ggsurvfit)
library(survminer)
library(grid)
library(gridExtra)
library(openxlsx)
library(cowplot)
library(patchwork)
library(gt)
library(ggstream)
library(gtsummary)
library(MatchIt)
library(cobalt)
library(tidycmprsk)
library(showtext)

# Importing of data files

df_asm <- read_csv("") # This file contains ASM periods according to algorithm for each patient (see article for further info), sorted by LopNr and ascending start dates.
asm_list <- read_excel("") # dictionary of ATC codes and their corresponding substance name.
asm_list <- asm_list[order(asm_list$asm_names),]

colnames(df_asm)[colnames(df_asm) == "lopnr"] <- "LopNr"

df_parov <- read_sas("") #Outpatient register
df_parsv <- read_sas("") # Inpatient register

df_parov <- df_parov[, grep("LopNr|hdia|DIA|EKOD|INDATUMA|AR|Index|FODDAT", colnames(df_parov))]
df_parsv <- df_parsv[, grep("LopNr|hdia|DIA|EKOD|INDATUMA|AR|Index|FODDAT", colnames(df_parsv))]

df_case_control <- read_sas("") # list of controls for each case person (not utilized beyond exclusion)

df_parov <- df_parov[!df_parov$LopNr %in% df_case_control$Lopnr_Kontroll, ]
df_parsv <- df_parsv[!df_parsv$LopNr %in% df_case_control$Lopnr_Kontroll, ]

df_pop <- read_sas("") # data on patient characteristics

df_grunduppg <- read_sas("")

df_icd <- read_excel("") # ICD-10 code definitions of each comorbidity.


# INDATUMA is day of hospital visit (YYYYMMDD). If of other format, i.e., erroneous, define as July 1st the year of the visit("AR")
df_parov <- df_parov %>%
  mutate(INDATUMA = ifelse(nchar(INDATUMA) != 8, paste0(AR, "0701"), INDATUMA))
df_parsv <- df_parsv %>%
  mutate(INDATUMA = ifelse(nchar(INDATUMA) != 8, paste0(AR, "0701"), INDATUMA))

df_dors <- read_sas("") #Cause of death register files
df_dors_avi <- read_sas("") #Cause of death register files

#creating regex for each comorebidity definition

icd_sz <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "seizure"])
icd_epil <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "epilepsy"])
icd_se <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "status epilepticus"])
icd_tsc <- df_icd$icd[df_icd$diagnose == "tuberous sclerosis"]
icd_stroke <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "stroke"])
icd_tbi <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "brain trauma"])
icd_heart_disease <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "heart disease"])
icd_brain_tumor <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "brain tumor"])
icd_brain_infection <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "brain infection"])
#icd_psych <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "psychiatry"])
icd_cerebrovasc <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "cerebrovascular disease"])
icd_inborn <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "inborn errors of metabolism"])
icd_intel_dev <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "intellectual_developmental"])
icd_cns_malformations <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "congenital neurological malformations"])
icd_cardiac <- gsub(", ", "|", df_icd$icd[df_icd$diagnose == "cardiac_children"])
icd_psych <- gsub(", ", "|", paste("F06, F07, F09", df_icd$icd[df_icd$diagnose == "psychiatry"], df_icd$icd[df_icd$diagnose == "depression_anxiety"], sep = ", "))


end_follow_up <- "2023-12-31" 

reused_pnr <- df_grunduppg$LopNr[df_grunduppg$AterPnr == 1] #extracting all LopNr where the individual is suspected to have a reused social security number cause inconsistencies in the data

df_list <- list() # creation of dataset by merging a list of datasets.

df_list$lopnr <- tibble(LopNr = sort(unique(df_pop$LopNr)))

# 0 = control, 1 = case w control, 2 = case w/o control.
df_list$group <- tibble(LopNr = df_list$lopnr$LopNr,
                        group = ifelse(df_list$lopnr$LopNr %in% df_case_control$LopNr_Fall, 1,
                                       ifelse(df_list$lopnr$LopNr %in% df_case_control$Lopnr_Kontroll, 0, 2)))

df_list$sex <- df_grunduppg %>% 
  mutate(sex = Kon,
         birth_year = Fodelsear) %>% 
  arrange(LopNr) %>% 
  select(LopNr, sex, birth_year)

df_list$birth_date <- full_join(df_parov %>% select(LopNr, FODDAT) %>% 
                                  group_by(LopNr) %>% 
                                  slice(1),
                                df_parsv %>% select(LopNr, FODDAT) %>% 
                                  group_by(LopNr) %>% 
                                  slice(1),
                                by = join_by(LopNr)) %>% 
  mutate(birth_date = na.omit(c(FODDAT.x, FODDAT.y))[1]) %>% 
  select(LopNr, birth_date)

df_list$death_date <- full_join(df_dors %>% select(LopNr, DODSDAT) %>% 
                                  group_by(LopNr) %>% 
                                  slice_max(as.numeric(DODSDAT)),
                                df_dors_avi %>% select(LopNr, DODSDAT) %>% 
                                  group_by(LopNr) %>% 
                                  slice_max(as.numeric(DODSDAT)),
                                by = join_by(LopNr)) %>% 
  mutate(death_date = na.omit(c(DODSDAT.x, DODSDAT.y))[1]) %>% 
  select(LopNr, death_date)

df_list$index_date <- df_pop %>% select(LopNr, IndexDatum) %>% 
  mutate(index_date = IndexDatum) %>% 
  select(LopNr, index_date)

# Not elegant but working and validated nethod for extracting first date of each comorbidity.
# First each of in- and outpatient files are subset to find all occurences of the condition in question.
# The first occurence is then found for each LopNr.
# The dataset are then merged and the very first date from both for each LopNer is extracted and saved into the list.

df_list$epil <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_epil, fixed = TRUE, x = df_parov)) > 0, ] %>%
                            group_by(LopNr) %>% 
                            slice_min(INDATUMA, with_ties = FALSE) %>%
                            select(LopNr, INDATUMA),
                          df_parsv[rowSums(mapply(grepl, pattern = icd_epil, fixed = TRUE, x = df_parsv)) > 0, ] %>%
                            group_by(LopNr) %>% 
                            slice_min(INDATUMA, with_ties = FALSE) %>%
                            select(LopNr, INDATUMA),
                          by = join_by(LopNr)) %>%
  mutate(first_date_epil = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_epil)

df_list$sz <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_sz, x = df_parov)) > 0, ] %>%
                          group_by(LopNr) %>% 
                          slice_min(INDATUMA, with_ties = FALSE) %>%
                          select(LopNr, INDATUMA),
                        df_parsv[rowSums(mapply(grepl, pattern = icd_sz, x = df_parsv)) > 0, ] %>%
                          group_by(LopNr) %>% 
                          slice_min(INDATUMA, with_ties = FALSE) %>%
                          select(LopNr, INDATUMA),
                        by = join_by(LopNr)) %>%
  mutate(first_date_sz = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_sz)

df_list$se <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_se, fixed = TRUE, x = df_parov)) > 0, ] %>%
                          group_by(LopNr) %>% 
                          slice_min(INDATUMA, with_ties = FALSE) %>%
                          select(LopNr, INDATUMA),
                        df_parsv[rowSums(mapply(grepl, pattern = icd_se, fixed = TRUE, x = df_parsv)) > 0, ] %>%
                          group_by(LopNr) %>% 
                          slice_min(INDATUMA, with_ties = FALSE) %>%
                          select(LopNr, INDATUMA),
                        by = join_by(LopNr)) %>%
  mutate(first_date_se = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_se)

df_list$stroke <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_stroke, x = df_parov)) > 0, ] %>%
                              group_by(LopNr) %>% 
                              slice_min(INDATUMA, with_ties = FALSE) %>%
                              select(LopNr, INDATUMA),
                            df_parsv[rowSums(mapply(grepl, pattern = icd_stroke, x = df_parsv)) > 0, ] %>%
                              group_by(LopNr) %>% 
                              slice_min(INDATUMA, with_ties = FALSE) %>%
                              select(LopNr, INDATUMA),
                            by = join_by(LopNr)) %>%
  mutate(first_date_stroke = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_stroke)

df_list$tbi <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_tbi, x = df_parov)) > 0, ] %>%
                           group_by(LopNr) %>% 
                           slice_min(INDATUMA, with_ties = FALSE) %>%
                           select(LopNr, INDATUMA),
                         df_parsv[rowSums(mapply(grepl, pattern = icd_tbi, x = df_parsv)) > 0, ] %>%
                           group_by(LopNr) %>% 
                           slice_min(INDATUMA, with_ties = FALSE) %>%
                           select(LopNr, INDATUMA),
                         by = join_by(LopNr)) %>%
  mutate(first_date_tbi = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_tbi)

df_list$brain_tumor <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_brain_tumor, x = df_parov)) > 0, ] %>%
                                   group_by(LopNr) %>%
                                   slice_min(INDATUMA, with_ties = FALSE) %>%
                                   select(LopNr, INDATUMA),
                                 df_parsv[rowSums(mapply(grepl, pattern = icd_brain_tumor, x = df_parsv)) > 0, ] %>%
                                   group_by(LopNr) %>%
                                   slice_min(INDATUMA, with_ties = FALSE) %>%
                                   select(LopNr, INDATUMA),
                                 by = join_by(LopNr)) %>%
  mutate(first_date_brain_tumor = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_brain_tumor)

df_list$brain_infection <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_brain_infection, x = df_parov)) > 0, ] %>%
                                       group_by(LopNr) %>% 
                                       slice_min(INDATUMA, with_ties = FALSE) %>%
                                       select(LopNr, INDATUMA),
                                     df_parsv[rowSums(mapply(grepl, pattern = icd_brain_infection, x = df_parsv)) > 0, ] %>%
                                       group_by(LopNr) %>%
                                       slice_min(INDATUMA, with_ties = FALSE) %>%
                                       select(LopNr, INDATUMA),
                                     by = join_by(LopNr)) %>%
  mutate(first_date_brain_infection = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_brain_infection)

df_list$tsc <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_tsc, fixed =TRUE, x = df_parov)) > 0, ] %>%
                           group_by(LopNr) %>% 
                           slice_min(INDATUMA, with_ties = FALSE) %>%
                           select(LopNr, INDATUMA),
                         df_parsv[rowSums(mapply(grepl, pattern = icd_tsc, fixed = TRUE, x = df_parsv)) > 0, ] %>%
                           group_by(LopNr) %>% 
                           slice_min(INDATUMA, with_ties = FALSE) %>%
                           select(LopNr, INDATUMA),
                         by = join_by(LopNr)) %>%
  mutate(first_date_tsc = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_tsc)

df_list$heart_disease <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_heart_disease, x = df_parov)) > 0, ] %>%
                                     group_by(LopNr) %>% 
                                     slice_min(INDATUMA, with_ties = FALSE) %>%
                                     select(LopNr, INDATUMA),
                                   df_parsv[rowSums(mapply(grepl, pattern = icd_heart_disease, x = df_parsv)) > 0, ] %>%
                                     group_by(LopNr) %>% 
                                     slice_min(INDATUMA, with_ties = FALSE) %>%
                                     select(LopNr, INDATUMA),
                                   by = join_by(LopNr)) %>%
  mutate(first_date_heart_disease = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_heart_disease)

df_list$inborn <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_inborn, x = df_parov)) > 0, ] %>%
                               group_by(LopNr) %>% 
                               slice_min(INDATUMA, with_ties = FALSE) %>%
                               select(LopNr, INDATUMA),
                             df_parsv[rowSums(mapply(grepl, pattern = icd_inborn, x = df_parsv)) > 0, ] %>%
                               group_by(LopNr) %>% 
                               slice_min(INDATUMA, with_ties = FALSE) %>%
                               select(LopNr, INDATUMA),
                             by = join_by(LopNr)) %>%
  mutate(first_date_inborn = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_inborn)

df_list$cns_malformations <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_cns_malformations, x = df_parov)) > 0, ] %>%
                              group_by(LopNr) %>% 
                              slice_min(INDATUMA, with_ties = FALSE) %>%
                              select(LopNr, INDATUMA),
                            df_parsv[rowSums(mapply(grepl, pattern = icd_cns_malformations, x = df_parsv)) > 0, ] %>%
                              group_by(LopNr) %>% 
                              slice_min(INDATUMA, with_ties = FALSE) %>%
                              select(LopNr, INDATUMA),
                            by = join_by(LopNr)) %>%
  mutate(first_date_cns_malf = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_cns_malf)

df_list$intel_dev <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_intel_dev, x = df_parov)) > 0, ] %>%
                                 group_by(LopNr) %>% 
                                 slice_min(INDATUMA, with_ties = FALSE) %>%
                                 select(LopNr, INDATUMA),
                               df_parsv[rowSums(mapply(grepl, pattern = icd_intel_dev, x = df_parsv)) > 0, ] %>%
                                 group_by(LopNr) %>% 
                                 slice_min(INDATUMA, with_ties = FALSE) %>%
                                 select(LopNr, INDATUMA),
                               by = join_by(LopNr)) %>%
  mutate(first_date_intel_dev = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_intel_dev)

df_list$psych <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_psych, x = df_parov)) > 0, ] %>%
                             group_by(LopNr) %>% 
                             slice_min(INDATUMA, with_ties = FALSE) %>%
                             select(LopNr, INDATUMA),
                           df_parsv[rowSums(mapply(grepl, pattern = icd_psych, x = df_parsv)) > 0, ] %>%
                             group_by(LopNr) %>% 
                             slice_min(INDATUMA, with_ties = FALSE) %>%
                             select(LopNr, INDATUMA),
                           by = join_by(LopNr)) %>%
  mutate(first_date_psych = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_psych)

df_list$cardiac <- full_join(df_parov[rowSums(mapply(grepl, pattern = icd_cardiac, x = df_parov)) > 0, ] %>%
                             group_by(LopNr) %>% 
                             slice_min(INDATUMA, with_ties = FALSE) %>%
                             select(LopNr, INDATUMA),
                           df_parsv[rowSums(mapply(grepl, pattern = icd_cardiac, x = df_parsv)) > 0, ] %>%
                             group_by(LopNr) %>% 
                             slice_min(INDATUMA, with_ties = FALSE) %>%
                             select(LopNr, INDATUMA),
                           by = join_by(LopNr)) %>%
  mutate(first_date_cardiac = ifelse(!is.na(INDATUMA.x) | !is.na(INDATUMA.y), min(c(INDATUMA.x, INDATUMA.y), na.rm =TRUE), NA)) %>% 
  select(LopNr, first_date_cardiac)

df_list$asm <- df_asm %>%
  group_by(LopNr) %>%
  mutate(first_asm = nth(atc, 1),
         first_asm_start = nth(start, 1),
         first_asm_stop = nth(stop, 1),
         second_asm = nth(atc, 2),
         second_asm_start = nth(start, 2),
         second_asm_stop = nth(stop, 2),
         third_asm = nth(atc, 3),
         third_asm_start = nth(start, 3),
         third_asm_stop = nth(stop, 3)) %>% 
  slice(1) %>% 
  select(-c(atc, start, stop))

df <- df_list %>% reduce(full_join, by = "LopNr")
df$group <- factor(df$group,
                   levels = c(0, 1, 2),
                   labels = c("control", "case", "case w/o control"))

# If birth date is missing, incomplete, or erroneous define it as either first of the month or Jan 1 the birth_year.
df$birth_date <- ifelse(is.na(df$birth_date),
                        paste0(df$birth_year, "0701"),
                        paste0(df$birth_date, "01"))
# If death date incomplete or erroneous (month 0, and/or day 0) define it 1 day of the month, or July 1st of the year.
df$death_date <- gsub("0000$", "0701", df$death_date)
df$death_date <- gsub("00$", "15", df$death_date)

df1 <- df %>% mutate(age_epil = ifelse(!is.na(first_date_sz),
                                       trunc((ymd(first_date_sz) - ymd(birth_date))/365.25),
                                       NA),
                     age_epil_days = ifelse(!is.na(first_date_sz),
                                            (ymd(first_date_sz) - ymd(birth_date)),
                                            NA),
                     dead_at_index = ifelse(!is.na(death_date),
                                            ifelse(ymd(death_date) < ymd(index_date), 1, 0), 0),
                     epil = ifelse(!is.na(first_date_epil), 1, 0),
                     sz = ifelse(!is.na(first_date_sz), 1, 0),
                     se = ifelse(!is.na(first_date_se), 1, 0))

df2 <- df1 %>% 
  filter(group != "control") %>% 
  mutate(death_date = ifelse(dead_at_index == 1, NA, death_date))

df2 <- df2 %>% filter(!LopNr %in% reused_pnr) # removing patients with suspected reused social security number.

# Removing individuals with no ASM, > 17 years old at epilepsy, with first ASM started within one year of end of study, or with inconsistent data
df2 <- df2 %>% 
  filter(!is.na(first_asm)) %>% 
  filter(age_epil < 18) %>% 
  filter(ymd(first_date_sz) >= ymd("2007-01-01")) %>% 
  filter(ymd(first_asm_start) >= ymd(first_date_sz)) %>% 
  filter(ymd(first_asm_start) < ymd("2022-01-01")) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(first_asm_start)) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(first_date_sz)) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(index_date))


df2$first_asm <- factor(df2$first_asm,
                        levels = asm_list$ATC,
                        labels = asm_list$asm_names)
df2$second_asm <- factor(df2$second_asm,
                         levels = asm_list$ATC,
                         labels = asm_list$asm_names)
df2$third_asm <- factor(df2$third_asm,
                        levels = asm_list$ATC,
                        labels = asm_list$asm_names)

df4 <- df2

df4 <- df4 %>% 
  mutate(age_cat_epil = factor(findInterval(age_epil_days, c(0, 31, 365, 365.25*6, 365.25*12)),
                               levels = c(1, 2, 3, 4, 5),
                               labels = c("<1mo", "1mo-<1yr", "1-5yrs", "6-11yrs", "12-18yrs"))) %>% 
  group_by(LopNr) %>%
  slice(1)

df4_copy <- df4

df4 <- df4 %>% 
  filter(age_epil_days > 30)

# Table 1
df4 <- df4 %>% mutate(brain_infection = ifelse(!is.na(first_date_brain_infection),
                                               ifelse(ymd(first_date_brain_infection) <= ymd(first_asm_start), 1, 0), 0),
                      brain_tumor = ifelse(!is.na(first_date_brain_tumor),
                                           ifelse(ymd(first_date_brain_tumor) <= ymd(first_asm_start), 1, 0), 0),
                      status_ep = ifelse(!is.na(first_date_se),
                                         ifelse(ymd(first_date_se) <= ymd(first_asm_start), 1, 0), 0),
                      inborn = ifelse(!is.na(first_date_inborn), 1, 0),
                      neuro_malformation = ifelse(!is.na(first_date_cns_malf), 1, 0),
                      stroke = ifelse(!is.na(first_date_stroke),
                                      ifelse(ymd(first_date_stroke) <= ymd(first_asm_start), 1, 0), 0),
                      tbi = ifelse(!is.na(first_date_tbi),
                                   ifelse(ymd(first_date_tbi) <= ymd(first_asm_start), 1, 0), 0),
                      tsc = ifelse(!is.na(first_date_tsc), 1, 0),
                      heart_disease = ifelse(!is.na(first_date_heart_disease),
                                             ifelse(ymd(first_date_heart_disease) <= ymd(first_asm_start), 1, 0), 0),
                      intel_dev = ifelse(!is.na(first_date_intel_dev), 1, 0),
                      psych = ifelse(!is.na(first_date_psych),
                                           ifelse(ymd(first_date_psych) <= ymd(first_asm_start), 1, 0), 0),
                      cardiac = ifelse(!is.na(first_date_cardiac),
                                       ifelse(ymd(first_date_cardiac) <= ymd(first_asm_start), 1, 0), 0))

df4 <- df4 %>% 
  mutate(end_study = if_else(!is.na(death_date),
                             if_else(ymd(death_date) < ymd(end_follow_up), death_date, end_follow_up), end_follow_up),
         time_in_study = (ymd(end_study) - ymd(first_asm_start)) / 365.25)

df4_list <- list(df4,
                 df4[df4$first_asm == "Lacosamide", ],
                 df4[df4$first_asm == "Brivaracetam",],
                 df4[df4$first_asm == "Cenobamate",],
                 df4[df4$first_asm == "Perampanel",])

table1_data_ls <- list()

i <- 1
for (df in df4_list) {
  table1_data <- c("n" = nrow(df),
                   "Time in study (years), median [Q1-Q3]" = paste0(round(median(df$time_in_study), 0), " [", round(quantile(df$time_in_study)[2], 0), "-", round(quantile(df$time_in_study)[4], 0), "]"),
                   "Age, median [Q1-Q3]" = paste0(median(df$age_epil), " [", quantile(df$age_epil)[2], "-", quantile(df$age_epil)[4], "]"),
                   "Male sex" = paste0(sum(df$sex == "1"), " (", round(sum(df$sex == "1")/nrow(df) * 100, 0), ")"),
                   "Female sex" = paste0(sum(df$sex == "2"), " (", round(sum(df$sex == "2")/nrow(df) * 100, 0), ")"),
                   "Status epilepticus" = paste0(sum(df$status_ep), " (", round(sum(df$status_ep)/nrow(df) * 100, 0), ")"),
                   "Brain tumor" = paste0(sum(df$brain_tumor), " (", round(sum(df$brain_tumor)/nrow(df) * 100, 0), ")"),
                   "Inborn" = paste0(sum(df$inborn), " (", round(sum(df$inborn)/nrow(df) * 100, 0), ")"),
                   "Congenital neuro malformation" = paste0(sum(df$neuro_malformation), " (", round(sum(df$neuro_malformation)/nrow(df) * 100, 0), ")"),
                   "Developmental och intellectual disorder" = paste0(sum(df$intel_dev), " (", round(sum(df$intel_dev)/nrow(df) * 100, 0), ")"),
                   "Tuberous sclerosis" = paste0(sum(df$tsc), " (", round(sum(df$tsc)/nrow(df) * 100, 0), ")"))
  table1_data_ls[[i]] <- table1_data
  i <- i + 1 
}



df4_2_list <- list(df4[!is.na(df4$second_asm),],
                   df4[df4$second_asm == "Brivaracetam" & !is.na(df4$second_asm),],
                   df4[df4$second_asm == "Cenobamate" & !is.na(df4$second_asm),],
                   df4[df4$second_asm == "Lacosamide" & !is.na(df4$second_asm), ],
                   df4[df4$second_asm == "Perampanel" & !is.na(df4$second_asm),])

table1_data_ls2 <- list()

i <- 1
for (df in df4_2_list) {
  table1_data <- c("n" = nrow(df),
                   "Time in study (years), median [Q1-Q3]" = paste0(round(median(df$time_in_study), 0), " [", round(quantile(df$time_in_study)[2], 0), "-", round(quantile(df$time_in_study)[4], 0), "]"),
                   "Age, median [Q1-Q3]" = paste0(median(df$age_epil), " [", quantile(df$age_epil)[2], "-", quantile(df$age_epil)[4], "]"),
                   "Male sex" = paste0(sum(df$sex == "1"), " (", round(sum(df$sex == "1")/nrow(df) * 100, 0), ")"),
                   "Female sex" = paste0(sum(df$sex == "2"), " (", round(sum(df$sex == "2")/nrow(df) * 100, 0), ")"),
                   "Status epilepticus" = paste0(sum(df$status_ep), " (", round(sum(df$status_ep)/nrow(df) * 100, 0), ")"),
                   "Brain infection" = paste0(sum(df$brain_infection), " (", round(sum(df$brain_infection)/nrow(df) * 100, 0), ")"),
                   "Brain tumor" = paste0(sum(df$brain_tumor), " (", round(sum(df$brain_tumor)/nrow(df) * 100, 0), ")"),
                   "Developmental och intellectual disorder" = paste0(sum(df$intel_dev), " (", round(sum(df$intel_dev)/nrow(df) * 100, 0), ")"),
                   "Inborn" = paste0(sum(df$inborn), " (", round(sum(df$inborn)/nrow(df) * 100, 0), ")"),
                   "Congenital neuro malformation" = paste0(sum(df$neuro_malformation), " (", round(sum(df$neuro_malformation)/nrow(df) * 100, 0), ")"),
                   "Tuberous sclerosis" = paste0(sum(df$tsc), " (", round(sum(df$tsc)/nrow(df) * 100, 0), ")"))
  table1_data_ls2[[i]] <- table1_data
  i <- i + 1 
}


names(table1_data_ls) <- c("All", "Brivaracetam", "Cenobamate", "Lacosamide", "Perampanel")
names(table1_data_ls2) <- c("All",  "Brivaracetam", "Cenobamate", "Lacosamide","Perampanel")


df_table1 <- data.frame(table1_data_ls)
df_table1_2 <- data.frame(table1_data_ls2)

df4_age_list <- list(df4,
                     df4[df4$age_cat_epil == "1mo-<1yr", ],
                     df4[df4$age_cat_epil == "1-5yrs", ],
                     df4[df4$age_cat_epil == "6-11yrs", ],
                     df4[df4$age_cat_epil == "12-18yrs", ])

table1_age_ls <- list()

i <- 1
for (df in df4_age_list) {
  table1_data <- c("n" = nrow(df),
                   "Time in study (years), median [Q1-Q3]" = paste0(round(median(df$time_in_study), 0), " [", round(quantile(df$time_in_study)[2], 0), "-", round(quantile(df$time_in_study)[4], 0), "]"),
                   "Age, median [Q1-Q3]" = paste0(median(df$age_epil), " [", quantile(df$age_epil)[2], "-", quantile(df$age_epil)[4], "]"),
                   "Male sex" = paste0(sum(df$sex == "1"), " (", round(sum(df$sex == "1")/nrow(df) * 100, 0), ")"),
                   "Female sex" = paste0(sum(df$sex == "2"), " (", round(sum(df$sex == "2")/nrow(df) * 100, 0), ")"),
                   "Status epilepticus" = paste0(sum(df$status_ep), " (", round(sum(df$status_ep)/nrow(df) * 100, 0), ")"),
                   "Brain infection" = paste0(sum(df$brain_infection), " (", round(sum(df$brain_infection)/nrow(df) * 100, 0), ")"),
                   "Brain tumor" = paste0(sum(df$brain_tumor), " (", round(sum(df$brain_tumor)/nrow(df) * 100, 0), ")"),
                   "Developmental och intellectual disorder" = paste0(sum(df$intel_dev), " (", round(sum(df$intel_dev)/nrow(df) * 100, 0), ")"),
                   "Other psychiatric condition" = paste0(sum(df$psych), " (", round(sum(df$psych)/nrow(df) * 100, 0), ")"),
                   "Inborn" = paste0(sum(df$inborn), " (", round(sum(df$inborn)/nrow(df) * 100, 0), ")"),
                   "Congenital neuro malformation" = paste0(sum(df$neuro_malformation), " (", round(sum(df$neuro_malformation)/nrow(df) * 100, 0), ")"),
                   "Tuberous sclerosis" = paste0(sum(df$tsc), " (", round(sum(df$tsc)/nrow(df) * 100, 0), ")"),
                   "Cardiac" = paste0(sum(df$cardiac), " (", round(sum(df$cardiac)/nrow(df) * 100, 0), ")"))
  table1_age_ls[[i]] <- table1_data
  i <- i + 1 
}

names(table1_age_ls) <- c("All", "1mo-<1yr", "1-5yrs", "6-11yrs", ">12yrs")

df_table1_age <- data.frame(table1_age_ls)
colnames(df_table1_age) <- c("All", "1mo-<1yr", "1-5yrs", "6-11yrs", ">12yrs")

list_tables <- list("First ASM" = df_table1,
                    "Second ASM" = df_table1_2,
                    "By age" = df_table1_age)


# nth_asm

death_dates <- df4 %>% 
  select(c("LopNr", "birth_date", "death_date", "age_epil", "sex", "age_cat_epil", "inborn", "tsc", "intel_dev", "psych", "brain_tumor", "status_ep", "brain_infection", "neuro_malformation", "cardiac")) %>% 
  mutate(discon_first_cif = 0)

df_asm2 <- df_asm %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  mutate(atc = factor(atc,
                      levels = asm_list$ATC,
                      labels = asm_list$asm_names))


brv_pats <- df_asm2$LopNr[df_asm2$atc == "Brivaracetam"]
lcm_pats <- df_asm2$LopNr[df_asm2$atc == "Lacosamide"]
lev_pats <- df_asm2$LopNr[df_asm2$atc == "Levetiracetam"]
cbz_pats <- df_asm2$LopNr[df_asm2$atc == "Carbamazepine"]
ltg_pats <- df_asm2$LopNr[df_asm2$atc == "Lamotrigine"]
vpa_pats <- df_asm2$LopNr[df_asm2$atc == "Valproate"]
cbm_pats <- df_asm2$LopNr[df_asm2$atc == "Cenobamate"]
oxc_pats <- df_asm2$LopNr[df_asm2$atc == "Oxcarbazepine"]
pmp_pats <- df_asm2$LopNr[df_asm2$atc == "Perampanel"]
esl_pats <- df_asm2$LopNr[df_asm2$atc == "Eslicarbazepine"]
df_brv <- left_join(df_asm2[df_asm2$LopNr %in% brv_pats,], death_dates, by = join_by(LopNr))
df_lcm <- left_join(df_asm2[df_asm2$LopNr %in% lcm_pats,], death_dates, by = join_by(LopNr))
df_lev <- left_join(df_asm2[df_asm2$LopNr %in% lev_pats,], death_dates, by = join_by(LopNr))
df_cbz <- left_join(df_asm2[df_asm2$LopNr %in% cbz_pats,], death_dates, by = join_by(LopNr))
df_ltg <- left_join(df_asm2[df_asm2$LopNr %in% ltg_pats,], death_dates, by = join_by(LopNr))
df_vpa <- left_join(df_asm2[df_asm2$LopNr %in% vpa_pats,], death_dates, by = join_by(LopNr))
df_cbm <- left_join(df_asm2[df_asm2$LopNr %in% cbm_pats,], death_dates, by = join_by(LopNr))
df_oxc <- left_join(df_asm2[df_asm2$LopNr %in% oxc_pats,], death_dates, by = join_by(LopNr))
df_pmp <- left_join(df_asm2[df_asm2$LopNr %in% pmp_pats,], death_dates, by = join_by(LopNr))
df_esl <- left_join(df_asm2[df_asm2$LopNr %in% esl_pats,], death_dates, by = join_by(LopNr))


brv_nra <- df_brv %>% 
  filter(LopNr %in% df4$LopNr) %>%
  group_by(LopNr) %>% 
  mutate(brv_nr = min(which(atc == "Brivaracetam"))) %>% 
  filter(atc == "Brivaracetam") %>% 
  slice(1) %>% 
  select(brv_nr)

print("brv nr children")
print(quantile(brv_nra$brv_nr))

df_brv <- df_brv %>% 
  filter(LopNr %in% df4$LopNr) %>%
  group_by(LopNr) %>% 
  mutate(brv_nr = min(which(atc == "Brivaracetam")),
         lev_naive = ifelse(any(atc == "Levetiracetam"),
                            ifelse(min(which(atc == "Brivaracetam")) < min(which(atc == "Levetiracetam")), 1, 0), 1),
         lev_to_brv = ifelse(any(atc == "Levetiracetam"),
                         ifelse(min(which(atc == "Brivaracetam")) == min(which(atc == "Levetiracetam")) + 1, 1, 0), 1),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Brivaracetam") %>%
  group_by(LopNr) %>% 
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc,
         asm_nr = brv_nr)


df_lev <- df_lev %>% 
  filter(LopNr %in% df4$LopNr) %>%
  group_by(LopNr) %>% 
  mutate(lev_nr = min(which(atc == "Levetiracetam")),
         brv_naive = ifelse(any(atc == "Brivaracetam"),
                            ifelse(min(which(atc == "Levetiracetam")) < min(which(atc == "Brivaracetam")), 1, 0), 1),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Levetiracetam") %>%
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc,
         asm_nr = lev_nr)


lcm_nra <- df_lcm %>% 
  filter(LopNr %in% df4$LopNr) %>%
  group_by(LopNr) %>% 
  mutate(lcm_nr = min(which(atc == "Lacosamide"))) %>% 
  filter(atc == "Lacosamide") %>% 
  group_by(LopNr) %>% 
  slice(1) %>% 
  select(lcm_nr)

print("lcm nr children")
print(quantile(lcm_nra$lcm_nr))


df_lcm <- df_lcm %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  group_by(LopNr) %>% 
  mutate(lcm_nr = min(which(atc == "Lacosamide")),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Lacosamide") %>%
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc,
         asm_nr = lcm_nr)


df_ltg <- df_ltg %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  group_by(LopNr) %>% 
  mutate(ltg_nr = min(which(atc == "Lamotrigine")),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Lamotrigine") %>% 
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc,
         asm_nr = ltg_nr)

df_cbz <- df_cbz %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  group_by(LopNr) %>% 
  mutate(cbz_nr = min(which(atc == "Carbamazepine")),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Carbamazepine") %>% 
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc)

df_vpa <- df_vpa %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  group_by(LopNr) %>% 
  mutate(vpa_nr = min(which(atc == "Valproate")),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Valproate") %>% 
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc,
         asm_nr = vpa_nr)


cbm_nra <- df_cbm %>% 
  filter(LopNr %in% df4$LopNr) %>%
  group_by(LopNr) %>% 
  mutate(cbm_nr = min(which(atc == "Cenobamate"))) %>% 
  filter(atc == "Cenobamate") %>% 
  group_by(LopNr) %>% 
  slice(1) %>% 
  select(cbm_nr)

print("cbm nr children")
print(quantile(cbm_nra$cbm_nr))

df_cbm <- df_cbm %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  group_by(LopNr) %>% 
  mutate(cbm_nr = min(which(atc == "Cenobamate")),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Cenobamate") %>% 
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc,
         asm_nr = cbm_nr)


df_oxc <- df_oxc %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  group_by(LopNr) %>% 
  mutate(oxc_nr = min(which(atc == "Oxcarbazepine")),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Oxcarbazepine") %>% 
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc)


pmp_nra <- df_pmp %>% 
  filter(LopNr %in% df4$LopNr) %>%
  group_by(LopNr) %>% 
  mutate(pmp_nr = min(which(atc == "Perampanel"))) %>% 
  filter(atc == "Perampanel") %>% 
  group_by(LopNr) %>% 
  slice(1) %>% 
  select(pmp_nr)

print("pmp nr children")
print(quantile(pmp_nra$pmp_nr))

df_pmp <- df_pmp %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  group_by(LopNr) %>% 
  mutate(pmp_nr = min(which(atc == "Perampanel")),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Perampanel") %>% 
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc,
         asm_nr = pmp_nr)


esl_nra <- df_esl %>% 
  filter(LopNr %in% df4$LopNr) %>%
  group_by(LopNr) %>% 
  mutate(esl_nr = min(which(atc == "Eslicarbazepine"))) %>% 
  filter(atc == "Eslicarbazepine") %>% 
  slice(1) %>% 
  select(esl_nr)

print("esl nr children")
print(quantile(esl_nra$esl_nr))

df_esl <- df_esl %>% 
  filter(LopNr %in% df4$LopNr) %>% 
  group_by(LopNr) %>% 
  mutate(esl_nr = min(which(atc == "Eslicarbazepine")),
         discon_first = NA,
         persontime_first = NA) %>% 
  filter(atc == "Eslicarbazepine") %>%
  group_by(LopNr) %>%
  slice(1) %>% 
  mutate(age_asm = trunc((ymd(start) - ymd(birth_date)) / 365),
         asm = atc)

# Retention algorithms
for (row in seq_len(nrow(df_brv))) {
  if (min(ymd(c(ymd(df_brv$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_brv$stop[row])) {
    df_brv$discon_first[row] <- 0
    df_brv$persontime_first[row] <- ymd(min(ymd(c(df_brv$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_brv$start[row])
  } else {
    df_brv$discon_first[row] <- 1
    df_brv$persontime_first[row] <- ymd(df_brv$stop[row]) + 90 - ymd(df_brv$start[row])
  }
  if (df_brv$discon_first[row] == 0 & !is.na(df_brv$death_date[row]) & ymd(df_brv$death_date[row]) < ymd(end_follow_up)) {
    df_brv$discon_first_cif[row] <- 2
  } else {
    df_brv$discon_first_cif[row] <- df_brv$discon_first[row]
  }
}

for (row in seq_len(nrow(df_lev))) {
  if (min(ymd(c(ymd(df_lev$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_lev$stop[row])) {
    df_lev$discon_first[row] <- 0
    df_lev$persontime_first[row] <- ymd(min(ymd(c(df_lev$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_lev$start[row])
  } else {
    df_lev$discon_first[row] <- 1
    df_lev$persontime_first[row] <- ymd(df_lev$stop[row]) + 90 - ymd(df_lev$start[row])
  }
  if (df_lev$discon_first[row] == 0 & !is.na(df_lev$death_date[row]) & ymd(df_lev$death_date[row]) < ymd(end_follow_up)) {
    df_lev$discon_first_cif[row] <- 2
  } else {
    df_lev$discon_first_cif[row] <- df_lev$discon_first[row]
  }
}

for (row in seq_len(nrow(df_lcm))) {
  if (min(ymd(c(ymd(df_lcm$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_lcm$stop[row])) {
    df_lcm$discon_first[row] <- 0
    df_lcm$persontime_first[row] <- ymd(min(ymd(c(df_lcm$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_lcm$start[row])
  } else {
    df_lcm$discon_first[row] <- 1
    df_lcm$persontime_first[row] <- ymd(df_lcm$stop[row]) + 90 - ymd(df_lcm$start[row])
  }
  if (df_lcm$discon_first[row] == 0 & !is.na(df_lcm$death_date[row]) & ymd(df_lcm$death_date[row]) < ymd(end_follow_up)) {
    df_lcm$discon_first_cif[row] <- 2
  } else {
    df_lcm$discon_first_cif[row] <- df_lcm$discon_first[row]
  }
}

for (row in seq_len(nrow(df_cbz))) {
  if (min(ymd(c(ymd(df_cbz$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_cbz$stop[row])) {
    df_cbz$discon_first[row] <- 0
    df_cbz$persontime_first[row] <- ymd(min(ymd(c(df_cbz$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_cbz$start[row])
  } else {
    df_cbz$discon_first[row] <- 1
    df_cbz$persontime_first[row] <- ymd(df_cbz$stop[row]) + 90 - ymd(df_cbz$start[row])
  }
  if (df_cbz$discon_first[row] == 0 & !is.na(df_cbz$death_date[row]) & ymd(df_cbz$death_date[row]) < ymd(end_follow_up)) {
    df_cbz$discon_first_cif[row] <- 2
  } else {
    df_cbz$discon_first_cif[row] <- df_cbz$discon_first[row]
  }
}

for (row in seq_len(nrow(df_ltg))) {
  if (min(ymd(c(ymd(df_ltg$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_ltg$stop[row])) {
    df_ltg$discon_first[row] <- 0
    df_ltg$persontime_first[row] <- ymd(min(ymd(c(df_ltg$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_ltg$start[row])
  } else {
    df_ltg$discon_first[row] <- 1
    df_ltg$persontime_first[row] <- ymd(df_ltg$stop[row]) + 90 - ymd(df_ltg$start[row])
  }
  if (df_ltg$discon_first[row] == 0 & !is.na(df_ltg$death_date[row]) & ymd(df_ltg$death_date[row]) < ymd(end_follow_up)) {
    df_ltg$discon_first_cif[row] <- 2
  } else {
    df_ltg$discon_first_cif[row] <- df_ltg$discon_first[row]
  }
}

for (row in seq_len(nrow(df_vpa))) {
  if (min(ymd(c(ymd(df_vpa$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_vpa$stop[row])) {
    df_vpa$discon_first[row] <- 0
    df_vpa$persontime_first[row] <- ymd(min(ymd(c(df_vpa$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_vpa$start[row])
  } else {
    df_vpa$discon_first[row] <- 1
    df_vpa$persontime_first[row] <- ymd(df_vpa$stop[row]) + 90 - ymd(df_vpa$start[row])
  }
  if (df_vpa$discon_first[row] == 0 & !is.na(df_vpa$death_date[row]) & ymd(df_vpa$death_date[row]) < ymd(end_follow_up)) {
    df_vpa$discon_first_cif[row] <- 2
  } else {
    df_vpa$discon_first_cif[row] <- df_vpa$discon_first[row]
  }
}

for (row in seq_len(nrow(df_cbm))) {
  if (min(ymd(c(ymd(df_cbm$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_cbm$stop[row])) {
    df_cbm$discon_first[row] <- 0
    df_cbm$persontime_first[row] <- ymd(min(ymd(c(df_cbm$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_cbm$start[row])
  } else {
    df_cbm$discon_first[row] <- 1
    df_cbm$persontime_first[row] <- ymd(df_cbm$stop[row]) + 90 - ymd(df_cbm$start[row])
  }
}

for (row in seq_len(nrow(df_oxc))) {
  if (min(ymd(c(ymd(df_oxc$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_oxc$stop[row])) {
    df_oxc$discon_first[row] <- 0
    df_oxc$persontime_first[row] <- ymd(min(ymd(c(df_oxc$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_oxc$start[row])
  } else {
    df_oxc$discon_first[row] <- 1
    df_oxc$persontime_first[row] <- ymd(df_oxc$stop[row]) + 90 - ymd(df_oxc$start[row])
  }
  if (df_oxc$discon_first[row] == 0 & !is.na(df_oxc$death_date[row]) & ymd(df_oxc$death_date[row]) < ymd(end_follow_up)) {
    df_oxc$discon_first_cif[row] <- 2
  } else {
    df_oxc$discon_first_cif[row] <- df_oxc$discon_first[row]
  }
}

for (row in seq_len(nrow(df_pmp))) {
  if (min(ymd(c(ymd(df_pmp$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_pmp$stop[row])) {
    df_pmp$discon_first[row] <- 0
    df_pmp$persontime_first[row] <- ymd(min(ymd(c(df_pmp$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_pmp$start[row])
  } else {
    df_pmp$discon_first[row] <- 1
    df_pmp$persontime_first[row] <- ymd(df_pmp$stop[row]) + 90 - ymd(df_pmp$start[row])
  }
  if (df_pmp$discon_first[row] == 0 & !is.na(df_pmp$death_date[row]) & ymd(df_pmp$death_date[row]) < ymd(end_follow_up)) {
    df_pmp$discon_first_cif[row] <- 2
  } else {
    df_pmp$discon_first_cif[row] <- df_pmp$discon_first[row]
  }
}

for (row in seq_len(nrow(df_esl))) {
  if (min(ymd(c(ymd(df_esl$death_date[row]) - 365, ymd(end_follow_up) - 365)), na.rm = TRUE) <
      ymd(df_esl$stop[row])) {
    df_esl$discon_first[row] <- 0
    df_esl$persontime_first[row] <- ymd(min(ymd(c(df_esl$death_date[row], end_follow_up)), na.rm = TRUE)) - ymd(df_esl$start[row])
  } else {
    df_esl$discon_first[row] <- 1
    df_esl$persontime_first[row] <- ymd(df_esl$stop[row]) + 90 - ymd(df_esl$start[row])
  }
}

df_nth_asm <- bind_rows(df_brv, df_cbm, df_lev, df_lcm, df_ltg, df_vpa, df_oxc, df_pmp) %>% filter(age_asm < 18)

df_nth_asm$atc <- factor(df_nth_asm$atc,
                         levels = c("Brivaracetam", "Cenobamate", "Lacosamide", "Perampanel", "Lamotrigine", "Levetiracetam", "Oxcarbazepine", "Valproate"),
                         labels = c("Brivaracetam", "Cenobamate", "Lacosamide", "Perampanel", "Lamotrigine", "Levetiracetam", "Oxcarbazepine", "Valproate"))
