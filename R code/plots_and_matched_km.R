
# ------------------------------------------------------------------------------
#
#
# Prescription patterns plots
#
#
# ------------------------------------------------------------------------------


df1$first_asm <- factor(df1$first_asm,
                        levels = asm_list$ATC,
                        labels = asm_list$asm_names)
df1$second_asm <- factor(df1$second_asm,
                         levels = asm_list$ATC,
                         labels = asm_list$asm_names)
df_children <- df1 %>% filter(group != "control") %>% 
  filter(age_epil <= 17) %>% 
  mutate(death_date = ifelse(dead_at_index == 1, NA, death_date)) %>% 
  filter(!LopNr %in% reused_pnr) %>% 
  filter(!is.na(first_asm)) %>% 
  filter(ymd(first_date_sz) >= ymd("2007-01-01")) %>% 
  filter(ymd(first_asm_start) >= ymd(first_date_sz)) %>% 
  filter(ymd(first_asm_start) < ymd("2024-01-01")) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(first_asm_start)) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(first_date_sz)) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(index_date)) %>% 
  filter(is.na(second_asm) | ymd(second_asm_start) - ymd(first_asm_start) >= 7) %>% 
  mutate(year = as.numeric(substr(first_asm_start, 1, 4))) %>% 
  group_by(year, first_asm) %>%
  summarise(count = n()) %>% 
  mutate(prop = count/sum(count) * 100)


pp1 <- ggplot(data = df_children, aes(x = year, label = prop))+
  geom_line(aes(y = prop, color = first_asm, linetype = first_asm), linewidth = 1, show.legend = FALSE)+
  ggtitle("A) First ASM")+
  scale_x_continuous(breaks = c(2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024),
                     labels = c("2006", "", "2008", "", "2010", "", "2012", "", "2014", "", "2016", "", "2018", "", "2020", "", "2022", "", "2024"))+
  theme(text = element_text(face = "bold"),
        panel.background = element_blank(),
        legend.text = element_text(size = 10, face = "bold"),
        legend.title = element_blank(),
        legend.key.width = unit(3, "line"),
        legend.key.height = unit(0.4, "line"),
        legend.box.background = element_blank(),
        plot.title = element_text(size = 10, face = "bold"),
        panel.border = element_blank(),
        axis.line = element_line(),
        axis.text = element_text(face = "bold", size = 9),
        axis.title = element_text(size = 10, face = "bold"))+
  ylim(c(0, 50))+
  labs(y = "% of started antiseizure medications",
       x = "Year")+
  scale_colour_manual(values = asm_colors)+
  scale_linetype_manual(values = asm_patterns)


df_children2 <- df1 %>% filter(group != "control") %>% 
  filter(age_epil <= 17) %>% 
  mutate(death_date = ifelse(dead_at_index == 1, NA, death_date)) %>% 
  filter(!LopNr %in% reused_pnr) %>% 
  filter(!is.na(second_asm)) %>% 
  filter(ymd(first_date_sz) >= ymd("2007-01-01")) %>% 
  filter(ymd(first_asm_start) >= ymd(first_date_sz)) %>% 
  filter(ymd(first_asm_start) < ymd("2024-01-01")) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(first_asm_start)) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(first_date_sz)) %>% 
  filter(is.na(death_date) | ymd(death_date) > ymd(index_date)) %>% 
  filter(is.na(second_asm) | ymd(second_asm_start) - ymd(first_asm_start) >= 7) %>% 
  mutate(year = as.numeric(substr(second_asm_start, 1, 4))) %>% 
  group_by(year, second_asm) %>%
  summarise(count = n()) %>% 
  mutate(prop = count/sum(count) * 100)


pp3 <- ggplot(data = df_children2, aes(x = year, label = prop))+
  geom_line(aes(y = prop, color = second_asm, linetype = second_asm), linewidth = 1)+
  ggtitle("B) Second ASM")+
  scale_x_continuous(breaks = c(2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024),
                     labels = c("2006", "", "2008", "", "2010", "", "2012", "", "2014", "", "2016", "", "2018", "", "2020", "", "2022", "", "2024"))+
  theme(text = element_text(face = "bold"),
        panel.background = element_blank(),
        legend.position = c(0.5, 0.88),
        legend.text = element_text(size = 6, face = "bold"),
        legend.title = element_blank(),
        legend.key.width = unit(2.8, "line"),
        legend.key.height = unit(0.4, "line"),
        legend.box.background = element_blank(),
        plot.title = element_text(size = 10, face = "bold"),
        panel.border = element_blank(),
        axis.line = element_line(),
        axis.text = element_text(face = "bold", size = 9),
        axis.title.x = element_text(size = 10, face = "bold"),
        axis.title.y = element_blank())+
  ylim(c(0, 50))+
  labs(x = "Year", y = "")+
  guides(color = guide_legend(nrow=4))+
  scale_colour_manual(values = asm_colors)+
  scale_linetype_manual(values = asm_patterns)

prescription_panel_children <- pp1 + pp3 + plot_layout(ncol = 2)


presc <- df_asm %>%
  filter(LopNr %in% df4$LopNr) %>%  
  mutate(atc = factor(atc,
                      levels = asm_list$ATC,
                      labels = asm_list$asm_names))

levels(presc$atc) <- c(levels(presc$atc), "Other")

presc$atc[!presc$atc %in% c("Brivaracetam", "Cenobamate", "Lacosamide", "Perampanel")] <- "Other"
presc$atc <- relevel(presc$atc, ref = 52)

presc <- presc %>% 
  rowwise() %>% 
  mutate(years = paste(unique(substr(seq(ymd(start), ymd(stop)), 1, 4)), collapse = ", ")) %>% 
  ungroup() %>% 
  mutate(y2007 = as.numeric(str_detect(years, "2007")),
         y2008 = as.numeric(str_detect(years, "2008")),
         y2009 = as.numeric(str_detect(years, "2009")),
         y2010 = as.numeric(str_detect(years, "2010")),
         y2011 = as.numeric(str_detect(years, "2011")),
         y2012 = as.numeric(str_detect(years, "2012")),
         y2013 = as.numeric(str_detect(years, "2013")),
         y2014 = as.numeric(str_detect(years, "2014")),
         y2015 = as.numeric(str_detect(years, "2015")),
         y2016 = as.numeric(str_detect(years, "2016")),
         y2017 = as.numeric(str_detect(years, "2017")),
         y2018 = as.numeric(str_detect(years, "2018")),
         y2019 = as.numeric(str_detect(years, "2019")),
         y2020 = as.numeric(str_detect(years, "2020")),
         y2021 = as.numeric(str_detect(years, "2021")),
         y2022 = as.numeric(str_detect(years, "2022")),
         y2023 = as.numeric(str_detect(years, "2023")))

presc <- presc %>% 
  mutate(across(all_of(starts_with("y2")), \(x) if_else(x == 1, atc, factor(x))))

presc_join <- left_join(presc,
                        df4 %>% select(LopNr, birth_date),
                        by = join_by(LopNr)) %>% 
  mutate(age_asm = as.numeric(trunc((ymd(start) - ymd(birth_date)) / 365.25))) %>% 
  filter(age_asm < 18)

a <- presc_join %>%
  pivot_longer(all_of(starts_with("y2"))) %>% 
  select(LopNr, year = name, asm = value) %>% 
  mutate(year = as.numeric(gsub("y", "", year))) %>% 
  filter(asm != 0)


length(unique(a$LopNr[a$asm == "Brivaracetam"]))
length(unique(a$LopNr[a$asm == "Cenobamate"]))
length(unique(a$LopNr[a$asm == "Lacosamide"]))
length(unique(a$LopNr[a$asm == "Perampanel"]))

b <- a %>% 
  group_by(year, asm) %>% 
  summarise(count = n())

droplevels(a) %>% 
  group_by(asm) %>% 
  summarise(count = n())

stream <- droplevels(a) %>% 
  group_by(year, asm) %>% 
  summarise(count = n()) %>% 
  ggplot(aes(x = year, y = count, fill = asm))+
  geom_stream(type = "proportional")+
  scale_x_continuous(breaks = c(2006, 2007, 2008, 2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, 2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024),
                     labels = c("2006", "", "2008", "", "2010", "", "2012", "", "2014", "", "2016", "", "2018", "", "2020", "", "2022", "", "2024"),
                     expand = c(0, 0))+
  scale_y_continuous(breaks = c(0.00, 0.10, 0.20, 0.30, 0.40, 0.50),
                     labels = c("0", "10", "20", "30", "40", "50"),
                     expand = c(0, 0))+
  scale_fill_manual(values = asm_colors)+
  labs(x = "Year",
       y = "Proportion",
       fill = "ASM",
       title = "C Proportions of all ongoing treatments by year in patients younger than 18 years old")+
  theme(panel.border = element_blank(),
        panel.background = element_blank(),
        axis.line.x = element_line(linewidth = 0.2),
        legend.position = c(0.24, 0.17),
        legend.text = element_text(size = 7),
        legend.key.size = unit(0.3, "cm"),
        legend.title = element_blank(),
        axis.text = element_text(size = 10, face = "bold"),
        axis.title.y = element_text(size = 10, face = "bold", hjust = 0.1),
        axis.title.x = element_text(size = 10, face = "bold"),
        plot.title = element_text(size = 10, face = "bold"))+
  guides(fill = guide_legend(nrow = 3))


length(brv_nra$brv_nr)
length(cbm_nra$cbm_nr)
length(lcm_nra$lcm_nr)
length(pmp_nra$pmp_nr)

n_brv <- c(brv_nra$brv_nr, rep(NA, 997-331))
n_cbm <- c(cbm_nra$cbm_nr, rep(NA, 997-98))
n_pmp <- c(pmp_nra$pmp_nr, rep(NA, 997-281))
n_lcm <- lcm_nra$lcm_nr

df_n <- bind_cols(list(n_brv, n_cbm, n_lcm, n_pmp))
colnames(df_n) <- c("BRV", "CNB", "LCM", "PER")


asm_colors_v2 <- c("BRV" = "forestgreen",
                   "CNB" = "darkorange3",
                   "LCM" = "magenta",
                   "PER" = "mediumorchid4")

violin <- df_n %>% pivot_longer(everything()) %>% 
  filter(!is.na(value)) %>% 
  select(ASM = name, Number = value) %>% 
  mutate(Number = Number - 1) %>% 
  ggplot(aes(x = Number, y = ASM, fill = ASM, color = ASM))+
  geom_violin(show.legend = FALSE)+
  theme(panel.border = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        legend.position = c(0.2, 0.5),
        legend.text = element_text(size = 10, family = "Arial"),
        legend.key.size = unit(0.3, "cm"),
        legend.title = element_text(size = 10, family = "Arial"),
        axis.text.y = element_blank(),
        axis.title =  element_blank(),
        plot.title = element_blank(),
        axis.ticks.y = element_blank())+
  scale_x_continuous(breaks = c(0, 5, 10, 15, 20, 25),
                     labels = c(0, 5, 10, 15, 20, 25))+
  scale_fill_manual(values = asm_colors_v2)+
  scale_color_manual(values = asm_colors_v2)+
  labs(x = "",
       y = "",
       title = "")



hist_brv <- df_brv %>% 
  mutate(age_asm = as.numeric(age_asm)) %>% 
  ggplot(aes(x = age_asm, fill = atc))+
  geom_histogram(show.legend = FALSE)+
  scale_fill_manual(values = asm_colors)+
  theme(panel.border = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        legend.position = c(0.2, 0.5),
        legend.text = element_blank(),
        legend.key.size = unit(0.3, "cm"),
        legend.title = element_text(size = 8, family = "Arial"),
        axis.text = element_text(size = 10, , family = "Arial"),
        axis.title = element_blank(),
        plot.title = element_blank())+
  scale_x_continuous(breaks = c(10, 20, 30),
                     labels = c(10, 20, 30),
                     expand = c(0,0))+
  scale_y_continuous(breaks = c(10, 20, 25, 30, 40, 50, 60, 70, 80, 90, 100),
                     labels = c(10, 20, 25, 30, 40, 50, 60, 70, 80, 90, 100),
                     expand = c(0,0))+
  labs(x = "",
       y = "",
       title = "")

hist_cbm <- df_cbm %>% 
  mutate(age_asm = as.numeric(age_asm)) %>% 
  ggplot(aes(x = age_asm, fill = atc))+
  geom_histogram(show.legend = FALSE)+
  scale_fill_manual(values = asm_colors)+
  theme(panel.border = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        legend.position = c(0.2, 0.5),
        legend.text = element_blank(),
        legend.key.size = unit(0.3, "cm"),
        legend.title = element_text(size = 8),
        axis.text = element_text(size = 10, family = "Arial"),
        axis.title = element_blank(),
        plot.title = element_blank())+
  scale_x_continuous(breaks = c(10, 20, 30),
                     labels = c(10, 20, 30),
                     expand = c(0,0))+
  scale_y_continuous(breaks = c(1, 5, 9),
                     labels = c(1, 5, 9),
                     expand = c(0,0))+
  labs(x = "",
       y = "")

hist_lcm <- df_lcm %>% 
  mutate(age_asm = as.numeric(age_asm)) %>% 
  ggplot(aes(x = age_asm, fill = atc))+
  geom_histogram(show.legend = FALSE)+
  scale_fill_manual(values = asm_colors)+
  theme(panel.border = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        legend.position = c(0.2, 0.5),
        legend.text = element_text(size = 7),
        legend.key.size = unit(0.3, "cm"),
        legend.title = element_text(size = 8),
        axis.text = element_text(size = 10, family = "Arial"),
        axis.title = element_blank(),
        plot.title =  element_blank())+
  scale_x_continuous(breaks = c(10, 20, 30),
                     labels = c(10, 20, 30),
                     expand = c(0,0))+
  scale_y_continuous(breaks = c(40, 80, 100),
                     labels = c(40, 80, 100),
                     expand = c(0,0))+
  labs(x = "",
       y = "")

hist_pmp <- df_pmp %>% 
  mutate(age_asm = as.numeric(age_asm)) %>% 
  ggplot(aes(x = age_asm, fill = atc))+
  geom_histogram(show.legend = FALSE)+
  scale_fill_manual(values = asm_colors)+
  theme(panel.border = element_blank(),
        panel.background = element_blank(),
        axis.line = element_line(linewidth = 0.2),
        legend.position = c(0.2, 0.5),
        legend.text = element_text(size = 7),
        legend.key.size = unit(0.3, "cm"),
        legend.title = element_text(size = 8),
        axis.text = element_text(size = 10, family = "Arial"),
        axis.title = element_blank(),
        plot.title =  element_blank())+
  scale_x_continuous(breaks = c(10, 20, 30),
                     labels = c(10, 20, 30),
                     expand = c(0,0))+
  scale_y_continuous(breaks = c(5, 15, 25, 30),
                     labels = c(5, 15, 25, 30),
                     expand = c(0,0))+
  labs(x = "",
       y = "")


lcm_lopnr <- df_lcm$LopNr
df_lcm_lev <- df_nth_asm %>% 
  filter(asm %in% c("Lacosamide", "Levetiracetam")) %>% 
  filter(asm == "Lacosamide" | (asm == "Levetiracetam" & !LopNr %in% lcm_lopnr)) %>% 
  mutate(asm_nr = if_else(!is.na(lcm_nr), lcm_nr, lev_nr))


# Retention for matched cohorts
df_brv_all <- df_nth_asm %>% 
  filter(asm %in% c("Brivaracetam", "Lamotrigine"))

df_lcm_all <- df_nth_asm %>% 
  filter(asm %in% c("Lacosamide", "Lamotrigine"))

df_per_all <- df_nth_asm %>% 
  filter(asm %in% c("Perampanel", "Lamotrigine"))


df_1m_1_brv <- df_nth_asm %>% 
  filter(age_cat_epil == "1mo-<1yr") %>% 
  filter(asm %in% c("Brivaracetam", "Valproate"))

df_1m_1_lcm <- df_nth_asm %>% 
  filter(age_cat_epil == "1mo-<1yr") %>% 
  filter(asm %in% c("Lacosamide", "Valproate"))

df_1m_1_per <- df_nth_asm %>% 
  filter(age_cat_epil == "1mo-<1yr") %>% 
  filter(asm %in% c("Perampanel", "Valproate"))


df_1_5_brv <- df_nth_asm %>% 
  filter(age_cat_epil == "1-5yrs") %>% 
  filter(asm %in% c("Brivaracetam", "Valproate"))

df_1_5_lcm <- df_nth_asm %>% 
  filter(age_cat_epil == "1-5yrs") %>% 
  filter(asm %in% c("Lacosamide", "Valproate"))

df_1_5_per <- df_nth_asm %>% 
  filter(age_cat_epil == "1-5yrs") %>% 
  filter(asm %in% c("Perampanel", "Valproate"))


df_6_11_brv <- df_nth_asm %>% 
  filter(age_cat_epil == "6-11yrs") %>% 
  filter(asm %in% c("Brivaracetam", "Lamotrigine"))

df_6_11_lcm <- df_nth_asm %>% 
  filter(age_cat_epil == "6-11yrs") %>% 
  filter(asm %in% c("Lacosamide", "Lamotrigine"))

df_6_11_per <- df_nth_asm %>% 
  filter(age_cat_epil == "6-11yrs") %>% 
  filter(asm %in% c("Perampanel", "Lamotrigine"))

df_12_18_brv <- df_nth_asm %>% 
  filter(age_cat_epil == "12-18yrs") %>% 
  filter(asm %in% c("Brivaracetam", "Lamotrigine"))

df_12_18_lcm <- df_nth_asm %>% 
  filter(age_cat_epil == "12-18yrs") %>% 
  filter(asm %in% c("Lacosamide", "Lamotrigine"))

df_12_18_per <- df_nth_asm %>% 
  filter(age_cat_epil == "12-18yrs") %>% 
  filter(asm %in% c("Perampanel", "Lamotrigine"))


## Matching

brv_1m_1_match <- matchit(relevel(asm, ref = "Valproate") ~ age_epil + sex,
                          data = df_1m_1_brv,
                          method = "nearest",
                          ratio = 1,
                          distance = "glm",
                          antiexact = ~ asm,
                          exact = ~ asm_nr,
                          replace = FALSE,
                          discard = "control")
summary(brv_1m_1_match)
plot(brv_1m_1_match, type = "density", interactive = FALSE)
brv_1m_1_matched_df <- match.data(brv_1m_1_match)


s_nth_brv_1m_1 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = brv_1m_1_matched_df)
names(s_nth_brv_1m_1$strata) <- gsub("atc=", "", names(s_nth_brv_1m_1$strata))
ggsurvplot(s_nth_brv_1m_1,
           brv_1m_1_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           title = "A) All")

brv_1_5_match <- matchit(relevel(asm, ref = "Valproate") ~ age_epil + sex,
                         data = df_1_5_brv,
                         method = "optimal",
                         ratio = 1,
                         distance = "glm",
                         antiexact = ~ asm,
                         exact = ~ asm_nr,
                         replace = FALSE,
                         discard = "control")
summary(brv_1_5_match)
plot(brv_1_5_match, type = "density", interactive = FALSE)
brv_1_5_matched_df <- match.data(brv_1_5_match)


s_nth_brv_1_5 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = brv_1_5_matched_df)
names(s_nth_brv_1_5$strata) <- gsub("atc=", "", names(s_nth_brv_1_5$strata))
ggsurvplot(s_nth_brv_1_5,
           brv_1_5_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           title = "A) All")

brv_6_11_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex,
                          data = df_6_11_brv,
                          method = "nearest",
                          ratio = 1,
                          distance = "glm",
                          anitexact = ~ asm,
                          exact =  ~ asm_nr,
                          replace = FALSE,
                          discard = "control")
summary(brv_6_11_match)
plot(brv_6_11_match, type = "density", interactive = FALSE)
brv_all_matched_df <- match.data(brv_6_11_match)

s_nth_brv_6_11 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = brv_all_matched_df)
names(s_nth_brv_6_11$strata) <- gsub("atc=", "", names(s_nth_brv_6_11$strata))
ggsurvplot(s_nth_brv_6_11,
           brv_all_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           conf.int = TRUE,
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           title = "A) All")

brv_12_18_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex,
                           data = df_12_18_brv,
                           method = "nearest",
                           ratio = 1,
                           distance = "glm",
                           anitexact = ~ asm,
                           exact =  ~ asm_nr,
                           replace = FALSE,
                           discard = "control")
summary(brv_12_18_match)
plot(brv_12_18_match, type = "density", interactive = FALSE)
brv_all_matched_df <- match.data(brv_12_18_match)

s_nth_brv_12_18 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = brv_all_matched_df)
names(s_nth_brv_12_18$strata) <- gsub("atc=", "", names(s_nth_brv_12_18$strata))
ggsurvplot(s_nth_brv_12_18,
           brv_all_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           conf.int = TRUE,
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           title = "A) All")



lcm_1m_1_match <- matchit(relevel(asm, ref = "Valproate") ~ age_epil + sex,
                          data = df_1m_1_lcm,
                          method = "nearest",
                          ratio = 1,
                          distance = "glm",
                          antiexact = ~ asm,
                          exact = ~ asm_nr,
                          replace = FALSE,
                          discard = "control")
summary(lcm_1m_1_match)
plot(lcm_1m_1_match, type = "density", interactive = FALSE)
lcm_1m_1_matched_df <- match.data(lcm_1m_1_match)


s_nth_lcm_1m_1 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = lcm_1m_1_matched_df)
names(s_nth_lcm_1m_1$strata) <- gsub("atc=", "", names(s_nth_lcm_1m_1$strata))
ggsurvplot(s_nth_lcm_1m_1,
           lcm_1m_1_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           conf.int = TRUE,
           title = "A) All")

lcm_1_5_match <- matchit(relevel(asm, ref = "Valproate") ~ age_epil + sex,
                         data = df_1_5_lcm,
                         method = "optimal",
                         ratio = 1,
                         distance = "glm",
                         antiexact = ~ asm,
                         exact = ~ asm_nr,
                         replace = FALSE,
                         discard = "control")
summary(lcm_1_5_match)
plot(lcm_1_5_match, type = "density", interactive = FALSE)
lcm_1_5_matched_df <- match.data(lcm_1_5_match)


s_nth_lcm_1_5 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = lcm_1_5_matched_df)
names(s_nth_lcm_1_5$strata) <- gsub("atc=", "", names(s_nth_lcm_1_5$strata))
ggsurvplot(s_nth_lcm_1_5,
           lcm_1_5_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           conf.int = TRUE,
           pval = TRUE,
           title = "A) All")

lcm_6_11_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex,
                          data = df_6_11_lcm,
                          method = "nearest",
                          ratio = 1,
                          distance = "glm",
                          anitexact = ~ asm,
                          exact =  ~ asm_nr,
                          replace = FALSE,
                          discard = "control")
summary(lcm_6_11_match)
plot(lcm_6_11_match, type = "density", interactive = FALSE)
lcm_all_matched_df <- match.data(lcm_6_11_match)

s_nth_lcm_6_11 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = lcm_all_matched_df)
names(s_nth_lcm_6_11$strata) <- gsub("atc=", "", names(s_nth_lcm_6_11$strata))
ggsurvplot(s_nth_lcm_6_11,
           brv_all_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           conf.int = TRUE,
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           title = "A) All")

lcm_12_18_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex,
                           data = df_12_18_lcm,
                           method = "nearest",
                           ratio = 1,
                           distance = "glm",
                           anitexact = ~ asm,
                           exact =  ~ asm_nr,
                           replace = FALSE,
                           discard = "control")
summary(lcm_12_18_match)
plot(lcm_12_18_match, type = "density", interactive = FALSE)
lcm_all_matched_df <- match.data(lcm_12_18_match)

s_nth_lcm_12_18 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = lcm_all_matched_df)
names(s_nth_lcm_12_18$strata) <- gsub("atc=", "", names(s_nth_lcm_12_18$strata))
ggsurvplot(s_nth_lcm_12_18,
           lcm_all_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           conf.int = TRUE,
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           title = "A) All")



per_1m_1_match <- matchit(relevel(asm, ref = "Valproate") ~ age_epil + sex,
                          data = df_1m_1_per,
                          method = "nearest",
                          ratio = 1,
                          distance = "glm",
                          antiexact = ~ asm,
                          exact = ~ asm_nr,
                          replace = FALSE,
                          discard = "control")
summary(per_1m_1_match)
plot(per_1m_1_match, type = "density", interactive = FALSE)
per_1m_1_matched_df <- match.data(per_1m_1_match)


s_nth_per_1m_1 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = per_1m_1_matched_df)
names(s_nth_per_1m_1$strata) <- gsub("atc=", "", names(s_nth_per_1m_1$strata))
ggsurvplot(s_nth_per_1m_1,
           per_1m_1_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           conf.int = TRUE,
           pval = TRUE,
           title = "A) All")

per_1_5_match <- matchit(relevel(asm, ref = "Valproate") ~ age_epil + sex,
                         data = df_1_5_per,
                         method = "optimal",
                         ratio = 1,
                         distance = "glm",
                         antiexact = ~ asm,
                         exact = ~ asm_nr,
                         replace = FALSE,
                         discard = "control")
summary(per_1_5_match)
plot(per_1_5_match, type = "density", interactive = FALSE)
per_1_5_matched_df <- match.data(per_1_5_match)


s_nth_per_1_5 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = per_1_5_matched_df)
names(s_nth_per_1_5$strata) <- gsub("atc=", "", names(s_nth_per_1_5$strata))
ggsurvplot(s_nth_per_1_5,
           per_1_5_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           conf.int = TRUE,
           pval = TRUE,
           title = "A) All")

per_6_11_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex,
                          data = df_6_11_per,
                          method = "nearest",
                          ratio = 1,
                          distance = "glm",
                          anitexact = ~ asm,
                          exact =  ~ asm_nr,
                          replace = FALSE,
                          discard = "control")
summary(per_6_11_match)
plot(per_6_11_match, type = "density", interactive = FALSE)
per_all_matched_df <- match.data(per_6_11_match)

s_nth_per_6_11 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = per_all_matched_df)
names(s_nth_per_6_11$strata) <- gsub("atc=", "", names(s_nth_per_6_11$strata))
ggsurvplot(s_nth_per_6_11,
           per_all_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           conf.int = TRUE,
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           title = "A) All")

per_12_18_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex,
                           data = df_12_18_per,
                           method = "nearest",
                           ratio = 1,
                           distance = "glm",
                           anitexact = ~ asm,
                           exact =  ~ asm_nr,
                           replace = FALSE,
                           discard = "control")
summary(per_12_18_match)
plot(per_12_18_match, type = "density", interactive = FALSE)
per_all_matched_df <- match.data(per_12_18_match)

s_nth_per_12_18 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = per_all_matched_df)
names(s_nth_per_12_18$strata) <- gsub("atc=", "", names(s_nth_per_12_18$strata))
ggsurvplot(s_nth_per_12_18,
           per_all_matched_df,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           conf.int = TRUE,
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           palette = asm_colors,
           pval = TRUE,
           title = "A) All")


s_nth_brv_lev_naive <- survfit(Surv(as.numeric(persontime_first), discon_first) ~ atc + lev_naive, data = df_brv)
names(s_nth_brv_lev_naive$strata) <- gsub("atc=", "", names(s_nth_brv_lev_naive$strata))
ggsurvplot(s_nth_brv_lev_naive,
           df_brv,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           conf.int = TRUE,
           fontsize = 6,
           censor = FALSE,
           legend = "none",
           #palette = asm_colors,
           #pval = TRUE,
           title = "A) All")


lev_brv_color <- c("Change from LEV" = "forestgreen",
                   "Not from LEV" = "forestgreen")
lev_brv_line <- c("Change from LEV" = "solid",
                  "Not from LEV" = "dashed")

df_brv$lev_to_brv <- factor(df_brv$lev_to_brv,
                            levels = c(1, 0),
                            labels = c("Change from LEV", "Not from LEV"))
s_nth_brv_efter_lev <- survfit(Surv(persontime_first, discon_first) ~ lev_to_brv, data = df_brv)
names(s_nth_brv_efter_lev$strata) <- gsub("lev_to_brv=", "", names(s_nth_brv_efter_lev$strata))
ps_brv_lev <- ggsurvplot(s_nth_brv_efter_lev,
                         df_brv,
                         break.time.by = 365.25,
                         xscale = "d_y",
                         xlim = c(0, 1150),
                         risk.table = "nrisk_cumcensor",
                         fontsize = 4,
                         risk.table.fontsize = 10 / .pt,
                         censor = FALSE,
                         palette = lev_brv_color,
                         linetype = lev_brv_line,
                         title = "A) All")

p_brv_lev <- ps_brv_lev$plot+
  theme(plot.title = element_text(size = 12, face = "bold"),
        axis.title.x = element_text(size = 10),
        axis.title.y = element_text(size = 10),
        axis.text.x = element_text(size = 10),
        axis.text.y = element_text(size = 10),
        legend.title = element_blank(),
        legend.text = element_text(size = 8),
        legend.margin = margin(t = 0, b = 0),legend.position = c(0.4, 0.15),
        legend.key.height = unit(0.25, "cm"),
        legend.key.width = unit(0.9, "cm"),
        legend.box = element_blank())+
  scale_colour_manual(values = lev_brv_color)+
  scale_linetype_manual(values = lev_brv_line)+
  scale_y_continuous(breaks = c(0.00, 0.25, 0.50, 0.75, 1.00),
                     labels = c("0", "25", "50", "75", "100"))+
  guides(color = guide_legend(nrow = 4))+
  labs(y = "Retention (%)",
       x = "Years",
       title = "BRV retention after switch from LEV vs not from LEV")


tab_brv_lev <- ps_brv_lev$table+
  theme(axis.title.y = element_blank(),
        axis.text.y = ggtext::element_markdown(size = 10, color = "black"),
        plot.title = ggtext::element_markdown(size = 12),
        axis.title.x = element_blank(),
        axis.text.x = ggtext::element_markdown(size = 6),
        axis.line.y = element_blank(),
        axis.ticks.y = element_blank())


p_brv_lev + tab_brv_lev + plot_layout(ncol = 1, heights = c(0.8, 0.2))

retention_rates_brv_lev <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_brv_efter_lev, time = seq(0,5) * 365.25)$strata),
                                      "Years" = summary(s_nth_brv_efter_lev, time = seq(0,5) * 365.25)$time / 365.25,
                                      "Retention" = paste(round(summary(s_nth_brv_efter_lev, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                          " (",
                                                          round(summary(s_nth_brv_efter_lev, time = seq(0,5) *365.25)$lower * 100, 1),
                                                          "-",
                                                          round(summary(s_nth_brv_efter_lev, time = seq(0,5) *365.25)$upper * 100, 1),
                                                          ")", sep = ""))
retention_brv_lev <- pivot_wider(retention_rates_brv_lev, names_from = Years, values_from = Retention)
colnames(retention_brv_lev)[2:ncol(retention_brv_lev)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_brv_lev <- retention_brv_lev[order(retention_brv_lev$"1 year", decreasing = TRUE), ]


brv_all_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex + status_ep + inborn + intel_dev + brain_infection + brain_tumor + tsc + cardiac + psych + neuro_malformation,
                         data = df_brv_all,
                         method = "nearest",
                         ratio = 1,
                         distance = "glm",
                         anitexact = ~ asm,
                         exact =  ~ asm_nr,
                         replace = FALSE,
                         discard = "control")
summary(brv_all_match)
plot(brv_all_match, type = "density", interactive = FALSE)
brv_all_matched_df <- match.data(brv_all_match)

brv_all_matched_df$discon_first[brv_all_matched_df$atc == "Brivaracetam" & brv_all_matched_df$persontime_first > (366 * 3)] <- 0
brv_all_matched_df$persontime_first[brv_all_matched_df$atc == "Brivaracetam" & brv_all_matched_df$persontime_first > (366 * 3)] <- 366 * 3

s_nth_brv_all <- survfit(Surv(persontime_first, discon_first) ~ atc, data = brv_all_matched_df)
names(s_nth_brv_all$strata) <- gsub("atc=", "", names(s_nth_brv_all$strata))
ps_brv_ltg <- ggsurvplot(s_nth_brv_all,
                         brv_all_matched_df,
                         break.time.by = 365.25,
                         xscale = "d_y",
                         xlim = c(0, 1840),
                         ylim = c(0.25, 1.00),
                         tables.height = 0.01,
                         risk.table.fontsize = 3 /.pt,
                         risk.table = "nrisk_cumcensor",
                         risk.table.height = 0.1,
                         fontsize = 6,
                         censor = FALSE,
                         palette = asm_colors,
                         linetype = asm_patterns,
                         title = "A BRV users matched to LTG users")


retention_rates_brv_matched <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_brv_all, time = seq(0,5) * 365.25)$strata),
                                          "Years" = summary(s_nth_brv_all, time = seq(0,5) * 365.25)$time / 365.25,
                                          "Retention" = paste(round(summary(s_nth_brv_all, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                              " (",
                                                              round(summary(s_nth_brv_all, time = seq(0,5) *365.25)$lower * 100, 1),
                                                              "-",
                                                              round(summary(s_nth_brv_all, time = seq(0,5) *365.25)$upper * 100, 1),
                                                              ")", sep = ""))
retention_brv_matched <- pivot_wider(retention_rates_brv_matched, names_from = Years, values_from = Retention)
colnames(retention_brv_matched)[2:ncol(retention_brv_matched)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_brv_matched <- retention_brv_matched[order(retention_brv_matched$"1 year", decreasing = TRUE), ]

lcm_all_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex + status_ep + inborn + intel_dev + brain_infection + brain_tumor + tsc + cardiac + psych + neuro_malformation,
                         data = df_lcm_all,
                         method = "nearest",
                         ratio = 1,
                         distance = "glm",
                         anitexact = ~ asm,
                         exact =  ~ asm_nr,
                         replace = FALSE,
                         discard = "control")
summary(lcm_all_match)
plot(lcm_all_match, type = "density", interactive = FALSE)
lcm_all_matched_df <- match.data(lcm_all_match)



s_nth_lcm_all <- survfit(Surv(persontime_first, discon_first) ~ atc, data = lcm_all_matched_df)
names(s_nth_lcm_all$strata) <- gsub("atc=", "", names(s_nth_lcm_all$strata))
ps_lcm_ltg <- ggsurvplot(s_nth_lcm_all,
                         lcm_all_matched_df,
                         break.time.by = 365.25,
                         xscale = "d_y",
                         xlim = c(0, 1840),
                         ylim = c(0.25, 1.00),
                         tables.height = 0.01,
                         risk.table.fontsize = 3 /.pt,
                         risk.table = "nrisk_cumcensor",
                         risk.table.height = 0.1,
                         fontsize = 6,
                         censor = FALSE,
                         palette = asm_colors,
                         linetype = asm_patterns,
                         title = "B LCM users matched to LTG users")

retention_rates_lcm_matched <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_lcm_all, time = seq(0,5) * 365.25)$strata),
                                          "Years" = summary(s_nth_lcm_all, time = seq(0,5) * 365.25)$time / 365.25,
                                          "Retention" = paste(round(summary(s_nth_lcm_all, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                              " (",
                                                              round(summary(s_nth_lcm_all, time = seq(0,5) *365.25)$lower * 100, 1),
                                                              "-",
                                                              round(summary(s_nth_lcm_all, time = seq(0,5) *365.25)$upper * 100, 1),
                                                              ")", sep = ""))
retention_lcm_matched <- pivot_wider(retention_rates_lcm_matched, names_from = Years, values_from = Retention)
colnames(retention_lcm_matched)[2:ncol(retention_lcm_matched)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_lcm_matched <- retention_lcm_matched[order(retention_lcm_matched$"1 year", decreasing = TRUE), ]


per_all_match <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil + sex + status_ep + inborn + intel_dev + brain_infection + brain_tumor + tsc + cardiac + psych + neuro_malformation,
                         data = df_per_all,
                         method = "nearest",
                         ratio = 1,
                         distance = "glm",
                         anitexact = ~ asm,
                         exact =  ~ asm_nr,
                         replace = FALSE,
                         discard = "control")
summary(per_all_match)
summary(per_all_match)$sum.all
summary(per_all_match)$sum.matched
summary(per_all_match)$nn



plot(per_all_match, type = "density", interactive = FALSE)
per_all_matched_df <- match.data(per_all_match)

per_all_matched_df$discon_first[per_all_matched_df$atc == "Perampanel" & per_all_matched_df$persontime_first > (366 * 3)] <- 0
per_all_matched_df$persontime_first[per_all_matched_df$atc == "Perampanel" & per_all_matched_df$persontime_first > (366 * 3)] <- 366 * 3

s_nth_per_all <- survfit(Surv(persontime_first, discon_first) ~ atc, data = per_all_matched_df)
names(s_nth_per_all$strata) <- gsub("atc=", "", names(s_nth_per_all$strata))
ps_per_ltg <- ggsurvplot(s_nth_per_all,
                         per_all_matched_df,
                         break.time.by = 365.25,
                         xscale = "d_y",
                         xlim = c(0, 1840),
                         ylim = c(0.25, 1.00),
                         tables.height = 0.2,
                         risk.table.fontsize = 3 /.pt,
                         risk.table = "nrisk_cumcensor",
                         risk.table.height = 0.2,
                         fontsize = 6,
                         censor = FALSE,
                         palette = asm_colors,
                         linetype = asm_patterns,
                         title = "C PER users matched to LTG users")


retention_rates_per_matched <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_per_all, time = seq(0,5) * 365.25)$strata),
                                          "Years" = summary(s_nth_per_all, time = seq(0,5) * 365.25)$time / 365.25,
                                          "Retention" = paste(round(summary(s_nth_per_all, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                              " (",
                                                              round(summary(s_nth_per_all, time = seq(0,5) *365.25)$lower * 100, 1),
                                                              "-",
                                                              round(summary(s_nth_per_all, time = seq(0,5) *365.25)$upper * 100, 1),
                                                              ")", sep = ""))
retention_per_matched <- pivot_wider(retention_rates_per_matched, names_from = Years, values_from = Retention)
colnames(retention_per_matched)[2:ncol(retention_per_matched)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_per_matched <- retention_per_matched[order(retention_per_matched$"1 year", decreasing = TRUE), ]




plot_tema2 <- theme(plot.title = element_text(size = 10, face = "bold"),
                    axis.text.x = element_text(size = 7),
                    axis.text.y = element_text(size = 7),
                    legend.title = element_blank(),
                    legend.text = element_text(size = 6),
                    legend.key.width = unit(0.2, "cm"),
                    legend.key.height = unit(0.1, "cm"),
                    legend.margin = margin(t = 0, b = 0))


tab_tema <- theme(axis.title.y = element_blank(),
                  axis.text.y = ggtext::element_markdown(size = 6),
                  plot.title = ggtext::element_markdown(size = 7),
                  axis.title.x = element_blank(),
                  axis.text.x = ggtext::element_markdown(size = 6),
                  axis.line.y = element_blank(),
                  axis.ticks.y = element_blank())


p_brv_matched <- ps_brv_ltg$plot+
  plot_tema2+
  scale_colour_manual(values = asm_colors)+
  scale_y_continuous(breaks = c(0.25, 0.50, 0.75, 1.00),
                     labels = c("25", "50", "75", "100"))+
  theme(plot.title = element_text(size = 7, face = "bold"),
        legend.position = c(0.3, 0.15),
        legend.key.width = unit(0.5, "cm"),
        axis.title.x = element_text(size = 6),
        axis.title.y = element_text(size = 6),
        plot.margin = margin(b = 0, unit = "pt"))+
  labs(x = "Years",
       y = "Retention (%)")

tabl_brv_matched <- ps_brv_ltg$table+
  tab_tema+
  scale_colour_manual(values = asm_colors)+
  theme(axis.text.y = ggtext::element_markdown(size = 4),
        plot.title = ggtext::element_markdown(size = 5),
        axis.line.x = element_line(size = 0.2),
        axis.ticks.x = element_line(size = 0.2),
        axis.text.x = ggtext::element_markdown(size = 4),
        axis.title.y = element_blank(),
        plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"))

p_lcm_matched <- ps_lcm_ltg$plot+
  plot_tema2+
  scale_colour_manual(values = asm_colors)+
  scale_y_continuous(breaks = c(0.25, 0.50, 0.75, 1.00),
                     labels = c("25", "50", "75", "100"))+
  theme(plot.title = element_text(size = 7, face = "bold"),
        legend.position = c(0.3, 0.15),
        legend.key.width = unit(0.5, "cm"),
        axis.title.x = element_text(size = 6),
        axis.title.y = element_blank(),
        plot.margin = margin(b = 0, unit = "pt"))+
  labs(x = "Years")

tabl_lcm_matched <- ps_lcm_ltg$table+
  tab_tema+
  scale_colour_manual(values = asm_colors)+
  theme(axis.text.y = ggtext::element_markdown(size = 4),
        plot.title = ggtext::element_markdown(size = 5),
        axis.line.x = element_line(size = 0.2),
        axis.ticks.x = element_line(size = 0.2),
        axis.text.x = ggtext::element_markdown(size = 4),
        plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"))

p_per_matched <- ps_per_ltg$plot+
  plot_tema2+
  scale_colour_manual(values = asm_colors)+
  scale_y_continuous(breaks = c(0.25, 0.50, 0.75, 1.00),
                     labels = c("25", "50", "75", "100"))+
  theme(plot.title = element_text(size = 7, face = "bold"),
        legend.position = c(0.3, 0.15),
        legend.key.width = unit(0.5, "cm"),
        axis.title.x = element_text(size = 6),
        axis.title.y = element_blank(),
        plot.margin = margin(b = 0, unit = "pt"))+
  labs(x = "Years")

tabl_per_matched <- ps_per_ltg$table+
  tab_tema+
  scale_colour_manual(values = asm_colors)+
  theme(axis.text.y = ggtext::element_markdown(size = 4),
        plot.title = ggtext::element_markdown(size = 5),
        axis.line.x = element_line(size = 0.2),
        axis.ticks.x = element_line(size = 0.2),
        axis.text.x = ggtext::element_markdown(size = 4),
        plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"))


p_brv_matched + p_lcm_matched + p_per_matched + 
  tabl_brv_matched + tabl_lcm_matched + tabl_per_matched + plot_layout(ncol = 3, heights = c(1, 0.15))


retention_list_matched <- list("BRV" = retention_brv_matched,
                               "LCM" = retention_lcm_matched,
                               "PER" = retention_per_matched)


match_details_km = list("BRV unmatched" = as.data.frame(summary(brv_all_match)$sum.all),
                        "BRV matched" = as.data.frame(summary(brv_all_match)$sum.matched),
                        "BRV numbers" = as.data.frame(summary(brv_all_match)$nn),
                        "LCM unmatched" = as.data.frame(summary(lcm_all_match)$sum.all),
                        "LCM matched" = as.data.frame(summary(lcm_all_match)$sum.matched),
                        "LCM numbers" = as.data.frame(summary(lcm_all_match)$nn),
                        "PER unmatched" = as.data.frame(summary(per_all_match)$sum.all),
                        "PER matched" = as.data.frame(summary(per_all_match)$sum.matched),
                        "PER numbers" = as.data.frame(summary(per_all_match)$nn))



cuminc(Surv(persontime_first, as.factor(discon_first_cif)) ~ 1 + atc, data = d_nth_all) %>% 
  tbl_cuminc(times = c(365*1, 365*2, 365*3, 365*4 + 1, 365*5 + 1),
             label_header = "{round(time/365.25)}-year cuminc") %>% 
  as.data.frame()

cuminc(Surv(persontime_first, as.factor(discon_first_cif)) ~ 1 + atc, data = d_nth_all) %>% 
  ggcuminc(linetype_aes = TRUE)+
  add_risktable(risktable_stats = "{n.risk} ({cum.event})")+
  scale_color_manual(values = asm_colors)+
  scale_linetype_manual(values = asm_patterns)+
  scale_x_continuous(breaks = c(0, 365, 365*2, 365*3 + 1, 365*4 + 1, 365*5 + 1),
                     labels = c("0", "1", "2", "3", "4", "5"),
                     limits = c(0, 1840))+
  scale_y_continuous(breaks = c(0.00, 0.25, 0.50, 0.75, 1.00),
                     labels = c("0", "25", "50", "75", "100"))+
  labs(x = "Years",
       y = "% Discontinued",
       title = "Cumulative incidence of discontinuation of each ASM")+
  theme(panel.background = element_blank(),
        panel.grid = element_blank(),
        legend.position = c(0.8, 0.2),
        legend.background = element_blank(),
        title = element_text(size = 8),
        axis.text.x = element_text(size = 7),
        axis.text.y = element_text(size = 7),
        legend.key.height = unit(3, "pt"),
        legend.key.width = unit(20, "pt"),
        legend.text = element_text(size = 5))+
  guides(color = guide_legend(nrow = 4))
