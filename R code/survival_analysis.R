## Survival analysis

asm_colors <- c("Brivaracetam" = "forestgreen",
                "Cenobamate" = "darkorange3",
                "Lacosamide" = "magenta",
                "Perampanel" = "mediumorchid4",
                "Carbamazepine" = "bisque",
                "Lamotrigine" = "lightsteelblue",
                "Levetiracetam" = "lightskyblue1",
                "Valproate" = "lightpink",
                "Oxcarbazepine" = "thistle1",
                "Other" = "grey95",
                "Everolimus" = "darkgoldenrod1")

asm_patterns <- c("Brivaracetam" = "solid",
                  "Cenobamate" = "solid",
                  "Lacosamide" = "solid",
                  "Perampanel" = "solid",
                  "Carbamazepine" = "dashed",
                  "Lamotrigine" = "dashed",
                  "Levetiracetam" = "dashed",
                  "Valproate" = "dashed",
                  "Oxcarbazepine" = "dashed",
                  "Other" = "solid",
                  "Everolimus" = "solid")


# Removing patients who started the ASM aged > 17.
d_nth_all <- df_nth_asm %>% 
  filter(as.numeric(age_asm) < 18) %>% 
  filter(atc != "Cenobamate")
 
# Manually censoring ASMs at the last time point where 10 or more patients remained in analysis (at risk). If not 10 patients at time point 1 year the asm is removed.

d_nth_all$discon_first[d_nth_all$atc == "Perampanel" & d_nth_all$persontime_first > (366 * 4)] <- 0
d_nth_all$discon_first_cif[d_nth_all$atc == "Perampanel" & d_nth_all$persontime_first > (366 * 4)] <- 0
d_nth_all$persontime_first[d_nth_all$atc == "Perampanel" & d_nth_all$persontime_first > (366 * 4)] <- (366 * 4)
d_nth_all$discon_first[d_nth_all$atc == "Brivaracetam" & d_nth_all$persontime_first > (366 * 3)] <- 0
d_nth_all$discon_first_cif[d_nth_all$atc == "Brivaracetam" & d_nth_all$persontime_first > (366 * 3)] <- 0
d_nth_all$persontime_first[d_nth_all$atc == "Brivaracetam" & d_nth_all$persontime_first > (366 * 3)] <- (366 * 3)


d_nth_1m_1 <- df_nth_asm %>% 
  filter(age_cat_epil == "1mo-<1yr") %>% 
  filter(!atc %in% c("Cenobamate"))

d_nth_1m_1$discon_first[d_nth_1m_1$atc == "Perampanel" & d_nth_1m_1$persontime_first > (366 * 1)] <- 0
d_nth_1m_1$persontime_first[d_nth_1m_1$atc == "Perampanel" & d_nth_1m_1$persontime_first > (366 * 1)] <- (366 * 1)
d_nth_1m_1$discon_first[d_nth_1m_1$atc == "Brivaracetam" & d_nth_1m_1$persontime_first > (366 * 1)] <- 0
d_nth_1m_1$persontime_first[d_nth_1m_1$atc == "Brivaracetam" & d_nth_1m_1$persontime_first > (366 * 1)] <- (366 * 1)


d_nth_1_5 <- df_nth_asm %>% 
  filter(age_cat_epil == "1-5yrs") %>% 
  filter(! atc %in% c("Cenobamate"))

d_nth_1_5$discon_first[d_nth_1_5$atc == "Perampanel" & d_nth_1_5$persontime_first > (366 * 1)] <- 0
d_nth_1_5$persontime_first[d_nth_1_5$atc == "Perampanel" & d_nth_1_5$persontime_first > (366 * 1)] <- (366 * 1)
d_nth_1_5$discon_first[d_nth_1_5$atc == "Brivaracetam" & d_nth_1_5$persontime_first > (366 * 3)] <- 0
d_nth_1_5$persontime_first[d_nth_1_5$atc == "Brivaracetam" & d_nth_1_5$persontime_first > (366 * 3)] <- (366 * 3)

d_nth_6_11 <- df_nth_asm %>% 
  filter(age_cat_epil == "6-11yrs") %>% 
  filter(!atc %in% c("Cenobamate"))

d_nth_6_11$discon_first[d_nth_6_11$atc == "Perampanel" & d_nth_6_11$persontime_first > (366 * 2)] <- 0
d_nth_6_11$persontime_first[d_nth_6_11$atc == "Perampanel" & d_nth_6_11$persontime_first > (366 * 2)] <- (366 * 3)
d_nth_6_11$discon_first[d_nth_6_11$atc == "Brivaracetam" & d_nth_6_11$persontime_first > (366 * 3)] <- 0
d_nth_6_11$persontime_first[d_nth_6_11$atc == "Brivaracetam" & d_nth_6_11$persontime_first > (366 * 3)] <- (366 * 3)

d_nth_12_18 <- df_nth_asm %>% 
  filter(age_cat_epil == "12-18yrs") %>% 
  filter(!atc %in% c("Cenobamate", "Perampanel"))

d_nth_12_18$discon_first[d_nth_12_18$atc == "Brivaracetam" & d_nth_12_18$persontime_first > (366 * 1)] <- 0
d_nth_12_18$persontime_first[d_nth_12_18$atc == "Brivaracetam" & d_nth_12_18$persontime_first > (366 * 1)] <- (366 * 3)
d_nth_12_18$discon_first[d_nth_12_18$atc == "Cenobamate" & d_nth_12_18$persontime_first > (366 * 1)] <- 0
d_nth_12_18$persontime_first[d_nth_12_18$atc == "Cenobamate" & d_nth_12_18$persontime_first > (366 * 1)] <- (366 * 1)


d_nth_12_18m <- d_nth_12_18 %>% 
  filter(sex == "1") %>% 
  filter(!atc %in% c("Cenobamate", "Brivaracetam"))

d_nth_12_18m$discon_first[d_nth_12_18m$atc == "Lacosamide" & d_nth_12_18m$persontime_first > (366 * 2)] <- 0
d_nth_12_18m$persontime_first[d_nth_12_18m$atc == "Lacosamide" & d_nth_12_18m$persontime_first > (366 * 2)] <- (366 * 2)

d_nth_12_18f <- d_nth_12_18 %>% 
  filter(sex == "2") %>% 
  filter(!atc %in% c("Cenobamate", "Brivaracetam"))

d_nth_12_18f$discon_first[d_nth_12_18f$atc == "Lacosamide" & d_nth_12_18f$persontime_first > (366 * 2)] <- 0
d_nth_12_18f$persontime_first[d_nth_12_18f$atc == "Lacosamide" & d_nth_12_18f$persontime_first > (366 * 2)] <- (366 * 2)


# Kaplan-Meier analyses and plots.

s_nth_all <- survfit(Surv(persontime_first, discon_first) ~ atc, data = d_nth_all)
names(s_nth_all$strata) <- gsub("atc=", "", names(s_nth_all$strata))
ps_nth_all <- ggsurvplot(s_nth_all,
           d_nth_all,
           break.time.by = 365.25,
           xscale = "d_y",
           xlim = c(0, 1840),
           risk.table = "nrisk_cumcensor",
           tables.height = 0.15,
           risk.table.fontsize = 10 /.pt,
           censor = FALSE,
           palette = asm_colors,
           linetype = asm_patterns)

ps_nth_all$plot+
  labs(title = "",
       x = "Years",
       y = "Retention")+
  plot_tema+
  theme(legend.position = "none")+
  scale_colour_manual(values = asm_colors)+
  scale_y_continuous(breaks = c(0.00, 0.25, 0.50, 0.75, 1.00),
                     labels = c("0", "25", "50", "75", "100"))


ps_nth_all$table



s_nth_1m_1 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = d_nth_1m_1)
names(s_nth_1m_1$strata) <- gsub("atc=", "", names(s_nth_1m_1$strata))
ps_nth_1m_1 <- ggsurvplot(s_nth_1m_1,
                          d_nth_1m_1,
                          break.time.by = 365.25,
                          xscale = "d_y",
                          xlim = c(0, 1860),
                          risk.table = "nrisk_cumcensor",
                          tables.height = 0.15,
                          risk.table.fontsize = 10 /.pt,
                          censor = FALSE,
                          legend = "none",
                          palette = asm_colors,
                          linetype = asm_patterns,
                          title = "A) 1mo-<1yr")

s_nth_1_5 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = d_nth_1_5)
names(s_nth_1_5$strata) <- gsub("atc=", "", names(s_nth_1_5$strata))
ps_nth_1_5 <- ggsurvplot(s_nth_1_5,
                         d_nth_1_5,
                         break.time.by = 365.25,
                         xscale = "d_y",
                         xlim = c(0, 1860),
                         risk.table = "nrisk_cumcensor",
                         tables.height = 0.15,
                         risk.table.fontsize = 10 /.pt,
                         censor = FALSE,
                         legend = "none",
                         palette = asm_colors,
                         linetype = asm_patterns,
                         title = "B) 1-5yrs")

s_nth_6_11 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = d_nth_6_11)
names(s_nth_6_11$strata) <- gsub("atc=", "", names(s_nth_6_11$strata))
ps_nth_6_11 <- ggsurvplot(s_nth_6_11,
                          d_nth_6_11,
                          break.time.by = 365.25,
                          xscale = "d_y",
                          xlim = c(0, 1860),
                          risk.table = "nrisk_cumcensor",
                          tables.height = 0.15,
                          risk.table.fontsize = 10 /.pt,
                          censor = FALSE,
                          palette = asm_colors,
                          linetype = asm_patterns,
                          title = "C) 6-11yrs")

s_nth_12_18 <- survfit(Surv(persontime_first, discon_first) ~ atc, data = d_nth_12_18)
names(s_nth_12_18$strata) <- gsub("atc=", "", names(s_nth_12_18$strata))
ps_nth_12_18 <- ggsurvplot(s_nth_12_18,
                           d_nth_12_18,
                           break.time.by = 365.25,
                           xscale = "d_y",
                           xlim = c(0, 1860),
                           risk.table = "nrisk_cumcensor",
                           tables.height = 0.15,
                           risk.table.fontsize = 10 /.pt,
                           censor = FALSE,
                           legend = "none",
                           palette = asm_colors,
                           linetype = asm_patterns,
                           title = "D) 12-17yrs")

s_nth_12_18m <- survfit(Surv(persontime_first, discon_first) ~ atc, data = d_nth_12_18m)
names(s_nth_12_18m$strata) <- gsub("atc=", "", names(s_nth_12_18m$strata))
ps_nth_12_18m <- ggsurvplot(s_nth_12_18m,
                            d_nth_12_18m,
                            break.time.by = 365.25,
                            xscale = "d_y",
                            xlim = c(0, 1860),
                            risk.table = "nrisk_cumcensor",
                            tables.height = 0.15,
                            risk.table.fontsize = 10 /.pt,
                            censor = FALSE,
                            legend = "none",
                            palette = asm_colors,
                            linetype = asm_patterns,
                            title = "E) Male 12-17yrs")

s_nth_12_18f <- survfit(Surv(persontime_first, discon_first) ~ atc, data = d_nth_12_18f)
names(s_nth_12_18f$strata) <- gsub("atc=", "", names(s_nth_12_18f$strata))
ps_nth_12_18_f <- ggsurvplot(s_nth_12_18f,
                             d_nth_12_18f,
                             break.time.by = 365.25,
                             xscale = "d_y",
                             xlim = c(0, 1860),
                             risk.table = "nrisk_cumcensor",
                             risk.table.title = "",
                             tables.height = 0.15,
                             risk.table.fontsize = 10 /.pt,
                             censor = FALSE,
                             legend = "none",
                             palette = asm_colors,
                             linetype = asm_patterns,
                             title = "F) Female 12-17yrs")

plot_tema <- theme(plot.title = element_text(size = 12, face = "bold", family = "Arial"),
                   axis.title.x = element_text(size = 10, family = "Arial"),
                   axis.title.y = element_blank(),
                   axis.text.x = element_text(size = 10, family = "Arial"),
                   axis.text.y = element_text(size = 10, family = "Arial"),
                   legend.title = element_blank(),
                   legend.text = element_text(size = 8, family = "Arial"),
                   legend.key.width = unit(0.2, "cm"),
                   legend.key.height = unit(0.1, "cm"),
                   legend.margin = margin(t = 0, b = 0))

p_1m_1 <- ps_nth_1m_1$plot+
  plot_tema+
  scale_colour_manual(values = asm_colors)+
  scale_y_continuous(breaks = c(0.00, 0.25, 0.50, 0.75, 1.00),
                     labels = c("0", "25", "50", "75", "100"))

p_1_5 <- ps_nth_1_5$plot+
  plot_tema+
  scale_colour_manual(values = asm_colors)+
  scale_y_continuous(breaks = c(0.00, 0.25, 0.50, 0.75, 1.00),
                     labels = c("0", "25", "50", "75", "100"))

p_6_11 <- ps_nth_6_11$plot+
  plot_tema+
  theme(legend.position = c(0.48, 0.15),
        legend.key.height = unit(0.25, "cm"),
        legend.key.width = unit(0.9, "cm"),
        legend.box = element_blank())+
  scale_colour_manual(values = asm_colors)+
  scale_linetype_manual(values = asm_patterns)+
  scale_y_continuous(breaks = c(0.00, 0.25, 0.50, 0.75, 1.00),
                     labels = c("0", "25", "50", "75", "100"))+
  guides(color = guide_legend(nrow = 4))

p_12_18 <- ps_nth_12_18$plot+
  plot_tema+
  scale_colour_manual(values = asm_colors)+
  scale_y_continuous(breaks = c(0.00, 0.25, 0.50, 0.75, 1.00),
                     labels = c("0", "25", "50", "75", "100"))


tab_tema <- theme(axis.title.y = element_blank(),
                  axis.text.y = ggtext::element_markdown(size = 6),
                  plot.title = ggtext::element_markdown(size = 7),
                  axis.title.x = element_blank(),
                  axis.text.x = ggtext::element_markdown(size = 6),
                  axis.line.y = element_blank(),
                  axis.ticks.y = element_blank())


tabl_1m_1 <- ps_nth_1m_1$table+
  tab_tema+
  scale_colour_manual(values = asm_colors)

tabl_1_5 <- ps_nth_1_5$table+
  tab_tema+
  scale_colour_manual(values = asm_colors)

tabl_6_11 <- ps_nth_6_11$table+
  tab_tema+
  scale_colour_manual(values = asm_colors)

tabl_12_17 <- ps_nth_12_18$table+
  tab_tema+
  scale_colour_manual(values = asm_colors)




p_1m_1 + p_1_5 +
  tabl_1m_1 + tabl_1_5 +
  p_6_11 + p_12_18 +
  tabl_6_11 + tabl_12_17 +
  plot_layout(ncol = 2,
              heights = c(1, 0.5, 1, 0.5))

tema <- theme(legend.position = c(0.5, 0.2),
              legend.title = element_blank(),
              legend.text = element_text(size = 11),
              legend.key.spacing.y = unit(0.5, "pt"),
              legend.key.width = unit(1, "line"),
              legend.key.height = unit(0.3, "line"),
              legend.box.background = element_blank(),
              legend.background = element_blank(),
              axis.title.y = element_blank(),
              axis.text.x = element_text(size = 10),
              axis.text.y = element_text(size = 10),
              axis.title.x = element_text(size = 10, face = "bold"))


px <- ps_nth_1m_1$plot + tema + scale_y_continuous(labels = c("0", "25", "50", "75", "100")) +
  ps_nth_1_5$plot + tema + scale_y_continuous(labels = c("0", "25", "50", "75", "100")) +
  ps_nth_6_11$plot + tema + scale_y_continuous(labels = c("0", "25", "50", "75", "100")) +
  ps_nth_12_18$plot + tema + scale_y_continuous(labels = c("0", "25", "50", "75", "100")) +
  plot_layout(ncol = 2)


px1 <- ps_nth_1m_1$plot + tema + scale_y_continuous(labels = c("0", "25", "50", "75", "100"))
px2 <- ps_nth_1_5$plot + tema + scale_y_continuous(labels = c("0", "25", "50", "75", "100"))
px3 <- ps_nth_6_11$plot + tema + scale_y_continuous(labels = c("0", "25", "50", "75", "100"))
px4 <- ps_nth_12_18$plot + tema + scale_y_continuous(labels = c("0", "25", "50", "75", "100")) + guides(color = guide_legend(nrow = 4))

pxx <- px1 + px2 + px3 + px4 + plot_layout(ncol = 2)

ps_nth_12_18m$table
ps_nth_12_18_f$table



# Extracting retention numbers and confidence intervals and saving as tables.

retention_rates_nth_all <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_all, time = seq(0,5) * 365.25)$strata),
                                       "Years" = summary(s_nth_all, time = seq(0,5) * 365.25)$time / 365.25,
                                       "Retention" = paste(round(summary(s_nth_all, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                           " (",
                                                           round(summary(s_nth_all, time = seq(0,5) *365.25)$lower * 100, 1),
                                                           "-",
                                                           round(summary(s_nth_all, time = seq(0,5) *365.25)$upper * 100, 1),
                                                           ")", sep = ""))
retention_nth_all <- pivot_wider(retention_rates_nth_all, names_from = Years, values_from = Retention)
colnames(retention_nth_all)[2:ncol(retention_nth_all)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_nth_all <- retention_nth_all[order(retention_nth_all$"1 year", decreasing = TRUE), ]

retention_rates_nth_1m_1 <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_1m_1, time = seq(0,5) * 365.25)$strata),
                                       "Years" = summary(s_nth_1m_1, time = seq(0,5) * 365.25)$time / 365.25,
                                       "Retention" = paste(round(summary(s_nth_1m_1, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                           " (",
                                                           round(summary(s_nth_1m_1, time = seq(0,5) *365.25)$lower * 100, 1),
                                                           "-",
                                                           round(summary(s_nth_1m_1, time = seq(0,5) *365.25)$upper * 100, 1),
                                                           ")", sep = ""))
retention_nth_1m_1 <- pivot_wider(retention_rates_nth_1m_1, names_from = Years, values_from = Retention)
colnames(retention_nth_1m_1)[2:ncol(retention_nth_1m_1)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_nth_1m_1 <- retention_nth_1m_1[order(retention_nth_1m_1$"1 year", decreasing = TRUE), ]

retention_rates_nth_1_5 <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_1_5, time = seq(0,5) * 365.25)$strata),
                                      "Years" = summary(s_nth_1_5, time = seq(0,5) * 365.25)$time / 365.25,
                                      "Retention" = paste(round(summary(s_nth_1_5, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                          " (",
                                                          round(summary(s_nth_1_5, time = seq(0,5) *365.25)$lower * 100, 1),
                                                          "-",
                                                          round(summary(s_nth_1_5, time = seq(0,5) *365.25)$upper * 100, 1),
                                                          ")", sep = ""))
retention_nth_1_5 <- pivot_wider(retention_rates_nth_1_5, names_from = Years, values_from = Retention)
colnames(retention_nth_1_5)[2:ncol(retention_nth_1_5)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_nth_1_5 <- retention_nth_1_5[order(retention_nth_1_5$"1 year", decreasing = TRUE), ]

retention_rates_nth_6_11 <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_6_11, time = seq(0,5) * 365.25)$strata),
                                       "Years" = summary(s_nth_6_11, time = seq(0,5) * 365.25)$time / 365.25,
                                       "Retention" = paste(round(summary(s_nth_6_11, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                           " (",
                                                           round(summary(s_nth_6_11, time = seq(0,5) *365.25)$lower * 100, 1),
                                                           "-",
                                                           round(summary(s_nth_6_11, time = seq(0,5) *365.25)$upper * 100, 1),
                                                           ")", sep = ""))
retention_nth_6_11 <- pivot_wider(retention_rates_nth_6_11, names_from = Years, values_from = Retention)
colnames(retention_nth_6_11)[2:ncol(retention_nth_6_11)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_nth_6_11 <- retention_nth_6_11[order(retention_nth_6_11$"1 year", decreasing = TRUE), ]

retention_rates_nth_12_18 <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_12_18, time = seq(0,5) * 365.25)$strata),
                                        "Years" = summary(s_nth_12_18, time = seq(0,5) * 365.25)$time / 365.25,
                                        "Retention" = paste(round(summary(s_nth_12_18, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                            " (",
                                                            round(summary(s_nth_12_18, time = seq(0,5) *365.25)$lower * 100, 1),
                                                            "-",
                                                            round(summary(s_nth_12_18, time = seq(0,5) *365.25)$upper * 100, 1),
                                                            ")", sep = ""))
retention_nth_12_18 <- pivot_wider(retention_rates_nth_12_18, names_from = Years, values_from = Retention)
colnames(retention_nth_12_18)[2:ncol(retention_nth_12_18)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_nth_12_18 <- retention_nth_12_18[order(retention_nth_12_18$"1 year", decreasing = TRUE), ]

retention_rates_nth_12_18m <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_12_18m, time = seq(0,5) * 365.25)$strata),
                                         "Years" = summary(s_nth_12_18m, time = seq(0,5) * 365.25)$time / 365.25,
                                         "Retention" = paste(round(summary(s_nth_12_18m, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                             " (",
                                                             round(summary(s_nth_12_18m, time = seq(0,5) *365.25)$lower * 100, 1),
                                                             "-",
                                                             round(summary(s_nth_12_18m, time = seq(0,5) *365.25)$upper * 100, 1),
                                                             ")", sep = ""))
retention_nth_12_18m <- pivot_wider(retention_rates_nth_12_18m, names_from = Years, values_from = Retention)
colnames(retention_nth_12_18m)[2:ncol(retention_nth_12_18m)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_nth_12_18m <- retention_nth_12_18m[order(retention_nth_12_18m$"1 year", decreasing = TRUE), ]

retention_rates_nth_12_18f <- data.frame("ASM" = gsub("atc=", "", summary(s_nth_12_18f, time = seq(0,5) * 365.25)$strata),
                                         "Years" = summary(s_nth_12_18f, time = seq(0,5) * 365.25)$time / 365.25,
                                         "Retention" = paste(round(summary(s_nth_12_18f, time = seq(0,5) * 365.25)$surv * 100, 1),
                                                             " (",
                                                             round(summary(s_nth_12_18f, time = seq(0,5) *365.25)$lower * 100, 1),
                                                             "-",
                                                             round(summary(s_nth_12_18f, time = seq(0,5) *365.25)$upper * 100, 1),
                                                             ")", sep = ""))
retention_nth_12_18f <- pivot_wider(retention_rates_nth_12_18f, names_from = Years, values_from = Retention)
colnames(retention_nth_12_18f)[2:ncol(retention_nth_12_18f)] <- c("0 years", "1 year", "2 years", "3 years", "4 years", "5 years")
retention_nth_12_18f <- retention_nth_12_18f[order(retention_nth_12_18f$"1 year", decreasing = TRUE), ]





ls_ret <- list()

ls_ret$later_all <- retention_nth_all
ls_ret$later_1m_1 <- retention_nth_1m_1
ls_ret$later_1_5 <- retention_nth_1_5
ls_ret$later_6_11 <- retention_nth_6_11
ls_ret$later_12_18 <- retention_nth_12_18
ls_ret$later_12_18m <- retention_nth_12_18m
ls_ret$later_12_18f <- retention_nth_12_18f


# Cox regressions (discontinuation = event, death or end of study = censor).

cols_cox_n <- c("age_epil", "sex", "asm_nr", "brain_infection", "brain_tumor", "inborn", "intel_dev", "neuro_malformation", "status_ep", "tsc")
cols_cox_multi_n <- cols_cox_n

cols_cox_brv <- cols_cox_n[!cols_cox_n %in% c("inborn", "brain_tumor")]

ls_cox_brv <- as.list(rep(NA, length(cols_cox_brv)))
names(ls_cox_brv) <- cols_cox_brv
for (col in cols_cox_brv) {
  temp <- coxph(as.formula(paste0("Surv(persontime_first, discon_first) ~ ", paste(col, collapse = " + "))), data = df_brv[df_brv$age_asm < 18, ])
  print(temp)
  dat <- merge(as_tibble(summary(temp)$coefficients), as_tibble(summary(temp)$conf.int)) %>%
    select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
    mutate(HR = round(HR, 2),
           "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
           p = p) %>% 
    select(HR, "95% CI", p)
  ls_cox_brv[[col]] <- dat
}
df_cox_brv <- bind_rows(ls_cox_brv)
rownames(df_cox_brv) <- cols_cox_brv
df_cox_brv$p <- ifelse(df_cox_brv$p < 0.001, "<0.001", round(df_cox_brv$p, 3))


cox_brv_multi <- coxph(as.formula(paste0("Surv(persontime_first, discon_first) ~ ", paste(cols_cox_brv, collapse = " + "))), data = df_brv[df_brv$age_asm < 18, ])

df_cox_brv_multi <- merge(as_tibble(summary(cox_brv_multi)$coefficients), as_tibble(summary(cox_brv_multi)$conf.int), by = "row.names") %>%
  select(HR = "exp(coef).x", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>%
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2))) %>%
  select("HR multi" = HR, "95% CI multi" = "95% CI", "p multi" = p)
rownames(df_cox_brv_multi) <- cols_cox_brv

cox_table_brv <- merge(df_cox_brv, df_cox_brv_multi, by = "row.names", all = TRUE, sort = FALSE)

cox_table_brv$"p multi" <- ifelse(cox_table_brv$"p multi" < 0.001, "<0.001", round(cox_table_brv$"p multi", 3))

cox_table_brv$HR <- gsub(",", ".", cox_table_brv$HR)
cox_table_brv$"HR multi" <- gsub(",", ".", cox_table_brv$"HR multi")


ls_cox_lcm <- as.list(rep(NA, length(cols_cox_n)))
names(ls_cox_lcm) <- cols_cox_n
for (col in cols_cox_n) {
  temp <- coxph(as.formula(paste0("Surv(persontime_first, discon_first) ~ ", paste(col, collapse = " + "))), data = df_lcm[df_lcm$age_asm < 18, ])
  print(temp)
  dat <- merge(as_tibble(summary(temp)$coefficients), as_tibble(summary(temp)$conf.int)) %>%
    select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
    mutate(HR = round(HR, 2),
           "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
           p = p) %>% 
    select(HR, "95% CI", p)
  ls_cox_lcm[[col]] <- dat
}
df_cox_lcm <- bind_rows(ls_cox_lcm)
rownames(df_cox_lcm) <- cols_cox_n
df_cox_lcm$p <- ifelse(df_cox_lcm$p < 0.001, "<0.001", round(df_cox_lcm$p, 3))


cox_lcm_multi <- coxph(as.formula(paste0("Surv(persontime_first, discon_first) ~ ", paste(cols_cox_multi_n, collapse = " + "))), data = df_lcm[df_lcm$age_asm < 18, ])

df_cox_lcm_multi <- merge(as_tibble(summary(cox_lcm_multi)$coefficients), as_tibble(summary(cox_lcm_multi)$conf.int), by = "row.names") %>%
  select(HR = "exp(coef).x", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>%
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2))) %>%
  select("HR multi" = HR, "95% CI multi" = "95% CI", "p multi" = p)
rownames(df_cox_lcm_multi) <- cols_cox_n

cox_table_lcm <- merge(df_cox_lcm, df_cox_lcm_multi, by = "row.names", all = TRUE, sort = FALSE)

cox_table_lcm$"p multi" <- ifelse(cox_table_lcm$"p multi" < 0.001, "<0.001", round(cox_table_lcm$"p multi", 3))

cox_table_lcm$HR <- gsub(",", ".", cox_table_lcm$HR)
cox_table_lcm$"HR multi" <- gsub(",", ".", cox_table_lcm$"HR multi")


ls_cox_pmp <- as.list(rep(NA, length(cols_cox_n)))
names(ls_cox_pmp) <- cols_cox_n
for (col in cols_cox_n) {
  temp <- coxph(as.formula(paste0("Surv(persontime_first, discon_first) ~ ", paste(col, collapse = " + "))), data = df_pmp[df_pmp$age_asm < 18, ])
  dat <- merge(as_tibble(summary(temp)$coefficients), as_tibble(summary(temp)$conf.int)) %>%
    select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
    mutate(HR = round(HR, 2),
           "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
           p = p) %>% 
    select(HR, "95% CI", p)
  ls_cox_pmp[[col]] <- dat
}
df_cox_pmp <- bind_rows(ls_cox_pmp)
rownames(df_cox_pmp) <- cols_cox_n
df_cox_pmp$p <- ifelse(df_cox_pmp$p < 0.001, "<0.001", round(df_cox_pmp$p, 3))


cox_pmp_multi <- coxph(as.formula(paste0("Surv(persontime_first, discon_first) ~ ", paste(cols_cox_multi_n, collapse = " + "))), data = df_pmp[df_pmp$age_asm < 18, ])

df_cox_pmp_multi <- merge(as_tibble(summary(cox_pmp_multi)$coefficients), as_tibble(summary(cox_pmp_multi)$conf.int), by = "row.names") %>%
  select(HR = "exp(coef).x", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>%
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2))) %>%
  select("HR multi" = HR, "95% CI multi" = "95% CI", "p multi" = p)
rownames(df_cox_pmp_multi) <- cols_cox_n

cox_table_pmp <- merge(df_cox_pmp, df_cox_pmp_multi, by = "row.names", all = TRUE, sort = FALSE)

cox_table_pmp$"p multi" <- ifelse(cox_table_pmp$"p multi" < 0.001, "<0.001", round(cox_table_pmp$"p multi", 3))

cox_table_pmp$HR <- gsub(",", ".", cox_table_pmp$HR)
cox_table_pmp$"HR multi" <- gsub(",", ".", cox_table_pmp$"HR multi")

ls_cox_first_use_res <- list("BRV" = cox_table_brv,
                             "LCM" = cox_table_lcm,
                             "PMP" = cox_table_pmp)

coxph(Surv(persontime_first, discon_first) ~ tsc, data = df_pmp[df_pmp$age_asm < 18, ])

cols_cox_n <- c("age_epil", "sex", "asm_nr", "brain_infection", "brain_tumor", "inborn", "intel_dev", "neuro_malformation", "status_ep", "tsc")

coxph(Surv(persontime_first, discon_first) ~ sex, data = df_pmp[df_pmp$age_asm < 18, ])
coxph(Surv(persontime_first, discon_first) ~ age_epil, data = df_pmp[df_pmp$age_asm < 18, ])
coxph(Surv(persontime_first, discon_first) ~ asm_nr, data = df_pmp[df_pmp$age_asm < 18, ])
coxph(Surv(persontime_first, discon_first) ~ brain_infection, data = df_pmp[df_pmp$age_asm < 18, ])
coxph(Surv(persontime_first, discon_first) ~ brain_tumor, data = df_pmp[df_pmp$age_asm < 18, ])
coxph(Surv(persontime_first, discon_first) ~ inborn, data = df_pmp[df_pmp$age_asm < 18, ])
coxph(Surv(persontime_first, discon_first) ~ intel_dev, data = df_pmp[df_pmp$age_asm < 18, ])
coxph(Surv(persontime_first, discon_first) ~ neuro_malformation, data = df_pmp[df_pmp$age_asm < 18, ])
coxph(Surv(persontime_first, discon_first) ~ status_ep, data = df_pmp[df_pmp$age_asm < 18, ])


#Proportional hazards assumption testing

cox.zph(cox_pmp_multi)
cox.zph(cox_lcm_multi)
cox.zph(cox_brv_multi)

nrow(df_brv[df_brv$age_asm < 18, ])
length(unique(df_brv$LopNr[df_brv$age_asm < 18]))
nrow(df_lcm[df_lcm$age_asm < 18, ])
length(unique(df_lcm$LopNr[df_lcm$age_asm < 18]))
nrow(df_pmp[df_pmp$age_asm < 18, ])
length(unique(df_pmp$LopNr[df_pmp$age_asm < 18]))


cox.zph(coxph(Surv(persontime_first, discon_first) ~ sex, data = df_brv))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ sex, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ sex, data = df_pmp))
#
cox.zph(coxph(Surv(persontime_first, discon_first) ~ age_epil, data = df_brv))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ age_epil, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ age_epil, data = df_pmp))
#
cox.zph(coxph(Surv(persontime_first, discon_first) ~ asm_nr, data = df_brv))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ asm_nr, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ asm_nr, data = df_pmp))

cox.zph(coxph(Surv(persontime_first, discon_first) ~ brain_infection, data = df_brv))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ brain_infection, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ brain_infection, data = df_pmp))

cox.zph(coxph(Surv(persontime_first, discon_first) ~ brain_tumor, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ brain_tumor, data = df_pmp))

cox.zph(coxph(Surv(persontime_first, discon_first) ~ status_ep, data = df_brv))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ status_ep, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ status_ep, data = df_pmp))

cox.zph(coxph(Surv(persontime_first, discon_first) ~ inborn, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ inborn, data = df_pmp))
#
cox.zph(coxph(Surv(persontime_first, discon_first) ~ intel_dev, data = df_brv)) 
cox.zph(coxph(Surv(persontime_first, discon_first) ~ intel_dev, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ intel_dev, data = df_pmp))
#
cox.zph(coxph(Surv(persontime_first, discon_first) ~ tsc, data = df_brv))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ tsc, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ tsc, data = df_pmp))

cox.zph(coxph(Surv(persontime_first, discon_first) ~ neuro_malformation, data = df_brv))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ neuro_malformation, data = df_lcm))
cox.zph(coxph(Surv(persontime_first, discon_first) ~ neuro_malformation, data = df_pmp))


brv_lopnr <- df_nth_asm %>% filter(asm == "Brivaracetam") %>% pull(LopNr)
lcm_lopnr <- df_nth_asm %>% filter(asm == "Lacosamide") %>% pull(LopNr)
per_lopnr <- df_nth_asm %>% filter(asm == "Perampanel") %>% pull(LopNr)


df_brv_lev <- df_nth_asm %>% 
  filter(asm %in% c("Brivaracetam", "Levetiracetam")) %>% 
  filter(asm == "Brivaracetam" | !LopNr %in% brv_lopnr) %>% 
  mutate(asm_nr = if_else(is.na(lev_nr), brv_nr, lev_nr)) %>% 
  arrange(asm)

df_lcm_lev <- df_nth_asm %>% 
  filter(asm %in% c("Lacosamide", "Levetiracetam")) %>% 
  filter(asm == "Lacosamide" | !LopNr %in% lcm_lopnr) %>% 
  mutate(asm_nr = if_else(is.na(lev_nr), lcm_nr, lev_nr)) %>% 
  arrange(asm)

df_per_lev <- df_nth_asm %>% 
  filter(asm %in% c("Perampanel", "Levetiracetam")) %>% 
  filter(asm == "Perampanel" | !LopNr %in% per_lopnr) %>% 
  mutate(asm_nr = if_else(is.na(lev_nr), pmp_nr, lev_nr)) %>% 
  arrange(asm)

df_brv_ltg <- df_nth_asm %>% 
  filter(asm %in% c("Brivaracetam", "Lamotrigine")) %>% 
  filter(asm == "Brivaracetam" | !LopNr %in% brv_lopnr) %>% 
  mutate(asm_nr = if_else(is.na(ltg_nr), brv_nr, ltg_nr)) %>% 
  arrange(asm)

df_lcm_ltg <- df_nth_asm %>% 
  filter(asm %in% c("Lacosamide", "Lamotrigine")) %>% 
  filter(asm == "Lacosamide" | !LopNr %in% lcm_lopnr) %>% 
  mutate(asm_nr = if_else(is.na(ltg_nr), lcm_nr, ltg_nr)) %>% 
  arrange(asm)

df_per_ltg <- df_nth_asm %>% 
  filter(asm %in% c("Perampanel", "Lamotrigine")) %>% 
  filter(asm == "Perampanel" | !LopNr %in% per_lopnr) %>% 
  mutate(asm_nr = if_else(is.na(ltg_nr), pmp_nr, ltg_nr)) %>% 
  arrange(asm)



brv_match <- matchit(relevel(asm, ref = "Levetiracetam") ~ age_epil,
                     data = droplevels(df_brv_lev),
                     method = "optimal",
                     ratio = 1,
                     distance = "glm",
                     antiexact = ~ asm,
                     exact = ~ asm_nr,
                     replace = FALSE,
                     discard = "control")

brv_match_ltg <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil,
                     data = droplevels(df_brv_ltg),
                     method = "nearest",
                     ratio = 1,
                     distance = "glm",
                     antiexact = ~ asm,
                     exact = ~ asm_nr,
                     replace = FALSE,
                     discard = "control")


plot(brv_match, type = "density", interactive = FALSE)

brv_match_df <- match.data(brv_match)
brv_match_ltg_df <- match.data(brv_match_ltg)

summary(brv_match)
summary(brv_match_ltg)

cox_match_brv <- coxph(Surv(persontime_first, discon_first) ~  relevel(asm, ref = "Levetiracetam") + strata(asm_nr), data = droplevels(brv_match_df))
cox.zph(cox_match_brv)

cox_match_brv_table <- merge(as_tibble(summary(cox_match_brv)$coefficients), as_tibble(summary(cox_match_brv)$conf.int)) %>%
  select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
         p = p) %>% 
  select(HR, "95% CI", p)
rownames(cox_match_brv_table) <- "Brivaracetam"
cox_match_brv_table$p <- ifelse(cox_match_brv_table$p < 0.001, "<0.001", round(cox_match_brv_table$p, 3))

cox_match_brv_ltg <- coxph(Surv(persontime_first, discon_first) ~  relevel(asm, ref = "Lamotrigine") + strata(asm_nr), data = droplevels(brv_match_ltg_df))
cox.zph(cox_match_brv_ltg)

cox_match_brv_ltg_table <- merge(as_tibble(summary(cox_match_brv_ltg)$coefficients), as_tibble(summary(cox_match_brv_ltg)$conf.int)) %>%
  select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
         p = p) %>% 
  select(HR, "95% CI", p)
rownames(cox_match_brv_ltg_table) <- "Brivaracetam"
cox_match_brv_ltg_table$p <- ifelse(cox_match_brv_ltg_table$p < 0.001, "<0.001", round(cox_match_brv_ltg_table$p, 3))

lcm_match <- matchit(relevel(asm, ref = "Levetiracetam") ~ age_epil,
                     data = droplevels(df_lcm_lev),
                     method = "optimal",
                     ratio = 1,
                     distance = "glm",
                     antiexact = ~ asm,
                     exact = ~ asm_nr,
                     replace = FALSE,
                     discard = "control")

lcm_match_ltg <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil,
                     data = droplevels(df_lcm_ltg),
                     method = "nearest",
                     ratio = 1,
                     distance = "glm",
                     antiexact = ~ asm,
                     exact = ~ asm_nr,
                     replace = FALSE,
                     discard = "control")

plot(lcm_match, type = "density", interactive = FALSE)

lcm_match_df <- match.data(lcm_match)
lcm_match_ltg_df <- match.data(lcm_match_ltg)

summary(lcm_match)
summary(lcm_match_ltg)

cox_match_lcm <- coxph(Surv(persontime_first, discon_first) ~  relevel(asm, ref = "Levetiracetam") + strata(asm_nr), data = droplevels(lcm_match_df))
cox.zph(cox_match_lcm)

cox_match_lcm_table <- merge(as_tibble(summary(cox_match_lcm)$coefficients), as_tibble(summary(cox_match_lcm)$conf.int)) %>%
  select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
         p = p) %>% 
  select(HR, "95% CI", p)
rownames(cox_match_lcm_table) <- "Lacosamide"
cox_match_lcm_table$p <- ifelse(cox_match_lcm_table$p < 0.001, "<0.001", round(cox_match_lcm_table$p, 3))

cox_match_lcm_ltg <- coxph(Surv(persontime_first, discon_first) ~  relevel(asm, ref = "Lamotrigine") + strata(asm_nr), data = droplevels(lcm_match_ltg_df))
cox.zph(cox_match_lcm_ltg)

cox_match_lcm_ltg_table <- merge(as_tibble(summary(cox_match_lcm_ltg)$coefficients), as_tibble(summary(cox_match_lcm_ltg)$conf.int)) %>%
  select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
         p = p) %>% 
  select(HR, "95% CI", p)
rownames(cox_match_lcm_ltg_table) <- "Lacosamide"
cox_match_lcm_ltg_table$p <- ifelse(cox_match_lcm_ltg_table$p < 0.001, "<0.001", round(cox_match_lcm_ltg_table$p, 3))



per_match <- matchit(relevel(asm, ref = "Levetiracetam") ~ age_epil,
                     data = droplevels(df_per_lev),
                     method = "optimal",
                     ratio = 1,
                     distance = "glm",
                     antiexact = ~ asm,
                     exact = ~ asm_nr,
                     replace = FALSE,
                     discard = "control")

per_match_ltg <- matchit(relevel(asm, ref = "Lamotrigine") ~ age_epil,
                     data = droplevels(df_per_ltg),
                     method = "nearest",
                     ratio = 1,
                     distance = "glm",
                     antiexact = ~ asm,
                     exact = ~ asm_nr,
                     replace = FALSE,
                     discard = "control")

plot(per_match, type = "density", interactive = FALSE, color = asm_colors)

per_match_df <- match.data(per_match)
per_match_ltg_df <- match.data(per_match_ltg)

summary(per_match)
summary(per_match_ltg)

match_details = list("BRV unmatched" = as.data.frame(summary(brv_match_ltg)$sum.all),
                     "BRV matched" = as.data.frame(summary(brv_match_ltg)$sum.matched),
                     "BRV numbers" = as.data.frame(summary(brv_match_ltg)$nn),
                     "LCM unmatched" = as.data.frame(summary(lcm_match_ltg)$sum.all),
                     "LCM matched" = as.data.frame(summary(lcm_match_ltg)$sum.matched),
                     "LCM numbers" = as.data.frame(summary(lcm_match_ltg)$nn),
                     "PER unmatched" = as.data.frame(summary(per_match_ltg)$sum.all),
                     "PER matched" = as.data.frame(summary(per_match_ltg)$sum.matched),
                     "PER numbers" = as.data.frame(summary(per_match_ltg)$nn))


cox_match_per <- coxph(Surv(persontime_first, discon_first) ~  relevel(asm, ref = "Levetiracetam") + strata(asm_nr), data = droplevels(per_match_df))
cox.zph(cox_match_per)

cox_match_per_table <- merge(as_tibble(summary(cox_match_per)$coefficients), as_tibble(summary(cox_match_per)$conf.int)) %>%
  select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
         p = p) %>% 
  select(HR, "95% CI", p)
rownames(cox_match_per_table) <- "Perampanel"
cox_match_per_table$p <- ifelse(cox_match_per_table$p < 0.001, "<0.001", round(cox_match_per_table$p, 3))

cox_match_per_ltg <- coxph(Surv(persontime_first, discon_first) ~  relevel(asm, ref = "Lamotrigine") + strata(asm_nr), data = droplevels(per_match_ltg_df))
cox.zph(cox_match_per_ltg)

cox_match_per_ltg_table <- merge(as_tibble(summary(cox_match_per_ltg)$coefficients), as_tibble(summary(cox_match_per_ltg)$conf.int)) %>%
  select(HR = "exp(coef)", lower = "lower .95", upper = "upper .95", p = "Pr(>|z|)") %>% 
  mutate(HR = round(HR, 2),
         "95% CI" = paste0(round(lower, 2), " - ", round(upper, 2)),
         p = p) %>% 
  select(HR, "95% CI", p)
rownames(cox_match_per_ltg_table) <- "Perampanel"
cox_match_per_ltg_table$p <- ifelse(cox_match_per_ltg_table$p < 0.001, "<0.001", round(cox_match_per_ltg_table$p, 3))

cox_matched_lev <- list("BRV" = cox_match_brv_table,
                    "LCM" = cox_match_lcm_table,
                    "PER" = cox_match_per_table)

cox_matched_ltg <- list("BRV" = cox_match_brv_ltg_table,
                    "LCM" = cox_match_lcm_ltg_table,
                    "PER" = cox_match_per_ltg_table)

# Creating forrest plot for matched cos regression analyses.
forest_df <- data.frame("mean" = as.numeric(c(cox_matched$BRV$HR,
                                              cox_matched$LCM$HR,
                                              cox_matched$PER$HR)),
                         "lower" = as.numeric(c(substr(cox_matched$BRV$`95% CI`, 1, 4),
                                              substr(cox_matched$LCM$`95% CI`, 1, 4),
                                              substr(cox_matched$PER$`95% CI`, 1, 4))),
                         "upper" = as.numeric(c(substr(cox_matched$BRV$`95% CI`, 8, 11),
                                                substr(cox_matched$LCM$`95% CI`, 8, 11),
                                                paste0(substr(cox_matched$PER$`95% CI`, 7, 10), "0"))),
                         "p" = c(cox_matched$BRV$p,
                                 cox_matched$LCM$p,
                                 cox_matched$PER$p),
                         "ASM" = c("Brivaracetam", "Lacosamide", "Perampanel"))


forest_plot <- forest_df %>% 
  ggplot()+
  geom_point(aes(x = mean, y = ASM, color = ASM), size = 5, shape = 124)+
  geom_segment(aes(y = ASM, x = lower, xend = upper, color = ASM), size = 2)+
  geom_vline(xintercept = 1, linetype = "dashed")+
  scale_color_manual(values = asm_colors)+
  theme(panel.background = element_blank(),
        axis.line = element_line(),
        legend.position = "none",
        plot.title = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.title = element_text(face = "bold"))+
  labs(x = "Hazard ratio",
       y = "")
  

forest_df_ltg <- data.frame("mean" = as.numeric(c(cox_matched_ltg$BRV$HR,
                                                  cox_matched_ltg$LCM$HR,
                                                  cox_matched_ltg$PER$HR)),
                            "lower" = as.numeric(c(substr(cox_matched_ltg$BRV$`95% CI`, 1, 4),
                                               substr(cox_matched_ltg$LCM$`95% CI`, 1, 4),
                                               substr(cox_matched_ltg$PER$`95% CI`, 1, 4))),
                            "upper" = as.numeric(c(substr(cox_matched_ltg$BRV$`95% CI`, 8, 11),
                                               substr(cox_matched_ltg$LCM$`95% CI`, 8, 11),
                                               paste0(substr(cox_matched_ltg$PER$`95% CI`, 7, 10), "0"))),
                            "p" = c(cox_matched_ltg$BRV$p,
                                cox_matched_ltg$LCM$p,
                                cox_matched_ltg$PER$p),
                            "ASM" = c("Brivaracetam", "Lacosamide", "Perampanel"))


forest_plot_ltg <- forest_df_ltg %>% 
  ggplot()+
  geom_point(aes(x = mean, y = ASM, color = ASM), size = 5, shape = 124)+
  geom_segment(aes(y = ASM, x = lower, xend = upper, color = ASM), linewidth = 2)+
  geom_vline(xintercept = 1, linetype = "dashed")+
  scale_color_manual(values = asm_colors)+
  theme(panel.background = element_blank(),
        axis.line = element_line(),
        legend.position = "none",
        plot.title = element_text(face = "bold", size = 9),
        axis.text = element_text(face = "bold", size = 8),
        axis.ticks.y = element_blank(),
        axis.title = element_text(face = "bold", size = 8))+
  labs(x = "Hazard ratio",
       y = "ASM",
       title = "A Hazard ratios for discontinuing newer ASMs compared to lamotrigine users \n matched for age at epilepsy onset and equal number of previous ASMs")


match_tema <- theme(legend.title = element_blank(),
                    legend.text = element_text(face = "bold", size = 7),
                    legend.key.size = unit(6, "pt"),
                    legend.key = element_rect(color = "transparent", linewidth = 0.08),
                    plot.title = element_text(face = "bold", size = 9),
                    plot.background = element_blank(),
                    panel.background = element_blank(),
                    legend.position = c(0.75, 0.8),
                    legend.background = element_blank(),
                    axis.text = element_text(face = "bold", size = 8),
                    axis.title = element_text(face = "bold", size = 8))

per_match_plot <- per_match_ltg_df %>% 
  ggplot()+
  geom_density(aes(x = age_epil, fill = relevel(atc, ref = "Lamotrigine")))+
  geom_density(data = per_match_ltg_df[per_match_ltg_df$asm == "Lamotrigine", ], aes(x = age_epil), linewidth = 1.5, show.legend = FALSE)+
  scale_fill_manual(values = asm_colors)+
  scale_y_continuous(expand = c(0,0.001))+
  scale_x_continuous(expand = c(0,0))+
  match_tema+
  labs(x = "Age epilepsy onset",
       y = "")

lcm_match_plot <- lcm_match_ltg_df %>% 
  ggplot()+
  geom_density(aes(x = age_epil, fill = relevel(atc, ref = "Lamotrigine")))+
  geom_density(data = lcm_match_ltg_df[lcm_match_ltg_df$asm == "Lamotrigine", ], aes(x = age_epil), linewidth = 1.5, show.legend = FALSE)+
  scale_fill_manual(values = asm_colors)+
  scale_y_continuous(expand = c(0,0.001))+
  scale_x_continuous(expand = c(0,0))+
  match_tema+
  labs(x = "Age epilepsy onset",
       y = "")

brv_match_plot <- brv_match_ltg_df %>% 
  ggplot()+
  geom_density(aes(x = age_epil, fill = relevel(atc, ref = "Lamotrigine")))+
  geom_density(data = brv_match_ltg_df[brv_match_ltg_df$asm == "Lamotrigine", ], aes(x = age_epil), linewidth = 1.5, show.legend = FALSE)+
  scale_fill_manual(values = asm_colors)+
  scale_y_continuous(expand = c(0,0.001))+
  scale_x_continuous(expand = c(0,0))+
  match_tema+
  labs(x = "Age epilepsy onset",
       y = "Density",
       title = "B Density plots showing age at epilepsy onset for users of newer ASMs and \n their matched lamotrigine users")

brv_match_plot + lcm_match_plot + per_match_plot + plot_layout(ncol = 3)

design_fig3 <- "DDDDDD
                AABBCC"

brv_match_plot + lcm_match_plot + per_match_plot + forest_plot_ltg + plot_layout(design = design_fig3, heights = c(0.3, 1))
