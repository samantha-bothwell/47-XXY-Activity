#########################################
# LTE Wearables Raw Activity
#
# PI : Samantha Bothwell
#      Karli Swenson and Shanlee Davis
#
# Analyst : Samantha Bothwell
#
# Date Modified : March 24th, 2026
#########################################

rm(list = ls())

## Libraries 
library(readr)
library(ggplot2)
library(scales)
library(dplyr)
library(tidyr)
library(mgcv)
library(purrr)
library(ggpubr)
library(refund.shiny)
library(refund)


## Load data 
sumdata_day <- read_csv(here::here("data-clean", "Nonaggregated1min_cleaned.csv"))
sumdata_1min <- read_csv(here::here("data-clean", "Aggregated1min_cleaned.csv"))
redcap <- read_csv(here::here("data-raw", "LTE_FullDATA_03172026.csv"))

# Put data in wide format for fpca
wide_dat <- sumdata_day %>% 
  mutate(log_met_minute = log(met_minute)) %>% 
  dplyr::select(ID, date, index, log_met_minute) %>% 
  pivot_wider(names_from = index, values_from = log_met_minute)

# Fit fpca
library(refund)
fit.fpca <- fpca.face(as.matrix(wide_dat[,-c(1,2)])) #### can handle missing data

# plot output
library(refund.shiny)
plot_shiny(fit.fpca)




sumdata_day <- sumdata_day %>% 
  mutate(dayofweek = weekdays(date), 
         month = months(date),
         weekday = case_when(dayofweek %in% c("Saturday", "Sunday") ~ "Weekend", 
                             .default = "Weekday"),
         school = ifelse(month %in% c("June", "July", "August"), "Summer", "School-Year"), 
         struc = ifelse(weekday == "Weekday" & school == "School-Year", "Structured", "Unstructured"))

## Smooth individual data 
smooth_data <- sumdata_day %>%
  group_by(ID, date) %>%
  nest() %>%
  mutate(fit = map(data, ~ {gam(met_minute ~ s(index, bs = "cs", k = 30), data = ., method = "REML")}),
         preds = map2(data, fit, ~ {tibble(index = .$index,
                                           yhat = pmax(predict(.y, newdata = .x), 1.25))})) %>%
  select(ID, date, preds) %>%
  unnest(preds)
sumdata_day$yhat <- smooth_data$yhat


group_avg <- sumdata_day %>%
  group_by(group, index, struc) %>%
  summarise(
    met_mean = mean(met_minute, na.rm = TRUE),
    .groups = "drop"
  )


overall_smooth <- group_avg %>%
  group_by(group, struc) %>%
  group_modify(~ {
    fit <- gam(log(met_mean) ~ s(index, bs = "cs", k = 30),
               data = ., method = "REML")
    tibble(index = .x$index,
           yhat = exp(predict(fit, newdata = .x)))
    }) %>%
  ungroup()


### Multiple Days Within Individual 
mets_plt <- ggplot(sumdata_day, aes(x = index, group = paste0(ID, date), color = group)) + 
  geom_line(aes(y = yhat), alpha = 0.1, size = 0.8) + 
  theme_bw() + 
  geom_smooth(data = overall_smooth, aes(x = index, y = yhat, group = group), size = 2) + 
  scale_x_continuous(breaks = c(0, 182, 362, 542, 722, 902, 1082, 1262, 1442), 
                     labels = c("12 am", "3 am", "6 am", "9 am", "Noon", "3 pm", "6 pm", 
                                "9 pm", "12 am")) + 
  xlab("") + 
  ylab("METS per Minute") + 
  labs(color = "") + 
  theme(text = element_text(size = 20), 
        axis.text.x = element_text(size = 18),
        legend.position = "bottom") + 
  scale_color_manual(values = c("#369dd9", "#6D6D6D")) + 
  facet_wrap(~ struc, ncol = 2) +
  # Show levels of activity
  geom_hline(yintercept = 1.5, linetype = "dashed", color = "gray40", size = 0.6) +
  geom_hline(yintercept = 3.0, linetype = "dashed", color = "gray40", size = 0.6) + 
  annotate("text", x = 20, y = 1.1, label = "Sedentary Activity", hjust = 0, size = 6) + 
  annotate("text", x = 20, y = 2.25, label = "Light Activity", hjust = 0, size = 6) + 
  annotate("text", x = 20, y = 4, label = "Moderate-to-Vigorous Activity", hjust = 0, size = 6)
mets_plt

ggsave(filename = here::here("outputs", "raw_mets_nonlogged.png"), plot = mets_plt, width = 14, height = 6, units = "in")



one_record <- sumdata_day %>% 
  filter(ID == 563) %>% 
  filter(date == as.Date("2024-02-17"))

ggplot(one_record, aes(x = index)) + 
  geom_point(aes(y = met_minute), size = 1.5) + 
  #geom_smooth(aes(y = yhat), method = "lm", size = 2, color = "#369dd9") + 
  geom_path(aes(y = yhat), size = 2, color = "#369dd9") + 
  theme_bw() + 
  scale_x_continuous(breaks = c(0, 182, 362, 542, 722, 902, 1082, 1262, 1442), 
                     labels = c("12 am", "3 am", "6 am", "9 am", "Noon", "3 pm", "6 pm", 
                                "9 pm", "12 am")) + 
  xlab("") + 
  ylab("METS per Minute") + 
  theme(text = element_text(size = 20), 
        axis.text.x = element_text(size = 18),
        legend.position = "bottom")


### Summarize Avg Daily METs 
avg_mets <- sumdata_day %>% 
  group_by(date, ID, group) %>% 
  summarise(mean_mets = mean(met_minute, na.rm = T)) %>% 
  ungroup() %>% group_by(ID, group) %>% 
  summarise(mean_mets = mean(mean_mets, na.rm = T))

avg_mets_plt <- ggplot(avg_mets, aes(x = group, y = mean_mets, fill = group)) + 
  geom_boxplot(alpha = 0.8) + 
  theme_bw(base_size = 20) + 
  theme(legend.position = "none") + 
  xlab("") + 
  ylab("Average Daily METS") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  stat_compare_means(method = "t.test", label = "p.format", label.x = 1.4, size = 6)


ggsave(filename = here::here("outputs", "raw_avg_mets.png"), plot = avg_mets_plt, width = 8, height = 6, units = "in")






### Self Reported Activity
sr_activity <- redcap %>% 
  # pull variables of interest
  dplyr::select(pid, rx_activitylevel, group) %>% 
  # fill activity level and group
  fill(rx_activitylevel, .direction = "downup") %>% 
  fill(group, .direction = "downup") %>% 
  # categorize activity level 
  mutate(rx_activitylevel = factor(rx_activitylevel, levels = c(1:5), 
                                   labels = c("Sedentary", "Lightly Active", "Moderately Active", 
                                              "Very Active", "Extremely Active")), 
         rx_activitylevel = ordered(rx_activitylevel, 
                                    levels = c("Extremely Active", "Very Active", "Moderately Active", 
                                               "Lightly Active", "Sedentary")),
         group = factor(group, levels = c(1, 0), labels = c("KS Case", "Non-KS Control"))) %>% 
  # Keep one record per person 
  group_by(pid) %>% slice(1)

sr_activity_sum <- sr_activity %>% 
  group_by(group, rx_activitylevel) %>% summarise(N = n()) %>% ungroup() %>% 
  group_by(group) %>% 
  mutate(percent = (N/sum(N))*100, 
         label = paste0(N, " (", round(percent, 1), "%)")) %>% 
  ungroup()


sr_plot <- ggplot(sr_activity_sum, aes(x = percent, y = group, fill = rx_activitylevel)) + 
  geom_bar(stat = "identity", position = "stack") + 
  geom_text(aes(label = label), position = position_stack(vjust = 0.5), size = 6) +
  scale_fill_manual(values = c("#d6020a", "#fa555b", "#fa8e92", "#fabec0")) + 
  theme_bw(base_size = 20) + 
  theme(legend.position = "bottom") + 
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(x = "Percent", y = "", 
       fill = "Self-Reported Activity Level") 

ggsave(filename = here::here("outputs", "sr_activity.png"), plot = sr_plot, width = 15, height = 7, units = "in")



### Self-Report vs Actual
avg_mets$sr_act <- sr_activity$rx_activitylevel[match(avg_mets$ID, sr_activity$pid)]
avg_mets$sr_act <- ordered(avg_mets$sr_act, 
                           levels = c("Sedentary", "Lightly Active", "Moderately Active", 
                                      "Very Active", "Extremely Active"))

ggplot(avg_mets %>% filter(!is.na(sr_act)), aes(x = sr_act, y = mean_mets, fill = sr_act)) + 
  geom_boxplot() + 
  scale_fill_manual(values = c("#fabec0", "#fa8e92", "#fa555b", "#d6020a")) + 
  theme_bw(base_size = 20) + 
  theme(legend.position = "none") + 
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(x = "Self-Reported Activity", y = "Average Daily METS") + 
  facet_wrap(~group, ncol = 1)


# within facet p-values
pvals <- avg_mets %>%
  filter(!is.na(sr_act)) %>%
  # keep only facets with both groups
  group_by(sr_act) %>%
  filter(n_distinct(group) == 2) %>%  
  # filter out very active as well
  filter(sr_act != "Very Active") %>% 
  summarise(p = t.test(mean_mets ~ group)$p.value) %>%
  mutate(label = paste0("p = ", round(p, 3)))




sr_vs_actual <- ggplot(avg_mets %>% 
                         filter(!is.na(sr_act)), aes(x = group, y = mean_mets, fill = group)) + 
  geom_boxplot() + 
  geom_jitter(fill = "white", pch = 21, width = 0.15, height = 0, size = 3) + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  theme_bw(base_size = 20) + 
  theme(legend.position = "none") + 
  labs(x = "", y = "Average Daily METS") + 
  facet_wrap(~sr_act, ncol = 4) + 
  geom_text(data = pvals,
            aes(x = 1.5, y = max(avg_mets$mean_mets, na.rm = TRUE) * 1.05, label = label),
            inherit.aes = FALSE, size = 6)

ggsave(filename = here::here("outputs", "sr_vs_actual_activity.png"), plot = sr_vs_actual, width = 14, height = 6, units = "in")

