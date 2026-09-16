#########################################
# LTE Wearables Raw Sleep
#
# PI : Samantha Bothwell
#      Karli Swenson and Shanlee Davis
#
# Analyst : Samantha Bothwell
#
# Date Modified : April 7th, 2026
#########################################

rm(list = ls())

## Libraries 
library(readr)
library(ggplot2)
library(dplyr)
library(tidyr)
library(gridExtra)
library(broom)
library(lme4)
library(lmerTest)


## Load data 
dems_sleep <- read_csv(here::here("data-clean", "identifiable", "Sleep.csv")) %>% 
  filter(redcap_event_name == "visit_1_arm_1")
sumdata_day <- read_csv(here::here("data-clean", "Nonaggregated1min_cleaned.csv"))
sumdata_sleep <- read_csv(here::here("data-clean", "NonAggregated1minSleep_cleaned.csv"))


#####
## Plot sleep time variables
#####
## Bed Time
bt_pval <- t.test(bedtime_hours ~ group, data = dems_sleep)$p.value
bt_pval <- ifelse(bt_pval < 0.001, "p < 0.001", paste0("p = ", round(bt_pval, 3)))

bt_plot <- ggplot(dems_sleep, aes(x = group, y = bedtime_hours, fill = group)) + 
  geom_boxplot() + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  xlab("") + ylab("Bed Time") + 
  scale_y_continuous(breaks = seq(21, 26, by = 1), 
                     labels = c("9:00pm", "10:00pm", "11:00pm", "Midnight", "1:00am", "2:00am")) + 
  annotate("text", x = 1.5, y = max(dems_sleep$bedtime_hours, na.rm = TRUE), label = bt_pval,
           size = 5)

## Wake Time
wt_pval <- t.test(getup_hours ~ group, data = dems_sleep)$p.value
wt_pval <- ifelse(wt_pval < 0.001, "p < 0.001", paste0("p = ", round(wt_pval, 3)))

wt_plot <- ggplot(dems_sleep, aes(x = group, y = getup_hours, fill = group)) + 
  geom_boxplot() + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  xlab("") + ylab("Wake Time") + 
  scale_y_continuous(breaks = seq(6, 12, by = 1), 
                     labels = c("6:00am", "7:00am", "8:00am", "9:00am", "10:00am", "11:00am", "Noon")) + 
  annotate("text", x = 1.5, y = max(dems_sleep$getup_hours, na.rm = TRUE), label = wt_pval,
           size = 5)

## Sleep time
st_pval <- t.test(sleeptime_hours ~ group, data = dems_sleep)$p.value
st_pval <- ifelse(st_pval < 0.001, "p < 0.001", paste0("p = ", round(st_pval, 3)))

st_plot <- ggplot(dems_sleep, aes(x = group, y = sleeptime_hours, fill = group)) + 
  geom_boxplot() + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  xlab("") + ylab("Total Sleep Time (Hours)") + 
  scale_y_continuous(breaks = seq(5, 10, by = 1)) + 
  annotate("text", x = 1.5, y = max(dems_sleep$sleeptime_hours, na.rm = TRUE), label = st_pval,
           size = 5)


## Time in Bed
tib_pval <- t.test(timeinbed_hours ~ group, data = dems_sleep)$p.value
tib_pval <- ifelse(tib_pval < 0.001, "p < 0.001", paste0("p = ", round(tib_pval, 3)))

tib_plot <- ggplot(dems_sleep, aes(x = group, y = timeinbed_hours, fill = group)) + 
  geom_boxplot() + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  xlab("") + ylab("Time in Bed (Hours)") + ylim(6, 11.5) + 
  scale_y_continuous(breaks = seq(6, 11, by = 1)) + 
  annotate("text", x = 1.5, y = 11.5, label = tib_pval,
           size = 5)

## Sleep Efficiency
se_pval <- t.test(avg_sleep_efficiency ~ group, data = dems_sleep)$p.value
se_pval <- ifelse(se_pval < 0.001, "p < 0.001", paste0("p = ", round(se_pval, 3)))

se_plot <- ggplot(dems_sleep, aes(x = group, y = avg_sleep_efficiency, fill = group)) + 
  geom_boxplot() + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  xlab("") + ylab("Sleep Efficiency (%)") + 
  scale_y_continuous(breaks = seq(50, 100, by = 10)) + 
  annotate("text", x = 1.5, y = max(dems_sleep$avg_sleep_efficiency, na.rm = TRUE), label = se_pval,
           size = 5)


## Organize plots 
sleep_times <- grid.arrange(bt_plot, wt_plot, st_plot, ncol = 3)

ggsave(filename = here::here("outputs", "sleep_times.png"), plot = sleep_times, width = 13.5, height = 6, units = "in")




#####
## Plot sleep PROMIS variables
#####
## Pediatric
dems_sleep_v1 <- dems_sleep %>% 
  group_by(pid, group) %>% 
  summarise(mn_sleep_ped_t = mean(sleep_ped_t), 
            mn_sleep_ad_t = mean(sleep_ad_t)) %>% 
  mutate(mn_sleep_t = rowMeans(cbind(mn_sleep_ped_t, mn_sleep_ad_t), na.rm = T)) %>% 
  ungroup()

ov_pval <- t.test(mn_sleep_t ~ group, data = dems_sleep_v1)$p.value
ov_pval <- ifelse(ov_pval < 0.001, "p < 0.001", paste0("p = ", round(ov_pval, 3)))

ov_plot <- ggplot(dems_sleep_v1, aes(x = group, y = mn_sleep_t, fill = group)) + 
  geom_boxplot() + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  xlab("") + ylab("PROMIS Sleep Fatigue T-Score") + 
  scale_y_continuous(limits = c(35, 75), breaks = seq(40, 70, by = 10)) + 
  annotate("text", x = 1.5, y =75, label = ov_pval, size = 6)

ped_pval <- t.test(mn_sleep_ped_t ~ group, data = dems_sleep_v1)$p.value
ped_pval <- ifelse(ped_pval < 0.001, "p < 0.001", paste0("p = ", round(ped_pval, 3)))

ped_plot <- ggplot(dems_sleep_v1, aes(x = group, y = mn_sleep_ped_t, fill = group)) + 
  geom_boxplot() + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  xlab("") + ylab("PROMIS Pediatric T-Score") + 
  scale_y_continuous(limits = c(35, 75), breaks = seq(40, 70, by = 10)) + 
  annotate("text", x = 1.5, y =75, label = ped_pval, size = 5)

## Adult
ad_pval <- t.test(mn_sleep_ad_t ~ group, data = dems_sleep_v1)$p.value
ad_pval <- ifelse(ad_pval < 0.001, "p < 0.001", paste0("p = ", round(ad_pval, 3)))

ad_plot <- ggplot(dems_sleep_v1, aes(x = group, y = mn_sleep_ad_t, fill = group)) + 
  geom_boxplot() + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_fill_manual(values = c("#369dd9", "#6D6D6D")) + 
  xlab("") + ylab("PROMIS Adult T-Score") + 
  scale_y_continuous(limits = c(35, 75), breaks = seq(40, 70, by = 10)) + 
  annotate("text", x = 1.5, y = 75, label = ad_pval, size = 5)

## Organize plots 
promis <- grid.arrange(ped_plot, ad_plot, ncol = 2)

ggsave(filename = here::here("outputs", "sleep_promis.png"), plot = promis, width = 10, height = 5, units = "in")



#####
## Activity and Sleep Correlation
#####
## Summarize Avg Daily METs 
avg_mets <- sumdata_day %>% 
  group_by(date, ID, group) %>% 
  summarise(mean_mets = mean(met_minute, na.rm = T), 
            max_mets = max(met_minute, na.rm = T)) %>% 
  ungroup() %>% group_by(ID, group) %>% 
  summarise(mean_mets = mean(mean_mets, na.rm = T), 
            mean_max_mets = mean(max_mets, na.rm = T))
# Add mean_mets to dems_sleep
dems_sleep_v1$mean_mets <- avg_mets$mean_mets[match(dems_sleep_v1$pid, avg_mets$ID)]
dems_sleep_v1$mean_max_mets <- avg_mets$mean_max_mets[match(dems_sleep_v1$pid, avg_mets$ID)]


## Overall PROMIS + METS
# Linear Regression
lm_stats <- dems_sleep_v1 %>%
  group_by(group) %>%
  do(tidy(lm(mn_sleep_t ~ mean_mets, data = .))) %>%
  filter(term == "mean_mets") %>%
  mutate(label = paste0(group,
                        ": β = ", round(estimate/10, 2), ", ",
                        ifelse(p.value < 0.001, "p < 0.001", paste0("p = ", round(p.value, 3)))))
label = paste0(lm_stats$label[1], "\n", lm_stats$label[2])

# Plot
ov_mets <- ggplot(dems_sleep_v1, aes(x = mean_mets, mn_sleep_t, color = group)) + 
  geom_point(size = 3) + geom_smooth(method = "lm") + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_color_manual(values = c("#369dd9", "#6D6D6D")) + 
  labs(x = "Average Daily METs", y = "PROMIS Sleep Fatigue T-Score") +
  scale_y_continuous(limits = c(35, 80), breaks = seq(40, 80, by = 10)) + 
  annotate("label", x = 1.35, y = 40, label = label, hjust = 0, size = 4.2, 
           fill = "white", color = "black", label.size = 0.4)


lm_stats <- dems_sleep_v1 %>%
  group_by(group) %>%
  do(tidy(lm(mn_sleep_t ~ mean_max_mets, data = .))) %>%
  filter(term == "mean_max_mets") %>%
  mutate(label = paste0(group,
                        ": β = ", round(estimate/10, 2), ", ",
                        ifelse(p.value < 0.001, "p < 0.001", paste0("p = ", round(p.value, 3)))))
label = paste0(lm_stats$label[1], "\n", lm_stats$label[2])

# Plot
max_mets <- ggplot(dems_sleep_v1, aes(x = mean_max_mets, mn_sleep_t, color = group)) + 
  geom_point(size = 3) + geom_smooth(method = "lm") + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_color_manual(values = c("#369dd9", "#6D6D6D")) + 
  labs(x = "Maximum Daily METs", y = "PROMIS Sleep Fatigue T-Score") +
  scale_y_continuous(limits = c(35, 80), breaks = seq(40, 80, by = 10)) + 
  annotate("label", x = 3.35, y = 40, label = label, hjust = 0, size = 4.2, 
           fill = "white", color = "black", label.size = 0.4)

## Ped PROMIS + METS
# Linear Regression
lm_stats <- dems_sleep_v1 %>%
  group_by(group) %>%
  do(tidy(lm(mn_sleep_ped_t ~ mean_mets, data = .))) %>%
  filter(term == "mean_mets") %>%
  mutate(label = paste0(group,
                        ": β = ", round(estimate/10, 2), ", ",
                        ifelse(p.value < 0.001, "p < 0.001", paste0("p = ", round(p.value, 3)))))
label = paste0(lm_stats$label[1], "\n", lm_stats$label[2])

# Plot
ped_mets <- ggplot(dems_sleep_v1, aes(x = mean_mets, mn_sleep_ped_t, color = group)) + 
  geom_point(size = 3) + geom_smooth(method = "lm") + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "none") + 
  scale_color_manual(values = c("#369dd9", "#6D6D6D")) + 
  labs(x = "Average Daily METs", y = "PROMIS Pediatric T-Score") +
  scale_y_continuous(limits = c(35, 80), breaks = seq(40, 80, by = 10)) + 
  annotate("label", x = 1.35, y = 40, label = label, hjust = 0, size = 4.2, 
           fill = "white", color = "black", label.size = 0.4)



## Adult PROMIS + METS
# Linear Regression
lm_stats <- dems_sleep_v1 %>%
  group_by(group) %>%
  do(tidy(lm(mn_sleep_ad_t ~ mean_mets, data = .))) %>%
  filter(term == "mean_mets") %>%
  mutate(label = paste0(group,
                        ": β = ", round(estimate/10, 2), ", ",
                        ifelse(p.value < 0.001, "p < 0.001", paste0("p = ", round(p.value, 3)))))
label = paste0(lm_stats$label[1], "\n", lm_stats$label[2])

# Plot
ad_mets <- ggplot(dems_sleep_v1, aes(x = mean_mets, mn_sleep_ad_t, color = group)) + 
  geom_point(size = 3) + geom_smooth(method = "lm") + 
  theme_bw() + 
  theme(text = element_text(size = 20), 
        legend.position = "bottom") + 
  scale_color_manual(values = c("#369dd9", "#6D6D6D")) + 
  labs(color = "", x = "Average Daily METs", y = "PROMIS Adult T-Score") +
  scale_y_continuous(limits = c(35, 80), breaks = seq(40, 80, by = 10)) + 
  annotate("label", x = 1.35, y = 40, label = label, hjust = 0, size = 4.2, 
           fill = "white", color = "black", label.size = 0.4)


## Pull legend for combined plot 
get_legend <- function(plot) {
  g <- ggplotGrob(plot)
  legend <- g$grobs[sapply(g$grobs, function(x) x$name) == "guide-box"]
  legend[[1]]
}
legend <- get_legend(ad_mets)
ad_mets <- ad_mets + theme(legend.position = "none")



sleep_mets <- grid.arrange(arrangeGrob(ped_mets, ad_mets, ncol = 2), legend, ncol = 1, heights = c(10, 1))

ggsave(filename = here::here("outputs", "sleep_mets.png"), plot = sleep_mets, width = 10, height = 5, units = "in")

ggsave(filename = here::here("outputs", "sleep_mets_overall.png"), plot = ov_mets, width = 7, height = 5, units = "in")




#####
## Activity and Sleep Correlation METs and Hrs Still/Quiet
#####

act_sum <- sumdata_day %>% 
  group_by(ID, date, group) %>% 
  summarise(mean_mets = mean(met_minute)) %>% 
  ungroup()

sleep_sum <- sumdata_sleep %>% 
  group_by(ID, night) %>% 
  summarise(date = max(date), 
            hours_still_quiet = sum(activity < 14)/60) %>% 
  ungroup()

act_sleep_sum <- sleep_sum %>% 
  left_join(act_sum, by = c("ID", "date")) %>% 
  filter(!is.na(mean_mets)) %>% 
  group_by(ID) %>%
  arrange(date) %>%
  mutate(prev_day_mean_mets = lag(mean_mets)) %>% 
  ungroup()

# Direction 1: previous day activity → that night's sleep
m1_case <- lmer(hours_still_quiet ~ prev_day_mean_mets + (1 | ID), 
                data = act_sleep_sum[act_sleep_sum$group == "KS Case",])
summary(m1_case)
m1_control <- lmer(hours_still_quiet ~ prev_day_mean_mets + (1 | ID), 
                   data = act_sleep_sum[act_sleep_sum$group == "Non-KS Control",])
summary(m1_control)

# Direction 2: previous night sleep → next day activity  
m2_case <- lmer(mean_mets ~ hours_still_quiet + (1 | ID), 
                data = act_sleep_sum[act_sleep_sum$group == "KS Case",])
summary(m2_case)
m2_control <- lmer(mean_mets ~ hours_still_quiet + (1 | ID), 
                   data = act_sleep_sum[act_sleep_sum$group == "Non-KS Control",])
summary(m2_control)


