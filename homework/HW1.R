library(ggplot2)
library(dplyr)
library(scales)
library(readr)
library(purrr)
library(broom)
library(tidyr)


#Q1-5----
read_rds("data/social_infra/bg_data.rds") %>% glimpse()
read_rds("data/social_infra/bg_data.rds") %>% head()
data<-read_rds("data/social_infra/bg_data.rds")

#Q1-6----
nrow(data)

#Q1-7----
n_distinct(data$year)
min(data$year)
max(data$year)

#Q1-8----
n_distinct(data$geoid)

#Q1-9----
data %>% count(year)

#Q1-10----
mean(is.na(data$median_household_income))

#Q1-11----
missing_by_year <- data %>%
  group_by(year) %>%
  summarise(
    missing_share = mean(is.na(median_household_income))
  )
missing_by_year

#Q1-12----
min(missing_by_year$missing_share)
max(missing_by_year$missing_share)

#Q1-13----
missing_by_group <- data %>%
  group_by(geoid) %>%
  summarise(
    missing_share = mean(is.na(median_household_income))
  )
missing_by_group
mean(missing_by_group$missing_share)

#Q1-14----
min(missing_by_group$missing_share)
max(missing_by_group$missing_share)

#--------------------------------------------------------------------

#Q2-3----
data %>%
  filter(year <= 2019) %>%
  ggplot(aes(x = median_household_income)) +
  geom_histogram(bins = 50) +
  labs(
    title = "Distribution of Median Household Income",
    x = "Median Household Income (USD)",
    y = "Count"
  )

#Q2-4----
income_vec <- data %>%
  filter(year <= 2019) %>%
  pull(median_household_income)

mean_income   <- mean(income_vec, na.rm = TRUE)
sd_income     <- sd(income_vec, na.rm = TRUE)
min_income    <- min(income_vec, na.rm = TRUE)
median_income <- median(income_vec, na.rm = TRUE)
max_income    <- max(income_vec, na.rm = TRUE)
iqr_income    <- IQR(income_vec, na.rm = TRUE)

c(mean = mean_income,
  sd = sd_income,
  min = min_income,
  median = median_income,
  max = max_income,
  IQR = iqr_income)

#--------------------------------------------------------------------

#Q3-2----
threshold <- 50000
income_filtered <- data %>%
  filter(year <= 2019)

overall_share <- mean(income_filtered$median_household_income > threshold, na.rm = TRUE)
overall_share

#Q3-2 beyond----
share_by_year <- income_filtered %>%
  group_by(year) %>%
  summarise(
    share_exceed = mean(median_household_income > threshold, na.rm = TRUE)
  )
share_by_year

#Q3-3&3-4----
share_by_year[which.min(share_by_year$share_exceed), ]
share_by_year[which.max(share_by_year$share_exceed), ]

#Q3-5&3-6----
share_by_year %>% filter(year == min(year))
share_by_year %>% filter(year == max(year))

#Q3-7----
first_share <- share_by_year$share_exceed[1]
last_share  <- share_by_year$share_exceed[nrow(share_by_year)]

growth <- last_share - first_share
percent_change <- growth / first_share

growth
percent_change

#--------------------------------------------------------------------

#Q4-1&2&3&4&5&6----
year_stats <- data %>%
  filter(year <= 2019) %>%
  group_by(year) %>%
  reframe(
    mean_income = mean(median_household_income, na.rm = TRUE),
    sd_income   = sd(median_household_income, na.rm = TRUE),
    n = sum(!is.na(median_household_income))
  )
year_stats

#Q4-7----
year_stats <- year_stats %>%
  mutate(
    se = sd_income / sqrt(n),
    ci_lower = mean_income - 1.96 * se,
    ci_upper = mean_income + 1.96 * se
  )
year_stats

#--------------------------------------------------------------------

#Q5----
plot_data <- data %>%
  filter(year <= 2019)

p <- ggplot() +
  # raw data in background
  geom_point(
    data = plot_data,
    aes(x = year, y = median_household_income),
    alpha = 0.006,
    color = "gray60"
  ) +
  # 95% CI ribbon
  geom_ribbon(
    data = year_stats,
    aes(x = year, ymin = ci_lower, ymax = ci_upper),
    alpha = 0.2
  ) +
  # mean line + points
  geom_line(
    data = year_stats,
    aes(x = year, y = mean_income),
    linewidth = 1.1
  ) +
  geom_point(
    data = year_stats,
    aes(x = year, y = mean_income),
    size = 2.5
  ) +
  scale_x_continuous(breaks = year_stats$year) +
  scale_y_continuous(labels = label_dollar()) +
  labs(
    title = "Change in Neighborhood Median Household Income (2013–2019)",
    subtitle = paste0("Mean + 95% CI; raw observations shown as a 30k-point sample"),
    x = "Year",
    y = "Median Household Income (USD)"
  ) +
  theme_minimal(base_size = 14)

print(p)

#--------------------------------------------------------------------

#Q6-1----
set.seed(123)

sample_df <- data %>%
  filter(year <= 2019, !is.na(median_household_income)) %>%
  sample_n(50000)

sample_summary <- sample_df %>%
  summarise(
    n = n(),
    years = paste0(min(year), "-", max(year)),
    unique_block_groups = n_distinct(geoid),
    mean_income = mean(median_household_income),
    median_income = median(median_household_income)
  )
sample_summary

#Q6-2----
model <- lm(median_household_income ~ year, data = sample_df)
summary(model)
coef(summary(model))

beta  <- coef(summary(model))["year", "Estimate"]
se    <- coef(summary(model))["year", "Std. Error"]
pval  <- coef(summary(model))["year", "Pr(>|t|)"]
ci <- confint(model)["year", ]
ci_lower <- ci[1]
ci_upper <- ci[2]

#--------------------------------------------------------------------

#Q7----
effects <- sample_df %>%
  filter(!is.na(median_household_income), year <= 2019) %>%
  group_by(geoid) %>%
  filter(n_distinct(year) >= 3) %>%
  group_modify(~{
    m <- lm(median_household_income ~ year, data = .x)
    tidy(m) %>% filter(term == "year")
  }) %>%
  ungroup() %>%
  select(geoid, estimate, std.error, p.value)

nrow(effects)
head(effects)

#Q7-1----
range(effects$estimate, na.rm = TRUE)
sd(effects$estimate, na.rm = TRUE)
mean(effects$estimate, na.rm = TRUE)
IQR(effects$estimate, na.rm = TRUE)

#Q7-2----
effects %>% arrange(estimate) %>% slice(1)

#Q7-3----
effects %>% arrange(desc(estimate)) %>% slice(1)

#Q7-4----
mean(effects$estimate, na.rm = TRUE)

#Q7-5----
sum(effects$p.value < 0.05, na.rm = TRUE)

#Q7-6&7----
accuracy <- sample_df %>%
  filter(!is.na(median_household_income), year <= 2019) %>%
  group_by(geoid) %>%
  filter(n_distinct(year) >= 5) %>%
  group_modify(~{
    m <- lm(median_household_income ~ year, data = .x)
    broom::glance(m)
  }) %>%
  ungroup() %>%
  select(geoid, r.squared, sigma)

range(accuracy$r.squared, na.rm = TRUE)
range(accuracy$sigma, na.rm = TRUE)

accuracy %>% arrange(r.squared) %>% slice(1:10) 

#Q7-8----
set.seed(123)

eff <- effects %>%
  filter(!is.na(estimate), !is.na(std.error), std.error > 0)

sim_matrix <- mapply(
  function(b, se) rnorm(1000, mean = b, sd = se),
  eff$estimate, eff$std.error
)

mean_effects <- rowMeans(sim_matrix)
length(mean_effects) 
head(mean_effects)

#Q7-9----
ci <- quantile(mean_effects, c(0.025, 0.975))
ci

#Q7-10----
(ci[1] > 0) | (ci[2] < 0)
