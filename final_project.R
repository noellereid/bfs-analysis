# BAN 663 FINAL PROJECT
# Business Formation Statistics Analysis
# Noelle Reid
################################################################################
# SET UP:
# import necessary libraries
library(dplyr)
library(tidyr)
library(ggplot2)
################################################################################
# DATA PREPROCESSING:
# To sum up preprocessing, the code below does the following:
# A. Converts all column names to lowercase for consistency.
# B. Filters data to include only years 2021 to 2024.
# C. Removes rows with missing values across all monthly columns. 
# D. Removes observations where there is non-numeric data when it is supposed to be numeric ('S' placeholder).
# E. Convert month columns to numeric values. 
# F. Filters to include only US state-level records.
# G. Drops duplicate records.

# load data
df <- read.csv("bfs_monthly_cleaned.csv")

# preview first five rows
head(df)

# check data types
str(df)

# rename all columns to lowercase
names(df) <- tolower(names(df))

# filter for years 2021 to 2024
df <- df%>%
  filter(year >= 2021 & year <= 2024)

# view count of missing values per column 
colSums(is.na(df))

# create vector for all months
months <- c("jan","feb","mar","apr","may","jun","jul","aug","sep","oct","nov","dec")

# check number of observations missing all data for months -- 35 observations missing all data
sum(apply(df[months], 1, function(x) all(is.na(x))))

# drop those observations -- no more missing data
df <- df %>%
  filter(!apply(across(all_of(months), is.na), 1, all))

# before converting to numeric, check if there are any non-numeric data -- 'S' is present
df %>%
  select(all_of(months)) %>%
  mutate(across(everything(), ~ ifelse(is.na(as.numeric(.)), ., NA))) %>%
  distinct() %>%
  filter(if_any(everything(), ~ !is.na(.)))

# count 'S' per column - 8 observations
colSums(df == "S", na.rm = TRUE)

# drop rows where ANY month column contains "S" and convert months to numeric
df <- df %>%
  filter(if_all(all_of(months), ~ . != "S")) %>%
  mutate(across(all_of(months),
                ~ as.numeric(gsub("[,$% ]", "", .))))

# check data types and five number summaries after data type transformation 
summary(df)
str(df)

# view unique values in 'geo'
unique(df$geo)

# filter df to only US state level data
to_drop <- c("US","NO","MW","SO","WE","PR")
df <- df%>%
  filter(!geo %in% to_drop)
  
# rename geo to state
df <- df%>%
  rename(state = geo)

# remove exact duplicate rows
df <- df%>%
  distinct()

# view unique values for seasonal adjustment
unique(df$seasonal.adjustment)

# rename seasonal adjustment
df <- df%>%
  rename(seasonal_adjustment = seasonal.adjustment)

# check unique values in 'naics_sector' -- only TOTAL is left
unique(df$naics_sector)

# check unique values in 'series'
unique(df$series)

# Prep Data: 
# convert data from wide to long format to allow for time-series calculations
df <- df%>%
  pivot_longer(cols = all_of(months),
               names_to = 'month',
               values_to = 'value') %>%
  mutate(month = factor(month, levels = months),
         value = as.numeric(value))

################################################################################
# FEATURE ENGINEERING / DATA EXPLORATION:
# The code below does the following:
# A. Constructs group metrics for three main categories: business applications, 
#   business formations, and formation durations. For BA and BF yearly totals were
#   aggregated by summing across all states. For duration, we computed yearly average durations in quarters.
# B. Calculates growth metrics such as totals by year and series, growth rates, and quarterly averages. 
# C. Used a for loop to calculate average number of business applications per state from 2021 to 2024. 
# **Visualizations and insights in next section.

# create a time index -- continuous numeric time index for trend line modeling
df <- df%>%
  arrange(year,month) %>%
  mutate(time_index = row_number())

# Metrics for Growth Analysis: 
# quarterly averages -- smooth monthly volatility and highlight broader seasonal trends in BA and BF
quarters <- df %>%
  mutate(
    quarter = case_when(
      month %in% c('jan','feb','mar') ~ 'Q1',
      month %in% c('apr','may','jun') ~ 'Q2',
      month %in% c('jul','aug','sep') ~ 'Q3',
      TRUE ~ 'Q4'
    )
  ) %>%
  group_by(year, quarter, series) %>%
  summarise(avg_value = mean(value, na.rm = TRUE), .groups = "drop")
quarters
# create list of series groups separating BA and BF
application_series <- c("BA_BA","BA_CBA","BA_HBA","BA_WBA")
  
formation_series <- c("BF_BF4Q","BF_BF8Q","BF_PBF4Q","BF_PBF8Q","BF_SBF4Q","BF_SBF8Q")

duration_series <- c("BF_DUR4Q","BF_DUR8Q")

apps_totals <- df %>%
  filter(series %in% application_series) %>%
  group_by(year) %>%
  summarise(total_value = sum(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    group = "applications",
    avg_duration = NA_real_
  )
forms_totals <- df %>%
  filter(series %in% formation_series) %>%
  group_by(year) %>%
  summarise(total_value = sum(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    group = "formations",
    avg_duration = NA_real_
  )

dur_totals <- df %>%
  filter(series %in% duration_series) %>%
  group_by(year) %>%
  summarise(avg_duration = mean(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    group = "durations",
    total_value = NA_real_
  ) %>%
  select(year, total_value, group, avg_duration)

all_group_totals <- bind_rows(
  apps_totals,
  forms_totals,
  dur_totals
)
all_group_totals

# State-level average applications
states <- unique(df$state)
state_avgs <- data.frame(state = character(), avg_apps = numeric())

for (s in states) {
  avg_val <- df %>%
    filter(series == "BA_BA", state == s) %>%
    summarise(avg = mean(value, na.rm = TRUE)) %>%
    pull(avg)
  
  state_avgs <- rbind(state_avgs,
                      data.frame(state = s, avg_apps = avg_val))
}
state_avgs
################################################################################
# EDA VISUALIZATIONS:
# Heatmap of Monthly Activity: Much higher activity in the earlier months as seen by the darker shading.
# All years tend to start off strong then taper off in Q3 and Q4. Years 2021 and 2023 tend to have the 
# highest amount of business applications overall. 
heatmap_apps <- df %>%
  filter(series == "BA_BA") %>%
  group_by(year, month) %>%
  summarise(total_value = sum(value))

ggplot(heatmap_apps, aes(x = month, y = factor(year), fill = total_value)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "steelblue") +
  labs(
    title = "Heatmap: Business Applications by Month (2021–2024)",
    x = "Month", y = "Year", fill = "Applications"
  ) +
  theme_minimal()

# Quarterly Average Business Applications: Reflects findings from the heatmap where earlier months see
# a higher rate of business applications which tapers of by the end of the year. 2022 consistently has lower 
# rates than the other years, and 2023 and 2021 are typically higher. 2024 proves to be in the middle and relatovely consistent.
quarterly_apps <- quarters %>%
  filter(series == "BA_BA")

ggplot(quarterly_apps, aes(x = quarter, y = avg_value, 
                           group = factor(year), color = factor(year))) +
  geom_line(linewidth = 1.1) +
  labs(
    title = "Quarterly Avg Business Applications (BA_BA): 2021–2024",
    x = "Quarter",
    y = "Average Applications",
    color = "Year"
  ) +
  theme_minimal()

# Visualize top ten highest state application levels: Top 3 are Florida, California, and Texas, which could 
# be attributed to their large populations. These states may have favorable tax environments, diverse business
# industries, and multiple major cities, which can contribute to the high rate of business applications. 
top10_states_apps <- state_avgs %>%
  arrange(desc(avg_apps)) %>%
  slice(1:10)

ggplot(top10_states_apps, aes(x = reorder(state, avg_apps), y = avg_apps)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Top 10 States by Average Monthly Business Applications (BA_BA)",
    x = "State",
    y = "Average Applications"
  ) +
  theme_minimal()
################################################################################
# HYPOTHESIS TESTING: 
# create data frame with pre and post covid values -- reload data and refilter 
df_full <- read.csv("bfs_monthly_cleaned.csv")

# rename all columns to lowercase
names(df_full) <- tolower(names(df_full))

# filter df to only US state level data
to_drop <- c("US","NO","MW","SO","WE","PR")
df_full <- df_full%>%
  filter(!geo %in% to_drop)

# rename geo to state
df_full <- df_full%>%
  rename(state = geo)

# filter out 2025 because there is incomplete data 
df_full <- df_full %>%
  filter(year != 2025)

# keep only rows where *every* month is numeric-like
df_full <- df_full %>%
  filter(if_all(all_of(months), ~ grepl("^-?[0-9]*\\.?[0-9]+$", .)))

# convert those columns to numeric
df_full <- df_full %>%
  mutate(across(all_of(months), as.numeric))

# check data types and five number summaries after data type transformation 
summary(df_full)
str(df_full)

# convert data from wide to long format to allow for time-series calculations
df_full <- df_full%>%
  pivot_longer(cols = all_of(months),
               names_to = 'month',
               values_to = 'value') %>%
  mutate(month = factor(month, levels = months),
         value = as.numeric(value))

# define pre and post pandemic periods
df_full <- df_full %>%
  mutate(
    period = case_when(
      year <= 2019 ~ "pre",
      year == 2020 ~ "pandemic",
      year >=2021 ~ "post"
    )
  )

# Question: Do business applications differ pre and post covid?
# H0: BA_BA pre = BA_BA post
# H1: BA_BA pre != BA_BA post

# filter data for interest periods
hypo_data <- df_full %>%
  filter(period == "pre" | period == "post") %>%
  filter(series == "BA_BA") %>%
  select(period, value)

# summary stats pre
summary(hypo_data%>% filter(period == "pre")%>% .$value)

# summary stats post
summary(hypo_data%>% filter(period == "post")%>% .$value)

# visualize summary stats
ggplot(hypo_data, aes(period, value)) + 
  geom_boxplot()

# total across states
hypo_monthly <- df_full %>%
  group_by(period, year, month)%>%
  summarise(total_value = sum(value, na.rm = TRUE), .groups = "drop")

# create numeric vectors for testing
apps_pre <- hypo_monthly %>% filter(period == "pre") %>% pull(total_value)
apps_post <- hypo_monthly %>% filter(period == "post") %>% pull(total_value)

# welch two sample t test 
result <- t.test(apps_pre, apps_post)
result

# calculate monthly average pre and post
monthly_avg_pre_post <- hypo_monthly %>%
  group_by(period) %>%
  summarise(
    avg_monthly_applications = mean(total_value, na.rm = TRUE),
    sd_monthly_applications  = sd(total_value, na.rm = TRUE),
    n_months = n()
  )

monthly_avg_pre_post

# Result: With a p-value of 2.2e-16 which is less than 0.05, we reject the null hypothesis. There
# is statistically significant evidence that the count of business applications pre and post covid is different. 
# The average monthly application level is 1,192,644 for pre and 1,639,242 post, meaning that 
# post-covid, the average monthly application level increased by about 446,598. Overall, these findings 
# indicate a surge of entrepreneurial activity after the pandemic. 
################################################################################
# CASE STUDY SCENARIOS
# 1. What is the total count of new business applications per month for each year (2021–2024)?
# Calculate monthly total for BA by month and year: 
monthly_apps <- df %>%
  filter(series == "BA_BA") %>%
  group_by(year, month) %>%
  summarise(total_value = sum(value), .groups = "drop")

avg_apps_per_year <- monthly_apps %>%
  group_by(year)%>%
  summarise(
    avg_monthly_applications = mean(total_value, na.rm = TRUE)
  )

# minimum average monthly apps -- 2022
min(avg_apps_per_year$avg_monthly_applications) 
# maximum average monthly apps - 2023
max(avg_apps_per_year$avg_monthly_applications)

# Graph of Monthly Total Business Applications: 
ggplot(monthly_apps, aes(x = month, y = total_value, 
                         group = factor(year), color = factor(year))) +
  geom_line() +
  labs(
    title = "Monthly Total Business Applications (BA_BA): 2021–2024",
    x = "Month",
    y = "Applications",
    color = "Year"
  ) +
  theme_minimal()

# five number summary monthly applications 
summary(monthly_apps$total_value)

# Key Findings: For all years, January and February are moderate months with a peak in March.
# The summer months (May-Aug) show mid-level relatively stable application rates, whereas
# the fall and winter months experience a steady decline, reflecting business formation cycles
# where entrepreneurs tend to file early in the year. 
# 2023 was the highest monthly activity year overall (911717.9) and 2022 was the lowest (845248.9), 
# as we can see in the visual where the teal line for 2023 is significantly higher for the majority of months. 
# 2024 returned to relatively mid range levels and is relatively steady. 

# Summary: Across all years, 50% of monthly business applications ranged from 816,736 to 907120
# applications per month. Results show similar trends in business applications over the years but 
# with differences in levels of activity.

# 2. What are the most common types of business filings (e.g., high-propensity, corporation, LLC)?
# sum total filings for each group and arrange in descending order
ba_totals <- df %>%
  filter(series %in% application_series) %>%
  group_by(series) %>%
  summarise(total_filings = sum(value, na.rm = TRUE)) %>%
  arrange(desc(total_filings))

# Bar chart most common business application types 
ggplot(ba_totals, aes(x = reorder(series, -total_filings), y = total_filings)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Most Common Business Application Types (2021–2024)",
    x = "Series",
    y = "Total Filings"
  ) +
  theme_minimal()

# Key Findings: Within the subsets, high-propensity business applications represent the largest share
# with 13,794,570, showing a promising contribution to job growth. There is a steep drop off in filing type as
# business applications from corporations is next (4,822,505) followed closely by BA with planned wages (4,768,202).
# This pattern indicates that most new businesses begin as small, non-employer firms, while a smaller but meaningful 
# portion exhibit employer intent or corporate structure.

# Summary: BA_BA represents the total number of business applications and is therefore the largest category
# overall. The subcategories of interest—BA_HBA (high-propensity), BA_WBA (with planned wages), and BA_CBA 
# (corporate filings)—represent specific types of applications within the total. Because these categories 
# overlap, they cannot be summed to reconstruct BA_BA. When identifying the most common type of filing, we 
# therefore analyze the subcategories relative to the BA_BA total.
  
# 3. What is the monthly count of employer-identifying business formations by year?
# Calculate monthly total for BF by month and year: 
# Monthly Business Formations
monthly_formations <- df %>%
  filter(series == "BF_SBF4Q") %>%
  group_by(year, month) %>%
  summarise(total_value = sum(value), .groups = "drop")

ggplot(monthly_formations, aes(x = month, y = total_value, 
                               group = factor(year), color = factor(year))) +
  geom_line() +
  labs(
    title = "Monthly Employer Business Formations (BF_SBF4Q): 2021–2024",
    x = "Month",
    y = "Formations",
    color = "Year"
  ) +
  theme_minimal()

max(monthly_formations$total_value) # mar 2023
min(monthly_formations$total_value) # nov 2021

# Key Findings: The highest amount of business formations was 67,046 in March 2023 and the lowest was 47,202 in
# November 2021. All years follow the same seasonal pattern with January and March seeing the highest monthly counts
# and October to December seeing the lowest. 2023 shows the strongest formation activity, especially in the mid months
# where May and August specifically outperform the same months in other years where we usually see a decrease. This 
# suggests a surge of employer business creation in 2023 likely due to recovering economic conditions and 
# improved small business conditions. 2024 sees an early high formation count but weakens towards the end of the year. 
# This is likely due to cooling formation momentum from the previous year and likely reflects a more stable rate in the long term. 

# Summary: Using BF_SBF4Q for analysis because there was insufficient data on BF_BF4Q. The monthly_formations table 
# shows all counts of business-formations by year, and they are graphed as well. Formations follow a similar 
# pattern to applications where there is a peak in earlier months and a consistent decline throughout the year for 
# all years. 

# 4. What are the percentage increases or decreases in applications and formations compared to the previous year, extending through the most recent data in 2024?
# Yearly totals for each series -- applications and formations were separated 
# Allows for comparison of volume of business intent vs actual business creation
yearly_totals <- df %>%
  filter(series %in% c(
    "BA_BA","BA_HBA","BA_WBA","BA_CBA",
    "BF_BF4Q","BF_BF8Q","BF_PBF4Q","BF_PBF8Q",
    "BF_SBF4Q","BF_SBF8Q"
  )) %>%
  group_by(year, series) %>%
  summarise(total_value = sum(value, na.rm=TRUE), .groups = "drop")

# year-over-year growth rates -- percentage increase / decrease
# measures whether filings increased or decreased relative to prior years 
yearly_growth <- yearly_totals %>%
  arrange(series, year) %>%
  group_by(series) %>%
  mutate(yoy_change = total_value - lag(total_value),
         yoy_pct = (total_value - lag(total_value)) / lag(total_value) * 100)

# visual of year over year change for applications v formations 
# Extract BA_BA and BF_BF4Q YoY from yearly_growth
yoy_apps <- yearly_growth %>% filter(series == "BA_BA")
yoy_forms <- yearly_growth %>% filter(series == "BF_SBF4Q")

yoy_compare <- bind_rows(
  yoy_apps %>% mutate(type = "Applications"),
  yoy_forms %>% mutate(type = "Formations")
)

ggplot(yoy_compare, aes(x = factor(year), y = yoy_pct, fill = type)) +
  geom_col(position = "dodge") +
  labs(
    title = "Year-over-Year % Change: Applications vs Formations",
    x = "Year",
    y = "YoY % Change",
    fill = "Category"
  ) +
  theme_minimal()

# Line chart of Yearly Totals for Applications and Formations
apps_yearly <- yearly_totals %>% filter(series == "BA_BA")
forms_yearly <- yearly_totals %>% filter(series == "BF_SBF4Q")

both_yearly <- bind_rows(
  apps_yearly %>% mutate(type = "Applications"),
  forms_yearly %>% mutate(type = "Formations")
)

ggplot(both_yearly, aes(x = year, y = total_value, color = type)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  labs(
    title = "Yearly Total Applications vs Employer Formations (2021–2024)",
    x = "Year",
    y = "Total Filings",
    color = "Series"
  ) +
  theme_minimal()
# Key Findings: 
# A: 2022 shows a downturn for applications and slight growth for formations
# B: 2023 showed growth for both 
# C: 2024 returned to a decline for both 
# D: Formations are much more constant than applications, suggesting applications may not have as much of an impact on
# formation as previously assumed

# Summary: Both business applications and formations follow similar cyclical patterns between 2021 and 2024. 
# The Year-over-Year percent change highlights a stark slowdown in 2022, a strong rebound in 2023, 
# and a decline again in 2024. While total applications fluctuate more sharply, employer formations move 
# more gradually but consistently in the same direction. This suggests that changes in entrepreneurial intent 
# ultimately translate into movements in employer business creation, with a lag and reduced volatility.

# 5. What is the propensity (trend line) of increases or decreases in total business applications over time through 2024?
# Visualize the trend 
apps_trend <- df %>%
  filter(series == "BA_BA") %>%
  group_by(year, month) %>%              # aggregate across all states
  summarise(total_value = sum(value, na.rm = TRUE), .groups = "drop") %>%
  arrange(year, month) %>%
  mutate(time_index = row_number())      # 1–48 for 4 years × 12 months

ggplot(apps_trend, aes(x = time_index, y = total_value)) +
  geom_line(alpha = 0.4, color = "gray40") +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.3, color = "blue") +
  labs(
    title = "Trend in Total Business Applications (BA_BA), 2021–2024",
    x = "Time Index",
    y = "Business Applications"
  ) +
  theme_minimal()

max(apps_trend$total_value)
min(apps_trend$total_value)

# Key Findings:
# A. Overall slope is negative
# B. Seasonal fluctuations remain consistent
# C. Big spike in 2023
# D. Downward pattern reflects stabilization in business creation, macroeconomic tightening

# Summary: The trend line of total business applications from 2021-2024 shows a slight downward slope indicating
# a modest decline over the four year period. We see an almost cyclical pattern where monthly activity shows 
# strong seasonal variation with peaks in Q1 and dips in Q3 and Q4. Monthly application volumes range from 
# approximately 719,122 to over 1,071,783, reflecting strong seasonality with recurring peaks and declines
# across the four-year period.

# 6. What is the propensity of increases or decreases in high-propensity business formations over time through 2024?
# Line Chart of High-Propensity Business Applications
monthly_hp <- df %>%
  filter(series == "BA_HBA") %>%
  group_by(year, month) %>%
  summarise(total_value = sum(value))

ggplot(monthly_hp, aes(x = month, y = total_value, 
                       group = factor(year), color = factor(year))) +
  geom_line(linewidth = 1.1) +
  labs(
    title = "High-Propensity Applications (BA_HBA): Monthly Trends 2021–2024",
    x = "Month",
    y = "High-Propensity Applications",
    color = "Year"
  ) +
  theme_minimal()

# Key Findings:
# A. Trend is downward
# B. Strong seasonal fluctuations
# C. March is consistently the strongest month each year
# D. 2022 appears to have the weakest HBA activity
# E. 2023 appears to be the highest overall 

# Summary: High-propensity applications also follow a consistent seasonal structure with clear peaks in early 
# spring and declines in later months. While 2023 appears to have experienced the strongest employer-intent startup 
# activity, 2022 showed weakened high-propensity filings. This pattern suggests a gradual
# softening in the segment of new businesses most likely to hire employees, aligning with the broader 
# cooling in overall business application trends.
################################################################################