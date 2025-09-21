#NIMARO PATIENCE-B29011

# installing the libraries
library(dplyr)
library(ggplot2)
library(lubridate)

# Reading the CSV
data <- read.csv("bankds1.csv", na.strings = c("", "NA"))
#loading the dataset
View(data)
#1.a time-series analysis on that explains the trend of World Bank fund disbursement to Uganda
# Converting to proper Date
data$last_disbursement_date <- as.Date(data$last_disbursement_date, format = "%Y-%m-%d")

# Summarizing Uganda data by year
annual_disbursement <- data %>%
  filter(country == "Uganda") %>%
  mutate(Year = year(last_disbursement_date)) %>%
  group_by(Year) %>%
  summarise(Total_Disbursed = sum(disbursed_amount_us_, na.rm = TRUE)) %>%
  filter(!is.na(Year)) %>%
  arrange(Year)

# Printing yearly disbursement table
print(annual_disbursement)

# ---- NUMERICAL SUMMARY ----
summary_stats <- annual_disbursement %>%
  summarise(
    Earliest_Year = min(Year),
    Latest_Year = max(Year),
    Total_Disbursement = sum(Total_Disbursed),
    Average_Annual_Disbursement = mean(Total_Disbursed),
    Annual_Growth_Rate = (last(Total_Disbursed)/first(Total_Disbursed))^(1/(n()-1)) - 1
  )

# ---- PLOT ----
disbursement_plot <- ggplot(annual_disbursement, aes(x = Year, y = Total_Disbursed)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "darkblue", size = 2) +
  geom_smooth(method = "loess", se = FALSE, color = "red", size = 1) +
  geom_smooth(method = "lm", se = FALSE, color = "green", size = 1, linetype = "dashed") +
  labs(
    title = "Annual World Bank Fund Disbursement to Uganda",
    subtitle = "Blue = Actual, Red = LOESS trend, Green = Linear regression",
    x = "Year",
    y = "Disbursed Amount (US$)"
  ) +
  theme_minimal()

# Save time-series plot as PNG
ggsave("annual_disbursement.png", plot = disbursement_plot, width = 8, height = 5)
#Printing the statistics
print(summary_stats)

# 2.Describe the overall "Credit Status" of Uganda
unique(data$credit_status)
table(data$credit_status, useNA = "ifany")

credit_summary <- data %>%
  filter(tolower(country) == "uganda") %>%
  group_by(credit_status) %>%
  summarise(
    Count = n(),
    Percentage = n()/nrow(.)*100
  )

print(credit_summary)

# Bar chart for credit status
credit_plot <- ggplot(credit_summary, aes(x = credit_status, y = Count, fill = credit_status)) +
  geom_bar(stat = "identity") +
  labs(title = "Credit Status of Uganda", x = "Status", y = "Number of Credits") +
  theme_minimal()

# Save credit status plot as PNG
ggsave("credit_status.png", plot = credit_plot, width = 8, height = 5)

#3.the "Original principal amount" Uganda borrowed from the World Bank and patterns
library(dplyr)
library(ggplot2)
library(lubridate)

# Summarize original principal amount by year
principal_summary <- data %>%
  filter(tolower(country) == "uganda") %>%
  mutate(Year = year(last_disbursement_date)) %>%
  group_by(Year) %>%
  summarise(Total_Principal = sum(original_principal_amount_us_, na.rm = TRUE)) %>%
  filter(!is.na(Year)) %>%
  arrange(Year)

# Print the table
print(principal_summary)

# Plot the trend
ggplot(principal_summary, aes(x = Year, y = Total_Principal)) +
  geom_line(color = "blue", size = 1.2) +
  geom_point(color = "darkblue", size = 2) +
  geom_smooth(method = "loess", se = FALSE, color = "red", size = 1) +
  labs(
    title = "Original Principal Amount Borrowed by Uganda from World Bank",
    subtitle = "Blue = Actual yearly totals, Red = Smoothed borrowing trend",
    x = "Year",
    y = "Principal Amount (US$)"
  ) +
  theme_minimal()



