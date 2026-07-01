install.packages("PerformanceAnalytics")
install.packages("xts")
install.packages("tidyverse")
install.packages("tidyquant")

library(PerformanceAnalytics)
library(xts)
library(tidyverse)
library(tidyquant)
library(zoo)

df <- read_csv("/Users/mora/Downloads/top_companies_20y_daily_combined.csv")

head(df)
str(df)
colnames(df)

# Clean column names
df <- df %>%
  rename(
    Adj.Close = `Adj Close`,
    Ticker = Ticker,
    Date = Date,
    Volume = Volume
  ) %>%
  mutate(Date = as.Date(Date)) %>%
  arrange(Ticker, Date)

# Compute log returns by company
daily_return_tidy <- df %>%
  group_by(Ticker) %>%
  mutate(Return = log(Adj.Close / lag(Adj.Close))) %>%
  drop_na()

head(daily_return_tidy)
daily_return_tidy


# Compute rolling volatility (22-day)
daily_return_tidy <- daily_return_tidy %>%
  group_by(Ticker) %>%
  mutate(Volatility = rollapply(Return, width = 22, FUN = sd, fill = NA, align = "right")) %>%
  drop_na()


#summarize the daily_return using average
summary_stats <- daily_return_tidy %>%
  group_by(Ticker) %>%
  summarise(
    mean_return = mean(Return),
    sd_return = sd(Return),
    mean_volatility = mean(Volatility)
  )
print(summary_stats)

# histogram of all companies daily return
ggplot(daily_return_tidy, aes(x = Return)) +
  geom_histogram(bins = 50)


#histogram of all daily returns by company
ggplot(daily_return_tidy, aes(x = Return)) +
  geom_histogram(bins = 30) +
  facet_wrap(~Ticker)

#company summarize of return vs risk by average 
company_summary <- daily_return_tidy %>%
  group_by(Ticker) %>%
  summarise(
    avg_return = mean(Return),
    avg_vol = mean(Volatility)
  )
print(company_summary)

#risk vs return plot by company 
ggplot(company_summary, aes(x = avg_vol, y = avg_return)) +
  geom_point() +
  ggtitle("Risk vs Return by Company")


#yearly avg risk vs return summarized
yearly_return_tidy_avg <- daily_return_tidy %>%
  group_by(Ticker) %>%
  summarise(
    annual_return = mean(Return) * 252,
    annual_volatility = sd(Return) * sqrt(252)
  )
print(yearly_return_tidy_avg)

#plot of yearly avg risk vs return:
ggplot(yearly_return_tidy_avg, aes(x = annual_volatility, y = annual_return)) +
  geom_point() +
  ggtitle("Annual Return vs Volatility")

model = lm(Return~ Volatility + Volume, data = daily_return_tidy )
summary(model)

plot(model)
library(car)
vif(model)
