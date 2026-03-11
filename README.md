# AI-ADOPTION
EFFECTS OF AI ADOPTION
AI_ADOPTION <- read_excel("C:/Users/HP/Desktop/AI ADOPTION.xlsx")
 View(AI_ADOPTION)
#1.	TO IDENTIFY AND VISUALIZE THE TEMPORAL TRENDS IN AI ADOPTION RATES ACROSS DIFFERENT COUNTRIES BETWEEN 2020 AND 2025
```{r}
library(dplyr) #this is for data manipulation
library(ggplot2)  #creating visualisations

```

```{r}
trend_data <-AI_ADOPTION %>%
  group_by(Country, Year) %>%
  summarize(mean_adoption_rate = mean(`AI Adoption Rate (%)`, na.rm = TRUE))
ggplot(trend_data, aes(x = Year, y = mean_adoption_rate, color = Country)) +
  geom_line() +
  geom_point() +
  labs(title = "Trend of AI Adoption Rate by Country (2020-2025)",
       x = "Year",
       y = "Mean AI Adoption Rate (%)") +
  theme_minimal()

```
For UK
There is a decreasing trend in AI adoption rate between 2020 and 2021, an almost stable trend between 2021 and 2022, a rapid increase between 2022 and 2023 then a decreasing trend from 2023 to 2025

#2.	TO INVESTIGATE THE RELATIONSHIP BETWEEN AI ADOPTION RATES AND REVENUE INCREASE DUE TO TO AI
```{r}
correlation <- cor(AI_ADOPTION$`AI Adoption Rate (%)`, AI_ADOPTION$`Revenue Increase Due to AI (%)`, use = "pairwise.complete.obs")
cat("Correlation between AI Adoption Rate and Revenue Increase:", correlation, "\n")
ggplot(AI_ADOPTION, aes(x = `AI Adoption Rate (%)`, y = `Revenue Increase Due to AI (%)`)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "red") +
  labs(title = "Relationship between AI Adoption Rate and Revenue Increase",
       x = "AI Adoption Rate (%)",
       y = "Revenue Increase Due to AI (%)") +
  theme_minimal()


```
based on the scatter plot, there is no correlation between AI adoption rate and revenue increase due to AI


#3. TO INVESTIGATE THE RELATIONSHIP BETWEEN THE REGULATION STATUS OF AI IN DIFFERENT COUNTRIES AND THE PERCENTAGE INCREASE IN REVENUE DUE TO AI BETWEEN 2020 AND 2025.


```{r}
regulation <- AI_ADOPTION %>%
  group_by(Year, `Regulation Status`) %>%
  summarize(mean_revenue_increase = mean(`Revenue Increase Due to AI (%)`, na.rm = TRUE))

ggplot(regulation_revenue_temporal, aes(x = Year, y = mean_revenue_increase, color = `Regulation Status`)) +
  geom_line() +
  geom_point() +
  labs(title = "Trend of Revenue Increase Due to AI by Regulation Status (2020-2025)",
       x = "Year",
       y = "Mean Revenue Increase (%)",
       color = "Regulation Status") +
  theme_minimal()


```
considering a linient regulation status, there is fluctuating mean revenue increases due to AI between 2020 and 2025 characterized by initial growth, followed by sharp declines and subsequent recoveries.


#4.  TO DETERMINE THE MOST FREQUENTLY MENTIONED TOP AI TOOLS USED ACROSS ALL YEARS.
```{r}
library(stringr)
library(tidyverse)
library(tidyselect)


```

```{r}
tools_data <- AI_ADOPTION %>%
  select(Year, Country, Industry, `Top AI Tools Used`) %>%
  mutate(`Top AI Tools Used` = str_split(`Top AI Tools Used`, ",\\s*")) %>%
  unnest(cols = `Top AI Tools Used`) %>%
  mutate(tool = trimws(`Top AI Tools Used`))

top_tools <- tools_data %>%
  count(tool, sort = TRUE)

print("Top 10 Most Frequently Used AI Tools:")
print(head(top_tools, 10))

ggplot(head(top_tools, 10), aes(x = reorder(tool, n), y = n)) +
  geom_bar(stat = "identity", fill = "red") +
  coord_flip() +
  labs(title = "Top 10 Most Frequently Used AI Tools",
       x = "AI Tool",
       y = "Frequency") +
  theme_minimal()

```
The most frequently used AI tool is Midjourney followed by both Claude and ChatGPT



#5.	TO EXPLORE THE POTENTIAL INFLUENCE OF CONSUMER TRUST IN AI ON THE AI ADOPTION RATE AND HOW IT HAS CHANGED OVER THE YEARS
```{r}
# Analyze the correlation between Consumer Trust and AI Adoption Rate for each year
temporal_correlation <- AI_ADOPTION%>%
  group_by(Year) %>%
  summarize(correlation = cor(`Consumer Trust in AI (%)`, `AI Adoption Rate (%)`, use = "pairwise.complete.obs"))

print("Correlation between Consumer Trust and AI Adoption Rate by Year:")
print(temporal_correlation)

# Visualize the correlation over time
ggplot(temporal_correlation, aes(x = Year, y = correlation)) +
  geom_line() +
  geom_point() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "blue") + # Add a line at zero for reference
  labs(title = "Correlation between Consumer Trust and AI Adoption Rate Over Time",
       x = "Year",
       y = "Correlation Coefficient") +
  theme_minimal()

```

The graph shows a fluctuating primarily weak negative correlation between consumer trust and AI adoption rate over time with a notable shift towards a neutral correlation by 2025. 
This variability suggests that other factors may be influencing the relationship between these variables


#6.	TO FORECAST THE TREND OF JOB LOSS DUE TO AI IN CHINA BEYOND 2025, BASED ON HISTORICAL DATA FROM 2020 TO 2025.
```{r}
library(forecast)

```

```{r}
# Forecast for a specific country (China)
job_loss_china <- AI_ADOPTION %>%
  filter(Country == "China") %>%
  group_by(Year) %>%
  summarize(mean_job_loss = mean(`Job Loss Due to AI (%)`, na.rm = TRUE)) %>%
  arrange(Year)
# Convert to a time series object
ts_job_loss_china <- ts(job_loss_china$mean_job_loss, start = 2020, end = 2025)

# Fit an ARIMA model 
fit_arima_china <- auto.arima(ts_job_loss_china)
forecast_arima_china <- forecast(fit_arima_china, h = 1) # Forecast for the next 1 year

# Plot the forecast
autoplot(forecast_arima_china) +
  labs(title = "Forecast of Job Loss Due to AI in CHINA",
       x = "Year",
       y = "Mean Job Loss (%)") +
  theme_minimal()

print(forecast_arima_china)

```

The mean job loss (%) is estimated to decrease by 2026 considering the point estimate at around 29% 
