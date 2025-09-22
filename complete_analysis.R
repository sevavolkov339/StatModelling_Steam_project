#steam games analysis for applied statistical modelling assignment
#student: [your name]
#course: applied statistical modelling
#date: december 2024

#load libraries
library(tidyverse)
library(ggplot2)
library(corrplot)
library(car)
library(broom)
library(gridExtra)
library(psych)
library(ggpubr)
library(lmtest)

#set working directory
setwd("C:/ДляУника/StatisticalModelling_Steam_Project")

#set locale to english for month names
Sys.setlocale("LC_TIME", "en_US.UTF-8")

#load dataset
steam_data <- read.csv("Steam_2024_bestRevenue_1500.csv", stringsAsFactors = FALSE)

#remove hobbyist publisher class (only 1 game)
steam_data <- steam_data %>%
  filter(publisherClass != "Hobbyist")

#check data
cat("Dataset loaded with", nrow(steam_data), "games and", ncol(steam_data), "variables\n")
cat("Publisher classes in data:", unique(steam_data$publisherClass), "\n")
cat("Missing review scores:", sum(is.na(steam_data$reviewScore)), "out of", nrow(steam_data), "\n")

#data cleaning
steam_data$releaseDate <- as.Date(steam_data$releaseDate, format = "%d-%m-%Y")
steam_data$revenuePerCopy <- steam_data$revenue / steam_data$copiesSold

#create price categories
steam_data$priceCategory <- ifelse(steam_data$price == 0, "Free",
                                  ifelse(steam_data$price < 20, "Low",
                                        ifelse(steam_data$price < 40, "Medium",
                                              ifelse(steam_data$price < 60, "High", "Premium"))))

#create review categories
steam_data$reviewCategory <- ifelse(steam_data$reviewScore == 0, "No Reviews",
                                   ifelse(steam_data$reviewScore < 50, "Poor",
                                         ifelse(steam_data$reviewScore < 70, "Average",
                                               ifelse(steam_data$reviewScore < 85, "Good", "Excellent"))))

#extract release month
steam_data$releaseMonth <- format(steam_data$releaseDate, "%B")

#convert to factor
steam_data$publisherClass <- as.factor(steam_data$publisherClass)

#handle missing review scores
steam_data$reviewScore[steam_data$reviewScore == 0] <- NA

#descriptive statistics
numerical_vars <- steam_data[, c("revenue", "copiesSold", "price", "avgPlaytime", "reviewScore", "revenuePerCopy")]
summary(numerical_vars)

#categorical distributions
table(steam_data$publisherClass)
table(steam_data$priceCategory)
table(steam_data$reviewCategory, useNA = "ifany")

#hypothesis testing

#h1: anova for publisher class
revenue_anova <- aov(revenue ~ publisherClass, data = steam_data)
summary(revenue_anova)

#post-hoc test
tukey_results <- TukeyHSD(revenue_anova)
tukey_results

#effect size
eta_squared <- summary(revenue_anova)[[1]][["Sum Sq"]][1] / 
               sum(summary(revenue_anova)[[1]][["Sum Sq"]])
eta_squared

#h2: correlation between review score and revenue
cor_test <- cor.test(steam_data$reviewScore, steam_data$revenue, 
                     use = "complete.obs", method = "pearson")
cor_test

#h3: correlation between price and sales volume
price_sales_cor <- cor.test(steam_data$price, steam_data$copiesSold, 
                           method = "pearson")
price_sales_cor

#price analysis
price_analysis <- steam_data %>%
  group_by(priceCategory) %>%
  summarise(
    mean_revenue = mean(revenue, na.rm = TRUE),
    mean_copies = mean(copiesSold, na.rm = TRUE),
    mean_price = mean(price, na.rm = TRUE),
    n_games = n()
  )
price_analysis

#h4: correlation between playtime and review score
playtime_review_cor <- cor.test(steam_data$avgPlaytime, steam_data$reviewScore, 
                               use = "complete.obs", method = "pearson")
playtime_review_cor

#h5: anova for release month
month_anova <- aov(revenue ~ releaseMonth, data = steam_data)
summary(month_anova)

#monthly summary
monthly_summary <- steam_data %>%
  group_by(releaseMonth) %>%
  summarise(
    mean_revenue = mean(revenue, na.rm = TRUE),
    median_revenue = median(revenue, na.rm = TRUE),
    n_games = n()
  ) %>%
  arrange(desc(mean_revenue))
monthly_summary

#regression analysis
regression_model <- lm(revenue ~ price + copiesSold + avgPlaytime + 
                      reviewScore + publisherClass, 
                      data = steam_data)

summary(regression_model)

#model diagnostics
shapiro_test <- shapiro.test(residuals(regression_model))
shapiro_test$p.value

bp_test <- bptest(regression_model)
bp_test$p.value

vif_values <- vif(regression_model)
vif_values

confint(regression_model)

#results summary
publisher_analysis <- steam_data %>%
  group_by(publisherClass) %>%
  summarise(
    mean_revenue = mean(revenue, na.rm = TRUE),
    median_revenue = median(revenue, na.rm = TRUE),
    mean_price = mean(price, na.rm = TRUE),
    mean_review_score = mean(reviewScore, na.rm = TRUE),
    n_games = n()
  ) %>%
  arrange(desc(mean_revenue))
publisher_analysis

revenue_per_copy_analysis <- steam_data %>%
  group_by(priceCategory) %>%
  summarise(
    mean_revenue_per_copy = mean(revenuePerCopy, na.rm = TRUE),
    mean_total_revenue = mean(revenue, na.rm = TRUE),
    mean_copies_sold = mean(copiesSold, na.rm = TRUE),
    n_games = n()
  ) %>%
  arrange(desc(mean_revenue_per_copy))
revenue_per_copy_analysis

#significance summary
significance_summary <- data.frame(
  Hypothesis = c("H1: Publisher Class", "H2: Review-Revenue", "H3: Price-Sales", 
                "H4: Playtime-Review", "H5: Release Month"),
  Test = c("ANOVA", "Correlation", "Correlation", "Correlation", "ANOVA"),
  p_value = c(summary(revenue_anova)[[1]][["Pr(>F)"]][1], 
              cor_test$p.value, 
              price_sales_cor$p.value, 
              playtime_review_cor$p.value, 
              summary(month_anova)[[1]][["Pr(>F)"]][1]),
  Significant = c(summary(revenue_anova)[[1]][["Pr(>F)"]][1] < 0.05,
                 cor_test$p.value < 0.05,
                 price_sales_cor$p.value < 0.05,
                 playtime_review_cor$p.value < 0.05,
                 summary(month_anova)[[1]][["Pr(>F)"]][1] < 0.05)
)
significance_summary

#visualizations

#box plot for revenue by publisher class
p1 <- ggplot(steam_data, aes(x = publisherClass, y = revenue, fill = publisherClass)) +
  geom_boxplot(alpha = 0.7) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(title = "Revenue Distribution by Publisher Class",
       x = "Publisher Class", 
       y = "Revenue ($)") +
  theme_minimal() +
  theme(legend.position = "none")
print(p1)

#scatter plot for price vs revenue
p2 <- ggplot(steam_data, aes(x = price, y = revenue, color = publisherClass)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE) +
  scale_y_continuous(labels = scales::dollar_format()) +
  scale_x_continuous(labels = scales::dollar_format()) +
  labs(title = "Price vs Revenue by Publisher Class",
       x = "Price ($)", 
       y = "Revenue ($)",
       color = "Publisher Class") +
  theme_minimal()
print(p2)

#histogram for review scores
p3 <- ggplot(steam_data, aes(x = reviewScore)) +
  geom_histogram(bins = 30, fill = "skyblue", alpha = 0.7, na.rm = TRUE) +
  labs(title = "Distribution of Review Scores",
       x = "Review Score", 
       y = "Frequency") +
  theme_minimal()
print(p3)

#correlation matrix
cor_vars <- steam_data %>%
  select(revenue, copiesSold, price, avgPlaytime, reviewScore) %>%
  na.omit()

cor_matrix <- cor(cor_vars)
corrplot(cor_matrix, method = "color", type = "upper", 
         addCoef.col = "black", tl.cex = 0.8, number.cex = 0.8)

#review score vs revenue scatter plot
p5 <- ggplot(steam_data, aes(x = reviewScore, y = revenue)) +
  geom_point(alpha = 0.6, na.rm = TRUE) +
  geom_smooth(method = "lm", se = TRUE, color = "red", na.rm = TRUE) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(title = paste("Review Score vs Revenue (r =", 
                     round(cor_test$estimate, 3), ")"),
       x = "Review Score", 
       y = "Revenue ($)") +
  theme_minimal()
print(p5)

#model diagnostic plots
par(mfrow = c(2, 2))
plot(regression_model)
par(mfrow = c(1, 1))