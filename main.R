# Import and set up
install.packages("tidyverse")
install.packages(c("psych", "GGally", "car", "reshape2", "rstatix"))

library(tidyverse)
library(psych)
library(GGally)
library(car)
library(reshape2)
library(rstatix)

superstore_df <- read_csv("./data/superstore.csv")

# View initial insights
View(superstore_df)
str(superstore_df)

sort(unique(superstore_df$Country))
# Only US

unique(superstore_df$`Product Name`)

# Pre-processing
colSums(is.na(superstore_df))

superstore_df[duplicated(superstore_df)]

sum(duplicated(superstore_df))
# No duplicates

df <- superstore_df %>%
  mutate(Margin = Sales / Profit)

df <- df %>%
  mutate(Profit_z = mean(Profit)/ sd(Profit))

df <- df %>%
  mutate(
    Sales = as.numeric(Sales),
    Quantity = as.numeric(Quantity),
    Discount = as.numeric(Discount),
    Profit = as.numeric(Profit),
    Margin = as.numeric(Margin)
  )

df <- df %>%
  filter(!is.na(Sales) & !is.na(Quantity) & !is.na(Discount) & !is.na(Margin) &
           is.finite(Sales) & is.finite(Quantity) & is.finite(Discount) & is.finite(Margin))

ggplot(superstore_df, aes(x = Sales, y = Profit)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  ggtitle("Scatter plot with trend line")
# Visible outliers, but they are necessary for the business task at hand


# Analysis
View (df)

desc_category <- df %>%
  group_by(Category) %>%
  summarise(
    mean_sales = mean(Sales),
    median_sales = median(Sales),
    sd_sales = sd(Sales),
    mean_profit = mean(Profit),
    median_profit = median(Profit),
    sd_profit = sd(Profit),
    mean_discount = mean(Discount),
    median_discount = median(Discount),
    sd_discount = sd(Discount),
    mean_margin = mean(Margin),
    median_margin = median(Margin),
    sd_margin = sd(Margin)
  )

View(desc_category)

desc_sub_category <- df %>%
  group_by(`Sub-Category`) %>%
  summarise(
    mean_sales = mean(Sales),
    median_sales = median(Sales),
    sd_sales = sd(Sales),
    mean_profit = mean(Profit),
    median_profit = median(Profit),
    sd_profit = sd(Profit),
    mean_discount = mean(Discount),
    median_discount = median(Discount),
    sd_discount = sd(Discount),
    mean_margin = mean(Margin),
    median_margin = median(Margin),
    sd_margin = sd(Margin)
  )

View(desc_sub_category)

desc_region <- df %>%
  group_by(Region) %>%
  summarise(
    mean_sales = mean(Sales),
    median_sales = median(Sales),
    sd_sales = sd(Sales),
    mean_profit = mean(Profit),
    median_profit = median(Profit),
    sd_profit = sd(Profit),
    mean_discount = mean(Discount),
    median_discount = median(Discount),
    sd_discount = sd(Discount),
    mean_margin = mean(Margin),
    median_margin = median(Margin),
    sd_margin = sd(Margin)
  )

View(desc_region)

ggplot(df, aes(x = Category, y = Profit)) +
  geom_boxplot(fill = "steelblue") +
  theme_minimal() +
  labs(title = "Profit Distribution by Category")

ggplot(df, aes(x = Discount, y = Profit)) +
  geom_point(alpha = 0.5) +
  labs(title = "Discount vs Profit")

ggplot(desc_category, aes(x = mean_discount, y = mean_profit, label = Category)) +
  geom_point(size = 3) +
  geom_text(nudge_y = 5, size = 2) +
  labs(title = "Average Profit vs Average Discount by Category", 
       x = "Mean Discount",
       y = "Mean Profit")

# Histogram of Profit
ggplot(df, aes(x = Profit)) +
  geom_histogram(binwidth = 10, fill = "steelblue", color = "black") +
  theme_minimal() +
  labs(title = "Profit distribution")
# Values are too small to see, but the type of distribution is clear if x is
# limited

ggplot(df, aes(x = Profit)) +
  geom_histogram(binwidth = 10, fill = "steelblue", color = "black") +
  theme_minimal() +
  labs(title = "Profit distribution") +
  xlim(-1000, 1000)

high_risk_items <- df %>%
  filter(Discount > 0.25 & Profit < 0) %>%
  select(`Order ID`, Category, `Sub-Category`,`Product Name`, 
         Sales, Quantity, Discount, Profit, Margin)

View(high_risk_items)

nrow(df) - nrow(high_risk_items)
# 9994 is the dataset, 8581 is the data with no high risk items

ggplot(df, aes(x = Region, y = Profit, fill = Region)) +
  geom_boxplot() +
  scale_y_continuous(trans = "pseudo_log") +
  labs(title = "Profit Distribution by Region (log scale)")

ggplot(desc_region, aes(x = mean_discount, y = mean_profit, label = Region)) +
  geom_point(size = 4) +
  geom_text(nudge_y = 1, size = 3) +
  labs(title = "Average Profit vs Discount by Region")

unique(df$Discount)
any(df$Discount < 0 | df$Discount >= 1)
# All values are inside 0 and 1

df <- df %>%
  mutate(discount_band = case_when(
    Discount == 0 ~ "None",
    Discount > 0 & Discount <= 0.1 ~ "Low",
    Discount > 0.1 & Discount <= 0.25 ~ "Medium",
    Discount > 0.25 ~ "High"
  ))

ggplot(df, aes(x = discount_band, y = Profit)) +
  geom_boxplot(fill = "lightblue") +
  theme_minimal() +
  labs(title = "Profit by Discount Band", x = "Discount Band", y = "Profit")
# For the high band, there seems to be more losses when compared to no discounts
# The medium band is almost similar to the no discount, but there can be losses

ggplot(df, aes(x = Discount, y = Sales)) +
  geom_point(alpha = 0.5) +
  labs(title = "Sales vs Discount")

numeric_vars <- df %>%
  select(Sales, Quantity, Discount, Profit, Margin)

cor_matrix <- cor(numeric_vars, use = "complete.obs", method = "pearson")
print(cor_matrix)

GGally::ggcorr(numeric_vars, label = TRUE)

table(df$Category, df$discount_band)
table(df$Region, df$discount_band)

# Df is the degrees of freedom, eg. discount_band has 3, with 4 groups
anova_res <- aov(Profit ~ discount_band, data = df)
summary(anova_res)
# There is significant statistical difference as p is very close to 0

tukey_results <- TukeyHSD(aov(Profit ~ discount_band, data = df))
tukey_results
plot(tukey_results)
# There is significant difference in all of the bands, except the None-Low band

t_test_res <- t_test(
  Profit ~ discount_band,
  data = df %>% filter(discount_band %in% c("None", "High")),
  var.equal = FALSE
)

t_test_res
# This proves that high discounts just don't work for profit as sales have not
# increased
# This likely shows that the store was selling items for clearance
# For an item, to break-even at 80% discount, needs to be sold at 5x the 
# amount invested


lm_model <- lm(Profit ~ Sales + Quantity + Discount + Margin, data = df)
summary(lm_model)
# This shows that profit is largely affected by discount
# Quantity tends to reduce profit, meaning that selling in bulk with discount
# (which is probably how business is done in this scenario) causes a loss
# Sales is on a positive trend, but still affected by discount
# For every 1 unit discount (interpreted as 100%), -$233.6 of profit is lost, 
# meaning that at 10% discount, the store loses $23 on average.

vif(lm_model)
# Predictors are not highly correlated as VIF < 5


ggplot(high_risk_items, aes(x = Discount, y = Profit, color = Category)) +
  geom_point(size = 3) +
  labs(title = "High-Risk Items: Discount vs Profit")

high_risk_adjustments <- high_risk_items %>%
  mutate(
    recommended_max_discount = Discount + Margin,
    recommended_max_discount = pmax(0, recommended_max_discount)
  )

high_risk_adjustments <- high_risk_adjustments %>%
  arrange(Profit)

View(high_risk_adjustments)

high_risk_adjustments_relevant <- high_risk_adjustments %>%
  filter(recommended_max_discount > 0.1 & recommended_max_discount <= 0.25)

View(high_risk_adjustments_relevant)
View(high_risk_adjustments_relevant %>% select(-`Sub-Category`))
# The conclusion is that the Medium discount band is ideal and therefore it 
# should be between 10-25%