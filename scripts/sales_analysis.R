# ==============================
# 1. LIBRARIES
# ==============================

library(dplyr)
library(ggplot2)
library(lubridate)
library(readxl)
library(janitor)
library(zoo)

# ==============================
# 2. LOAD DATA
# ==============================

sales <- read_excel("data/superstore_dataset.xls")

sales <- clean_names(sales)

# Date handling
sales$order_date <- as.Date(sales$order_date, format="%m/%d/%Y")

sales$Year  <- year(sales$order_date)
sales$Month <- month(sales$order_date, label = TRUE)

# Profit margin
sales$profit_margin <- sales$profit / sales$sales

# ==============================
# 3. EXECUTIVE KPIs
# ==============================

total_sales      <- sum(sales$sales)
total_profit     <- sum(sales$profit)
total_orders     <- n_distinct(sales$order_id)
total_customers  <- n_distinct(sales$customer_id)
overall_margin   <- total_profit / total_sales

kpi_summary <- data.frame(
  Total_Sales = total_sales,
  Total_Profit = total_profit,
  Profit_Margin = overall_margin,
  Total_Orders = total_orders,
  Total_Customers = total_customers
)

print(kpi_summary)

# ==============================
# 4. YEARLY SALES TREND
# ==============================

yearly_sales <- sales %>%
  group_by(Year) %>%
  summarise(
    total_sales = sum(sales),
    total_profit = sum(profit),
    .groups = "drop"
  ) %>%
  arrange(Year)

yearly_sales$ma_2 <- zoo::rollmean(yearly_sales$total_sales,
                                   k = 2,
                                   fill = NA,
                                   align = "right")


ggplot(yearly_sales, aes(x = Year)) +
  geom_line(aes(y = total_sales), linewidth = 1) +
  geom_point(aes(y = total_sales), size = 2) +
  geom_line(aes(y = ma_2), linetype = "dashed") +
  labs(title = "Yearly Sales Trend with Moving Average",
       x = "Year",
       y = "Total Sales") +
  theme_minimal()

# ==============================
# 5. CATEGORY PERFORMANCE
# ==============================

category_sales <- sales %>%
  group_by(category) %>%
  summarise(
    total_sales = sum(sales),
    total_profit = sum(profit),
    avg_margin = mean(profit_margin, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(category_sales,
       aes(x = reorder(category, total_sales),
           y = total_sales,
           fill = category)) +
  geom_bar(stat = "identity") +
  labs(title = "Sales by Category",
       x = "Category",
       y = "Total Sales") +
  theme_minimal() +
  theme(legend.position = "none")

# ==============================
# 6. PROFITABILITY MATRIX
# ==============================

ggplot(category_sales,
       aes(x = total_sales,
           y = total_profit,
           label = category)) +
  geom_point(size = 4) +
  geom_text(vjust = -1) +
  labs(title = "Category Profitability Matrix",
       x = "Total Sales",
       y = "Total Profit") +
  theme_minimal()

# ==============================
# 7. REGION PERFORMANCE
# ==============================

region_summary <- sales %>%
  group_by(region) %>%
  summarise(
    revenue = sum(sales),
    profit = sum(profit),
    margin = profit / revenue,
    .groups = "drop"
  ) %>%
  arrange(desc(revenue))

print(region_summary)

# ==============================
# 8. CUSTOMER ANALYSIS
# ==============================

top_customers <- sales %>%
  group_by(customer_name) %>%
  summarise(
    total_sales = sum(sales),
    total_profit = sum(profit),
    orders = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(total_sales)) %>%
  head(10)

print(top_customers)

# ==============================
# 9. DISCOUNT IMPACT ANALYSIS
# ==============================

sales$discount_group <- cut(sales$discount,
                            breaks = c(-Inf, 0, 0.2, 0.4, 0.6, 1),
                            labels = c("No Discount",
                                       "Low",
                                       "Medium",
                                       "High",
                                       "Very High"))

discount_analysis <- sales %>%
  group_by(discount_group) %>%
  summarise(
    avg_margin = mean(profit_margin, na.rm = TRUE),
    total_sales = sum(sales),
    .groups = "drop"
  )

print(discount_analysis)

ggplot(discount_analysis,
       aes(x = discount_group,
           y = avg_margin,
           fill = discount_group)) +
  geom_bar(stat = "identity") +
  labs(title = "Impact of Discount on Profit Margin",
       x = "Discount Level",
       y = "Average Profit Margin") +
  theme_minimal() +
  theme(legend.position = "none")

# ==============================
# 10. CORRELATION ANALYSIS
# ==============================

numeric_sales <- sales %>%
  select(sales, quantity, discount, profit)

cor_matrix <- cor(numeric_sales)

cor_df <- as.data.frame(as.table(cor_matrix))

ggplot(cor_df,
       aes(Var1, Var2, fill = Freq)) +
  geom_tile() +
  geom_text(aes(label = round(Freq, 2))) +
  labs(title = "Correlation Between Sales Metrics",
       x = "",
       y = "") +
  theme_minimal()

# ==============================
# 11. SIMPLE REGRESSION (BI BONUS)
# ==============================

model <- lm(profit ~ sales + discount + quantity, data = sales)
summary(model)




