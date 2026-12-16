# ==============================================================================
# Title:       PC25 Week 17 Final Project - Industry Analytics & Predictive System
# Author:      Ariel Clemence Arcangel Prado (Group 01 — PC25)
# Section:     PC25 (R Language w/Lab)
# Date:        2026-12-16
# Purpose:     End-to-end reproducible R pipeline on 05_Cleaned_Dataset.csv
#              (Completed USD orders from ecommerce_sales_customer_analytics_150k).
# ==============================================================================

required_pkgs <- c("dplyr", "ggplot2", "car", "pROC")
for (pkg in required_pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

set.seed(2026)
data_path <- "data/processed/05_Cleaned_Dataset.csv"
if (!file.exists(data_path)) data_path <- "05_Cleaned_Dataset.csv"
if (!file.exists(data_path)) stop("Dataset 05_Cleaned_Dataset.csv not found.")

orders <- read.csv(data_path, stringsAsFactors = FALSE) %>%
  mutate(
    order_date      = as.Date(order_date),
    shipping_method = factor(shipping_method, levels = c("Standard", "Express", "Economy", "Same Day")),
    sales_channel   = factor(sales_channel, levels = c("Website", "Mobile App", "Marketplace", "Social Media")),
    is_delayed      = as.integer(is_delayed)
  )

cat(sprintf("Rows: %d | Duplicates: %d | Missing: %d | Delayed Rate: %.2f%%\n",
            nrow(orders), sum(duplicated(orders)), sum(is.na(orders)),
            mean(orders$is_delayed) * 100))

# 1. One-Way ANOVA & Type II ANCOVA (controlling for estimated_delivery_days)
print(summary(aov(delivery_days ~ shipping_method, data = orders)))
ancova_mod <- lm(delivery_days ~ shipping_method + estimated_delivery_days, data = orders)
print(car::Anova(ancova_mod, type = "II"))

# 2. Multiple Linear Regression (Net Sales USD) & VIF
ols_mod <- lm(net_sales ~ quantity + discount_amount + shipping_cost + shipping_method + sales_channel,
              data = orders)
print(summary(ols_mod))
print(car::vif(ols_mod))

# 3. Binary Logistic Regression (70/30 Stratified Train/Test Split)
set.seed(2026)
idx_1 <- which(orders$is_delayed == 1)
idx_0 <- which(orders$is_delayed == 0)
tr_idx <- c(sample(idx_1, floor(0.7 * length(idx_1))), sample(idx_0, floor(0.7 * length(idx_0))))
train_df <- orders[tr_idx, ]
test_df  <- orders[-tr_idx, ]

logit_mod <- glm(is_delayed ~ estimated_delivery_days + quantity + shipping_cost + shipping_method,
                 data = train_df, family = binomial())
print(round(exp(coef(logit_mod)), 3))
prob_te <- predict(logit_mod, newdata = test_df, type = "response")
pred_te <- ifelse(prob_te >= 0.50, 1, 0)
cm <- table(
  Actual = factor(test_df$is_delayed, levels = c(0, 1)),
  Predicted = factor(pred_te, levels = c(0, 1))
)
print(cm)
acc  <- sum(diag(cm)) / sum(cm)
prec <- ifelse(sum(cm[, "1"]) > 0, cm["1", "1"] / sum(cm[, "1"]), 0)
rec  <- ifelse(sum(cm["1", ]) > 0, cm["1", "1"] / sum(cm["1", ]), 0)
f1   <- ifelse((prec + rec) > 0, 2 * prec * rec / (prec + rec), 0)
auc  <- as.numeric(pROC::auc(test_df$is_delayed, prob_te))
cat(sprintf("Acc: %.4f | Prec: %.4f | Rec: %.4f | F1: %.4f | AUC: %.4f\n", acc, prec, rec, f1, auc))

# 4. Monthly Time-Series (60 Months: Jan 2021 - Dec 2025; 12-Month Holdout = Jan - Dec 2025)
ts_df <- orders %>%
  mutate(ym = as.Date(format(order_date, "%Y-%m-01"))) %>%
  group_by(ym) %>%
  summarise(sales_k = sum(net_sales) / 1000, .groups = "drop") %>%
  arrange(ym) %>%
  mutate(t = row_number(), sin12 = sin(2*pi*t/12), cos12 = cos(2*pi*t/12),
         q4 = ifelse(as.integer(format(ym, "%m")) %in% c(11, 12), 1, 0))

tr_ts <- ts_df[1:48, ]
te_ts <- ts_df[49:60, ]
ts_fit <- lm(sales_k ~ t + sin12 + cos12 + q4, data = tr_ts)
fc_ts  <- predict(ts_fit, newdata = te_ts, interval = "prediction")[, "fit"]
rmse_ts <- sqrt(mean((te_ts$sales_k - fc_ts)^2))
mape_ts <- mean(abs((te_ts$sales_k - fc_ts) / te_ts$sales_k)) * 100
cat(sprintf("Holdout RMSE: USD %.2fk | MAPE: %.2f%%\n", rmse_ts, mape_ts))
