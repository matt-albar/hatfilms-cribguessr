###### Libraries START #####

library(rstudioapi)
setwd(dirname(getActiveDocumentContext()$path))

library(tidyverse)
library(readr)
library(viridis)
library(formattable)
library(fs)
library(readxl)
library(janitor)
library(vcd)
library(yarrr)
library(effectsize)
library(extrafont)
library(scales)
library(gt)
###### Libraries END #####

###### Set theme START #####
theme_hatfilms <- function() {
  theme_minimal(base_size = 14)+
    theme(
      text = element_text(family = "Montserrat", color = "black"),
      plot.title = element_text(size = 16, face = "bold"),
      plot.subtitle = element_text(size = 12),
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 12),
      panel.grid.minor = element_blank(),
      legend.position = "bottom"
    )
}
palette_hatfilms <- c(
  "#23AB6C", #dark green
  "#194ED5", #dark blue
  "#EF4235", #red
  "#9AE648", #light green
  "#27D5F0", #electric blue
  "#F0AE10" #orange
)
scale_color_hatfilms <- function(...) {
  scale_color_manual(values = palette_hatfilms, ...)
}
scale_fill_hatfilms <- function(...) {
  scale_fill_manual(values = palette_hatfilms, ...)
}
###### Set theme END #####

###### Data Read and Clean START ######

df <- read_excel("../data/data.xlsx")

# Clean currency columns (remove $ and commas, convert to numeric)
clean_currency <- function(x) {
  as.numeric(gsub("[$,]", "", x))
}

# Adjust names
df <- df %>%
  mutate(actual_price = clean_currency(`Listing Price`),
         pred_price = as.numeric(gsub("[$,]", "", `Group Guess`)),
         abs_error = abs(pred_price - actual_price),
         rel_error = abs_error / actual_price,
         sq_error  = (pred_price - actual_price)^2
         )

# If pred_price is still NA, you must provide/rename the real guess column.
if (all(is.na(df$pred_price))) {
  stop("Please provide a numeric guess column. Rename or create pred_price with numeric values.")
}

mae  <- mean(df$abs_error, na.rm = TRUE)
rmse <- sqrt(mean(df$sq_error, na.rm = TRUE))
mape <- mean(df$rel_error, na.rm = TRUE)

# Simple score (closer => higher)
max_price <- max(df$actual_price, na.rm = TRUE)
df <- df %>% 
  mutate(
    score = pmax(0, (1 - (abs_error / max_price))) * 100
    )

# Quick visuals

# a) Update buckets up to 2M (and beyond, labeled "2M+")
bins <- c(0, 200000, 400000, 600000, 800000, 1000000, 1500000, 2000000, Inf)
labels <- c("<200k","200k-400k","400k-600k","600k-800k","800k-1M","1M-1.5M","1.5M-2M","2M+")
df <- df %>%
  mutate(price_tier = cut(actual_price, breaks = bins, labels = labels, right = FALSE)) %>%
  filter(!is.na(actual_price) & !is.na(pred_price)) %>%
  filter(is.finite(actual_price), is.finite(pred_price)) %>%
  drop_na(actual_price, pred_price)

###### Data Read and Clean END ######

##### Pirate Plot START #####
png("../figures/Score_by_Price_Tier.png", width = 12, height = 6, units = "in", res = 300)
pirateplot(score ~ price_tier, data = df,
           main = "Score by Price Tier",
           xlab = "Price Tier",
           ylab = "Score",
           theme = 3,
           pal = palette_hatfilms)
dev.off()

n_size <- table(df$price_tier)
##### Pirate Plot END #####

##### Actual List Price vs Hat Films Guess < $1M START #####
df_sub <- subset(df, actual_price <= 1e6 & pred_price <= 1e6)

p_zoomed <- ggplot(df_sub, aes(x = actual_price, y = pred_price)) +
  geom_point(alpha = 0.6, size = 2.5, na.rm = TRUE) +              # adjust point size
  geom_smooth(na.rm = TRUE, method = "lm", se = TRUE, color = "blue") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = 2) +
  scale_x_continuous(labels = dollar_format(prefix = "$", scale = 1/1e3, suffix = "k")) +
  scale_y_continuous(labels = dollar_format(prefix = "$", scale = 1/1e3, suffix = "k")) +
  coord_cartesian(xlim = c(0, 1e6), ylim = c(0, 1e6)) +
  labs(
    x = "Actual List Price",
    y = "Hat Films Guess",
    title = "Actual List Price vs Hat Films Guess (≤ $1M)",
    subtitle = "With regression line and 1:1 reference"
  ) +
  theme_hatfilms()

print(p_zoomed)
ggsave("../figures/Actual vs Predicted (zoomed).png", plot = p_zoomed, dpi = 600, width = 8, height = 6)
##### Actual List Price vs Hat Films Guess < $1M END #####

##### Actual List Price vs Hat Films Guess ALL log-log START #####
p <- df %>%
  mutate(
    actual_price_log2 = log2(actual_price),
    pred_price_log2 = log2(pred_price)
  ) %>%
  ggplot(aes(x = actual_price_log2, y = pred_price_log2)) +
  geom_point(alpha = 0.7, size = 2.5) +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = 2) +
  scale_x_continuous(labels = function(x) {
    # convert log2 -> original dollars, then to thousands
    paste0("$", comma(2^x / 1000), "k")
  }, breaks = pretty(df$actual_price_log2, n = 5)) +
  scale_y_continuous(labels = function(y) {
    paste0("$", comma(2^y / 1000), "k")
  }, breaks = pretty(df$pred_price_log2, n = 5)) +
  labs(
    x = "Actual List Price (log2)",
    y = "Hat Films Guess (log2)",
    title = "Actual List Price vs Hat Films Guess",
    subtitle = "With regression line and 1:1 reference"
  ) +
  theme_minimal()

print(p)
ggsave("../figures/Actual vs Predicted ALL.png", plot=last_plot(), dpi=600, width=8, height=6)

cor_res <- cor.test(df$actual_price, df$pred_price, method = "pearson")
print(cor_res)

##### Actual List Price vs Hat Films Guess ALL log-log END #####

##### Summary Table START #####
summary_table <- df %>%
  group_by(State) %>%
  summarize(
    `Total Points` = sum(Points, na.rm = TRUE),
    `Avg. Points` = percent(mean(`Point %`, na.rm = TRUE))
  ) %>%
  ungroup() %>%
  mutate(`Total Points` = comma(`Total Points`))

summary_table %>%
  gt() %>%
  tab_header(title = md("**Hat Films: US Cribguessr Results**"),
             subtitle = md("Points by State"))

##### Summary Table END #####