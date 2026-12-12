###### Hat Films CribGuessr analysis ######
# Reads data/cribguessr_rounds.csv (one row per house) and writes:
#   docs/data/rounds.json, docs/data/stats.json  -> used by the GitHub Pages site
#   docs/data/cribguessr_rounds.csv              -> downloadable copy of the data
#   figures/*.png                                -> static versions of the key charts
# Run from anywhere: Rscript R/analysis.R

suppressPackageStartupMessages({
  library(tidyverse)
  library(jsonlite)
  library(scales)
})

root <- if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) &&
            rstudioapi::isAvailable()) {
  dirname(dirname(rstudioapi::getActiveDocumentContext()$path))
} else {
  args <- commandArgs(trailingOnly = FALSE)
  f <- sub("--file=", "", args[grep("--file=", args)])
  if (length(f)) dirname(dirname(normalizePath(f))) else getwd()
}
setwd(root)
dir.create("docs/data", recursive = TRUE, showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

###### Load & derive ######
regions <- tribble(
  ~state, ~abbr, ~region, ~division,
  "Connecticut","CT","Northeast","New England", "Maine","ME","Northeast","New England",
  "Massachusetts","MA","Northeast","New England", "New Hampshire","NH","Northeast","New England",
  "Rhode Island","RI","Northeast","New England", "Vermont","VT","Northeast","New England",
  "New Jersey","NJ","Northeast","Middle Atlantic", "New York","NY","Northeast","Middle Atlantic",
  "Pennsylvania","PA","Northeast","Middle Atlantic",
  "Illinois","IL","Midwest","East North Central", "Indiana","IN","Midwest","East North Central",
  "Michigan","MI","Midwest","East North Central", "Ohio","OH","Midwest","East North Central",
  "Wisconsin","WI","Midwest","East North Central",
  "Iowa","IA","Midwest","West North Central", "Kansas","KS","Midwest","West North Central",
  "Minnesota","MN","Midwest","West North Central", "Missouri","MO","Midwest","West North Central",
  "Nebraska","NE","Midwest","West North Central", "North Dakota","ND","Midwest","West North Central",
  "South Dakota","SD","Midwest","West North Central",
  "Delaware","DE","South","South Atlantic", "Florida","FL","South","South Atlantic",
  "Georgia","GA","South","South Atlantic", "Maryland","MD","South","South Atlantic",
  "North Carolina","NC","South","South Atlantic", "South Carolina","SC","South","South Atlantic",
  "Virginia","VA","South","South Atlantic", "West Virginia","WV","South","South Atlantic",
  "District of Columbia","DC","South","South Atlantic",
  "Alabama","AL","South","East South Central", "Kentucky","KY","South","East South Central",
  "Mississippi","MS","South","East South Central", "Tennessee","TN","South","East South Central",
  "Arkansas","AR","South","West South Central", "Louisiana","LA","South","West South Central",
  "Oklahoma","OK","South","West South Central", "Texas","TX","South","West South Central",
  "Arizona","AZ","West","Mountain", "Colorado","CO","West","Mountain", "Idaho","ID","West","Mountain",
  "Montana","MT","West","Mountain", "Nevada","NV","West","Mountain", "New Mexico","NM","West","Mountain",
  "Utah","UT","West","Mountain", "Wyoming","WY","West","Mountain",
  "Alaska","AK","West","Pacific", "California","CA","West","Pacific", "Hawaii","HI","West","Pacific",
  "Oregon","OR","West","Pacific", "Washington","WA","West","Pacific"
)

tier_breaks <- c(0, 2e5, 4e5, 6e5, 1e6, 2e6, Inf)
tier_labels <- c("<$200k", "$200k–400k", "$400k–600k", "$600k–1M", "$1M–2M", "$2M+")

# Assemble the tidy file from the hand transcription + episode metadata
episodes <- read_csv("data/episodes.csv", show_col_types = FALSE)
raw <- read_csv("data/rounds_raw.csv", show_col_types = FALSE,
                col_types = cols(address = "c", notes = "c"))
assembled <- raw %>%
  left_join(episodes %>% select(episode, video_id, title, upload_date, state), by = "episode") %>%
  mutate(game = ceiling(round / 5), round_in_game = (round - 1) %% 5 + 1) %>%
  select(episode, video_id, title, upload_date, state, game, round, round_in_game,
         reveal_s, guess, actual, points, address, beds, baths, sqft, notes) %>%
  arrange(episode, round)
stopifnot(!any(is.na(assembled$state)), !any(is.na(assembled$guess)),
          !any(is.na(assembled$actual)), !any(is.na(assembled$points)))
write_csv(assembled, "data/cribguessr_rounds.csv", na = "")

df <- read_csv("data/cribguessr_rounds.csv", show_col_types = FALSE) %>%
  mutate(upload_date = as.Date(upload_date)) %>%
  left_join(regions, by = "state") %>%
  arrange(episode, round) %>%
  mutate(
    ratio       = guess / actual,              # 1.25 = guessed 25% too high
    log2_ratio  = log2(ratio),                 # symmetric: +1 = 2x too high, -1 = half
    pct_err     = ratio - 1,
    abs_pct_err = abs(pct_err),
    abs_log2    = abs(log2_ratio),
    over        = guess > actual,
    tier        = cut(actual, tier_breaks, tier_labels, right = FALSE),
    order_overall = row_number()
  )

stopifnot(!any(is.na(df$region)))

###### Overall ######
overall <- list(
  n_rounds    = nrow(df),
  n_episodes  = n_distinct(df$episode),
  n_states    = n_distinct(df$state),
  first_date  = min(df$upload_date), last_date = max(df$upload_date),
  mean_points = mean(df$points),
  total_points = sum(df$points),
  median_abs_pct_err = median(df$abs_pct_err),
  within_10   = mean(df$abs_pct_err <= .10),
  within_25   = mean(df$abs_pct_err <= .25),
  zero_point_rounds = sum(df$points == 0),
  share_over  = mean(df$over),
  median_ratio = median(df$ratio),
  geo_mean_ratio = 2^mean(df$log2_ratio),
  best  = df %>% slice_max(points, n = 1, with_ties = FALSE) %>% select(state, round, guess, actual, points),
  worst = df %>% slice_max(abs_log2, n = 1, with_ties = FALSE) %>% select(state, round, guess, actual, points)
)

###### Guess vs actual: regressions ######
fit_loglog <- lm(log10(guess) ~ log10(actual), data = df)
fit_lin    <- lm(guess ~ actual, data = df)
ci_slope   <- confint(fit_loglog)[2, ]
# Bias vs price: does the error drift with price? (regression-to-the-mean check)
fit_bias   <- lm(log2_ratio ~ log10(actual), data = df)
b <- coef(fit_bias)
breakeven  <- 10^(-b[1] / b[2])   # price where the fitted bias is zero

regression <- list(
  loglog = list(intercept = coef(fit_loglog)[[1]], slope = coef(fit_loglog)[[2]],
                slope_lo = ci_slope[[1]], slope_hi = ci_slope[[2]],
                r2 = summary(fit_loglog)$r.squared,
                p_slope_vs_1 = 2 * pt(-abs((coef(fit_loglog)[[2]] - 1) /
                                             summary(fit_loglog)$coef[2, 2]), fit_loglog$df.residual)),
  linear = list(intercept = coef(fit_lin)[[1]], slope = coef(fit_lin)[[2]],
                r2 = summary(fit_lin)$r.squared),
  pearson_log = cor(log10(df$guess), log10(df$actual)),
  spearman    = cor(df$guess, df$actual, method = "spearman"),
  bias = list(intercept = b[[1]], slope = b[[2]], r2 = summary(fit_bias)$r.squared,
              p = summary(fit_bias)$coef[2, 4], breakeven = breakeven[[1]])
)

###### Price tiers ######
tiers <- df %>%
  group_by(tier) %>%
  summarise(n = n(), mean_points = mean(points),
            median_ratio = median(ratio), geo_mean_ratio = 2^mean(log2_ratio),
            share_over = mean(over), median_abs_pct_err = median(abs_pct_err),
            .groups = "drop")

###### Regions & states ######
kw_region <- kruskal.test(points ~ factor(region), data = df)
region_tbl <- df %>%
  group_by(region) %>%
  summarise(n = n(), states = n_distinct(state), mean_points = mean(points),
            se_points = sd(points) / sqrt(n()),
            median_abs_pct_err = median(abs_pct_err),
            geo_mean_ratio = 2^mean(log2_ratio), share_over = mean(over),
            median_actual = median(actual), .groups = "drop") %>%
  arrange(desc(mean_points))
division_tbl <- df %>%
  group_by(region, division) %>%
  summarise(n = n(), states = n_distinct(state), mean_points = mean(points),
            median_abs_pct_err = median(abs_pct_err),
            geo_mean_ratio = 2^mean(log2_ratio), .groups = "drop") %>%
  arrange(desc(mean_points))
state_tbl <- df %>%
  group_by(state, abbr, region) %>%
  summarise(n = n(), episodes = n_distinct(episode), mean_points = mean(points),
            total_points = sum(points), median_abs_pct_err = median(abs_pct_err),
            geo_mean_ratio = 2^mean(log2_ratio), median_actual = median(actual),
            .groups = "drop") %>%
  arrange(desc(mean_points))

###### Learning over time ######
ep_tbl <- df %>%
  group_by(episode, video_id, title, upload_date, state, abbr) %>%
  summarise(n = n(), mean_points = mean(points), total_points = sum(points),
            median_abs_pct_err = median(abs_pct_err), .groups = "drop")
fit_ep      <- lm(points ~ episode, data = df)          # across the series (house level)
fit_ep_err  <- lm(abs_log2 ~ episode, data = df)
fit_ep_mean <- lm(mean_points ~ episode, data = ep_tbl) # per-episode averages
sp_ep       <- suppressWarnings(cor.test(ep_tbl$episode, ep_tbl$mean_points, method = "spearman"))
half <- df %>% mutate(half = if_else(episode <= median(unique(episode)), "First half", "Second half")) %>%
  group_by(half) %>% summarise(n = n(), mean_points = mean(points),
                               median_abs_pct_err = median(abs_pct_err), .groups = "drop")
wt_half <- wilcox.test(points ~ half,
  data = df %>% mutate(half = episode <= median(unique(episode))))

# Within an episode: round 1..5, controlling for which episode it is
# Maryland played two games, so use the round within each 5-house game
round_tbl <- df %>%
  group_by(round = round_in_game) %>%
  summarise(n = n(), mean_points = mean(points), se = sd(points) / sqrt(n()),
            median_abs_pct_err = median(abs_pct_err), geo_mean_ratio = 2^mean(log2_ratio),
            .groups = "drop")
fit_round   <- lm(points ~ round_in_game + factor(episode), data = df)
fit_round_e <- lm(abs_log2 ~ round_in_game + factor(episode), data = df)

trend <- list(
  episode = list(slope = coef(fit_ep)[["episode"]], p = summary(fit_ep)$coef["episode", 4],
                 r2 = summary(fit_ep)$r.squared, intercept = coef(fit_ep)[[1]]),
  episode_err = list(slope = coef(fit_ep_err)[["episode"]], p = summary(fit_ep_err)$coef["episode", 4]),
  episode_mean = list(slope = coef(fit_ep_mean)[["episode"]], intercept = coef(fit_ep_mean)[[1]],
                      p = summary(fit_ep_mean)$coef["episode", 4], r2 = summary(fit_ep_mean)$r.squared,
                      spearman = unname(sp_ep$estimate), spearman_p = sp_ep$p.value),
  halves = half, halves_p = wt_half$p.value,
  round = list(slope = coef(fit_round)[["round_in_game"]], p = summary(fit_round)$coef["round_in_game", 4],
               err_slope = coef(fit_round_e)[["round_in_game"]], err_p = summary(fit_round_e)$coef["round_in_game", 4])
)

###### Write JSON for the site ######
stats <- list(
  generated = format(Sys.Date()),
  overall = overall, regression = regression, tiers = tiers,
  regions = region_tbl, divisions = division_tbl, kruskal_region_p = kw_region$p.value,
  states = state_tbl, episodes = ep_tbl, rounds = round_tbl, trend = trend
)
write_json(stats, "docs/data/stats.json", auto_unbox = TRUE, digits = NA, pretty = TRUE, na = "null")
write_json(df %>% select(episode, video_id, title, upload_date, state, abbr, region, division, game, round, round_in_game,
                         reveal_s, guess, actual, points, address, beds, baths, sqft, notes,
                         ratio, log2_ratio, tier),
           "docs/data/rounds.json", digits = NA, na = "null")
file.copy("data/cribguessr_rounds.csv", "docs/data/cribguessr_rounds.csv", overwrite = TRUE)

###### Static figures (ggplot) ######
ink <- "#191919"; ink2 <- "#666666"; blue <- "#257de0"; orange <- "#f47230"; red <- "#ec4647"
theme_cg <- function() {
  theme_minimal(base_size = 13) +
    theme(text = element_text(color = ink), plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(color = ink2), axis.text = element_text(color = ink2),
          panel.grid.minor = element_blank(), panel.grid.major = element_line(color = "#e7e7e7"))
}
dollar_k <- label_dollar(scale_cut = cut_short_scale())
brks <- c(5e4, 1e5, 2e5, 5e5, 1e6, 2e6, 5e6)

p1 <- ggplot(df, aes(actual, guess)) +
  geom_abline(slope = 1, intercept = 0, linetype = 2, color = ink2) +
  geom_smooth(method = "lm", formula = y ~ x, color = orange, fill = orange, alpha = .15) +
  geom_point(color = blue, alpha = .75, size = 2.4) +
  scale_x_log10(labels = dollar_k, breaks = brks) + scale_y_log10(labels = dollar_k, breaks = brks) +
  labs(title = "Hat Films' guess vs. actual listing price",
       subtitle = sprintf("log–log scale · dashed = perfect guess · R² = %.2f, slope = %.2f (n = %d)",
                          regression$loglog$r2, regression$loglog$slope, nrow(df)),
       x = "Actual listing price", y = "Hat Films guess") + theme_cg()
ggsave("figures/guess_vs_actual_loglog.png", p1, width = 8, height = 6, dpi = 300, bg = "white")

p2 <- ggplot(df, aes(actual, ratio)) +
  geom_hline(yintercept = 1, linetype = 2, color = ink2) +
  geom_smooth(method = "lm", formula = y ~ x, color = orange, fill = orange, alpha = .15) +
  geom_point(aes(color = over), alpha = .8, size = 2.4, show.legend = FALSE) +
  scale_color_manual(values = c(`TRUE` = red, `FALSE` = blue)) +
  scale_x_log10(labels = dollar_k, breaks = brks) +
  scale_y_continuous(trans = "log2", labels = function(x) paste0(round(x, 2), "×"),
                     breaks = c(.25, .5, 1, 2, 4)) +
  labs(title = "They overprice cheap houses and underprice expensive ones",
       subtitle = sprintf("Guess ÷ actual vs. price · fitted bias crosses zero at %s · R² = %.2f, p = %s",
                          dollar(regression$bias$breakeven, accuracy = 1000), regression$bias$r2,
                          format.pval(regression$bias$p, digits = 2)),
       x = "Actual listing price", y = "Guess ÷ actual (log scale)") + theme_cg()
ggsave("figures/bias_by_price.png", p2, width = 8, height = 6, dpi = 300, bg = "white")

p3 <- ggplot(ep_tbl, aes(episode, mean_points)) +
  geom_smooth(method = "lm", formula = y ~ x, color = orange, fill = orange, alpha = .15) +
  geom_line(color = "#c2c2c2") + geom_point(color = blue, size = 2.6) +
  geom_text(aes(label = abbr), vjust = -1, size = 3, color = ink2) +
  scale_y_continuous(limits = c(0, 1000)) +
  labs(title = "Average points per episode",
       subtitle = sprintf("Slope = %+.1f points/episode, R² = %.2f, p = %s",
                          trend$episode_mean$slope, trend$episode_mean$r2,
                          format.pval(trend$episode_mean$p, digits = 2)),
       x = "Episode #", y = "Mean points (of 1000)") + theme_cg()
ggsave("figures/points_over_time.png", p3, width = 9, height = 5, dpi = 300, bg = "white")

p4 <- region_tbl %>% mutate(region = fct_reorder(region, mean_points)) %>%
  ggplot(aes(mean_points, region)) +
  geom_errorbarh(aes(xmin = mean_points - 1.96 * se_points, xmax = mean_points + 1.96 * se_points),
                 height = 0, color = ink2) +
  geom_point(color = blue, size = 3.5) +
  geom_text(aes(label = sprintf("%.0f  (n=%d)", mean_points, n)), vjust = -1.1, size = 3.5) +
  scale_x_continuous(limits = c(0, 1000)) +
  labs(title = "Average points by Census region", subtitle = "Bars = 95% CI",
       x = "Mean points (of 1000)", y = NULL) + theme_cg()
ggsave("figures/points_by_region.png", p4, width = 8, height = 4.5, dpi = 300, bg = "white")

cat("\nDone:", nrow(df), "rounds across", overall$n_episodes, "episodes.\n")
cat(sprintf("log-log R2 = %.3f | slope = %.3f [%.3f, %.3f] | linear R2 = %.3f\n",
            regression$loglog$r2, regression$loglog$slope, ci_slope[1], ci_slope[2], regression$linear$r2))
cat(sprintf("bias slope = %.3f (p = %.3g), breakeven = $%s\n", b[2], regression$bias$p, comma(breakeven)))
cat(sprintf("episode trend: %+.2f pts/episode (p = %.3g); round trend: %+.2f pts/round (p = %.3g)\n",
            trend$episode$slope, trend$episode$p, trend$round$slope, trend$round$p))
print(region_tbl); print(tiers); print(round_tbl)
