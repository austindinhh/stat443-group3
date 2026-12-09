library(MASS)
library(faraway)
library(lmtest)
library(dplyr)
library(tidyr)
library(ggplot2)
library(splines)
library(randomForest)

theme_set(theme_minimal(base_size = 11) +
            theme(plot.title = element_text(hjust = 0.5),
                  plot.subtitle = element_text(hjust = 0.5)))

comma_fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
pct_fmt <- function(x) paste0(round(x * 100), "%")

# % change in shares with 95% CI
pct_change <- function(fit, a) {
  b <- coef(fit)[names(a)]
  V <- vcov(fit)[names(a), names(a)]
  est <- sum(a * b)
  se <- sqrt(as.numeric(t(a) %*% V %*% a))
  t_crit <- qt(0.975, df.residual(fit))
  ci <- c(estimate = est, lower = est - t_crit * se, upper = est + t_crit * se)
  round(100 * (exp(ci) - 1), 1)
}


# Data cleaning

raw <- read.csv("data/Group3Data.csv", check.names = FALSE)
names(raw) <- trimws(names(raw))
raw <- rename(raw, self_reference_avg_shares = self_reference_avg_sharess)

cleaning_counts <- function(d) {
  c(original = nrow(d),
    no_text = sum(d$n_tokens_content == 0),
    impossible = sum(d$n_tokens_content > 0 & d$n_unique_tokens > 1),
    blank = sum(is.na(d)),
    analyzed = sum(d$n_tokens_content > 0 & d$n_unique_tokens <= 1))
}
cbind(all = cleaning_counts(raw), tech = cleaning_counts(filter(raw, data_channel_is_tech == 1)))

raw <- mutate(raw, channel = case_when(
  data_channel_is_tech == 1 ~ "Tech",
  data_channel_is_lifestyle == 1 ~ "Lifestyle",
  data_channel_is_entertainment == 1 ~ "Entertainment",
  data_channel_is_bus == 1 ~ "Business",
  data_channel_is_socmed == 1 ~ "Social media",
  data_channel_is_world == 1 ~ "World",
  TRUE ~ "No category"
))

day_names <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")
weekday_cols <- grep("^weekday_is_", names(raw), value = TRUE)

news <- raw |>
  filter(n_tokens_content > 0, n_unique_tokens <= 1) |>
  mutate(
    url_date = as.Date(sub(".*mashable\\.com/(\\d{4}/\\d{2}/\\d{2}).*", "\\1", url),
                       format = "%Y/%m/%d"),
    url_day = as.integer(format(url_date, "%u")),
    weekday = factor(day_names[apply(across(all_of(weekday_cols)), 1, which.max)],
                     levels = day_names),
    date_shift = (as.integer(weekday) - url_day) %% 7,
    weekend = factor(if_else(is_weekend == 1, "Weekend", "Weekday"),
                     levels = c("Weekday", "Weekend")),
    url_is_weekend = as.integer(url_day >= 6),
    quarter = paste(format(url_date, "%Y"), quarters(url_date)),
    log_shares = log(shares),
    img_group = cut(num_imgs, c(-Inf, 0, 1, 3, 10, Inf),
                    labels = c("0", "1", "2-3", "4-10", "11+")),
    vid_group = cut(num_videos, c(-Inf, 0, 1, Inf), labels = c("0", "1", "2+")),
    length_group = cut(n_tokens_content, c(0, 250, 500, 1000, 2000, Inf),
                       labels = c("<250", "250-500", "500-1k", "1k-2k", "2k+")),
    title_tone = case_when(
      title_sentiment_polarity < 0 ~ "Negative",
      title_sentiment_polarity > 0 ~ "Positive",
      TRUE ~ "Neutral"
    ) |> factor(levels = c("Negative", "Neutral", "Positive"))
  )

tech <- filter(news, channel == "Tech")

count(news, channel, sort = TRUE) |> mutate(pct = pct_fmt(n / sum(n)))

# Dataset weekday later than URL date
mean(tech$date_shift > 0)


# Exploratory charts

save_eda <- function(plot, name) {
  ggsave(paste0("figures/eda/", name, "-1.pdf"), plot, width = 7, height = 3.3)
}

p <- count(raw, channel) |>
  mutate(channel = reorder(channel, n)) |>
  ggplot(aes(n, channel, fill = channel == "Tech")) +
  geom_col(width = 0.7) +
  geom_text(aes(label = comma_fmt(n)), hjust = -0.15, size = 3.2) +
  scale_fill_manual(values = c(`TRUE` = "steelblue", `FALSE` = "grey75"), guide = "none") +
  scale_x_continuous(labels = comma_fmt, expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Number of articles", y = NULL, title = "Tech is the second-largest category")
ggsave("figures/eda/channels-1.pdf", p, width = 7, height = 2.6)

plot_median_by <- function(data, group_var, xlab, title) {
  data |>
    group_by({{ group_var }}) |>
    summarise(median_shares = median(shares), n = n()) |>
    ggplot(aes({{ group_var }}, median_shares)) +
    geom_col(fill = "steelblue") +
    geom_text(aes(label = paste0("n = ", comma_fmt(n))), vjust = -0.4, size = 3) +
    scale_y_continuous(labels = comma_fmt, expand = expansion(mult = c(0, 0.1))) +
    labs(x = xlab, y = "Median shares", title = title)
}

med <- median(tech$shares)
top10 <- quantile(tech$shares, 0.90)
summary(tech$shares)
top10
head(sort(tech$shares, decreasing = TRUE), 2)

p <- ggplot(tech, aes(shares)) +
  geom_histogram(aes(fill = shares >= top10), binwidth = 0.05,
                 boundary = log10(top10), colour = "white", linewidth = 0.2) +
  geom_rug(data = filter(tech, shares >= top10), colour = "#C0392B",
           alpha = 0.3, length = unit(0.02, "npc")) +
  geom_vline(xintercept = med, linetype = "dashed", colour = "grey20") +
  geom_vline(xintercept = top10, linetype = "dashed", colour = "#C0392B") +
  annotate("text", x = med, y = Inf, vjust = 1.5, hjust = 1.05,
           label = paste0("Median = ", comma_fmt(med)), size = 3.5) +
  annotate("text", x = top10, y = Inf, vjust = 1.5, hjust = -0.05,
           label = paste0("Top 10% start at ", comma_fmt(top10)),
           colour = "#C0392B", size = 3.5) +
  scale_x_log10(breaks = c(10, 100, 1000, 1e4, 1e5, 1e6),
                labels = c("10", "100", "1K", "10K", "100K", "1M")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  scale_fill_manual(values = c(`FALSE` = "#5D8AA8", `TRUE` = "#C0392B"),
                    labels = c("Bottom 90%", "Top 10% most shared"), name = NULL) +
  labs(title = "How many times are tech articles shared?",
       subtitle = paste0(comma_fmt(nrow(tech)),
                         " tech articles after cleaning (x-axis on log scale)"),
       x = "Number of shares (log scale)", y = "Number of articles") +
  theme(legend.position = "top")
save_eda(p, "shares-dist")

tech |>
  select(num_imgs, num_videos, num_hrefs, num_self_hrefs, n_tokens_content,
         global_sentiment_polarity, title_sentiment_polarity) |>
  pivot_longer(everything(), names_to = "feature") |>
  group_by(feature) |>
  summarise(median = median(value), mean = round(mean(value), 2), max = max(value),
            pct_zero = pct_fmt(mean(value == 0)))

tech |>
  group_by(weekday) |>
  summarise(articles = n(), median_shares = median(shares))
pct_fmt(mean(tech$weekend == "Weekend"))

save_eda(plot_median_by(tech, weekday, "Day published",
                        "Weekend tech articles get more shares"), "day-median")

p <- ggplot(tech, aes(weekday, shares)) +
  geom_boxplot(fill = "lightsteelblue", outlier.alpha = 0.1) +
  scale_y_log10(labels = comma_fmt) +
  labs(x = "Day published", y = "Shares (log)",
       title = "On weekends the whole distribution shifts up")
save_eda(p, "day-box")

save_eda(plot_median_by(tech, img_group, "Number of images",
                        "More images line up with slightly more shares"), "images")
save_eda(plot_median_by(tech, vid_group, "Number of videos",
                        "Articles with videos get more shares"), "videos")

# Blank out cells with under 20 articles
p <- tech |>
  group_by(weekday, img_group) |>
  summarise(median_shares = median(shares), n = n(), .groups = "drop") |>
  mutate(median_shares = ifelse(n < 20, NA, median_shares),
         weekday = factor(weekday, levels = rev(levels(weekday)))) |>
  ggplot(aes(img_group, weekday, fill = median_shares)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = ifelse(is.na(median_shares), "",
                               paste0(comma_fmt(median_shares), "\nn=", n))), size = 2.6) +
  scale_fill_gradient(low = "white", high = "steelblue", labels = comma_fmt,
                      na.value = "grey90", name = "Median\nshares") +
  labs(x = "Number of images", y = NULL,
       title = "The day matters more than the image count",
       subtitle = "Each cell: median shares, with number of articles (n) below")
save_eda(p, "images-by-day")

save_eda(plot_median_by(tech, length_group, "Words in the article",
                        "Longer tech articles get somewhat more shares"), "length")

p <- tech |>
  mutate(link_group = cut(num_hrefs, c(-Inf, 4, 8, 15, 30, Inf),
                          labels = c("0-4", "5-8", "9-15", "16-30", "31+"))) |>
  plot_median_by(link_group, "Number of links",
                 "Articles with more links get somewhat more shares")
save_eda(p, "links")

pct_fmt(mean(tech$title_tone == "Neutral"))

save_eda(plot_median_by(tech, title_tone, "Headline tone",
                        "Negative headlines do slightly worse"), "title-tone")

p <- tech |>
  mutate(tone_group = cut(global_sentiment_polarity, c(-Inf, 0.05, 0.10, 0.15, 0.20, Inf),
                          labels = c("Under 0.05", "0.05-0.10", "0.10-0.15",
                                     "0.15-0.20", "Over 0.20"))) |>
  plot_median_by(tone_group, "Article tone (higher = more positive)",
                 "More positive articles get slightly fewer shares")
save_eda(p, "article-tone")

p <- tech |>
  mutate(subj_group = cut(global_subjectivity, c(-Inf, 0.35, 0.45, 0.55, Inf),
                          labels = c("Under 0.35", "0.35-0.45", "0.45-0.55", "Over 0.55"))) |>
  plot_median_by(subj_group, "Subjectivity (higher = more opinion)",
                 "More opinionated articles get slightly more shares")
save_eda(p, "subjectivity")


# Regression and random forest

img_labels <- c("0", "1", "2", "3", "4-5", "6-10", "11-15", "16-20", "21-30", "31+")
vid_labels <- c("0", "1", "2", "3-5", "6+")
self_labels <- c("0", "1", "2", "3", "4-5", "6-10", "11+")

model_data <- tech |>
  mutate(log_words = log1p(n_tokens_content),
         log_hrefs = log1p(num_hrefs),
         log_self_hrefs = log1p(num_self_hrefs),
         log_kw_avg_avg = log1p(kw_avg_avg),
         log_self_ref = log1p(self_reference_avg_shares),
         log_imgs = log1p(num_imgs),
         quarter = factor(quarter),
         img_f = cut(num_imgs, c(-Inf, 0, 1, 2, 3, 5, 10, 15, 20, 30, Inf),
                     labels = img_labels) |> relevel(ref = "1"),
         vid_f = cut(num_videos, c(-Inf, 0, 1, 2, 5, Inf), labels = vid_labels),
         self_f = cut(num_self_hrefs, c(-Inf, 0, 1, 2, 3, 5, 10, Inf),
                      labels = self_labels) |> relevel(ref = "1"))
n <- nrow(model_data)

# Typical article (weekday, no video, medians)
typical <- model_data |>
  summarise(across(where(is.numeric), median)) |>
  mutate(weekend = "Weekday", vid_group = "0", vid_f = "0", img_f = "1", self_f = "3",
         quarter = names(which.max(table(model_data$quarter))))

controllable <- c("weekend", "vid_group", "img_group", "log_words", "n_tokens_title",
                  "log_hrefs", "log_self_hrefs", "num_keywords", "average_token_length",
                  "n_non_stop_unique_tokens", "global_sentiment_polarity",
                  "global_subjectivity", "global_rate_positive_words",
                  "global_rate_negative_words", "avg_positive_polarity",
                  "avg_negative_polarity", "title_sentiment_polarity", "title_subjectivity")
uncontrollable <- c("log_kw_avg_avg", "log_self_ref", "LDA_00", "LDA_01", "LDA_02",
                    "LDA_03", "quarter")
features <- paste(c(controllable, uncontrollable), collapse = " + ")

g_raw <- lm(as.formula(paste("shares ~", features)), data = model_data)
bc <- boxcox(g_raw, lambda = seq(-1, 1, by = 0.01), plotit = FALSE)
bc_ci <- range(bc$x[bc$y > max(bc$y) - qchisq(0.95, 1) / 2])
bc$x[which.max(bc$y)]
bc_ci

p <- data.frame(lambda = bc$x, loglik = bc$y) |>
  ggplot(aes(lambda, loglik)) +
  geom_line(colour = "steelblue", linewidth = 1) +
  geom_vline(xintercept = bc_ci, linetype = "dotted") +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  annotate("text", x = 0.03, y = min(bc$y), label = "Log", hjust = 0, vjust = 0,
           size = 3.2, colour = "grey30") +
  scale_y_continuous(labels = comma_fmt) +
  labs(x = "Lambda", y = "Log-likelihood")
ggsave("figures/models/boxcox-1.pdf", p, width = 6.5, height = 3.2)

g_full <- lm(as.formula(paste("log_shares ~", features)), data = model_data)
round(sort(vif(g_full), decreasing = TRUE)[1:6], 2)

anova(g_full, update(g_full, . ~ . - weekend + weekday))

unusual <- function(fit) {
  p <- length(coef(fit))
  c(bp_stat = unname(bptest(fit)$statistic),
    high_leverage = sum(hatvalues(fit) > 2 * p / n),
    outliers = sum(abs(rstudent(fit)) > abs(qt(0.05 / (2 * n), n - p - 1))),
    max_cooks = max(cooks.distance(fit)))
}

g_aic <- step(g_full, direction = "backward", trace = 0)
g_bic <- step(g_full, direction = "backward", k = log(n), trace = 0)

fits <- list(Full = g_full, AIC = g_aic, BIC = g_bic)
data.frame(model = names(fits),
           factors = sapply(fits, function(f) length(attr(terms(f), "term.labels"))),
           terms = sapply(fits, function(f) length(coef(f)) - 1),
           adj_r2 = sapply(fits, function(f) round(summary(f)$adj.r.squared, 3)),
           AIC = sapply(fits, function(f) round(AIC(f))),
           BIC = sapply(fits, function(f) round(BIC(f))), row.names = NULL)

round(cbind(summary(g_bic)$coefficients[, c(1, 2, 4)], confint(g_bic)), 4)
summary(g_bic)$r.squared
round(sort(vif(g_bic), decreasing = TRUE)[1:3], 2)
rbind(full = unusual(g_full), final = unusual(g_bic))

pdf("figures/models/diagnostics-1.pdf", width = 7, height = 6)
par(mfrow = c(2, 2))
plot(g_bic)
dev.off()

# Random forest with an 80/20 split
set.seed(443)
train_rows <- sample(n, round(0.8 * n))
train <- model_data[train_rows, ]
test <- model_data[-train_rows, ]

rf <- randomForest(as.formula(paste("log_shares ~", features)),
                   data = train, ntree = 300, importance = TRUE)

test_r2 <- function(pred) {
  1 - sum((test$log_shares - pred)^2) / sum((test$log_shares - mean(test$log_shares))^2)
}
round(c(full = test_r2(predict(update(g_full, data = train), test)),
        bic = test_r2(predict(update(g_bic, data = train), test)),
        forest = test_r2(predict(rf, test))), 3)

plain <- c(
  log_kw_avg_avg = "Past popularity of keywords", log_words = "Word count",
  weekend = "Weekend vs weekday", log_hrefs = "Number of links",
  n_non_stop_unique_tokens = "Variety of words used",
  log_self_ref = "Popularity of linked site articles",
  log_self_hrefs = "Links to the site's own articles",
  global_sentiment_polarity = "Overall tone", quarter = "Time period",
  global_rate_positive_words = "Share of positive words")

p <- data.frame(feature = rownames(importance(rf)),
                importance = importance(rf)[, "%IncMSE"]) |>
  mutate(group = ifelse(feature %in% controllable, "Within the site's control",
                        "Topic and timing"),
         label = plain[feature]) |>
  slice_max(importance, n = 10) |>
  ggplot(aes(importance, reorder(label, importance), fill = group)) +
  geom_col() +
  scale_fill_manual(values = c(`Within the site's control` = "steelblue",
                               `Topic and timing` = "grey65"), name = NULL) +
  labs(x = "Importance (higher means predictions get worse without it)", y = NULL,
       title = "Keyword popularity, length and weekend timing matter most",
       subtitle = "Top 10 factors in the random forest") +
  theme(legend.position = "top")
ggsave("figures/models/importance-plain-1.pdf", p, width = 7, height = 3.8)

# Word variety moves with length
median(model_data$n_non_stop_unique_tokens)
cor(model_data$n_non_stop_unique_tokens, model_data$log_words)
summary(update(g_bic, . ~ . + n_non_stop_unique_tokens))$coefficients["n_non_stop_unique_tokens", ]

# Spread of tone scores, for reading a 0.1 change
round(sapply(model_data[c("global_sentiment_polarity", "global_subjectivity",
                          "title_sentiment_polarity")], quantile, c(0.25, 0.5, 0.75)), 2)
mean(model_data$title_sentiment_polarity == 0)

# % change per unit, doubling or 0.1 increase
effects <- data.frame(
  change = c("Weekend instead of weekday", "1 video instead of none",
             "2+ videos instead of none", "Double the word count",
             "Double the links", "Double the links to the site's own stories",
             "Article tone +0.1 (more positive)", "Subjectivity +0.1 (more opinion)",
             "Headline tone +0.1 (more positive)"),
  term = c("weekendWeekend", "vid_group1", "vid_group2+", "log_words", "log_hrefs",
           "log_self_hrefs", "global_sentiment_polarity", "global_subjectivity",
           "title_sentiment_polarity"),
  step = c(1, 1, 1, log(2), log(2), log(2), 0.1, 0.1, 0.1)
)
ci <- confint(g_bic)[effects$term, ] * effects$step
effects <- mutate(effects,
                  pct = 100 * (exp(coef(g_bic)[term] * step) - 1),
                  lower = 100 * (exp(ci[, 1]) - 1),
                  upper = 100 * (exp(ci[, 2]) - 1))
effects |>
  select(change, pct, lower, upper) |>
  mutate(across(where(is.numeric), function(x) round(x, 1)))

p <- effects |>
  ggplot(aes(pct, reorder(change, pct))) +
  geom_col(fill = "steelblue", width = 0.7) +
  geom_errorbar(aes(xmin = lower, xmax = upper), width = 0.25, colour = "black") +
  geom_text(aes(x = ifelse(pct > 0, upper, lower), label = paste0(round(pct), "%"),
                hjust = ifelse(pct > 0, -0.3, 1.3)), size = 3) +
  geom_vline(xintercept = 0, colour = "grey40") +
  scale_x_continuous(expand = expansion(mult = 0.15)) +
  labs(x = "Change in shares (%)", y = NULL,
       title = "Weekend posting and videos move shares the most",
       subtitle = "Bars are estimates. Black lines are 95% confidence intervals")
ggsave("figures/models/effects-chart-1.pdf", p, width = 7.5, height = 4)

both_days <- mutate(typical[c(1, 1), ], weekend = c("Weekday", "Weekend"))
unname(round(exp(predict(g_bic, both_days)), -1))

# Weekend effect with URL date
g_url <- update(g_bic, . ~ . - weekend + url_is_weekend)
pct_change(g_url, c(url_is_weekend = 1))

# Images by day (seven days in place of weekend, with an image slope for each day)
model_data$weekday_sun <- relevel(model_data$weekday, ref = "Sun")
g_day <- update(g_bic, . ~ . - weekend + weekday_sun + num_imgs)
g_int <- update(g_bic, . ~ . - weekend + weekday_sun * num_imgs)
anova(g_day, g_int)
summary(g_int)$coefficients[grep("num_imgs", names(coef(g_int))), ]

image_slope <- function(day) {
  a <- c(num_imgs = 1)
  if (day != "Sun") a[paste0("weekday_sun", day, ":num_imgs")] <- 1
  pct_change(g_int, a)
}
image_slopes <- data.frame(day = factor(day_names, levels = day_names),
                           t(sapply(day_names, image_slope)))
image_slopes

p <- ggplot(image_slopes, aes(day, estimate)) +
  geom_col(fill = "steelblue", width = 0.7) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.25, colour = "black") +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_text(aes(y = ifelse(estimate > 0, upper, lower), label = paste0(estimate, "%"),
                vjust = ifelse(estimate > 0, -0.6, 1.6)), size = 3) +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(x = "Day published", y = "Change in shares per extra image (%)",
       title = "Only Sunday's drop is clearly below zero",
       subtitle = "Bars are estimates. Black lines are 95% confidence intervals")
ggsave("figures/models/images-by-day-interaction-1.pdf", p, width = 7, height = 3.5)

# Lines stop at 10 images, where most weekend articles are
mean(model_data$num_imgs[model_data$weekend == "Weekend"] <= 10)
img_lines <- expand.grid(num_imgs = 0:10, day = day_names)
nd <- typical[rep(1, nrow(img_lines)), ]
nd$num_imgs <- img_lines$num_imgs
nd$weekday_sun <- img_lines$day
img_lines$shares <- exp(predict(g_int, nd))

p <- ggplot(img_lines, aes(num_imgs, shares, group = day, colour = day)) +
  geom_line(aes(linewidth = day %in% c("Sat", "Sun", "Mon"))) +
  geom_text(data = filter(img_lines, num_imgs == 0, day %in% c("Sat", "Sun", "Mon")),
            aes(label = day), hjust = 1.3, size = 3, colour = "grey20") +
  annotate("text", x = 5, y = min(img_lines$shares) * 0.97, label = "Tuesday to Friday",
           size = 3, colour = "grey40") +
  scale_linewidth_manual(values = c(`TRUE` = 1.2, `FALSE` = 0.8), guide = "none") +
  scale_colour_manual(values = c(Sun = "steelblue", Sat = "#7FA6CC", Mon = "#7FA6CC",
                                 Tue = "grey75", Wed = "grey75", Thu = "grey75",
                                 Fri = "grey75"), guide = "none") +
  scale_x_continuous(breaks = seq(0, 10, by = 2), expand = expansion(mult = c(0.08, 0.02))) +
  scale_y_continuous(labels = comma_fmt, expand = expansion(mult = c(0.08, 0.05))) +
  labs(x = "Number of images", y = "Predicted shares",
       title = "Extra images go with fewer shares on Sundays")
ggsave("figures/models/images-by-day-lines-1.pdf", p, width = 6.5, height = 3.6)

# Testing thresholds and groups for count features

# Refit final model with terms swapped
swap <- function(old = NULL, new = NULL, base = g_bic) {
  rhs <- ". ~ ."
  if (!is.null(old)) rhs <- paste(rhs, "-", old)
  if (!is.null(new)) rhs <- paste(rhs, "+", new)
  update(base, as.formula(rhs))
}

# Let the slope change at k words or links (e.g. 500 words)
hinge <- function(var, k) paste0("I(pmax(", var, " - ", log1p(k), ", 0))")
hinge_search <- function(var, grid, base = g_bic) {
  rss <- sapply(grid, function(k) deviance(swap(new = hinge(var, k), base = base)))
  k <- grid[which.min(rss)]
  list(k = k, fit = swap(new = hinge(var, k), base = base))
}

hinge_weights <- function(h, var, from, to) {
  past_k <- function(x) max(log1p(x) - log1p(h$k), 0)
  setNames(c(log1p(to) - log1p(from), past_k(to) - past_k(from)),
           c(var, tail(names(coef(h$fit)), 1)))
}

# 10-fold CV for spline df
set.seed(443)
folds <- sample(rep(1:10, length.out = n))
cv_mse <- function(fit) {
  mean(sapply(1:10, function(k) {
    test <- model_data[folds == k, ]
    mean((test$log_shares - predict(lm(formula(fit), data = model_data[folds != k, ]), test))^2)
  }))
}
cv_spline <- function(var) {
  sapply(2:6, function(d) cv_mse(swap(var, paste0("ns(", var, ", df = ", d, ")"))))
}

compare <- function(fit) {
  c(extra_terms = length(coef(fit)) - length(coef(g_bic)),
    aic_change = AIC(fit) - AIC(g_bic),
    bic_change = BIC(fit) - BIC(g_bic),
    p_value = anova(g_bic, fit)[2, "Pr(>F)"])
}

group_effects <- function(fit, var) {
  terms <- grep(paste0("^", var), names(coef(fit)), value = TRUE)
  t(sapply(terms, function(term) pct_change(fit, setNames(1, term))))
}

words_hinge <- hinge_search("log_words", seq(300, 2000, by = 50))
words_hinge2 <- hinge_search("log_words", seq(800, 2500, by = 50), base = words_hinge$fit)
href_hinge <- hinge_search("log_hrefs", 3:30)

cv <- sapply(c("log_words", "log_hrefs", "log_self_hrefs"), cv_spline)
rownames(cv) <- paste("df", 2:6)
rbind(log = cv_mse(g_bic), cv)
best_df <- apply(cv, 2, which.min) + 1

fit_spline <- function(var) swap(var, paste0("ns(", var, ", df = ", best_df[var], ")"))
g_words_ns <- fit_spline("log_words")
g_href_ns <- fit_spline("log_hrefs")
g_self_ns <- fit_spline("log_self_hrefs")
g_self_f <- swap("log_self_hrefs", "self_f")
g_img_log <- swap(new = "log_imgs")
g_img_f <- swap(new = "img_f")
g_vid <- swap("vid_group", "vid_f")

round(rbind(words_break = compare(words_hinge$fit), words_spline = compare(g_words_ns),
            links_break = compare(href_hinge$fit), links_spline = compare(g_href_ns),
            self_spline = compare(g_self_ns), self_groups = compare(g_self_f),
            images_log = compare(g_img_log), images_groups = compare(g_img_f),
            videos_groups = compare(g_vid)), 4)

doubling <- function(h, var) {
  past <- tail(names(coef(h$fit)), 1)
  rbind(below = pct_change(h$fit, setNames(log(2), var)),
        above = pct_change(h$fit, setNames(c(log(2), log(2)), c(var, past))))
}
doubling(words_hinge, "log_words")
doubling(href_hinge, "log_hrefs")

words_hinge2$k
anova(words_hinge$fit, words_hinge2$fit)
sum(model_data$n_tokens_content > words_hinge2$k)

group_effects(g_self_f, "self_f")
group_effects(g_vid, "vid_f")
group_effects(g_img_f, "img_f")
table(model_data$self_f)
table(model_data$img_f)

# Recommendations table
rbind(weekend = pct_change(g_bic, c(weekendWeekend = 1)),
      self_links_3_to_1 = pct_change(g_self_f, c(self_f3 = -1)),
      video_0_to_1 = pct_change(g_vid, c(vid_f1 = 1)),
      video_0_to_2 = pct_change(g_vid, c(vid_f2 = 1)),
      links_7_to_15 = pct_change(href_hinge$fit,
                                 hinge_weights(href_hinge, "log_hrefs", 7, 15)),
      words_400_to_1000 = pct_change(words_hinge$fit,
                                     hinge_weights(words_hinge, "log_words", 400, 1000)))

c(links_7_or_fewer = mean(model_data$num_hrefs <= 7),
  under_500_words = mean(model_data$n_tokens_content < 500),
  one_self_link = mean(model_data$num_self_hrefs == 1),
  three_plus_self = mean(model_data$num_self_hrefs >= 3),
  no_video = mean(model_data$num_videos == 0),
  over_two_videos = mean(model_data$num_videos > 2))

hi <- "steelblue"
lo <- "grey70"

# Refits predict the typical article slightly lower than the final model
refits <- list(words = words_hinge$fit, links = href_hinge$fit, self_links = g_self_f,
               images = g_img_f, videos = g_vid)
round(sapply(refits, function(fit) exp(predict(fit, typical))))

# Scale refits so the typical article matches the final model
anchor <- function(fit) exp(predict(g_bic, typical) - predict(fit, typical))

shares_at <- function(fit, raw, var, x) {
  nd <- typical[rep(1, length(x)), ]
  nd[[raw]] <- x
  nd[[var]] <- log1p(x)
  exp(predict(fit, nd)) * anchor(fit)
}

group_shares <- function(fit, var, labels) {
  nd <- typical[rep(1, length(labels)), ]
  nd[[var]] <- labels
  data.frame(group = factor(labels, levels = labels),
             shares = exp(predict(fit, nd)) * anchor(fit))
}

# Smooth curves, to check for a drop past the breakpoints and the self-link peak
round(shares_at(g_words_ns, "n_tokens_content", "log_words", c(250, 500, 1000, 2500)))
round(shares_at(g_href_ns, "num_hrefs", "log_hrefs", c(3, 7, 15, 40)))
round(shares_at(g_self_ns, "num_self_hrefs", "log_self_hrefs", c(0, 1, 2, 3, 11)))

plot_zones <- function(fit, raw, var, grid, cut, marks, xlab, title,
                       left_label, right_label) {
  line <- data.frame(x = grid, y = shares_at(fit, raw, var, grid))
  pts <- data.frame(x = marks, y = shares_at(fit, raw, var, marks))
  ggplot(line, aes(x, y)) +
    annotate("rect", xmin = -Inf, xmax = cut, ymin = -Inf, ymax = Inf, fill = "#FFF3E0") +
    geom_vline(xintercept = cut, linetype = "dotted", colour = "grey50") +
    geom_line(colour = hi, linewidth = 1.1) +
    geom_point(data = pts, colour = hi, size = 2) +
    geom_text(data = pts, aes(label = comma_fmt(round(y, -1))), vjust = -0.9, size = 3) +
    annotate("text", x = (min(grid) + cut) / 2, y = max(line$y) * 1.04, label = left_label,
             vjust = 1, size = 3.2, lineheight = 0.9, colour = "grey15") +
    annotate("text", x = (cut + max(grid)) / 2, y = min(line$y), label = right_label,
             vjust = 0, size = 3.2, colour = "grey15") +
    scale_x_continuous(labels = comma_fmt) +
    scale_y_continuous(labels = comma_fmt, expand = expansion(mult = c(0.05, 0.12))) +
    labs(x = xlab, y = "Predicted shares", title = title)
}

plot_share_bars <- function(df, xlab, title, best = NULL) {
  df$fill <- ifelse(df$group %in% best, "best", "other")
  ggplot(df, aes(group, shares, fill = fill)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = comma_fmt(round(shares, -1))), vjust = -0.4, size = 3) +
    scale_fill_manual(values = c(best = hi, other = lo), guide = "none") +
    scale_y_continuous(labels = comma_fmt, expand = expansion(mult = c(0, 0.1))) +
    labs(x = xlab, y = "Predicted shares", title = title)
}

p <- plot_zones(words_hinge$fit, "n_tokens_content", "log_words",
                grid = seq(100, quantile(model_data$n_tokens_content, 0.99), by = 10),
                cut = words_hinge$k, marks = c(250, 500, 1000, 1500, 2000, 2500),
                xlab = "Words", title = "Longer articles keep getting more shares",
                left_label = "No clear\nchange", right_label = "Steady gains past 500 words")
ggsave("figures/optimal/words-zones-1.pdf", p, width = 6.5, height = 3.6)

p <- plot_zones(href_hinge$fit, "num_hrefs", "log_hrefs",
                grid = seq(quantile(model_data$num_hrefs, 0.05),
                           quantile(model_data$num_hrefs, 0.99), by = 0.5),
                cut = href_hinge$k, marks = c(3, 7, 15, 25, 40),
                xlab = "Links in the article", title = "Links help once past about 7",
                left_label = "No real\ngain", right_label = "Shares climb past 7 links")
ggsave("figures/optimal/links-zones-1.pdf", p, width = 6.5, height = 3.6)

self_shares <- group_shares(g_self_f, "self_f", self_labels)
p <- plot_share_bars(self_shares, "Links to the site's own articles",
                     "One self-link does best", best = "1")
ggsave("figures/optimal/self-bars-1.pdf", p, width = 4.5, height = 3.4)

p <- model_data |>
  count(group = factor(as.character(self_f), levels = self_labels)) |>
  mutate(pct = 100 * n / sum(n), fill = ifelse(group == "1", "best", "other")) |>
  ggplot(aes(group, pct, fill = fill)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = paste0(round(pct), "%")), vjust = -0.4, size = 3) +
  scale_fill_manual(values = c(best = hi, other = lo), guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Links to the site's own articles", y = "Share of tech articles (%)",
       title = "Most articles have more than that")
ggsave("figures/optimal/self-bars-2.pdf", p, width = 4.5, height = 3.4)

vid_shares <- group_shares(g_vid, "vid_f", vid_labels)
p <- plot_share_bars(vid_shares, "Videos", "Gains stop at 2 videos", best = "2")
ggsave("figures/optimal/visual-bars-1.pdf", p, width = 4.5, height = 3.4)

p <- plot_share_bars(group_shares(g_img_f, "img_f", img_labels), "Images",
                     "No clear best number of images") +
  theme(axis.text.x = element_text(size = 7))
ggsave("figures/optimal/visual-bars-2.pdf", p, width = 4.5, height = 3.4)

unname(round(shares_at(words_hinge$fit, "n_tokens_content", "log_words", c(406, 500, 1000, 2500)), -1))
unname(round(shares_at(href_hinge$fit, "num_hrefs", "log_hrefs", c(7, 15, 40)), -1))
round(self_shares$shares, -1)
round(vid_shares$shares, -1)

# Figures for the Methods section

# Raw shares are cut at the 99th percentile so the bulk of articles is visible
log_shares_plot <- rbind(
  data.frame(scale = "Shares", value = tech$shares[tech$shares <= quantile(tech$shares, 0.99)]),
  data.frame(scale = "Log shares", value = tech$log_shares)
) |>
  mutate(scale = factor(scale, levels = c("Shares", "Log shares")))
p <- ggplot(log_shares_plot, aes(value, fill = scale)) +
  geom_histogram(bins = 40, colour = "white", linewidth = 0.2) +
  facet_wrap(~ scale, scales = "free") +
  scale_fill_manual(values = c(Shares = "grey60", `Log shares` = "steelblue"), guide = "none") +
  scale_x_continuous(labels = comma_fmt) +
  scale_y_continuous(labels = comma_fmt, expand = expansion(mult = c(0, 0.05))) +
  labs(x = NULL, y = "Number of articles", title = "Taking the log evens out the long tail of shares")
ggsave("figures/models/log-shares.pdf", p, width = 7, height = 3)

set.seed(443)
reg_demo <- data.frame(x = runif(30, 1, 10)) |> mutate(y = 2 + 0.6 * x + rnorm(30, sd = 0.9))
p <- ggplot(reg_demo, aes(x, y)) +
  geom_point(colour = "grey45", size = 2) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "black", linewidth = 1) +
  labs(x = "Word count", y = "Shares") +
  theme_classic(base_size = 11) +
  theme(axis.text = element_blank(), axis.ticks = element_blank())
ggsave("figures/models/linear-regression-conceptual.pdf", p, width = 4, height = 3)

# Three small trees, each with one highlighted path, feeding an average
tree_nodes <- data.frame(x = c(0, -1, 1, -1.5, -0.5, 0.5, 1.5), y = c(2, 1, 1, 0, 0, 0, 0))
tree_edges <- data.frame(from = c(1, 1, 2, 2, 3, 3), to = c(2, 3, 4, 5, 6, 7))
paths <- list(c(1, 3, 6), c(1, 2, 5), c(1, 3, 7))
offsets <- c(0, 4.5, 11)

nodes <- do.call(rbind, lapply(1:3, function(i) mutate(tree_nodes, x = x + offsets[i])))
edges <- do.call(rbind, lapply(1:3, function(i) {
  data.frame(x = tree_nodes$x[tree_edges$from] + offsets[i], y = tree_nodes$y[tree_edges$from],
             xend = tree_nodes$x[tree_edges$to] + offsets[i], yend = tree_nodes$y[tree_edges$to],
             on_path = tree_edges$from %in% paths[[i]] & tree_edges$to %in% paths[[i]])
}))
leaves <- data.frame(x = sapply(1:3, function(i) tree_nodes$x[paths[[i]][3]] + offsets[i]), y = 0)
avg_x <- mean(offsets)

p <- ggplot() +
  geom_segment(data = edges, aes(x, y, xend = xend, yend = yend, colour = on_path,
                                 linewidth = on_path)) +
  geom_point(data = nodes, aes(x, y), shape = 21, fill = "white", size = 4, stroke = 1) +
  geom_segment(data = leaves, aes(x, y - 0.25, xend = avg_x, yend = -1.4),
               arrow = arrow(length = unit(0.15, "cm")), colour = "grey45") +
  annotate("text", x = (offsets[2] + offsets[3]) / 2, y = 1, label = "...", size = 6) +
  annotate("label", x = avg_x, y = -1.75, label = "Average = predicted shares", size = 3.2) +
  scale_colour_manual(values = c(`TRUE` = "black", `FALSE` = "grey70"), guide = "none") +
  scale_linewidth_manual(values = c(`TRUE` = 1, `FALSE` = 0.5), guide = "none") +
  coord_cartesian(ylim = c(-2, 2.3)) +
  theme_void()
ggsave("figures/models/random-forest-conceptual.pdf", p, width = 7, height = 2.6)