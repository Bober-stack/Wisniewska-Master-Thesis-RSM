# ============================================================
# MASTER THESIS — AMAZON REVIEWS HELPFULNESS ANALYSIS
# Karolina Wiśniewska — Rotterdam School of Management
# ============================================================
# ── DATA SOURCE ──────────────────────────────────────────────
# This analysis uses the "Amazon Reviews 2023" dataset collected by McAuley et al. (2024).
# The dataset is publicly available and can be downloaded from:
# https://amazon-reviews-2023.github.io/
#
# The following product category files are required:
# - Electronics.jsonl.gz
# - Appliances.jsonl.gz
# - Industrial_and_Scientific.jsonl.gz
# - Tools_and_Home_Improvement.jsonl.gz
# - Patio_Lawn_and_Garden.jsonl.gz
# - Amazon_Fashion.jsonl.gz
# - Grocery_and_Gourmet_Food.jsonl.gz
# - Musical_Instruments.jsonl.gz
# - Beauty_and_Personal_Care.jsonl.gz
# - Books.jsonl.gz
#
# After downloading, place all files in the working directory:
# ~/Desktop/Master Theses/Data Analysis/Data/
# or update the setwd() path accordingly.
# ============================================================
# ── Libraries ────────────────────────────────────────────────
library(duckdb)
library(dplyr)
library(readr)
library(stringr)
library(ggplot2)
library(patchwork)
library(scales)
library(MASS)
library(pscl)
library(performance)
library(sentimentr)
library(cld2)
library(tidyr)
library(flextable)
library(knitr)

#  ── Data Collection ────────────────────────────────────────────────

setwd("~/Desktop/Master Theses/Data Analysis/Data")

con <- dbConnect(duckdb(), shutdown = TRUE)
dbExecute(con, "LOAD json")

# Filtering out products with less than 100 reviews, then randomly sampling 20,000 reviews
sample_category <- function(con, filename, category_name, product_type, sample_size = 20000) {
  cat("Processing:", category_name, "\n")
  dataset <- tbl(con, paste0("read_ndjson('", filename, "')"))

  qualifying_products <- dataset |>
    count(parent_asin) |>
    filter(n >= 100) |>
    select(parent_asin) |>
    collect()

  cat("Qualifying products:", nrow(qualifying_products), "\n")

  set.seed(42)
  sample <- dataset |>
    filter(parent_asin %in% !!qualifying_products$parent_asin) |>
    select(rating, text, parent_asin, helpful_vote, verified_purchase, images, timestamp) |>
    mutate(
      has_image = !is.na(images) & images != "[]",
      year = sql("EXTRACT(year FROM epoch_ms(timestamp))")
    ) |>
    select(-images, -timestamp) |>
    slice_sample(n = sample_size) |>
    collect() |>
    mutate(category = category_name, product_type = product_type)

  cat("Rows:", nrow(sample), "\n\n")
  return(sample)
}

# Sample all 10 categories
electronics <- sample_category(con, "Electronics.jsonl.gz", "Electronics",  "search")
appliances <- sample_category(con, "Appliances.jsonl.gz",  "Appliances",  "search")
industrial <- sample_category(con, "Industrial_and_Scientific.jsonl.gz",  "Industrial and Scientific",  "search")
tools <- sample_category(con, "Tools_and_Home_Improvement.jsonl.gz", "Tools and Home Improvement", "search")
patio <- sample_category(con, "Patio_Lawn_and_Garden.jsonl.gz", "Patio Lawn and Garden", "search")
fashion <- sample_category(con, "Amazon_Fashion.jsonl.gz", "Amazon Fashion", "experience")
grocery <- sample_category(con, "Grocery_and_Gourmet_Food.jsonl.gz", "Grocery and Gourmet Food", "experience")
instruments <- sample_category(con, "Musical_Instruments.jsonl.gz", "Musical Instruments", "experience")
beauty <- sample_category(con, "Beauty_and_Personal_Care.jsonl.gz",  "Beauty and Personal Care", "experience")
books <- sample_category(con, "Books.jsonl.gz", "Books",  "experience")

dbDisconnect(con)

# Combine all categories into a final sample
full_sample <- bind_rows(
  electronics, appliances, industrial, tools, patio,
  fashion, grocery, instruments, beauty, books
)

cat("Total reviews:", nrow(full_sample), "\n")
write_csv(full_sample, "full_sample.csv")

# ── DATA CLEANING ─────────────────────────────────────────────
# Count empty and non-English reviews before removal
n_empty <- full_sample |>
  filter(is.na(text) | trimws(text) == "") |>
  nrow()
cat("Empty reviews:", n_empty, "\n")

n_nonenglish <- full_sample |>
  filter(!is.na(text) & trimws(text) != "") |>
  mutate(language = detect_language(text)) |>
  filter(language != "en") |>
  nrow()
cat("Non-English reviews:", n_nonenglish, "\n")

# Remove empty and non-English reviews (keeping NA language detections)
full_sample_cleaned <- full_sample |>
  filter(!is.na(text) & trimws(text) != "") |>
  mutate(language = detect_language(text)) |>
  filter(language == "en" | is.na(language)) |>
  select(-language)

cat("Cleaned sample size:", nrow(full_sample_cleaned), "\n")

# ── FEATURE ENGINEERING ───────────────────────────────────────
full_sample_cleaned <- full_sample_cleaned |>
  mutate(
    review_length_words   = str_count(text, "\\S+"),
    review_length_10words = review_length_words / 10,
    year_centered         = year - mean(year)
  )

# Sentiment analysis
sentiment_scores <- sentiment_by(get_sentences(full_sample_cleaned$text))
full_sample_cleaned$sentiment_score <- sentiment_scores$ave_sentiment

# Save cleaned dataset
write_csv(full_sample_cleaned, "full_sample_cleaned.csv")

# SECTION 1 — Descriptive Statistics

full_sample_cleaned <- read_csv("full_sample_cleaned.csv")

full_sample_cleaned <- full_sample_cleaned |>
  mutate(
    verified_purchase = as.logical(verified_purchase),
    has_image = as.logical(has_image)
  )

# Overall descriptive statistics
overall_stats <- full_sample_cleaned |>
  summarise(
    n = n(),
    mean_votes = round(mean(helpful_vote), 2),
    median_votes = median(helpful_vote),
    sd_votes = round(sd(helpful_vote), 2),
    max_votes = max(helpful_vote),
    pct_zero = round(mean(helpful_vote == 0) * 100, 1),
    mean_rating = round(mean(rating), 2),
    mean_length = round(mean(review_length_words), 1),
    median_length = median(review_length_words),
    pct_verified = round(mean(verified_purchase) * 100, 1),
    pct_image = round(mean(has_image) * 100, 1),
    mean_sent = round(mean(sentiment_score), 3),
    sd_sent = round(sd(sentiment_score), 3),
    mean_year = round(mean(year), 1)
  )
print(overall_stats)

# By product type
by_type_stats <- full_sample_cleaned |>
  group_by(product_type) |>
  summarise(
    n = n(),
    mean_votes = round(mean(helpful_vote), 2),
    median_votes = median(helpful_vote),
    sd_votes = round(sd(helpful_vote), 2),
    max_votes = max(helpful_vote),
    pct_zero = round(mean(helpful_vote == 0) * 100, 1),
    mean_rating = round(mean(rating), 2),
    mean_length = round(mean(review_length_words), 1),
    median_length = median(review_length_words),
    pct_verified = round(mean(verified_purchase) * 100, 1),
    pct_image = round(mean(has_image) * 100, 1),
    mean_sent = round(mean(sentiment_score), 3),
    sd_sent = round(sd(sentiment_score), 3),
    mean_year = round(mean(year), 1)
  )
print(by_type_stats)

# SECTION 2 — Exploratory Data Analysis Charts

# Chart 1: Helpfulness vote distribution by product type (10-100 range)
full_sample_cleaned |>
  filter(helpful_vote >= 10 & helpful_vote <= 100) |>
  ggplot(aes(x = helpful_vote, fill = product_type)) +
  geom_histogram(binwidth = 1, position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  labs(title = "Distribution of Helpful Votes by Product Type (Restricted to Reviews with 10 to 100 Votes)",
       x = "Helpful Votes", y = "Count", fill = "Product Type") +
  theme_minimal()

# Chart 2: Percentage of reviews receiving at least one helpful vote by category
full_sample_cleaned |>
  group_by(category, product_type) |>
  summarise(pct_voted = mean(helpful_vote > 0) * 100, .groups = "drop") |>
  ggplot(aes(x = reorder(category, pct_voted), y = pct_voted, fill = product_type)) +
  geom_col(alpha = 0.8) +
  coord_flip() +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  labs(title = "Percentage of Reviews Receiving at Least One Helpful Vote",
       x = "Category", y = "% of Reviews with Votes", fill = "Product Type") +
  theme_minimal()

# Chart 3: Structural characteristics 2x2 matrix
p1 <- full_sample_cleaned |>
  ggplot(aes(x = factor(rating), fill = product_type)) +
  geom_bar(position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  labs(title = "Rating Distribution", x = "Rating", y = "Count", fill = "Product Type") +
  theme_minimal() + theme(legend.position = "none")

p2 <- full_sample_cleaned |>
  group_by(product_type) |>
  summarise(pct_verified = mean(verified_purchase) * 100) |>
  ggplot(aes(x = product_type, y = pct_verified, fill = product_type)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2")) +
  scale_x_discrete(labels = c("Experience", "Search")) +
  labs(title = "Verified Purchase Rate", x = "Product Type", y = "% Verified") +
  theme_minimal() + theme(legend.position = "none")

p3 <- full_sample_cleaned |>
  group_by(product_type) |>
  summarise(pct_image = mean(has_image) * 100) |>
  ggplot(aes(x = product_type, y = pct_image, fill = product_type)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2")) +
  scale_x_discrete(labels = c("Experience", "Search")) +
  labs(title = "Has Image Rate", x = "Product Type", y = "% With Image") +
  theme_minimal() + theme(legend.position = "none")

p4 <- full_sample_cleaned |>
  filter(review_length_10words <= 50) |>
  ggplot(aes(x = review_length_10words, fill = product_type)) +
  geom_histogram(binwidth = 1, position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  labs(title = "Review Length Distribution",
       x = "Review Length (per 10 words)", y = "Count", fill = "Product Type") +
  theme_minimal() + theme(legend.position = "none")

((p1 + p2) / (p3 + p4) + plot_layout(guides = "collect") &
    theme(legend.position = "bottom")) +
  plot_annotation(title = "Structural Characteristics of Reviews by Product Type")

# Chart 4: Mean helpfulness by structural predictors 2x2 matrix
m1 <- full_sample_cleaned |>
  group_by(rating, product_type) |>
  summarise(mean_votes = mean(helpful_vote), .groups = "drop") |>
  ggplot(aes(x = factor(rating), y = mean_votes, fill = product_type)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  labs(title = "Mean Helpful Votes by Rating",
       x = "Rating", y = "Mean Helpful Votes", fill = "Product Type") +
  theme_minimal() + theme(legend.position = "none")

m2 <- full_sample_cleaned |>
  group_by(verified_purchase, product_type) |>
  summarise(mean_votes = mean(helpful_vote), .groups = "drop") |>
  ggplot(aes(x = factor(verified_purchase), y = mean_votes, fill = product_type)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  scale_x_discrete(labels = c("Unverified", "Verified")) +
  labs(title = "Mean Helpful Votes by Verified Purchase",
       x = "Verified Purchase", y = "Mean Helpful Votes", fill = "Product Type") +
  theme_minimal() + theme(legend.position = "none")

m3 <- full_sample_cleaned |>
  group_by(has_image, product_type) |>
  summarise(mean_votes = mean(helpful_vote), .groups = "drop") |>
  ggplot(aes(x = factor(has_image), y = mean_votes, fill = product_type)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  scale_x_discrete(labels = c("No Image", "Has Image")) +
  labs(title = "Mean Helpful Votes by Image Presence",
       x = "Has Image", y = "Mean Helpful Votes", fill = "Product Type") +
  theme_minimal() + theme(legend.position = "none")

m4 <- full_sample_cleaned |>
  mutate(length_bin = cut(review_length_words,
                          breaks = c(0, 20, 50, 100, 200, Inf),
                          labels = c("0-20", "21-50", "51-100", "101-200", "200+"))) |>
  group_by(length_bin, product_type) |>
  summarise(mean_votes = mean(helpful_vote), .groups = "drop") |>
  ggplot(aes(x = length_bin, y = mean_votes, fill = product_type)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  labs(title = "Mean Helpful Votes by Review Length",
       x = "Review Length (words)", y = "Mean Helpful Votes", fill = "Product Type") +
  theme_minimal() + theme(legend.position = "none")

((m1 + m2) / (m3 + m4) + plot_layout(guides = "collect") &
    theme(legend.position = "bottom")) +
  plot_annotation(title = "Mean Helpfulness Votes by Structural Predictors and Product Type")

# Chart 5: Sentiment distribution by product type
full_sample_cleaned |>
  ggplot(aes(x = sentiment_score, fill = product_type)) +
  geom_histogram(bins = 50, color = "white", position = "dodge", alpha = 0.8) +
  coord_cartesian(xlim = c(-2, 2)) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  labs(title = "Distribution of Sentiment Scores by Product Type",
       x = "Sentiment Score", y = "Count", fill = "Product Type") +
  theme_minimal()

# Chart 6: Mean helpfulness by sentiment (inverted U-shape) 
full_sample_cleaned |>
  mutate(sentiment_bin = round(sentiment_score * 4) / 4) |>
  group_by(sentiment_bin) |>
  summarise(mean_votes = mean(helpful_vote), n = n(), .groups = "drop") |>
  filter(n > 100) |>
  ggplot(aes(x = sentiment_bin, y = mean_votes)) +
  geom_line(color = "#0072B2", linewidth = 1) +
  geom_point(color = "#0072B2", size = 2) +
  labs(title = "Mean Helpful Votes by Sentiment Score",
       x = "Sentiment Score", y = "Mean Helpful Votes") +
  theme_minimal()

# Chart 7: Mean helpfulness by sentiment and product type
full_sample_cleaned |>
  mutate(sentiment_bin = round(sentiment_score * 4) / 4) |>
  group_by(sentiment_bin, product_type) |>
  summarise(mean_votes = mean(helpful_vote), n = n(), .groups = "drop") |>
  filter(n > 50) |>
  ggplot(aes(x = sentiment_bin, y = mean_votes,
             color = product_type, group = product_type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_color_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                     labels = c("Experience", "Search")) +
  labs(title = "Mean Helpful Votes by Sentiment Score and Product Type",
       x = "Sentiment Score", y = "Mean Helpful Votes", color = "Product Type") +
  theme_minimal()

# Chart 8: Number of reviews by year and product type
full_sample_cleaned |>
  group_by(year, product_type) |>
  summarise(n = n(), .groups = "drop") |>
  ggplot(aes(x = year, y = n, fill = product_type)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c("experience" = "#E69F00", "search" = "#0072B2"),
                    labels = c("Experience", "Search")) +
  labs(title = "Number of Reviews by Year and Product Type",
       x = "Year", y = "Count", fill = "Product Type") +
  theme_minimal()

# SECTION 3 — Model Selection

# Fit all 6 candidate count models
model_poisson_full <- glm(helpful_vote ~ rating + sentiment_score +
                            I(sentiment_score^2) + review_length_10words +
                            verified_purchase + has_image + year_centered +
                            product_type +
                            product_type * sentiment_score +
                            product_type * I(sentiment_score^2) +
                            product_type * rating +
                            product_type * review_length_10words +
                            product_type * verified_purchase +
                            product_type * has_image,
                          data = full_sample_cleaned,
                          family = poisson,
                          control = glm.control(maxit = 200))

model_nb_final <- glm.nb(helpful_vote ~ rating + sentiment_score +
                           I(sentiment_score^2) + review_length_10words +
                           verified_purchase + has_image + year_centered +
                           product_type +
                           product_type * sentiment_score +
                           product_type * I(sentiment_score^2) +
                           product_type * rating +
                           product_type * review_length_10words +
                           product_type * verified_purchase +
                           product_type * has_image,
                         data = full_sample_cleaned,
                         init.theta = 0.16,
                         control = glm.control(maxit = 200))

model_zip_full <- zeroinfl(helpful_vote ~ rating + sentiment_score +
                             I(sentiment_score^2) + review_length_10words +
                             verified_purchase + has_image + year_centered +
                             product_type +
                             product_type * sentiment_score +
                             product_type * I(sentiment_score^2) +
                             product_type * rating +
                             product_type * review_length_10words +
                             product_type * verified_purchase +
                             product_type * has_image | 1,
                           data = full_sample_cleaned, dist = "poisson")

model_zinb_full <- zeroinfl(helpful_vote ~ rating + sentiment_score +
                              I(sentiment_score^2) + review_length_10words +
                              verified_purchase + has_image + year_centered +
                              product_type +
                              product_type * sentiment_score +
                              product_type * I(sentiment_score^2) +
                              product_type * rating +
                              product_type * review_length_10words +
                              product_type * verified_purchase +
                              product_type * has_image | 1,
                            data = full_sample_cleaned, dist = "negbin")

model_hurdle_p_full <- hurdle(helpful_vote ~ rating + sentiment_score +
                                I(sentiment_score^2) + review_length_10words +
                                verified_purchase + has_image + year_centered +
                                product_type +
                                product_type * sentiment_score +
                                product_type * I(sentiment_score^2) +
                                product_type * rating +
                                product_type * review_length_10words +
                                product_type * verified_purchase +
                                product_type * has_image | 1,
                              data = full_sample_cleaned, dist = "poisson")

model_hurdle_nb_full <- hurdle(helpful_vote ~ rating + sentiment_score +
                                 I(sentiment_score^2) + review_length_10words +
                                 verified_purchase + has_image + year_centered +
                                 product_type +
                                 product_type * sentiment_score +
                                 product_type * I(sentiment_score^2) +
                                 product_type * rating +
                                 product_type * review_length_10words +
                                 product_type * verified_purchase +
                                 product_type * has_image | 1,
                               data = full_sample_cleaned, dist = "negbin")

# Model comparison table 
AIC(model_poisson_full, model_nb_final, model_zip_full,
    model_zinb_full, model_hurdle_p_full, model_hurdle_nb_full)

BIC(model_poisson_full, model_nb_final, model_zip_full,
    model_zinb_full, model_hurdle_p_full, model_hurdle_nb_full)

logLik(model_poisson_full); logLik(model_nb_final); logLik(model_zip_full)
logLik(model_zinb_full); logLik(model_hurdle_p_full); logLik(model_hurdle_nb_full)

model_comparison <- data.frame(
  Model = c("Poisson", "ZIP", "Hurdle Poisson", "Hurdle NB",
            "Negative Binomial", "ZINB"),
  df = c(15, 16, 16, 17, 16, 17),
  Log_Likelihood = c(-644079, -490586, -492260, -183207, -173671, -173671),
  AIC = c(1288187, 981204, 984551, 366449, 347374, 347376),
  BIC = c(1288340, 981367, 984714, 366622, 347537, 347550)
) |>
  arrange(AIC)

knitr::kable(model_comparison,
             caption = "Count Model Comparison",
             col.names = c("Model", "df", "Log Likelihood", "AIC", "BIC"),
             format.args = list(big.mark = ","),
             align = c("l", "c", "r", "r", "r"))

# Diagnostic tests on selected NB model
check_overdispersion(model_nb_final)
check_zeroinflation(model_nb_final)

# SECTION 4 — MAIN MODEL RESULTS

summary(model_nb_final)

# IRR with confidence intervals
exp(cbind(IRR = coef(model_nb_final), confint(model_nb_final)))

# Pseudo R²
r2(model_nb_final)

# Formatted results table 
coef_table <- data.frame(
  term = names(coef(model_nb_final)),
  coefficient = round(coef(model_nb_final), 4),
  irr = round(exp(coef(model_nb_final)), 4),
  ci_lower = round(exp(confint(model_nb_final))[, 1], 4),
  ci_upper = round(exp(confint(model_nb_final))[, 2], 4),
  p_value = round(summary(model_nb_final)$coefficients[, 4], 4)
) |>
  dplyr::filter(term != "(Intercept)") |>
  dplyr::mutate(
    term = dplyr::recode(term,
      "rating" = "Rating",
      "sentiment_score" = "Sentiment",
      "I(sentiment_score^2)" = "Sentiment²",
      "review_length_10words" = "Review Length (per 10 words)",
      "verified_purchaseTRUE" = "Verified Purchase",
      "has_imageTRUE" = "Has Image",
      "year_centered" = "Year",
      "product_typesearch" = "Search Goods",
      "sentiment_score:product_typesearch" = "Sentiment × Search",
      "I(sentiment_score^2):product_typesearch" = "Sentiment² × Search",
      "rating:product_typesearch" = "Rating × Search",
      "review_length_10words:product_typesearch" = "Review Length × Search",
      "verified_purchaseTRUE:product_typesearch" = "Verified Purchase × Search",
      "has_imageTRUE:product_typesearch" = "Has Image × Search"
    ),
    ci = paste0("[", ci_lower, ", ", ci_upper, "]"),
    significance = dplyr::case_when(
      p_value < 0.001 ~ "***",
      p_value < 0.01  ~ "**",
      p_value < 0.05  ~ "*",
      p_value < 0.1  ~ ".",
      TRUE ~ ""
    )
  ) |>
  dplyr::select(term, coefficient, irr, ci, p_value, significance)

flextable(coef_table) |>
  set_header_labels(
    term = "Predictor",
    coefficient = "Coefficient",
    irr = "IRR",
    ci = "95% CI (IRR)",
    p_value = "p-value",
    significance = ""
  ) |>
  bold(i = ~ p_value < 0.05) |>
  add_footer_lines("Note: *** p<0.001, ** p<0.01, * p<0.05, . p<0.1. IRR = Incidence Rate Ratio. Experience goods are the reference category.") |>
  autofit()

# Coefficient plot (IRR, log scale)
coef_df <- data.frame(
  term = names(coef(model_nb_final)),
  estimate = coef(model_nb_final),
  lower = confint(model_nb_final)[, 1],
  upper = confint(model_nb_final)[, 2]
) |>
  mutate(
    irr = exp(estimate),
    lower_irr = exp(lower),
    upper_irr = exp(upper)
  ) |>
  filter(term != "(Intercept)") |>
  mutate(
    term = recode(term,
      "rating" = "Rating",
      "sentiment_score" = "Sentiment",
      "I(sentiment_score^2)" = "Sentiment²",
      "review_length_10words" = "Review Length (per 10 words)",
      "verified_purchaseTRUE" = "Verified Purchase",
      "has_imageTRUE" = "Has Image",
      "year_centered" = "Year",
      "product_typesearch" = "Search Goods",
      "sentiment_score:product_typesearch" = "Sentiment × Search",
      "I(sentiment_score^2):product_typesearch" = "Sentiment² × Search",
      "rating:product_typesearch" = "Rating × Search",
      "review_length_10words:product_typesearch" = "Review Length × Search",
      "verified_purchaseTRUE:product_typesearch" = "Verified Purchase × Search",
      "has_imageTRUE:product_typesearch" = "Has Image × Search"
    ),
    type = ifelse(grepl("×", term), "Interaction Effects", "Main Effects"),
    significant = ifelse(
      (lower_irr > 1 & upper_irr > 1) | (lower_irr < 1 & upper_irr < 1),
      "Significant", "Not Significant"
    )
  )

ggplot(coef_df, aes(x = reorder(term, irr), y = irr,
                    color = significant, shape = significant)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = lower_irr, ymax = upper_irr), width = 0.3) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "gray50") +
  coord_flip() +
  scale_y_log10() +
  scale_color_manual(values = c("Significant" = "#0072B2", "Not Significant" = "gray60")) +
  facet_wrap(~ type, scales = "free") +
  labs(title = "Incidence Rate Ratios from Negative Binomial Model",
       subtitle = "Log scale — dashed line at IRR = 1 indicates no effect",
       x = "", y = "Incidence Rate Ratio (IRR, log scale)",
       color = "Statistical significance", shape = "Statistical significance") +
  theme_minimal() +
  theme(legend.position = "bottom")

# Sentiment prediction curves
sentiment_range <- seq(-1.5, 1.5, by = 0.01)
mean_length <- mean(full_sample_cleaned$review_length_10words)
mean_rating <- mean(full_sample_cleaned$rating)
coefs <- coef(model_nb_final)

pred_experience <- coefs["(Intercept)"] +
  coefs["sentiment_score"] * sentiment_range +
  coefs["I(sentiment_score^2)"] * sentiment_range^2 +
  coefs["review_length_10words"] * mean_length +
  coefs["rating"] * mean_rating +
  coefs["year_centered"] * 0

pred_search <- pred_experience +
  coefs["product_typesearch"] +
  coefs["sentiment_score:product_typesearch"] * sentiment_range +
  coefs["I(sentiment_score^2):product_typesearch"] * sentiment_range^2 +
  coefs["review_length_10words:product_typesearch"] * mean_length +
  coefs["rating:product_typesearch"] * mean_rating

pred_df <- data.frame(
  sentiment = rep(sentiment_range, 2),
  predicted = c(exp(pred_experience), exp(pred_search)),
  product_type = rep(c("Experience", "Search"), each = length(sentiment_range))
)

ggplot(pred_df, aes(x = sentiment, y = predicted, color = product_type)) +
  geom_line(linewidth = 1) +
  scale_color_manual(values = c("Experience" = "#E69F00", "Search" = "#0072B2")) +
  labs(title = "Predicted Helpful Votes by Sentiment Score and Product Type",
       subtitle = "All other predictors held at their mean values",
       x = "Sentiment Score", y = "Predicted Helpful Votes", color = "Product Type") +
  theme_minimal()

# Average marginal effects
mean_data <- data.frame(
  rating = mean(full_sample_cleaned$rating),
  sentiment_score = mean(full_sample_cleaned$sentiment_score),
  review_length_10words = mean(full_sample_cleaned$review_length_10words),
  verified_purchase = TRUE,
  has_image = FALSE,
  year_centered = 0
)

get_marginal_effect <- function(predictor, delta = 1) {
  mean_data_high <- mean_data
  mean_data_high[[predictor]] <- mean_data_high[[predictor]] + delta
  base_exp <- predict(model_nb_final, newdata = cbind(mean_data, product_type = "experience"), type = "response")
  high_exp <- predict(model_nb_final, newdata = cbind(mean_data_high, product_type = "experience"), type = "response")
  base_srch <- predict(model_nb_final, newdata = cbind(mean_data, product_type = "search"), type = "response")
  high_srch <- predict(model_nb_final, newdata = cbind(mean_data_high, product_type = "search"), type = "response")
  data.frame(predictor = predictor,
             experience = round(high_exp - base_exp, 4),
             search = round(high_srch - base_srch, 4))
}

marginal_effects_continuous <- bind_rows(
  get_marginal_effect("rating"),
  get_marginal_effect("sentiment_score"),
  get_marginal_effect("review_length_10words"),
  get_marginal_effect("year_centered")
)

# Binary predictors
base_exp  <- predict(model_nb_final, newdata = cbind(mean_data, product_type = "experience"), type = "response")
base_srch <- predict(model_nb_final, newdata = cbind(mean_data, product_type = "search"),     type = "response")

mean_data_image <- mean_data; mean_data_image$has_image <- TRUE
mean_data_unverified <- mean_data; mean_data_unverified$verified_purchase <- FALSE

image_exp <- predict(model_nb_final, newdata = cbind(mean_data_image, product_type = "experience"), type = "response")
image_srch <- predict(model_nb_final, newdata = cbind(mean_data_image, product_type = "search"), type = "response")
unver_exp <- predict(model_nb_final, newdata = cbind(mean_data_unverified, product_type = "experience"), type = "response")
unver_srch <- predict(model_nb_final, newdata = cbind(mean_data_unverified, product_type = "search"), type = "response")

binary_effects <- data.frame(
  predictor = c("has_image", "verified_purchase"),
  experience = c(round(image_exp  - base_exp,  4), round(base_exp  - unver_exp,  4)),
  search = c(round(image_srch - base_srch, 4), round(base_srch - unver_srch, 4))
)

all_marginal_effects <- bind_rows(marginal_effects_continuous, binary_effects)
print(all_marginal_effects)

# SECTION 5 — TWO-STAGE SENTIMENT ANALYSIS

# Redefine variables needed for prediction curves
sentiment_range <- seq(-1.5, 1.5, by = 0.01)
mean_length <- mean(full_sample_cleaned$review_length_10words)
mean_rating <- mean(full_sample_cleaned$rating)

# Create binary outcome variable
full_sample_cleaned <- full_sample_cleaned |>
  mutate(has_votes = as.integer(helpful_vote > 0))

# Stage 1: Logistic regression 
model_logistic <- glm(has_votes ~ sentiment_score +
                        I(sentiment_score^2) + rating +
                        review_length_10words + verified_purchase +
                        has_image + year_centered + product_type +
                        product_type * sentiment_score +
                        product_type * I(sentiment_score^2) +
                        product_type * rating +
                        product_type * review_length_10words +
                        product_type * verified_purchase +
                        product_type * has_image,
                      data = full_sample_cleaned,
                      family = binomial(link = "logit"))
summary(model_logistic)

# Stage 2: NB on voted reviews only
sample_with_votes <- full_sample_cleaned |> filter(helpful_vote > 0)
cat("Reviews with at least 1 vote:", nrow(sample_with_votes), "\n")

model_nb_votes_only <- glm.nb(helpful_vote ~ sentiment_score +
                                I(sentiment_score^2) + rating +
                                review_length_10words + verified_purchase +
                                has_image + year_centered + product_type +
                                product_type * sentiment_score +
                                product_type * I(sentiment_score^2) +
                                product_type * rating +
                                product_type * review_length_10words +
                                product_type * verified_purchase +
                                product_type * has_image,
                              data = sample_with_votes,
                              init.theta = 0.16,
                              control = glm.control(maxit = 200))
summary(model_nb_votes_only)

# Sentiment coefficient comparison table
get_row <- function(model, model_name, product_type, coef_name, interaction_name = NULL) {
  coefs <- coef(model)
  ses <- sqrt(diag(vcov(model)))
  pvals <- summary(model)$coefficients[, "Pr(>|z|)"]

  if (!is.null(interaction_name)) {
    est <- coefs[coef_name] + coefs[interaction_name]
    se <- sqrt(ses[coef_name]^2 + ses[interaction_name]^2)
    pval <- pvals[interaction_name]
  } else {
    est <- coefs[coef_name]
    se <- ses[coef_name]
    pval <- pvals[coef_name]
  }

  data.frame(
    Model = model_name,
    Product_Type = product_type,
    Coefficient = round(est, 4),
    SE = round(se, 4),
    CI_Lower = round(est - 1.96 * se, 4),
    CI_Upper = round(est + 1.96 * se, 4),
    P_Value = round(pval, 4),
    IRR = ifelse(grepl("Logistic", model_name), NA, round(exp(est), 4))
  )
}

sentiment_table <- bind_rows(
  get_row(model_nb_final, "All Reviews (NB)", "Experience", "sentiment_score"),
  get_row(model_nb_final, "All Reviews (NB)", "Search", "sentiment_score", "sentiment_score:product_typesearch"),
  get_row(model_logistic, "Any Votes (Logistic)", "Experience", "sentiment_score"),
  get_row(model_logistic, "Any Votes (Logistic)", "Search", "sentiment_score", "sentiment_score:product_typesearch"),
  get_row(model_nb_votes_only, "Voted Reviews Only (NB)","Experience", "sentiment_score"),
  get_row(model_nb_votes_only, "Voted Reviews Only (NB)","Search", "sentiment_score", "sentiment_score:product_typesearch")
)

# Clean formatted table
sentiment_table_clean <- sentiment_table |>
  dplyr::select(-IRR) |>
  dplyr::mutate(
    P_Value = ifelse(P_Value < 0.001, "<0.001", as.character(round(P_Value, 3))),
    Significance = dplyr::case_when(
      P_Value == "<0.001"  ~ "***",
      as.numeric(P_Value) < 0.01  ~ "**",
      as.numeric(P_Value) < 0.05  ~ "*",
      as.numeric(P_Value) < 0.1   ~ ".",
      TRUE  ~ ""
    ),
    CI = paste0("[", CI_Lower, ", ", CI_Upper, "]"),
    Model = dplyr::case_when(
      Model == "All Reviews (NB)"  ~ "Main Model (NB)",
      Model == "Any Votes (Logistic)"  ~ "Stage 1 (Logistic)",
      Model == "Voted Reviews Only (NB)" ~ "Stage 2 (NB)",
      TRUE ~ Model
    )
  ) |>
  dplyr::select(Model, Product_Type, Coefficient, SE, CI, P_Value, Significance)

print(sentiment_table_clean, row.names = FALSE)

write.csv(sentiment_table,
          "~/Desktop/Master Theses/Data Analysis/sentiment_comparison_table.csv",
          row.names = FALSE)

# Sentiment coefficient comparison bar chart
get_sentiment_effects <- function(model, model_name) {
  coefs <- coef(model)
  vcov_mat <- vcov(model)
  main_effect <- coefs["sentiment_score"]
  interaction <- coefs["sentiment_score:product_typesearch"]
  se_experience <- sqrt(vcov_mat["sentiment_score", "sentiment_score"])
  se_search <- sqrt(
    vcov_mat["sentiment_score", "sentiment_score"] +
      vcov_mat["sentiment_score:product_typesearch", "sentiment_score:product_typesearch"] +
      2 * vcov_mat["sentiment_score", "sentiment_score:product_typesearch"]
  )
  data.frame(
    Model = model_name,
    product_type = c("Experience", "Search"),
    coefficient  = c(main_effect, main_effect + interaction),
    se = c(se_experience, se_search)
  )
}

sentiment_comparison <- bind_rows(
  get_sentiment_effects(model_nb_final, "All Reviews\n(Negative Binomial)"),
  get_sentiment_effects(model_logistic, "Any Votes\n(Logistic Regression)"),
  get_sentiment_effects(model_nb_votes_only, "Voted Reviews Only\n(Negative Binomial)")
) |>
  mutate(
    ci_lower = coefficient - 1.96 * se,
    ci_upper = coefficient + 1.96 * se,
    Model = factor(Model, levels = c("All Reviews\n(Negative Binomial)",
                                     "Any Votes\n(Logistic Regression)",
                                     "Voted Reviews Only\n(Negative Binomial)"))
  )

ggplot(sentiment_comparison, aes(x = Model, y = coefficient, fill = product_type)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.9), alpha = 0.8) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                position = position_dodge(width = 0.9),
                width = 0.2, color = "gray30") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_fill_manual(values = c("Experience" = "#E69F00", "Search" = "#0072B2")) +
  labs(title = "Sentiment Coefficient Across Three Models",
       subtitle = "More negative = stronger negative effect of positive sentiment on helpfulness",
       x = "", y = "Sentiment Coefficient", fill = "Product Type",
       caption = "Error bars show 95% confidence intervals.") +
  theme_minimal() +
  theme(legend.position = "bottom", plot.caption = element_text(hjust = 0))

# Sentiment prediction curves across three models
get_predictions <- function(model, model_name) {
  coefs <- coef(model)
  pred_experience <- coefs["(Intercept)"] +
    coefs["sentiment_score"] * sentiment_range +
    coefs["I(sentiment_score^2)"] * sentiment_range^2 +
    coefs["review_length_10words"] * mean_length +
    coefs["rating"] * mean_rating +
    coefs["year_centered"] * 0
  pred_search <- pred_experience +
    coefs["product_typesearch"] +
    coefs["sentiment_score:product_typesearch"] * sentiment_range +
    coefs["I(sentiment_score^2):product_typesearch"] * sentiment_range^2 +
    coefs["review_length_10words:product_typesearch"] * mean_length +
    coefs["rating:product_typesearch"] * mean_rating
  data.frame(
    sentiment = rep(sentiment_range, 2),
    predicted = c(exp(pred_experience), exp(pred_search)),
    product_type = rep(c("Experience", "Search"), each = length(sentiment_range)),
    model = model_name
  )
}

pred_combined <- bind_rows(
  get_predictions(model_nb_final, "All Reviews\n(Negative Binomial)"),
  get_predictions(model_logistic, "Any Votes\n(Logistic Regression)"),
  get_predictions(model_nb_votes_only, "Voted Reviews Only\n(Negative Binomial)")
)

pred_combined_pct <- pred_combined |>
  group_by(model, product_type) |>
  mutate(
    neutral_pred = predicted[which.min(abs(sentiment))],
    pct_change   = (predicted - neutral_pred) / neutral_pred * 100
  )

model_labels <- c(
  "All Reviews\n(Negative Binomial)" = "Main Model:\nAll Reviews",
  "Any Votes\n(Logistic Regression)" = "Stage 1:\nAny Votes?",
  "Voted Reviews Only\n(Negative Binomial)" = "Stage 2:\nHow Many Votes?"
)

ggplot(pred_combined_pct, aes(x = sentiment, y = pct_change, color = product_type)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c("Experience" = "#E69F00", "Search" = "#0072B2")) +
  facet_wrap(~ model, labeller = labeller(model = model_labels)) +
  labs(title = "Effect of Sentiment on Helpfulness Across Two Stages",
       subtitle = "% change in predicted helpfulness relative to neutral sentiment",
       x = "Sentiment Score",
       y = "% Change from Neutral Sentiment",
       color = "Product Type") +
  theme_minimal() +
  theme(legend.position = "bottom")
