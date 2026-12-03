# ==================================================================
# AX analysis: When and where does X crime occur in Chicago,
#              and what characteristics are associated with it?
#
# STORYLINE
#   PART 1: Get and prepare the data
#   PART 2: The big picture: which crimes happen, and where?
#           (crime types, location types, which crime goes with
#            which location, maps)
#   PART 3: Focus on Homicides: when, where and with what characteristics?
#   PART 4: Combinations of characteristics (association rules)
#   PART 5: Features: PCA, models and AUC
#   PART 6: Report findings
#
# ==================================================================

library(arules)     # association rules (load first so dplyr wins name clashes)
library(dplyr)      # data manipulation: filter, mutate, group_by, summarise
library(ggplot2)    # charts and maps
library(readr)      # read CSV files
library(lubridate)  # dates and times
library(rpart)      # decision tree
library(pROC)       # ROC curves and AUC


# ##################################################################
# PART 1: GET AND PREPARE THE DATA
# ##################################################################

# ==================================================================
# 1. SETTINGS
# ==================================================================

target_crime <- "HOMICIDE"   
start_year   <- 2015
end_year     <- 2025

set.seed(42)                 

# ==================================================================
# 2. GET THE DATA
# ==================================================================
options(timeout = 1200)
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

base_url <- "https://data.cityofchicago.org/resource/ijzp-q8t2.csv"
columns  <- paste("date", "primary_type", "description", "location_description",
                  "arrest", "domestic", "block", "latitude", "longitude", sep = ",")

all_years <- list()

for (yr in start_year:end_year) {
  file <- paste0("data/raw/crimes_map_", yr, ".csv")
  
  if (!file.exists(file)) {
    message("Downloading ", yr, "...")
    url <- paste0(base_url,
                  "?$select=", columns,
                  "&$where=year=", yr,
                  "&$limit=1000000")
    download.file(url, file, mode = "wb")
  }
  
  all_years[[as.character(yr)]] <- read_csv(file, show_col_types = FALSE,
                                            col_types = cols(.default = "c"))
}

crimes <- bind_rows(all_years)
rm(all_years)

nrow(crimes)
glimpse(crimes)

# ==================================================================
# 3. CLEAN THE DATA
# ==================================================================

# Missing or empty values per column ----
sapply(crimes, function(col) sum(is.na(col) | col == ""))

# Fix column types ----
crimes <- crimes |>
  mutate(
    date= ymd_hms(date),
    arrest = arrest == "true",
    domestic = domestic == "true",
    latitude   = as.numeric(latitude),
    longitude = as.numeric(longitude)
  )

# Remove rows without a date or crime type ----
crimes <- crimes |>
  filter(!is.na(date), !is.na(primary_type))

#Fill empty location descriptions ----
crimes <- crimes |>
  mutate(location_description = if_else(is.na(location_description) |
                                          location_description == "",
                                        "UNKNOWN", location_description))

#Merge a crime type that was renamed over the years ----
crimes <- crimes |>
  mutate(primary_type = if_else(primary_type == "CRIM SEXUAL ASSAULT",
                                "CRIMINAL SEXUAL ASSAULT", primary_type))

#Coordinates outside Chicago are errors: set them to missing ----
crimes <- crimes |>
  mutate(
    outside   = !(latitude > 41.6 & latitude < 42.1 &
                    longitude > -88.0 & longitude < -87.5),
    latitude  = if_else(outside %in% TRUE, NA_real_, latitude),
    longitude = if_else(outside %in% TRUE, NA_real_, longitude)
  ) |>
  select(-outside)

#Remove crimes recorded at exactly 00:00:00 ----
crimes <- crimes |>
  filter(!(hour(date) == 0 & minute(date) == 0 & second(date) == 0))

nrow(crimes)


# ==================================================================
# 4. CREATE NEW FEATURES (feature engineering)
# ==================================================================

crimes <- crimes |>
  mutate(
    hour= hour(date),
    weekday = wday(date, label = TRUE, week_start = 1),
    month = month(date, label = TRUE),
    year= year(date),
    
    time_of_day = case_when(
      hour <= 5  ~ "Night (0-5)",
      hour <= 11 ~ "Morning (6-11)",
      hour <= 17 ~ "Afternoon (12-17)",
      TRUE  ~ "Evening (18-23)"
    ),
    weekend = if_else(weekday %in% c("Sat", "Sun"), "Weekend", "Weekday"),
    season = case_when(
      month %in% c("Dec", "Jan", "Feb") ~ "Winter",
      month %in% c("Mar", "Apr", "May") ~ "Spring",
      month %in% c("Jun", "Jul", "Aug") ~ "Summer",
      TRUE ~ "Fall"
    ),
    
    is_target = if_else(primary_type == target_crime, "yes", "no")
  )

# ---- Simplify locations: keep the 15 most common, the rest become "OTHER" ----
top_locations <- crimes |>
  count(location_description, sort = TRUE) |>
  head(15) |>
  pull(location_description)

crimes <- crimes |>
  mutate(location = if_else(location_description %in% top_locations,
                            location_description, "OTHER"))

# ---- Turn categories into factors with a sensible order ----
crimes <- crimes |>
  mutate(
    weekday = factor(weekday, ordered = FALSE),
    month   = factor(month, ordered = FALSE),
    time_of_day = factor(time_of_day, levels = c("Night (0-5)", "Morning (6-11)",
                                                 "Afternoon (12-17)", "Evening (18-23)")),
    season  = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),
    weekend = factor(weekend),
    location= factor(location),
    is_target = factor(is_target, levels = c("no", "yes"))
  )


# ==================================================================
# 5. SPLIT INTO TRAINING AND TEST SET
# ==================================================================
test_rows <- sample(nrow(crimes), size = round(0.2 * nrow(crimes)))
test_set  <- crimes[test_rows, ]
train_set <- crimes[-test_rows, ]
rm(crimes)

nrow(train_set)
nrow(test_set)


# ##################################################################
# PART 2: THE BIG PICTURE - WHICH CRIMES HAPPEN, AND WHERE?
# ##################################################################

# ==================================================================
# 6. WHICH TYPES OF CRIME ARE MOST COMMON?
# ==================================================================

crime_types <- train_set |>
  count(primary_type, sort = TRUE) |>
  mutate(percent = round(100 * n / sum(n), 1))
head(crime_types, 15)

ggplot(head(crime_types, 15), aes(x = n, y = reorder(primary_type, n))) +
  geom_col(fill = "steelblue") +
  labs(title = "15 most common crime types", x = "Number of crimes", y = NULL)


# ==================================================================
# 7. WHICH TYPES OF LOCATION ARE MOST COMMON?
# ==================================================================

location_types <- train_set |>
  count(location_description, sort = TRUE) |>
  mutate(percent = round(100 * n / sum(n), 1))
head(location_types, 15)

ggplot(head(location_types, 15), aes(x = n, y = reorder(location_description, n))) +
  geom_col(fill = "steelblue") +
  labs(title = "15 most common location types", x = "Number of crimes", y = NULL)


# ==================================================================
# 8. WHICH CRIME GOES WITH WHICH TYPE OF LOCATION?
# ==================================================================

top10_types     <- head(crime_types$primary_type, 10)
top10_locations <- head(location_types$location_description, 10)

crime_by_location <- train_set |>
  filter(primary_type %in% top10_types,
         location_description %in% top10_locations) |>
  count(primary_type, location_description) |>
  group_by(primary_type) |>
  mutate(percent = round(100 * n / sum(n))) |>
  ungroup()

ggplot(crime_by_location,
       aes(x = location_description, y = primary_type, fill = percent)) +
  geom_tile() +
  geom_text(aes(label = percent), size = 3) +
  scale_fill_gradient(low = "white", high = "firebrick") +
  labs(title = "Where does each crime type happen? (% of each row)",
       x = NULL, y = NULL, fill = "%") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# ==================================================================
# 9. WHICH SPECIFIC LOCATIONS (BLOCKS) HAVE THE MOST CRIME?
# ==================================================================
train_set |>
  count(block, sort = TRUE) |>
  head(15)


# ==================================================================
# 10. MAPS: WHERE IN CHICAGO DOES CRIME HAPPEN?
# ==================================================================
map_sample <- train_set |>
  filter(!is.na(latitude)) |>
  slice_sample(n = 100000)

# All crimes ----
ggplot(map_sample, aes(x = longitude, y = latitude)) +
  geom_point(size = 0.1, alpha = 0.1, color = "steelblue") +
  coord_quickmap() +
  labs(title = "All crimes (sample of 100,000)", x = NULL, y = NULL)

# The 6 most common crime types side by side ----
top6_types <- head(crime_types$primary_type, 6)

ggplot(filter(map_sample, primary_type %in% top6_types),
       aes(x = longitude, y = latitude)) +
  geom_point(size = 0.1, alpha = 0.1, color = "firebrick") +
  coord_quickmap() +
  facet_wrap(~ primary_type) +
  labs(title = "Where do the 6 most common crime types happen?", x = NULL, y = NULL) +
  theme(axis.text = element_blank())

#Hotspots: where are crimes most concentrated? ----
ggplot(map_sample, aes(x = longitude, y = latitude)) +
  stat_density_2d(aes(fill = after_stat(level)), geom = "polygon", alpha = 0.5) +
  scale_fill_gradient(low = "yellow", high = "red") +
  coord_quickmap() +
  labs(title = "Crime hotspots (density)", x = NULL, y = NULL, fill = "Density")

# ##################################################################
# PART 3: FOCUS ON THE TARGET CRIME
# ##################################################################
# Two questions for every characteristic:
# 1.how many target crimes happen there?
# 2.how much more likely is the target crime there than on average?
#          lift = (share of target crime in this group) / (share overall)
#          lift 1 = average, 2 = twice as likely, 0.5 = half as likely

target <- train_set |> filter(is_target == "yes")
overall_rate <- mean(train_set$is_target == "yes")

nrow(target) # number of target crimes in the training set
overall_rate # share of all crimes

count_and_lift <- function(data, column) {
  data |>
    group_by(.data[[column]]) |>
    summarise(
      all_crimes= n(),
      target_crimes= sum(is_target == "yes")
    ) |>
    mutate(
      rate= target_crimes / all_crimes,
      lift= round(rate / overall_rate, 2)
    ) |>
    arrange(desc(lift))
}


# ==================================================================
# 11. WHAT KINDS OF THE TARGET CRIME ARE THERE?
# ==================================================================

target |>
  count(description, sort = TRUE)


# ==================================================================
# 12. WHEN DOES IT HAPPEN?
# ==================================================================

#Hour of day ----
by_hour <- count_and_lift(train_set, "hour")

ggplot(by_hour, aes(x = hour, y = target_crimes)) +
  geom_col(fill = "steelblue") +
  labs(title = paste(target_crime, "by hour of day"),
       x = "Hour of day", y = "Number of crimes")

ggplot(by_hour, aes(x = hour, y = lift)) +
  geom_line(color = "firebrick", linewidth = 1) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  labs(title = paste("Lift of", target_crime, "by hour (above 1 = more likely)"),
       x = "Hour of day", y = "Lift")

#Time of day, weekday, weekend, season ----
by_time_of_day <- count_and_lift(train_set, "time_of_day")
by_weekday     <- count_and_lift(train_set, "weekday")
by_season      <- count_and_lift(train_set, "season")
by_time_of_day
by_weekday
count_and_lift(train_set, "weekend")
by_season

#Day of week x hour ----
target |>
  count(weekday, hour) |>
  ggplot(aes(x = hour, y = weekday, fill = n)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "firebrick") +
  labs(title = paste(target_crime, "by weekday and hour"),
       x = "Hour of day", y = NULL, fill = "Crimes")

# Per year ----
target |>
  count(year) |>
  ggplot(aes(x = year, y = n)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_point(color = "steelblue") +
  labs(title = paste(target_crime, "per year"), x = NULL, y = "Number of crimes")


# ==================================================================
# 13. WHERE DOES IT HAPPEN?
# ==================================================================

#Type of location ----
by_location <- count_and_lift(train_set, "location")
by_location

ggplot(by_location, aes(x = lift, y = reorder(location, lift))) +
  geom_col(fill = "steelblue") +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(title = paste("Lift of", target_crime, "by location type"),
       x = "Lift (1 = average)", y = NULL)

#Exact location descriptions (not grouped) ----
target |>
  count(location_description, sort = TRUE) |>
  head(15)

#Specific blocks with the most target crimes ----
target |>
  count(block, sort = TRUE) |>
  head(15)

#Map of the target crime over all crimes ----
ggplot() +
  geom_point(data = map_sample, aes(x = longitude, y = latitude),
             size = 0.1, alpha = 0.1, color = "grey70") +
  geom_point(data = filter(target, !is.na(latitude)),
             aes(x = longitude, y = latitude),
             size = 0.3, alpha = 0.3, color = "firebrick") +
  coord_quickmap() +
  labs(title = paste(target_crime, "(red) over all crimes (grey)"), x = NULL, y = NULL)

#Hotspots of the target crime ----
ggplot(filter(target, !is.na(latitude)), aes(x = longitude, y = latitude)) +
  geom_point(data = map_sample, size = 0.1, alpha = 0.05, color = "grey70") +
  stat_density_2d(aes(fill = after_stat(level)), geom = "polygon", alpha = 0.5) +
  scale_fill_gradient(low = "yellow", high = "red") +
  coord_quickmap() +
  labs(title = paste(target_crime, "hotspots"), x = NULL, y = NULL, fill = "Density")


# ==================================================================
# 14. WHAT OTHER CHARACTERISTICS ARE ASSOCIATED WITH IT?
# ==================================================================

count_and_lift(train_set, "domestic")
count_and_lift(train_set, "arrest")

train_set |>
  group_by(is_target) |>
  summarise(
    crimes       = n(),
    pct_domestic = round(100 * mean(domestic), 1),
    pct_arrest   = round(100 * mean(arrest), 1)
  )


# ##################################################################
# PART 4: COMBINATIONS OF CHARACTERISTICS (ASSOCIATION RULES)
# ##################################################################
#   support = share of ALL crimes with these characteristics AND the target
#   confidence = of the crimes with these characteristics, share that are the target
#   lift= confidence / overall rate

# ==================================================================
# 15. ASSOCIATION RULES
# ==================================================================

rules_data <- train_set |>
  transmute(
    time_of_day,
    weekend,
    season,
    location,
    domestic = if_else(domestic, "Domestic", "Not domestic"),
    arrest   = if_else(arrest, "Arrest", "No arrest"),
    crime    = if_else(is_target == "yes", target_crime, "Other crime")
  ) |>
  mutate(across(everything(), as.factor))

transactions <- as(as.data.frame(rules_data), "transactions")

min_support <- 30 / nrow(rules_data)    # a rule needs at least 30 target crimes

rules <- apriori(
  transactions,
  parameter  = list(support = min_support, confidence = 0.0001,
                    minlen = 2, maxlen = 4),
  appearance = list(rhs = paste0("crime=", target_crime), default = "lhs")
)

rules_sorted <- sort(rules, by = "lift")
inspect(head(rules_sorted, 15))


# ##################################################################
# PART 5: FEATURES - PCA, MODELS AND AUC
# ##################################################################
# Question: which features best tell the target crime apart from
# other crimes?
#
# ==================================================================
# 16. PREPARE THE DATA FOR MACHINE LEARNING
# ==================================================================

# Balance the training data (1:1) ----
train_yes <- train_set |> filter(is_target == "yes")
train_no  <- train_set |> filter(is_target == "no") |>
  slice_sample(n = nrow(train_yes))

model_data <- bind_rows(train_yes, train_no)
table(model_data$is_target)

#One-hot encoding
feature_formula <- ~ time_of_day + weekday + season + location + domestic

X_train <- model.matrix(feature_formula, data = model_data)[, -1] # drop intercept
X_test  <- model.matrix(feature_formula, data = test_set)[, -1]

dim(X_train)  # rows x number of 0/1 columns
head(X_train[, 1:6])

# removed columns that never change (they carry no information)
keep<- apply(X_train, 2, sd) > 0
X_train<- X_train[, keep]
X_test<- X_test[, keep]


# ==================================================================
# 17. PCA (PRINCIPAL COMPONENT ANALYSIS)
# ==================================================================

pca <- prcomp(X_train, center = TRUE, scale. = TRUE)

#How much information (variance) does each component keep? ----
variance_explained <- pca$sdev^2 / sum(pca$sdev^2)
cumulative <- cumsum(variance_explained)

pca_variance <- data.frame(
  component = seq_along(variance_explained),
  variance= round(100 * variance_explained, 1),
  cumulative = round(100 * cumulative, 1)
)
head(pca_variance, 15)

ggplot(head(pca_variance, 20), aes(x = component, y = variance)) +
  geom_col(fill = "steelblue") +
  geom_line(aes(y = cumulative / 5), color = "firebrick") +
  labs(title = "Variance explained by each component (scree plot)",
       subtitle = "Bars = % per component; red line = cumulative % (divided by 5)",
       x = "Principal component", y = "% of variance")

# number of components needed to keep 80% of the information
n_components <- which(cumulative >= 0.80)[1]
n_components

#What does each component mean? (loadings) ----
# Large positive or negative values = features that drive that component
for (pc in 1:2) {
  loadings <- pca$rotation[, pc]
  cat("\nPC", pc, "- strongest features:\n")
  print(round(loadings[order(abs(loadings), decreasing = TRUE)][1:8], 2))
}

#Do target and other crimes separate on PC1 and PC2? ----
pca_scores <- data.frame(PC1 = pca$x[, 1], PC2 = pca$x[, 2],
                         is_target = model_data$is_target)

ggplot(slice_sample(pca_scores, n = min(20000, nrow(pca_scores))),
       aes(x = PC1, y = PC2, color = is_target)) +
  geom_jitter(size = 0.5, alpha = 0.3, width = 0.1, height = 0.1) +
  scale_color_manual(values = c(no = "grey60", yes = "firebrick")) +
  labs(title = "Crimes on the first two principal components",
       color = paste("Is", target_crime))


# ==================================================================
# 18. TRAIN THREE MODELS
# ==================================================================

#Decision tree (original features) ----
tree_model <- rpart(
  is_target ~ time_of_day + weekday + season + location + domestic,
  data    = model_data,
  method  = "class",
  control = rpart.control(cp = 0.001, maxdepth = 5)
)

#Logistic regression (original features) ----
logit_model <- glm(
  is_target ~ time_of_day + weekday + season + location + domestic,
  data   = model_data,
  family = binomial
)

#Logistic regression on the PCA components ----
pca_train <- data.frame(pca$x[, 1:n_components], is_target = model_data$is_target)
logit_pca_model <- glm(is_target ~ ., data = pca_train, family = binomial)


# ==================================================================
# 19. EVALUATE ON THE TEST SET: ROC CURVE AND AUC
# ==================================================================

#Predicted probabilities for the test set ----
test_set$prob_tree  <- predict(tree_model, newdata = test_set, type = "prob")[, "yes"]
test_set$prob_logit <- predict(logit_model, newdata = test_set, type = "response")

pca_test <- data.frame(predict(pca, newdata = X_test)[, 1:n_components])
test_set$prob_pca <- predict(logit_pca_model, newdata = pca_test, type = "response")

#ROC curves and AUC ----
roc_tree  <- roc(test_set$is_target, test_set$prob_tree,  levels = c("no", "yes"), direction = "<")
roc_logit <- roc(test_set$is_target, test_set$prob_logit, levels = c("no", "yes"), direction = "<")
roc_pca  <- roc(test_set$is_target, test_set$prob_pca,   levels = c("no", "yes"), direction = "<")

auc_table <- data.frame(
  model = c("Decision tree", "Logistic regression", "Logistic regression on PCA"),
  AUC = round(c(auc(roc_tree), auc(roc_logit), auc(roc_pca)), 3)
)
auc_table

ggroc(list("Decision tree"       = roc_tree,
           "Logistic regression" = roc_logit,
           "Logistic on PCA"     = roc_pca)) +
  geom_abline(slope = 1, intercept = 1, linetype = "dashed", color = "grey50") +
  labs(title = "ROC curves on the test set", color = "Model")

#Confusion matrix, precision and recall (best model, threshold 0.5) ----
best_model <- auc_table$model[which.max(auc_table$AUC)]
best_prob  <- switch(best_model,
                     "Decision tree"              = test_set$prob_tree,
                     "Logistic regression"        = test_set$prob_logit,
                     "Logistic regression on PCA" = test_set$prob_pca)
best_model

predicted <- if_else(best_prob > 0.5, "yes", "no")
table(actual = test_set$is_target, predicted = predicted)

true_pos<- sum(test_set$is_target == "yes" & predicted == "yes")
false_pos <- sum(test_set$is_target == "no"  & predicted == "yes")
false_neg <- sum(test_set$is_target == "yes" & predicted == "no")
c(precision = round(true_pos / (true_pos + false_pos), 3),
  recall = round(true_pos / (true_pos + false_neg), 3))


# ==================================================================
# 20. WHICH FEATURES MATTER MOST?
# ==================================================================

#Decision tree: feature importance ----
tree_importance <- round(tree_model$variable.importance, 1)
tree_importance

barplot(sort(tree_importance), horiz = TRUE, las = 1, col = "steelblue",
        main = "Decision tree: feature importance", cex.names = 0.8)

#Logistic regression: odds ratios ----
# How much each characteristic multiplies the odds of the target crime
odds_ratios <- sort(round(exp(coef(logit_model))[-1], 2), decreasing = TRUE)
odds_ratios


# ##################################################################
# PART 6: SUMMARY OF FINDINGS
# ##################################################################

cat("\n======== FINDINGS FOR", target_crime, "========\n")

cat("\nWHEN\n")
cat("Hour with the most cases:     ", by_hour$hour[which.max(by_hour$target_crimes)], ":00\n")
cat("Hour with the highest lift:   ", by_hour$hour[which.max(by_hour$lift)],
    ":00 (lift", max(by_hour$lift), ")\n")
cat("Time of day with highest lift:", as.character(by_time_of_day$time_of_day[1]),
    "(lift", by_time_of_day$lift[1], ")\n")
cat("Weekday with highest lift:    ", as.character(by_weekday$weekday[1]),
    "(lift", by_weekday$lift[1], ")\n")
cat("Season with highest lift:     ", as.character(by_season$season[1]),
    "(lift", by_season$lift[1], ")\n")

cat("\nWHERE\n")
most_cases <- by_location[which.max(by_location$target_crimes), ]
cat("Location type with most cases:", as.character(most_cases$location),
    "(", most_cases$target_crimes, "cases )\n")
cat("Location type highest lift:   ", as.character(by_location$location[1]),
    "(lift", by_location$lift[1], ")\n")

cat("\nSTRONGEST COMBINATION (association rule)\n")
inspect(head(rules_sorted, 1))

cat("\nFEATURES\n")
cat("PCA components for 80% of variance:", n_components, "\n")
print(auc_table)
cat("Most important features (decision tree):\n")
print(head(tree_importance, 3))
cat("Strongest odds ratios (logistic regression):\n")
print(head(odds_ratios, 5))