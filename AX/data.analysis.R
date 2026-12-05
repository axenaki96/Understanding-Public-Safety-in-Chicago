# ---- Setup ----
if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, janitor, class, pROC, arules)

# ---- Raw data (downloaded once per year, saved in data/raw) ----
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
options(timeout = 1200)
cols <- "date,primary_type,description,location_description,arrest,domestic,district,community_area,latitude,longitude"

download_year <- function(y) {
  f <- paste0("data/raw/crimes_dist_", y, ".csv")
  url <- paste0("https://data.cityofchicago.org/resource/ijzp-q8t2.csv?$select=", cols,
                "&$where=year=", y, "&$limit=1000000")
  for (try in 1:5) {
    if (file.exists(f)) break
    ok <- tryCatch({ download.file(url, f, mode = "wb", quiet = TRUE); TRUE },
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (!ok) {
      if (file.exists(f)) file.remove(f)          # remove a broken half-download
      message("Year ", y, ": server busy, retrying in 30 seconds (try ", try, " of 5)")
      Sys.sleep(30)
    }
  }
  if (!file.exists(f)) stop("Could not download ", y, ". Wait a few minutes and run again.")
  read_csv(f, show_col_types = FALSE, col_types = cols(.default = "c"))
}

crimes_raw <- map(2015:2025, download_year) |> list_rbind()

# ---- Data clean-up (same as team) + homicide target ----
crimes_ax <- crimes_raw |>
  clean_names() |>
  mutate(date_time = ymd_hms(date), hour = hour(date_time), minute = minute(date_time)) |>
  mutate(arrest = arrest == "true", domestic = domestic == "true",
         latitude = as.numeric(latitude), longitude = as.numeric(longitude)) |>
  mutate(primary_type = if_else(primary_type == "CRIM SEXUAL ASSAULT",
                                "CRIMINAL SEXUAL ASSAULT", primary_type)) |>
  mutate(location_description = case_when(
    is.na(location_description) ~ "UNKNOWN",
    location_description == "PARKING LOT/GARAGE(NON.RESID.)" ~ "PARKING LOT / GARAGE (NON RESIDENTIAL)",
    location_description == "RESIDENCE PORCH/HALLWAY"        ~ "RESIDENCE - PORCH / HALLWAY",
    location_description == "OTHER (SPECIFY)"                ~ "OTHER",
    location_description == "RESIDENTIAL YARD (FRONT/BACK)"  ~ "RESIDENCE - YARD (FRONT / BACK)",
    location_description == "RESIDENCE-GARAGE"               ~ "RESIDENCE - GARAGE",
    location_description == "SCHOOL, PUBLIC, BUILDING"       ~ "SCHOOL - PUBLIC BUILDING",
    location_description == "SCHOOL, PUBLIC, GROUNDS"        ~ "SCHOOL - PUBLIC GROUNDS",
    location_description == "HOSPITAL BUILDING/GROUNDS"      ~ "HOSPITAL BUILDING / GROUNDS",
    location_description == "HOTEL/MOTEL"                    ~ "HOTEL / MOTEL",
    TRUE ~ location_description
  )) |>
  mutate(time_bucket = case_when(
    hour == 0 & minute == 0 ~ "midnight-exact",
    hour <= 5  ~ "night",
    hour <= 11 ~ "morning",
    hour <= 17 ~ "afternoon",
    TRUE       ~ "evening"
  )) |>
  mutate(district = if_else(district == "16", "016", district)) |>
  mutate(homicide = factor(if_else(primary_type == "HOMICIDE", "homicide", "other"),
                           levels = c("other", "homicide")))

# ---- Modeling data prep ----
crimes_model <- crimes_ax |>
  mutate(location = fct_lump_n(location_description, n = 25,
                               other_level = "ALL OTHER LOCATIONS")) |>
  filter(!location %in% c("ALL OTHER LOCATIONS", "OTHER"),
         !is.na(date_time), !is.na(district), !district %in% c("031", "061")) |>
  mutate(
    location    = droplevels(location),
    domestic    = factor(domestic, levels = c(FALSE, TRUE),
                         labels = c("not_domestic", "domestic")),
    time_bucket = factor(time_bucket, levels = c("midnight-exact", "night", "morning",
                                                 "afternoon", "evening")),
    district    = factor(district)
  ) |>
  # arrest happens after the crime and description reveals the type: excluded
  select(homicide, location, domestic, time_bucket, district, hour, latitude, longitude)

mean(crimes_model$homicide == "homicide")   # how rare is homicide?

# ---- Association rules: which combinations go with homicide? ----
trans <- as(as.data.frame(select(crimes_model, homicide, location, domestic,
                                 time_bucket, district)), "transactions")

rules <- apriori(trans,
                 parameter  = list(supp = 30 / length(trans), conf = 0.0001,
                                   minlen = 2, maxlen = 3),
                 appearance = list(rhs = "homicide=homicide", default = "lhs"),
                 control    = list(verbose = FALSE))

rules_df <- DATAFRAME(rules[!is.redundant(rules)]) |>
  mutate(share_of_homicides = count / sum(crimes_model$homicide == "homicide")) |>
  arrange(desc(lift))
head(rules_df, 10)

rules_df |>
  slice_head(n = 15) |>
  ggplot(aes(lift, reorder(LHS, lift))) +
  geom_col(fill = "firebrick") +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(title = "Contexts most associated with homicide", x = "Lift", y = NULL)

# ---- Split, then balance ----
set.seed(9)
crimes_model <- crimes_model |> mutate(row = row_number())
train <- crimes_model |> slice_sample(prop = 0.8)
test  <- crimes_model |> anti_join(train, by = "row")

# Homicide is rare: train on all homicides + the same number of other crimes.
# Test on all test homicides + 10x as many others (KNN is slow on millions of rows).
n_hom     <- sum(train$homicide == "homicide")
train_bal <- bind_rows(filter(train, homicide == "homicide"),
                       slice_sample(filter(train, homicide == "other"), n = n_hom))
test_s    <- bind_rows(filter(test, homicide == "homicide"),
                       slice_sample(filter(test, homicide == "other"),
                                    n = 10 * sum(test$homicide == "homicide")))

# ---- Gini impurity: which feature separates homicide best? ----
# Gini = 1 - p^2 - (1-p)^2  (0 = pure group, 0.5 = half/half).
# Bigger drop after splitting by a feature = that feature separates better.
gini <- function(p) 1 - p^2 - (1 - p)^2
y <- as.integer(train_bal$homicide == "homicide")

gini_drop <- sapply(c("location", "domestic", "time_bucket", "district"), \(f) {
  groups <- split(y, train_bal[[f]])
  gini(mean(y)) - sum(sapply(groups, \(g) length(g) * gini(mean(g)))) / length(y)
}) |> sort(decreasing = TRUE)
gini_drop

barplot(gini_drop, col = "steelblue", main = "Drop in Gini impurity per feature")

# ---- Feature engineering for KNN ----
# 1. Missing values: fill missing coordinates with the training median
# 2. Cyclical encoding: hour 23 and hour 0 are neighbours -> sin/cos
# 3. One-hot encoding: categories -> 0/1 columns
# 4. Scaling: standardize with the TRAINING mean and sd, applied to both sets
med_lat <- median(train_bal$latitude, na.rm = TRUE)
med_lon <- median(train_bal$longitude, na.rm = TRUE)

make_features <- function(d) {
  d <- d |>
    mutate(latitude  = coalesce(latitude, med_lat),
           longitude = coalesce(longitude, med_lon),
           hour_sin  = sin(2 * pi * hour / 24),
           hour_cos  = cos(2 * pi * hour / 24))
  model.matrix(~ location + domestic + hour_sin + hour_cos + latitude + longitude - 1, data = d)
}

X_train <- make_features(train_bal)
X_test  <- make_features(test_s)

centers <- colMeans(X_train)
spreads <- apply(X_train, 2, sd)
keep    <- spreads > 0
X_train <- scale(X_train[, keep], center = centers[keep], scale = spreads[keep])
X_test  <- scale(X_test[, keep],  center = centers[keep], scale = spreads[keep])
dim(X_train)

# ---- KNN model ----
knn_prob <- function(Xtr, Xte, k) {
  p <- knn(Xtr, Xte, train_bal$homicide, k = k, prob = TRUE)
  ifelse(p == "homicide", attr(p, "prob"), 1 - attr(p, "prob"))   # probability of homicide
}
auc_of <- function(p) as.numeric(auc(roc(test_s$homicide, p, levels = c("other", "homicide"),
                                         direction = "<", quiet = TRUE)))

# Choose K (elbow): AUC for several K values
k_values <- c(5, 15, 25, 51)
k_auc    <- sapply(k_values, \(k) auc_of(knn_prob(X_train, X_test, k)))
plot(k_values, k_auc, type = "b", xlab = "K", ylab = "AUC", main = "Choosing K")
best_k <- k_values[which.max(k_auc)]
best_k

p_knn <- knn_prob(X_train, X_test, best_k)

# ---- Model eval ----
# Confusion matrix at 0.5 (the model was trained on balanced data)
pred <- if_else(p_knn >= 0.5, "homicide", "other")
table(actual = test_s$homicide, predicted = pred)

tp <- sum(pred == "homicide" & test_s$homicide == "homicide")
fp <- sum(pred == "homicide" & test_s$homicide == "other")
fn <- sum(pred == "other" & test_s$homicide == "homicide")
c(precision = tp / (tp + fp), recall = tp / (tp + fn))
# Note: the test sample has 10 others per homicide; in reality there are far more,
# so real-world precision would be lower. AUC does not depend on this ratio.

# Baseline: always predict "other" (on this test sample)
mean(test_s$homicide == "other")

# AUC
auc_of(p_knn)

# ---- Ablation: drop one feature group at a time ----
groups <- c(location = "^location", domestic = "^domestic",
            time = "^hour_", geography = "^latitude|^longitude")

ablation <- tibble(dropped = names(groups)) |>
  mutate(
    auc = map_dbl(groups, \(pattern) {
      cols_keep <- !grepl(pattern, colnames(X_train))
      auc_of(knn_prob(X_train[, cols_keep], X_test[, cols_keep], best_k))
    }),
    drop_in_auc = auc_of(p_knn) - auc
  ) |>
  arrange(desc(drop_in_auc))
ablation