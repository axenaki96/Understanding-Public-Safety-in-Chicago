## Q: where does homicide happen in chicago and what context goes with it?
## association rules + gini + knn

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, janitor, class, pROC, arules)

#### data ####
# pulling from the city api one year at a time, saved so it only downloads once
# server sometimes gives 503 so it retries a few times
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
options(timeout = 1200)
cols <- "date,primary_type,description,location_description,arrest,domestic,district,community_area,latitude,longitude"

get_year <- function(y){
  f <- paste0("data/raw/crimes_dist_", y, ".csv")
  url <- paste0("https://data.cityofchicago.org/resource/ijzp-q8t2.csv?$select=", cols, "&$where=year=", y, "&$limit=1000000")
  tries <- 0
  while(!file.exists(f) & tries < 5){
    tries <- tries + 1
    res <- try(download.file(url, f, mode = "wb", quiet = TRUE))
    if(inherits(res, "try-error")){
      if(file.exists(f)) file.remove(f)
      Sys.sleep(30)
    }
  }
  read_csv(f, show_col_types = FALSE, col_types = cols(.default = "c"))
}

crimes_raw <- map(2015:2025, get_year) |> list_rbind()

#### clean up ####
# same label merges/time buckets as the rest of the group
crimes <- crimes_raw |>
  clean_names() |>
  mutate(date_time = ymd_hms(date),
         hour = hour(date_time), minute = minute(date_time),
         arrest = arrest == "true", domestic = domestic == "true",
         latitude = as.numeric(latitude), longitude = as.numeric(longitude)) |>
  mutate(primary_type = if_else(primary_type == "CRIM SEXUAL ASSAULT", "CRIMINAL SEXUAL ASSAULT", primary_type)) |>
  mutate(location_description = case_when(
    is.na(location_description) ~ "UNKNOWN",
    location_description == "PARKING LOT/GARAGE(NON.RESID.)" ~ "PARKING LOT / GARAGE (NON RESIDENTIAL)",
    location_description == "RESIDENCE PORCH/HALLWAY" ~ "RESIDENCE - PORCH / HALLWAY",
    location_description == "OTHER (SPECIFY)" ~ "OTHER",
    location_description == "RESIDENTIAL YARD (FRONT/BACK)" ~ "RESIDENCE - YARD (FRONT / BACK)",
    location_description == "RESIDENCE-GARAGE" ~ "RESIDENCE - GARAGE",
    location_description == "SCHOOL, PUBLIC, BUILDING" ~ "SCHOOL - PUBLIC BUILDING",
    location_description == "SCHOOL, PUBLIC, GROUNDS" ~ "SCHOOL - PUBLIC GROUNDS",
    location_description == "HOSPITAL BUILDING/GROUNDS" ~ "HOSPITAL BUILDING / GROUNDS",
    location_description == "HOTEL/MOTEL" ~ "HOTEL / MOTEL",
    TRUE ~ location_description)) |>
  mutate(time_bucket = case_when(
    hour == 0 & minute == 0 ~ "midnight-exact",  # suspicious midnight stamps get their own bin
    hour <= 5 ~ "night",
    hour <= 11 ~ "morning",
    hour <= 17 ~ "afternoon",
    TRUE ~ "evening")) |>
  mutate(district = if_else(district == "16", "016", district),
         homicide = factor(if_else(primary_type == "HOMICIDE", "homicide", "other"), levels = c("other", "homicide")))

#### prep ####
# top 25 locations, dropping the lumped group + "OTHER" since they don't mean anything
# arrest left out (happens after the crime), description left out (gives away the type)
df <- crimes |>
  mutate(location = fct_lump_n(location_description, n = 25, other_level = "ALL OTHER LOCATIONS")) |>
  filter(!location %in% c("ALL OTHER LOCATIONS", "OTHER"),
         !is.na(date_time), !is.na(district), !district %in% c("031", "061")) |>
  mutate(location = droplevels(location),
         domestic = factor(domestic, levels = c(FALSE, TRUE), labels = c("not_domestic", "domestic")),
         time_bucket = factor(time_bucket, levels = c("midnight-exact","night","morning","afternoon","evening")),
         district = factor(district)) |>
  select(homicide, location, domestic, time_bucket, district, hour, latitude, longitude)

mean(df$homicide == "homicide")  # very rare

#### association rules ####
trans <- as(as.data.frame(select(df, homicide, location, domestic, time_bucket, district)), "transactions")

rules <- apriori(trans,
                 parameter = list(supp = 30/length(trans), conf = 0.0001, minlen = 2, maxlen = 3),
                 appearance = list(rhs = "homicide=homicide", default = "lhs"),
                 control = list(verbose = FALSE))

rules_df <- DATAFRAME(rules[!is.redundant(rules)]) |>
  mutate(pct_homicides = count / sum(df$homicide == "homicide")) |>
  arrange(desc(lift))
head(rules_df, 10)

rules_df |> slice_head(n = 15) |>
  ggplot(aes(lift, reorder(LHS, lift))) +
  geom_col(fill = "firebrick") +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(title = "Contexts most associated with homicide", x = "lift", y = NULL)

#### split ####
set.seed(9)
df <- df |> mutate(row = row_number())
train <- df |> slice_sample(prop = 0.8)
test <- df |> anti_join(train, by = "row")

# balance train 1:1, test = all homicides + 10x others (knn too slow on the full test set)
n_hom <- sum(train$homicide == "homicide")
train_bal <- bind_rows(filter(train, homicide == "homicide"),
                       slice_sample(filter(train, homicide == "other"), n = n_hom))
test_s <- bind_rows(filter(test, homicide == "homicide"),
                    slice_sample(filter(test, homicide == "other"), n = 10*sum(test$homicide == "homicide")))

#### gini ####
# drop in gini impurity when splitting on each feature, bigger = separates homicide better
gini <- function(p) 1 - p^2 - (1-p)^2
y <- as.numeric(train_bal$homicide == "homicide")

gini_drop <- sapply(c("location", "domestic", "time_bucket", "district"), function(f){
  g <- split(y, train_bal[[f]])
  gini(mean(y)) - sum(sapply(g, function(x) length(x)*gini(mean(x)))) / length(y)
})
sort(gini_drop, decreasing = TRUE)
barplot(sort(gini_drop, decreasing = TRUE), col = "steelblue", main = "Gini impurity drop")

#### feature engineering ####
# fill missing coords w/ train median, hour -> sin/cos (so 23 and 0 are close),
# one-hot the categories, then scale using the train mean/sd only
med_lat <- median(train_bal$latitude, na.rm = TRUE)
med_lon <- median(train_bal$longitude, na.rm = TRUE)

features <- function(d){
  d <- d |> mutate(latitude = coalesce(latitude, med_lat),
                   longitude = coalesce(longitude, med_lon),
                   hour_sin = sin(2*pi*hour/24), hour_cos = cos(2*pi*hour/24))
  model.matrix(~ location + domestic + hour_sin + hour_cos + latitude + longitude - 1, data = d)
}

X_train <- features(train_bal)
X_test <- features(test_s)

mu <- colMeans(X_train)
s <- apply(X_train, 2, sd)
keep <- s > 0
X_train <- scale(X_train[, keep], center = mu[keep], scale = s[keep])
X_test <- scale(X_test[, keep], center = mu[keep], scale = s[keep])

#### knn ####
knn_p <- function(xtr, xte, k){
  p <- knn(xtr, xte, train_bal$homicide, k = k, prob = TRUE)
  ifelse(p == "homicide", attr(p, "prob"), 1 - attr(p, "prob"))
}
get_auc <- function(p) as.numeric(auc(roc(test_s$homicide, p, levels = c("other","homicide"), direction = "<", quiet = TRUE)))

# trying a few k's
ks <- c(5, 15, 25, 51)
k_auc <- sapply(ks, function(k) get_auc(knn_p(X_train, X_test, k)))
plot(ks, k_auc, type = "b", xlab = "k", ylab = "AUC", main = "choosing k")
k <- ks[which.max(k_auc)]

p_knn <- knn_p(X_train, X_test, k)

#### eval ####
pred <- ifelse(p_knn >= 0.5, "homicide", "other")
cm <- table(actual = test_s$homicide, predicted = pred)
cm

tp <- cm["homicide", "homicide"]; fp <- cm["other", "homicide"]; fn <- cm["homicide", "other"]
c(precision = tp/(tp+fp), recall = tp/(tp+fn))
# precision is optimistic here bc the test sample is only 10:1, real ratio is way more lopsided

mean(test_s$homicide == "other")  # baseline: always say "other"
get_auc(p_knn)

#### ablation ####
# drop one group of features at a time and see how much AUC falls
groups <- c(location = "^location", domestic = "^domestic", time = "^hour_", geography = "^latitude|^longitude")

ablation <- tibble(dropped = names(groups),
                   auc = sapply(groups, function(g){
                     keep_cols <- !grepl(g, colnames(X_train))
                     get_auc(knn_p(X_train[, keep_cols], X_test[, keep_cols], k))
                   })) |>
  mutate(drop_in_auc = get_auc(p_knn) - auc) |>
  arrange(desc(drop_in_auc))
ablation