## Q: where does homicide happen in chicago and what context goes with it?

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, class, pROC, lubridate, ranger)

#### data ####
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

####EDA#############
#Starting some initial checks
nrow(crimes_raw)
count(crimes_raw, substr(date,1,4))
list.files("data/raw", pattern = "crimes_dist_")   

crimes <- crimes_raw |>
  mutate(date_time = ymd_hms(date))

head(crimes$date)       
head(crimes$date_time)   
sum(is.na(crimes$date_time))   

crimes <- crimes |>
  mutate(year = year(date_time),
         hour = hour(date_time),
         minute = minute(date_time))

count(crimes, year)
count(crimes, hour)

crimes <- crimes |>
  mutate(arrest  = arrest == "true",
         domestic  = domestic == "true",
         community_area = as.integer(community_area))

glimpse(crimes)


#### clean up ####
sum(duplicated(crimes))
crimes <- distinct(crimes)

colSums(is.na(crimes))
crimes <- crimes |> filter(!is.na(date_time), !is.na(primary_type))
nrow(crimes)


#Most common crime types
top6 <- crimes |> count(primary_type, sort = TRUE) |> slice_head(n = 6) |> pull(primary_type)

crimes |> filter(primary_type %in% top6) |> count(year, primary_type) |>
  ggplot(aes(year, n, color = primary_type)) + geom_line() +
  scale_x_continuous(breaks = 2015:2025) +
  labs(title = "Top 6 crime types per year", x = NULL, y = "crimes", color = NULL)

#Is interesting that we start seeing that all top6 common types of crime
# follows a similar trend so this may be the first indication that the 
# year-to-year changes are driven by social factors rather than the 
#individual crime itself.


#Most cinnib tyoes of location
crimes |> count(location_description, sort = TRUE) |> slice_head(n = 15) |>
  ggplot(aes(n, reorder(location_description, n))) + geom_col(fill = "steelblue") +
  labs(title = "Top 15 location types", x = "crimes", y = NULL)

#Most common types per hour
crimes |> count(hour) |>
  ggplot(aes(hour, n)) + geom_col(fill = "steelblue") +
  labs(title = "Crimes by hour of day", x = "hour", y = "crimes")

#Interesting that time 00:00 has a spike. First inidication about
# how we can handle those values. We take a deeper look

mean(crimes$hour == 0 & crimes$minute == 0)    # share stamped at exactly 00:00
crimes |> filter(hour == 0, minute == 0) |> count(primary_type, sort = TRUE) |> head(5)

# We see that najority of those stamps where put at deceptive pratices, theft, critical damage, 
# battery and other types of offense, which gives us an initial indication that this timestamps
# is put when the time of the crime is probably unknown. So we have decided as a team 
# to handle this as a "midnight-exact" bucket. 

#### clean up ####
# same label merges/time buckets as the rest of the group
crimes <- crimes |>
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


# Reducing the size of locations for analysis
df <- crimes |>
  mutate(location = fct_lump_n(location_description, n = 25,
                               other_level = "ALL OTHER LOCATIONS"))

count(df, location, sort = TRUE)

# clean up the rows we dont need for analysis
df <- df |>
  filter(!location %in% c("ALL OTHER LOCATIONS", "OTHER"),   
         !is.na(district),                                  
         !district %in% c("031", "061"))                     

nrow(df)

# modify vectors into categorical variables in order to assist
# stat and plotting functions that handle categories

df <- df |>
  mutate(location = droplevels(location),
         domestic = factor(domestic, levels = c(FALSE, TRUE),
                           labels = c("not_domestic", "domestic")),
         time_bucket = factor(time_bucket, levels = c("midnight-exact", "night", "morning",
                                                      "afternoon", "evening")),
         district = factor(district))

glimpse(df)

# filter out columns we don't need
df <- df |>
  select(homicide, location, domestic, time_bucket, district)

mean(df$homicide == "homicide")   # share of homicides (very small)

# We will zoom in to homicides. 


# Q1. Where most homicides happen? 
# no adjustment to population size
where <- function(var){
  df |> group_by(.data[[var]]) |>
    summarise(pct_homicides = 100 * sum(homicide == "homicide") / sum(df$homicide == "homicide"),
              pct_all = 100 * n() / nrow(df)) |>
    arrange(desc(pct_homicides))
}

where("location") |> head(10)
where("district") |> head(10)

where("location") |> slice_head(n = 10) |>
  ggplot(aes(y = reorder(location, pct_homicides))) +
  geom_point(aes(x = pct_all), color = "grey50", size = 3) +
  geom_point(aes(x = pct_homicides), color = "firebrick", size = 3) +
  labs(title = "Homicides (red) vs all crimes (grey) by location", x = "%", y = NULL)


######GINI IMPURITY AND RANDOMIZATION ############
# Feature engineering + model training
#### split ####
set.seed(9)
df <- df |> mutate(row = row_number())
train <- df |> slice_sample(prop = 0.8)
test  <- df |> anti_join(train, by = "row")

# balance train 1:1, test = all homicides + 10x others (knn too slow on the full test set)
n_hom <- sum(train$homicide == "homicide")
train_bal <- bind_rows(filter(train, homicide == "homicide"),
                       slice_sample(filter(train, homicide == "other"), n = n_hom))
test_s <- bind_rows(filter(test, homicide == "homicide"),
                    slice_sample(filter(test, homicide == "other"), n = 10 * sum(test$homicide == "homicide")))

get_auc <- function(p) as.numeric(auc(roc(test_s$homicide, p, levels = c("other", "homicide"),
                                          direction = "<", quiet = TRUE)))

#### random forest: gini feature importance ####
rf <- ranger(homicide ~ location + domestic + time_bucket + district,
             data = train_bal, num.trees = 500, importance = "impurity",
             probability = TRUE, seed = 9)

importance <- tibble(feature = names(rf$variable.importance),
                     gini = rf$variable.importance) |>
  arrange(desc(gini))
importance

ggplot(importance, aes(gini, reorder(feature, gini))) +
  geom_col(fill = "steelblue") +
  labs(title = "Feature importance (random forest, mean decrease in Gini)",
       x = "Mean decrease in Gini impurity", y = NULL)

p_rf <- predict(rf, test_s)$predictions[, "homicide"]   

#### feature engineering ####
# one-hot the categories, then scale using the train mean/sd only
features <- function(d) model.matrix(~ location + domestic + time_bucket + district - 1, data = d)

X_train <- features(train_bal)
X_test <- features(test_s)

mu <- colMeans(X_train)
s <- apply(X_train, 2, sd)
keep <- s > 0
X_train <- scale(X_train[, keep], center = mu[keep], scale = s[keep])
X_test <- scale(X_test[, keep], center = mu[keep], scale = s[keep])

#### PCA ####
# exploratory: how much the features overlap (knn below uses the original features)
pca <- prcomp(X_train)
var_exp <- 100 * pca$sdev^2 / sum(pca$sdev^2)
n_80 <- which(cumsum(var_exp) >= 80)[1]
barplot(var_exp, col = "steelblue", ylab = "% variance", xlab = "component",
        main = paste("PCA:", n_80, "components explain 80% of the variance"))
round(pca$rotation[, 1:2], 2)   # which features drive PC1 and PC2

#### knn ####
# all features are 0/1 -> lots of identical crimes -> knn can fail with "too many ties",
# so add a tiny bit of noise
X_train_j <- X_train + matrix(rnorm(length(X_train), sd = 0.01), nrow(X_train))
X_test_j <- X_test + matrix(rnorm(length(X_test), sd = 0.01), nrow(X_test))

knn_p <- function(xtr, xte, k){
  p <- knn(xtr, xte, train_bal$homicide, k = k, prob = TRUE)
  ifelse(p == "homicide", attr(p, "prob"), 1 - attr(p, "prob"))
}

# trying a few k's
ks <- c(5, 15, 25, 51)
k_auc <- sapply(ks, function(k) get_auc(knn_p(X_train_j, X_test_j, k)))
plot(ks, k_auc, type = "b", xlab = "k", ylab = "AUC", main = "choosing k")
k <- ks[which.max(k_auc)]

p_knn <- knn_p(X_train_j, X_test_j, k)

#### eval ####
pred <- factor(ifelse(p_knn >= 0.5, "homicide", "other"), levels = c("other", "homicide"))
cm <- table(actual = test_s$homicide, predicted = pred)
cm

tp <- cm["homicide", "homicide"]; fp <- cm["other", "homicide"]; fn <- cm["homicide", "other"]
c(precision = tp/(tp+fp), recall = tp/(tp+fn))
# precision is optimistic here bc the test sample is only 10:1, real ratio is way more lopsided

mean(test_s$homicide == "other")  # baseline: always say "other"

# AUC: knn vs random forest
c(knn = get_auc(p_knn), random_forest = get_auc(p_rf))

plot(roc(test_s$homicide, p_knn, quiet = TRUE), col = "steelblue", main = "ROC curves")
plot(roc(test_s$homicide, p_rf, quiet = TRUE), col = "firebrick", add = TRUE)
legend("bottomright", c("KNN", "Random forest"), col = c("steelblue", "firebrick"), lwd = 2)

#### ablation ####
# drop one feature at a time and see how much the knn AUC falls
groups <- c(location = "^location", domestic = "^domestic", time_bucket = "^time_bucket", district = "^district")

ablation <- tibble(dropped = names(groups),
                   auc = sapply(groups, function(g){
                     keep_cols <- !grepl(g, colnames(X_train_j))
                     get_auc(knn_p(X_train_j[, keep_cols], X_test_j[, keep_cols], k))
                   })) |>
  mutate(drop_in_auc = get_auc(p_knn) - auc) |>
  arrange(desc(drop_in_auc))
ablation