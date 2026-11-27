
# ============================================================
# 1. INSTALL REQUIRED PACKAGES
# ============================================================

packages <- c(
  "tidyverse",
  "lubridate",
  "data.table",
  "zoo",
  "geosphere"
)

new_packages <- packages[
  !(packages %in% rownames(installed.packages()))
]

if(length(new_packages) > 0){
  install.packages(new_packages)
}

library(tidyverse)
library(lubridate)
library(data.table)
library(zoo)
library(geosphere)


# ============================================================
# 2. LOAD DATA
# ============================================================

food <- read_csv(
  "E:/wfp_food_prices_bgd.csv",
  show_col_types = FALSE
)

View(food)

dim(food)
str(food)
head(food)

food_clean <- food


# ============================================================
# 3. DATE CONVERSION + KEEP ONLY YEAR 2000 ONWARD
# ============================================================

# Date conversion is necessary before chronological splitting.
# This is not model preprocessing; it is required to define time order.

food_clean <- food_clean %>%
  mutate(
    date = ymd(date, quiet = TRUE)
  )


# Check unparseable dates
cat(
  "Invalid/unparseable dates:",
  sum(is.na(food_clean$date)),
  "\n"
)


# Remove invalid dates and all observations before 2000

food_clean <- food_clean %>%
  filter(
    !is.na(date),
    date >= as.Date("2000-01-01")
  )


# Sort chronologically

food_clean <- food_clean %>%
  arrange(date)


cat("\nData after keeping year 2000 onward:\n")

cat(
  "Number of observations:",
  nrow(food_clean),
  "\n"
)

cat(
  "Start date:",
  as.character(min(food_clean$date)),
  "\n"
)

cat(
  "End date:",
  as.character(max(food_clean$date)),
  "\n"
)


# ============================================================
# 4. CHRONOLOGICAL TRAIN-TEST SPLIT
# ============================================================

# DO NOT use random train-test split for forecasting.
#
# We find the date closest to an 80% cumulative observation
# boundary and keep all observations from the same date
# in the same partition.

TRAIN_RATIO <- 0.80


date_distribution <- food_clean %>%
  count(date, name = "n") %>%
  arrange(date) %>%
  mutate(
    cumulative_n = cumsum(n),
    cumulative_ratio = cumulative_n / sum(n)
  )


split_index <- which.min(
  abs(
    date_distribution$cumulative_ratio -
      TRAIN_RATIO
  )
)


split_date <- date_distribution$date[
  split_index
]


cat(
  "\nTrain-Test cutoff date:",
  as.character(split_date),
  "\n"
)


# -------------------------
# TRAIN DATA
# -------------------------

train_raw <- food_clean %>%
  filter(
    date <= split_date
  )


# -------------------------
# TEST DATA
# -------------------------

test_raw <- food_clean %>%
  filter(
    date > split_date
  )


cat("\n===== RAW SPLIT =====\n")

cat(
  "Train observations:",
  nrow(train_raw),
  "\n"
)

cat(
  "Test observations:",
  nrow(test_raw),
  "\n"
)


cat(
  "Train percentage:",
  round(
    nrow(train_raw) /
      nrow(food_clean) * 100,
    2
  ),
  "%\n"
)


cat(
  "Test percentage:",
  round(
    nrow(test_raw) /
      nrow(food_clean) * 100,
    2
  ),
  "%\n"
)


cat(
  "Train period:",
  as.character(min(train_raw$date)),
  "to",
  as.character(max(train_raw$date)),
  "\n"
)


cat(
  "Test period:",
  as.character(min(test_raw$date)),
  "to",
  as.character(max(test_raw$date)),
  "\n"
)


# ============================================================
# 5. BASIC CLEANING / INCONSISTENT VALUE HANDLING
# ============================================================


# Columns containing text

text_columns <- c(
  "admin1",
  "admin2",
  "market",
  "category",
  "commodity",
  "unit",
  "priceflag",
  "pricetype",
  "currency"
)


# Function for cleaning text

normalize_text <- function(x){
  
  x <- as.character(x)
  
  # Standardize different apostrophes
  x <- str_replace_all(
    x,
    "[`´’]",
    "'"
  )
  
  # Remove extra whitespace
  x <- str_squish(x)
  
  # Convert common invalid strings to NA
  x[
    x %in% c(
      "",
      "NA",
      "N/A",
      "NULL",
      "-",
      "--"
    )
  ] <- NA_character_
  
  return(x)
}


basic_cleaning <- function(data){
  
  data <- data %>%
    
    mutate(
      
      # ------------------------
      # TEXT CLEANING
      # ------------------------
      
      across(
        all_of(text_columns),
        normalize_text
      ),
      
      
      # Standardize location names
      
      admin1 = str_to_title(admin1),
      
      admin2 = str_to_title(admin2),
      
      market = str_to_title(market),
      
      
      # Standardize commodity name
      
      commodity = str_to_title(commodity),
      
      
      # Standardize categories
      
      category = str_to_lower(category),
      
      unit = str_to_lower(unit),
      
      priceflag = str_to_lower(priceflag),
      
      pricetype = str_to_lower(pricetype),
      
      
      # Currency uppercase
      
      currency = str_to_upper(currency),
      
      
      # Standardize obvious BDT representations
      
      currency = case_when(
        
        currency %in%
          c(
            "TK",
            "TAKA",
            "BDT"
          ) ~ "BDT",
        
        TRUE ~ currency
      ),
      
      
      # ------------------------
      # NUMERIC CONVERSION
      # ------------------------
      
      market_id =
        suppressWarnings(
          as.numeric(market_id)
        ),
      
      commodity_id =
        suppressWarnings(
          as.numeric(commodity_id)
        ),
      
      latitude =
        suppressWarnings(
          as.numeric(latitude)
        ),
      
      longitude =
        suppressWarnings(
          as.numeric(longitude)
        ),
      
      price =
        suppressWarnings(
          as.numeric(price)
        ),
      
      usdprice =
        suppressWarnings(
          as.numeric(usdprice)
        )
      
    )
  
  return(data)
}


# Apply deterministic cleaning separately

train_stage1 <- basic_cleaning(train_raw)

test_stage1 <- basic_cleaning(test_raw)


# ============================================================
# 6. INVALID VALUE HANDLING
# ============================================================

# Strategy:
#
# Invalid coordinates -> NA
# Invalid IDs         -> NA
# Invalid price       -> NA
#
# Missing-value procedure will then decide what to do.


handle_invalid_values <- function(data){
  
  data <- data %>%
    
    mutate(
      
      # --------------------------------
      # INVALID DATE
      # --------------------------------
      
      date = if_else(
        
        date >= as.Date("2000-01-01") &
          date <= Sys.Date(),
        
        date,
        
        as.Date(NA)
      ),
      
      
      # --------------------------------
      # BANGLADESH LATITUDE RANGE
      # --------------------------------
      
      latitude = if_else(
        
        !is.na(latitude) &
          latitude >= 20 &
          latitude <= 27,
        
        latitude,
        
        NA_real_
      ),
      
      
      # --------------------------------
      # BANGLADESH LONGITUDE RANGE
      # --------------------------------
      
      longitude = if_else(
        
        !is.na(longitude) &
          longitude >= 88 &
          longitude <= 93,
        
        longitude,
        
        NA_real_
      ),
      
      
      # --------------------------------
      # MARKET ID
      # --------------------------------
      
      market_id = if_else(
        
        !is.na(market_id) &
          market_id > 0,
        
        market_id,
        
        NA_real_
      ),
      
      
      # --------------------------------
      # COMMODITY ID
      # --------------------------------
      
      commodity_id = if_else(
        
        !is.na(commodity_id) &
          commodity_id > 0,
        
        commodity_id,
        
        NA_real_
      ),
      
      
      # --------------------------------
      # PRICE
      # --------------------------------
      
      price = if_else(
        
        !is.na(price) &
          price > 0,
        
        price,
        
        NA_real_
      ),
      
      
      # --------------------------------
      # USD PRICE
      # --------------------------------
      
      usdprice = if_else(
        
        !is.na(usdprice) &
          usdprice > 0,
        
        usdprice,
        
        NA_real_
      )
      
    )
  
  return(data)
}


train_stage2 <- handle_invalid_values(
  train_stage1
)

test_stage2 <- handle_invalid_values(
  test_stage1
)


# Check invalid values converted to NA

cat("\n===== AFTER INVALID-VALUE CHECK =====\n")

cat(
  "Train missing price:",
  sum(is.na(train_stage2$price)),
  "\n"
)

cat(
  "Test missing price:",
  sum(is.na(test_stage2$price)),
  "\n"
)


# ============================================================
# 7. REMOVE EXACT DUPLICATES
# ============================================================

cat(
  "\nTrain exact duplicates before removal:",
  sum(duplicated(train_stage2)),
  "\n"
)

cat(
  "Test exact duplicates before removal:",
  sum(duplicated(test_stage2)),
  "\n"
)


train_stage2 <- train_stage2 %>%
  distinct()


test_stage2 <- test_stage2 %>%
  distinct()


# ============================================================
# 8. MISSING VALUE HANDLING
# ============================================================

# IMPORTANT:
#
# price is the forecasting target.
# Therefore, NEVER replace missing price using mean,
# median, interpolation, or test-set information here.
#
# Rows with missing target price are removed.
#
# market_id and commodity_id are essential for graph
# construction, therefore missing IDs are also removed.


# ------------------------------------------------------------
# Helper function: mode
# ------------------------------------------------------------

mode_value <- function(x){
  
  x <- x[
    !is.na(x) &
      x != ""
  ]
  
  if(length(x) == 0){
    
    return(NA_character_)
    
  }
  
  unique_values <- unique(x)
  
  unique_values[
    which.max(
      tabulate(
        match(
          x,
          unique_values
        )
      )
    )
  ]
}


# ------------------------------------------------------------
# Helper function: safe median
# ------------------------------------------------------------

safe_median <- function(x){
  
  x <- x[
    !is.na(x) &
      is.finite(x)
  ]
  
  if(length(x) == 0){
    
    return(NA_real_)
    
  }
  
  median(x)
}


# ============================================================
# 8.1 LEARN MARKET INFORMATION FROM TRAINING DATA ONLY
# ============================================================

market_reference <- train_stage2 %>%
  
  filter(
    !is.na(market_id)
  ) %>%
  
  group_by(
    market_id
  ) %>%
  
  summarise(
    
    ref_admin1 =
      mode_value(admin1),
    
    ref_admin2 =
      mode_value(admin2),
    
    ref_market =
      mode_value(market),
    
    ref_latitude =
      safe_median(latitude),
    
    ref_longitude =
      safe_median(longitude),
    
    .groups = "drop"
  )


# ============================================================
# 8.2 LEARN COMMODITY INFORMATION FROM TRAINING DATA ONLY
# ============================================================

commodity_reference <- train_stage2 %>%
  
  filter(
    !is.na(commodity_id)
  ) %>%
  
  group_by(
    commodity_id
  ) %>%
  
  summarise(
    
    ref_commodity =
      mode_value(commodity),
    
    ref_category =
      mode_value(category),
    
    .groups = "drop"
  )


# ============================================================
# 8.3 GLOBAL COORDINATE FALLBACK
# TRAINING DATA ONLY
# ============================================================

global_latitude <- safe_median(
  train_stage2$latitude
)

global_longitude <- safe_median(
  train_stage2$longitude
)


# ============================================================
# 8.4 APPLY TRAIN-DERIVED REFERENCES
# ============================================================

apply_missing_and_consistency <- function(
    data,
    market_reference,
    commodity_reference,
    global_latitude,
    global_longitude
){
  
  data <- data %>%
    
    # --------------------------------
  # MARKET REFERENCE
  # --------------------------------
  
  left_join(
    market_reference,
    by = "market_id"
  ) %>%
    
    
    # --------------------------------
  # COMMODITY REFERENCE
  # --------------------------------
  
  left_join(
    commodity_reference,
    by = "commodity_id"
  ) %>%
    
    
    mutate(
      
      # --------------------------------
      # STANDARDIZE MARKET INFORMATION
      #
      # Train-derived information gets
      # priority when market_id is known.
      # --------------------------------
      
      admin1 = coalesce(
        ref_admin1,
        admin1,
        "unknown"
      ),
      
      admin2 = coalesce(
        ref_admin2,
        admin2,
        "unknown"
      ),
      
      market = coalesce(
        ref_market,
        market,
        "unknown"
      ),
      
      
      # --------------------------------
      # COORDINATES
      # --------------------------------
      
      latitude = coalesce(
        ref_latitude,
        latitude,
        global_latitude
      ),
      
      longitude = coalesce(
        ref_longitude,
        longitude,
        global_longitude
      ),
      
      
      # --------------------------------
      # COMMODITY INFORMATION
      # --------------------------------
      
      commodity = coalesce(
        ref_commodity,
        commodity,
        "unknown"
      ),
      
      category = coalesce(
        ref_category,
        category,
        "unknown"
      ),
      
      
      # --------------------------------
      # OTHER CATEGORICAL VARIABLES
      # --------------------------------
      
      unit = replace_na(
        unit,
        "unknown"
      ),
      
      priceflag = replace_na(
        priceflag,
        "unknown"
      ),
      
      pricetype = replace_na(
        pricetype,
        "unknown"
      ),
      
      currency = replace_na(
        currency,
        "unknown"
      )
      
    ) %>%
    
    
    # Remove temporary reference variables
    
    select(
      -starts_with("ref_")
    ) %>%
    
    
    # --------------------------------
  # DROP ESSENTIAL MISSING VALUES
  # --------------------------------
  
  filter(
    
    !is.na(date),
    
    !is.na(market_id),
    
    !is.na(commodity_id),
    
    !is.na(price)
    
  )
  
  return(data)
}


train_stage3 <- apply_missing_and_consistency(
  
  train_stage2,
  
  market_reference,
  
  commodity_reference,
  
  global_latitude,
  
  global_longitude
)


test_stage3 <- apply_missing_and_consistency(
  
  test_stage2,
  
  market_reference,
  
  commodity_reference,
  
  global_latitude,
  
  global_longitude
)


# ============================================================
# 9. HANDLE DUPLICATE MARKET-COMMODITY-DATE RECORDS
# ============================================================

# Same date + market + commodity + unit + price type
# should normally identify the same market-price observation.
#
# If multiple observations remain, median price is used.


duplicate_key <- c(
  
  "date",
  
  "market_id",
  
  "commodity_id",
  
  "unit",
  
  "priceflag",
  
  "pricetype",
  
  "currency"
  
)


cat(
  "\nTrain key duplicates:",
  sum(
    duplicated(
      train_stage3[
        duplicate_key
      ]
    )
  ),
  "\n"
)


cat(
  "Test key duplicates:",
  sum(
    duplicated(
      test_stage3[
        duplicate_key
      ]
    )
  ),
  "\n"
)


collapse_key_duplicates <- function(data){
  
  data %>%
    
    group_by(
      across(
        all_of(
          duplicate_key
        )
      )
    ) %>%
    
    mutate(
      
      # Robust aggregation
      price = median(
        price,
        na.rm = TRUE
      ),
      
      usdprice = if(
        all(
          is.na(usdprice)
        )
      ){
        
        NA_real_
        
      } else {
        
        median(
          usdprice,
          na.rm = TRUE
        )
        
      }
      
    ) %>%
    
    slice(1) %>%
    
    ungroup()
}


train_stage4 <- collapse_key_duplicates(
  train_stage3
)


test_stage4 <- collapse_key_duplicates(
  test_stage3
)


# ============================================================
# 10. OUTLIER HANDLING
# ============================================================

# IMPORTANT:
#
# Food-price spikes can be genuine economic events:
#
# - flood
# - supply disruption
# - Ramadan
# - import restrictions
# - exchange-rate shock
# - transport disruption
#
# Therefore extreme price observations should NOT
# automatically be deleted.
#
# We use:
#
# log(price) + conservative 3*IQR rule
#
# Outlier thresholds are learned from TRAIN ONLY.


OUTLIER_GROUP <- c(
  
  "commodity_id",
  
  "unit",
  
  "pricetype"
  
)


# ============================================================
# 10.1 LEARN OUTLIER BOUNDS FROM TRAIN ONLY
# ============================================================

outlier_bounds <- train_stage4 %>%
  
  mutate(
    
    log_price_temp =
      log1p(price)
    
  ) %>%
  
  group_by(
    across(
      all_of(
        OUTLIER_GROUP
      )
    )
  ) %>%
  
  summarise(
    
    n = n(),
    
    Q1 = quantile(
      log_price_temp,
      0.25,
      na.rm = TRUE
    ),
    
    Q3 = quantile(
      log_price_temp,
      0.75,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  
  mutate(
    
    IQR_value =
      Q3 - Q1,
    
    lower_bound =
      Q1 -
      3 * IQR_value,
    
    upper_bound =
      Q3 +
      3 * IQR_value
    
  ) %>%
  
  # Require sufficient observations
  # and non-zero IQR
  
  filter(
    
    n >= 20,
    
    IQR_value > 0
    
  ) %>%
  
  select(
    
    all_of(
      OUTLIER_GROUP
    ),
    
    n,
    
    lower_bound,
    
    upper_bound
  )


# ============================================================
# 10.2 APPLY OUTLIER FLAG
# ============================================================

add_outlier_flag <- function(
    data,
    outlier_bounds
){
  
  data <- data %>%
    
    mutate(
      
      log_price_temp =
        log1p(price)
      
    ) %>%
    
    left_join(
      
      outlier_bounds,
      
      by = OUTLIER_GROUP
      
    ) %>%
    
    mutate(
      
      outlier_bound_available =
        !is.na(lower_bound) &
        !is.na(upper_bound),
      
      
      price_outlier_flag =
        
        outlier_bound_available &
        
        (
          
          log_price_temp <
            lower_bound
          
          |
            
            log_price_temp >
            upper_bound
          
        )
      
    ) %>%
    
    select(
      
      -log_price_temp,
      
      -n,
      
      -lower_bound,
      
      -upper_bound
      
    )
  
  return(data)
}


train_clean <- add_outlier_flag(
  
  train_stage4,
  
  outlier_bounds
)


test_clean <- add_outlier_flag(
  
  test_stage4,
  
  outlier_bounds
)


cat(
  "\nTrain flagged outliers:",
  sum(
    train_clean$price_outlier_flag,
    na.rm = TRUE
  ),
  "\n"
)


cat(
  "Test flagged outliers:",
  sum(
    test_clean$price_outlier_flag,
    na.rm = TRUE
  ),
  "\n"
)


# ============================================================
# 11. CREATE LOG PRICE
# ============================================================

# Useful later for forecasting because food prices
# usually have right-skewed distributions.

train_clean <- train_clean %>%
  
  mutate(
    
    log_price =
      log1p(price)
    
  )


test_clean <- test_clean %>%
  
  mutate(
    
    log_price =
      log1p(price)
    
  )


# ============================================================
# 12. CONVERT IDs TO INTEGER
# ============================================================

train_clean <- train_clean %>%
  
  mutate(
    
    market_id =
      as.integer(market_id),
    
    commodity_id =
      as.integer(commodity_id)
    
  )


test_clean <- test_clean %>%
  
  mutate(
    
    market_id =
      as.integer(market_id),
    
    commodity_id =
      as.integer(commodity_id)
    
  )


# ============================================================
# 13. SORT FINAL SPATIO-TEMPORAL DATA
# ============================================================

train_clean <- train_clean %>%
  
  arrange(
    
    date,
    
    market_id,
    
    commodity_id
    
  )


test_clean <- test_clean %>%
  
  arrange(
    
    date,
    
    market_id,
    
    commodity_id
    
  )


# ============================================================
# 14. FINAL QUALITY CHECK
# ============================================================

cat(
  "\n\n========================================\n"
)

cat(
  "FINAL PREPROCESSING SUMMARY\n"
)

cat(
  "========================================\n"
)


cat(
  "\nFinal Train rows:",
  nrow(train_clean),
  "\n"
)

cat(
  "Final Test rows:",
  nrow(test_clean),
  "\n"
)


cat(
  "\nTrain date range:",
  as.character(
    min(train_clean$date)
  ),
  "to",
  as.character(
    max(train_clean$date)
  ),
  "\n"
)


cat(
  "Test date range:",
  as.character(
    min(test_clean$date)
  ),
  "to",
  as.character(
    max(test_clean$date)
  ),
  "\n"
)


cat(
  "\nTrain exact duplicates:",
  sum(
    duplicated(
      train_clean
    )
  ),
  "\n"
)


cat(
  "Test exact duplicates:",
  sum(
    duplicated(
      test_clean
    )
  ),
  "\n"
)


cat(
  "\nTrain missing target price:",
  sum(
    is.na(
      train_clean$price
    )
  ),
  "\n"
)


cat(
  "Test missing target price:",
  sum(
    is.na(
      test_clean$price
    )
  ),
  "\n"
)


cat(
  "\nTrain outliers flagged:",
  sum(
    train_clean$price_outlier_flag,
    na.rm = TRUE
  ),
  "\n"
)


cat(
  "Test outliers flagged:",
  sum(
    test_clean$price_outlier_flag,
    na.rm = TRUE
  ),
  "\n"
)


# Complete missing value summary

cat(
  "\n===== TRAIN MISSING VALUES =====\n"
)

print(
  colSums(
    is.na(
      train_clean
    )
  )
)


cat(
  "\n===== TEST MISSING VALUES =====\n"
)

print(
  colSums(
    is.na(
      test_clean
    )
  )
)


# ============================================================
# 15. VIEW FINAL DATA
# ============================================================

View(train_clean)

View(test_clean)

head(train_clean)

head(test_clean)

str(train_clean)

str(test_clean)


# ============================================================
# 16. SAVE CLEAN DATASETS
# ============================================================

write_csv(
  
  train_clean,
  
  "E:/food_price_train_clean.csv"
  
)


write_csv(
  
  test_clean,
  
  "E:/food_price_test_clean.csv"
  
)


cat(
  "\nClean train and test datasets saved successfully.\n"
)

# ============================================================
# PART 2
# MONTHLY DIVISION-COMMODITY PANEL
# ============================================================

library(tidyverse)
library(lubridate)
library(zoo)


# ============================================================
# 1. DEFINE SPLIT MONTH
# ============================================================

split_month <- floor_date(
  max(train_clean$date),
  unit = "month"
)

cat(
  "Train-Test split month:",
  as.character(split_month),
  "\n"
)


# ============================================================
# 2. COMBINE CLEAN TRAIN + TEST
# ONLY FOR PANEL CREATION
# ============================================================

all_clean <- bind_rows(
  
  train_clean %>%
    mutate(original_split = "train"),
  
  test_clean %>%
    mutate(original_split = "test")
  
)


# ============================================================
# 3. FIND TOP COMMODITY SERIES
# USING TRAINING DATA ONLY
# ============================================================

commodity_profile <- train_clean %>%
  
  mutate(
    month = floor_date(
      date,
      unit = "month"
    )
  ) %>%
  
  group_by(
    commodity,
    commodity_id,
    unit,
    pricetype
  ) %>%
  
  summarise(
    
    observations = n(),
    
    divisions =
      n_distinct(admin1),
    
    markets =
      n_distinct(market_id),
    
    months =
      n_distinct(month),
    
    first_month =
      min(month),
    
    last_month =
      max(month),
    
    .groups = "drop"
  ) %>%
  
  # Prefer nationwide and long-history commodities
  arrange(
    desc(divisions),
    desc(months),
    desc(markets),
    desc(observations)
  )


print(
  commodity_profile,
  n = 20
)


# ============================================================
# 4. SELECT TOP 4
# ============================================================

top4_definition <- commodity_profile %>%
  
  filter(
    divisions == max(divisions)
  ) %>%
  
  slice_head(
    n = 4
  )


cat("\n===== TOP 4 COMMODITIES =====\n")

print(
  top4_definition
)
# ============================================================
# 5. KEEP TOP 4 SERIES
# ============================================================

top4_keys <- top4_definition %>%
  
  select(
    commodity,
    commodity_id,
    unit,
    pricetype
  )


top4_data <- all_clean %>%
  
  semi_join(
    top4_keys,
    by = c(
      "commodity",
      "commodity_id",
      "unit",
      "pricetype"
    )
  )


cat(
  "Top-4 observations:",
  nrow(top4_data),
  "\n"
)


print(
  unique(
    top4_data$commodity
  )
)
# ============================================================
# 6. CREATE MONTHLY DIVISION PANEL
# ============================================================

division_monthly_observed <- top4_data %>%
  
  mutate(
    
    month = floor_date(
      date,
      unit = "month"
    )
    
  ) %>%
  
  group_by(
    
    month,
    
    admin1,
    
    commodity,
    
    commodity_id,
    
    unit
    
  ) %>%
  
  summarise(
    
    price = median(
      price,
      na.rm = TRUE
    ),
    
    n_markets =
      n_distinct(market_id),
    
    price_min =
      min(
        price,
        na.rm = TRUE
      ),
    
    price_max =
      max(
        price,
        na.rm = TRUE
      ),
    
    price_sd =
      sd(
        price,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


View(
  division_monthly_observed
)

dim(
  division_monthly_observed
)
# ============================================================
# 7. CREATE COMPLETE MONTHLY CALENDAR
# ============================================================

division_panel <- division_monthly_observed %>%
  
  group_by(
    admin1,
    commodity,
    commodity_id,
    unit
  ) %>%
  
  complete(
    
    month = seq.Date(
      min(month),
      max(month),
      by = "month"
    )
    
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    observed_price =
      !is.na(price),
    
    missing_price_flag =
      as.integer(
        is.na(price)
      ),
    
    n_markets =
      replace_na(
        n_markets,
        0
      )
    
  ) %>%
  
  ungroup()
# ============================================================
# 8. CAUSAL FILL FOR FEATURE CREATION
# ============================================================

division_panel <- division_panel %>%
  
  group_by(
    admin1,
    commodity
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    price_feature =
      na.locf(
        price,
        na.rm = FALSE
      )
    
  ) %>%
  
  ungroup()
# ============================================================
# 9. TEMPORAL FEATURE ENGINEERING
# ============================================================

division_features <- division_panel %>%
  
  group_by(
    admin1,
    commodity
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    # --------------------------------
    # CURRENT KNOWN PRICE
    # --------------------------------
    
    current_price =
      price_feature,
    
    
    # --------------------------------
    # LAGS
    # --------------------------------
    
    lag_1 =
      lag(
        price_feature,
        1
      ),
    
    lag_2 =
      lag(
        price_feature,
        2
      ),
    
    lag_3 =
      lag(
        price_feature,
        3
      ),
    
    lag_6 =
      lag(
        price_feature,
        6
      ),
    
    lag_12 =
      lag(
        price_feature,
        12
      ),
    
    
    # --------------------------------
    # PRICE CHANGE
    # --------------------------------
    
    change_1m =
      current_price -
      lag_1,
    
    pct_change_1m =
      if_else(
        
        !is.na(lag_1) &
          lag_1 > 0,
        
        (
          current_price -
            lag_1
        ) /
          lag_1,
        
        NA_real_
      ),
    
    
    change_3m =
      current_price -
      lag_3,
    
    
    pct_change_3m =
      if_else(
        
        !is.na(lag_3) &
          lag_3 > 0,
        
        (
          current_price -
            lag_3
        ) /
          lag_3,
        
        NA_real_
      ),
    
    
    # --------------------------------
    # ROLLING MEAN
    # --------------------------------
    
    rolling_mean_3 =
      rollapplyr(
        
        price_feature,
        
        width = 3,
        
        FUN = mean,
        
        fill = NA,
        
        partial = FALSE
        
      ),
    
    
    rolling_mean_6 =
      rollapplyr(
        
        price_feature,
        
        width = 6,
        
        FUN = mean,
        
        fill = NA,
        
        partial = FALSE
        
      ),
    
    
    rolling_mean_12 =
      rollapplyr(
        
        price_feature,
        
        width = 12,
        
        FUN = mean,
        
        fill = NA,
        
        partial = FALSE
        
      ),
    
    
    # --------------------------------
    # ROLLING VOLATILITY
    # --------------------------------
    
    rolling_sd_3 =
      rollapplyr(
        
        price_feature,
        
        width = 3,
        
        FUN = sd,
        
        fill = NA,
        
        partial = FALSE
        
      ),
    
    
    rolling_sd_6 =
      rollapplyr(
        
        price_feature,
        
        width = 6,
        
        FUN = sd,
        
        fill = NA,
        
        partial = FALSE
        
      )
    
  ) %>%
  
  ungroup()
division_features <- division_features %>%
  
  mutate(
    
    year =
      year(month),
    
    month_number =
      month(month),
    
    quarter =
      quarter(month),
    
    
    # Cyclical month encoding
    
    month_sin =
      sin(
        2 * pi *
          month_number / 12
      ),
    
    month_cos =
      cos(
        2 * pi *
          month_number / 12
      )
    
  )
# ============================================================
# 10. CREATE DIRECT FORECAST TARGETS
# ============================================================

division_features <- division_features %>%
  
  group_by(
    admin1,
    commodity
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    target_1m =
      lead(
        price,
        1
      ),
    
    target_3m =
      lead(
        price,
        3
      ),
    
    target_6m =
      lead(
        price,
        6
      )
    
  ) %>%
  
  ungroup()
division_features <- division_features %>%
  
  mutate(
    
    target_date_1m =
      month %m+%
      months(1),
    
    target_date_3m =
      month %m+%
      months(3),
    
    target_date_6m =
      month %m+%
      months(6)
    
  )
cat(
  "\nFinal feature rows:",
  nrow(division_features),
  "\n"
)


cat(
  "Divisions:",
  n_distinct(
    division_features$admin1
  ),
  "\n"
)


cat(
  "Commodities:",
  n_distinct(
    division_features$commodity
  ),
  "\n"
)


print(
  unique(
    division_features$admin1
  )
)


print(
  unique(
    division_features$commodity
  )
)


View(
  division_features
)

# ============================================================
# PART 2
# MONTHLY DIVISION-COMMODITY PANEL
# ============================================================

library(tidyverse)
library(lubridate)
library(zoo)


# ============================================================
# 1. DEFINE SPLIT MONTH
# ============================================================

split_month <- floor_date(
  max(train_clean$date),
  unit = "month"
)

cat(
  "Train-Test split month:",
  as.character(split_month),
  "\n"
)


# ============================================================
# 2. COMBINE CLEAN TRAIN + TEST
# ONLY FOR PANEL CREATION
# ============================================================

all_clean <- bind_rows(
  
  train_clean %>%
    mutate(original_split = "train"),
  
  test_clean %>%
    mutate(original_split = "test")
  
)


# ============================================================
# 3. FIND TOP COMMODITY SERIES
# USING TRAINING DATA ONLY
# ============================================================

commodity_profile <- train_clean %>%
  
  mutate(
    month = floor_date(
      date,
      unit = "month"
    )
  ) %>%
  
  group_by(
    commodity,
    commodity_id,
    unit,
    pricetype
  ) %>%
  
  summarise(
    
    observations = n(),
    
    divisions =
      n_distinct(admin1),
    
    markets =
      n_distinct(market_id),
    
    months =
      n_distinct(month),
    
    first_month =
      min(month),
    
    last_month =
      max(month),
    
    .groups = "drop"
  ) %>%
  
  # Prefer nationwide and long-history commodities
  arrange(
    desc(divisions),
    desc(months),
    desc(markets),
    desc(observations)
  )


print(
  commodity_profile,
  n = 20
)


# ============================================================
# 4. SELECT TOP 4
# ============================================================

top4_definition <- commodity_profile %>%
  
  filter(
    divisions == max(divisions)
  ) %>%
  
  slice_head(
    n = 4
  )


cat("\n===== TOP 4 COMMODITIES =====\n")

print(
  top4_definition
)
# ============================================================
# 5. KEEP TOP 4 SERIES
# ============================================================

top4_keys <- top4_definition %>%
  
  select(
    commodity,
    commodity_id,
    unit,
    pricetype
  )


top4_data <- all_clean %>%
  
  semi_join(
    top4_keys,
    by = c(
      "commodity",
      "commodity_id",
      "unit",
      "pricetype"
    )
  )


cat(
  "Top-4 observations:",
  nrow(top4_data),
  "\n"
)


print(
  unique(
    top4_data$commodity
  )
)
# ============================================================
# 6. CREATE MONTHLY DIVISION PANEL
# ============================================================

division_monthly_observed <- top4_data %>%
  
  mutate(
    
    month = floor_date(
      date,
      unit = "month"
    )
    
  ) %>%
  
  group_by(
    
    month,
    
    admin1,
    
    commodity,
    
    commodity_id,
    
    unit
    
  ) %>%
  
  summarise(
    
    price = median(
      price,
      na.rm = TRUE
    ),
    
    n_markets =
      n_distinct(market_id),
    
    price_min =
      min(
        price,
        na.rm = TRUE
      ),
    
    price_max =
      max(
        price,
        na.rm = TRUE
      ),
    
    price_sd =
      sd(
        price,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


View(
  division_monthly_observed
)

dim(
  division_monthly_observed
)
# ============================================================
# 7. CREATE COMPLETE MONTHLY CALENDAR
# ============================================================

division_panel <- division_monthly_observed %>%
  
  group_by(
    admin1,
    commodity,
    commodity_id,
    unit
  ) %>%
  
  complete(
    
    month = seq.Date(
      min(month),
      max(month),
      by = "month"
    )
    
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    observed_price =
      !is.na(price),
    
    missing_price_flag =
      as.integer(
        is.na(price)
      ),
    
    n_markets =
      replace_na(
        n_markets,
        0
      )
    
  ) %>%
  
  ungroup()
# ============================================================
# 8. CAUSAL FILL FOR FEATURE CREATION
# ============================================================

division_panel <- division_panel %>%
  
  group_by(
    admin1,
    commodity
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    price_feature =
      na.locf(
        price,
        na.rm = FALSE
      )
    
  ) %>%
  
  ungroup()
# ============================================================
# 9. TEMPORAL FEATURE ENGINEERING
# ============================================================

division_features <- division_panel %>%
  
  group_by(
    admin1,
    commodity
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    # --------------------------------
    # CURRENT KNOWN PRICE
    # --------------------------------
    
    current_price =
      price_feature,
    
    
    # --------------------------------
    # LAGS
    # --------------------------------
    
    lag_1 =
      lag(
        price_feature,
        1
      ),
    
    lag_2 =
      lag(
        price_feature,
        2
      ),
    
    lag_3 =
      lag(
        price_feature,
        3
      ),
    
    lag_6 =
      lag(
        price_feature,
        6
      ),
    
    lag_12 =
      lag(
        price_feature,
        12
      ),
    
    
    # --------------------------------
    # PRICE CHANGE
    # --------------------------------
    
    change_1m =
      current_price -
      lag_1,
    
    pct_change_1m =
      if_else(
        
        !is.na(lag_1) &
          lag_1 > 0,
        
        (
          current_price -
            lag_1
        ) /
          lag_1,
        
        NA_real_
      ),
    
    
    change_3m =
      current_price -
      lag_3,
    
    
    pct_change_3m =
      if_else(
        
        !is.na(lag_3) &
          lag_3 > 0,
        
        (
          current_price -
            lag_3
        ) /
          lag_3,
        
        NA_real_
      ),
    
    
    # --------------------------------
    # ROLLING MEAN
    # --------------------------------
    
    rolling_mean_3 =
      rollapplyr(
        
        price_feature,
        
        width = 3,
        
        FUN = mean,
        
        fill = NA,
        
        partial = FALSE
        
      ),
    
    
    rolling_mean_6 =
      rollapplyr(
        
        price_feature,
        
        width = 6,
        
        FUN = mean,
        
        fill = NA,
        
        partial = FALSE
        
      ),
    
    
    rolling_mean_12 =
      rollapplyr(
        
        price_feature,
        
        width = 12,
        
        FUN = mean,
        
        fill = NA,
        
        partial = FALSE
        
      ),
    
    
    # --------------------------------
    # ROLLING VOLATILITY
    # --------------------------------
    
    rolling_sd_3 =
      rollapplyr(
        
        price_feature,
        
        width = 3,
        
        FUN = sd,
        
        fill = NA,
        
        partial = FALSE
        
      ),
    
    
    rolling_sd_6 =
      rollapplyr(
        
        price_feature,
        
        width = 6,
        
        FUN = sd,
        
        fill = NA,
        
        partial = FALSE
        
      )
    
  ) %>%
  
  ungroup()
division_features <- division_features %>%
  
  mutate(
    
    year =
      year(month),
    
    month_number =
      month(month),
    
    quarter =
      quarter(month),
    
    
    # Cyclical month encoding
    
    month_sin =
      sin(
        2 * pi *
          month_number / 12
      ),
    
    month_cos =
      cos(
        2 * pi *
          month_number / 12
      )
    
  )
# ============================================================
# 10. CREATE DIRECT FORECAST TARGETS
# ============================================================

division_features <- division_features %>%
  
  group_by(
    admin1,
    commodity
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    target_1m =
      lead(
        price,
        1
      ),
    
    target_3m =
      lead(
        price,
        3
      ),
    
    target_6m =
      lead(
        price,
        6
      )
    
  ) %>%
  
  ungroup()
division_features <- division_features %>%
  
  mutate(
    
    target_date_1m =
      month %m+%
      months(1),
    
    target_date_3m =
      month %m+%
      months(3),
    
    target_date_6m =
      month %m+%
      months(6)
    
  )
cat(
  "\nFinal feature rows:",
  nrow(division_features),
  "\n"
)


cat(
  "Divisions:",
  n_distinct(
    division_features$admin1
  ),
  "\n"
)


cat(
  "Commodities:",
  n_distinct(
    division_features$commodity
  ),
  "\n"
)


print(
  unique(
    division_features$admin1
  )
)


print(
  unique(
    division_features$commodity
  )
)


View(
  division_features
)

# ============================================================
# PART 3A
# SPATIAL MARKET GRAPH + GRAPH-DERIVED FEATURES
# ============================================================

library(tidyverse)
library(lubridate)
library(geosphere)


# ============================================================
# 0. HELPER FUNCTIONS
# ============================================================

# Safe weighted mean
weighted_mean_safe <- function(x, w) {
  
  valid <- 
    is.finite(x) &
    is.finite(w) &
    !is.na(x) &
    !is.na(w) &
    w > 0
  
  if (sum(valid) == 0) {
    return(NA_real_)
  }
  
  weighted.mean(
    x[valid],
    w[valid]
  )
}


# Safe median
median_or_na <- function(x) {
  
  x <- x[is.finite(x)]
  
  if (length(x) == 0) {
    return(NA_real_)
  }
  
  median(x)
}


# ============================================================
# 1. MARKET LOCATION REFERENCE
# TRAINING DATA ONLY
# ============================================================

market_reference_graph <- train_clean %>%
  
  group_by(market_id) %>%
  
  summarise(
    
    market = first(market),
    
    admin1 = first(admin1),
    
    latitude = median(
      latitude,
      na.rm = TRUE
    ),
    
    longitude = median(
      longitude,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  
  filter(
    is.finite(latitude),
    is.finite(longitude)
  )


cat(
  "Number of markets in graph:",
  nrow(market_reference_graph),
  "\n"
)


# ============================================================
# 2. BUILD K-NEAREST-NEIGHBOR MARKET GRAPH
# ============================================================

K_NEIGHBORS <- 3


# Create coordinate matrix
coordinates <- as.matrix(
  
  market_reference_graph %>%
    
    select(
      longitude,
      latitude
    )
)


# Calculate Haversine distance matrix in KM
distance_matrix <- geosphere::distm(
  
  coordinates,
  
  fun = geosphere::distHaversine
  
) / 1000


# Prevent a market from selecting itself
diag(distance_matrix) <- Inf


# Create K-nearest-neighbor edges
market_edges <- purrr::map_dfr(
  
  seq_len(nrow(market_reference_graph)),
  
  function(i) {
    
    nearest_index <- order(
      distance_matrix[i, ]
    )[
      1:min(
        K_NEIGHBORS,
        nrow(market_reference_graph) - 1
      )
    ]
    
    
    tibble(
      
      source_market_id =
        market_reference_graph$market_id[i],
      
      destination_market_id =
        market_reference_graph$market_id[
          nearest_index
        ],
      
      distance_km =
        distance_matrix[
          i,
          nearest_index
        ]
    )
  }
)


# Add source and destination market information
market_graph_edges <- market_edges %>%
  
  left_join(
    
    market_reference_graph %>%
      
      rename(
        
        source_market_id = market_id,
        source_market = market,
        source_division = admin1,
        source_latitude = latitude,
        source_longitude = longitude
        
      ),
    
    by = "source_market_id"
  ) %>%
  
  left_join(
    
    market_reference_graph %>%
      
      rename(
        
        destination_market_id = market_id,
        destination_market = market,
        destination_division = admin1,
        destination_latitude = latitude,
        destination_longitude = longitude
        
      ),
    
    by = "destination_market_id"
  )


# Check graph edges
cat(
  "Number of graph edges:",
  nrow(market_graph_edges),
  "\n"
)

View(market_graph_edges)


# ============================================================
# 3. CREATE MONTHLY MARKET-COMMODITY PRICE DATA
# ============================================================

market_monthly <- top4_data %>%
  
  mutate(
    
    month = floor_date(
      date,
      "month"
    )
  ) %>%
  
  group_by(
    
    month,
    market_id,
    market,
    admin1,
    commodity,
    commodity_id,
    unit
    
  ) %>%
  
  summarise(
    
    price = median(
      price,
      na.rm = TRUE
    ),
    
    .groups = "drop"
    
  ) %>%
  
  arrange(
    market_id,
    commodity_id,
    month
  ) %>%
  
  group_by(
    market_id,
    commodity_id
  ) %>%
  
  mutate(
    
    # Previous month's price
    market_lag_1 =
      lag(
        price,
        1
      ),
    
    
    # Percentage price change
    market_change_pct =
      if_else(
        
        !is.na(market_lag_1) &
          market_lag_1 > 0,
        
        100 *
          (
            price -
              market_lag_1
          ) /
          market_lag_1,
        
        NA_real_
      )
    
  ) %>%
  
  ungroup()


cat(
  "Monthly market observations:",
  nrow(market_monthly),
  "\n"
)


# ============================================================
# 4. PREPARE NEIGHBOR MARKET DATA
# ============================================================

neighbor_monthly <- market_monthly %>%
  
  select(
    
    destination_market_id = market_id,
    
    month,
    
    commodity_id,
    
    neighbor_price = price,
    
    neighbor_change_pct = market_change_pct
    
  )


# ============================================================
# 5. CREATE MARKET-LEVEL GRAPH FEATURES
# ============================================================

market_graph_features <- market_monthly %>%
  
  select(
    
    source_market_id = market_id,
    
    month,
    
    admin1,
    
    commodity_id,
    
    own_market_price = price
    
  ) %>%
  
  # Join each market with its K nearest neighbors
  inner_join(
    
    market_graph_edges %>%
      
      select(
        
        source_market_id,
        destination_market_id,
        distance_km
        
      ),
    
    by = "source_market_id",
    
    relationship = "many-to-many"
    
  ) %>%
  
  # Get neighbor prices for the same month and commodity
  left_join(
    
    neighbor_monthly,
    
    by = c(
      
      "destination_market_id",
      "month",
      "commodity_id"
      
    )
    
  ) %>%
  
  group_by(
    
    source_market_id,
    
    admin1,
    
    month,
    
    commodity_id,
    
    own_market_price
    
  ) %>%
  
  summarise(
    
    # Distance-weighted average neighbor price
    graph_neighbor_price =
      weighted_mean_safe(
        
        neighbor_price,
        
        1 / (distance_km + 1)
        
      ),
    
    
    # Distance-weighted average neighbor price change
    graph_neighbor_change_pct =
      weighted_mean_safe(
        
        neighbor_change_pct,
        
        1 / (distance_km + 1)
        
      ),
    
    
    # Number of neighbors with available price
    graph_neighbors_available =
      sum(
        !is.na(neighbor_price)
      ),
    
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    # Difference between own price and neighbor price
    graph_price_gap =
      own_market_price -
      graph_neighbor_price
    
  )


cat(
  "Market-level graph feature rows:",
  nrow(market_graph_features),
  "\n"
)


# ============================================================
# 6. AGGREGATE MARKET GRAPH FEATURES TO DIVISION LEVEL
# ============================================================

division_graph_features <- market_graph_features %>%
  
  group_by(
    
    month,
    admin1,
    commodity_id
    
  ) %>%
  
  summarise(
    
    # Median neighbor price for the division
    graph_neighbor_price =
      median_or_na(
        graph_neighbor_price
      ),
    
    
    # Median neighbor price change
    graph_neighbor_change_pct =
      median_or_na(
        graph_neighbor_change_pct
      ),
    
    
    # Median price gap
    graph_price_gap =
      median_or_na(
        graph_price_gap
      ),
    
    
    # Average available neighbors
    graph_neighbors_available =
      mean(
        graph_neighbors_available,
        na.rm = TRUE
      ),
    
    
    .groups = "drop"
    
  )


cat(
  "Division-level graph feature rows:",
  nrow(division_graph_features),
  "\n"
)


# ============================================================
# 7. JOIN GRAPH FEATURES WITH DIVISION FEATURES
# ============================================================

division_features <- division_features %>%
  
  left_join(
    
    division_graph_features,
    
    by = c(
      
      "month",
      "admin1",
      "commodity_id"
      
    )
    
  )


# ============================================================
# 8. CHECK FINAL GRAPH FEATURES
# ============================================================

division_features %>%
  
  select(
    
    month,
    admin1,
    commodity,
    current_price,
    graph_neighbor_price,
    graph_neighbor_change_pct,
    graph_price_gap,
    graph_neighbors_available
    
  ) %>%
  
  head(20)


# ============================================================
# 9. CHECK MISSING VALUES IN GRAPH FEATURES
# ============================================================

division_features %>%
  
  summarise(
    
    missing_neighbor_price =
      sum(
        is.na(graph_neighbor_price)
      ),
    
    
    missing_neighbor_change =
      sum(
        is.na(graph_neighbor_change_pct)
      ),
    
    
    missing_price_gap =
      sum(
        is.na(graph_price_gap)
      ),
    
    
    missing_neighbors_available =
      sum(
        is.na(graph_neighbors_available)
      )
    
  )


# ============================================================
# 10. SUMMARY
# ============================================================

cat(
  "\n============================================",
  "\nGRAPH FEATURE CONSTRUCTION COMPLETE",
  "\n============================================",
  "\nMarkets in graph:",
  nrow(market_reference_graph),
  "\nGraph edges:",
  nrow(market_graph_edges),
  "\nMarket-level graph rows:",
  nrow(market_graph_features),
  "\nDivision-level graph rows:",
  nrow(division_graph_features),
  "\n"
)

# ============================================================
# PART 3B TO PART 10 - CORRECTED FINAL VERSION
# ============================================================


# ============================================================
# PART 3B
# LOAD PACKAGES
# ============================================================

library(tidyverse)
library(lubridate)
library(xgboost)
library(lightgbm)
library(ranger)
library(ggplot2)


# CatBoost must already be installed

if(!requireNamespace("catboost", quietly = TRUE)) {
  
  stop(
    "CatBoost is not installed. Install CatBoost first."
  )
  
}

library(catboost)


# ============================================================
# OUTPUT DIRECTORY
# ============================================================

OUTPUT_DIR <- "E:/FoodPriceResults"

if(!dir.exists(OUTPUT_DIR)) {
  
  dir.create(
    OUTPUT_DIR,
    recursive = TRUE
  )
  
}


# ============================================================
# REMOVE OLD INCOMPLETE RESULTS
# ============================================================

old_objects <- c(
  "results_1m",
  "results_3m",
  "results_6m",
  "all_metrics",
  "all_predictions",
  "model_ranking",
  "best_model_name",
  "best_model_each_horizon"
)

rm(
  list = intersect(
    old_objects,
    ls()
  )
)


# ============================================================
# CHECK REQUIRED OBJECTS
# ============================================================

required_objects <- c(
  "division_features",
  "train_clean",
  "test_clean",
  "split_month"
)

missing_objects <- required_objects[
  !sapply(required_objects, exists)
]

if(length(missing_objects) > 0) {
  
  stop(
    paste(
      "Missing objects:",
      paste(missing_objects, collapse = ", ")
    )
  )
  
}



# ============================================================
# PART 4
# MODEL FEATURES
# ============================================================

FEATURE_COLUMNS <- c(
  
  # Categorical
  
  "admin1",
  "commodity",
  "unit",
  
  
  # Current price
  
  "current_price",
  
  
  # Lags
  
  "lag_1",
  "lag_2",
  "lag_3",
  "lag_6",
  "lag_12",
  
  
  # Change
  
  "change_1m",
  "pct_change_1m",
  
  "change_3m",
  "pct_change_3m",
  
  
  # Rolling statistics
  
  "rolling_mean_3",
  "rolling_mean_6",
  "rolling_mean_12",
  
  "rolling_sd_3",
  "rolling_sd_6",
  
  
  # Market information
  
  "n_markets",
  "price_min",
  "price_max",
  "price_sd",
  "missing_price_flag",
  
  
  # Calendar
  
  "year",
  "month_number",
  "quarter",
  "month_sin",
  "month_cos",
  
  
  # Graph features
  
  "graph_neighbor_price",
  "graph_neighbor_change_pct",
  "graph_price_gap",
  "graph_neighbors_available"
)


# ============================================================
# CHECK FEATURE EXISTENCE
# ============================================================

missing_features <- setdiff(
  FEATURE_COLUMNS,
  names(division_features)
)

if(length(missing_features) > 0) {
  
  stop(
    paste(
      "Missing features:",
      paste(missing_features, collapse = ", ")
    )
  )
  
}

cat("\nAll required features exist.\n")



# ============================================================
# CATEGORICAL AND NUMERIC FEATURES
# ============================================================

CATEGORICAL_FEATURES <- c(
  "admin1",
  "commodity",
  "unit"
)

NUMERIC_FEATURES <- setdiff(
  FEATURE_COLUMNS,
  CATEGORICAL_FEATURES
)



# ============================================================
# CATEGORY LEVELS
#
# Learn categories using training period only.
# ============================================================

category_reference <- division_features %>%
  
  filter(
    month <= split_month
  )


get_levels_safe <- function(x) {
  
  values <- as.character(x)
  
  values <- values[
    !is.na(values) &
      values != ""
  ]
  
  unique(
    c(
      sort(unique(values)),
      "UNKNOWN"
    )
  )
  
}


CATEGORY_LEVELS <- list(
  
  admin1 =
    get_levels_safe(
      category_reference$admin1
    ),
  
  commodity =
    get_levels_safe(
      category_reference$commodity
    ),
  
  unit =
    get_levels_safe(
      category_reference$unit
    )
)


cat(
  "\nDivision levels:",
  length(CATEGORY_LEVELS$admin1) - 1,
  "\n"
)

cat(
  "Commodity levels:",
  length(CATEGORY_LEVELS$commodity) - 1,
  "\n"
)



# ============================================================
# SAFE NUMERIC CONVERSION
# ============================================================

safe_numeric <- function(x) {
  
  suppressWarnings(
    as.numeric(
      as.character(x)
    )
  )
  
}



# ============================================================
# FIT NUMERIC MEDIANS
#
# IMPORTANT:
# Only training data is used.
# ============================================================

fit_numeric_medians <- function(data) {
  
  output <- numeric(
    length(NUMERIC_FEATURES)
  )
  
  names(output) <- NUMERIC_FEATURES
  
  
  for(col in NUMERIC_FEATURES) {
    
    v <- safe_numeric(
      data[[col]]
    )
    
    v <- v[
      is.finite(v)
    ]
    
    
    if(length(v) == 0) {
      
      output[col] <- 0
      
    } else {
      
      output[col] <- median(
        v,
        na.rm = TRUE
      )
      
    }
    
  }
  
  
  return(output)
}



# ============================================================
# MANUAL ONE-HOT ENCODING
#
# This function NEVER removes rows.
# ============================================================

create_dummy_matrix <- function(
    x,
    allowed_levels,
    prefix
) {
  
  x <- as.character(x)
  
  
  # Missing or unseen category -> UNKNOWN
  
  invalid <- (
    is.na(x) |
      x == "" |
      !(x %in% allowed_levels)
  )
  
  x[invalid] <- "UNKNOWN"
  
  
  result <- matrix(
    0,
    nrow = length(x),
    ncol = length(allowed_levels)
  )
  
  
  for(j in seq_along(allowed_levels)) {
    
    result[, j] <- as.numeric(
      x == allowed_levels[j]
    )
    
  }
  
  
  colnames(result) <- paste0(
    prefix,
    "_",
    make.names(
      allowed_levels,
      unique = TRUE
    )
  )
  
  
  return(result)
}



# ============================================================
# SAFE FEATURE MATRIX
#
# NO model.matrix() on numeric variables.
# NO ROW DROPPING.
# ============================================================

encode_features_safe <- function(
    data,
    numeric_medians
) {
  
  
  number_rows <- nrow(data)
  
  
  if(number_rows == 0) {
    
    stop(
      "encode_features_safe received zero rows."
    )
    
  }
  
  
  # ==========================================================
  # NUMERIC MATRIX
  # ==========================================================
  
  numeric_matrix <- matrix(
    0,
    nrow = number_rows,
    ncol = length(NUMERIC_FEATURES)
  )
  
  colnames(numeric_matrix) <-
    NUMERIC_FEATURES
  
  
  for(j in seq_along(NUMERIC_FEATURES)) {
    
    col <- NUMERIC_FEATURES[j]
    
    
    v <- safe_numeric(
      data[[col]]
    )
    
    
    bad <- (
      is.na(v) |
        !is.finite(v)
    )
    
    
    if(any(bad)) {
      
      v[bad] <-
        numeric_medians[col]
      
    }
    
    
    numeric_matrix[, j] <- v
    
  }
  
  
  # ==========================================================
  # ADMIN1 DUMMIES
  # ==========================================================
  
  admin_matrix <- create_dummy_matrix(
    
    data$admin1,
    
    CATEGORY_LEVELS$admin1,
    
    "admin1"
    
  )
  
  
  # ==========================================================
  # COMMODITY DUMMIES
  # ==========================================================
  
  commodity_matrix <- create_dummy_matrix(
    
    data$commodity,
    
    CATEGORY_LEVELS$commodity,
    
    "commodity"
    
  )
  
  
  # ==========================================================
  # UNIT DUMMIES
  # ==========================================================
  
  unit_matrix <- create_dummy_matrix(
    
    data$unit,
    
    CATEGORY_LEVELS$unit,
    
    "unit"
    
  )
  
  
  # ==========================================================
  # COMBINE
  # ==========================================================
  
  final_matrix <- cbind(
    numeric_matrix,
    admin_matrix,
    commodity_matrix,
    unit_matrix
  )
  
  
  storage.mode(
    final_matrix
  ) <- "double"
  
  
  colnames(
    final_matrix
  ) <- make.names(
    
    colnames(
      final_matrix
    ),
    
    unique = TRUE
    
  )
  
  
  # Hard checks
  
  if(nrow(final_matrix) != number_rows) {
    
    stop(
      "ERROR: Rows were lost during encoding."
    )
    
  }
  
  
  if(any(!is.finite(final_matrix))) {
    
    stop(
      "ERROR: Encoded matrix contains NA/NaN/Inf."
    )
    
  }
  
  
  return(
    final_matrix
  )
}



# ============================================================
# REMOVE ZERO-VARIANCE FEATURES
#
# Determine from TRAIN only.
# ============================================================

find_useful_columns <- function(x) {
  
  keep <- apply(
    
    x,
    
    2,
    
    function(v) {
      
      length(
        unique(v)
      ) > 1
      
    }
    
  )
  
  
  names(keep)[keep]
}



# ============================================================
# MATRIX VALIDATION
# ============================================================

validate_matrix <- function(
    x,
    y,
    name
) {
  
  cat(
    "\n",
    name,
    "matrix:",
    nrow(x),
    "rows x",
    ncol(x),
    "columns\n"
  )
  
  
  cat(
    name,
    "target length:",
    length(y),
    "\n"
  )
  
  
  cat(
    name,
    "NA count:",
    sum(is.na(x)),
    "\n"
  )
  
  
  cat(
    name,
    "non-finite count:",
    sum(!is.finite(x)),
    "\n"
  )
  
  
  if(nrow(x) == 0) {
    
    stop(
      paste(
        name,
        "matrix has zero rows."
      )
    )
    
  }
  
  
  if(ncol(x) == 0) {
    
    stop(
      paste(
        name,
        "matrix has zero columns."
      )
    )
    
  }
  
  
  if(nrow(x) != length(y)) {
    
    stop(
      paste0(
        name,
        " X/y mismatch: ",
        nrow(x),
        " vs ",
        length(y)
      )
    )
    
  }
  
  
  if(any(!is.finite(x))) {
    
    stop(
      paste(
        name,
        "matrix contains invalid values."
      )
    )
    
  }
  
  
  if(any(!is.finite(y))) {
    
    stop(
      paste(
        name,
        "target contains invalid values."
      )
    )
    
  }
  
  
  cat(
    name,
    "matrix check PASSED.\n"
  )
}



# ============================================================
# PART 4B
# METRICS
# ============================================================

calculate_metrics <- function(
    actual,
    predicted
) {
  
  valid <- (
    is.finite(actual) &
      is.finite(predicted)
  )
  
  
  actual <- actual[valid]
  predicted <- predicted[valid]
  
  
  if(length(actual) == 0) {
    
    return(
      tibble(
        N = 0,
        MAE = NA_real_,
        RMSE = NA_real_,
        sMAPE = NA_real_,
        R2 = NA_real_
      )
    )
    
  }
  
  
  # MAE
  
  MAE <- mean(
    abs(
      actual -
        predicted
    )
  )
  
  
  # RMSE
  
  RMSE <- sqrt(
    mean(
      (
        actual -
          predicted
      )^2
    )
  )
  
  
  # sMAPE
  
  denominator <- (
    abs(actual) +
      abs(predicted)
  )
  
  
  smape_values <- ifelse(
    
    denominator == 0,
    
    0,
    
    200 *
      abs(
        actual -
          predicted
      ) /
      denominator
    
  )
  
  
  sMAPE <- mean(
    smape_values
  )
  
  
  # R2
  
  if(
    length(unique(actual)) <= 1
  ) {
    
    R2 <- NA_real_
    
  } else {
    
    R2 <- 1 -
      
      sum(
        (
          actual -
            predicted
        )^2
      ) /
      
      sum(
        (
          actual -
            mean(actual)
        )^2
      )
    
  }
  
  
  tibble(
    N = length(actual),
    MAE = MAE,
    RMSE = RMSE,
    sMAPE = sMAPE,
    R2 = R2
  )
}



# ============================================================
# PART 5
# FORECAST DATA SPLIT
# ============================================================

data_end_month <- floor_date(
  
  max(
    test_clean$date,
    na.rm = TRUE
  ),
  
  unit = "month"
)


cat(
  "\nTrain cutoff:",
  as.character(split_month),
  "\n"
)

cat(
  "Last available month:",
  as.character(data_end_month),
  "\n"
)



# ============================================================
# PREPARE HORIZON
# ============================================================

prepare_horizon_data <- function(h) {
  
  
  target_column <- paste0(
    "target_",
    h,
    "m"
  )
  
  
  target_date_column <- paste0(
    "target_date_",
    h,
    "m"
  )
  
  
  # ==========================================================
  # MODEL DATA
  # ==========================================================
  
  model_data <- division_features %>%
    
    mutate(
      
      target =
        .data[[target_column]],
      
      target_date =
        .data[[target_date_column]]
      
    ) %>%
    
    filter(
      
      !is.na(target),
      
      is.finite(target),
      
      target > 0,
      
      !is.na(current_price),
      
      !is.na(lag_12)
      
    ) %>%
    
    arrange(
      target_date
    )
  
  
  # ==========================================================
  # TRAIN + VALIDATION
  # ==========================================================
  
  train_validation <- model_data %>%
    
    filter(
      target_date <= split_month
    )
  
  
  # ==========================================================
  # TEST
  # ==========================================================
  
  test_data <- model_data %>%
    
    filter(
      
      target_date > split_month,
      
      target_date <= data_end_month
      
    )
  
  
  if(nrow(train_validation) == 0) {
    
    stop(
      paste(
        "No train observations for horizon",
        h
      )
    )
    
  }
  
  
  if(nrow(test_data) == 0) {
    
    stop(
      paste(
        "No test observations for horizon",
        h
      )
    )
    
  }
  
  
  # ==========================================================
  # LAST 12 TARGET MONTHS = VALIDATION
  # ==========================================================
  
  validation_start <- max(
    
    train_validation$target_date,
    
    na.rm = TRUE
    
  ) %m-% months(11)
  
  
  train_data <- train_validation %>%
    
    filter(
      target_date < validation_start
    )
  
  
  validation_data <- train_validation %>%
    
    filter(
      target_date >= validation_start
    )
  
  
  cat(
    "\n====================================\n"
  )
  
  cat(
    "Horizon:",
    h,
    "month(s)\n"
  )
  
  cat(
    "Train rows:",
    nrow(train_data),
    "\n"
  )
  
  cat(
    "Validation rows:",
    nrow(validation_data),
    "\n"
  )
  
  cat(
    "Test rows:",
    nrow(test_data),
    "\n"
  )
  
  cat(
    "Test period:",
    as.character(
      min(test_data$target_date)
    ),
    "to",
    as.character(
      max(test_data$target_date)
    ),
    "\n"
  )
  
  
  list(
    train = train_data,
    validation = validation_data,
    train_validation = train_validation,
    test = test_data
  )
}



# ============================================================
# PART 6
# MODEL PARAMETERS
# ============================================================

set.seed(42)


detected_cores <- parallel::detectCores()

if(
  is.na(detected_cores) ||
  detected_cores < 2
) {
  
  detected_cores <- 2
  
}


N_THREADS <- max(
  1,
  detected_cores - 1
)


cat(
  "\nCPU threads:",
  N_THREADS,
  "\n"
)



# ============================================================
# LIGHTGBM
# ============================================================

LGB_PARAMS <- list(
  
  objective =
    "regression",
  
  metric =
    "rmse",
  
  learning_rate =
    0.03,
  
  num_leaves =
    31,
  
  max_depth =
    -1,
  
  min_data_in_leaf =
    20,
  
  feature_fraction =
    0.80,
  
  bagging_fraction =
    0.80,
  
  bagging_freq =
    1,
  
  lambda_l1 =
    0.05,
  
  lambda_l2 =
    1,
  
  verbosity =
    -1,
  
  num_threads =
    N_THREADS
)



# ============================================================
# XGBOOST
# ============================================================

XGB_PARAMS <- list(
  
  objective =
    "reg:squarederror",
  
  eval_metric =
    "rmse",
  
  eta =
    0.03,
  
  max_depth =
    6,
  
  min_child_weight =
    5,
  
  subsample =
    0.80,
  
  colsample_bytree =
    0.80,
  
  lambda =
    1,
  
  alpha =
    0.05,
  
  tree_method =
    "hist",
  
  nthread =
    N_THREADS
)



# ============================================================
# CATBOOST
# ============================================================

CAT_PARAMS <- list(
  
  loss_function =
    "RMSE",
  
  eval_metric =
    "RMSE",
  
  iterations =
    3000,
  
  learning_rate =
    0.03,
  
  depth =
    8,
  
  l2_leaf_reg =
    5,
  
  random_strength =
    1,
  
  random_seed =
    42,
  
  early_stopping_rounds =
    100,
  
  use_best_model =
    TRUE,
  
  allow_writing_files =
    FALSE,
  
  logging_level =
    "Silent",
  
  thread_count =
    N_THREADS
)



# ============================================================
# PART 7
# TRAIN 4 MODELS FOR ONE HORIZON
# ============================================================

fit_one_horizon <- function(h) {
  
  
  cat(
    "\n\n########################################\n"
  )
  
  cat(
    "STARTING",
    h,
    "MONTH FORECAST\n"
  )
  
  cat(
    "########################################\n"
  )
  
  
  split_data <- prepare_horizon_data(h)
  
  
  # ==========================================================
  # FIT TRAIN PREPROCESSOR
  # ==========================================================
  
  numeric_medians <- fit_numeric_medians(
    split_data$train
  )
  
  
  # ==========================================================
  # ENCODE TRAIN + VALIDATION
  # ==========================================================
  
  x_train <- encode_features_safe(
    split_data$train,
    numeric_medians
  )
  
  
  x_valid <- encode_features_safe(
    split_data$validation,
    numeric_medians
  )
  
  
  y_train <- as.numeric(
    split_data$train$target
  )
  
  
  y_valid <- as.numeric(
    split_data$validation$target
  )
  
  
  # ==========================================================
  # REMOVE ZERO VARIANCE COLUMNS
  # LEARNED FROM TRAIN ONLY
  # ==========================================================
  
  useful_columns <- find_useful_columns(
    x_train
  )
  
  
  if(length(useful_columns) == 0) {
    
    stop(
      "All model features have zero variance."
    )
    
  }
  
  
  x_train <- x_train[
    ,
    useful_columns,
    drop = FALSE
  ]
  
  
  x_valid <- x_valid[
    ,
    useful_columns,
    drop = FALSE
  ]
  
  
  # ==========================================================
  # HARD MATRIX CHECK
  # ==========================================================
  
  cat(
    "\n===== MATRIX CHECK BEFORE MODELS =====\n"
  )
  
  
  validate_matrix(
    x_train,
    y_train,
    "TRAIN"
  )
  
  
  validate_matrix(
    x_valid,
    y_valid,
    "VALIDATION"
  )
  
  
  cat(
    "\nNumber of usable features:",
    ncol(x_train),
    "\n"
  )
  
  
  
  # ==========================================================
  # 1. LIGHTGBM
  # ==========================================================
  
  cat(
    "\nTraining LightGBM...\n"
  )
  
  
  lgb_train_data <- lightgbm::lgb.Dataset(
    
    data =
      x_train,
    
    label =
      y_train,
    
    free_raw_data =
      FALSE
    
  )
  
  
  # Explicit construction:
  # if there is a problem, it appears here.
  
  lightgbm::lgb.Dataset.construct(
    lgb_train_data
  )
  
  
  # Validation Dataset using TRAIN reference
  
  lgb_valid_data <-
    lightgbm::lgb.Dataset.create.valid(
      
      lgb_train_data,
      
      data =
        x_valid,
      
      label =
        y_valid
      
    )
  
  
  lightgbm::lgb.Dataset.construct(
    lgb_valid_data
  )
  
  
  cat(
    "LightGBM datasets constructed successfully.\n"
  )
  
  
  lgb_tuned <- lightgbm::lgb.train(
    
    params =
      LGB_PARAMS,
    
    data =
      lgb_train_data,
    
    nrounds =
      3000L,
    
    valids =
      list(
        validation =
          lgb_valid_data
      ),
    
    early_stopping_rounds =
      100L,
    
    verbose =
      -1L
    
  )
  
  
  best_lgb_rounds <-
    lgb_tuned$best_iter
  
  
  if(
    is.null(best_lgb_rounds) ||
    !is.finite(best_lgb_rounds) ||
    best_lgb_rounds < 1
  ) {
    
    best_lgb_rounds <- 3000L
    
  }
  
  
  best_lgb_rounds <-
    as.integer(best_lgb_rounds)
  
  
  cat(
    "LightGBM best iteration:",
    best_lgb_rounds,
    "\n"
  )
  
  
  
  # ==========================================================
  # 2. XGBOOST
  # ==========================================================
  
  cat(
    "\nTraining XGBoost...\n"
  )
  
  
  xgb_train_data <- xgb.DMatrix(
    
    data =
      x_train,
    
    label =
      y_train
    
  )
  
  
  xgb_valid_data <- xgb.DMatrix(
    
    data =
      x_valid,
    
    label =
      y_valid
    
  )
  
  
  xgb_tuned <- xgb.train(
    
    params =
      XGB_PARAMS,
    
    data =
      xgb_train_data,
    
    nrounds =
      3000,
    
    evals =
      list(
        validation =
          xgb_valid_data
      ),
    
    early_stopping_rounds =
      100,
    
    verbose =
      0
    
  )
  
  
  # Get best iteration
  
  best_xgb_rounds <- attr(
    xgb_tuned,
    "best_iteration"
  )
  
  
  if(
    is.null(best_xgb_rounds)
  ) {
    
    best_xgb_rounds <- tryCatch(
      
      {
        
        as.integer(
          xgb.attr(
            xgb_tuned,
            "best_iteration"
          )
        ) + 1L
        
      },
      
      error =
        function(e) {
          NA_integer_
        }
      
    )
    
  }
  
  
  if(
    is.null(best_xgb_rounds) ||
    is.na(best_xgb_rounds) ||
    best_xgb_rounds < 1
  ) {
    
    best_xgb_rounds <- 3000L
    
  }
  
  
  best_xgb_rounds <-
    as.integer(best_xgb_rounds)
  
  
  cat(
    "XGBoost best iteration:",
    best_xgb_rounds,
    "\n"
  )
  
  
  
  # ==========================================================
  # 3. CATBOOST
  # ==========================================================
  
  cat(
    "\nTraining CatBoost...\n"
  )
  
  
  cat_train_pool <- catboost.load_pool(
    
    data =
      x_train,
    
    label =
      y_train
    
  )
  
  
  cat_valid_pool <- catboost.load_pool(
    
    data =
      x_valid,
    
    label =
      y_valid
    
  )
  
  
  cat_tuned <- catboost.train(
    
    learn_pool =
      cat_train_pool,
    
    test_pool =
      cat_valid_pool,
    
    params =
      CAT_PARAMS
    
  )
  
  
  best_cat_rounds <-
    cat_tuned$tree_count
  
  
  if(
    is.null(best_cat_rounds) ||
    !is.finite(best_cat_rounds) ||
    best_cat_rounds < 1
  ) {
    
    best_cat_rounds <-
      CAT_PARAMS$iterations
    
  }
  
  
  best_cat_rounds <-
    as.integer(best_cat_rounds)
  
  
  cat(
    "CatBoost best iteration:",
    best_cat_rounds,
    "\n"
  )
  
  
  
  # ==========================================================
  # 4. RANDOM FOREST
  # ==========================================================
  
  cat(
    "\nTuning Random Forest...\n"
  )
  
  
  number_features <- ncol(
    x_train
  )
  
  
  rf_mtry_grid <- unique(
    
    pmax(
      
      1,
      
      pmin(
        
        number_features,
        
        c(
          
          floor(
            sqrt(
              number_features
            )
          ),
          
          floor(
            number_features / 3
          ),
          
          floor(
            number_features / 2
          )
          
        )
        
      )
      
    )
    
  )
  
  
  rf_results <- tibble()
  
  
  rf_train_df <- as.data.frame(
    x_train
  )
  
  rf_train_df$target <-
    y_train
  
  
  for(mtry_value in rf_mtry_grid) {
    
    cat(
      "RF mtry =",
      mtry_value,
      "\n"
    )
    
    
    rf_temp <- ranger(
      
      target ~ .,
      
      data =
        rf_train_df,
      
      num.trees =
        700,
      
      mtry =
        mtry_value,
      
      min.node.size =
        5,
      
      sample.fraction =
        0.80,
      
      seed =
        42,
      
      num.threads =
        N_THREADS
      
    )
    
    
    rf_valid_pred <- predict(
      
      rf_temp,
      
      data =
        as.data.frame(
          x_valid
        )
      
    )$predictions
    
    
    rf_validation_rmse <- sqrt(
      
      mean(
        
        (
          y_valid -
            rf_valid_pred
        )^2
        
      )
      
    )
    
    
    rf_results <- bind_rows(
      
      rf_results,
      
      tibble(
        
        mtry =
          mtry_value,
        
        Validation_RMSE =
          rf_validation_rmse
        
      )
      
    )
    
  }
  
  
  best_rf_mtry <- rf_results %>%
    
    arrange(
      Validation_RMSE
    ) %>%
    
    slice(1) %>%
    
    pull(
      mtry
    )
  
  
  cat(
    "Random Forest best mtry:",
    best_rf_mtry,
    "\n"
  )
  
  
  
  # ==========================================================
  # FINAL REFIT ON TRAIN + VALIDATION
  # ==========================================================
  
  cat(
    "\nRefitting final models on Train + Validation...\n"
  )
  
  
  # New medians learned from full train-validation data
  
  final_medians <- fit_numeric_medians(
    split_data$train_validation
  )
  
  
  x_trainval <- encode_features_safe(
    
    split_data$train_validation,
    
    final_medians
    
  )
  
  
  x_test <- encode_features_safe(
    
    split_data$test,
    
    final_medians
    
  )
  
  
  y_trainval <- as.numeric(
    split_data$train_validation$target
  )
  
  
  y_test <- as.numeric(
    split_data$test$target
  )
  
  
  # Relearn zero-variance columns using train-validation
  
  final_useful_columns <- find_useful_columns(
    x_trainval
  )
  
  
  x_trainval <- x_trainval[
    ,
    final_useful_columns,
    drop = FALSE
  ]
  
  
  x_test <- x_test[
    ,
    final_useful_columns,
    drop = FALSE
  ]
  
  
  validate_matrix(
    x_trainval,
    y_trainval,
    "FINAL TRAIN"
  )
  
  
  validate_matrix(
    x_test,
    y_test,
    "TEST"
  )
  
  
  
  # ==========================================================
  # FINAL LIGHTGBM
  # ==========================================================
  
  cat(
    "\nFinal LightGBM...\n"
  )
  
  
  final_lgb_data <- lightgbm::lgb.Dataset(
    
    data =
      x_trainval,
    
    label =
      y_trainval,
    
    free_raw_data =
      FALSE
    
  )
  
  
  lightgbm::lgb.Dataset.construct(
    final_lgb_data
  )
  
  
  model_lgb <- lightgbm::lgb.train(
    
    params =
      LGB_PARAMS,
    
    data =
      final_lgb_data,
    
    nrounds =
      best_lgb_rounds,
    
    verbose =
      -1
    
  )
  
  
  pred_lgb <- predict(
    model_lgb,
    x_test
  )
  
  
  
  # ==========================================================
  # FINAL XGBOOST
  # ==========================================================
  
  cat(
    "Final XGBoost...\n"
  )
  
  
  final_xgb_data <- xgb.DMatrix(
    
    data =
      x_trainval,
    
    label =
      y_trainval
    
  )
  
  
  model_xgb <- xgb.train(
    
    params =
      XGB_PARAMS,
    
    data =
      final_xgb_data,
    
    nrounds =
      best_xgb_rounds,
    
    verbose =
      0
    
  )
  
  
  pred_xgb <- predict(
    
    model_xgb,
    
    xgb.DMatrix(
      x_test
    )
    
  )
  
  
  
  # ==========================================================
  # FINAL CATBOOST
  # ==========================================================
  
  cat(
    "Final CatBoost...\n"
  )
  
  
  final_cat_params <- CAT_PARAMS
  
  final_cat_params$iterations <-
    best_cat_rounds
  
  final_cat_params$use_best_model <-
    FALSE
  
  final_cat_params$early_stopping_rounds <-
    NULL
  
  
  final_cat_train <- catboost.load_pool(
    
    data =
      x_trainval,
    
    label =
      y_trainval
    
  )
  
  
  final_cat_test <- catboost.load_pool(
    
    data =
      x_test
    
  )
  
  
  model_cat <- catboost.train(
    
    learn_pool =
      final_cat_train,
    
    params =
      final_cat_params
    
  )
  
  
  pred_cat <- catboost.predict(
    
    model =
      model_cat,
    
    pool =
      final_cat_test
    
  )
  
  
  
  # ==========================================================
  # FINAL RANDOM FOREST
  # ==========================================================
  
  cat(
    "Final Random Forest...\n"
  )
  
  
  rf_final_df <- as.data.frame(
    x_trainval
  )
  
  
  rf_final_df$target <-
    y_trainval
  
  
  final_rf_mtry <- min(
    
    best_rf_mtry,
    
    ncol(
      x_trainval
    )
    
  )
  
  
  model_rf <- ranger(
    
    target ~ .,
    
    data =
      rf_final_df,
    
    num.trees =
      1000,
    
    mtry =
      final_rf_mtry,
    
    min.node.size =
      5,
    
    sample.fraction =
      0.80,
    
    importance =
      "permutation",
    
    seed =
      42,
    
    num.threads =
      N_THREADS
    
  )
  
  
  pred_rf <- predict(
    
    model_rf,
    
    data =
      as.data.frame(
        x_test
      )
    
  )$predictions
  
  
  
  # ==========================================================
  # TEST INFORMATION
  # ==========================================================
  
  test_information <- split_data$test %>%
    
    transmute(
      
      Origin_Date =
        month,
      
      Target_Date =
        target_date,
      
      Division =
        admin1,
      
      Commodity =
        commodity,
      
      Unit =
        unit,
      
      Actual =
        target
      
    )
  
  
  
  # ==========================================================
  # PREDICTIONS
  # ==========================================================
  
  predictions <- bind_rows(
    
    
    test_information %>%
      
      mutate(
        
        Model =
          "LightGBM",
        
        Horizon =
          h,
        
        Predicted =
          as.numeric(
            pred_lgb
          )
        
      ),
    
    
    test_information %>%
      
      mutate(
        
        Model =
          "XGBoost",
        
        Horizon =
          h,
        
        Predicted =
          as.numeric(
            pred_xgb
          )
        
      ),
    
    
    test_information %>%
      
      mutate(
        
        Model =
          "CatBoost",
        
        Horizon =
          h,
        
        Predicted =
          as.numeric(
            pred_cat
          )
        
      ),
    
    
    test_information %>%
      
      mutate(
        
        Model =
          "RandomForest",
        
        Horizon =
          h,
        
        Predicted =
          as.numeric(
            pred_rf
          )
        
      )
    
  ) %>%
    
    mutate(
      
      Error =
        Predicted -
        Actual,
      
      Absolute_Error =
        abs(Error),
      
      Percentage_Error =
        
        if_else(
          
          Actual != 0,
          
          100 *
            Absolute_Error /
            abs(Actual),
          
          NA_real_
          
        )
      
    )
  
  
  
  # ==========================================================
  # METRICS
  # ==========================================================
  
  metrics <- predictions %>%
    
    group_by(
      Model,
      Horizon
    ) %>%
    
    group_modify(
      
      ~ calculate_metrics(
        
        actual =
          .x$Actual,
        
        predicted =
          .x$Predicted
        
      )
      
    ) %>%
    
    ungroup()
  
  
  
  # ==========================================================
  # RETURN
  # ==========================================================
  
  list(
    
    metrics =
      metrics,
    
    predictions =
      predictions,
    
    tuning =
      list(
        
        LightGBM =
          best_lgb_rounds,
        
        XGBoost =
          best_xgb_rounds,
        
        CatBoost =
          best_cat_rounds,
        
        RandomForest =
          best_rf_mtry
        
      ),
    
    rf_tuning =
      rf_results,
    
    models =
      list(
        
        LightGBM =
          model_lgb,
        
        XGBoost =
          model_xgb,
        
        CatBoost =
          model_cat,
        
        RandomForest =
          model_rf
        
      )
    
  )
  
}



# ============================================================
# IMPORTANT TEST BEFORE RUNNING ALL 12 MODELS
# ============================================================

cat(
  "\n\n========================================\n"
)

cat(
  "PRE-MODEL MATRIX TEST\n"
)

cat(
  "========================================\n"
)


temp_split <- prepare_horizon_data(1)


temp_medians <- fit_numeric_medians(
  temp_split$train
)


temp_x <- encode_features_safe(
  
  temp_split$train,
  
  temp_medians
  
)


cat(
  "\nOriginal Train Rows:",
  nrow(temp_split$train),
  "\n"
)


cat(
  "Encoded Matrix Rows:",
  nrow(temp_x),
  "\n"
)


cat(
  "Encoded Matrix Columns:",
  ncol(temp_x),
  "\n"
)


cat(
  "NA:",
  sum(is.na(temp_x)),
  "\n"
)


cat(
  "Non-finite:",
  sum(!is.finite(temp_x)),
  "\n"
)


if(
  nrow(temp_x) !=
  nrow(temp_split$train)
) {
  
  stop(
    "PRE-MODEL TEST FAILED: row loss detected."
  )
  
}


if(
  any(
    !is.finite(temp_x)
  )
) {
  
  stop(
    "PRE-MODEL TEST FAILED: invalid values remain."
  )
  
}


cat(
  "\nPRE-MODEL MATRIX TEST PASSED.\n"
)



# ============================================================
# LIGHTGBM MINI TEST
#
# Run a few trees before expensive training.
# ============================================================

cat(
  "\nTesting LightGBM dataset construction...\n"
)


temp_useful_columns <- find_useful_columns(
  temp_x
)


temp_x_lgb <- temp_x[
  ,
  temp_useful_columns,
  drop = FALSE
]


temp_y <- as.numeric(
  temp_split$train$target
)


validate_matrix(
  temp_x_lgb,
  temp_y,
  "LIGHTGBM MINI TEST"
)


temp_lgb_dataset <- lightgbm::lgb.Dataset(
  
  data =
    temp_x_lgb,
  
  label =
    temp_y,
  
  free_raw_data =
    FALSE
  
)


lightgbm::lgb.Dataset.construct(
  temp_lgb_dataset
)


temp_lgb_model <- lightgbm::lgb.train(
  
  params =
    list(
      
      objective =
        "regression",
      
      metric =
        "rmse",
      
      verbosity =
        -1,
      
      num_threads =
        N_THREADS
      
    ),
  
  data =
    temp_lgb_dataset,
  
  nrounds =
    5,
  
  verbose =
    -1
  
)


cat(
  "\nLIGHTGBM MINI TEST PASSED.\n"
)


rm(
  temp_lgb_model,
  temp_lgb_dataset,
  temp_x_lgb,
  temp_x,
  temp_y,
  temp_split,
  temp_medians
)



# ============================================================
# PART 8
# RUN 12 MODELS
# ============================================================


# ============================================================
# 1 MONTH
# ============================================================

results_1m <- fit_one_horizon(
  1
)



# ============================================================
# 3 MONTHS
# ============================================================

results_3m <- fit_one_horizon(
  3
)



# ============================================================
# 6 MONTHS
# ============================================================

results_6m <- fit_one_horizon(
  6
)


cat(
  "\n\n========================================\n"
)

cat(
  "ALL 12 MODELS COMPLETED\n"
)

cat(
  "========================================\n"
)



# ============================================================
# PART 9
# MODEL COMPARISON
# ============================================================

all_metrics <- bind_rows(
  
  results_1m$metrics,
  
  results_3m$metrics,
  
  results_6m$metrics
  
) %>%
  
  arrange(
    Horizon,
    sMAPE,
    MAE,
    RMSE
  )


cat(
  "\n\n========================================\n"
)

cat(
  "ALL MODEL METRICS\n"
)

cat(
  "========================================\n"
)


print(
  all_metrics
)


View(
  all_metrics
)


write_csv(
  
  all_metrics,
  
  file.path(
    OUTPUT_DIR,
    "01_all_model_metrics.csv"
  )
)



# ============================================================
# PART 9B
# BEST MODEL FOR EACH HORIZON
# ============================================================

best_model_each_horizon <- all_metrics %>%
  
  group_by(
    Horizon
  ) %>%
  
  arrange(
    sMAPE,
    MAE,
    RMSE
  ) %>%
  
  slice(1) %>%
  
  ungroup()


cat(
  "\n\n========================================\n"
)

cat(
  "BEST MODEL FOR EACH HORIZON\n"
)

cat(
  "========================================\n"
)


print(
  best_model_each_horizon
)


write_csv(
  
  best_model_each_horizon,
  
  file.path(
    OUTPUT_DIR,
    "02_best_model_each_horizon.csv"
  )
)



# ============================================================
# PART 9C
# ALL TEST PREDICTIONS
# ============================================================

all_predictions <- bind_rows(
  
  results_1m$predictions,
  
  results_3m$predictions,
  
  results_6m$predictions
  
)


write_csv(
  
  all_predictions,
  
  file.path(
    OUTPUT_DIR,
    "03_all_test_predictions.csv"
  )
)



# ============================================================
# PART 10
# OVERALL MODEL RANKING
# ============================================================

model_ranking <- all_metrics %>%
  
  group_by(
    Model
  ) %>%
  
  summarise(
    
    Mean_sMAPE =
      mean(
        sMAPE,
        na.rm = TRUE
      ),
    
    Mean_MAE =
      mean(
        MAE,
        na.rm = TRUE
      ),
    
    Mean_RMSE =
      mean(
        RMSE,
        na.rm = TRUE
      ),
    
    Mean_R2 =
      mean(
        R2,
        na.rm = TRUE
      ),
    
    .groups =
      "drop"
    
  ) %>%
  
  arrange(
    Mean_sMAPE,
    Mean_MAE,
    Mean_RMSE
  ) %>%
  
  mutate(
    Rank =
      row_number()
  )


cat(
  "\n\n========================================\n"
)

cat(
  "OVERALL MODEL RANKING\n"
)

cat(
  "========================================\n"
)


print(
  model_ranking
)


View(
  model_ranking
)



# ============================================================
# SELECT OVERALL BEST MODEL
# ============================================================

best_model_name <-
  model_ranking$Model[1]


cat(
  "\n****************************************\n"
)

cat(
  "BEST OVERALL MODEL:",
  best_model_name,
  "\n"
)

cat(
  "****************************************\n"
)



# ============================================================
# BEST MODEL METRICS BY HORIZON
# ============================================================

best_model_metrics <- all_metrics %>%
  
  filter(
    Model ==
      best_model_name
  ) %>%
  
  arrange(
    Horizon
  )


print(
  best_model_metrics
)



# ============================================================
# SAVE RANKING
# ============================================================

write_csv(
  
  model_ranking,
  
  file.path(
    OUTPUT_DIR,
    "04_overall_model_ranking.csv"
  )
)


write_csv(
  
  best_model_metrics,
  
  file.path(
    OUTPUT_DIR,
    "05_best_overall_model_metrics.csv"
  )
)



# ============================================================
# FINAL OUTPUT CHECK
# ============================================================

cat(
  "\n\n========================================\n"
)

cat(
  "PART 3B TO PART 10 COMPLETED\n"
)

cat(
  "========================================\n"
)


cat(
  "\nOverall Best Model:",
  best_model_name,
  "\n"
)


cat(
  "\nObjects Available:\n"
)

cat(
  "results_1m\n"
)

cat(
  "results_3m\n"
)

cat(
  "results_6m\n"
)

cat(
  "all_metrics\n"
)

cat(
  "all_predictions\n"
)

cat(
  "best_model_each_horizon\n"
)

cat(
  "model_ranking\n"
)

cat(
  "best_model_name\n"
)

cat(
  "best_model_metrics\n"
)

# ============================================================
# PART 11 TO FINAL
# FINAL RESULTS, FUTURE FORECASTING
# AND MARKET-TO-MARKET PRICE TRANSMISSION
# ============================================================


# ============================================================
# PART 11
# MODEL COMPARISON GRAPHS
# ============================================================

library(tidyverse)
library(lubridate)
library(lightgbm)
library(ggplot2)


# ------------------------------------------------------------
# Check required results
# ------------------------------------------------------------

required_result_objects <- c(
  "all_metrics",
  "all_predictions",
  "model_ranking",
  "best_model_name",
  "results_1m",
  "results_3m",
  "results_6m",
  "division_features",
  "data_end_month"
)


missing_result_objects <- required_result_objects[
  !sapply(
    required_result_objects,
    exists
  )
]


if(length(missing_result_objects) > 0){
  
  stop(
    paste(
      "Missing objects:",
      paste(
        missing_result_objects,
        collapse = ", "
      )
    )
  )
  
}


cat(
  "\nBest Model Selected:",
  best_model_name,
  "\n"
)


# ============================================================
# 11.1 sMAPE MODEL COMPARISON
# ============================================================

smape_plot <- ggplot(
  
  all_metrics,
  
  aes(
    x = Model,
    y = sMAPE,
    fill = Model
  )
  
) +
  
  geom_col(
    width = 0.7
  ) +
  
  geom_text(
    
    aes(
      label = round(
        sMAPE,
        2
      )
    ),
    
    vjust = -0.4,
    
    size = 3.5
    
  ) +
  
  facet_wrap(
    
    ~ Horizon,
    
    scales = "free_y",
    
    labeller = labeller(
      
      Horizon = function(x){
        
        paste0(
          x,
          "-Month"
        )
        
      }
      
    )
    
  ) +
  
  labs(
    
    title =
      "Comparison of Forecasting Models",
    
    subtitle =
      "sMAPE across 1-, 3-, and 6-Month Forecast Horizons",
    
    x =
      "Machine Learning Model",
    
    y =
      "sMAPE (%)"
    
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    
    legend.position =
      "none",
    
    axis.text.x =
      element_text(
        angle = 25,
        hjust = 1
      )
    
  )


print(
  smape_plot
)


ggsave(
  
  file.path(
    OUTPUT_DIR,
    "11_model_comparison_smape.png"
  ),
  
  smape_plot,
  
  width = 10,
  height = 6,
  dpi = 300
  
)



# ============================================================
# 11.2 RMSE MODEL COMPARISON
# ============================================================

rmse_plot <- ggplot(
  
  all_metrics,
  
  aes(
    x = Model,
    y = RMSE,
    fill = Model
  )
  
) +
  
  geom_col(
    width = 0.7
  ) +
  
  geom_text(
    
    aes(
      label = round(
        RMSE,
        2
      )
    ),
    
    vjust = -0.4,
    
    size = 3.5
    
  ) +
  
  facet_wrap(
    ~ Horizon,
    scales = "free_y"
  ) +
  
  labs(
    
    title =
      "RMSE Comparison of Forecasting Models",
    
    x =
      "Machine Learning Model",
    
    y =
      "RMSE (BDT)"
    
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    
    legend.position =
      "none",
    
    axis.text.x =
      element_text(
        angle = 25,
        hjust = 1
      )
    
  )


print(
  rmse_plot
)


ggsave(
  
  file.path(
    OUTPUT_DIR,
    "12_model_comparison_rmse.png"
  ),
  
  rmse_plot,
  
  width = 10,
  height = 6,
  dpi = 300
  
)



# ============================================================
# 11.3 R2 MODEL COMPARISON
# ============================================================

r2_plot <- ggplot(
  
  all_metrics,
  
  aes(
    x = Model,
    y = R2,
    fill = Model
  )
  
) +
  
  geom_col(
    width = 0.7
  ) +
  
  geom_text(
    
    aes(
      label = round(
        R2,
        3
      )
    ),
    
    vjust = -0.4,
    
    size = 3.5
    
  ) +
  
  facet_wrap(
    ~ Horizon
  ) +
  
  labs(
    
    title =
      "R-Squared Comparison",
    
    x =
      "Machine Learning Model",
    
    y =
      expression(R^2)
    
  ) +
  
  theme_minimal(
    base_size = 12
  ) +
  
  theme(
    
    legend.position =
      "none",
    
    axis.text.x =
      element_text(
        angle = 25,
        hjust = 1
      )
    
  )


print(
  r2_plot
)


ggsave(
  
  file.path(
    OUTPUT_DIR,
    "13_model_comparison_r2.png"
  ),
  
  r2_plot,
  
  width = 10,
  height = 6,
  dpi = 300
  
)



# ============================================================
# PART 12
# BEST MODEL ACTUAL VS PREDICTION TABLE
# ============================================================

best_predictions <- all_predictions %>%
  
  filter(
    Model ==
      best_model_name
  ) %>%
  
  mutate(
    
    Error =
      Predicted -
      Actual,
    
    Absolute_Error =
      abs(
        Error
      ),
    
    Absolute_Percentage_Error =
      
      if_else(
        
        Actual != 0,
        
        100 *
          Absolute_Error /
          abs(
            Actual
          ),
        
        NA_real_
        
      ),
    
    Error_Direction =
      
      case_when(
        
        Error > 0 ~
          "Over-prediction",
        
        Error < 0 ~
          "Under-prediction",
        
        TRUE ~
          "Exact"
        
      )
    
  ) %>%
  
  arrange(
    Horizon,
    Commodity,
    Division,
    Target_Date
  )


View(
  best_predictions
)


write_csv(
  
  best_predictions,
  
  file.path(
    OUTPUT_DIR,
    "14_best_model_actual_vs_prediction.csv"
  )
  
)



# ============================================================
# PART 13
# ERROR ANALYSIS TABLES
# ============================================================


# ============================================================
# 13.1 OVERALL ERROR BY HORIZON
# ============================================================

error_by_horizon <- best_predictions %>%
  
  group_by(
    Horizon
  ) %>%
  
  group_modify(
    
    ~ calculate_metrics(
      
      actual =
        .x$Actual,
      
      predicted =
        .x$Predicted
      
    )
    
  ) %>%
  
  ungroup()


print(
  error_by_horizon
)


write_csv(
  
  error_by_horizon,
  
  file.path(
    OUTPUT_DIR,
    "15_error_by_horizon.csv"
  )
  
)

# ============================================================
# ACTUAL VS PREDICTED PRICE - COLOR GRAPH
# ============================================================

library(ggplot2)

actual_vs_predicted_plot <- ggplot(
  
  best_predictions,
  
  aes(
    x = Actual,
    y = Predicted,
    color = Commodity
  )
  
) +
  
  geom_point(
    size = 2.2,
    alpha = 0.75
  ) +
  
  # Perfect prediction reference line
  geom_abline(
    slope = 1,
    intercept = 0,
    linetype = "dashed",
    color = "gray40",
    linewidth = 0.7
  ) +
  
  # Same layout as your current image
  facet_grid(
    Horizon ~ Commodity,
    scales = "free"
  ) +
  
  # Different color for each commodity
  scale_color_manual(
    values = c(
      "Lentils (Masur)" = "#E76F51",
      "Oil (Palm)"      = "#2A9D8F",
      "Rice (Coarse)"   = "#457B9D",
      "Wheat Flour"     = "#F4A261"
    )
  ) +
  
  labs(
    title = "Actual vs Predicted Food Prices",
    subtitle = paste(
      "Best Model:",
      best_model_name
    ),
    x = "Actual Price (BDT)",
    y = "Predicted Price (BDT)"
  ) +
  
  theme_minimal(
    base_size = 11
  ) +
  
  theme(
    legend.position = "none",
    
    plot.title = element_text(
      face = "bold",
      size = 15
    ),
    
    plot.subtitle = element_text(
      size = 11
    ),
    
    strip.text = element_text(
      face = "bold"
    ),
    
    panel.grid.minor = element_blank()
  )


# Show graph
print(
  actual_vs_predicted_plot
)


# Save graph
ggsave(
  filename = file.path(
    OUTPUT_DIR,
    "Actual_vs_Predicted_Color.png"
  ),
  plot = actual_vs_predicted_plot,
  width = 11,
  height = 6,
  dpi = 300
)

# ============================================================
# 13.2 ERROR BY COMMODITY
# ============================================================

error_by_commodity <- best_predictions %>%
  
  group_by(
    Horizon,
    Commodity
  ) %>%
  
  group_modify(
    
    ~ calculate_metrics(
      
      actual =
        .x$Actual,
      
      predicted =
        .x$Predicted
      
    )
    
  ) %>%
  
  ungroup() %>%
  
  arrange(
    Horizon,
    sMAPE
  )


View(
  error_by_commodity
)


write_csv(
  
  error_by_commodity,
  
  file.path(
    OUTPUT_DIR,
    "16_error_by_commodity.csv"
  )
  
)



# ============================================================
# 13.3 ERROR BY DIVISION
# ============================================================

error_by_division <- best_predictions %>%
  
  group_by(
    Horizon,
    Division
  ) %>%
  
  group_modify(
    
    ~ calculate_metrics(
      
      actual =
        .x$Actual,
      
      predicted =
        .x$Predicted
      
    )
    
  ) %>%
  
  ungroup() %>%
  
  arrange(
    Horizon,
    sMAPE
  )


View(
  error_by_division
)


write_csv(
  
  error_by_division,
  
  file.path(
    OUTPUT_DIR,
    "17_error_by_division.csv"
  )
  
)



# ============================================================
# 13.4 ERROR BY COMMODITY × DIVISION
# ============================================================

error_by_commodity_division <- best_predictions %>%
  
  group_by(
    Horizon,
    Commodity,
    Division
  ) %>%
  
  group_modify(
    
    ~ calculate_metrics(
      
      actual =
        .x$Actual,
      
      predicted =
        .x$Predicted
      
    )
    
  ) %>%
  
  ungroup()


View(
  error_by_commodity_division
)


write_csv(
  
  error_by_commodity_division,
  
  file.path(
    OUTPUT_DIR,
    "18_error_by_commodity_division.csv"
  )
  
)



# ============================================================
# PART 14
# ACTUAL VS PREDICTED GRAPHS
# ============================================================

commodities_to_plot <- sort(
  unique(
    best_predictions$Commodity
  )
)


for(current_commodity in commodities_to_plot){
  
  
  plot_data <- best_predictions %>%
    
    filter(
      Commodity ==
        current_commodity
    )
  
  
  plot_long <- plot_data %>%
    
    select(
      Target_Date,
      Division,
      Horizon,
      Actual,
      Predicted
    ) %>%
    
    pivot_longer(
      
      cols =
        c(
          Actual,
          Predicted
        ),
      
      names_to =
        "Series",
      
      values_to =
        "Price"
      
    )
  
  
  p <- ggplot(
    
    plot_long,
    
    aes(
      x = Target_Date,
      y = Price,
      linetype = Series,
      group = Series
    )
    
  ) +
    
    geom_line(
      linewidth = 0.8
    ) +
    
    geom_point(
      size = 1.2
    ) +
    
    facet_grid(
      
      Horizon ~ Division,
      
      scales =
        "free_y",
      
      labeller =
        labeller(
          
          Horizon =
            function(x){
              
              paste0(
                x,
                "-Month"
              )
              
            }
          
        )
      
    ) +
    
    labs(
      
      title =
        paste0(
          current_commodity,
          ": Actual vs Predicted Prices"
        ),
      
      subtitle =
        paste(
          "Best model:",
          best_model_name
        ),
      
      x =
        "Target Month",
      
      y =
        "Price (BDT)",
      
      linetype =
        NULL
      
    ) +
    
    theme_minimal(
      base_size = 10
    ) +
    
    theme(
      
      axis.text.x =
        element_text(
          angle = 45,
          hjust = 1
        ),
      
      legend.position =
        "bottom"
      
    )
  
  
  print(
    p
  )
  
  
  safe_name <- gsub(
    
    "[^A-Za-z0-9]+",
    
    "_",
    
    current_commodity
    
  )
  
  
  ggsave(
    
    file.path(
      
      OUTPUT_DIR,
      
      paste0(
        "19_actual_predicted_",
        safe_name,
        ".png"
      )
      
    ),
    
    p,
    
    width = 18,
    height = 9,
    dpi = 300
    
  )
  
}



# ============================================================
# 14.2 ACTUAL VS PREDICTED SCATTER
# ============================================================

actual_predicted_scatter <- ggplot(
  
  best_predictions,
  
  aes(
    x = Actual,
    y = Predicted
  )
  
) +
  
  geom_point(
    alpha = 0.6
  ) +
  
  geom_abline(
    
    slope = 1,
    intercept = 0,
    linetype = "dashed"
    
  ) +
  
  facet_grid(
    
    Horizon ~ Commodity,
    
    scales = "free"
    
  ) +
  
  labs(
    
    title =
      "Actual vs Predicted Food Prices",
    
    subtitle =
      paste(
        "Best Model:",
        best_model_name
      ),
    
    x =
      "Actual Price (BDT)",
    
    y =
      "Predicted Price (BDT)"
    
  ) +
  
  theme_minimal()


print(
  actual_predicted_scatter
)


ggsave(
  
  file.path(
    OUTPUT_DIR,
    "20_actual_vs_predicted_scatter.png"
  ),
  
  actual_predicted_scatter,
  
  width = 13,
  height = 8,
  dpi = 300
  
)



# ============================================================
# PART 15
# LIGHTGBM FEATURE IMPORTANCE
# ============================================================

if(
  best_model_name ==
  "LightGBM"
){
  
  
  importance_1m <- lightgbm::lgb.importance(
    
    results_1m$models$LightGBM,
    
    percentage = TRUE
    
  ) %>%
    
    as_tibble() %>%
    
    mutate(
      Horizon = 1
    )
  
  
  importance_3m <- lightgbm::lgb.importance(
    
    results_3m$models$LightGBM,
    
    percentage = TRUE
    
  ) %>%
    
    as_tibble() %>%
    
    mutate(
      Horizon = 3
    )
  
  
  importance_6m <- lightgbm::lgb.importance(
    
    results_6m$models$LightGBM,
    
    percentage = TRUE
    
  ) %>%
    
    as_tibble() %>%
    
    mutate(
      Horizon = 6
    )
  
  
  feature_importance <- bind_rows(
    
    importance_1m,
    importance_3m,
    importance_6m
    
  )
  
  
  write_csv(
    
    feature_importance,
    
    file.path(
      OUTPUT_DIR,
      "21_lightgbm_feature_importance.csv"
    )
    
  )
  
  
  top_features <- feature_importance %>%
    
    group_by(
      Horizon
    ) %>%
    
    slice_max(
      
      order_by =
        Gain,
      
      n = 15,
      
      with_ties =
        FALSE
      
    ) %>%
    
    ungroup()
  
  
  importance_plot <- ggplot(
    
    top_features,
    
    aes(
      
      x =
        Gain,
      
      y =
        reorder(
          Feature,
          Gain
        )
      
    )
    
  ) +
    
    geom_col() +
    
    facet_wrap(
      
      ~ Horizon,
      
      scales =
        "free_y"
      
    ) +
    
    labs(
      
      title =
        "Top LightGBM Feature Importance",
      
      subtitle =
        "Importance based on model gain",
      
      x =
        "Gain",
      
      y =
        "Feature"
      
    ) +
    
    theme_minimal()
  
  
  print(
    importance_plot
  )
  
  
  ggsave(
    
    file.path(
      OUTPUT_DIR,
      "22_lightgbm_feature_importance.png"
    ),
    
    importance_plot,
    
    width = 11,
    height = 8,
    dpi = 300
    
  )
  
}



# ============================================================
# PART 16
# FINAL MODEL REFIT FOR FUTURE FORECASTING
# ============================================================

# Evaluation is now complete.
#
# For genuine future prediction we can now use
# all observed information available through June 2026.


if(
  best_model_name !=
  "LightGBM"
){
  
  stop(
    paste(
      "Current continuation expects LightGBM as best model.",
      "Current best model is:",
      best_model_name
    )
  )
  
}



# ============================================================
# GET TUNED LIGHTGBM ITERATIONS
# ============================================================

get_lgb_rounds <- function(h){
  
  if(h == 1){
    
    return(
      results_1m$tuning$LightGBM
    )
    
  }
  
  
  if(h == 3){
    
    return(
      results_3m$tuning$LightGBM
    )
    
  }
  
  
  if(h == 6){
    
    return(
      results_6m$tuning$LightGBM
    )
    
  }
  
  
  stop(
    "Invalid horizon."
  )
  
}



# ============================================================
# FINAL FUTURE LIGHTGBM FUNCTION
# ============================================================

fit_future_lightgbm <- function(
    h,
    tuned_rounds
){
  
  
  cat(
    "\n========================================\n"
  )
  
  cat(
    "FINAL FUTURE MODEL:",
    h,
    "MONTH HORIZON\n"
  )
  
  cat(
    "========================================\n"
  )
  
  
  target_column <- paste0(
    "target_",
    h,
    "m"
  )
  
  
  target_date_column <- paste0(
    "target_date_",
    h,
    "m"
  )
  
  
  # ==========================================================
  # ALL AVAILABLE LABELLED DATA
  # ==========================================================
  
  final_training <- division_features %>%
    
    mutate(
      
      target =
        .data[[target_column]],
      
      target_date =
        .data[[target_date_column]]
      
    ) %>%
    
    filter(
      
      !is.na(target),
      
      is.finite(target),
      
      target > 0,
      
      target_date <=
        data_end_month,
      
      !is.na(
        current_price
      ),
      
      !is.na(
        lag_12
      )
      
    )
  
  
  
  # ==========================================================
  # FORECAST ORIGIN = LAST OBSERVED MONTH
  # ==========================================================
  
  future_origin <- division_features %>%
    
    filter(
      
      month ==
        data_end_month,
      
      !is.na(
        current_price
      ),
      
      !is.na(
        lag_12
      )
      
    )
  
  
  cat(
    "Training observations:",
    nrow(
      final_training
    ),
    "\n"
  )
  
  
  cat(
    "Forecast origin rows:",
    nrow(
      future_origin
    ),
    "\n"
  )
  
  
  
  # ==========================================================
  # FIT PREPROCESSOR
  # ==========================================================
  
  final_numeric_medians <- fit_numeric_medians(
    final_training
  )
  
  
  x_train_final <- encode_features_safe(
    
    final_training,
    
    final_numeric_medians
    
  )
  
  
  x_future <- encode_features_safe(
    
    future_origin,
    
    final_numeric_medians
    
  )
  
  
  
  # ==========================================================
  # REMOVE ZERO-VARIANCE COLUMNS
  # ==========================================================
  
  useful_columns_final <- find_useful_columns(
    x_train_final
  )
  
  
  x_train_final <- x_train_final[
    
    ,
    
    useful_columns_final,
    
    drop = FALSE
    
  ]
  
  
  x_future <- x_future[
    
    ,
    
    useful_columns_final,
    
    drop = FALSE
    
  ]
  
  
  y_train_final <- as.numeric(
    final_training$target
  )
  
  
  validate_matrix(
    
    x_train_final,
    
    y_train_final,
    
    paste0(
      "FINAL ",
      h,
      "M TRAIN"
    )
    
  )
  
  
  if(nrow(x_future) == 0){
    
    stop(
      "Future feature matrix has zero rows."
    )
    
  }
  
  
  if(
    any(
      !is.finite(
        x_future
      )
    )
  ){
    
    stop(
      "Future matrix contains invalid values."
    )
    
  }
  
  
  
  # ==========================================================
  # TRAIN FINAL LIGHTGBM
  # ==========================================================
  
  final_dataset <- lightgbm::lgb.Dataset(
    
    data =
      x_train_final,
    
    label =
      y_train_final,
    
    free_raw_data =
      FALSE
    
  )
  
  
  lightgbm::lgb.Dataset.construct(
    final_dataset
  )
  
  
  tuned_rounds <- as.integer(
    tuned_rounds
  )
  
  
  if(
    !is.finite(
      tuned_rounds
    ) ||
    tuned_rounds < 1
  ){
    
    tuned_rounds <- 500L
    
  }
  
  
  final_model <- lightgbm::lgb.train(
    
    params =
      LGB_PARAMS,
    
    data =
      final_dataset,
    
    nrounds =
      tuned_rounds,
    
    verbose =
      -1
    
  )
  
  
  
  # ==========================================================
  # FUTURE PREDICTION
  # ==========================================================
  
  future_prediction <- predict(
    
    final_model,
    
    x_future
    
  )
  
  
  
  # ==========================================================
  # CREATE OUTPUT
  # ==========================================================
  
  output <- future_origin %>%
    
    transmute(
      
      Forecast_Origin =
        month,
      
      Forecast_Month =
        month %m+%
        months(h),
      
      Horizon_Months =
        h,
      
      Division =
        admin1,
      
      Commodity =
        commodity,
      
      Unit =
        unit,
      
      Current_Price =
        current_price,
      
      Current_Price_Observed =
        
        if(
          "observed_price" %in%
          names(future_origin)
        ){
          
          observed_price
          
        } else {
          
          TRUE
          
        },
      
      Predicted_Price =
        as.numeric(
          future_prediction
        ),
      
      Price_Change_BDT =
        
        Predicted_Price -
        Current_Price,
      
      Price_Change_Percent =
        
        if_else(
          
          Current_Price > 0,
          
          100 *
            (
              Predicted_Price -
                Current_Price
            ) /
            Current_Price,
          
          NA_real_
          
        ),
      
      Forecast_Direction =
        
        case_when(
          
          Price_Change_Percent > 1 ~
            "Increase",
          
          Price_Change_Percent < -1 ~
            "Decrease",
          
          TRUE ~
            "Stable"
          
        ),
      
      Model =
        "LightGBM"
      
    )
  
  
  return(
    
    list(
      
      model =
        final_model,
      
      forecasts =
        output,
      
      useful_columns =
        useful_columns_final,
      
      numeric_medians =
        final_numeric_medians
      
    )
    
  )
  
}



# ============================================================
# PART 17
# GENERATE 1, 3, 6 MONTH FUTURE FORECASTS
# ============================================================


future_fit_1m <- fit_future_lightgbm(
  
  1,
  
  get_lgb_rounds(1)
  
)


future_fit_3m <- fit_future_lightgbm(
  
  3,
  
  get_lgb_rounds(3)
  
)


future_fit_6m <- fit_future_lightgbm(
  
  6,
  
  get_lgb_rounds(6)
  
)



# ============================================================
# COMBINE FINAL FORECASTS
# ============================================================

future_forecasts <- bind_rows(
  
  future_fit_1m$forecasts,
  
  future_fit_3m$forecasts,
  
  future_fit_6m$forecasts
  
) %>%
  
  arrange(
    Commodity,
    Division,
    Horizon_Months
  )


View(
  future_forecasts
)


cat(
  "\nNumber of final forecasts:",
  nrow(
    future_forecasts
  ),
  "\n"
)


cat(
  "Forecast months:\n"
)


print(
  unique(
    future_forecasts$Forecast_Month
  )
)


write_csv(
  
  future_forecasts,
  
  file.path(
    OUTPUT_DIR,
    "23_final_future_forecasts.csv"
  )
  
)



# ============================================================
# 17.2 DIVISION × COMMODITY FORECAST TABLE
# ============================================================

division_forecast_table <- future_forecasts %>%
  
  select(
    
    Division,
    Commodity,
    Unit,
    Current_Price,
    Horizon_Months,
    Forecast_Month,
    Predicted_Price,
    Price_Change_Percent
    
  ) %>%
  
  pivot_wider(
    
    names_from =
      Horizon_Months,
    
    values_from =
      c(
        Forecast_Month,
        Predicted_Price,
        Price_Change_Percent
      ),
    
    names_glue =
      "{.value}_{Horizon_Months}M"
    
  ) %>%
  
  arrange(
    Commodity,
    Division
  )


View(
  division_forecast_table
)


write_csv(
  
  division_forecast_table,
  
  file.path(
    OUTPUT_DIR,
    "24_division_commodity_forecast_table.csv"
  )
  
)



# ============================================================
# PART 18
# FUTURE FORECAST GRAPHS
# ============================================================


# ============================================================
# 18.1 HISTORICAL + FUTURE FORECAST
# ============================================================

for(current_commodity in
    unique(
      future_forecasts$Commodity
    )){
  
  
  historical_data <- division_features %>%
    
    filter(
      
      commodity ==
        current_commodity,
      
      month >=
        data_end_month %m-%
        months(11),
      
      month <=
        data_end_month
      
    )
  
  
  forecast_data <- future_forecasts %>%
    
    filter(
      
      Commodity ==
        current_commodity
      
    )
  
  
  p <- ggplot() +
    
    geom_line(
      
      data =
        historical_data,
      
      aes(
        
        x =
          month,
        
        y =
          price,
        
        group =
          admin1
        
      ),
      
      linewidth =
        0.8
      
    ) +
    
    geom_point(
      
      data =
        forecast_data,
      
      aes(
        
        x =
          Forecast_Month,
        
        y =
          Predicted_Price
        
      ),
      
      size =
        2.5
      
    ) +
    
    geom_line(
      
      data =
        forecast_data,
      
      aes(
        
        x =
          Forecast_Month,
        
        y =
          Predicted_Price
        
      ),
      
      linetype =
        "dashed"
      
    ) +
    
    facet_wrap(
      
      ~ Division,
      
      scales =
        "free_y",
      
      ncol =
        2
      
    ) +
    
    labs(
      
      title =
        paste(
          current_commodity,
          "Future Price Forecast"
        ),
      
      subtitle =
        "LightGBM 1-, 3-, and 6-Month Direct Forecasts",
      
      x =
        "Month",
      
      y =
        "Price (BDT)"
      
    ) +
    
    theme_minimal()
  
  
  print(
    p
  )
  
  
  safe_name <- gsub(
    
    "[^A-Za-z0-9]+",
    
    "_",
    
    current_commodity
    
  )
  
  
  ggsave(
    
    file.path(
      
      OUTPUT_DIR,
      
      paste0(
        "25_future_forecast_",
        safe_name,
        ".png"
      )
      
    ),
    
    p,
    
    width =
      11,
    
    height =
      9,
    
    dpi =
      300
    
  )
  
}



# ============================================================
# 18.2 DIVISION COMPARISON GRAPH
# ============================================================

future_division_plot <- ggplot(
  
  future_forecasts,
  
  aes(
    
    x =
      Division,
    
    y =
      Predicted_Price,
    
    fill =
      factor(
        Horizon_Months
      )
    
  )
  
) +
  
  geom_col(
    
    position =
      position_dodge(
        width = 0.8
      )
    
  ) +
  
  facet_wrap(
    
    ~ Commodity,
    
    scales =
      "free_y"
    
  ) +
  
  labs(
    
    title =
      "Division-Wise Future Food Price Forecast",
    
    subtitle =
      "Top Four Commodities",
    
    x =
      "Division",
    
    y =
      "Predicted Price (BDT)",
    
    fill =
      "Forecast Horizon (Months)"
    
  ) +
  
  theme_minimal() +
  
  theme(
    
    axis.text.x =
      element_text(
        
        angle =
          45,
        
        hjust =
          1
        
      )
    
  )


print(
  future_division_plot
)


ggsave(
  
  file.path(
    OUTPUT_DIR,
    "26_division_future_forecast_comparison.png"
  ),
  
  future_division_plot,
  
  width =
    13,
  
  height =
    8,
  
  dpi =
    300
  
)



# ============================================================
# PART 19
# MARKET-TO-MARKET PRICE CHANGE DATA
# ============================================================

transmission_required <- c(
  "market_monthly",
  "market_graph_edges",
  "market_reference_graph"
)


missing_transmission_objects <-
  transmission_required[
    
    !sapply(
      transmission_required,
      exists
    )
    
  ]


if(
  length(
    missing_transmission_objects
  ) > 0
){
  
  stop(
    
    paste(
      
      "Missing transmission objects:",
      
      paste(
        missing_transmission_objects,
        collapse = ", "
      )
      
    )
    
  )
  
}



# ============================================================
# REBUILD COMPLETE MONTHLY MARKET PANEL
#
# Important:
# This prevents a missing month being incorrectly treated
# as a one-month lag.
# ============================================================

market_transmission_panel <- market_monthly %>%
  
  select(
    
    month,
    market_id,
    market,
    admin1,
    commodity,
    commodity_id,
    unit,
    price
    
  ) %>%
  
  group_by(
    market_id,
    commodity_id
  ) %>%
  
  complete(
    
    month =
      seq.Date(
        
        min(month),
        
        max(month),
        
        by =
          "month"
        
      )
    
  ) %>%
  
  fill(
    
    market,
    admin1,
    commodity,
    unit,
    
    .direction =
      "downup"
    
  ) %>%
  
  arrange(
    month,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    previous_price =
      lag(
        price,
        1
      ),
    
    monthly_change_pct =
      
      if_else(
        
        !is.na(price) &
          !is.na(previous_price) &
          previous_price > 0,
        
        100 *
          (
            price -
              previous_price
          ) /
          previous_price,
        
        NA_real_
        
      )
    
  ) %>%
  
  ungroup()



# ============================================================
# SAVE ACTUAL MONTHLY MARKET PRICE CHANGE
# ============================================================

market_price_change_table <- market_transmission_panel %>%
  
  filter(
    !is.na(
      monthly_change_pct
    )
  ) %>%
  
  select(
    
    month,
    commodity,
    market_id,
    market,
    admin1,
    price,
    previous_price,
    monthly_change_pct
    
  )


write_csv(
  
  market_price_change_table,
  
  file.path(
    OUTPUT_DIR,
    "27_market_monthly_price_changes.csv"
  )
  
)



# ============================================================
# PART 20
# BUILD MARKET-TO-MARKET TRANSMISSION PAIRS
# ============================================================

build_transmission_pairs <- function(h){
  
  
  # ==========================================================
  # SOURCE MARKET CHANGE AT MONTH t
  # ==========================================================
  
  source_data <- market_transmission_panel %>%
    
    select(
      
      source_market_id =
        market_id,
      
      month,
      
      commodity,
      
      commodity_id,
      
      source_change_pct =
        monthly_change_pct
      
    )
  
  
  
  # ==========================================================
  # DESTINATION MARKET CHANGE AT t + h
  #
  # Shift destination month backward by h
  # so it joins source month t.
  # ==========================================================
  
  destination_data <- market_transmission_panel %>%
    
    transmute(
      
      destination_market_id =
        market_id,
      
      commodity_id,
      
      month =
        month %m-%
        months(h),
      
      destination_future_change_pct =
        monthly_change_pct
      
    )
  
  
  
  # ==========================================================
  # JOIN WITH SPATIAL GRAPH
  # ==========================================================
  
  pairs <- market_graph_edges %>%
    
    select(
      
      source_market_id,
      source_market,
      source_division,
      source_latitude,
      source_longitude,
      
      destination_market_id,
      destination_market,
      destination_division,
      destination_latitude,
      destination_longitude,
      
      distance_km
      
    ) %>%
    
    inner_join(
      
      source_data,
      
      by =
        "source_market_id"
      
    ) %>%
    
    inner_join(
      
      destination_data,
      
      by = c(
        
        "destination_market_id",
        "commodity_id",
        "month"
        
      )
      
    ) %>%
    
    filter(
      
      is.finite(
        source_change_pct
      ),
      
      is.finite(
        destination_future_change_pct
      )
      
    ) %>%
    
    mutate(
      
      Horizon_Months =
        h
      
    )
  
  
  return(
    pairs
  )
  
}



# ============================================================
# CREATE 1, 3, 6 MONTH TRANSMISSION PAIRS
# ============================================================

transmission_pairs_1m <-
  build_transmission_pairs(1)


transmission_pairs_3m <-
  build_transmission_pairs(3)


transmission_pairs_6m <-
  build_transmission_pairs(6)


transmission_pairs_all <- bind_rows(
  
  transmission_pairs_1m,
  transmission_pairs_3m,
  transmission_pairs_6m
  
)


write_csv(
  
  transmission_pairs_all,
  
  file.path(
    OUTPUT_DIR,
    "28_market_transmission_pair_observations.csv"
  )
  
)



# ============================================================
# PART 21
# ESTIMATE MARKET-TO-MARKET TRANSMISSION
# ============================================================

estimate_transmission <- function(data){
  
  
  data <- data %>%
    
    filter(
      
      is.finite(
        source_change_pct
      ),
      
      is.finite(
        destination_future_change_pct
      )
      
    )
  
  
  N <- nrow(data)
  
  
  if(N < 24){
    
    return(
      
      tibble(
        
        N =
          N,
        
        Beta =
          NA_real_,
        
        Pearson_Correlation =
          NA_real_,
        
        Spearman_Rho =
          NA_real_,
        
        P_Value =
          NA_real_,
        
        R_Squared =
          NA_real_
        
      )
      
    )
    
  }
  
  
  if(
    
    sd(
      data$source_change_pct,
      na.rm = TRUE
    ) == 0
    
    ||
    
    sd(
      data$destination_future_change_pct,
      na.rm = TRUE
    ) == 0
    
  ){
    
    return(
      
      tibble(
        
        N =
          N,
        
        Beta =
          NA_real_,
        
        Pearson_Correlation =
          NA_real_,
        
        Spearman_Rho =
          NA_real_,
        
        P_Value =
          NA_real_,
        
        R_Squared =
          NA_real_
        
      )
      
    )
    
  }
  
  
  model <- lm(
    
    destination_future_change_pct ~
      source_change_pct,
    
    data =
      data
    
  )
  
  
  model_summary <- summary(
    model
  )
  
  
  coefficient_table <-
    model_summary$coefficients
  
  
  tibble(
    
    N =
      N,
    
    Beta =
      
      coefficient_table[
        "source_change_pct",
        "Estimate"
      ],
    
    Pearson_Correlation =
      
      cor(
        
        data$source_change_pct,
        
        data$destination_future_change_pct,
        
        method =
          "pearson",
        
        use =
          "complete.obs"
        
      ),
    
    Spearman_Rho =
      
      cor(
        
        data$source_change_pct,
        
        data$destination_future_change_pct,
        
        method =
          "spearman",
        
        use =
          "complete.obs"
        
      ),
    
    P_Value =
      
      coefficient_table[
        "source_change_pct",
        "Pr(>|t|)"
      ],
    
    R_Squared =
      model_summary$r.squared
    
  )
  
}



# ============================================================
# MARKET-PAIR SUMMARY
# ============================================================

transmission_summary <- transmission_pairs_all %>%
  
  group_by(
    
    Horizon_Months,
    
    commodity,
    
    source_market_id,
    source_market,
    source_division,
    
    destination_market_id,
    destination_market,
    destination_division,
    
    distance_km,
    
    source_latitude,
    source_longitude,
    
    destination_latitude,
    destination_longitude
    
  ) %>%
  
  group_modify(
    
    ~ estimate_transmission(
      .x
    )
    
  ) %>%
  
  ungroup() %>%
  
  group_by(
    Horizon_Months,
    commodity
  ) %>%
  
  mutate(
    
    P_Adjusted_BH =
      p.adjust(
        
        P_Value,
        
        method =
          "BH"
        
      )
    
  ) %>%
  
  ungroup() %>%
  
  mutate(
    
    Significant =
      
      if_else(
        
        !is.na(
          P_Adjusted_BH
        ) &
          P_Adjusted_BH < 0.05 &
          N >= 24,
        
        "Yes",
        
        "No"
        
      ),
    
    
    Transmission_Direction =
      
      case_when(
        
        Beta > 0 ~
          "Same-direction",
        
        Beta < 0 ~
          "Opposite-direction",
        
        TRUE ~
          "Undefined"
        
      ),
    
    
    Transmission_Strength =
      
      case_when(
        
        abs(Spearman_Rho) >= 0.50 ~
          "Strong",
        
        abs(Spearman_Rho) >= 0.30 ~
          "Moderate",
        
        abs(Spearman_Rho) >= 0.10 ~
          "Weak",
        
        !is.na(Spearman_Rho) ~
          "Very weak",
        
        TRUE ~
          "Unavailable"
        
      ),
    
    
    Absolute_Association =
      abs(
        Spearman_Rho
      )
    
  ) %>%
  
  arrange(
    
    Horizon_Months,
    commodity,
    P_Adjusted_BH,
    desc(
      Absolute_Association
    )
    
  )


View(
  transmission_summary
)


write_csv(
  
  transmission_summary,
  
  file.path(
    OUTPUT_DIR,
    "29_market_to_market_transmission_summary.csv"
  )
  
)



# ============================================================
# 21.2 SIGNIFICANT TRANSMISSION ONLY
# ============================================================

significant_transmission <- transmission_summary %>%
  
  filter(
    
    Significant ==
      "Yes",
    
    N >= 24
    
  ) %>%
  
  arrange(
    
    Horizon_Months,
    commodity,
    P_Adjusted_BH,
    desc(
      Absolute_Association
    )
    
  )


View(
  significant_transmission
)


write_csv(
  
  significant_transmission,
  
  file.path(
    OUTPUT_DIR,
    "30_significant_market_transmission.csv"
  )
  
)



# ============================================================
# 21.3 TOP TRANSMISSION PAIRS
# ============================================================

top_transmission <- significant_transmission %>%
  
  group_by(
    Horizon_Months,
    commodity
  ) %>%
  
  slice_max(
    
    order_by =
      Absolute_Association,
    
    n =
      20,
    
    with_ties =
      FALSE
    
  ) %>%
  
  ungroup()


View(
  top_transmission
)


write_csv(
  
  top_transmission,
  
  file.path(
    OUTPUT_DIR,
    "31_top_market_transmission_pairs.csv"
  )
  
)



# ============================================================
# PART 22
# MARKET-TO-MARKET TRANSMISSION GRAPHS
# ============================================================

for(h in c(1, 3, 6)){
  
  
  edges_for_plot <- significant_transmission %>%
    
    filter(
      Horizon_Months ==
        h
    ) %>%
    
    group_by(
      commodity
    ) %>%
    
    slice_max(
      
      order_by =
        Absolute_Association,
      
      n =
        15,
      
      with_ties =
        FALSE
      
    ) %>%
    
    ungroup()
  
  
  if(
    nrow(
      edges_for_plot
    ) > 0
  ){
    
    
    transmission_map <- ggplot() +
      
      geom_segment(
        
        data =
          edges_for_plot,
        
        aes(
          
          x =
            source_longitude,
          
          y =
            source_latitude,
          
          xend =
            destination_longitude,
          
          yend =
            destination_latitude,
          
          linewidth =
            Absolute_Association,
          
          linetype =
            Transmission_Direction
          
        ),
        
        arrow =
          grid::arrow(
            
            length =
              grid::unit(
                0.12,
                "cm"
              ),
            
            type =
              "closed"
            
          ),
        
        alpha =
          0.7
        
      ) +
      
      geom_point(
        
        data =
          market_reference_graph,
        
        aes(
          
          x =
            longitude,
          
          y =
            latitude
          
        ),
        
        size =
          1.5
        
      ) +
      
      facet_wrap(
        ~ commodity
      ) +
      
      coord_quickmap() +
      
      labs(
        
        title =
          paste0(
            h,
            "-Month Market-to-Market Price Transmission"
          ),
        
        subtitle =
          "Statistically significant nearest-market transmission associations",
        
        x =
          "Longitude",
        
        y =
          "Latitude",
        
        linewidth =
          "|Association|",
        
        linetype =
          "Direction"
        
      ) +
      
      theme_minimal()
    
    
    print(
      transmission_map
    )
    
    
    ggsave(
      
      file.path(
        
        OUTPUT_DIR,
        
        paste0(
          "32_market_transmission_",
          h,
          "month.png"
        )
        
      ),
      
      transmission_map,
      
      width =
        12,
      
      height =
        8,
      
      dpi =
        300
      
    )
    
  } else {
    
    cat(
      
      "\nNo statistically significant edges for",
      h,
      "month horizon.\n"
      
    )
    
  }
  
}

# ============================================================
# PART 22.5
# MARKET-TO-MARKET PRICE CHANGE TABLE
# ============================================================

source_prices <- market_transmission_panel %>%
  
  select(
    source_market_id = market_id,
    commodity_id,
    month,
    Source_Price = price
  )


destination_prices <- market_transmission_panel %>%
  
  select(
    destination_market_id = market_id,
    commodity_id,
    Destination_Month = month,
    Destination_Price = price
  )


market_to_market_price_table <- transmission_pairs_all %>%
  
  mutate(
    Destination_Month =
      month %m+% months(Horizon_Months)
  ) %>%
  
  left_join(
    source_prices,
    by = c(
      "source_market_id",
      "commodity_id",
      "month"
    )
  ) %>%
  
  left_join(
    destination_prices,
    by = c(
      "destination_market_id",
      "commodity_id",
      "Destination_Month"
    )
  ) %>%
  
  mutate(
    
    Price_Change_BDT =
      Destination_Price -
      Source_Price,
    
    Price_Change_Percent =
      if_else(
        Source_Price > 0,
        100 *
          (Destination_Price - Source_Price) /
          Source_Price,
        NA_real_
      ),
    
    Depth_Months =
      Horizon_Months
    
  ) %>%
  
  select(
    
    month,
    Destination_Month,
    
    commodity,
    
    source_market,
    source_division,
    Source_Price,
    
    destination_market,
    destination_division,
    Destination_Price,
    
    Price_Change_BDT,
    Price_Change_Percent,
    
    Depth_Months,
    distance_km
    
  ) %>%
  
  arrange(
    
    commodity,
    source_market,
    destination_market,
    Depth_Months,
    month
    
  )


View(market_to_market_price_table)

# ============================================================
# PART 22.6
# STATISTICAL MARKET-TO-MARKET TRANSMISSION TABLE
# ============================================================

market_transmission_statistical_table <-
  
  transmission_summary %>%
  
  select(
    
    commodity,
    
    source_market,
    source_division,
    
    destination_market,
    destination_division,
    
    Horizon_Months,
    
    distance_km,
    
    N,
    
    Beta,
    
    Pearson_Correlation,
    
    Spearman_Rho,
    
    P_Value,
    
    R_Squared,
    
    P_Adjusted_BH,
    
    Significant,
    
    Transmission_Direction,
    
    Transmission_Strength
    
  ) %>%
  
  arrange(
    
    commodity,
    Horizon_Months,
    source_market,
    destination_market
    
  )


View(market_transmission_statistical_table)


# ============================================================
# PART 23
# DIVISION-TO-DIVISION TRANSMISSION SUMMARY
# ============================================================

division_transmission_summary <-
  significant_transmission %>%
  
  group_by(
    
    Horizon_Months,
    
    commodity,
    
    source_division,
    
    destination_division
    
  ) %>%
  
  summarise(
    
    Significant_Market_Links =
      n(),
    
    Median_Beta =
      median(
        Beta,
        na.rm = TRUE
      ),
    
    Median_Spearman_Rho =
      median(
        Spearman_Rho,
        na.rm = TRUE
      ),
    
    Median_Distance_km =
      median(
        distance_km,
        na.rm = TRUE
      ),
    
    .groups =
      "drop"
    
  ) %>%
  
  arrange(
    
    Horizon_Months,
    
    commodity,
    
    desc(
      Significant_Market_Links
    )
    
  )


View(
  division_transmission_summary
)


write_csv(
  
  division_transmission_summary,
  
  file.path(
    OUTPUT_DIR,
    "33_division_to_division_transmission.csv"
  )
  
)



# ============================================================
# PART 23.2 DIVISION TRANSMISSION HEATMAP
# ============================================================

if(
  nrow(
    division_transmission_summary
  ) > 0
){
  
  
  division_heatmap <- ggplot(
    
    division_transmission_summary,
    
    aes(
      
      x =
        source_division,
      
      y =
        destination_division,
      
      fill =
        Median_Spearman_Rho
      
    )
    
  ) +
    
    geom_tile() +
    
    geom_text(
      
      aes(
        
        label =
          Significant_Market_Links
        
      ),
      
      size =
        3
      
    ) +
    
    facet_grid(
      
      Horizon_Months ~
        commodity
      
    ) +
    
    labs(
      
      title =
        "Division-to-Division Price Transmission",
      
      subtitle =
        "Cell number = significant market-to-market links",
      
      x =
        "Source Division",
      
      y =
        "Destination Division",
      
      fill =
        "Median\nSpearman Rho"
      
    ) +
    
    theme_minimal() +
    
    theme(
      
      axis.text.x =
        element_text(
          
          angle =
            45,
          
          hjust =
            1
          
        )
      
    )
  
  
  print(
    division_heatmap
  )
  
  
  ggsave(
    
    file.path(
      OUTPUT_DIR,
      "34_division_transmission_heatmap.png"
    ),
    
    division_heatmap,
    
    width =
      14,
    
    height =
      9,
    
    dpi =
      300
    
  )
  
}



# ============================================================
# PART 24
# CREATE ONE EXCEL WORKBOOK WITH MAIN TABLES
# ============================================================

if(
  !requireNamespace(
    "writexl",
    quietly = TRUE
  )
){
  
  install.packages(
    "writexl"
  )
  
}


final_excel_tables <- list(
  
  Model_Ranking =
    model_ranking,
  
  Model_Metrics =
    all_metrics,
  
  Best_Predictions =
    best_predictions,
  
  Error_Horizon =
    error_by_horizon,
  
  Error_Commodity =
    error_by_commodity,
  
  Error_Division =
    error_by_division,
  
  Error_Comm_Div =
    error_by_commodity_division,
  
  Future_Forecasts =
    future_forecasts,
  
  Division_Forecasts =
    division_forecast_table,
  
  Market_Changes =
    market_price_change_table,
  
  Market_to_Market_Price_Change =
    market_to_market_price_table,
  
  Transmission =
    transmission_summary,
  
  Market_Transmission_Statistics =
    market_transmission_statistical_table,
  
  Significant_Links =
    significant_transmission,
  
  Top_Links =
    top_transmission,
  
  Division_Transmission =
    division_transmission_summary
  
)


writexl::write_xlsx(
  
  final_excel_tables,
  
  path =
    file.path(
      
      OUTPUT_DIR,
      
      "FINAL_FOOD_PRICE_RESULTS.xlsx"
      
    )
  
)



# ============================================================
# PART 25
# FINAL CONSOLE SUMMARY
# ============================================================

cat(
  "\n\n====================================================\n"
)

cat(
  "FINAL FOOD PRICE FORECASTING ANALYSIS COMPLETE\n"
)

cat(
  "====================================================\n"
)


cat(
  "\nBEST MODEL:\n",
  best_model_name,
  "\n"
)


cat(
  "\nFORECAST ORIGIN:\n",
  as.character(
    data_end_month
  ),
  "\n"
)


cat(
  "\nFORECAST MONTHS:\n"
)


print(
  future_forecasts %>%
    
    distinct(
      Horizon_Months,
      Forecast_Month
    ) %>%
    
    arrange(
      Horizon_Months
    )
)


cat(
  "\nNUMBER OF FUTURE FORECASTS:",
  nrow(
    future_forecasts
  ),
  "\n"
)


cat(
  "\nNUMBER OF SIGNIFICANT MARKET TRANSMISSION LINKS:",
  nrow(
    significant_transmission
  ),
  "\n"
)


cat(
  "\nNUMBER OF DIVISION-TO-DIVISION TRANSMISSION RELATIONSHIPS:",
  nrow(
    division_transmission_summary
  ),
  "\n"
)


cat(
  "\nRESULT DIRECTORY:\n",
  OUTPUT_DIR,
  "\n"
)


cat(
  "\nMAIN EXCEL FILE:\n",
  file.path(
    OUTPUT_DIR,
    "FINAL_FOOD_PRICE_RESULTS.xlsx"
  ),
  "\n"
)


cat(
  "\n====================================================\n"
)

cat(
  "ANALYSIS FINISHED SUCCESSFULLY\n"
)

cat(
  "====================================================\n"
)

# ============================================================
# GRAPH 1
# PREDICTED PRICE BY DIVISION
# FOR ALL FOUR COMMODITIES
# ============================================================

library(tidyverse)
library(ggplot2)


# ------------------------------------------------------------
# Prepare forecast horizon labels
# ------------------------------------------------------------

forecast_plot_data <- future_forecasts %>%
  
  mutate(
    
    Forecast_Horizon = factor(
      
      Horizon_Months,
      
      levels = c(1, 3, 6),
      
      labels = c(
        "1 Month",
        "3 Months",
        "6 Months"
      )
      
    )
    
  )


# Check commodities
print(
  unique(
    forecast_plot_data$Commodity
  )
)


# ============================================================
# CREATE ONE GRAPH FOR EACH COMMODITY
# ============================================================

for(current_commodity in
    unique(forecast_plot_data$Commodity)){
  
  
  commodity_data <- forecast_plot_data %>%
    
    filter(
      Commodity == current_commodity
    )
  
  
  p <- ggplot(
    
    commodity_data,
    
    aes(
      
      x = Forecast_Horizon,
      
      y = Predicted_Price,
      
      group = Division,
      
      color = Division
      
    )
    
  ) +
    
    geom_line(
      linewidth = 0.9
    ) +
    
    geom_point(
      size = 2.6
    ) +
    
    labs(
      
      title = paste0(
        current_commodity,
        " Predicted Price by Division"
      ),
      
      x = "Forecast Horizon",
      
      y = "Predicted Price",
      
      color = "Division"
      
    ) +
    
    theme_minimal(
      base_size = 12
    ) +
    
    theme(
      
      plot.title = element_text(
        face = "bold",
        hjust = 0.5
      ),
      
      legend.position = "right",
      
      panel.grid.minor = element_blank()
      
    )
  
  
  print(p)
  
  
  # Safe file name
  
  safe_name <- gsub(
    
    "[^A-Za-z0-9]+",
    
    "_",
    
    current_commodity
    
  )
  
  
  ggsave(
    
    filename = file.path(
      
      OUTPUT_DIR,
      
      paste0(
        "Predicted_Price_By_Division_",
        safe_name,
        ".png"
      )
      
    ),
    
    plot = p,
    
    width = 9,
    
    height = 5.5,
    
    dpi = 300
    
  )
  
}


