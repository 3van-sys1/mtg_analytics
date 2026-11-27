library(tidyverse)
mtg_data <- read.csv("Whole_Collection_Master.csv") # make sure this is up to date before using 
View(mtg_data) #check to make sure it looks right
options(scipen = 999)
# ==========================================
current_week <- "X11_26_2026"
previous_week <- "X11_18_2026"
# ==========================================
# Future proofing: Change these dates each week, the rest of the script adapts automatically!
current_date <- mdy(str_remove(current_week, "^X"))

wanted_data <- mtg_data %>% 
  select(-Folder.Name, -Set.Code, -Card.Number, -Condition, -Language, -LOW, -MID, -MARKET) #only want certain columns


net_change_data <- wanted_data %>% 
  mutate(Net_Change = !!sym(current_week) - Price.Bought)


percent_change <- net_change_data %>% 
  mutate(
    Percent_Change = round(Net_Change / Price.Bought * 100))


High_and_low <- percent_change %>% 
  mutate(
    # --- 1. Prices ---
    High_Price = do.call(pmax, c(pick(starts_with("X")), na.rm = TRUE)), 
    Low_Price  = do.call(pmin, c(pick(starts_with("X")), na.rm = TRUE)),
    
    # --- 2. Days Since High ---
    time_since_high = {
      price_data <- pick(starts_with("X"))
      high_idx   <- max.col(price_data, ties.method = "first")
      high_names <- names(price_data)[high_idx]
      high_dates <- mdy(str_remove(high_names, "^X"))
      
      as.numeric(current_date - high_dates)
    },
    
    # --- 3. Days Since Low ---
    time_since_low = {
      price_data <- pick(starts_with("X"))
      low_idx    <- max.col(-price_data, ties.method = "first")
      low_names  <- names(price_data)[low_idx]
      low_dates  <- mdy(str_remove(low_names, "^X"))
      
      as.numeric(current_date - low_dates)
    }
  )

parse_date <- function(x) mdy(str_remove(x, "^X")) # helper function to parse date from column names

price_stability_data <- High_and_low %>% 
  mutate(
    stability_time = {
      price_data <- pick(starts_with("X"))
      col_dates  <- parse_date(names(price_data))
      
      apply(price_data, 1, function(row_prices) {
        valid_indices <- which(!is.na(row_prices))
        if (length(valid_indices) == 0) return(0)
        
        row_prices_clean <- row_prices[valid_indices]
        col_dates_clean  <- col_dates[valid_indices]
        
        # Get latest price and 5% window bounds
        latest_price <- tail(row_prices_clean, 1)
        lower_bound  <- latest_price * 0.95
        upper_bound  <- latest_price * 1.05
        
        # Check which prices fall within 5%
        in_range <- row_prices_clean >= lower_bound & row_prices_clean <= upper_bound
        
        # Cumulative product on reversed logical vector (TRUE -> 1, FALSE -> 0)
        valid_streak <- cumprod(rev(in_range))
        
        # MAX gives us how far back the continuous streak reaches
        streak_len <- max(which(valid_streak == 1))
        
        earliest_date_idx <- length(in_range) - streak_len + 1
        
        as.numeric(current_date - col_dates_clean[earliest_date_idx])
      })
    }
  )

average_data <- price_stability_data |> 
  mutate(
    Average_Price = {
      price_data <- pick(starts_with("X"))
      col_dates  <- parse_date(names(price_data))
      
      # 1. Calculate time gaps (in days) between consecutive columns
      # The last column's weight is the days between it and current_date (or 1 day minimum)
      date_diffs <- c(diff(col_dates), as.numeric(current_date - tail(col_dates, 1)))
      # Prevent 0-day gaps if two columns share the same date
      date_diffs <- ifelse(date_diffs == 0, 1, date_diffs)
      
      # 2. Row-by-row time-weighted average
      apply(price_data, 1, function(row_prices) {
        valid_idx <- !is.na(row_prices)
        if (!any(valid_idx)) return(NA_real_)
        
        prices  <- row_prices[valid_idx]
        weights <- date_diffs[valid_idx]
        
        # Weighted mean: sum(price * days) / total_days
        round(sum(prices * weights) / sum(weights), 2)
      })
    },
    
    # Percentage difference from time-weighted average
    Pct_From_Average = round(((!!sym(current_week) - Average_Price) / Average_Price) * 100, 2)
  )


percent_ath <- average_data |> 
  mutate(
    Pct_Below_High = round(((!!sym(current_week) - High_Price) / High_Price) * 100, 2)
  )


short_averages <- percent_ath |> 
  mutate(
    seven_day_change = !!sym(current_week) - !!sym(previous_week), 
    seven_day_pct = round(seven_day_change / !!sym(previous_week) * 100)
    )

trend_rate <- short_averages |> 
  mutate(
    Trend_Rate = {
    price_data <- pick(starts_with("X"))
    col_dates  <- parse_date(names(price_data))
    apply(price_data, 1, function(row_prices) {
    valid_indices <- which(!is.na(row_prices) & row_prices > 0)
    prices <- row_prices[valid_indices]
    dates <- col_dates[valid_indices]
    if (length(prices) < 2) {
      return(NA)}
    days <- dates - min(dates)
    model <- lm(log(prices) ~ days)
    round((exp(coef(model)["days"] * 7) -1) *100, 2)
      })
    })

trend_R2 <- trend_rate |> 
  mutate(
    Trend_R2 = {
    price_data <- pick(starts_with("X"))
    col_dates  <- parse_date(names(price_data))
    apply(price_data, 1, function(row_prices) {
    valid_indices <- which(!is.na(row_prices) & row_prices > 0)
    prices <- row_prices[valid_indices]
    dates <- col_dates[valid_indices]
    if (length(prices) < 3) {
        return(NA)}
    days <- dates - min(dates)
    model <- lm(log(prices) ~ days)
    round(summary(model)$r.squared, 2)
    })
    }
  )

#add the new date every week to this code chunk
final_product <- trend_R2 |> 
  select(Card.Name, Set.Name, Listed, Printing, card_id, Quantity, Date.Bought, Price.Bought, X5_17_2026, X5_19_2026, X5_28_2026, X6_24_2026, X6_30_2026, X7_16_2026, X7_22_2026, X7_29_2026, X8_5_2026, X8_12_2026, X8_19_2026, X8_26_2026, X9_2_2026, X9_9_2026, X9_16_2026, X9_24_2026, X10_1_2026, X10_8_2026, X10_29_2026, X11_12_2026, X11_18_2026, X11_26_2026, Net_Change, Percent_Change, seven_day_change, seven_day_pct, Low_Price, time_since_low, High_Price, time_since_high, Pct_Below_High, Average_Price, Pct_From_Average, stability_time, Trend_Rate, Trend_R2)

Over_four_positive_average <- final_product |> 
  filter(!!sym(current_week) >= 4) |> 
  select(Card.Name, Listed, X11_26_2026, Net_Change, Percent_Change, seven_day_change, seven_day_pct, Low_Price, time_since_low, High_Price, time_since_high, Pct_Below_High, Average_Price, Pct_From_Average, stability_time, Trend_Rate, Trend_R2) |> 
  filter(Pct_From_Average >0)

View(Over_four_positive_average)
#save the analytics
write_csv(final_product, "mtg_analytics.csv")

View(final_product)

#ebay
specific_columns <- final_product |>
  filter(Listed != 0) |> 
  select(Card.Name, X11_26_2026)
View(specific_columns)

