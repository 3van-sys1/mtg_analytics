library(tidyverse)

# ==========================================
# 1. SETUP FILENAMES AND CONFIGURATION
# ==========================================

# Change this file name each week
new_export_filename <- "sold_cards_11_26_2026.csv"

# Dynamically extract the date from the filename
date_col_name <- new_export_filename %>%
  str_remove("sold_cards_") %>%
  str_remove(".csv")


# Load master file and new weekly export
sold_master <- read_csv(
  "sold_cards_master.csv",
  show_col_types = FALSE
)
new_export <- read_csv(
  new_export_filename,
  skip = 1,
  show_col_types = FALSE
)
#fix names of master temporarily

fixed_master <- sold_master |> 
  rename(
    `Date Bought` = date_sold,
    `Price Bought` = price_sold
  )
# ==========================================
# 2. DEFINE CARD IDENTITY
# ==========================================

# These columns together identify ONE sold transaction
key_columns <- c(
  "Card Name",
  "Set Code",
  "Card Number",
  "Printing",
  "Date Bought"
)


# ==========================================
# 3. CHECK FOR NEW SOLD CARDS
# ==========================================

new_cards <- new_export %>%
  anti_join(
    fixed_master,
    by = key_columns
  )

cat("==========================================\n")
cat("NEW SOLD CARD CHECK\n")
cat("==========================================\n")

cat("New sold card records:", nrow(new_cards), "\n")


# Show the new cards
if (nrow(new_cards) > 0) {
  
  cat("\nNEW CARDS FOUND:\n\n")
  
  print(
    new_cards %>%
      select(
        `Card Name`,
        `Set Code`,
        `Card Number`,
        Printing,
        `Date Bought`,
        `Price Bought`,
        Quantity,
        MARKET
      )
  )
  
} else {
  
  cat("No new sold cards found.\n")
}


# ==========================================
# 4. CREATE CLEAN WEEKLY PRICE LOOKUP
# ==========================================

# One price per unique card printing
weekly_prices <- new_export %>%
  group_by(
    `Card Name`,
    `Set Code`,
    `Card Number`,
    Printing
  ) %>%
  summarise(
    NEW_PRICE = first(MARKET),
    .groups = "drop"
  )

# ==========================================
# 5. UPDATE EXISTING MASTER WITH NEW PRICE
# ==========================================

final_combined_sold <- fixed_master %>%
  left_join(
    weekly_prices,
    by = c(
      "Card Name",
      "Set Code",
      "Card Number",
      "Printing"
    )
  ) %>%
  rename(
    !!date_col_name := NEW_PRICE
  )

# ==========================================
# 6. ADD NEW SOLD CARDS
# ==========================================

if (nrow(new_cards) > 0) {
  
  # New cards need the new weekly price column
  new_cards_clean <- new_cards %>%
    left_join(
      weekly_prices,
      by = c(
        "Card Name",
        "Set Code",
        "Card Number",
        "Printing"
      )
    ) %>%
    rename(
      !!date_col_name := NEW_PRICE
    )
  
  
  # Make sure new cards have every column
  # that exists in the master
  missing_columns <- setdiff(
    names(final_combined_sold),
    names(new_cards_clean)
  )
  
  for (col in missing_columns) {
    new_cards_clean[[col]] <- NA
  }
  
  
  # Put columns in the same order as the master
  new_cards_clean <- new_cards_clean %>%
    select(all_of(names(final_combined_sold)))
  
  
  # Add new cards to master
  final_combined_sold <- bind_rows(
    final_combined_sold,
    new_cards_clean
  )
}


# ==========================================
# 7. RENAME SALE INFORMATION
# ==========================================

official_sold <- final_combined_sold %>%
  rename(
    date_sold = `Date Bought`,
     price_sold = `Price Bought`
  )


# ==========================================
# 8. VERIFY DATA INTEGRITY
# ==========================================

cat("\n==========================================\n")
cat("DATA CHECK\n")
cat("==========================================\n")

cat(
  "Sold master rows before:",
  nrow(sold_master),
  "\n"
)

cat(
  "Sold master rows after:",
  nrow(official_sold),
  "\n"
)

cat(
  "Rows added:",
  nrow(official_sold) - nrow(sold_master),
  "\n"
)


# Total quantity
total_cards <- official_sold %>%
  summarise(
    total = sum(Quantity, na.rm = TRUE)
  )

cat(
  "Total quantity of sold cards:",
  total_cards$total,
  "\n"
)


# ==========================================
# 9. VIEW BEFORE SAVING
# ==========================================

View(official_sold)


# ==========================================
# 10. SAVE MASTER
# ==========================================

write_csv(
  official_sold,
  "sold_cards_master.csv"
)


# Reload to confirm save
sold_master <- read_csv(
  "sold_cards_master.csv",
  show_col_types = FALSE
)

cat("\nMaster successfully saved and reloaded.\n")

View(sold_master)
