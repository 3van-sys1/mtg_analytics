library(tidyverse)

# ============================================================
# 1. SETUP
# ============================================================

# ==========================================
# Future proofing: Change this date each week, the rest of the script adapts automatically!


# Change this each week
new_export_filename <- "Whole_Collection_11_26_2026.csv"

# Extract date from filename
date_col_name <- new_export_filename %>%
  str_remove("Whole_Collection_") %>%
  str_remove("\\.csv$")

# ============================================================
# 2. LOAD FILES
# ============================================================

master <- read_csv(
  "Whole_Collection_Master.csv",
  show_col_types = FALSE
)

new_export <- read_csv(
  new_export_filename,
  skip = 1,
  show_col_types = FALSE
)

# ============================================================
# 3. STANDARDIZE DATA TYPES
# ============================================================

master <- master %>%
  mutate(
    `Date Bought` = as.character(`Date Bought`)
  )

new_export <- new_export %>%
  mutate(
    `Date Bought` = as.character(`Date Bought`)
  )

# Make sure Listed exists in master
if (!"Listed" %in% names(master)) {
  master <- master %>%
    mutate(Listed = 0)
}

# Make sure Listed is numeric
master <- master %>%
  mutate(Listed = as.numeric(Listed))

# ============================================================
# 4. DEFINE WHAT MAKES A UNIQUE CARD RECORD
# ============================================================

card_keys <- c(
  "Card Name",
  "Set Code",
  "Card Number",
  "Printing",
  "Date Bought"
)

# ============================================================
# 5. CREATE WEEKLY LOOKUP
# ============================================================

weekly_prices <- new_export %>%
  group_by(across(all_of(card_keys))) %>%
  summarise(
    NEW_PRICE = first(MARKET),
    Quantity_New = first(Quantity),
    Listed_New = first(`Trade Quantity`),
    .groups = "drop"
  )

# ============================================================
# 6. FIND NEW CARDS / ACQUISITIONS
# ============================================================

new_cards <- weekly_prices %>%
  anti_join(
    master,
    by = card_keys
  )

cat("\n====================================\n")
cat("NEW ACQUISITIONS\n")
cat("====================================\n")
cat("New acquisition records:", nrow(new_cards), "\n")
# Show the new cards
if (nrow(new_cards) > 0) {
  cat("\nNew cards found:\n")
  
  print(
    new_cards %>%
      select(
        `Card Name`,
        `Set Code`,
        `Card Number`,
        Printing,
        `Date Bought`,
        Quantity_New
      )
  )
} else {
  cat("No new cards found.\n")
}

# ============================================================
# 7. DETECT NEWLY LISTED CARDS
# ============================================================

# Get previous Listed amount from master
previous_listed <- master %>%
  select(
    all_of(card_keys),
    Listed_Old = Listed
  )

# Compare against this week's export
newly_listed <- weekly_prices %>%
  left_join(
    previous_listed,
    by = card_keys
  ) %>%
  mutate(
    Listed_Old = replace_na(Listed_Old, 0),
    New_Listings = Listed_New - Listed_Old
  ) %>%
  filter(New_Listings > 0)

cat("\n====================================\n")
cat("NEWLY LISTED CARDS\n")
cat("====================================\n")
cat("Cards with new listings:", nrow(newly_listed), "\n")

if (nrow(newly_listed) > 0) {
  
  print(
    newly_listed %>%
      select(
        `Card Name`,
        `Set Code`,
        `Card Number`,
        Printing,
        Listed_Old,
        Listed_New,
        New_Listings
      )
  )
}

# ============================================================
# 8. UPDATE EXISTING MASTER RECORDS
# ============================================================

updated_master <- master %>%
  left_join(
    weekly_prices,
    by = card_keys
  ) %>%
  mutate(
    # Update quantity if the weekly export has one
    Quantity = coalesce(Quantity_New, Quantity),
    
    # Update Listed using this week's Trade Quantity
    Listed = coalesce(Listed_New, Listed)
  ) %>%
  select(
    -Quantity_New,
    -Listed_New) %>%
      rename(!!date_col_name := NEW_PRICE)
  

# ============================================================
# 9. BUILD ROWS FOR NEW CARDS
# ============================================================

new_card_rows <- new_export %>%
  inner_join(
    new_cards %>%
      select(all_of(card_keys)),
    by = card_keys
  ) %>%
  group_by(across(all_of(card_keys))) %>%
  slice(1) %>%
  ungroup()

# Rename this week's MARKET to the date column
new_card_rows <- new_card_rows %>%
  rename(
    !!date_col_name := MARKET
  )

# Trade Quantity becomes Listed
new_card_rows <- new_card_rows %>%
  mutate(
    Listed = `Trade Quantity`
  )

# ============================================================
# 10. MAKE NEW ROWS MATCH MASTER
# ============================================================

# Add columns that exist in updated master but not in new rows
missing_columns <- setdiff(
  names(updated_master),
  names(new_card_rows)
)

for (col in missing_columns) {
  new_card_rows[[col]] <- updated_master[[col]][0]
}

# Keep columns in the exact same order as updated master
new_card_rows <- new_card_rows %>%
  select(all_of(names(updated_master)))

# ============================================================
# 11. COMBINE MASTER + NEW CARDS
# ============================================================

final_combined_collection <- bind_rows(
  updated_master,
  new_card_rows
)

# ============================================================
# 12. VERIFY DATA INTEGRITY
# ============================================================

cat("\n====================================\n")
cat("DATA CHECK\n")
cat("====================================\n")

cat(
  "Master rows before:",
  nrow(master),
  "\n"
)

cat(
  "New acquisition rows:",
  nrow(new_card_rows),
  "\n"
)

cat(
  "Master rows after:",
  nrow(final_combined_collection),
  "\n"
)

# ============================================================
# 13. CHECK FOR DUPLICATES
# ============================================================

duplicates <- final_combined_collection %>%
  count(across(all_of(card_keys))) %>%
  filter(n > 1)

if (nrow(duplicates) > 0) {
  
  warning(
    "Duplicate acquisition records detected!"
  )
  
  print(duplicates)
  
} else {
  
  cat(
    "No duplicate acquisition records detected.\n"
  )
}

# ============================================================
# 14. TOTAL COLLECTION
# ============================================================

total_cards <- final_combined_collection %>%
  summarise(
    total = sum(Quantity, na.rm = TRUE)
  )

cat("\nTotal cards in collection:\n")
print(total_cards)

# ============================================================
# 15. TOTAL LISTED
# ============================================================

total_listed <- final_combined_collection %>%
  summarise(
    total_listed = sum(Listed, na.rm = TRUE)
  )

cat("\nTotal cards currently listed:\n")
print(total_listed)

# ============================================================
# 16. VIEW RESULTS
# ============================================================

View(final_combined_collection)
# ============================================================
# 17. SAVE UPDATED MASTER
# ============================================================

write_csv(
  final_combined_collection,
  "Whole_Collection_Master.csv"
)

cat("\n====================================\n")
cat("MASTER SAVED SUCCESSFULLY\n")
cat("====================================\n")

# Reload to confirm save
master <- read_csv(
  "Whole_Collection_Master.csv",
  show_col_types = FALSE
)

View(master)



