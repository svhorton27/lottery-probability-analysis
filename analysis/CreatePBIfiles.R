###############################################################################
# LOTTERY DATA PREPARATION FOR POWER BI
#
# Creates:
#   1. Lottery_Draw_Level.csv
#   2. Lottery_Number_Level.csv
#   3. Lottery_Number_Summary.csv
#   4. Lottery_Rule_Eras.csv
###############################################################################

# ---------------------------------------------------------------------------
# 1. PACKAGES
# ---------------------------------------------------------------------------

library(tidyverse)
library(janitor)
library(lubridate)
input_dir <- "../data"
library(scales)

# Set your working directory


# Folder for prepared Power BI files
output_dir <- file.path(getwd(), "lottery_powerbi_data")
dir.create(output_dir, showWarnings = FALSE)


# ---------------------------------------------------------------------------
# 2. FIND SOURCE FILES
# ---------------------------------------------------------------------------

find_lottery_file <- function(pattern) {
  
  matching_files <- list.files(
    path = input_dir,
    pattern = pattern,
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(matching_files) == 0) {
    stop(
      paste(
        "No file found matching:",
        pattern
      )
    )
  }
  
  if (length(matching_files) > 1) {
    
    file_information <- file.info(matching_files)
    
    matching_files <- rownames(file_information)[
      which.max(file_information$mtime)
    ]
    
    message(
      "Multiple matching files found. Using the most recently modified file: ",
      matching_files
    )
  }
  
  matching_files
}


mega_file <- find_lottery_file(
  "Lottery_Mega_Millions_Winning_Numbers.*\\.csv$"
)

powerball_file <- find_lottery_file(
  "Lottery_Powerball_Winning_Numbers.*\\.csv$"
)

pick10_file <- find_lottery_file(
  "Lottery_Pick_10_Winning_Numbers.*\\.csv$"
)


# ---------------------------------------------------------------------------
# 3. LOAD RAW DATA
#
# All fields are initially imported as character values so leading zeros in
# lottery numbers are preserved until the numbers are separated.
# ---------------------------------------------------------------------------

mega_raw <- read_csv(
  mega_file,
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
) %>%
  clean_names()

powerball_raw <- read_csv(
  powerball_file,
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
) %>%
  clean_names()

pick10_raw <- read_csv(
  pick10_file,
  col_types = cols(.default = col_character()),
  show_col_types = FALSE
) %>%
  clean_names()


# ---------------------------------------------------------------------------
# 4. HELPER FUNCTIONS
# ---------------------------------------------------------------------------

# Convert a space-separated string into a vector of integers
parse_lottery_numbers <- function(number_string) {
  
  number_string %>%
    str_squish() %>%
    str_split("\\s+") %>%
    pluck(1) %>%
    as.integer()
}


# Count adjacent consecutive pairs
#
# Example:
# 4, 5, 12, 20, 21 contains two consecutive pairs:
# 4-5 and 20-21
count_consecutive_pairs <- function(number_vector) {
  
  sorted_numbers <- sort(unique(number_vector))
  
  if (length(sorted_numbers) < 2) {
    return(0L)
  }
  
  sum(diff(sorted_numbers) == 1L)
}


# ---------------------------------------------------------------------------
# 5. PREPARE MEGA MILLIONS
# ---------------------------------------------------------------------------

mega <- mega_raw %>%
  transmute(
    game = "Mega Millions",
    draw_date = mdy(draw_date),
    
    draw_id = paste0(
      "MegaMillions_",
      format(draw_date, "%Y%m%d")
    ),
    
    winning_numbers_original = winning_numbers,
    
    regular_numbers = map(
      winning_numbers,
      parse_lottery_numbers
    ),
    
    bonus_number = as.integer(mega_ball),
    
    multiplier = suppressWarnings(
      as.numeric(multiplier)
    ),
    
    expected_regular_count = 5L
  )


# ---------------------------------------------------------------------------
# 6. PREPARE POWERBALL
#
# The Powerball file stores all six numbers in Winning Numbers.
# The first five are regular numbers.
# The sixth number is the Powerball.
# ---------------------------------------------------------------------------

powerball <- powerball_raw %>%
  mutate(
    parsed_numbers = map(
      winning_numbers,
      parse_lottery_numbers
    )
  ) %>%
  transmute(
    game = "Powerball",
    draw_date = mdy(draw_date),
    
    draw_id = paste0(
      "Powerball_",
      format(draw_date, "%Y%m%d")
    ),
    
    winning_numbers_original = winning_numbers,
    
    regular_numbers = map(
      parsed_numbers,
      \(x) x[1:5]
    ),
    
    bonus_number = map_int(
      parsed_numbers,
      \(x) x[6]
    ),
    
    multiplier = suppressWarnings(
      as.numeric(multiplier)
    ),
    
    expected_regular_count = 5L
  )


# ---------------------------------------------------------------------------
# 7. PREPARE PICK 10
# ---------------------------------------------------------------------------

pick10 <- pick10_raw %>%
  transmute(
    game = "Pick 10",
    draw_date = mdy(draw_date),
    
    draw_id = paste0(
      "Pick10_",
      format(draw_date, "%Y%m%d")
    ),
    
    winning_numbers_original = winning_numbers,
    
    regular_numbers = map(
      winning_numbers,
      parse_lottery_numbers
    ),
    
    bonus_number = NA_integer_,
    multiplier = NA_real_,
    expected_regular_count = 20L
  )


# ---------------------------------------------------------------------------
# 8. COMBINE THE THREE GAMES
# ---------------------------------------------------------------------------

draws_base <- bind_rows(
  mega,
  powerball,
  pick10
)


# ---------------------------------------------------------------------------
# 9. ASSIGN HISTORICAL RULE ERAS
#
# Rule eras are needed because the available number pools changed over time.
# This prevents newer high numbers from being labeled "cold" simply because
# they were not eligible during the entire historical period.
# ---------------------------------------------------------------------------

draws_base <- draws_base %>%
  mutate(
    
    rule_era = case_when(
      
      # Mega Millions
      game == "Mega Millions" &
        draw_date < ymd("2005-06-24") ~
        "Mega: 5/52 + 1/52",
      
      game == "Mega Millions" &
        draw_date < ymd("2013-10-22") ~
        "Mega: 5/56 + 1/46",
      
      game == "Mega Millions" &
        draw_date < ymd("2017-10-31") ~
        "Mega: 5/75 + 1/15",
      
      game == "Mega Millions" ~
        "Mega: 5/70 + 1/25",
      
      # Powerball
      game == "Powerball" &
        draw_date < ymd("2012-01-15") ~
        "Powerball: 5/59 + 1/39",
      
      game == "Powerball" &
        draw_date < ymd("2015-10-07") ~
        "Powerball: 5/59 + 1/35",
      
      game == "Powerball" ~
        "Powerball: 5/69 + 1/26",
      
      # Pick 10
      game == "Pick 10" ~
        "Pick 10: 20/80",
      
      TRUE ~ NA_character_
    ),
    
    regular_pool_max = case_when(
      
      game == "Mega Millions" &
        draw_date < ymd("2005-06-24") ~ 52L,
      
      game == "Mega Millions" &
        draw_date < ymd("2013-10-22") ~ 56L,
      
      game == "Mega Millions" &
        draw_date < ymd("2017-10-31") ~ 75L,
      
      game == "Mega Millions" ~ 70L,
      
      game == "Powerball" &
        draw_date < ymd("2015-10-07") ~ 59L,
      
      game == "Powerball" ~ 69L,
      
      game == "Pick 10" ~ 80L,
      
      TRUE ~ NA_integer_
    ),
    
    bonus_pool_max = case_when(
      
      game == "Mega Millions" &
        draw_date < ymd("2005-06-24") ~ 52L,
      
      game == "Mega Millions" &
        draw_date < ymd("2013-10-22") ~ 46L,
      
      game == "Mega Millions" &
        draw_date < ymd("2017-10-31") ~ 15L,
      
      game == "Mega Millions" ~ 25L,
      
      game == "Powerball" &
        draw_date < ymd("2012-01-15") ~ 39L,
      
      game == "Powerball" &
        draw_date < ymd("2015-10-07") ~ 35L,
      
      game == "Powerball" ~ 26L,
      
      game == "Pick 10" ~ NA_integer_,
      
      TRUE ~ NA_integer_
    )
  )


# ---------------------------------------------------------------------------
# 10. VALIDATE THE PARSED DATA
# ---------------------------------------------------------------------------

# Check for missing dates
if (any(is.na(draws_base$draw_date))) {
  stop("At least one Draw Date could not be converted to a valid date.")
}


# Check for duplicate game/date combinations
duplicate_draws <- draws_base %>%
  count(game, draw_date) %>%
  filter(n > 1)

if (nrow(duplicate_draws) > 0) {
  print(duplicate_draws)
  
  stop(
    "Duplicate game and draw-date combinations were found."
  )
}


# Check the expected quantity of regular numbers
incorrect_number_counts <- draws_base %>%
  mutate(
    actual_regular_count = map_int(
      regular_numbers,
      length
    )
  ) %>%
  filter(
    actual_regular_count != expected_regular_count
  )

if (nrow(incorrect_number_counts) > 0) {
  print(incorrect_number_counts)
  
  stop(
    "At least one drawing does not contain the expected number of values."
  )
}


# Verify that regular numbers fall within the assigned pool
invalid_regular_numbers <- draws_base %>%
  select(
    draw_id,
    game,
    draw_date,
    rule_era,
    regular_pool_max,
    regular_numbers
  ) %>%
  unnest_longer(
    regular_numbers,
    values_to = "number"
  ) %>%
  filter(
    number < 1 |
      number > regular_pool_max
  )

if (nrow(invalid_regular_numbers) > 0) {
  print(invalid_regular_numbers)
  
  stop(
    "At least one regular number falls outside its assigned rule-era pool."
  )
}


# Verify bonus numbers
invalid_bonus_numbers <- draws_base %>%
  filter(
    game != "Pick 10"
  ) %>%
  filter(
    is.na(bonus_number) |
      bonus_number < 1 |
      bonus_number > bonus_pool_max
  )

if (nrow(invalid_bonus_numbers) > 0) {
  print(invalid_bonus_numbers)
  
  stop(
    "At least one bonus number falls outside its assigned rule-era pool."
  )
}


# ---------------------------------------------------------------------------
# 11. CREATE DRAW-LEVEL ANALYSIS TABLE
# ---------------------------------------------------------------------------

draw_level <- draws_base %>%
  arrange(
    game,
    draw_date
  ) %>%
  group_by(game) %>%
  mutate(
    previous_regular_numbers = lag(
      regular_numbers
    )
  ) %>%
  ungroup() %>%
  mutate(
    
    year = year(draw_date),
    
    regular_number_count = map_int(
      regular_numbers,
      length
    ),
    
    regular_number_sum = map_int(
      regular_numbers,
      sum
    ),
    
    average_number = map_dbl(
      regular_numbers,
      mean
    ),
    
    median_number = map_dbl(
      regular_numbers,
      median
    ),
    
    odd_count = map_int(
      regular_numbers,
      \(x) sum(x %% 2 == 1)
    ),
    
    even_count = regular_number_count - odd_count,
    
    odd_share = odd_count / regular_number_count,
    
    minimum_number = map_int(
      regular_numbers,
      min
    ),
    
    maximum_number = map_int(
      regular_numbers,
      max
    ),
    
    number_range = maximum_number - minimum_number,
    
    consecutive_pairs = map_int(
      regular_numbers,
      count_consecutive_pairs
    ),
    
    contains_consecutive_numbers =
      consecutive_pairs > 0,
    
    repeated_from_previous = map2_int(
      regular_numbers,
      previous_regular_numbers,
      \(current_numbers, previous_numbers) {
        
        if (
          is.null(previous_numbers) ||
          length(previous_numbers) == 0
        ) {
          return(NA_integer_)
        }
        
        length(
          intersect(
            current_numbers,
            previous_numbers
          )
        )
      }
    ),
    
    contains_repeat_from_previous =
      repeated_from_previous > 0
  ) %>%
  group_by(
    game,
    rule_era
  ) %>%
  mutate(
    standardized_sum = {
      
      group_mean <- mean(
        regular_number_sum,
        na.rm = TRUE
      )
      
      group_sd <- sd(
        regular_number_sum,
        na.rm = TRUE
      )
      
      if (is.na(group_sd) || group_sd == 0) {
        rep(NA_real_, n())
      } else {
        (regular_number_sum - group_mean) / group_sd
      }
    }
  ) %>%
  ungroup()


# Version without list columns for CSV export
draw_level_export <- draw_level %>%
  select(
    draw_id,
    game,
    draw_date,
    year,
    rule_era,
    winning_numbers_original,
    bonus_number,
    multiplier,
    regular_pool_max,
    bonus_pool_max,
    regular_number_count,
    regular_number_sum,
    standardized_sum,
    average_number,
    median_number,
    odd_count,
    even_count,
    odd_share,
    minimum_number,
    maximum_number,
    number_range,
    consecutive_pairs,
    contains_consecutive_numbers,
    repeated_from_previous,
    contains_repeat_from_previous
  )


# ---------------------------------------------------------------------------
# 12. CREATE NUMBER-LEVEL TABLE
#
# One row per number drawn.
# ---------------------------------------------------------------------------

regular_number_level <- draws_base %>%
  select(
    draw_id,
    game,
    draw_date,
    rule_era,
    regular_pool_max,
    regular_numbers
  ) %>%
  unnest_longer(
    regular_numbers,
    values_to = "number",
    indices_to = "ball_position"
  ) %>%
  transmute(
    draw_id,
    game,
    draw_date,
    year = year(draw_date),
    rule_era,
    ball_type = "Regular",
    ball_position,
    number = as.integer(number),
    pool_max = regular_pool_max
  )


bonus_number_level <- draws_base %>%
  filter(
    game != "Pick 10"
  ) %>%
  transmute(
    draw_id,
    game,
    draw_date,
    year = year(draw_date),
    rule_era,
    ball_type = "Bonus",
    ball_position = 1L,
    number = bonus_number,
    pool_max = bonus_pool_max
  )


number_level <- bind_rows(
  regular_number_level,
  bonus_number_level
) %>%
  arrange(
    game,
    draw_date,
    ball_type,
    ball_position
  )


# ---------------------------------------------------------------------------
# 13. CREATE NUMBER OPPORTUNITY SUMMARY
#
# This table accounts for how many drawings each number was eligible to enter.
# ---------------------------------------------------------------------------

number_configuration <- tribble(
  ~game,           ~ball_type, ~highest_number,
  "Mega Millions", "Regular",  75L,
  "Mega Millions", "Bonus",    52L,
  "Powerball",     "Regular",  69L,
  "Powerball",     "Bonus",    39L,
  "Pick 10",       "Regular",  80L
)


create_number_opportunity <- function(
    game_name,
    ball_type_name,
    highest_number
) {
  
  game_draws <- draws_base %>%
    filter(
      game == game_name
    )
  
  if (ball_type_name == "Regular") {
    
    pool_sizes <- game_draws$regular_pool_max
    balls_selected <- game_draws$expected_regular_count
    
  } else {
    
    pool_sizes <- game_draws$bonus_pool_max
    balls_selected <- rep(
      1L,
      nrow(game_draws)
    )
  }
  
  map_dfr(
    seq_len(highest_number),
    function(candidate_number) {
      
      eligible <- candidate_number <= pool_sizes
      
      tibble(
        game = game_name,
        ball_type = ball_type_name,
        number = candidate_number,
        
        eligible_draws = sum(
          eligible,
          na.rm = TRUE
        ),
        
        expected_appearances = sum(
          balls_selected[eligible] /
            pool_sizes[eligible],
          na.rm = TRUE
        )
      )
    }
  )
}


number_opportunity <- pmap_dfr(
  number_configuration,
  create_number_opportunity
)


# Count actual appearances
appearance_counts <- number_level %>%
  count(
    game,
    ball_type,
    number,
    name = "appearance_count"
  )


# Combine actual appearances with opportunities
number_summary <- number_opportunity %>%
  left_join(
    appearance_counts,
    by = c(
      "game",
      "ball_type",
      "number"
    )
  ) %>%
  mutate(
    appearance_count = replace_na(
      appearance_count,
      0L
    ),
    
    appearance_rate =
      appearance_count / eligible_draws,
    
    expected_rate =
      expected_appearances / eligible_draws,
    
    observed_to_expected =
      appearance_count / expected_appearances,
    
    difference_from_expected =
      appearance_count - expected_appearances,
    
    percent_difference_from_expected =
      (
        appearance_count -
          expected_appearances
      ) /
      expected_appearances
  ) %>%
  arrange(
    game,
    ball_type,
    number
  )


# ---------------------------------------------------------------------------
# 14. CREATE RULE-ERA REFERENCE TABLE
# ---------------------------------------------------------------------------

rule_eras <- draws_base %>%
  group_by(
    game,
    rule_era,
    regular_pool_max,
    bonus_pool_max
  ) %>%
  summarise(
    era_start_date = min(draw_date),
    era_end_date = max(draw_date),
    drawings = n(),
    .groups = "drop"
  ) %>%
  arrange(
    game,
    era_start_date
  )


# ---------------------------------------------------------------------------
# 15. EXPORT POWER BI-READY FILES
# ---------------------------------------------------------------------------

write_csv(
  draw_level_export,
  file.path(
    output_dir,
    "Lottery_Draw_Level.csv"
  )
)

write_csv(
  number_level,
  file.path(
    output_dir,
    "Lottery_Number_Level.csv"
  )
)

write_csv(
  number_summary,
  file.path(
    output_dir,
    "Lottery_Number_Summary.csv"
  )
)

write_csv(
  rule_eras,
  file.path(
    output_dir,
    "Lottery_Rule_Eras.csv"
  )
)


# ---------------------------------------------------------------------------
# 16. PRINT VALIDATION SUMMARY
# ---------------------------------------------------------------------------

cat("\n")
cat("============================================================\n")
cat("LOTTERY DATA PREPARATION COMPLETE\n")
cat("============================================================\n\n")

cat("Source files:\n")
cat("Mega Millions:", mega_file, "\n")
cat("Powerball:", powerball_file, "\n")
cat("Pick 10:", pick10_file, "\n\n")

cat("Draw-level rows:", nrow(draw_level_export), "\n")
cat("Number-level rows:", nrow(number_level), "\n")
cat("Number-summary rows:", nrow(number_summary), "\n")
cat("Rule-era rows:", nrow(rule_eras), "\n\n")

cat("Draws by game:\n")

draw_level_export %>%
  count(game, name = "draws") %>%
  print()

cat("\nPower BI files saved to:\n")
cat(normalizePath(output_dir), "\n\n")

cat("Created files:\n")
cat("1. Lottery_Draw_Level.csv\n")
cat("2. Lottery_Number_Level.csv\n")
cat("3. Lottery_Number_Summary.csv\n")
cat("4. Lottery_Rule_Eras.csv\n")
cat("============================================================\n")




###############################################################################
# CONSISTENT-PERIOD LOTTERY FREQUENCY ANALYSIS
#
# Analysis period:
#   October 31, 2017 through the end of the provided datasets
#
# Earlier period:
#   October 31, 2017 through February 28, 2021
#
# Later period:
#   March 1, 2021 through April 2024
#
# Creates:
#   1. Lottery_Consistent_Period_Number_Summary.csv
#   2. Lottery_Early_Later_Frequency.csv
#   3. Lottery_Early_Later_Correlation.csv
#   4. Lottery_Consistent_Period_Scope.csv
###############################################################################

# ---------------------------------------------------------------------------
# 1. PACKAGES
# ---------------------------------------------------------------------------

library(tidyverse)
library(lubridate)
library(scales)

# Set your working directory


# Existing Power BI data folder
output_dir <- file.path(getwd(), "lottery_powerbi_data")

number_level_file <- file.path(
  output_dir,
  "Lottery_Number_Level.csv"
)

if (!file.exists(number_level_file)) {
  stop(
    paste(
      "The following file could not be found:",
      number_level_file
    )
  )
}


# ---------------------------------------------------------------------------
# 2. ANALYSIS DATES
# ---------------------------------------------------------------------------

consistent_period_start <- ymd("2017-10-31")
later_period_start <- ymd("2021-03-01")


# ---------------------------------------------------------------------------
# 3. LOAD THE EXISTING NUMBER-LEVEL FILE
# ---------------------------------------------------------------------------

number_level <- read_csv(
  number_level_file,
  col_types = cols(
    draw_id = col_character(),
    game = col_character(),
    draw_date = col_date(),
    year = col_integer(),
    rule_era = col_character(),
    ball_type = col_character(),
    ball_position = col_integer(),
    number = col_integer(),
    pool_max = col_integer()
  ),
  show_col_types = FALSE
)


# ---------------------------------------------------------------------------
# 4. GAME CONFIGURATION FOR THE CONSISTENT PERIOD
#
# Only regular numbers are used.
# ---------------------------------------------------------------------------

game_configuration <- tribble(
  ~game,           ~pool_max, ~balls_per_draw,
  "Mega Millions", 70L,       5L,
  "Powerball",     69L,       5L,
  "Pick 10",       80L,       20L
)


# ---------------------------------------------------------------------------
# 5. FILTER TO REGULAR NUMBERS AND THE CONSISTENT PERIOD
# ---------------------------------------------------------------------------

consistent_regular_numbers <- number_level %>%
  filter(
    ball_type == "Regular",
    draw_date >= consistent_period_start
  ) %>%
  select(
    draw_id,
    game,
    draw_date,
    number
  )


# ---------------------------------------------------------------------------
# 6. VALIDATE NUMBER RANGES
# ---------------------------------------------------------------------------

invalid_numbers <- consistent_regular_numbers %>%
  left_join(
    game_configuration,
    by = "game"
  ) %>%
  filter(
    is.na(pool_max) |
      number < 1 |
      number > pool_max
  )

if (nrow(invalid_numbers) > 0) {
  print(invalid_numbers)
  
  stop(
    "At least one number falls outside the expected consistent-period pool."
  )
}


# ---------------------------------------------------------------------------
# 7. CREATE ALL POSSIBLE GAME/NUMBER COMBINATIONS
#
# This ensures that a number remains in the output even if it appeared zero
# times during one of the periods.
# ---------------------------------------------------------------------------

number_candidates <- game_configuration %>%
  mutate(
    number = map(
      pool_max,
      seq_len
    )
  ) %>%
  unnest(number)


# ---------------------------------------------------------------------------
# 8. CREATE PERIOD-SCOPE TABLE
# ---------------------------------------------------------------------------

draw_scope <- consistent_regular_numbers %>%
  distinct(
    game,
    draw_id,
    draw_date
  )


consistent_period_scope <- draw_scope %>%
  group_by(game) %>%
  summarise(
    analysis_start_date = min(draw_date),
    analysis_end_date = max(draw_date),
    total_drawings = n(),
    .groups = "drop"
  ) %>%
  left_join(
    game_configuration,
    by = "game"
  ) %>%
  mutate(
    expected_appearance_rate =
      balls_per_draw / pool_max,
    
    total_regular_balls_drawn =
      total_drawings * balls_per_draw
  ) %>%
  arrange(game)


# ---------------------------------------------------------------------------
# 9. CONSISTENT-PERIOD NUMBER SUMMARY
# ---------------------------------------------------------------------------

consistent_appearance_counts <- consistent_regular_numbers %>%
  count(
    game,
    number,
    name = "appearance_count"
  )


consistent_period_summary <- number_candidates %>%
  left_join(
    consistent_period_scope,
    by = c(
      "game",
      "pool_max",
      "balls_per_draw"
    )
  ) %>%
  left_join(
    consistent_appearance_counts,
    by = c(
      "game",
      "number"
    )
  ) %>%
  mutate(
    appearance_count = replace_na(
      appearance_count,
      0L
    ),
    
    # Percent of drawing dates in which the number appeared
    appearance_rate =
      appearance_count / total_drawings,
    
    # Percent of every regular ball drawn represented by this number
    share_of_all_drawn_numbers =
      appearance_count / total_regular_balls_drawn,
    
    expected_appearances =
      total_drawings * expected_appearance_rate,
    
    observed_to_expected =
      appearance_count / expected_appearances,
    
    count_difference_from_expected =
      appearance_count - expected_appearances,
    
    rate_difference_from_expected =
      appearance_rate - expected_appearance_rate,
    
    absolute_count_difference =
      abs(count_difference_from_expected),
    
    absolute_rate_difference =
      abs(rate_difference_from_expected)
  ) %>%
  group_by(game) %>%
  mutate(
    most_common_rank =
      min_rank(desc(appearance_count)),
    
    least_common_rank =
      min_rank(appearance_count),
    
    is_top_5 =
      most_common_rank <= 5,
    
    is_bottom_5 =
      least_common_rank <= 5,
    
    frequency_group = case_when(
      is_top_5 ~ "Five Most Common",
      is_bottom_5 ~ "Five Least Common",
      TRUE ~ "All Other Numbers"
    )
  ) %>%
  ungroup() %>%
  arrange(
    game,
    number
  )


# ---------------------------------------------------------------------------
# 10. ASSIGN EARLIER AND LATER PERIODS
# ---------------------------------------------------------------------------

draw_scope_by_period <- draw_scope %>%
  mutate(
    period = if_else(
      draw_date < later_period_start,
      "earlier",
      "later"
    )
  )


numbers_by_period <- consistent_regular_numbers %>%
  mutate(
    period = if_else(
      draw_date < later_period_start,
      "earlier",
      "later"
    )
  )


# ---------------------------------------------------------------------------
# 11. COUNT DRAWINGS IN EACH PERIOD
# ---------------------------------------------------------------------------

period_draw_counts <- draw_scope_by_period %>%
  count(
    game,
    period,
    name = "drawings"
  ) %>%
  pivot_wider(
    names_from = period,
    values_from = drawings,
    names_glue = "{period}_drawings"
  )


# ---------------------------------------------------------------------------
# 12. COUNT NUMBER APPEARANCES IN EACH PERIOD
# ---------------------------------------------------------------------------

period_appearance_counts <- numbers_by_period %>%
  count(
    game,
    number,
    period,
    name = "appearances"
  ) %>%
  pivot_wider(
    names_from = period,
    values_from = appearances,
    names_glue = "{period}_appearances",
    values_fill = 0
  )


# ---------------------------------------------------------------------------
# 13. CREATE EARLIER-VERSUS-LATER COMPARISON
# ---------------------------------------------------------------------------

early_later_frequency <- number_candidates %>%
  left_join(
    period_draw_counts,
    by = "game"
  ) %>%
  left_join(
    period_appearance_counts,
    by = c(
      "game",
      "number"
    )
  ) %>%
  mutate(
    earlier_appearances = replace_na(
      earlier_appearances,
      0L
    ),
    
    later_appearances = replace_na(
      later_appearances,
      0L
    ),
    
    earlier_appearance_rate =
      earlier_appearances / earlier_drawings,
    
    later_appearance_rate =
      later_appearances / later_drawings,
    
    expected_appearance_rate =
      balls_per_draw / pool_max,
    
    earlier_expected_appearances =
      earlier_drawings * expected_appearance_rate,
    
    later_expected_appearances =
      later_drawings * expected_appearance_rate,
    
    earlier_observed_to_expected =
      earlier_appearances /
      earlier_expected_appearances,
    
    later_observed_to_expected =
      later_appearances /
      later_expected_appearances,
    
    appearance_rate_change =
      later_appearance_rate -
      earlier_appearance_rate,
    
    absolute_rate_change =
      abs(appearance_rate_change),
    
    total_appearances =
      earlier_appearances +
      later_appearances
  ) %>%
  group_by(game) %>%
  mutate(
    earlier_rank =
      min_rank(
        desc(earlier_appearance_rate)
      ),
    
    later_rank =
      min_rank(
        desc(later_appearance_rate)
      ),
    
    # Positive values mean the number became less common later.
    later_minus_earlier_rank =
      later_rank - earlier_rank,
    
    was_earlier_top_10 =
      earlier_rank <= 10,
    
    was_later_top_10 =
      later_rank <= 10
  ) %>%
  ungroup() %>%
  mutate(
    earlier_period_label =
      "Oct. 31, 2017–Feb. 28, 2021",
    
    later_period_label =
      "Mar. 1, 2021–Apr. 2024"
  ) %>%
  arrange(
    game,
    number
  )


# ---------------------------------------------------------------------------
# 14. CALCULATE EARLIER-TO-LATER CORRELATIONS
# ---------------------------------------------------------------------------

early_later_correlation <- early_later_frequency %>%
  group_by(game) %>%
  summarise(
    numbers_compared = n(),
    
    pearson_correlation = cor(
      earlier_appearance_rate,
      later_appearance_rate,
      method = "pearson",
      use = "complete.obs"
    ),
    
    spearman_rank_correlation = cor(
      earlier_appearance_rate,
      later_appearance_rate,
      method = "spearman",
      use = "complete.obs"
    ),
    
    earlier_later_top_10_overlap = sum(
      was_earlier_top_10 &
        was_later_top_10,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  arrange(game)


# ---------------------------------------------------------------------------
# 15. VALIDATION CHECKS
# ---------------------------------------------------------------------------

expected_summary_rows <- sum(
  game_configuration$pool_max
)

if (
  nrow(consistent_period_summary) !=
  expected_summary_rows
) {
  stop(
    paste(
      "Unexpected consistent-period summary row count.",
      "Expected:",
      expected_summary_rows,
      "Actual:",
      nrow(consistent_period_summary)
    )
  )
}


if (
  nrow(early_later_frequency) !=
  expected_summary_rows
) {
  stop(
    paste(
      "Unexpected earlier/later row count.",
      "Expected:",
      expected_summary_rows,
      "Actual:",
      nrow(early_later_frequency)
    )
  )
}


if (
  nrow(early_later_correlation) != 3
) {
  stop(
    "The correlation table should contain exactly three game rows."
  )
}


# ---------------------------------------------------------------------------
# 16. EXPORT THE NEW POWER BI FILES
# ---------------------------------------------------------------------------

write_csv(
  consistent_period_summary,
  file.path(
    output_dir,
    "Lottery_Consistent_Period_Number_Summary.csv"
  )
)

write_csv(
  early_later_frequency,
  file.path(
    output_dir,
    "Lottery_Early_Later_Frequency.csv"
  )
)

write_csv(
  early_later_correlation,
  file.path(
    output_dir,
    "Lottery_Early_Later_Correlation.csv"
  )
)

write_csv(
  consistent_period_scope,
  file.path(
    output_dir,
    "Lottery_Consistent_Period_Scope.csv"
  )
)


# ---------------------------------------------------------------------------
# 17. PRINT RESULTS
# ---------------------------------------------------------------------------

cat("\n")
cat("============================================================\n")
cat("CONSISTENT-PERIOD LOTTERY ANALYSIS COMPLETE\n")
cat("============================================================\n\n")

cat("Consistent period begins:\n")
cat(
  format(
    consistent_period_start,
    "%B %d, %Y"
  ),
  "\n\n"
)

cat("Later comparison period begins:\n")
cat(
  format(
    later_period_start,
    "%B %d, %Y"
  ),
  "\n\n"
)

cat("Analysis scope:\n")

consistent_period_scope %>%
  select(
    game,
    analysis_start_date,
    analysis_end_date,
    total_drawings,
    expected_appearance_rate
  ) %>%
  print()

cat("\nMost common number in each game:\n")

consistent_period_summary %>%
  group_by(game) %>%
  slice_min(
    most_common_rank,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(
    game,
    number,
    appearance_count,
    appearance_rate,
    expected_appearance_rate
  ) %>%
  print()

cat("\nLeast common number in each game:\n")

consistent_period_summary %>%
  group_by(game) %>%
  slice_min(
    least_common_rank,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup() %>%
  select(
    game,
    number,
    appearance_count,
    appearance_rate,
    expected_appearance_rate
  ) %>%
  print()

cat("\nEarlier-to-later correlations:\n")

early_later_correlation %>%
  print()

cat("\nCreated files:\n")
cat("1. Lottery_Consistent_Period_Number_Summary.csv\n")
cat("2. Lottery_Early_Later_Frequency.csv\n")
cat("3. Lottery_Early_Later_Correlation.csv\n")
cat("4. Lottery_Consistent_Period_Scope.csv\n")

cat("\nFiles saved to:\n")
cat(normalizePath(output_dir), "\n")
cat("============================================================\n")