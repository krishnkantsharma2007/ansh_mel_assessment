# ==============================================================================
# Ansh Head of MEL Test Task - Part 1 Forensic Data Audit
# Data: C:/KK/data_vault/ansh/raw_export.csv
# Project: C:/KK/projects/ansh
# ==============================================================================

library(tidyverse)
library(lubridate)

# 1. Load data -----------------------------------------------------------------
data_path <- "C:/KK/data_vault/ansh/raw_export.csv"
df_raw <- read_csv(data_path, show_col_types = FALSE)

# Standardize column names (handles slight spacing/punctuation differences)
names(df_raw) <- names(df_raw) %>%
  str_trim() %>%
  str_to_lower() %>%
  str_replace_all("[^a-z0-9]+", "_") %>%
  str_replace_all("^_|_$", "")

cat("\n--- COLUMN NAMES ---\n")
print(names(df_raw))
cat("\nTotal rows:", nrow(df_raw), "| Distinct Baby IDs:", n_distinct(df_raw[[1]]), "\n")

# Rename by pattern so the script works cleanly even if headers vary slightly
col_baby      <- names(df_raw)[str_detect(names(df_raw), "baby")]
col_hosp      <- names(df_raw)[str_detect(names(df_raw), "hosp")]
col_coord     <- names(df_raw)[str_detect(names(df_raw), "coord")]
col_dob       <- names(df_raw)[str_detect(names(df_raw), "birth") & str_detect(names(df_raw), "date")]
col_bw        <- names(df_raw)[str_detect(names(df_raw), "weight")]
col_disch     <- names(df_raw)[str_detect(names(df_raw), "disch")]
col_status    <- names(df_raw)[str_detect(names(df_raw), "status")]
col_dod       <- names(df_raw)[str_detect(names(df_raw), "death") & str_detect(names(df_raw), "date")]
col_pod       <- names(df_raw)[str_detect(names(df_raw), "place")]
col_attempts  <- names(df_raw)[str_detect(names(df_raw), "attempt")]
col_call_date <- names(df_raw)[str_detect(names(df_raw), "call") & str_detect(names(df_raw), "date")]
col_call_dur  <- names(df_raw)[str_detect(names(df_raw), "dur")]

df <- df_raw %>%
  transmute(
    baby_id       = as.character(.data[[col_baby]]),
    hospital      = as.character(.data[[col_hosp]]),
    coordinator   = as.character(.data[[col_coord]]),
    dob           = dmy(.data[[col_dob]]),
    birthweight   = suppressWarnings(as.numeric(.data[[col_bw]])),
    date_disch    = suppressWarnings(dmy(.data[[col_disch]])),
    status_28     = str_trim(as.character(.data[[col_status]])),
    date_death    = suppressWarnings(dmy(.data[[col_dod]])),
    place_death   = str_trim(as.character(.data[[col_pod]])),
    call_attempts = suppressWarnings(as.numeric(.data[[col_attempts]])),
    call_date     = suppressWarnings(dmy(.data[[col_call_date]])),
    call_dur_min  = suppressWarnings(as.numeric(.data[[col_call_dur]]))
  ) %>%
  mutate(
    # Half-year split: Oct 2025 - Mar 2026 (H1) vs Apr 2026 - Sep 2026 (H2)
    half_year = case_when(
      dob >= ymd("2025-10-01") & dob <= ymd("2026-03-31") ~ "H1 (Oct25-Mar26)",
      dob >= ymd("2026-04-01") & dob <= ymd("2026-09-30") ~ "H2 (Apr26-Sep26)",
      TRUE ~ "Other"
    ),
    days_to_call  = as.numeric(call_date - dob),
    days_to_death = as.numeric(date_death - dob),
    is_dead_28    = str_to_lower(status_28) %in% c("dead", "died", "deceased"),
    is_alive_28   = str_to_lower(status_28) == "alive",
    is_ltfu       = !is_dead_28 & !is_alive_28
  )

# 2. Check Duplicates & Status Breakdown ---------------------------------------
cat("\n--- DUPLICATES ---\n")
print(df %>% count(baby_id) %>% filter(n > 1))

cat("\n--- STATUS VALUES BY HALF-YEAR ---\n")
print(df %>% count(half_year, status_28) %>% pivot_wider(names_from = half_year, values_from = n, values_fill = 0))

# 3. Overall Mortality by Half-Year (Raw vs Excluding LTFU) --------------------
cat("\n--- OVERALL MORTALITY BY HALF-YEAR ---\n")
overall_hy <- df %>%
  group_by(half_year) %>%
  summarise(
    n_reg      = n(),
    deaths     = sum(is_dead_28, na.rm = TRUE),
    alive      = sum(is_alive_28, na.rm = TRUE),
    ltfu       = sum(is_ltfu, na.rm = TRUE),
    ltfu_pct   = round(100 * ltfu / n_reg, 2),
    mort_all   = round(100 * deaths / n_reg, 2),
    mort_known = round(100 * deaths / (deaths + alive), 2),
    .groups = "drop"
  )
print(overall_hy)

# 4. Hospital x Half-Year Breakdown --------------------------------------------
cat("\n--- HOSPITAL x HALF-YEAR BREAKDOWN ---\n")
hosp_hy <- df %>%
  group_by(hospital, half_year) %>%
  summarise(
    n_reg       = n(),
    deaths      = sum(is_dead_28, na.rm = TRUE),
    ltfu        = sum(is_ltfu, na.rm = TRUE),
    ltfu_pct    = round(100 * ltfu / n_reg, 1),
    mort_all    = round(100 * deaths / n_reg, 1),
    mort_known  = round(100 * deaths / (deaths + sum(is_alive_28, na.rm = TRUE)), 1),
    med_bw      = median(birthweight, na.rm = TRUE),
    pct_lt1500  = round(100 * mean(birthweight < 1500, na.rm = TRUE), 1),
    pct_1950_99 = round(100 * mean(birthweight >= 1950, na.rm = TRUE), 1),
    med_dur     = median(call_dur_min, na.rm = TRUE),
    pct_dur_le1 = round(100 * mean(call_dur_min <= 1, na.rm = TRUE), 1),
    med_day_call= median(days_to_call, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(hospital, half_year)
print(hosp_hy, n = 30)

# 5. Coordinator-Level Forensic Check (Call Duration, LTFU, Birthweight) -------
cat("\n--- COORDINATOR x HALF-YEAR CHECK ---\n")
coord_hy <- df %>%
  group_by(hospital, coordinator, half_year) %>%
  summarise(
    n_reg        = n(),
    deaths       = sum(is_dead_28, na.rm = TRUE),
    mort_all     = round(100 * deaths / n_reg, 1),
    ltfu_pct     = round(100 * mean(is_ltfu, na.rm = TRUE), 1),
    med_dur      = median(call_dur_min, na.rm = TRUE),
    mean_dur     = round(mean(call_dur_min, na.rm = TRUE), 2),
    pct_1_att    = round(100 * mean(call_attempts == 1, na.rm = TRUE), 1),
    pct_bw_mult50= round(100 * mean(birthweight %% 50 == 0, na.rm = TRUE), 1),
    med_bw       = median(birthweight, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(hospital, coordinator, half_year)
print(coord_hy, n = 40)

# 6. Place of Death & Post-Day-28 Check ----------------------------------------
cat("\n--- PLACE OF DEATH BY HALF-YEAR ---\n")
print(df %>% filter(is_dead_28) %>% count(half_year, place_death) %>% pivot_wider(names_from = half_year, values_from = n, values_fill = 0))

cat("\n--- DEATHS WITH DATE > 28 DAYS OR CALL < 28 DAYS ---\n")
print(df %>% filter(days_to_death > 28 | days_to_call < 28) %>% count(hospital, coordinator, half_year))

# Save summary CSVs to project folder for reference
dir.create("C:/KK/projects/ansh/output", recursive = TRUE, showWarnings = FALSE)
write_csv(overall_hy, "C:/KK/projects/ansh/output/overall_half_year.csv")
write_csv(hosp_hy,    "C:/KK/projects/ansh/output/hospital_half_year.csv")
write_csv(coord_hy,   "C:/KK/projects/ansh/output/coordinator_half_year.csv")
cat("\nSaved summary CSVs to C:/KK/projects/ansh/output/\n")
