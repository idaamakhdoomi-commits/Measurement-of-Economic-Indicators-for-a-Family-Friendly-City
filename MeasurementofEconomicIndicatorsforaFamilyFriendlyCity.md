Measurement of Economic Indicators for a Family-Friendly City
================
Ida Makhdoomi

- [Research Overview](#research-overview)
- [Data Processing and Statistical
  Analysis](#data-processing-and-statistical-analysis)
- [R Source Code](#r-source-code)
- [Final Results](#final-results)
- [Income-Based Target Group
  Indicator](#income-based-target-group-indicator)
- [Education and Childcare Expenditure
  Burden](#education-and-childcare-expenditure-burden)
- [Data Availability](#data-availability)

## Research Overview

This research project examines selected economic indicators of household
welfare in Iran and Tehran using Household Income and Expenditure Survey
(HIES) microdata from 2020 to 2024.

## Data Processing and Statistical Analysis

## R Source Code

``` r
# HOUSEHOLD WELFARE ANALYSIS
# Iran and Tehran | 1399-1403
# Household Income and Expenditure Survey (HIES)
# Author: Ida Makhdoomi


options(repos = c(CRAN = "https://cloud.r-project.org"))

packages <- c("DBI", "odbc", "dplyr", "tidyr", "openxlsx")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(DBI)
library(odbc)
library(dplyr)
library(tidyr)
library(openxlsx)


data_dir <- file.path(
  Sys.getenv("USERPROFILE"), "Downloads"
)

output_dir <- file.path(
  data_dir, "HIES_Final_Analysis"
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

years <- 1399:1403

preferred_files <- c(
  "1399" = "Data991.accdb",
  "1400" = "Data1400_140106141.accdb",
  "1401" = "HB1401_140206112111.accdb",
  "1402" = "HB1402_14030707.accdb",
  "1403" = "HB14031.accdb"
)

file_patterns <- c(
  "1399" = "^Data99.*\\.accdb$",
  "1400" = "^Data1400.*\\.accdb$",
  "1401" = "^HB1401.*\\.accdb$",
  "1402" = "^HB1402.*\\.accdb$",
  "1403" = "^HB1403.*\\.accdb$"
)

urban_prefixes <- c(
  "1399" = "U99",
  "1400" = "U1400",
  "1401" = "U1401",
  "1402" = "U1402",
  "1403" = "U1403"
)

rural_prefixes <- c(
  "1399" = "R99",
  "1400" = "R1400",
  "1401" = "R1401",
  "1402" = "R1402",
  "1403" = "R1403"
)

find_database <- function(year) {
  
  year <- as.character(year)
  
  preferred <- file.path(
    data_dir, preferred_files[[year]]
  )
  
  if (file.exists(preferred)) {
    return(preferred)
  }
  
  candidates <- list.files(
    data_dir,
    pattern = file_patterns[[year]],
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (length(candidates) != 1) {
    stop(paste(
      "Missing or ambiguous database:",
      year,
      paste(candidates, collapse = "; ")
    ))
  }
  
  candidates[1]
}

db_files <- setNames(
  vapply(years, find_database, character(1)),
  years
)

print(db_files)

# ============================================================
# 3. HELPER FUNCTIONS
# ============================================================

to_num <- function(x) {
  as.numeric(gsub(",", "", as.character(x)))
}

# Original income conversion function

original_to_num <- function(x) {
  as.numeric(gsub(",", "", x))
}

clean <- function(x) {
  gsub("\\s+", "", trimws(as.character(x)))
}


read_original <- function(CON, prefix, suffix) {
  
  table_name <- paste0(prefix, suffix)
  
  available <- dbListTables(CON)
  
  matched <- available[
    toupper(available) == toupper(table_name)
  ]
  
  if (length(matched) != 1) {
    stop(paste("Table not found:", table_name))
  }
  
  data <- dbReadTable(CON, matched[1])
  
  names(data) <- toupper(names(data))
  
  names(data)[names(data) == "ADDRESS"] <- "Address"
  names(data)[names(data) == "WEIGHT"] <- "weight"
  names(data)[names(data) == "PROVINCE"] <- "Province"
  
  data
}


read_table <- function(
    CON,
    prefixes,
    suffix,
    columns = NULL
) {
  
  tables <- lapply(prefixes, function(prefix) {
    
    data <- read_original(CON, prefix, suffix)
    
    if (!is.null(columns)) {
      
      required <- unique(c("Address", columns))
      
      missing_columns <- setdiff(
        required, names(data)
      )
      
      if (length(missing_columns) > 0) {
        stop(paste(
          "Missing columns:",
          paste0(prefix, suffix),
          paste(missing_columns, collapse = ", ")
        ))
      }
      
      data <- data[, required, drop = FALSE]
      
    } else {
      
      data <- data %>%
        select(Address, starts_with("DYCOL"))
    }
    
    data <- data %>%
      mutate(across(everything(), as.character))
    
    residence_type <- if (
      substr(prefix, 1, 1) == "U"
    ) "Urban" else "Rural"
    
    data$Residence <- rep(
      residence_type,
      nrow(data)
    )
    
    data
  })
  
  bind_rows(tables)
}

filter_region <- function(data, region) {
  
  if (region == "Tehran") {
    
    data <- data %>%
      filter(substr(Address, 2, 3) == "23")
  }
  
  data
}

household_keys <- c("Address", "Residence")


build_national_income <- function(
    CON,
    urban,
    rural
) {
  

  DF1 <- bind_rows(
    read_original(CON, urban, "P4S01"),
    read_original(CON, rural, "P4S01")
  ) %>%
    mutate(
      Income = original_to_num(DYCOL15)
    ) %>%
    select(Address, Income)
  
  
  DF2 <- bind_rows(
    read_original(CON, urban, "P4S02"),
    read_original(CON, rural, "P4S02")
  ) %>%
    mutate(
      Income = original_to_num(DYCOL15)
    ) %>%
    select(Address, Income)
  
  DF3 <- bind_rows(
    read_original(CON, urban, "P4S03"),
    read_original(CON, rural, "P4S03")
  ) %>%
    pivot_longer(
      cols = starts_with("DYCOL"),
      names_to = "TYPE",
      values_to = "Income"
    ) %>%
    mutate(
      Income = original_to_num(Income)
    ) %>%
    select(Address, Income)
  
  
  INCOME_TOTAL <- bind_rows(
    DF1, DF2, DF3
  ) %>%
    filter(!is.na(Income)) %>%
    group_by(Address) %>%
    summarise(
      TOTALINCOME = sum(Income),
      .groups = "drop"
    )
  
  DEDUCTION <- bind_rows(
    read_original(CON, urban, "P4S04"),
    read_original(CON, rural, "P4S04")
  ) %>%
    mutate(
      DED = original_to_num(DYCOL05)
    ) %>%
    filter(!is.na(DED)) %>%
    group_by(Address) %>%
    summarise(
      TOTALDEDUCT = sum(DED),
      .groups = "drop"
    )
  
  
  urban_p1 <- read_original(
    CON, urban, "P1"
  )
  
  rural_p1 <- read_original(
    CON, rural, "P1"
  )
  
  common_ids <- intersect(
    na.omit(unique(urban_p1$Address)),
    na.omit(unique(rural_p1$Address))
  )
  
  if (length(common_ids) > 0) {
    stop(
      "Urban and rural household IDs overlap."
    )
  }
  
  HHSIZE <- bind_rows(
    urban_p1,
    rural_p1
  ) %>%
    mutate(
      HHSIZE = original_to_num(DYCOL01)
    ) %>%
    filter(HHSIZE > 0) %>%
    select(Address, HHSIZE)
  
  WEIGHTS <- bind_rows(
    read_original(CON, urban, "Data"),
    read_original(CON, rural, "Data")
  ) %>%
    mutate(
      weight = original_to_num(weight)
    ) %>%
    filter(weight > 0) %>%
    select(Address, weight)
  
  DATA <- INCOME_TOTAL %>%
    left_join(
      DEDUCTION,
      by = "Address"
    ) %>%
    left_join(
      HHSIZE,
      by = "Address"
    ) %>%
    inner_join(
      WEIGHTS,
      by = "Address"
    ) %>%
    mutate(
      TOTALDEDUCT = ifelse(
        is.na(TOTALDEDUCT),
        0,
        TOTALDEDUCT
      ),
      NETINCOME = TOTALINCOME - TOTALDEDUCT,
      INC_PC = NETINCOME / HHSIZE
    ) %>%
    filter(is.finite(INC_PC))
  
  if (nrow(DATA) == 0) {
    stop("No valid national income observations.")
  }
  
  
  make_decile <- function(x, w) {
    
    o <- order(x)
    
    x <- x[o]
    w <- w[o]
    
    cdf <- cumsum(w) / sum(w)
    
    cut(
      cdf,
      breaks = seq(0, 1, 0.1),
      include.lowest = TRUE,
      labels = FALSE
    )
  }
  
  DATA$DECILE <- make_decile(
    DATA$INC_PC,
    DATA$weight
  )
  
  
  DATA <- DATA %>%
    mutate(TARGET = DECILE <= 7)
  
  
  COVERAGE_POP <-
    100 * sum(DATA$weight[DATA$TARGET]) /
    sum(DATA$weight)
  
  COVERAGE_HH <-
    100 * mean(DATA$TARGET)
  
  cat(
    "\nNational income observations:",
    nrow(DATA),
    "\nUnique household addresses:",
    n_distinct(DATA$Address),
    "\nTarget observations:",
    sum(DATA$TARGET),
    "\nNational income target:",
    sprintf("%.2f", COVERAGE_HH),
    "\n"
  )
  
  list(
    data = DATA,
    coverage_pop = COVERAGE_POP,
    coverage_hh = COVERAGE_HH
  )
}


build_income_data <- function(
    CON,
    prefixes,
    region
) {
  
  DF1 <- read_table(
    CON, prefixes, "P4S01", "DYCOL15"
  ) %>%
    mutate(Income = to_num(DYCOL15)) %>%
    select(Address, Residence, Income)
  
  DF2 <- read_table(
    CON, prefixes, "P4S02", "DYCOL15"
  ) %>%
    mutate(Income = to_num(DYCOL15)) %>%
    select(Address, Residence, Income)
  
  DF3 <- read_table(
    CON, prefixes, "P4S03"
  ) %>%
    pivot_longer(
      cols = starts_with("DYCOL"),
      names_to = "TYPE",
      values_to = "Income"
    ) %>%
    mutate(Income = to_num(Income)) %>%
    select(Address, Residence, Income)
  
  INCOME_TOTAL <- bind_rows(
    DF1, DF2, DF3
  ) %>%
    filter(!is.na(Income)) %>%
    group_by(Address, Residence) %>%
    summarise(
      TOTALINCOME = sum(Income),
      .groups = "drop"
    )
  
  DEDUCTION <- read_table(
    CON, prefixes, "P4S04", "DYCOL05"
  ) %>%
    mutate(DED = to_num(DYCOL05)) %>%
    filter(!is.na(DED)) %>%
    group_by(Address, Residence) %>%
    summarise(
      TOTALDEDUCT = sum(DED),
      .groups = "drop"
    )
  
  HHSIZE <- read_table(
    CON, prefixes, "P1", "DYCOL01"
  ) %>%
    mutate(HHSIZE = to_num(DYCOL01)) %>%
    filter(HHSIZE > 0) %>%
    select(Address, Residence, HHSIZE)
  
  WEIGHTS <- read_table(
    CON, prefixes, "Data", "weight"
  ) %>%
    mutate(weight = to_num(weight)) %>%
    filter(weight > 0) %>%
    select(Address, Residence, weight)
  
  DATA <- INCOME_TOTAL %>%
    left_join(
      DEDUCTION,
      by = household_keys
    ) %>%
    left_join(
      HHSIZE,
      by = household_keys
    ) %>%
    inner_join(
      WEIGHTS,
      by = household_keys
    ) %>%
    mutate(
      TOTALDEDUCT = replace_na(TOTALDEDUCT, 0),
      NETINCOME = TOTALINCOME - TOTALDEDUCT,
      INC_PC = NETINCOME / HHSIZE
    ) %>%
    filter(is.finite(INC_PC))
  
  DATA <- filter_region(DATA, region)
  
  if (nrow(DATA) == 0) {
    stop(paste(
      "No valid income observations:",
      region
    ))
  }
  
  make_decile <- function(x, w) {
    
    o <- order(x)
    
    x <- x[o]
    w <- w[o]
    
    cdf <- cumsum(w) / sum(w)
    
    cut(
      cdf,
      breaks = seq(0, 1, 0.1),
      include.lowest = TRUE,
      labels = FALSE
    )
  }
  
  DATA$DECILE <- make_decile(
    DATA$INC_PC,
    DATA$weight
  )
  
  DATA <- DATA %>%
    mutate(TARGET = DECILE <= 7)
  
  COVERAGE_POP <-
    100 * sum(DATA$weight[DATA$TARGET]) /
    sum(DATA$weight)
  
  COVERAGE_HH <-
    100 * mean(DATA$TARGET)
  
  list(
    data = DATA,
    coverage_pop = COVERAGE_POP,
    coverage_hh = COVERAGE_HH
  )
}


build_expenditure_data <- function(
    CON,
    prefixes,
    region
) {
  
  expenditure_columns <- c(
    "01" = "DYCOL06",
    "02" = "DYCOL06",
    "03" = "DYCOL03",
    "04" = "DYCOL04",
    "05" = "DYCOL03",
    "06" = "DYCOL03",
    "07" = "DYCOL03",
    "08" = "DYCOL03",
    "09" = "DYCOL03",
    "10" = "DYCOL03",
    "11" = "DYCOL03",
    "12" = "DYCOL03"
  )
  
  expenditure_tables <- lapply(
    names(expenditure_columns),
    function(section) {
      
      expense_column <-
        expenditure_columns[[section]]
      
      read_table(
        CON,
        prefixes,
        paste0("P3S", section),
        expense_column
      ) %>%
        mutate(
          EXP = to_num(.data[[expense_column]])
        ) %>%
        select(Address, Residence, EXP)
    }
  )
  
  expenditure_13 <- read_table(
    CON,
    prefixes,
    "P3S13",
    c("DYCOL05", "DYCOL06")
  ) %>%
    mutate(
      EXP = to_num(DYCOL05) -
        to_num(DYCOL06)
    ) %>%
    select(Address, Residence, EXP)
  
  DF <- bind_rows(
    bind_rows(expenditure_tables),
    expenditure_13
  )
  
  DATA <- DF %>%
    filter(!is.na(EXP)) %>%
    group_by(Address, Residence) %>%
    summarise(
      TOTAL_EXP = sum(EXP),
      .groups = "drop"
    )
  
  DATA <- filter_region(DATA, region)
  
  HHSIZE <- read_table(
    CON, prefixes, "P1", "DYCOL01"
  ) %>%
    mutate(HHSIZE = to_num(DYCOL01)) %>%
    select(Address, Residence, HHSIZE) %>%
    filter(HHSIZE > 0)
  
  WEIGHT <- read_table(
    CON, prefixes, "Data", "weight"
  ) %>%
    mutate(weight = to_num(weight)) %>%
    select(Address, Residence, weight) %>%
    filter(weight > 0)
  
  DATA_FINAL <- DATA %>%
    inner_join(
      HHSIZE,
      by = household_keys
    ) %>%
    inner_join(
      WEIGHT,
      by = household_keys
    ) %>%
    mutate(
      EXP_PER_CAPITA = TOTAL_EXP / HHSIZE
    ) %>%
    filter(is.finite(EXP_PER_CAPITA))
  
  if (nrow(DATA_FINAL) == 0) {
    stop(paste(
      "No valid expenditure observations:",
      region
    ))
  }
  
  DATA_FINAL <- DATA_FINAL %>%
    arrange(EXP_PER_CAPITA) %>%
    mutate(
      cum_pop = cumsum(weight),
      total_pop = sum(weight),
      p = cum_pop / total_pop
    )
  
  DATA_FINAL$DECILE <- cut(
    DATA_FINAL$p,
    breaks = seq(0, 1, 0.1),
    include.lowest = TRUE,
    labels = 1:10
  )
  
  DATA_FINAL$DECILE <-
    as.numeric(DATA_FINAL$DECILE)
  
  DATA_FINAL <- DATA_FINAL %>%
    mutate(TARGET = DECILE <= 7)
  
  COVERAGE_POP <-
    100 * sum(
      DATA_FINAL$weight[DATA_FINAL$TARGET]
    ) / sum(DATA_FINAL$weight)
  
  COVERAGE_HH <-
    100 * mean(DATA_FINAL$TARGET)
  
  RESULT <- DATA_FINAL %>%
    select(
      Address,
      Residence,
      TOTAL_EXP,
      HHSIZE,
      EXP_PER_CAPITA,
      weight,
      DECILE,
      TARGET
    )
  
  list(
    data = RESULT,
    coverage_pop = COVERAGE_POP,
    coverage_hh = COVERAGE_HH
  )
}

# ============================================================
# PART III
# EDUCATION AND CHILDCARE BURDEN
# Previously matched calculation retained.
# ============================================================

target_codes <- c(
  "124113",
  "095111","095112","095113","095114","095115",
  "095121","095125",
  "101111","101112","101113","101114","101115",
  "102111","102112","102113","102114",
  "102211","102212","102213","102214","102215",
  "103111","103112","103113","103114","103115","103116",
  "104111","104112","104113","104114","104115",
  "105111","105112","105113","105114","105115"
)

build_education_data <- function(
    CON,
    urban,
    rural
) {
  
  u_p1 <- read_original(CON, urban, "P1")
  r_p1 <- read_original(CON, rural, "P1")
  
  u_p3 <- read_original(CON, urban, "P3S13")
  r_p3 <- read_original(CON, rural, "P3S13")
  
  u_p4s01 <- read_original(CON, urban, "P4S01")
  r_p4s01 <- read_original(CON, rural, "P4S01")
  
  u_p4s02 <- read_original(CON, urban, "P4S02")
  r_p4s02 <- read_original(CON, rural, "P4S02")
  
  u_w <- read_original(CON, urban, "Data")
  r_w <- read_original(CON, rural, "Data")
  
  # Urban and rural data
  
  p1 <- bind_rows(u_p1, r_p1)
  
  p3 <- bind_rows(u_p3, r_p3)
  
  p4 <- bind_rows(
    u_p4s01,
    r_p4s01,
    u_p4s02,
    r_p4s02
  )
  
  w <- bind_rows(u_w, r_w)
  
  # Clean identifiers
  
  p1$Address <- clean(p1$Address)
  p3$Address <- clean(p3$Address)
  p4$Address <- clean(p4$Address)
  w$Address  <- clean(w$Address)
  
  p3$DYCOL01 <- clean(p3$DYCOL01)
  
  # Education and childcare expenditure
  
  edu_care <- p3 %>%
    mutate(
      DYCOL05 = as.numeric(DYCOL05),
      DYCOL06 = as.numeric(DYCOL06),
      cost = replace_na(DYCOL05, 0) -
        replace_na(DYCOL06, 0)
    ) %>%
    filter(DYCOL01 %in% target_codes) %>%
    group_by(Address) %>%
    summarise(
      edu_care_total = sum(
        cost,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  
  # Income
  
  income <- p4 %>%
    mutate(
      DYCOL15 = as.numeric(DYCOL15)
    ) %>%
    group_by(Address) %>%
    summarise(
      income_total = sum(
        DYCOL15,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  
  # Survey weights
  
  weight <- w %>%
    mutate(
      weight = as.numeric(weight)
    ) %>%
    group_by(Address) %>%
    summarise(
      weight = first(weight[!is.na(weight)]),
      .groups = "drop"
    )
  
  # Merge
  
  final_data <- income %>%
    full_join(
      edu_care,
      by = "Address"
    ) %>%
    left_join(
      weight,
      by = "Address"
    ) %>%
    mutate(
      edu_care_total = replace_na(
        edu_care_total, 0
      ),
      income_total = replace_na(
        income_total, 0
      ),
      weight = replace_na(
        weight, 0
      )
    )
  
  total_iran <- nrow(final_data)
  
  total_tehran <- sum(
    substr(final_data$Address, 2, 3) == "23",
    na.rm = TRUE
  )
  
  final_data <- final_data %>%
    filter(
      is.finite(income_total),
      is.finite(edu_care_total),
      is.finite(weight),
      income_total > 0,
      edu_care_total != 0,
      weight > 0
    ) %>%
    mutate(
      edu_care_burden_pct =
        (edu_care_total / income_total) * 100
    ) %>%
    filter(
      is.finite(edu_care_burden_pct)
    )
  
  # Iran: positive education expenditure
  # Historical replication condition
  
  final_iran <- final_data %>%
    filter(edu_care_total > 0)
  
  if (nrow(final_iran) == 0) {
    stop("No eligible Iranian households.")
  }
  
  index_iran <- weighted.mean(
    final_iran$edu_care_burden_pct,
    w = final_iran$weight,
    na.rm = TRUE
  )
  
  # Tehran Province: urban and rural
  # Non-zero expenditure
  
  final_tehran <- final_data %>%
    filter(
      substr(Address, 2, 3) == "23"
    )
  
  if (nrow(final_tehran) == 0) {
    stop("No eligible Tehran households.")
  }
  
  index_tehran <- weighted.mean(
    final_tehran$edu_care_burden_pct,
    w = final_tehran$weight,
    na.rm = TRUE
  )
  
  # Diagnostics
  
  urban_tehran_ids <- unique(
    clean(u_p1$Address)[
      which(
        substr(
          clean(u_p1$Address),
          2, 3
        ) == "23"
      )
    ]
  )
  
  rural_tehran_ids <- unique(
    clean(r_p1$Address)[
      which(
        substr(
          clean(r_p1$Address),
          2, 3
        ) == "23"
      )
    ]
  )
  
  urban_eligible <- sum(
    final_tehran$Address %in%
      urban_tehran_ids
  )
  
  rural_eligible <- sum(
    final_tehran$Address %in%
      rural_tehran_ids
  )
  
  negative_iran <- sum(
    final_data$edu_care_total < 0
  )
  
  negative_tehran <- sum(
    final_tehran$edu_care_total < 0
  )
  
  iran_nonzero_index <- weighted.mean(
    final_data$edu_care_burden_pct,
    w = final_data$weight,
    na.rm = TRUE
  )
  
  tehran_positive <- final_tehran %>%
    filter(edu_care_total > 0)
  
  tehran_positive_index <- if (
    nrow(tehran_positive) > 0
  ) {
    weighted.mean(
      tehran_positive$edu_care_burden_pct,
      w = tehran_positive$weight,
      na.rm = TRUE
    )
  } else {
    NA_real_
  }
  
  cat(
    "\nIran eligible households:",
    nrow(final_iran),
    "\nTehran eligible households:",
    nrow(final_tehran),
    "\nIran education burden:",
    sprintf("%.2f", index_iran),
    "\nTehran education burden:",
    sprintf("%.2f", index_tehran),
    "\n"
  )
  
  list(
    Iran = list(
      data = final_iran,
      final_index = index_iran,
      total_households = total_iran,
      eligible_households = nrow(final_iran)
    ),
    Tehran = list(
      data = final_tehran,
      final_index = index_tehran,
      total_households = total_tehran,
      eligible_households = nrow(final_tehran)
    ),
    diagnostics = data.frame(
      Urban_Tehran_Eligible = urban_eligible,
      Rural_Tehran_Eligible = rural_eligible,
      Iran_Negative_Expenditure = negative_iran,
      Tehran_Negative_Expenditure = negative_tehran,
      Iran_Nonzero_Alternative = iran_nonzero_index,
      Tehran_Positive_Alternative = tehran_positive_index
    )
  )
}


analyse_year <- function(year) {
  
  cat(
    "\n========================================\n",
    "PROCESSING YEAR:", year,
    "\n========================================\n"
  )
  
  urban <- urban_prefixes[[as.character(year)]]
  rural <- rural_prefixes[[as.character(year)]]
  
  national_prefixes <- c(urban, rural)
  
  # Historical Tehran income and expenditure scope
  
  tehran_prefixes <- urban
  
  CON <- dbConnect(
    odbc::odbc(),
    .connection_string = paste0(
      "Driver={Microsoft Access Driver (*.mdb, *.accdb)};",
      "DBQ=",
      db_files[[as.character(year)]],
      ";"
    )
  )
  
  on.exit(
    dbDisconnect(CON),
    add = TRUE
  )
  
  # National income: direct original calculation
  
  cat("\nProcessing national income...\n")
  
  INCOME_IRAN <- build_national_income(
    CON,
    urban,
    rural
  )
  
  # Tehran income: unchanged
  
  cat("\nProcessing Tehran income...\n")
  
  INCOME_TEHRAN <- build_income_data(
    CON,
    tehran_prefixes,
    "Tehran"
  )
  
  # National expenditure
  
  cat("\nProcessing national expenditure...\n")
  
  EXPENDITURE_IRAN <- build_expenditure_data(
    CON,
    national_prefixes,
    "Iran"
  )
  
  # Tehran expenditure
  
  cat("\nProcessing Tehran expenditure...\n")
  
  EXPENDITURE_TEHRAN <- build_expenditure_data(
    CON,
    tehran_prefixes,
    "Tehran"
  )
  
  # Education and childcare
  
  cat("\nProcessing education and childcare...\n")
  
  EDUCATION <- build_education_data(
    CON,
    urban,
    rural
  )
  
  EDUCATION_IRAN <- EDUCATION$Iran
  EDUCATION_TEHRAN <- EDUCATION$Tehran
  
  # Annual summary
  
  SUMMARY <- data.frame(
    
    Year = year,
    
    Gregorian_Year = year + 621,
    
    Iran_Income_Observations =
      nrow(INCOME_IRAN$data),
    
    Tehran_Income_Observations =
      nrow(INCOME_TEHRAN$data),
    
    Iran_Income_Weighted_Target =
      INCOME_IRAN$coverage_pop,
    
    Tehran_Income_Weighted_Target =
      INCOME_TEHRAN$coverage_pop,
    
    Iran_Income_Unweighted_Target =
      INCOME_IRAN$coverage_hh,
    
    Tehran_Income_Unweighted_Target =
      INCOME_TEHRAN$coverage_hh,
    
    Iran_Expenditure_Observations =
      nrow(EXPENDITURE_IRAN$data),
    
    Tehran_Expenditure_Observations =
      nrow(EXPENDITURE_TEHRAN$data),
    
    Iran_Expenditure_Weighted_Target =
      EXPENDITURE_IRAN$coverage_pop,
    
    Tehran_Expenditure_Weighted_Target =
      EXPENDITURE_TEHRAN$coverage_pop,
    
    Iran_Expenditure_Unweighted_Target =
      EXPENDITURE_IRAN$coverage_hh,
    
    Tehran_Expenditure_Unweighted_Target =
      EXPENDITURE_TEHRAN$coverage_hh,
    
    Iran_Education_Total_Households =
      EDUCATION_IRAN$total_households,
    
    Tehran_Education_Total_Households =
      EDUCATION_TEHRAN$total_households,
    
    Iran_Education_Valid_Households =
      EDUCATION_IRAN$eligible_households,
    
    Tehran_Education_Valid_Households =
      EDUCATION_TEHRAN$eligible_households,
    
    Iran_Education_Childcare_Burden =
      EDUCATION_IRAN$final_index,
    
    Tehran_Education_Childcare_Burden =
      EDUCATION_TEHRAN$final_index
  )
  
  SUMMARY <- bind_cols(
    SUMMARY,
    EDUCATION$diagnostics
  )
  
  print(
    SUMMARY %>%
      select(
        Year,
        Iran_Education_Childcare_Burden,
        Tehran_Education_Childcare_Burden,
        Iran_Income_Unweighted_Target,
        Tehran_Income_Unweighted_Target
      ) %>%
      mutate(across(-Year, ~ sprintf("%.2f", .x))),
    row.names = FALSE
  )
  
  # Save household-level data locally.
  # These files must not be published publicly.
  
  year_dir <- file.path(
    output_dir,
    as.character(year)
  )
  
  dir.create(
    year_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  write.xlsx(
    list(
      Income_Iran = INCOME_IRAN$data,
      Income_Tehran = INCOME_TEHRAN$data,
      Expenditure_Iran = EXPENDITURE_IRAN$data,
      Expenditure_Tehran = EXPENDITURE_TEHRAN$data,
      Education_Iran = EDUCATION_IRAN$data,
      Education_Tehran = EDUCATION_TEHRAN$data,
      Annual_Summary = SUMMARY
    ),
    file.path(
      year_dir,
      paste0("HIES_Analysis_", year, ".xlsx")
    ),
    overwrite = TRUE
  )
  
  SUMMARY
}


results <- list()

execution_log <- data.frame(
  Year = integer(),
  Status = character(),
  Message = character()
)

for (year in years) {
  
  result <- tryCatch(
    analyse_year(year),
    error = function(e) e
  )
  
  if (inherits(result, "error")) {
    
    execution_log <- bind_rows(
      execution_log,
      data.frame(
        Year = year,
        Status = "Failed",
        Message = conditionMessage(result)
      )
    )
    
    message(
      "ERROR IN YEAR ",
      year, ": ",
      conditionMessage(result)
    )
    
  } else {
    
    results[[as.character(year)]] <- result
    
    execution_log <- bind_rows(
      execution_log,
      data.frame(
        Year = year,
        Status = "Success",
        Message = "Analysis completed"
      )
    )
  }
}

write.xlsx(
  execution_log,
  file.path(
    output_dir,
    "Execution_Log.xlsx"
  ),
  overwrite = TRUE
)

print(execution_log)

if (length(results) == 0) {
  stop(
    "No year completed. Check Execution_Log.xlsx."
  )
}


FINAL_RESULTS <- bind_rows(results) %>%
  arrange(Year)

INCOME_RESULTS <- FINAL_RESULTS %>%
  select(
    Year,
    Gregorian_Year,
    Iran_Income_Observations,
    Tehran_Income_Observations,
    Iran_Income_Weighted_Target,
    Tehran_Income_Weighted_Target,
    Iran_Income_Unweighted_Target,
    Tehran_Income_Unweighted_Target
  )

EXPENDITURE_RESULTS <- FINAL_RESULTS %>%
  select(
    Year,
    Gregorian_Year,
    Iran_Expenditure_Observations,
    Tehran_Expenditure_Observations,
    Iran_Expenditure_Weighted_Target,
    Tehran_Expenditure_Weighted_Target,
    Iran_Expenditure_Unweighted_Target,
    Tehran_Expenditure_Unweighted_Target
  )

EDUCATION_RESULTS <- FINAL_RESULTS %>%
  select(
    Year,
    Gregorian_Year,
    Iran_Education_Total_Households,
    Tehran_Education_Total_Households,
    Iran_Education_Valid_Households,
    Tehran_Education_Valid_Households,
    Iran_Education_Childcare_Burden,
    Tehran_Education_Childcare_Burden
  )

EDUCATION_DIAGNOSTICS <- FINAL_RESULTS %>%
  select(
    Year,
    Urban_Tehran_Eligible,
    Rural_Tehran_Eligible,
    Iran_Negative_Expenditure,
    Tehran_Negative_Expenditure,
    Iran_Nonzero_Alternative,
    Tehran_Positive_Alternative
  )

FINAL_INDICATORS <- FINAL_RESULTS %>%
  select(
    Year,
    Iran_Education_Childcare_Burden,
    Tehran_Education_Childcare_Burden,
    Iran_Income_Unweighted_Target,
    Tehran_Income_Unweighted_Target
  )


REFERENCE_RESULTS <- data.frame(
  
  Year = 1399:1403,
  
  Original_Iran_Education = c(
    3.411448,
    2.506230,
    2.523545,
    2.577592,
    2.696153
  ),
  
  Original_Tehran_Education = c(
    5.595188,
    3.826600,
    4.054514,
    3.688168,
    4.388698
  ),
  
  Original_Iran_Income_Target = c(
    76.78150,
    77.16812,
    76.18487,
    76.43278,
    75.92943
  ),
  
  Original_Tehran_Income_Target = c(
    71.66252,
    72.12730,
    72.33620,
    72.96986,
    72.43187
  )
)



options(repos = c(CRAN = "https://cloud.r-project.org"))

packages <- c("rmarkdown", "knitr")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
  }
}

library(rmarkdown)
library(knitr)


packages <- c("ggplot2", "dplyr", "tidyr", "knitr", "scales")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(ggplot2)
library(dplyr)
library(tidyr)
library(knitr)
library(scales)

# RESEARCH OVERVIEW

cat("
RESEARCH OVERVIEW

This project examines selected economic indicators of
household welfare within the framework of family-friendly
urban development.

Using annual Household Income and Expenditure Survey
(HIES) microdata from 2020 to 2024, the analysis compares
household income, expenditure, and the financial burden
of education and childcare in Iran and Tehran.

The analytical workflow includes:

- Extraction of household-level survey data.
- Data cleaning and transformation.
- Integration of income and expenditure records.
- Income and expenditure decile classification.
- Survey-weighted estimation of education and childcare burden.
- Comparative and temporal analysis.
- Statistical visualisation.

")


stopifnot(
  exists("FINAL_RESULTS"),
  all(1399:1403 %in% FINAL_RESULTS$Year)
)

format_2dp <- function(x) {
  sprintf("%.2f", x)
}

plot_dir <- file.path(
  output_dir,
  "GitHub_Visualisations"
)

dir.create(
  plot_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

region_colours <- c(
  "Iran" = "#264653",
  "Tehran" = "#C47B46"
)

research_theme <- theme_minimal(
  base_size = 13
) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 17,
      colour = "#203040"
    ),
    plot.subtitle = element_text(
      size = 11,
      colour = "#64748B"
    ),
    axis.title = element_text(
      face = "bold",
      size = 12
    ),
    axis.text = element_text(
      colour = "#334155"
    ),
    legend.position = "top",
    legend.title = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.caption = element_text(
      size = 9,
      colour = "#64748B",
      hjust = 0
    ),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.margin = margin(20, 25, 20, 20)
  )


# FINAL RESULTS TABLE


PUBLIC_RESULTS <- FINAL_RESULTS %>%
  arrange(Year) %>%
  transmute(
    Year = Gregorian_Year,
    Iran_Income =
      Iran_Income_Unweighted_Target,
    Tehran_Income =
      Tehran_Income_Unweighted_Target,
    Iran_Education =
      Iran_Education_Childcare_Burden,
    Tehran_Education =
      Tehran_Education_Childcare_Burden
  )

DISPLAY_RESULTS <- PUBLIC_RESULTS %>%
  mutate(
    across(
      -Year,
      format_2dp
    )
  )

names(DISPLAY_RESULTS) <- c(
  "Year",
  "Iran: Income Target (%)",
  "Tehran: Income Target (%)",
  "Iran: Education Burden (%)",
  "Tehran: Education Burden (%)"
)

cat("\nTABLE 1. SUMMARY OF ECONOMIC INDICATORS\n")

print(
  knitr::kable(
    DISPLAY_RESULTS,
    format = "pipe",
    align = "c"
  )
)


# INCOME ANALYSIS

cat("
INCOME ANALYSIS

Household income records were extracted from the relevant
sections of the Household Income and Expenditure Survey.

Income components were aggregated, deductions were
subtracted, and per capita income was calculated.

Households were classified into income deciles using
survey weights. The first seven deciles constituted
the target group for the historical income indicator.

The analysis compares the resulting indicator across
Iran and Tehran over five consecutive survey years.

")

INCOME_PLOT_DATA <- PUBLIC_RESULTS %>%
  select(
    Year,
    Iran = Iran_Income,
    Tehran = Tehran_Income
  ) %>%
  pivot_longer(
    cols = -Year,
    names_to = "Region",
    values_to = "Indicator"
  )


# FIGURE 1
# INCOME TARGET INDICATOR


figure_1 <- ggplot(
  INCOME_PLOT_DATA,
  aes(
    x = Year,
    y = Indicator,
    colour = Region,
    group = Region
  )
) +
  geom_line(
    linewidth = 1.25
  ) +
  geom_point(
    size = 3.5
  ) +
  geom_text(
    aes(
      label = format_2dp(Indicator)
    ),
    vjust = -1.15,
    size = 3.8,
    show.legend = FALSE
  ) +
  scale_colour_manual(
    values = region_colours
  ) +
  scale_x_continuous(
    breaks = 2020:2024
  ) +
  scale_y_continuous(
    labels = label_number(
      accuracy = 0.01,
      suffix = "%"
    ),
    expand = expansion(
      mult = c(0.15, 0.20)
    )
  ) +
  labs(
    title = "Income-Based Target Group Indicator",
    subtitle = "Comparison between Iran and Tehran, 2020-2024",
    x = "Survey year",
    y = "Indicator (%)",
    caption = paste(
      "Source: Author's calculations using HIES microdata.",
      "Tehran income analysis covers urban households."
    )
  ) +
  research_theme

print(figure_1)

ggsave(
  filename = file.path(
    plot_dir,
    "01_Income_Target_Indicator.png"
  ),
  plot = figure_1,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)


# 6. INTERPRETATION OF INCOME RESULTS

income_2020 <- PUBLIC_RESULTS %>%
  filter(Year == 2020)

income_2021 <- PUBLIC_RESULTS %>%
  filter(Year == 2021)

income_2023 <- PUBLIC_RESULTS %>%
  filter(Year == 2023)

income_2024 <- PUBLIC_RESULTS %>%
  filter(Year == 2024)

gap_2020 <-
  income_2020$Iran_Income -
  income_2020$Tehran_Income

gap_2024 <-
  income_2024$Iran_Income -
  income_2024$Tehran_Income

cat(sprintf("
INTERPRETATION OF FIGURE 1

Throughout the study period, the national income-based
target group indicator remained higher than that of Tehran.

In Tehran, the indicator increased from %.2f%% in 2020
to %.2f%% in 2023, before declining slightly to %.2f%%
in 2024.

At the national level, the indicator increased from
%.2f%% in 2020 to a peak of %.2f%% in 2021, before
declining to %.2f%% in 2024.

Although Tehran consistently recorded a lower indicator
than the national average, the gap narrowed over the
study period, from %.2f percentage points in 2020
to %.2f percentage points in 2024.

The national indicator followed a generally downward
trajectory after 2021, whereas Tehran experienced
an improvement until 2023, followed by a modest decline.

",
            income_2020$Tehran_Income,
            income_2023$Tehran_Income,
            income_2024$Tehran_Income,
            income_2020$Iran_Income,
            income_2021$Iran_Income,
            income_2024$Iran_Income,
            gap_2020,
            gap_2024
))

# EXPENDITURE ANALYSIS

cat("
HOUSEHOLD EXPENDITURE ANALYSIS

Household expenditure records were extracted from
the relevant expenditure sections of the annual surveys.

Expenditure components were aggregated at the household
level and divided by household size to obtain per capita
expenditure.

Survey weights were incorporated into expenditure-based
decile classification.

The first seven expenditure deciles were identified
as the target group.

")

EXPENDITURE_TABLE <- FINAL_RESULTS %>%
  arrange(Year) %>%
  transmute(
    Year = Gregorian_Year,
    Iran_Weighted =
      Iran_Expenditure_Weighted_Target,
    Tehran_Weighted =
      Tehran_Expenditure_Weighted_Target,
    Iran_Unweighted =
      Iran_Expenditure_Unweighted_Target,
    Tehran_Unweighted =
      Tehran_Expenditure_Unweighted_Target
  )



cat("\nTABLE 2. EXPENDITURE-BASED TARGET INDICATORS\n")

EXPENDITURE_DISPLAY <- EXPENDITURE_TABLE %>%
  mutate(across(-Year, ~ sprintf("%.2f", .x)))
print(
  knitr::kable(
    EXPENDITURE_DISPLAY,
    format = "pipe",
    align = "c"
  )
)

# EDUCATION AND CHILDCARE BURDEN

cat("
EDUCATION AND CHILDCARE BURDEN

The education and childcare burden indicator measures
the proportion of annual household income allocated
to education and childcare expenditure.

At the household level, the indicator is calculated as:

Education and childcare burden (%) =
100 * Annual education and childcare expenditure /
Annual household income

The aggregate indicator is calculated as a survey-weighted
mean of household-level expenditure-to-income ratios.

The analysis focuses on households with positive income
and qualifying education and childcare expenditure.

Both urban and rural households are included in the
national and Tehran Province estimates.

")

EDUCATION_PLOT_DATA <- PUBLIC_RESULTS %>%
  select(
    Year,
    Iran = Iran_Education,
    Tehran = Tehran_Education
  ) %>%
  pivot_longer(
    cols = -Year,
    names_to = "Region",
    values_to = "Burden"
  )


# FIGURE 2
# EDUCATION AND CHILDCARE BURDEN


figure_2 <- ggplot(
  EDUCATION_PLOT_DATA,
  aes(
    x = Year,
    y = Burden,
    colour = Region,
    group = Region
  )
) +
  geom_line(
    linewidth = 1.25
  ) +
  geom_point(
    size = 3.5
  ) +
  geom_text(
    aes(
      label = format_2dp(Burden)
    ),
    vjust = -1.15,
    size = 3.8,
    show.legend = FALSE
  ) +
  scale_colour_manual(
    values = region_colours
  ) +
  scale_x_continuous(
    breaks = 2020:2024
  ) +
  scale_y_continuous(
    labels = label_number(
      accuracy = 0.01,
      suffix = "%"
    ),
    expand = expansion(
      mult = c(0.15, 0.20)
    )
  ) +
  labs(
    title = "Education and Childcare Expenditure Burden",
    subtitle = "Comparison between Iran and Tehran Province, 2020-2024",
    x = "Survey year",
    y = "Share of household income (%)",
    caption = paste(
      "Source: Author's calculations using HIES microdata.",
      "Survey-weighted household-level ratios."
    )
  ) +
  research_theme

print(figure_2)

ggsave(
  filename = file.path(
    plot_dir,
    "02_Education_Childcare_Burden.png"
  ),
  plot = figure_2,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)


# INTERPRETATION OF EDUCATION AND CHILDCARE RESULTS


edu_2020 <- PUBLIC_RESULTS %>%
  filter(Year == 2020)

edu_2021 <- PUBLIC_RESULTS %>%
  filter(Year == 2021)

edu_2022 <- PUBLIC_RESULTS %>%
  filter(Year == 2022)

edu_2024 <- PUBLIC_RESULTS %>%
  filter(Year == 2024)

education_gaps <-
  PUBLIC_RESULTS$Tehran_Education -
  PUBLIC_RESULTS$Iran_Education

cat(sprintf("
INTERPRETATION OF FIGURE 2

The education and childcare expenditure burden was
consistently higher in Tehran Province than at the
national level throughout the study period.

In Tehran, the indicator declined substantially from
%.2f%% in 2020 to %.2f%% in 2021, before recovering
to %.2f%% in 2024.

At the national level, the corresponding indicator
declined from %.2f%% in 2020 to %.2f%% in 2021
and %.2f%% in 2022, before increasing to %.2f%%
in 2024.

The highest recorded burden occurred in Tehran in 2020,
while the lowest national values were observed in
2021 and 2022.

The difference between Tehran and the national average
ranged from %.2f to %.2f percentage points.

These findings indicate that households in Tehran
allocated a greater proportion of their income to
education and childcare expenditure than households
at the national level.

Following the substantial decline in 2021, the subsequent
recovery in the indicator may reflect rising education
and childcare costs or a deterioration in household
purchasing power.

The decline observed in 2021 may also be associated
with the COVID-19 pandemic, during which the expansion
of online education potentially reduced certain
education-related expenses.

These explanations represent possible interpretations
rather than empirically established causal relationships.

",
            edu_2020$Tehran_Education,
            edu_2021$Tehran_Education,
            edu_2024$Tehran_Education,
            edu_2020$Iran_Education,
            edu_2021$Iran_Education,
            edu_2022$Iran_Education,
            edu_2024$Iran_Education,
            min(education_gaps),
            max(education_gaps)
))


# METHODOLOGICAL LIMITATIONS


cat("
METHODOLOGICAL LIMITATIONS

This notebook reproduces the historical analytical
workflow used in the research project.

The income-based target group indicator identifies
observations assigned to the first seven income deciles.
It does not independently establish whether households
actually received social assistance.

The original income decile assignment procedure is
retained for historical replication and requires
further validation before substantive policy conclusions
can be drawn.

The Tehran income and expenditure analysis covers
urban households, whereas the education and childcare
analysis includes both urban and rural households.

The historical education expenditure eligibility
conditions differ between the national and Tehran
calculations. This should be considered when
interpreting the comparison.

Survey years are Iranian calendar years 1399-1403,
presented using their corresponding Gregorian
starting years, 2020-2024.

The analysis is descriptive and does not establish
causal relationships.

")


# EXPORT AGGREGATE RESULTS


PUBLIC_EXPORT <- PUBLIC_RESULTS %>%
  mutate(
    across(
      -Year,
      format_2dp
    )
  )

write.csv(
  PUBLIC_EXPORT,
  file.path(
    plot_dir,
    "Household_Welfare_Results_2020_2024.csv"
  ),
  row.names = FALSE,
  quote = FALSE
)

write.csv(
  EXPENDITURE_DISPLAY,
  file.path(
    plot_dir,
    "Expenditure_Results_2020_2024.csv"
  ),
  row.names = FALSE,
  quote = FALSE
)

cat("
ANALYSIS COMPLETED

The aggregate results and visualisations have been saved.

All reported indicator values are presented to two
decimal places.

Full numerical precision is retained in the underlying
calculations.

Household-level microdata are not included in the
public research outputs.
")

cat(
  "\nOutput directory:",
  plot_dir,
  "\n"
)




# FINAL RESULTS AND PLOTS


library(ggplot2)
library(dplyr)
library(tidyr)

stopifnot(exists("FINAL_RESULTS"))

# Final results

PLOT_RESULTS <- FINAL_RESULTS %>%
  arrange(Year) %>%
  transmute(
    Year = Gregorian_Year,
    Iran_Income = Iran_Income_Unweighted_Target,
    Tehran_Income = Tehran_Income_Unweighted_Target,
    Iran_Expenditure = Iran_Expenditure_Unweighted_Target,
    Tehran_Expenditure = Tehran_Expenditure_Unweighted_Target,
    Iran_Education = Iran_Education_Childcare_Burden,
    Tehran_Education = Tehran_Education_Childcare_Burden
  )

# Display final table

FINAL_TABLE_DISPLAY <- PLOT_RESULTS %>%
  mutate(across(-Year, ~ sprintf("%.2f", .x)))

print(as.data.frame(FINAL_TABLE_DISPLAY),
      row.names = FALSE)

if (interactive()) View(FINAL_TABLE_DISPLAY)

# Reset graphics devices

if (interactive()) graphics.off()

# Function for plotting indicators

draw_indicator <- function(iran, tehran, title, y_title) {
  
  plot_data <- data.frame(
    Year = PLOT_RESULTS$Year,
    Iran = iran,
    Tehran = tehran
  ) %>%
    pivot_longer(
      cols = c(Iran, Tehran),
      names_to = "Region",
      values_to = "Value"
    )
  
  ggplot(
    plot_data,
    aes(
      x = Year,
      y = Value,
      colour = Region,
      group = Region
    )
  ) +
    geom_line(linewidth = 1.2) +
    geom_point(size = 3.5) +
    geom_text(
      aes(label = sprintf("%.2f%%", Value)),
      vjust = -1,
      size = 4,
      show.legend = FALSE
    ) +
    scale_colour_manual(
      values = c(
        "Iran" = "#264653",
        "Tehran" = "#C47B46"
      )
    ) +
    scale_x_continuous(
      breaks = PLOT_RESULTS$Year
    ) +
    scale_y_continuous(
      labels = function(x) sprintf("%.2f%%", x),
      expand = expansion(mult = c(0.15, 0.20))
    ) +
    labs(
      title = title,
      subtitle = "Iran and Tehran | 2020-2024",
      x = "Year",
      y = y_title,
      colour = NULL,
      caption = "Source: HIES microdata, author's calculations."
    ) +
    theme_minimal(base_size = 13) +
    theme(
      legend.position = "top",
      plot.title = element_text(face = "bold")
    )
}

# Figure 1: Income

p1 <- draw_indicator(
  PLOT_RESULTS$Iran_Income,
  PLOT_RESULTS$Tehran_Income,
  "Income-Based Target Group Indicator",
  "Indicator (%)"
)

print(p1)

# Figure 2: Expenditure

p2 <- draw_indicator(
  PLOT_RESULTS$Iran_Expenditure,
  PLOT_RESULTS$Tehran_Expenditure,
  "Expenditure-Based Target Group Indicator",
  "Indicator (%)"
)

print(p2)

# Figure 3: Education and Childcare

p3 <- draw_indicator(
  PLOT_RESULTS$Iran_Education,
  PLOT_RESULTS$Tehran_Education,
  "Education and Childcare Expenditure Burden",
  "Share of household income (%)"
)

print(p3)

# Save all figures

plot_dir <- file.path(
  output_dir,
  "GitHub_Visualisations"
)

dir.create(
  plot_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  file.path(plot_dir, "01_Income.png"),
  plot = p1,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(plot_dir, "02_Expenditure.png"),
  plot = p2,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(plot_dir, "03_Education_Childcare.png"),
  plot = p3,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)


print(p1)

cat("\nAll three figures have been generated.\n")
# Display final results table
if (interactive()) View(FINAL_TABLE_DISPLAY)

# Display income indicator
print(p1)

# Display education and childcare burden
print(p3)
```

## Final Results

| Year | Iran: Income Target (%) | Tehran: Income Target (%) | Iran: Education Burden (%) | Tehran: Education Burden (%) |
|:--:|:--:|:--:|:--:|:--:|
| 2020 | 76.78 | 71.66 | 3.41 | 5.60 |
| 2021 | 77.17 | 72.13 | 2.51 | 3.83 |
| 2022 | 76.18 | 72.34 | 2.52 | 4.05 |
| 2023 | 76.43 | 72.97 | 2.58 | 3.69 |
| 2024 | 75.93 | 72.43 | 2.70 | 4.39 |

## Income-Based Target Group Indicator

![](MeasurementofEconomicIndicatorsforaFamilyFriendlyCity_files/figure-gfm/income-1.png)<!-- -->

## Education and Childcare Expenditure Burden

![](MeasurementofEconomicIndicatorsforaFamilyFriendlyCity_files/figure-gfm/education-1.png)<!-- -->

## Data Availability

Only aggregate statistical results and visualisations are presented in
this repository. Household-level microdata are not included.
