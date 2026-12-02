#*****************************************************************************
#* PRISMA Supplemental EBF Outcome 
#* Drafted: 23 October 2025, Precious Williams `williams_pj@gwu.edu`
#* Last updated: 23 October 2025

# 
#*****************************************************************************
# *****************************************************************************
# 1. Clear Environment ----
# *****************************************************************************
rm(list = ls())  # Remove all objects from the environment

# *****************************************************************************
# 2. Load Required Libraries ----
# *****************************************************************************
library(lubridate)
library(dplyr)
library(base)
library(tidyr)
library(ggplot2)
library(readr)
library(writexl)
library(readxl)
library (haven)
library(purrr)
library(stringr)
library(openxlsx)

# *****************************************************************************
# 3. Define Variables and Paths ----
# *****************************************************************************

# Update this date for each run
UploadDate <- "2026-09-18"
#Prevdate <- "2025-11-28"
# Define main directory and file paths
path_to_data <- paste0("~/Analysis/Merged_data/", UploadDate)
# Create the directory if it doesn't exist
if (!file.exists(path_to_data)) {
  dir.create(path_to_data, recursive = TRUE)
}

path_to_stacked <- paste0("Z:/Stacked Data/", UploadDate)
path_to_tnt <- paste0("Z:/Constructed Data/", UploadDate)

# Define the path
path_to_save <- paste0("~/Analysis/Infant-Constructed-Variables/data/", UploadDate, "/")
path_to_queries <- paste0("~/Analysis/Infant-Constructed-Variables/queries/", UploadDate, "/")

# Expand the path (in case of ~)
path_to_save <- path.expand(path_to_save)
path_to_queries <- path.expand(path_to_queries)
dir.create(path_to_queries, recursive = TRUE, showWarnings = FALSE)
# Create the directory if it doesn't exist
if (!file.exists(path_to_save)) {
  dir.create(path_to_save, recursive = TRUE)
}


#Function to clean date 
clean_date <- function(x, min_year = 2018) {
  
  if (is.numeric(x)) {
    d <- as.Date(x, origin = "1899-12-30")
    d[lubridate::year(d) < min_year] <- as.Date(NA)
    return(d)
  }
  
  x_chr <- as.character(x)
  x_chr <- stringr::str_trim(x_chr)
  
  x_chr[x_chr %in% c("", "NA", "N/A", "na", "n/a", ".", "-")] <- NA_character_
  
  parsed <- suppressWarnings(lubridate::parse_date_time(
    x_chr,
    orders = c(
      "Ymd",
      "Y-m-d",
      "Y/m/d",
      "Y.m.d",
      "Y-m-d HMS",
      "Y/m/d HMS",
      "Y.m.d HMS",
      
      "mdY",
      "m/d/Y",
      "m.d.Y",
      "m-d-Y",
      "m/d/y",
      "m-d-y",
      "m.d.y",
      "m-B-Y",
      "m-b-Y",
      
      "dmY",
      "d/m/Y",
      "d.m.Y",
      "d-m-Y",
      "d/m/y",
      "d-m-y",
      "d.m.y",
      "d-B-Y",
      "d-b-Y",
      
      "Ymd HMS",
      "mdy HMS",
      "dmy HMS",
      "ymd HMS",
      "mdy HM",
      "dmy HM",
      "ymd HM"
    ),
    exact = FALSE,
    tz = "UTC"
  ))
  
  need_num <- is.na(parsed) &
    !is.na(x_chr) &
    stringr::str_detect(x_chr, "^[0-9]{5}$")
  
  if (any(need_num, na.rm = TRUE)) {
    parsed[need_num] <- as.POSIXct(
      as.Date(as.numeric(x_chr[need_num]), origin = "1899-12-30"),
      tz = "UTC"
    )
  }
  
  d <- as.Date(parsed)
  
  yr <- lubridate::year(d)
  d[!is.na(d) & yr < min_year] <- as.Date(NA)
  
  return(d)
}

# Conditional loads (prefer .rda, else read raw + save .rda)
#INF_OUTCOMES
if (file.exists(file.path(path_to_data, "INF_OUTCOMES.rda"))) {
  load(file.path(path_to_data, "INF_OUTCOMES.rda"))   # loads: mat_endpoints
} else {
  inf_outcomes <- read.csv(file.path(path_to_tnt, "INF_OUTCOMES.csv"))
  save(inf_outcomes, file = file.path(path_to_data, "INF_OUTCOMES.rda"))
}

# MAT_ENROLL
if (file.exists(file.path(path_to_data, "MAT_ENROLL.rda"))) {
  load(file.path(path_to_data, "MAT_ENROLL.rda"))      # loads: mat_enroll
} else {
  mat_enroll <- read.csv(file.path(path_to_tnt, "MAT_STUDYSTATUS.csv"))
  save(mat_enroll, file = file.path(path_to_data, "MAT_ENROLL.rda"))
}

# mnh11 merged
if (file.exists(file.path(path_to_data, "mnh11.rda"))) {
  load(file.path(path_to_data, "mnh11.rda"))           # loads: mnh11
} else {
  mnh11 <- read.csv(file.path(path_to_stacked, "mnh11_merged.csv"))
  df_names <- ls(pattern = "^mnh", envir = .GlobalEnv)
  # Define a function to rename variables in a data frame
  rename_variables <- function(df) {
    # Exclude specific "ID" variables from renaming
    exclude_variables <- c("MOMID", "PREGID", "SCRNID", "INFANTID", "SITE")
    id_variables <- intersect(exclude_variables, names(df))
    var_names <- names(df)[!names(df) %in% id_variables]
    
    # Rename the variables
    new_var_names <- gsub("^M.._", "", var_names)  # Remove the first three characters and underscore
    names(df)[!names(df) %in% id_variables] <- new_var_names
    
    return(df)
  }
  
  # Loop through each data frame, excluding specific "ID" variables
  for (df_name in df_names) {
    df <- get(df_name)  # Retrieve the data frame by name
    if (is.data.frame(df)) {  # Check if the object is a data frame
      assign(df_name, rename_variables(df), envir = .GlobalEnv)
    }
  }
  
  save(mnh11, file = file.path(path_to_data, "mnh11.rda"))
}

# mnh13 merged
if (file.exists(file.path(path_to_data, "mnh13.rda"))) {
  load(file.path(path_to_data, "mnh13.rda"))           # loads: mnh13
} else {
  mnh13 <- read.csv(file.path(path_to_stacked, "mnh13_merged.csv"))
  df_names <- ls(pattern = "^mnh", envir = .GlobalEnv)
  # Define a function to rename variables in a data frame
  rename_variables <- function(df) {
    # Exclude specific "ID" variables from renaming
    exclude_variables <- c("MOMID", "PREGID", "SCRNID", "INFANTID", "SITE")
    id_variables <- intersect(exclude_variables, names(df))
    var_names <- names(df)[!names(df) %in% id_variables]
    
    # Rename the variables
    new_var_names <- gsub("^M.._", "", var_names)  # Remove the first three characters and underscore
    names(df)[!names(df) %in% id_variables] <- new_var_names
    
    return(df)
  }
  
  # Loop through each data frame, excluding specific "ID" variables
  for (df_name in df_names) {
    df <- get(df_name)  # Retrieve the data frame by name
    if (is.data.frame(df)) {  # Check if the object is a data frame
      assign(df_name, rename_variables(df), envir = .GlobalEnv)
    }
  }
  
  save(mnh13, file = file.path(path_to_data, "mnh13.rda"))
}

# mnh24merged
if (file.exists(file.path(path_to_data, "mnh24.rda"))) {
  load(file.path(path_to_data, "mnh24.rda"))           # loads: mnh24
} else {
  mnh24 <- read.csv(file.path(path_to_stacked, "mnh24_merged.csv"))
  df_names <- ls(pattern = "^mnh", envir = .GlobalEnv)
  # Define a function to rename variables in a data frame
  rename_variables <- function(df) {
    # Exclude specific "ID" variables from renaming
    exclude_variables <- c("MOMID", "PREGID", "SCRNID", "INFANTID", "SITE")
    id_variables <- intersect(exclude_variables, names(df))
    var_names <- names(df)[!names(df) %in% id_variables]
    
    # Rename the variables
    new_var_names <- gsub("^M.._", "", var_names)  # Remove the first three characters and underscore
    names(df)[!names(df) %in% id_variables] <- new_var_names
    
    return(df)
  }
  
  # Loop through each data frame, excluding specific "ID" variables
  for (df_name in df_names) {
    df <- get(df_name)  # Retrieve the data frame by name
    if (is.data.frame(df)) {  # Check if the object is a data frame
      assign(df_name, rename_variables(df), envir = .GlobalEnv)
    }
  }
  
  save(mnh24, file = file.path(path_to_data, "mnh24.rda"))
}

# *****************************************************************************
# 4. Data processing enrolment, closeout and gwg----
# *****************************************************************************
id_vars <- c("SITE", "MOMID", "PREGID", "INFANTID")

#enrolled livebirths
enrolled_livebirths <- mat_enroll %>% 
  filter (ENROLL == 1) %>% 
  select(SITE, MOMID, PREGID) %>%
  distinct() %>%
  inner_join(inf_outcomes, by = c("SITE", "MOMID", "PREGID")) %>%
  filter (BIRTH_OUTCOME_REPORTED == 1 & LIVEBIRTH == 1) %>%
  select (SITE,	MOMID, PREGID, INFANTID, DOB)

enrolled_livebirths <- enrolled_livebirths %>%
  mutate(DOB = as.Date(DOB)) %>%
  distinct()

stopifnot(!anyDuplicated(enrolled_livebirths[id_vars]))

#closeout info
inf_closeout <- mnh24 %>%
  filter(CLOSE_DSDECOD %in% c(2, 3, 4, 5, 9, 88)) %>%
  select(
    SITE, MOMID, PREGID, INFANTID,
    CLOSE_DSSTDAT, CLOSE_DSDECOD, DTHDAT
  ) %>%
  inner_join(enrolled_livebirths, by = id_vars) %>%
  mutate(
    DOB = as.Date(DOB),
    CLOSE_DSSTDAT = clean_date(CLOSE_DSSTDAT),
    DTHDAT = clean_date(DTHDAT),
    
    # Calculate age at close-out and death
    AGE_CLOSEOUT = as.numeric(CLOSE_DSSTDAT - DOB),
    AGE_DEATH = as.numeric(DTHDAT - DOB),
    
    # Use the earliest available date of death or early close-out
    END_FOLLOWUP_DATE = pmin(
      CLOSE_DSSTDAT, DTHDAT,
      na.rm = TRUE
    ),
    
    AGE_END_FOLLOWUP = as.numeric(END_FOLLOWUP_DATE - DOB)
  ) %>%
  group_by(across(all_of(id_vars))) %>%
  arrange(END_FOLLOWUP_DATE, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup()

## Determine expected postnatal visits ----

inf_expected_visits <- enrolled_livebirths %>%
  left_join(
    inf_closeout %>% select(-DOB),
    by = id_vars
  ) %>%
  mutate(
    # Calculate the infant's current age in days
    AGE_TODAY = as.numeric(as.Date(UploadDate) - as.Date(DOB)),
    
    # Determine expected visits based on current age and end of follow-up.
    # A visit is expected once the infant enters the visit window,
    # provided death or early close-out did not occur before that window.
    EXPECTED_BIRTH = 1,
    
    EXPECTED_PNC0 = if_else(
      AGE_TODAY >= 3 & (is.na(AGE_END_FOLLOWUP) | AGE_END_FOLLOWUP >= 3), 1, 0
    ),
    EXPECTED_PNC1 = if_else(
      AGE_TODAY >= 7 & (is.na(AGE_END_FOLLOWUP) | AGE_END_FOLLOWUP >= 7), 1, 0
    ),
    EXPECTED_PNC4 = if_else(
      AGE_TODAY >= 28 & (is.na(AGE_END_FOLLOWUP) | AGE_END_FOLLOWUP >= 28), 1, 0
    ),
    EXPECTED_PNC6 = if_else(
      AGE_TODAY >= 42 & (is.na(AGE_END_FOLLOWUP) | AGE_END_FOLLOWUP >= 42), 1, 0
    ),
    EXPECTED_PNC26 = if_else(
      AGE_TODAY >= 182 & (is.na(AGE_END_FOLLOWUP) | AGE_END_FOLLOWUP >= 182), 1, 0
    ),
    EXPECTED_PNC52 = if_else(
      AGE_TODAY >= 279 & (is.na(AGE_END_FOLLOWUP) | AGE_END_FOLLOWUP >= 279), 1, 0
    )
  )

#*****************************************************************************
#5 Infant Feeding Processing ----
#*****************************************************************************
# Keep recorded yes/no responses; use 77 for unrecorded or other responses.
clean_options <- function(x) {
  x_clean <- case_when(x == 1 ~ 1, x == 0 ~ 0, TRUE ~ 77)
}

## MNH11: Birth feeding information ----

# Prepare the birth form before generating queries. Retain the raw food
# responses for query generation, including when MNH13 takes precedence.
inf_mnh11_ebf <- mnh11 %>%
  filter(INF_DSTERM == 1) %>%
  select(all_of(id_vars), VISIT_OBSSTDAT, BF_PROCCUR, BF_DELAY_FAORRES,
         starts_with("FEED_ASSIST_PROCCUR"), FEED_ASSIST_SPFY_PRTRT,
         FOODLIQ_PROCCUR, starts_with("FOODLIQ_PRTRT_"), FOODLIQ_SPFY_PRTRT) %>%
  inner_join(enrolled_livebirths, by = id_vars) %>%
  mutate(
    VISIT_DATE = clean_date(VISIT_OBSSTDAT),
    VISIT_OBSSTDAT = VISIT_DATE,
    AGE_VISIT = as.numeric(VISIT_DATE - DOB),
    MNH11_AGE_VISIT_ORIGINAL = AGE_VISIT,
    # A late birth assessment is still a birth history, not a later visit.
    # Flag assessments after day 3 internally; do not generate age queries.
    AGE_AT_BIRTH_DISCREPANCY = case_when(
      is.na(AGE_VISIT) ~ 55,
      AGE_VISIT > 3 ~ 1,
      TRUE ~ 0
    ),
    AGE_VISIT = if_else(AGE_AT_BIRTH_DISCREPANCY == 1, -5, AGE_VISIT),
    TYPE_VISIT = 6, SOURCE_FORM = "MNH11",
    
    # Specific foods take precedence over the general food/liquid response.
    SPECIFIC_FOODS = if_any(all_of(paste0("FOODLIQ_PRTRT_", c(1:5, 88))),
                            ~ .x %in% 1),
    HAS_FOODS = case_when(
      SPECIFIC_FOODS | FOODLIQ_PROCCUR == 1 ~ 1,
      FOODLIQ_PROCCUR == 0 ~ 0,
      TRUE ~ 55
    ),
    
    # EBF requires breastfeeding and confirmation of no other food/liquid.
    # No breastfeeding alone does not establish non-EBF in this derivation.
    # Feeding assistance, including IV fluids, is not used to classify EBF.
    EBF_AT_AGE = case_when(
      HAS_FOODS == 1 ~ 0,
      BF_PROCCUR == 1 & HAS_FOODS == 0 ~ 1,
      TRUE ~ 55
    ),
    BRSTFEED_EXCL_FAORRES = if_else(EBF_AT_AGE %in% c(0, 1),
                                    EBF_AT_AGE, NA_real_),
    
    # Any reported feeding assistance is yes; explicit none is no.
    FEED_ASSIST_BIRTH = case_when(
      if_any(all_of(paste0("FEED_ASSIST_PROCCUR_", c(1, 2, 88))),
             ~ .x %in% 1) ~ 1,
      FEED_ASSIST_PROCCUR_77 == 1 ~ 0,
      TRUE ~ 55
    ),
    FEED_ASSIST_TUBE = clean_options(FEED_ASSIST_PROCCUR_1),
    FEED_ASSIST_IV = clean_options(FEED_ASSIST_PROCCUR_2),
    FEED_ASSIST_OTHER = clean_options(FEED_ASSIST_PROCCUR_88),
    FEED_ASSIST_OTHER_SPFY = case_when(
      FEED_ASSIST_PROCCUR_88 == 1 ~ as.character(FEED_ASSIST_SPFY_PRTRT),
      TRUE ~ "not_applicable"
    ),
    
    # Timing: 0 = not breastfed; 1-5 = reported timing; 55 = unknown.
    BF_INIT_TIMING = case_when(
      BF_PROCCUR == 0 ~ 0,
      BF_PROCCUR == 1 & BF_DELAY_FAORRES %in% 1:5 ~
        as.numeric(as.character(BF_DELAY_FAORRES)),
      TRUE ~ 55
    ),
    BF_INIT_WITHIN_1HR = case_when(
      BF_INIT_TIMING == 1 ~ 1,
      BF_INIT_TIMING %in% c(0, 2:5) ~ 0,
      TRUE ~ 55
    ),
    
    # Harmonize food indicators with MNH13 response codes.
    NOT_EBF_BREASTMILK = clean_options(BF_PROCCUR),
    NOT_EBF_FORMULA = clean_options(FOODLIQ_PRTRT_2),
    NOT_EBF_ANIMAL_MILK = clean_options(FOODLIQ_PRTRT_3),
    NOT_EBF_WATER = clean_options(FOODLIQ_PRTRT_1),
    NOT_EBF_GRUEL = clean_options(FOODLIQ_PRTRT_4),
    NOT_EBF_HONEY = clean_options(FOODLIQ_PRTRT_5),
    NOT_EBF_OTHER_FOOD = clean_options(FOODLIQ_PRTRT_88),
    NOT_EBF_OTHER_FOOD_SPFY = case_when(
      FOODLIQ_PRTRT_88 == 1 ~ as.character(FOODLIQ_SPFY_PRTRT),
      TRUE ~ "not_applicable"
    ),
    
    # Reasons for non-EBF are not collected on MNH11.
    NOT_EBF_REASON = "77", NOT_EBF_OTHER_RSN_SPFY = NA_character_
  ) %>%
  rowwise() %>%
  mutate(
    # List selected non-breastmilk foods using the MNH13 codes.
    NOT_EBF_FOODS = {
      indicators <- c(NOT_EBF_FORMULA, NOT_EBF_ANIMAL_MILK, NOT_EBF_WATER,
                      NOT_EBF_GRUEL, NOT_EBF_HONEY, NOT_EBF_OTHER_FOOD)
      codes <- c("2", "3", "4", "5", "6", "88")
      if (any(indicators == 1)) {
        paste(codes[indicators == 1], collapse = ",")
      } else if (FOODLIQ_PROCCUR %in% 0) {
        "0"
      } else if (FOODLIQ_PROCCUR %in% 1) {
        "55"
      } else {
        "77"
      }
    }
  ) %>%
  ungroup() %>%
  distinct()

# Check the distributions before merging the two forms.
table(inf_mnh11_ebf$EBF_AT_AGE, useNA = "always")
table(inf_mnh11_ebf$FEED_ASSIST_BIRTH, useNA = "always")
table(inf_mnh11_ebf$BF_INIT_TIMING, useNA = "always")
table(inf_mnh11_ebf$BF_INIT_WITHIN_1HR, useNA = "always")

# Reconcile duplicate MNH11 birth observations without multiplying visits.
# Choose the earliest dated record; retain a flag for any late assessment.
inf_feeding_birth <- inf_mnh11_ebf %>%
  select(all_of(id_vars), VISIT_DATE, MNH11_AGE_VISIT_ORIGINAL,
         AGE_AT_BIRTH_DISCREPANCY, BF_INIT_TIMING, BF_INIT_WITHIN_1HR,
         FEED_ASSIST_BIRTH, FEED_ASSIST_TUBE, FEED_ASSIST_IV,
         FEED_ASSIST_OTHER, FEED_ASSIST_OTHER_SPFY) %>%
  distinct()

birth_duplicate_check <- inf_feeding_birth %>%
  count(across(all_of(id_vars))) %>%
  filter(n > 1)

if (nrow(birth_duplicate_check) > 0) {
  warning("Multiple MNH11 birth records: earliest dated record retained; review birth_duplicate_check.")
}

inf_feeding_birth <- inf_feeding_birth %>%
  group_by(across(all_of(id_vars))) %>%
  mutate(
    # Retain the earliest discrepant age, even if the first record was on time.
    MNH11_AGE_VISIT_ORIGINAL = if (any(AGE_AT_BIRTH_DISCREPANCY == 1)) {
      min(MNH11_AGE_VISIT_ORIGINAL[AGE_AT_BIRTH_DISCREPANCY == 1])
    } else NA_real_,
    AGE_AT_BIRTH_DISCREPANCY = case_when(
      any(AGE_AT_BIRTH_DISCREPANCY == 1) ~ 1,
      any(AGE_AT_BIRTH_DISCREPANCY == 0) ~ 0,
      TRUE ~ 55
    )) %>%
  arrange(VISIT_DATE, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  rename(MNH11_VISIT_DATE = VISIT_DATE)

## MNH13: Postnatal feeding information ----
#Keep variables needed for the dataset
inf_mnh13 <- mnh13 %>%
  select(SITE, MOMID, PREGID, INFANTID, TYPE_VISIT, 
         BRSTFEED_EXCL_FAORRES, starts_with("INFANT_FOODS_FAORRES"),
         VISIT_OBSSTDAT, starts_with("NOT_BRSTFEED_EXCL_FAORRES"), 
         INFANT_FOODS_SPFY_FAORRES, NOT_BRSTFEED_EXCL_SPFY_FAORRES ) %>%
  left_join(enrolled_livebirths %>% select(SITE, MOMID, PREGID, INFANTID, DOB),
            by = c("SITE", "MOMID", "PREGID", "INFANTID")) %>% 
  
  # Convert ANT_PEDAT and DOB to Date format
  mutate(VISIT_DATE = clean_date(VISIT_OBSSTDAT),
         DOB = as.Date(DOB),
         # Calculate AGE_INF as the difference in days between ANT_PEDAT and DOB
         AGE_VISIT = as.numeric(VISIT_DATE - DOB)) %>%
  
  filter (AGE_VISIT >= 0 &  AGE_VISIT <= 454 & !is.na(DOB) & !is.na(VISIT_DATE)) %>%
  
  mutate(      
    # Update TYPE_VISIT_UPDATE based on the calculated AGE_INF
    TYPE_VISIT_UPDATE = case_when(
      # Postnatal visit types
      AGE_VISIT < 3 ~ 6,
      AGE_VISIT >= 3 & AGE_VISIT <= 5 ~ 7,
      AGE_VISIT >= 7 & AGE_VISIT <= 14 ~ 8,
      AGE_VISIT >= 28 & AGE_VISIT <= 35 ~ 9,
      AGE_VISIT >= 42 & AGE_VISIT <= 90 ~ 10,
      AGE_VISIT >= 182 & AGE_VISIT <= 279 ~ 11,
      AGE_VISIT >= 279 & AGE_VISIT <= 454 ~ 12,
      
      # .5 visits between age-based windows
      AGE_VISIT > 5 & AGE_VISIT < 7 ~ 7.5,
      AGE_VISIT > 14 & AGE_VISIT < 28 ~ 8.5,
      AGE_VISIT > 35 & AGE_VISIT < 42 ~ 9.5,
      AGE_VISIT > 90 & AGE_VISIT < 182 ~ 10.5,
      
      TRUE ~ 14), # Default case
    TV_EQ = ifelse(TYPE_VISIT == TYPE_VISIT_UPDATE, 1, 0)) %>%
  
  # Arrange rows by MOMID, PREGID, and TYPE_VISIT for consistent ordering
  arrange(SITE, MOMID, PREGID, INFANTID, TYPE_VISIT_UPDATE) 

#Clean the data;
#So if _88 is equal to 1 but the SPFY is n/a then set to 0
# inf_mnh13$INFANT_FOODS_FAORRES_88  <- ifelse(inf_mnh13$INFANT_FOODS_FAORRES_88 == 1 & 
#                                              inf_mnh13$INFANT_FOODS_SPFY_FAORRES == "n/a",
#                                              0,
#                                              inf_mnh13$INFANT_FOODS_FAORRES_88)
# 
# inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_88  <- ifelse(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_88 == 1 & 
#                                                   inf_mnh13$NOT_BRSTFEED_EXCL_SPFY_FAORRES == "n/a",
#                                                   0,
#                                                   inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_88)



# Create solid options for NOT_EBF_* indicators (1 if original == 1, if 0 then 0; else 77) 
inf_mnh13$NOT_EBF_BREASTMILK   <- clean_options(inf_mnh13$INFANT_FOODS_FAORRES_1)
inf_mnh13$NOT_EBF_FORMULA      <- clean_options(inf_mnh13$INFANT_FOODS_FAORRES_2)
inf_mnh13$NOT_EBF_ANIMAL_MILK  <- clean_options(inf_mnh13$INFANT_FOODS_FAORRES_3)
inf_mnh13$NOT_EBF_WATER        <- clean_options(inf_mnh13$INFANT_FOODS_FAORRES_4)
inf_mnh13$NOT_EBF_GRUEL        <- clean_options(inf_mnh13$INFANT_FOODS_FAORRES_5)
inf_mnh13$NOT_EBF_HONEY        <- clean_options(inf_mnh13$INFANT_FOODS_FAORRES_6)
inf_mnh13$NOT_EBF_OTHER_FOOD   <- clean_options(inf_mnh13$INFANT_FOODS_FAORRES_88)
inf_mnh13$NOT_EBF_OTHER_FOOD_SPFY  <- ifelse(inf_mnh13$INFANT_FOODS_FAORRES_88 == 1, 
                                             inf_mnh13$INFANT_FOODS_SPFY_FAORRES,"not_applicable")

# Create binary NOT_EBF_REASON* indicators (1 if original == 1, if 0 then 0; else 77) 
inf_mnh13$NOT_EBF_REASON_MOM_ILL    <-clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_1)
inf_mnh13$NOT_EBF_REASON_MAT_DEATH  <- clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_2)
inf_mnh13$NOT_EBF_REASON_INF_ILL    <- clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_3)
inf_mnh13$NOT_EBF_REASON_MALFORM    <- clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_4)
inf_mnh13$NOT_EBF_REASON_PMTCT      <- clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_5)
inf_mnh13$NOT_EBF_REASON_LATCH      <- clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_6)
inf_mnh13$NOT_EBF_REASON_INTERFERE  <- clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_7)
inf_mnh13$NOT_EBF_REASON_SELF       <- clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_8)
inf_mnh13$NOT_EBF_REASON_SIX_MONTH  <- clean_options(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_9)

inf_mnh13$NOT_EBF_OTHER_RSN_SPFY  <- ifelse(inf_mnh13$NOT_BRSTFEED_EXCL_FAORRES_88 == 1, 
                                            inf_mnh13$NOT_BRSTFEED_EXCL_SPFY_FAORRES,
                                            "not_applicable")
# Combined variable: NOT_EBF_FOODS 
# List which food codes (1,2,3,4,5,6,88) are present (==1).
# Returns "0" if none are 1, otherwise a comma-separated list like "1,2,88".
food_cols <- c("INFANT_FOODS_FAORRES_1",
               "INFANT_FOODS_FAORRES_2",
               "INFANT_FOODS_FAORRES_3",
               "INFANT_FOODS_FAORRES_4",
               "INFANT_FOODS_FAORRES_5",
               "INFANT_FOODS_FAORRES_6",
               "INFANT_FOODS_FAORRES_88")

food_codes <- c("1", "2", "3", "4", "5", "6", "88")

inf_mnh13$NOT_EBF_FOODS <- apply(
  inf_mnh13[, food_cols],
  1,
  function(x) {
    
    # Convert everything except 1,0 to 77
    x_clean <- case_when(x == 1 ~ 1, x == 0 ~ 0, TRUE ~ 77)
    
    # Rule 1: Any 1 → return list
    if (any(x_clean == 1, na.rm = TRUE)) {
      codes <- food_codes[x_clean == 1]
      return(paste(codes, collapse = ","))
    }
    
    # Rule 2: All 77 → return "77"
    if (all(x_clean == 77)) {
      return("77")
    }
    
    # Rule 3: No 1; all values are 0 or 77 → return "0"
    if (all(x_clean %in% c(0,77))) {
      return("0")
    }
    
    # Fallback (should not occur)
    return("0")
  }
)


# Combined variable: NOT_EBF_RESASON 
# List which food codes (1,2,3,4,5,6,7,8,9,88) are present (==1).
# Returns "0" if none are 1, otherwise a comma-separated list like "1,2,88".
rsn_cols <- c("NOT_BRSTFEED_EXCL_FAORRES_1",
              "NOT_BRSTFEED_EXCL_FAORRES_2",
              "NOT_BRSTFEED_EXCL_FAORRES_3",
              "NOT_BRSTFEED_EXCL_FAORRES_4",
              "NOT_BRSTFEED_EXCL_FAORRES_5",
              "NOT_BRSTFEED_EXCL_FAORRES_6",
              "NOT_BRSTFEED_EXCL_FAORRES_7",
              "NOT_BRSTFEED_EXCL_FAORRES_8",
              "NOT_BRSTFEED_EXCL_FAORRES_9",
              "NOT_BRSTFEED_EXCL_FAORRES_88")

rsn_codes <- c("1", "2", "3", "4", "5", "6", "7", "8", "9", "88")

inf_mnh13$NOT_EBF_REASON <- apply(
  inf_mnh13[, rsn_cols],
  1,
  function(x) {
    
    x_clean <- case_when(x == 1 ~ 1, x == 0 ~ 0, TRUE ~ 77)
    
    # Rule 1: Any 1 → list
    if (any(x_clean == 1, na.rm = TRUE)) {
      codes <- rsn_codes[x_clean == 1]
      return(paste(codes, collapse = ","))
    }
    
    # Rule 2: All 77 → "77"
    if (all(x_clean == 77)) {
      return("77")
    }
    
    # Rule 3: No 1, only 0/77 → "0"
    if (all(x_clean %in% c(0,77))) {
      return("0")
    }
    
    return("0")
  }
)

### Generate infant feeding queries after preparing both forms ----

### MNH13 infant feeding queries ---- 
ebf_df_mnh13 <- inf_mnh13 %>%
  semi_join(enrolled_livebirths, by = id_vars) %>% 
  filter (AGE_VISIT >= 0) %>% 
  distinct(SITE, MOMID, PREGID, INFANTID, AGE_VISIT, .keep_all = TRUE) %>%
  mutate (EBF_AT_AGE = BRSTFEED_EXCL_FAORRES) %>%
  # Identify discrepancies using the existing MNH13 query definitions
  mutate (
    QUERY_NOTEBF = case_when (
      EBF_AT_AGE == 0 & NOT_EBF_REASON %in% c("0", "77") & NOT_EBF_FOODS %in% c("0", "77") ~ 1, # Neither reason nor foods reported
      EBF_AT_AGE == 0 & grepl("\\b([1-9]|88)\\b", NOT_EBF_REASON) & NOT_EBF_FOODS %in% c("0", "77") ~ 2, # Missing non-EBF foods
      EBF_AT_AGE == 0 & NOT_EBF_REASON %in% c("0", "77") & grepl("\\b([1-6]|88)\\b", NOT_EBF_FOODS) ~ 3, # Missing non-EBF reason
      EBF_AT_AGE == 1 & grepl("\\b([1-9]|88)\\b", NOT_EBF_REASON) & grepl("\\b([1-6]|88)\\b", NOT_EBF_FOODS) ~ 4, # Both reason and foods are inconsistent with EBF status
      EBF_AT_AGE == 1 & grepl("\\b([1-9]|88)\\b", NOT_EBF_REASON) ~ 5, # Reason is inconsistent with EBF status
      EBF_AT_AGE == 1 & grepl("\\b([1-6]|88)\\b", NOT_EBF_FOODS) ~ 6, # Foods are inconsistent with EBF status
      TRUE ~ 0))

table (ebf_df_mnh13$QUERY_NOTEBF)

QUERY_DF_MNH13 <- ebf_df_mnh13 %>%
  filter(QUERY_NOTEBF != 0) %>%
  mutate(
    QUERY = case_when(
      QUERY_NOTEBF == 1 ~ "Not exclusively breastfed, but both foods given and the reasons are missing",
      QUERY_NOTEBF == 2 ~ "Not exclusively breastfed, but foods given are missing",
      QUERY_NOTEBF == 3 ~ "Not exclusively breastfed, but reason(s) is missing",
      QUERY_NOTEBF %in% c(4, 5, 6) ~ "Exclusive breastfeeding marked, but other foods or non-EBF reasons were entered",
      TRUE ~ "n/a"
    ),
    `Site Comments` = "",
    `Final Determination` = "",
    `Date implemented` = "",
    `If other` = ""
  ) %>%
  select(
    SITE, MOMID, PREGID, INFANTID,
    VISIT_OBSSTDAT, TYPE_VISIT, QUERY,
    `Site Comments`, `Final Determination`, `Date implemented`, `If other`,
    BRSTFEED_EXCL_FAORRES,
    starts_with("INFANT_FOODS_FAORRES"),
    starts_with("NOT_BRSTFEED_EXCL_FAORRES"),
    INFANT_FOODS_SPFY_FAORRES,
    NOT_BRSTFEED_EXCL_SPFY_FAORRES
  ) %>%
  arrange(SITE, MOMID, PREGID, INFANTID, TYPE_VISIT)


### MNH11 infant feeding queries ----
# Use the original source responses, even when MNH13 takes precedence at visit 6.
ebf_mnh11_query <- inf_mnh11_ebf %>%
  mutate(
    QUERY_NOTEBF = case_when(
      FOODLIQ_PROCCUR == 1 & !SPECIFIC_FOODS ~ 7, # Food type missing
      FOODLIQ_PROCCUR == 0 & SPECIFIC_FOODS ~ 8, # Contradictory responses
      !FOODLIQ_PROCCUR %in% c(0, 1) & SPECIFIC_FOODS ~ 9, # General response unknown
      TRUE ~ 0
    )
  )

QUERY_DF_MNH11 <- ebf_mnh11_query %>%
  filter(QUERY_NOTEBF != 0) %>%
  mutate(
    QUERY = case_when(
      QUERY_NOTEBF == 7 ~ "Other foods/liquids reported, but types missing",
      QUERY_NOTEBF == 8 ~ "No other foods/liquids reported, but types selected",
      QUERY_NOTEBF == 9 ~ "Other food/liquid status missing, but types selected"),
    
    `Site Comments` = "",
    `Final Determination` = "",
    `Date implemented` = "",
    `If other` = ""
  ) %>%
  select(
    all_of(id_vars), VISIT_OBSSTDAT, TYPE_VISIT, SOURCE_FORM, QUERY,
    `Site Comments`, `Final Determination`, `Date implemented`, `If other`,
    BF_PROCCUR, FOODLIQ_PROCCUR, starts_with("FOODLIQ_PRTRT_"),
    FOODLIQ_SPFY_PRTRT
  )

# Combine query reports without altering MNH13 query definitions.
QUERY_DF <- bind_rows(
  QUERY_DF_MNH13 %>% mutate(SOURCE_FORM = "MNH13",
                            VISIT_OBSSTDAT = as.Date(VISIT_OBSSTDAT),
                            TYPE_VISIT = as.numeric(as.character(TYPE_VISIT))),
  QUERY_DF_MNH11 %>% mutate(VISIT_OBSSTDAT = as.Date(VISIT_OBSSTDAT))
) %>%
  relocate(SOURCE_FORM, .before = QUERY) %>%
  arrange(SITE, MOMID, PREGID, INFANTID, TYPE_VISIT, SOURCE_FORM)

# Define Dropdown Options for Final Determination
resolution_dropdown <- c(
  "Confirmed: Data are accurate",
  "Corrected: Exclusive breastfeeding status updated",
  "Corrected: Foods given updated",
  "Corrected: Reason for non-exclusive breastfeeding updated",
  "Corrected: Other food or liquid consumption response updated",
  "Other (Explain in 'If other')"
)


# Define header styles
green_header <- createStyle(
  fontColour = "#000000",
  fgFill = "#EAFFE1",
  halign = "center",
  valign = "center",
  textDecoration = "bold",
  border = "TopBottomLeftRight",
  borderColour = "#000000",
  borderStyle = "thin"
)

yellow_header <- createStyle(
  fontColour = "#000000",
  fgFill = "#FFFF00",
  halign = "center",
  valign = "center",
  textDecoration = "bold",
  border = "TopBottomLeftRight",
  borderColour = "#000000",
  borderStyle = "thin"
)


# Write one spreadsheet per SITE
all_sites <- sort(unique(QUERY_DF$SITE))

for (s in all_sites) {
  
  wb <- createWorkbook()
  s_safe <- str_replace_all(as.character(s), "[^A-Za-z0-9_\\-]+", "_")
  
  df <- QUERY_DF %>%
    filter(SITE == s)
  
  sheet_name <- "Infant_Feeding_Queries"
  addWorksheet(wb, sheet_name)
  
  # Hidden sheet for dropdown options
  addWorksheet(wb, "Dropdown_Options")
  writeData(
    wb,
    "Dropdown_Options",
    resolution_dropdown,
    colNames = FALSE
  )
  
  sheetVisibility(wb) <- c("visible", "hidden")
  
  # Write query data
  writeData(wb, sheet_name, df)
  
  if (ncol(df) > 0) {
    
    workflow_cols <- which(
      names(df) %in% c(
        "Site Comments",
        "Final Determination",
        "Date implemented",
        "If other"
      )
    )
    
    # Green headers
    addStyle(
      wb, sheet_name,
      style = green_header,
      rows = 1,
      cols = 1:ncol(df),
      gridExpand = TRUE
    )
    
    # Yellow workflow headers
    addStyle(
      wb, sheet_name,
      style = yellow_header,
      rows = 1,
      cols = workflow_cols,
      gridExpand = TRUE
    )
    
    # Column widths
    setColWidths(wb, sheet_name, cols = 1:6, widths = 15)
    setColWidths(wb, sheet_name, cols = which(names(df) == "QUERY"), widths = 45)
    setColWidths(wb, sheet_name, cols = workflow_cols, widths = 25)
    
    # Freeze top row
    freezePane(wb, sheet_name, firstRow = TRUE)
    
    # Final Determination dropdown
    if (nrow(df) > 0) {
      
      final_det_col <- which(names(df) == "Final Determination")
      
      dataValidation(
        wb, sheet_name,
        col = final_det_col,
        rows = 2:(nrow(df) + 1),
        type = "list",
        value = paste0("'Dropdown_Options'!$A$1:$A$", length(resolution_dropdown))
      )
    }
  }
  
  out_path <- file.path(
    path_to_queries,
    paste0(
      "Infant_Feeding_Queries_",
      UploadDate, "_",
      s_safe,
      ".xlsx"
    )
  )
  
  saveWorkbook(wb, out_path, overwrite = TRUE)
}

#Query summary by Site 
library(dplyr)
library(tidyr)
library(gt)

# 1. Summarise queries by SITE and QUERY type
query_summary <- QUERY_DF %>%
  count(SITE, QUERY, name = "N") %>%
  group_by(SITE) %>%
  mutate(
    Total_Queries = sum(N),
    Percent = 100 * N / Total_Queries
  ) %>%
  ungroup()

# 2. Put QUERY types in columns (wide format), counts only
query_summary_wide <- query_summary %>%
  select(SITE, QUERY, N) %>%
  pivot_wider(
    names_from  = QUERY,
    values_from = N,
    values_fill = 0
  ) %>%
  arrange(SITE)

# 3. Make a “fancy” table with gt
query_summary_wide %>%
  gt(rowname_col = "SITE") %>%
  tab_header(
    title    = "Infant Feeding Queries by Site",
    subtitle = paste("As of", UploadDate)
  ) %>%
  fmt_number(
    columns = where(is.numeric),
    decimals = 0
  ) %>%
  tab_options(
    table.border.top.width     = 2,
    table.border.top.color     = "black",
    table.border.bottom.width  = 2,
    table.border.bottom.color  = "black",
    data_row.padding           = px(12),
    table.font.size            = px(12)
  ) %>%
  opt_row_striping()

print (query_summary_wide)

# *****************************************************************************
# 6. Data processing and dataset ebf ----
# *****************************************************************************

## Get the main df to continue with the outcomes creation ----
ebf_mnh13 <- ebf_df_mnh13 %>% 
  filter (AGE_VISIT >= 0) %>% 
  distinct(SITE, MOMID, PREGID, INFANTID, AGE_VISIT, .keep_all = TRUE) %>%
  mutate (EBF_AT_AGE = BRSTFEED_EXCL_FAORRES) %>%
  select(SITE, MOMID, PREGID, INFANTID, VISIT_DATE = VISIT_OBSSTDAT, DOB,
         AGE_VISIT, TYPE_VISIT = TYPE_VISIT_UPDATE, starts_with("NOT_EBF"),
         EBF_AT_AGE, BRSTFEED_EXCL_FAORRES, QUERY_NOTEBF) 

ebf_mnh13$EBF_AT_AGE <- as.numeric(as.character(ebf_mnh13$EBF_AT_AGE))
ebf_mnh13$EBF_AT_AGE[!(ebf_mnh13$EBF_AT_AGE %in% c(1,0))] <- 55

inf_mnh13_ebf <- ebf_mnh13 %>%
  mutate(
    # Fix NOT_EBF_FOODS based on QUERY_NOTEBF
    # if food and reasons are both inconsistent, keep them, do not set to zero
    # If food is inconsistent, keep food but set reasons to 55 and EBF to NO
    NOT_EBF_FOODS = case_when(
      QUERY_NOTEBF %in% c(1,2,5) ~ "55", 
      TRUE ~ NOT_EBF_FOODS
    ),
    
    # Fix NOT_EBF_REASON based on QUERY_NOTEBF
    # if food and reasons are both inconsistent, keep them, do not set to zero
    # If reasons is inconsistent, keep reasons but set food to 55 and EBF to NO
    NOT_EBF_REASON = case_when(
      QUERY_NOTEBF %in% c(1,3,6) ~ "55",  
      TRUE ~ NOT_EBF_REASON
    ),
    # Fix EBF_AT_AGE based on QUERY_NOTEBF
    EBF_AT_AGE = case_when(
      QUERY_NOTEBF == 1 ~ 55, 
      QUERY_NOTEBF %in% c(4,5,6) ~ 0,  
      TRUE ~ EBF_AT_AGE
    )
  ) %>% 
  mutate (BRSTFEED_EXCL_FAORRES = EBF_AT_AGE)

inf_mnh13_ebf$BRSTFEED_EXCL_FAORRES[!(inf_mnh13_ebf$BRSTFEED_EXCL_FAORRES %in% c(1,0))] <- NA

## Merge visit-specific feeding information ----
# Preserve all MNH13 observations. Use MNH11 only as a fallback when
# there is no MNH13 record at age 0 to less than 3 days, even if the
# MNH13 record has missing EBF information.
# Retain MNH13 observations with valid EBF status only
# Retain all MNH13 records except birth records with missing EBF status
inf_mnh13_ebf <- inf_mnh13_ebf %>%
  mutate(SOURCE_FORM = "MNH13") 

# Identify infants with valid MNH13 EBF information at birth
mnh13_birth_ids <- inf_mnh13_ebf %>%
  filter(AGE_VISIT >= 0, AGE_VISIT < 3, EBF_AT_AGE %in% c(0, 1)) %>%
  distinct(across(all_of(id_vars)))

# Use MNH11 for visit 6 if valid MNH13 birth EBF information is unavailable
inf_mnh11_ebf_visit6 <- ebf_mnh11_query %>%
  anti_join(mnh13_birth_ids, by = id_vars) %>%
  group_by(across(all_of(id_vars))) %>%
  arrange(VISIT_DATE, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  select(all_of(id_vars), VISIT_DATE, DOB, AGE_VISIT, TYPE_VISIT, SOURCE_FORM,
         starts_with("NOT_EBF"), EBF_AT_AGE, BRSTFEED_EXCL_FAORRES, QUERY_NOTEBF)

birth_vars <- setdiff(names(inf_feeding_birth), id_vars)

# Combine birth and subsequent feeding observations
mat_ebf <- bind_rows(
  inf_mnh13_ebf %>%
    select(-any_of(birth_vars)) %>%
    mutate(VISIT_DATE = as.Date(VISIT_DATE)),
  
  inf_mnh11_ebf_visit6 %>%
    select(-any_of(birth_vars)) %>%
    mutate(VISIT_DATE = as.Date(VISIT_DATE))
) %>%
  #we want to filter where mnh13 == 6 and is missing EBF information
  #this is because we just added the mnh11 equivalent and want to avoid duplicates
  filter (!(SOURCE_FORM == "MNH13" & TYPE_VISIT == 6 & !(EBF_AT_AGE %in% c(1,2)))) %>%
  arrange(SITE, MOMID, PREGID, INFANTID, TYPE_VISIT, VISIT_DATE) 

# Confirm that only one source contributes birth feeding information per infant
visit6_source_check <- mat_ebf %>%
  filter(TYPE_VISIT == 6) %>%
  group_by(across(all_of(id_vars))) %>%
  summarise(N_SOURCES = n_distinct(SOURCE_FORM), .groups = "drop") %>%
  filter(N_SOURCES > 1)

stopifnot(nrow(visit6_source_check) == 0)

## Function to calculate EBF status for a given TYPE_VISIT range ----
calculate_ebf <- function(data, visit_range, new_colname, new_visits_colname) {
  
  # Identify the target visit and corresponding expected visit variable
  last_visit <- max(visit_range)
  expected_var <- sub("^EBF_", "EXPECTED_", new_colname)
  
  ebf_summary <- data %>%
    filter(TYPE_VISIT >= min(visit_range) & TYPE_VISIT <= last_visit) %>%
    group_by(SITE, MOMID, PREGID, INFANTID) %>%
    summarise(
      
      # Count all valid EBF responses within the cumulative visit range
      non_missing = sum(BRSTFEED_EXCL_FAORRES %in% c(0, 1)),
      
      # Identify whether EBF was interrupted at any visit
      any_zero = any(BRSTFEED_EXCL_FAORRES == 0, na.rm = TRUE),
      
      # Determine whether all available responses indicate EBF
      all_ones = all(BRSTFEED_EXCL_FAORRES == 1, na.rm = TRUE),
      
      # Require a valid EBF response at the exact target visit
      # Earlier and intermediate visits cannot substitute for the target visit
      target_observation = any(
        TYPE_VISIT == last_visit &
          BRSTFEED_EXCL_FAORRES %in% c(0, 1)
      ),
      
      # Identify all visits where EBF was reported as No
      visits_zero = paste(
        sort(unique(TYPE_VISIT[which(BRSTFEED_EXCL_FAORRES == 0)])),
        collapse = ","
      ),
      
      .groups = "drop"
    )
  
  # Start with all enrolled live births and their visit eligibility
  inf_expected_visits %>%
    select(all_of(id_vars), all_of(expected_var)) %>%
    left_join(ebf_summary, by = id_vars) %>%
    mutate(
      !!new_colname := case_when(
        
        # Target visit was not expected due to death or early close-out
        .data[[expected_var]] == 0 ~ 77,
        
        # No valid EBF information within the cumulative visit range
        is.na(non_missing) | non_missing == 0 ~ 55,
        
        # Target visit is missing or has no valid EBF response
        !coalesce(target_observation, FALSE) ~ 55,
        
        # At least one valid observation indicates non-EBF
        any_zero ~ 0,
        
        # All available observations indicate EBF, including the target visit
        all_ones ~ 1,
        
        TRUE ~ 55
      ),
      
      # Retain visits where exclusive breastfeeding was interrupted
      !!new_visits_colname := if_else(
        .data[[new_colname]] == 0 & visits_zero != "",
        visits_zero,
        NA_character_
      )
    ) %>%
    select(all_of(id_vars), all_of(new_colname), all_of(new_visits_colname))
}

## Calculate cumulative EBF outcomes ----
ebf_6    <- calculate_ebf(mat_ebf, 6,    "EBF_BIRTH", "EBF_BIRTH_NON_EBF_VISITS")
ebf_6_7  <- calculate_ebf(mat_ebf, 6:7,  "EBF_PNC0",  "EBF_PNC0_NON_EBF_VISITS")
ebf_6_8  <- calculate_ebf(mat_ebf, 6:8,  "EBF_PNC1",  "EBF_PNC1_NON_EBF_VISITS")
ebf_6_9  <- calculate_ebf(mat_ebf, 6:9,  "EBF_PNC4",  "EBF_PNC4_NON_EBF_VISITS")
ebf_6_10 <- calculate_ebf(mat_ebf, 6:10, "EBF_PNC6",  "EBF_PNC6_NON_EBF_VISITS")
ebf_6_11 <- calculate_ebf(mat_ebf, 6:11, "EBF_PNC26", "EBF_PNC26_NON_EBF_VISITS")
ebf_6_12 <- calculate_ebf(mat_ebf, 6:12, "EBF_PNC52", "EBF_PNC52_NON_EBF_VISITS")


## Distribution of cumulative EBF status among infants with records ----
ebf_distribution <- bind_rows(
  ebf_6  %>% transmute(Visit = "BIRTH",  EBF = EBF_BIRTH),
  ebf_6_7  %>% transmute(Visit = "PNC0",  EBF = EBF_PNC0),
  ebf_6_8  %>% transmute(Visit = "PNC1",  EBF = EBF_PNC1),
  ebf_6_9  %>% transmute(Visit = "PNC4",  EBF = EBF_PNC4),
  ebf_6_10 %>% transmute(Visit = "PNC6",  EBF = EBF_PNC6),
  ebf_6_11 %>% transmute(Visit = "PNC26", EBF = EBF_PNC26),
  ebf_6_12 %>% transmute(Visit = "PNC52", EBF = EBF_PNC52)
) %>%
  group_by(Visit) %>%
  summarise(
    Total = n(),
    EBF_Yes = sum(EBF == 1, na.rm = TRUE),
    EBF_No = sum(EBF == 0, na.rm = TRUE),
    Missing = sum(EBF == 55 | is.na(EBF)),
    Closeout = sum(EBF == 77),
    
    Valid = EBF_Yes + EBF_No,
    Pct_Yes = if_else(Valid > 0, round(100 * EBF_Yes / Valid, 1), NA_real_),
    Pct_No = if_else(Valid > 0, round(100 * EBF_No / Valid, 1), NA_real_),
    Pct_Missing = round(100 * Missing / Total, 1),
    .groups = "drop"
  ) %>%
  arrange(match(Visit, c("BIRTH","PNC0", "PNC1", "PNC4",
                         "PNC6", "PNC26", "PNC52")))

ebf_distribution

#Create a long dataset, which has all the reasons by all the type_visit
## EBF long dataset ----
# Retain valid visit-specific observations only. Birth characteristics
# and MNH11 age discrepancy information are infant-level wide variables.
birth_vars <- setdiff(names(inf_feeding_birth), id_vars)

inf_ebf_long <- mat_ebf %>%
  semi_join(enrolled_livebirths, by = id_vars) %>%
  filter(EBF_AT_AGE %in% c(0, 1)) %>%
  select(-any_of(c("BRSTFEED_EXCL_FAORRES", "DOB", birth_vars))) %>%
  left_join(enrolled_livebirths, by = id_vars) %>%
  mutate(QUERY_NOTEBF = coalesce(QUERY_NOTEBF, 0)) %>%
  select(SITE, MOMID, PREGID, INFANTID, DOB, VISIT_DATE, TYPE_VISIT, AGE_VISIT, EBF_AT_AGE,
         SOURCE_FORM, QUERY_NOTEBF,
         NOT_EBF_FOODS, NOT_EBF_REASON,
         NOT_EBF_BREASTMILK, NOT_EBF_FORMULA, NOT_EBF_ANIMAL_MILK,
         NOT_EBF_WATER, NOT_EBF_GRUEL, NOT_EBF_HONEY, NOT_EBF_OTHER_FOOD,
         NOT_EBF_OTHER_FOOD_SPFY, starts_with("NOT_EBF_REASON"),
         NOT_EBF_OTHER_RSN_SPFY, everything()) %>%
  arrange(SITE, MOMID, PREGID, INFANTID, TYPE_VISIT, VISIT_DATE)

## Identify first observed non-exclusive breastfeeding ----
# Order by assigned visit type, then recorded assessment date. A birth
# history from MNH11 is assigned to visit 6 even when collected later.
# Age is the actual age at the assessment, not the exact onset of non-EBF.
# Do not treat the -5 age discrepancy code as an infant age.
inf_first_non_ebf <- mat_ebf %>%
  semi_join(enrolled_livebirths, by = id_vars) %>%
  filter(EBF_AT_AGE == 0, between(TYPE_VISIT, 6, 12)) %>%
  mutate(ASSESSMENT_AGE = as.numeric(as.Date(VISIT_DATE) - as.Date(DOB)),
         ASSESSMENT_AGE = if_else(ASSESSMENT_AGE >= 0, ASSESSMENT_AGE, NA_real_)) %>%
  group_by(across(all_of(id_vars))) %>%
  arrange(TYPE_VISIT, VISIT_DATE, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  transmute(SITE, MOMID, PREGID, INFANTID,
            FIRST_NON_EBF_VISIT = TYPE_VISIT,
            FIRST_NON_EBF_DATE = VISIT_DATE,
            AGE_FIRST_NON_EBF = ASSESSMENT_AGE,
            FIRST_NON_EBF_SOURCE = SOURCE_FORM)

test <- inf_ebf_long %>% 
  select (SITE, MOMID, PREGID, INFANTID, EBF_AT_AGE, NOT_EBF_FOODS, NOT_EBF_REASON, AGE_VISIT)  %>% 
  filter (EBF_AT_AGE == 0)

##EBF Wide dataset----  
#Basically, we want to combine all the answers in a cummulative way 
##This would ensure that we have: 
###1-all non-ebf reasons and non-ebf foods up unitl the timepoint we are looking at
###2-each infant would have one line

# function to summarise NOT-EBF info up to a visit range 
summarise_not_ebf <- function(data, visit_range, suffix) {
  
  clean_codes <- function(vec) {
    # vec = character vector like c("1,2", "55", "77", "0")
    
    # extract individual codes
    codes <- unique(unlist(str_split(vec, ",")))
    codes <- codes[codes != ""]
    
    # Case 1: all values missing (55, 77)
    if (all(codes %in% c("55", "77"))) {
      return("55")
    }
    
    # Remove 55 and 77 if ANY real codes exist
    real_codes <- codes[codes %in% c("1","2","3","4","5","6","7","8","9","88")]
    
    if (length(real_codes) > 0) {
      return(paste(sort(real_codes), collapse = ","))
    }
    
    # Case 2: all zero or empty
    if (all(codes %in% c("0"))) {
      return("0")
    }
    
    # Fallback (should not be needed)
    return("0")
  }
  
  data %>% 
    filter(between(TYPE_VISIT, min(visit_range), max(visit_range))) %>%
    group_by(SITE, MOMID, PREGID, INFANTID) %>%
    summarise(
      # ---- FOODS ----
      NOT_EBF_FOODS_tmp = {
        v <- NOT_EBF_FOODS[!is.na(NOT_EBF_FOODS)]
        clean_codes(v)
      },
      
      # ---- REASONS ----
      NOT_EBF_REASON_tmp = {
        v <- NOT_EBF_REASON[!is.na(NOT_EBF_REASON)]
        clean_codes(v)
      },
      
      # ---- other-food specify ----
      NOT_EBF_OTHER_FOOD_SPFY_tmp = {
        txt <- NOT_EBF_OTHER_FOOD_SPFY[
          !is.na(NOT_EBF_OTHER_FOOD_SPFY) &
            NOT_EBF_OTHER_FOOD_SPFY != "not_applicable" &
            NOT_EBF_OTHER_FOOD_SPFY != ""
        ]
        txt <- unique(txt)
        if (length(txt) == 0) NA_character_ else paste(txt, collapse = "; ")
      },
      
      # ---- other-reason specify ----
      NOT_EBF_OTHER_RSN_SPFY_tmp = {
        txt <- NOT_EBF_OTHER_RSN_SPFY[
          !is.na(NOT_EBF_OTHER_RSN_SPFY) &
            NOT_EBF_OTHER_RSN_SPFY != "not_applicable" &
            NOT_EBF_OTHER_RSN_SPFY != ""
        ]
        txt <- unique(txt)
        if (length(txt) == 0) NA_character_ else paste(txt, collapse = "; ")
      },
      
      .groups = "drop"
    ) %>%
    rename(
      !!paste0("NOT_EBF_FOODS_", suffix) := NOT_EBF_FOODS_tmp,
      !!paste0("NOT_EBF_REASON_", suffix) := NOT_EBF_REASON_tmp,
      !!paste0("NOT_EBF_OTHER_FOOD_SPFY_", suffix) := NOT_EBF_OTHER_FOOD_SPFY_tmp,
      !!paste0("NOT_EBF_OTHER_RSN_SPFY_", suffix) := NOT_EBF_OTHER_RSN_SPFY_tmp
    )
}


# make the wide NOT-EBF summaries for the all visit windows
# PNC0: TYPE_VISIT 6–7
not_ebf_6 <- summarise_not_ebf(mat_ebf, 6, "BIRTH")

not_ebf_6_7 <- summarise_not_ebf(mat_ebf, 6:7, "PNC0")

# PNC1: TYPE_VISIT 6–8
not_ebf_6_8 <- summarise_not_ebf(mat_ebf, 6:8, "PNC1")

# PNC4: TYPE_VISIT 6–9
not_ebf_6_9 <- summarise_not_ebf(mat_ebf, 6:9, "PNC4")

# PNC0: TYPE_VISIT 6–10
not_ebf_6_10 <- summarise_not_ebf(mat_ebf, 6:10, "PNC6")

# PNC1: TYPE_VISIT 6–11
not_ebf_6_11 <- summarise_not_ebf(mat_ebf, 6:11, "PNC26")

# PNC4: TYPE_VISIT 6–12
not_ebf_6_12 <- summarise_not_ebf(mat_ebf, 6:12, "PNC52")

#In order not to lose the dates, when these was taken
#Create function to get the dates by PNC visits
get_pnc_visit_date <- function(data, visit_range, new_colname) {
  data %>%
    filter(between(TYPE_VISIT, min(visit_range), max(visit_range))) %>%
    group_by(SITE, MOMID, PREGID, INFANTID) %>%
    summarise(
      !!new_colname := if (all(is.na(VISIT_DATE))) {
        as.Date(NA)
      } else {
        max(VISIT_DATE, na.rm = TRUE)  # most recent visit date in that window
      },
      .groups = "drop"
    )
}

birth_dates <- get_pnc_visit_date(mat_ebf, 6, "VISIT_DATE_BIRTH")
pnc0_dates  <- get_pnc_visit_date(mat_ebf, 6:7,  "VISIT_DATE_PNC0")
pnc1_dates  <- get_pnc_visit_date(mat_ebf, 6:8,  "VISIT_DATE_PNC1")
pnc4_dates  <- get_pnc_visit_date(mat_ebf, 6:9,  "VISIT_DATE_PNC4")
pnc6_dates  <- get_pnc_visit_date(mat_ebf, 6:10, "VISIT_DATE_PNC6")
pnc26_dates <- get_pnc_visit_date(mat_ebf, 6:11, "VISIT_DATE_PNC26")
pnc52_dates <- get_pnc_visit_date(mat_ebf, 6:12, "VISIT_DATE_PNC52")

#join EBF (wide) + NOT-EBF (wide) onto the per-visit data 
# Start from the enrolled live-born cohort, including infants without feeding records.
# Use the same eligible cohort defined at the beginning of the script.
inf_ebf_wide <- enrolled_livebirths %>%
  left_join(inf_feeding_birth, by = id_vars) %>%
  mutate(MNH11_AGE_VISIT_ORIGINAL = if_else(
    AGE_AT_BIRTH_DISCREPANCY == 1, MNH11_AGE_VISIT_ORIGINAL, NA_real_)) %>%
  # Retain only expected visit indicators
  left_join(
    inf_expected_visits %>% select(all_of(id_vars), starts_with("EXPECTED_")),
    by = id_vars
  ) %>%
  left_join(inf_first_non_ebf, by = id_vars) %>%
  left_join(birth_dates, by = id_vars) %>%
  left_join(ebf_6, by = id_vars) %>%
  left_join(not_ebf_6, by = id_vars) %>%
  left_join(pnc0_dates,  by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(pnc1_dates,  by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(pnc4_dates,  by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(pnc6_dates,  by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(pnc26_dates, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(pnc52_dates, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(ebf_6_7,  by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(ebf_6_8,  by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(ebf_6_9,  by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(ebf_6_10, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(ebf_6_11, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(ebf_6_12, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  # add wide NOT-EBF summaries
  left_join(not_ebf_6_7, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(not_ebf_6_8, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(not_ebf_6_9, by = c("SITE","MOMID","PREGID","INFANTID"))%>%
  left_join(not_ebf_6_10, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(not_ebf_6_11, by = c("SITE","MOMID","PREGID","INFANTID")) %>%
  left_join(not_ebf_6_12, by = c("SITE","MOMID","PREGID","INFANTID")) 

## Preserve missing and not-expected codes ----
outcomes <- paste0("EBF_", c("BIRTH", "PNC0", "PNC1", "PNC4", "PNC6", "PNC26", "PNC52"))

inf_ebf_wide <- inf_ebf_wide %>%
  mutate(across(all_of(outcomes), ~ if_else(.x %in% c(0, 1, 55, 77), .x, 55))) %>%
  relocate(any_of(c("MNH11_VISIT_DATE", "MNH11_AGE_VISIT_ORIGINAL",
                    "AGE_AT_BIRTH_DISCREPANCY", "BF_INIT_TIMING", "BF_INIT_WITHIN_1HR")),
           starts_with("FEED_ASSIST_"), .after = DOB)

## Distribution of cumulative EBF status among enrolled live births ----
ebf_distribution_cohort <- inf_ebf_wide %>%
  select(all_of(id_vars), all_of(outcomes)) %>%
  pivot_longer(all_of(outcomes), names_to = "Visit", values_to = "EBF") %>%
  mutate(Visit = sub("^EBF_", "", Visit)) %>%
  group_by(Visit) %>%
  summarise(
    Total = n(), EBF_Yes = sum(EBF == 1), EBF_No = sum(EBF == 0),
    Missing = sum(EBF == 55), Not_expected = sum(EBF == 77),
    Valid = EBF_Yes + EBF_No,
    Expected_or_unknown = Total - Not_expected,
    Pct_Yes = if_else(Valid > 0, round(100 * EBF_Yes / Valid, 1), NA_real_),
    Pct_No = if_else(Valid > 0, round(100 * EBF_No / Valid, 1), NA_real_),
    Pct_Missing = if_else(Expected_or_unknown > 0,
                          round(100 * Missing / Expected_or_unknown, 1), NA_real_),
    .groups = "drop"
  ) %>%
  arrange(match(Visit, sub("^EBF_", "", outcomes)))

print(ebf_distribution_cohort)

## Check cohort eligibility and valid long observations ----
stopifnot(
  nrow(inf_ebf_wide) == nrow(enrolled_livebirths),
  !anyDuplicated(inf_ebf_wide[id_vars]),
  nrow(anti_join(inf_ebf_long, enrolled_livebirths, by = id_vars)) == 0,
  all(inf_ebf_long$EBF_AT_AGE %in% c(0, 1))
)

# *****************************************************************************
# 7. Save the Dataset ----
# *****************************************************************************
write.csv(inf_ebf_long, paste0(path_to_save, "/INF_EBF_LONG",".csv"), row.names=FALSE)
write.csv(inf_ebf_wide, paste0(path_to_save, "/INF_EBF_WIDE", ".csv"), row.names=FALSE)

write.csv(inf_ebf_wide, paste0(path_to_tnt, "/INF_EBF_WIDE.csv"), na="", row.names=FALSE)
write.csv(inf_ebf_long, paste0(path_to_tnt, "/INF_EBF_LONG.csv"), na="", row.names=FALSE)


