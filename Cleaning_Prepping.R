
# ==================================================================
# Set up
# ==================================================================

# ---------------------------------------------- Loading packages
library(data.table)
library(tidyverse)
library(lubridate)
library(janitor)

# ---------------------------------------------- Setting working directory
# Set the working directory to the project folder before running.

# ==================================================================
# Importing Data
# ==================================================================

# ---------------------------------------------- Year info
nadac_years <- 2023:2026
fda_years <- 2022:2025

# ---------------------------------------------- Importing NADAC data
nadac_raw <- bind_rows(lapply(nadac_years, function(y) {
  
  fread(
    paste0("data/raw/nadac/nadac_", y, ".csv"),
    colClasses = "character"
  ) %>%
    clean_names()
  
}))

# ---------------------------------------------- Importing FDA product data
product_raw <- bind_rows(lapply(fda_years, function(y) {
  
  fread(
    paste0("data/raw/fda/ndc_", y, "/product.txt"),
    sep = "\t",
    quote = "",
    colClasses = "character"
  ) %>%
    clean_names() %>%
    mutate(snapshot_year = y)
  
}))

# ---------------------------------------------- Importing FDA package data
package_raw <- bind_rows(lapply(fda_years, function(y) {
  
  fread(
    paste0("data/raw/fda/ndc_", y, "/package.txt"),
    sep = "\t",
    quote = "",
    colClasses = "character"
  ) %>%
    clean_names() %>%
    mutate(snapshot_year = y)
  
}))


# ==================================================================
# Initial Data Exploration
# ==================================================================

# ---------------------------------------------- Checking dataset dimensions

dim(nadac_raw)
dim(product_raw)
dim(package_raw)

# ---------------------------------------------- Checking variable names and types

glimpse(nadac_raw)
glimpse(product_raw)
glimpse(package_raw)

# ---------------------------------------------- Checking for missingness

colSums(is.na(nadac_raw))
colSums(is.na(product_raw))
colSums(is.na(package_raw))

colSums(nadac_raw == "", na.rm = TRUE)
colSums(product_raw == "", na.rm = TRUE)
colSums(package_raw == "", na.rm = TRUE)

# ---------------------------------------------- Looking at relevant categorical variables

table(nadac_raw$pricing_unit, useNA = "ifany")

table(
  nadac_raw$classification_for_rate_setting,
  useNA = "ifany"
)

table(nadac_raw$otc, useNA = "ifany")

table(product_raw$dosageformname, useNA = "ifany")

table(product_raw$routename, useNA = "ifany")

table(package_raw$sample_package, useNA = "ifany")


# Each row: one published acquisition cost record
# for a pharmaceutical package NDC on a reporting date

# Classification for rate setting:
### G      -> Treated as generic for NADAC rate calculation
### B      -> Treated as brand for NADAC rate calculation
### B-ANDA -> Treated as brand but approved under an ANDA
### B-BIO  -> Biosimilar treated as brand for rate calculation


# ==================================================================
# Cleaning NADAC
# ==================================================================

# ---------------------------------------------- Selecting relevant variables

nadac <- nadac_raw %>%
  select(
    ndc,
    ndc_description,
    nadac_per_unit,
    effective_date,
    as_of_date,
    pricing_unit,
    otc,
    classification_for_rate_setting
  )

# ---------------------------------------------- Converting variable types

nadac <- nadac %>%
  mutate(
    nadac_per_unit = as.numeric(nadac_per_unit),
    effective_date = mdy(effective_date),
    as_of_date = mdy(as_of_date)
  )

# ---------------------------------------------- Removing invalid observations

nadac <- nadac %>%
  filter(
    str_detect(ndc, "^\\d{11}$"),
    is.finite(nadac_per_unit),
    nadac_per_unit > 0,
    !is.na(as_of_date),
    !is.na(effective_date),
    effective_date <= as_of_date
  )

dim(nadac)

# ---------------------------------------------- Reducing data to monthly observations

nadac <- nadac %>%
  mutate(month = floor_date(as_of_date, "month")) %>%
  filter(month < as.Date("2026-12-01")) %>%
  group_by(month) %>%
  filter(as_of_date == max(as_of_date)) %>%
  ungroup()

dim(nadac)
range(nadac$month)

# ---------------------------------------------- Handling duplicate values

nadac <- distinct(nadac)

# Identify conflicting package-month records

nadac %>%
  count(ndc, month) %>%
  filter(n > 1)

# Remove ambiguous package-month records

nadac <- nadac %>%
  group_by(ndc, month) %>%
  filter(n() == 1) %>%
  ungroup()

dim(nadac)


# ==================================================================
# Cleaning FDA
# ==================================================================

# ---------------------------------------------- Selecting relevant product variables

product <- product_raw %>%
  select(
    snapshot_year,
    productid,
    productndc,
    dosageformname,
    routename,
    startmarketingdate,
    substancename,
    active_numerator_strength,
    active_ingred_unit
  )

# ---------------------------------------------- Selecting relevant package variables

package <- package_raw %>%
  select(
    snapshot_year,
    productid,
    productndc,
    ndcpackagecode,
    sample_package
  )

# ---------------------------------------------- Fixing invalid encoding values

fix_encoding <- function(x) {
  
  invalid <- !is.na(x) & !validUTF8(x)
  
  x[invalid] <- iconv(
    x[invalid],
    from = "CP1252",
    to = "UTF-8",
    sub = "byte"
  )
  
  x
}

product <- product %>%
  mutate(across(where(is.character), fix_encoding))

package <- package %>%
  mutate(across(where(is.character), fix_encoding))

# ---------------------------------------------- Creating product start date

product <- product %>%
  mutate(
    product_start_date = ymd(startmarketingdate),
    dosageformname = str_to_upper(str_squish(dosageformname)),
    routename = str_to_upper(str_squish(routename))
  ) %>%
  select(-startmarketingdate)

# ---------------------------------------------- Handling duplicates

product <- distinct(product)
package <- distinct(package)

product <- product %>%
  group_by(snapshot_year, productid, productndc) %>%
  filter(n() == 1) %>%
  ungroup()

# ---------------------------------------------- Combining FDA datasets

fda <- package %>%
  inner_join(
    product,
    by = c("snapshot_year", "productid", "productndc"),
    relationship = "many-to-one"
  )

dim(fda)
glimpse(fda)


# ==================================================================
# Standardizing NDC Identifiers
# ==================================================================

# ---------------------------------------------- Retaining FDA NDC formats

fda <- fda %>%
  filter(
    str_detect(
      ndcpackagecode,
      "^(\\d{4}-\\d{4}-\\d{2}|\\d{5}-\\d{3}-\\d{2}|\\d{5}-\\d{4}-\\d{1})$"
    )
  )

# ---------------------------------------------- Separating NDC segments

fda <- fda %>%
  separate(
    ndcpackagecode,
    into = c("labeler_code", "product_code", "package_code"),
    sep = "-"
  )

# ---------------------------------------------- Creating an 11-digit NDC

fda <- fda %>%
  mutate(
    ndc = paste0(
      str_pad(labeler_code, 5, pad = "0"),
      str_pad(product_code, 4, pad = "0"),
      str_pad(package_code, 2, pad = "0")
    )
  )

# ---------------------------------------------- Retaining relevant FDA variables

fda <- fda %>%
  select(
    ndc,
    snapshot_year,
    dosageformname,
    routename,
    product_start_date,
    sample_package,
    substancename,
    active_numerator_strength,
    active_ingred_unit
  ) %>%
  distinct()

# ---------------------------------------------- Removing conflicting records

fda <- fda %>%
  group_by(ndc, snapshot_year) %>%
  filter(n() == 1) %>%
  ungroup()


# ==================================================================
# Combining FDA and NADAC Data
# ==================================================================

nadac <- nadac %>%
  mutate(snapshot_year = year(as_of_date) - 1)

df <- nadac %>%
  inner_join(
    fda,
    by = c("ndc", "snapshot_year"),
    relationship = "many-to-one"
  )

# ---------------------------------------------- Checking matching

nrow(nadac)
nrow(df)

100 * nrow(df) / nrow(nadac)

glimpse(df)


# ==================================================================
# Defining Study Population
# ==================================================================

n_matched <- nrow(df)

# ---------------------------------------------- Individual pricing units

df <- df %>%
  filter(pricing_unit == "EA")

n_each <- nrow(df)

# ---------------------------------------------- Oral products

df <- df %>%
  filter(str_detect(routename, "\\bORAL\\b"))

n_oral <- nrow(df)

# ---------------------------------------------- Tablets and capsules

df <- df %>%
  filter(str_detect(dosageformname, "^TABLET|^CAPSULE"))

n_tablet_capsule <- nrow(df)

# ---------------------------------------------- Nonsample packages

df <- df %>%
  filter(sample_package == "N")

n_nonsample <- nrow(df)

# ---------------------------------------------- Single active ingredient

df <- df %>%
  filter(
    !is.na(substancename),
    substancename != "",
    !str_detect(substancename, ";")
  )

n_single <- nrow(df)

# ---------------------------------------------- Comparable strength units

df <- df %>%
  filter(
    active_ingred_unit %in% c("mg/1", "ug/1", "g/1")
  )

n_strength_units <- nrow(df)


# ==================================================================
# Preparing Variables for Analysis
# ==================================================================

df <- df %>%
  mutate(
    
    # NADAC rate-setting classification
    classification = case_when(
      classification_for_rate_setting == "G" ~ "Generic",
      classification_for_rate_setting %in%
        c("B", "B-ANDA", "B-BIO") ~ "Brand",
      TRUE ~ NA_character_
    ),
    
    # Years since reported marketing start
    product_age = as.numeric(
      as_of_date - product_start_date
    ) / 365.25,
    
    # Tablet or capsule
    dosage_group = case_when(
      str_detect(dosageformname, "^TABLET") ~ "Tablet",
      str_detect(dosageformname, "^CAPSULE") ~ "Capsule"
    ),
    
    # Release formulation
    release_type = case_when(
      str_detect(dosageformname, "EXTENDED RELEASE") ~ "Extended",
      str_detect(dosageformname, "DELAYED RELEASE") ~ "Delayed",
      TRUE ~ "Other"
    ),
    
    year = year(month)
    
  )

# ---------------------------------------------- Active ingredient

df <- df %>%
  mutate(
    active_ingredient = str_squish(str_to_upper(substancename))
  )

# ---------------------------------------------- Standardizing strength

df <- df %>%
  mutate(
    strength = as.numeric(active_numerator_strength),
    
    strength_mg = case_when(
      active_ingred_unit == "mg/1" ~ strength,
      active_ingred_unit == "ug/1" ~ strength / 1000,
      active_ingred_unit == "g/1" ~ strength * 1000
    )
  )

# ---------------------------------------------- Checking standardized strength

summary(df$strength_mg)

sum(is.na(df$strength_mg))

sum(df$strength_mg <= 0, na.rm = TRUE)

# ---------------------------------------------- Removing invalid strengths

df <- df %>%
  filter(
    is.finite(strength_mg),
    strength_mg > 0
  )

n_valid_strength <- nrow(df)

# ---------------------------------------------- Selecting final variables

df <- df %>%
  select(
    ndc,
    ndc_description,
    month,
    year,
    nadac_per_unit,
    classification,
    otc,
    product_age,
    dosage_group,
    release_type,
    active_ingredient,
    strength_mg
  ) %>%
  rename(price = nadac_per_unit)

# ---------------------------------------------- Handling incomplete observations

colSums(is.na(df))

n_before <- nrow(df)

df <- df %>%
  filter(
    otc %in% c("Y", "N"),
    is.finite(product_age),
    product_age >= 0
  ) %>%
  drop_na()

n_before - nrow(df)

# ---------------------------------------------- Converting categorical variables into factors

df <- df %>%
  mutate(
    
    classification = factor(
      classification,
      levels = c("Generic", "Brand")
    ),
    
    otc = factor(
      otc,
      levels = c("N", "Y")
    ),
    
    dosage_group = factor(
      dosage_group,
      levels = c("Tablet", "Capsule")
    ),
    
    release_type = factor(
      release_type,
      levels = c("Other", "Delayed", "Extended")
    )
  )


# ==================================================================
# Examining Final Analytical Dataset
# ==================================================================

# ---------------------------------------------- Summarizing variable preparation

population_summary <- tibble(
  stage = c(
    "Original NADAC",
    "Monthly cleaned NADAC",
    "Matched FDA",
    "Individual pricing unit",
    "Oral products",
    "Tablets and capsules",
    "Nonsample packages",
    "Single active ingredient",
    "Comparable strength units",
    "Valid standardized strength",
    "Final dataset"
  ),
  
  observations = c(
    nrow(nadac_raw),
    nrow(nadac),
    n_matched,
    n_each,
    n_oral,
    n_tablet_capsule,
    n_nonsample,
    n_single,
    n_strength_units,
    n_valid_strength,
    nrow(df)
  )
)

population_summary

# ---------------------------------------------- Examining the final dataset

dim(df)

glimpse(df)

summary(df)

colSums(is.na(df))

n_distinct(df$ndc)

n_distinct(df$active_ingredient)

table(df$year)

# ---------------------------------------------- Checking for duplicate observations

df %>%
  count(ndc, month) %>%
  filter(n > 1)

# ---------------------------------------------- Most frequently observed ingredients

df %>%
  count(active_ingredient, sort = TRUE) %>%
  head(50)


# ==================================================================
# Saving Cleaned and Prepped Dataset
# ==================================================================

saveRDS(df, "data/analysis_data_2.rds")


# ==================================================================
# Preparing Additional FDA Information for Shiny
# ==================================================================

# Additional FDA information is used for interactive exploration
# and is not included in the statistical models.

# ---------------------------------------------- Selecting additional product variables

fda_info <- product_raw %>%
  as_tibble() %>%
  select(
    snapshot_year,
    productid,
    productndc,
    proprietaryname,
    proprietarynamesuffix,
    nonproprietaryname,
    labelername,
    pharm_classes,
    deaschedule,
    producttypename,
    marketingcategoryname,
    startmarketingdate,
    dosageformname,
    routename
  ) %>%
  mutate(across(where(is.character), fix_encoding)) %>%
  distinct()

# ---------------------------------------------- Removing conflicting product records

fda_info <- fda_info %>%
  group_by(snapshot_year, productid, productndc) %>%
  filter(n() == 1) %>%
  ungroup()

# ---------------------------------------------- Selecting additional package variables

package_info <- package_raw %>%
  as_tibble() %>%
  select(
    snapshot_year,
    productid,
    productndc,
    ndcpackagecode,
    packagedescription
  ) %>%
  mutate(across(where(is.character), fix_encoding)) %>%
  distinct()

# ---------------------------------------------- Combining FDA information

fda_lookup <- package_info %>%
  inner_join(
    fda_info,
    by = c("snapshot_year", "productid", "productndc"),
    relationship = "many-to-one"
  )

# ---------------------------------------------- Retaining valid NDC formats

fda_lookup <- fda_lookup %>%
  filter(
    str_detect(
      ndcpackagecode,
      "^(\\d{4}-\\d{4}-\\d{2}|\\d{5}-\\d{3}-\\d{2}|\\d{5}-\\d{4}-\\d{1})$"
    )
  )

# ---------------------------------------------- Standardizing NDC identifiers

fda_lookup <- fda_lookup %>%
  separate(
    ndcpackagecode,
    into = c("labeler_code", "product_code", "package_code"),
    sep = "-"
  ) %>%
  mutate(
    ndc = paste0(
      str_pad(labeler_code, 5, pad = "0"),
      str_pad(product_code, 4, pad = "0"),
      str_pad(package_code, 2, pad = "0")
    )
  )

# ---------------------------------------------- Preparing product names and dates

fda_lookup <- fda_lookup %>%
  mutate(
    product_name = str_squish(
      paste(
        coalesce(proprietaryname, ""),
        coalesce(proprietarynamesuffix, "")
      )
    ),
    
    marketing_start = ymd(startmarketingdate)
  ) %>%
  select(
    ndc,
    snapshot_year,
    product_name,
    nonproprietaryname,
    labelername,
    pharm_classes,
    deaschedule,
    producttypename,
    marketingcategoryname,
    marketing_start,
    dosageformname,
    routename,
    packagedescription
  ) %>%
  distinct()

# ---------------------------------------------- Removing ambiguous NDC-year matches

fda_lookup <- fda_lookup %>%
  group_by(ndc, snapshot_year) %>%
  filter(n() == 1) %>%
  ungroup() %>%
  mutate(fda_matched = TRUE)

# ---------------------------------------------- Joining additional FDA information

df_explore <- df %>%
  mutate(snapshot_year = year - 1) %>%
  left_join(
    fda_lookup,
    by = c("ndc", "snapshot_year"),
    relationship = "many-to-one"
  )

# ---------------------------------------------- Verifying the join

dim(df)
dim(df_explore)

stopifnot(nrow(df_explore) == nrow(df))

stopifnot(
  identical(
    df,
    select(df_explore, all_of(names(df)))
  )
)

stopifnot(all(df_explore$fda_matched %in% TRUE))

df_explore %>%
  summarize(
    observations = n(),
    match_percentage = 100 * mean(!is.na(fda_matched)),
    unique_ndcs = n_distinct(ndc),
    ingredients = n_distinct(active_ingredient),
    product_names = n_distinct(product_name),
    labelers = n_distinct(labelername)
  )

# ---------------------------------------------- Checking completeness

info_variables <- c(
  "product_name",
  "nonproprietaryname",
  "labelername",
  "pharm_classes",
  "deaschedule",
  "producttypename",
  "marketingcategoryname",
  "marketing_start",
  "dosageformname",
  "routename",
  "packagedescription"
)

data.frame(
  variable = info_variables,
  
  percent_complete = sapply(
    info_variables,
    function(v) {
      
      x <- as.character(df_explore[[v]])
      
      round(
        100 * mean(!is.na(x) & trimws(x) != ""),
        2
      )
    }
  )
)


# ==================================================================
# Preparing Pharmacologic Class Information
# ==================================================================

# ---------------------------------------------- Extracting established pharmacologic classes

classes_matched <- df_explore %>%
  select(
    active_ingredient,
    pharm_classes
  ) %>%
  distinct() %>%
  filter(!is.na(pharm_classes)) %>%
  separate_rows(
    pharm_classes,
    sep = "(?<=\\]),\\s*"
  ) %>%
  filter(str_detect(pharm_classes, "\\[EPC\\]$")) %>%
  transmute(
    active_ingredient,
    
    pharmacologic_class = str_remove(
      pharm_classes,
      "\\s*\\[EPC\\]$"
    )
  ) %>%
  distinct()

# ---------------------------------------------- Examining pharmacologic classes

n_distinct(classes_matched$active_ingredient)

n_distinct(classes_matched$pharmacologic_class)

classes_matched %>%
  count(pharmacologic_class, sort = TRUE) %>%
  head(30)

# ---------------------------------------------- Examining class coverage

df_explore %>%
  summarize(
    ingredients = n_distinct(active_ingredient),
    
    ingredients_with_class = n_distinct(
      active_ingredient[
        active_ingredient %in%
          classes_matched$active_ingredient
      ]
    ),
    
    percent_observations_with_class = 100 * mean(
      active_ingredient %in%
        classes_matched$active_ingredient
    )
  )


# ==================================================================
# Investigating Shared NADAC Rates
# ==================================================================

# ---------------------------------------------- Grouping comparable medications

shared_rates <- df_explore %>%
  filter(month == max(month)) %>%
  group_by(
    active_ingredient,
    strength_mg,
    dosageformname,
    routename,
    classification
  ) %>%
  summarize(
    ndcs = n_distinct(ndc),
    labelers = n_distinct(labelername),
    unique_rates = n_distinct(price),
    .groups = "drop"
  ) %>%
  filter(labelers > 1)

# ---------------------------------------------- Examining shared rates

nrow(shared_rates)

table(shared_rates$unique_rates)

100 * mean(shared_rates$unique_rates == 1)

shared_rates %>%
  arrange(desc(labelers)) %>%
  head(20)


# ==================================================================
# Saving Shiny Datasets
# ==================================================================

saveRDS(df_explore, "data/shiny_data.rds")

saveRDS(classes_matched, "data/shiny_classes.rds")
