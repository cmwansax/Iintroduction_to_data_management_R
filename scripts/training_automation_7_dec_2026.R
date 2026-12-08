# R DATA MANAGEMENT TRAINING
# FINAL SESSION: AUTOMATION
# Date: 7 December 2026
# Trainer: Thomas G Gachie

# DO NOT DELETE EARLIER CODE

# WHAT THOMAS IS EXPLAINING:
# Indicators and automation
#Monitoring indicator something like 
#>table(monitoring_indicators$s1_sample provided)
#monitor the indicators based on where the system might break
#11:55_ Tg explains we created a variable called sample provided today and we
#left for a meeting for my study at 12:00hrs but left phone recording

# I am back for the afternoon session, and its 14:00. the slide shown
#is "writing our first function"; 
#He is now explaining the part on testing functions I am pasting a code shared
#by a colleague in the training
# FILES BEING USED:
#  
# 

# CODE SHARED TODAY:
# THIS WAS SHARED AT THE END OFMORNING SESSION WHILE I WAS AWAY
# FYI:
#
# See you in a few minutes
#
# circle1 <- c(radius = 1, circumference = 2*pi*1, area = pi*1^2) circle6 <-
# c(radius = 6, circumference = 2*pi*6, area = pi*6^2) circle1 circle6
#
# area_cirum_formula <- function(radius){
# #   circumference = 2*pi*radius #   area = pi*radius^2
#
# return(c(radius = radius, circumference = circumference, area = area)) } #call
# the function area_cirum_formula(6) area_cirum_formula(0.66)
#
#
# # ERRORS OR QUESTIONS:
# 

# 15:20 - Thomas calculates eligible count
# 15:25 - denominator for invited percentage is eligible
# 15:31 - groups by community and sex using ...
# 15:40 - process table object called process_table

#############################################################################
#############################################################################

# =============================================================================
# R FOR DATA MANAGEMENT TRAINING
# FINAL TRAINING DAYS: FUNCTIONS AND AUTOMATION
# DATE: 7 DECEMBER 2026
# TRAINER: THOMAS G GACHIE
# =============================================================================
#
# PURPOSE OF THIS SCRIPT
#
# This script reconstructs today's lesson in sequence:
#
# 1. Check that R is working
# 2. Understand repeated calculations
# 3. Convert repeated calculations into functions
# 4. Create percentage functions
# 5. Pass an entire dataset into a function
# 6. Pass flexible grouping variables using ...
# 7. Start building process tables
# 8. Identify records breaking expected process flows
# 9. Export records requiring follow-up
#
# IMPORTANT
#
# - This is my personal training script.
# - It does not replace the original class script.
# - Run one section at a time using Ctrl+Enter.
# - Do not run the whole script using Source yet.
# - Sections using monitoring_indicators require the main data-management
#   workflow to have been run first.
#
# =============================================================================


# =============================================================================
# 1. LOAD PACKAGES
# =============================================================================
#
# dplyr is used for:
#
# - filter()
# - select()
# - mutate()
# - group_by()
# - summarise()
# - count()
#
# writexl is used for:
#
# - write_xlsx()

library(dplyr)

library(writexl)


# =============================================================================
# 2. CHECK THAT R IS WORKING
# =============================================================================
#
# These commands are safe.
# They do not change the data.

1 + 1

getwd()

list.files()


# 1 + 1 checks that R is responding.
#
# getwd() shows the current working directory.
#
# list.files() shows the files and folders in the current working directory.


# =============================================================================
# 3. MANUAL CIRCLE CALCULATIONS
# =============================================================================
#
# SOURCE:
# Code shared by Simone following the morning session.
#
# PURPOSE:
#
# Show what happens when we repeat the same calculation using
# different inputs.


circle1 <- c(
  radius = 1,
  circumference = 2 * pi * 1,
  area = pi * 1^2
)


circle6 <- c(
  radius = 6,
  circumference = 2 * pi * 6,
  area = pi * 6^2
)


# Display the results

circle1

circle6


# LESSON:
#
# The calculations work, but the same formulas have been written twice.
#
# For every new radius, we would have to repeat:
#
# circumference = 2 * pi * radius
#
# area = pi * radius^2
#
# A function allows us to write the calculation once and then reuse it.


# =============================================================================
# 4. CONVERT THE CIRCLE CALCULATION INTO A FUNCTION
# =============================================================================
#
# INPUT:
#
# radius
#
# OUTPUT:
#
# A named vector containing:
#
# - radius
# - circumference
# - area


area_cirum_formula <- function(radius) {

  circumference <- 2 * pi * radius

  area <- pi * radius^2

  return(
    c(
      radius = radius,
      circumference = circumference,
      area = area
    )
  )

}


# Call the function using different radius values

area_cirum_formula(6)

area_cirum_formula(0.66)


# LESSON:
#
# The function contains the repeated calculation.
#
# The value supplied when calling the function becomes the radius.
#
# In:
#
# area_cirum_formula(6)
#
# radius = 6
#
# In:
#
# area_cirum_formula(0.66)
#
# radius = 0.66
#
# General structure:
#
# function_name <- function(input) {
#
#   operations carried out on the input
#
#   return(output)
#
# }


# =============================================================================
# 5. PERCENTAGE FUNCTION 1
# =============================================================================
#
# PURPOSE:
#
# Calculate a percentage and return the percentage as a number.
#
# INPUTS:
#
# num  = numerator
# deno = denominator
#
# CALCULATION:
#
# 100 * numerator / denominator


percent1 <- function(num, deno) {

  100 * num / deno

}


# Test the function

percent1(10, 100)

percent1(25, 50)


# Expected results:
#
# percent1(10, 100) = 10
#
# percent1(25, 50) = 50


# =============================================================================
# 6. PERCENTAGE FUNCTION 2: FORMATTED OUTPUT
# =============================================================================
#
# PURPOSE:
#
# Present the numerator and percentage together.
#
# Example:
#
# 10 (10%)
#
# This is useful when creating monitoring and process tables.
#
# NOTE:
#
# The version shared after the morning session contained incomplete
# brackets and function calls. This is the corrected runnable version.


percent <- function(num, deno) {

  paste0(
    num,
    " (",
    round(100 * num / deno, 1),
    "%)"
  )

}


# Test the function

percent(10, 100)

percent(25, 50)


# Expected results:
#
# "10 (10%)"
#
# "25 (50%)"


# IMPORTANT:
#
# percent1() returns a numerical percentage.
#
# percent() returns a character string formatted for a table.
#
# For example:
#
# percent1(25, 50)
#
# returns:
#
# 50
#
# while:
#
# percent(25, 50)
#
# returns:
#
# "25 (50%)"


# =============================================================================
# 7. PROTECT THE PERCENTAGE FUNCTION AGAINST ZERO DENOMINATORS
# =============================================================================
#
# Dividing by zero produces Inf or NaN.
#
# This safer version returns NA when the denominator is:
#
# - zero;
# - missing.


percent_safe <- function(num, deno) {

  if (is.na(deno) || deno == 0) {

    return(NA_character_)

  }

  paste0(
    num,
    " (",
    round(100 * num / deno, 1),
    "%)"
  )

}


# Test the safer function

percent_safe(10, 100)

percent_safe(0, 0)


# Expected results:
#
# "10 (10%)"
#
# NA


# =============================================================================
# 8. FUNCTIONS CAN TAKE AN ENTIRE DATASET AS INPUT
# =============================================================================
#
# THOMAS'S EXPLANATION:
#
# A function does not have to receive only a number.
#
# A function can receive:
#
# - a number;
# - text;
# - a vector;
# - a variable;
# - an entire dataset.
#
# In the function below, data represents the entire dataset.


count_records <- function(data) {

  nrow(data)

}


# Test the function using a dataset built into R

count_records(mtcars)


# In:
#
# count_records(mtcars)
#
# data = mtcars
#
# The complete mtcars dataset is passed into the function.
#
# The function returns the number of rows in that dataset.


# =============================================================================
# 9. SUMMARISE AN ENTIRE DATASET
# =============================================================================
#
# A function can take a dataset and return a summary table.


summarise_dataset <- function(data) {

  data |>
    summarise(
      total_records = n()
    )

}


# Test using the built-in mtcars dataset

summarise_dataset(mtcars)


# The training equivalent would be:
#
# summarise_dataset(monitoring_indicators)
#
# Do not run that version until monitoring_indicators exists.


# =============================================================================
# 10. FUNCTIONS CAN RETURN A COMPLETE DATASET
# =============================================================================
#
# A function does not have to return only one number.
#
# It can:
#
# - filter records;
# - select variables;
# - create new variables;
# - return the resulting dataset.
#
# The function below is defined now, but it is not called yet.


eligible_not_invited_function <- function(data) {

  data |>
    filter(
      eligible == 1,
      invited != 1
    ) |>
    select(
      census_date,
      pin_community_code,
      census_block_number,
      census_sex
    ) |>
    mutate(
      add_a_reason_here = " "
    )

}


# When monitoring_indicators is available, this function could be called as:
#
# eligible_not_invited_function(monitoring_indicators)
#
# To keep the result:
#
# eligible_not_invited <-
#   eligible_not_invited_function(monitoring_indicators)


# =============================================================================
# 11. MAKE THE FUNCTION FLEXIBLE USING ...
# =============================================================================
#
# The three dots:
#
# ...
#
# allow a function to accept additional arguments.
#
# In today's lesson, ... is being used to pass grouping variables.
#
# This means that the same function can group the data by:
#
# - community;
# - sex;
# - census block;
# - community and sex;
# - community, census block and sex.
#
# The function does not have to be rewritten for each grouping.


count_by_group <- function(data, ...) {

  data |>
    count(...)

}


# Test the function using the built-in mtcars dataset

count_by_group(
  mtcars,
  cyl
)


count_by_group(
  mtcars,
  gear
)


count_by_group(
  mtcars,
  cyl,
  gear
)


# Explanation:
#
# In:
#
# count_by_group(mtcars, cyl)
#
# data = mtcars
#
# ... = cyl
#
# In:
#
# count_by_group(mtcars, cyl, gear)
#
# data = mtcars
#
# ... = cyl and gear


# Potential monitoring examples:
#
# count_by_group(
#   monitoring_indicators,
#   pin_community_code
# )
#
# count_by_group(
#   monitoring_indicators,
#   census_sex
# )
#
# count_by_group(
#   monitoring_indicators,
#   pin_community_code,
#   census_sex
# )


# =============================================================================
# 12. FLEXIBLE SUMMARY FUNCTION
# =============================================================================
#
# This function uses ... inside group_by().
#
# It returns the number of records for each group supplied when
# the function is called.


monitoring_summary <- function(data, ...) {

  data |>
    group_by(...) |>
    summarise(
      total_records = n(),
      .groups = "drop"
    )

}


# Test using the built-in mtcars dataset

monitoring_summary(
  mtcars,
  cyl
)


monitoring_summary(
  mtcars,
  cyl,
  gear
)


# LESSON:
#
# data represents the entire dataset.
#
# ... represents the grouping variable or variables.
#
# The same function can therefore produce summaries at different levels.


# =============================================================================
# 13. CHECK WHETHER THE MONITORING DATASET EXISTS
# =============================================================================
#
# This command checks whether monitoring_indicators is currently available
# in the R Environment.


exists("monitoring_indicators")


# If the result is:
#
# TRUE
#
# the object exists.
#
# If the result is:
#
# FALSE
#
# the earlier class workflow that creates monitoring_indicators has not
# been run in the current R session.
#
# If the object exists, inspect its variable names using:


if (exists("monitoring_indicators")) {

  print(names(monitoring_indicators))

}


# =============================================================================
# 14. BUILDING PROCESS TABLES: FIRST CALCULATE THE COUNTS
# =============================================================================
#
# CURRENT CLASS TOPIC:
#
# Building a process table.
#
# First calculate the number of participants reaching each stage.
#
# The function below has been reconstructed from the live explanation.
#
# IMPORTANT:
#
# This may not yet be Thomas's exact code.
#
# The exact variable names must be checked against:
#
# names(monitoring_indicators)
#
# In particular, the attendance or MFS arrival variable has not yet
# been confirmed.


process_counts <- function(data, ...) {

  data |>
    group_by(...) |>
    summarise(

      # Total number of records in the group

      enumerated_n = n(),


      # Number recorded as eligible

      eligible_n = sum(
        eligible == 1,
        na.rm = TRUE
      ),


      # Number recorded as invited

      invited_n = sum(
        invited == 1,
        na.rm = TRUE
      ),


      # Number recorded as consented

      consented_n = sum(
        consented == 1,
        na.rm = TRUE
      ),


      # Number recorded as screened

      screened_n = sum(
        screened == 1,
        na.rm = TRUE
      ),


      # Remove grouping after creating the summary

      .groups = "drop"

    )

}


# IMPORTANT:
#
# Attendance has not been included yet because the actual attendance
# or MFS variable name has not been confirmed.
#
# Once confirmed, an attendance count might look like:
#
# attended_n = sum(
#   attended == 1,
#   na.rm = TRUE
# )
#
# Do not add this until the correct variable name is known.


# Possible calls once monitoring_indicators exists:


# Overall process counts:
#
# overall_process_counts <- process_counts(
#   monitoring_indicators
# )


# Process counts by community:
#
# community_process_counts <- process_counts(
#   monitoring_indicators,
#   pin_community_code
# )


# Process counts by community and sex:
#
# community_sex_process_counts <- process_counts(
#   monitoring_indicators,
#   pin_community_code,
#   census_sex
# )


# Process counts by community, census block and sex:
#
# community_block_sex_counts <- process_counts(
#   monitoring_indicators,
#   pin_community_code,
#   census_block_number,
#   census_sex
# )


# =============================================================================
# 15. POSSIBLE NEXT STEP: CALCULATE PROCESS PERCENTAGES
# =============================================================================
#
# This section is not yet confirmed as Thomas's exact code.
#
# It records the likely progression after calculating the counts.
#
# The denominator must reflect the expected process transition.
#
# Possible transitions:
#
# Enumerated -> eligible
#
# Eligible -> invited
#
# Invited or attended -> consented
#
# Consented -> screened
#
# The exact denominators must be verified from the class and audio.


add_process_percentages <- function(data) {

  data |>
    mutate(

      eligible_pct = if_else(
        enumerated_n == 0,
        NA_real_,
        100 * eligible_n / enumerated_n
      ),

      invited_pct = if_else(
        eligible_n == 0,
        NA_real_,
        100 * invited_n / eligible_n
      ),

      consented_pct = if_else(
        invited_n == 0,
        NA_real_,
        100 * consented_n / invited_n
      ),

      screened_pct = if_else(
        consented_n == 0,
        NA_real_,
        100 * screened_n / consented_n
      )

    )

}


# IMPORTANT:
#
# Do not assume these are the final denominators.
#
# Confirm:
#
# - whether consented should be divided by invited;
# - whether consented should be divided by attended;
# - whether screened should be divided by consented;
# - how missing values are treated.


# =============================================================================
# 16. POSSIBLE NEXT STEP: FORMAT COUNTS AND PERCENTAGES
# =============================================================================
#
# The percent_safe() function can combine each count and percentage.
#
# This is a provisional example, not confirmed class code.


format_process_table <- function(data) {

  data |>
    rowwise() |>
    mutate(

      eligible_display = percent_safe(
        eligible_n,
        enumerated_n
      ),

      invited_display = percent_safe(
        invited_n,
        eligible_n
      ),

      consented_display = percent_safe(
        consented_n,
        invited_n
      ),

      screened_display = percent_safe(
        screened_n,
        consented_n
      )

    ) |>
    ungroup()

}


# Possible overall workflow after confirmation:
#
# process_table <-
#   process_counts(
#     monitoring_indicators,
#     pin_community_code,
#     census_sex
#   ) |>
#   add_process_percentages() |>
#   format_process_table()
#
# process_table


# =============================================================================
# 17. IDENTIFY RECORDS BREAKING EXPECTED PROCESS FLOWS
# =============================================================================
#
# SOURCE:
#
# Code shared by Simone following the morning session.
#
# PURPOSE:
#
# Identify specific records that did not follow the expected survey process.
#
# These are record-level follow-up lists.
#
# They differ from process tables:
#
# - process tables show aggregated counts and percentages;
# - follow-up lists show the individual records requiring investigation.
#
# The functions are defined below.
#
# They will not run until they are explicitly called.


# -----------------------------------------------------------------------------
# 17.1 Eligible but not invited
# -----------------------------------------------------------------------------


find_eligible_not_invited <- function(data) {

  data |>
    filter(
      eligible == 1 & invited != 1
    ) |>
    select(
      census_date,
      pin_community_code,
      census_block_number,
      census_sex
    ) |>
    mutate(
      add_a_reason_here = " "
    )

}


# Expected process:
#
# Eligible -> invited


# -----------------------------------------------------------------------------
# 17.2 Consented but not screened
# -----------------------------------------------------------------------------


find_consented_not_screened <- function(data) {

  data |>
    filter(
      consented == 1 & screened != 1
    ) |>
    select(
      census_date,
      pin_community_code,
      census_block_number,
      census_sex,
      census_consent
    ) |>
    mutate(
      add_a_reason_here = " "
    )

}


# Expected process:
#
# Consented -> screened


# -----------------------------------------------------------------------------
# 17.3 Sputum eligible but did not provide one or both sputum samples
# -----------------------------------------------------------------------------


find_sputum_eligible_not_provided <- function(data) {

  data |>
    filter(
      sputum_eligible == 1 &
        (
          s1_sample_provide != 1 |
            s2_sample_provide != 1
        )
    ) |>
    select(
      reception_in_date,
      pin_community_code,
      census_sex,
      s1_sputum_container_given,
      s1_sputum_field_done,
      s2_sputum_container_given,
      s2_sputum_field_done
    ) |>
    mutate(
      add_a_reason_here = " "
    )

}


# CORRECTION:
#
# The code originally shared used |> inside filter().
#
# |> is the pipe operator.
#
# The OR condition uses:
#
# |


# =============================================================================
# 18. CREATE THE FOLLOW-UP DATASETS
# =============================================================================
#
# Do not run these lines until monitoring_indicators exists and the variable
# names have been confirmed.
#
# When ready, remove the first # from each required line and run it.


# eligible_not_invited <-
#   find_eligible_not_invited(monitoring_indicators)


# consented_not_screened <-
#   find_consented_not_screened(monitoring_indicators)


# sputum_elig_not_provided <-
#   find_sputum_eligible_not_provided(monitoring_indicators)


# After creating each object, check it using:
#
# eligible_not_invited
#
# nrow(eligible_not_invited)
#
# View(eligible_not_invited)


# =============================================================================
# 19. INCOMPLETE PROCESS-FLOW CHECKS
# =============================================================================
#
# The following headings were shared, but their exact code and variables
# have not yet been captured.


# -----------------------------------------------------------------------------
# 19.1 Sputum provided but not received
# -----------------------------------------------------------------------------
#
# TO CONFIRM:
#
# - variable indicating sputum was provided;
# - variable indicating sputum was received by the laboratory;
# - whether the rule applies to sample 1, sample 2 or both;
# - variables to include in the follow-up output.


# -----------------------------------------------------------------------------
# 19.2 Sputum quality not optimum
# -----------------------------------------------------------------------------
#
# TO CONFIRM:
#
# - sputum-quality variable;
# - values representing poor or inadequate quality;
# - whether sample 1 and sample 2 are assessed separately;
# - variables to include in the follow-up output.


# =============================================================================
# 20. EXPORT RECORDS REQUIRING RESOLUTION
# =============================================================================
#
# These commands create actual Excel files.
#
# Run them only after the relevant follow-up objects have been created
# and inspected.


# Create the output folder if it does not exist


dir.create(
  "Outputs/follow_up",
  recursive = TRUE,
  showWarnings = FALSE
)


# Export commands remain commented until the objects exist.


# writexl::write_xlsx(
#   eligible_not_invited,
#   "Outputs/follow_up/Eligible_but_not_invited.xlsx"
# )


# writexl::write_xlsx(
#   consented_not_screened,
#   "Outputs/follow_up/Consented_but_not_screened.xlsx"
# )


# writexl::write_xlsx(
#   sputum_elig_not_provided,
#   "Outputs/follow_up/Sputum_eligible_not_provided.xlsx"
# )


# =============================================================================
# 21. OBJECTS THAT MAY BE CREATED
# =============================================================================
#
# Demonstration objects:
#
# circle1
# circle6
#
# Functions:
#
# area_cirum_formula
# percent1
# percent
# percent_safe
# count_records
# summarise_dataset
# eligible_not_invited_function
# count_by_group
# monitoring_summary
# process_counts
# add_process_percentages
# format_process_table
# find_eligible_not_invited
# find_consented_not_screened
# find_sputum_eligible_not_provided
#
# Possible process-table objects:
#
# overall_process_counts
# community_process_counts
# community_sex_process_counts
# community_block_sex_counts
# process_table
#
# Possible record-level follow-up objects:
#
# eligible_not_invited
# consented_not_screened
# sputum_elig_not_provided


# =============================================================================
# 22. STATUS OF THE MATERIAL
# =============================================================================
#
# CONFIRMED FROM CODE SHARED BY SIMONE:
#
# - Manual circle calculations
# - Circle function
# - First percentage function
# - Attempted formatted percentage function
# - Eligible but not invited filter
# - Consented but not screened filter
# - Attempted sputum not provided filter
# - Eligible-but-not-invited Excel export
#
# CORRECTED FROM OBVIOUS TRANSCRIPTION ERRORS:
#
# - Completed percent() formatting
# - Removed undefined percent2() call
# - Removed unmatched closing brace
# - Replaced the incorrect |> in the sputum condition with |
#
# RECONSTRUCTED FROM THOMAS'S LIVE EXPLANATION:
#
# - Passing an entire dataset into a function
# - Passing grouping variables using ...
# - Calculating process counts
# - Possible process-percentage calculations
# - Possible formatted process-table workflow
#
# STILL TO VERIFY:
#
# - Exact attendance or MFS variable
# - Exact stages in the process table
# - Exact denominators used for process indicators
# - Final process-table format
# - Code for sputum not received
# - Code for poor sputum quality
# - Final export and reporting steps


# =============================================================================
# 23. CONTINUING NOTES AFTER THE BREAK
# =============================================================================
#
# Add short timestamped comments here while listening.
#
# Example:
#
# 15:30 - Thomas returned to the process_counts function.
#
# 15:35 - He defined the invited denominator as eligible.
#
# 15:40 - He grouped results by community and sex.
#
# 15:50 - He created a formatted process table.
#
# 16:00 - He exported the table to Excel.
#
# Do not try to reorganise the script while Thomas is speaking.
# Record short notes here and organise them later.
#
#
# TIME:
#
# TOPIC:
#
# EXACT CODE SHOWN:
#
# FUNCTION NAME:
#
# INPUT DATASET:
#
# VARIABLES USED:
#
# GROUPING VARIABLES:
#
# OBJECT CREATED:
#
# OUTPUT SHOWN:
#
# FILE EXPORTED:
#
# ERROR ENCOUNTERED:
#
# THOMAS'S CORRECTION:
#
# AUDIO TIMESTAMP:
#
# =============================================================================
