#---------------------------------------------------------------------#
# clear any R object
#---------------------------------------------------------------------#
rm(list = ls())

#---------------------------------------------------------------------#
# 1] LOAD THE REQUIRED PACKAGES FOR THIS SESSION
#---------------------------------------------------------------------#
# Install pacman if it is not already installed on the computer
if (!require("pacman")) install.packages("pacman")


# Install (if needed) and load the packages used during the training
pacman::p_load(
  here,       # helps manage file paths relative to the R project
  tidyverse,  # data manipulation, tidying, visualisation and reading .csv files
  janitor,    # cleaning variable names and simple tabulations
  readxl,     # importing Excel .xls and .xlsx files
  haven,      # importing Stata .dta files
  lubridate,  # working with dates and times
  sf,         # modern spatial data objects
  sp,         # older S4 spatial data objects
  S7,         # newer R object-oriented system
  shiny,       # building interactive dashboards
  here,
  tidyverse,
  janitor,    
  readxl,
  haven,
  lubridate,  # Helps with formating dates
  stringr,    #helps with removing spaces in dates
  writexl,    # export data to Excel
  flextable,  # create formatted tables
  officer,     # export formatted tables to Word
  dplyr,
  labelled    #adding variable labels
)

#---------------------------------------------------------------------#
# 2] CREATE WORKING FOLDERS
#---------------------------------------------------------------------#
# Create each folder only if it does not already exist
if (!dir.exists("Data")) dir.create("Data")
if (!dir.exists("scripts")) dir.create("scripts")
if (!dir.exists("outputs")) dir.create("outputs")
if (!dir.exists("outputs/follow_up")) dir.create("outputs/follow_up")
#---------------------------------------------------------------------#
# 3] IMPORT DATASETS
#---------------------------------------------------------------------#
census_raw <- read_csv("Data/01_census_data.csv") |> 
  clean_names()
mfs_raw <- read_csv("Data/02_mfs_data.csv") |> 
  clean_names()
sput_elig_raw <- read_csv("Data/03_sputum_eligible_data.csv") |> 
  clean_names()
sput_results_raw <- read_csv("Data/04_sputum_results_long.csv") |> 
  clean_names()

#---------------------------------------------------------------------#
# 4] CREATE ONE COMBINED DATASET
#---------------------------------------------------------------------#
#step 1 : census + mfs
census_mfs <- census_raw |> 
  left_join(mfs_raw,
            by = "pin")

#Step 2: (census + mfs) + sput_elig
census_mfs_sputelig <- census_mfs |> 
  left_join(sput_elig_raw,
            by = "pin")

#Step 3: (census + mfs + sput_elig) + results 
# The sputum results data is in long format so we
# have to convert first to a wider format
?pivot_wider

sput_results_wide <- sput_results_raw |> 
  pivot_wider(id_cols = pin,
              names_from = sputum_sample,
              values_from = -c(pin,sputum_sample))

#Step 4: (census + mfs + sput_elig) +sputum_results
combined_data <- census_mfs_sputelig |> 
  left_join(sput_results_wide,
            by = "pin")

# What would be a more efficient way of doing this?
# Rememeber using the tidyverse pipeline, we could combine all 
# this into one code
# Using data:
        # census_raw
        # mfs_raw
        # sput_elig_raw and 
        # sput_results_wide (which is a reshaped version of the sput_results_raw),
        # let us call this data sput_results_wide2

#reshape to wide
sput_results_wide2 <- sput_results_raw |> 
  pivot_wider(id_cols = pin,
              names_from = sputum_sample,
              values_from = -c(pin,sputum_sample),
              names_glue = "{sputum_sample}_{.value}") |> 
  clean_names()

#join
combined_data <- census_raw |> 
  left_join(mfs_raw, by = "pin") |> 
  left_join(sput_elig_raw, by = "pin") |> 
  left_join(sput_results_wide2, by = "pin")
  
#---------------------------------------------------------------------#
# 5] STANDARDISE VARIABLES
#---------------------------------------------------------------------#
#1] Dealing with dates
combined_data <- combined_data |>
  mutate(
    census_date = str_trim(census_date),
    census_date_clean = parse_date_time(
      census_date,
      orders = c("dmy", "mdy", "ymd")
    ) |>
      as.Date()
  )
#check what failed
combined_data |>  
  filter(!is.na(census_date),is.na(census_date_clean)) |>  
  select(pin,census_date)

# lets standardise the variables now after dealing with the dates

standardised_data <- combined_data %>%
  mutate(
    #0] enumerated	
    enumerated = "Yes",
      
    #1] creating a variable called age group
    census_age_grp = case_when(
      census_age < 15 ~ "<15",
      census_age >= 15 & census_age <= 17 ~ "15 - 17",
      census_age >= 18 & census_age <= 24 ~ "18 - 24",
      census_age >= 25 & census_age <= 29 ~ "25 - 29",
      census_age >= 30 & census_age <= 39 ~ "30 - 39",
      census_age >= 40 & census_age <= 49 ~ "40 - 49",
      census_age >= 50 & census_age <= 59 ~ "50 - 59",
      census_age >= 60 ~ "60+",
      TRUE ~ NA_character_
    ),
    #2]census sex
    census_sex = factor(census_sex, levels = c(1, 2),
                        labels = c("Male", "Female")),
    
    #3]census eligibility
    census_eligible = factor(census_eligible, levels = c(1, 2),
                             labels = c("Yes", "No")),
    #4]census invited
    census_invited = factor(census_invited, levels = c(1, 2),
                            labels = c("Yes", "No")),
    #5]census consent
    census_consent = factor(census_consent, levels = c(1, 2, 3),
                            labels = c("Yes", "Not at home", "Refused")),
    #6]census assent
    census_assent = factor(census_assent, levels = c(1, 2, 3),
                           labels = c("Yes", "Not at home", "Refused")),
    #7]reception in consent
    reception_in_consent = factor(reception_in_consent, levels = c(1, 2),
                                 labels = c("Yes", "No")),
    
    #8] TB symptoms
    across(
      c(symp_cough, symp_fever, symp_chestpain,
        symp_nightsweats, symp_weightlost),
      ~ factor(.x, levels = c(1, 2), labels = c("Yes", "No"))
    ),
    
    #9] Chest x-ray
    cxr_field_taken = factor(cxr_field_taken.y, levels = c(1, 2),
                             labels = c("Yes", "No")),
    
    #10] Sputum eligiblity status
    sputum_eligible_status = factor(
      sputum_eligible_status,
      levels = c(1, 2, 8),
      labels = c("Sputum eligible", "Not sputum eligible", "Pending")
    ),
    
    #11] Container issued
    across(
      c(s1_sputum_container_given, s2_sputum_container_given),
      ~ factor(.x, levels = c(1, 2), labels = c("Yes", "No"))
    ),
    
    #12] Sputum collected
    across(
      c(s1_sputum_field_done, s2_sputum_field_done),
      ~ factor(.x, levels = c(1, 2, 4),
               labels = c("Sample provided",
                          "Not provided",
                          "Still to be collected"))
    ),
    # 13] Quality of the sample
    across(
      c(s1_gxp_sample_appearance, s2_gxp_sample_appearance),
      ~ factor(.x, levels = c(1, 2, 3, 4, 5, 8),
               labels = c("Mucoid", "Salivary", "Watery",
                          "Bloody", "Visible food particles", "Other"))
    )
  ) |> 
  set_variable_labels(
      pin                       = "Participant unique identifier",
      census_age                = "Age in years at census",
      census_sex                = "Sex",
      census_eligible           = "Eligible to participate",
      census_invited            = "Invited to participate",
      census_consent            = "Participant consent",
      census_assent             = "Parental consent/assent",
      reception_in_date         = "Date participant attended reception",
      reception_in_consent      = "Consent recorded at reception",
      sputum_eligible_status    = "Sputum eligibility status",
      s1_sputum_container_given = "S1 container given",
      s1_sputum_field_done      = "S1 sample provided",
      s1_gxp_sample_volume      = "S1 sample volume",
      s1_gxp_sample_appearance  = "S1 sample appearance",
      s1_gxp_test_result_txt    = "S1 GeneXpert result",
      s2_sputum_container_given = "S2 container given",
      s2_sputum_field_done      = "S2 sample provided",
      s2_gxp_sample_volume      = "S2 sample volume",
      s2_gxp_sample_appearance  = "S2 sample appearance",
      s2_gxp_test_result_txt    = "S2 GeneXpert result"
    )

  
#---------------------------------------------------------------------#
# 6] DEFINE DERIVED MONITORING INDICATORS
#---------------------------------------------------------------------#
# Before we define these, lets define participant pathway indicators,
# This is the discussion we did during the other day

monitoring_indicators <- standardised_data |> 
  mutate(
    #1] enumerated	
    enumerated = enumerated=="Yes",
    #2] eligible
    eligible = census_eligible =="Yes",
    #2] invited
    invited = census_invited =="Yes",
    #3]Attended reception
    attended = reception_in_av_pin ==1,
    #4] consented
    consented = reception_in_consent == "Yes",
    #5] screened for TB symptoms
    # screened = !is.na(symp_date), 
    #I purposefully dropped date so that we can learn a new function
    screened = if_any(c(symp_cough, symp_fever, symp_chestpain, 
                        symp_nightsweats, symp_weightlost),
                      ~ !is.na(.x)
    ),
    #6] cxr done	
    cxr_field_done = !is.na(cxr_field_date),
    
    #] screened for TB symptoms and or had cxr done
    symp_cxr_done = cxr_field_done ==TRUE |  screened == TRUE ,
    
    #7] sputum eligible 
    sputum_eligible = sputum_eligible_status == "Sputum eligible",
    
    #9] container given
    s1_container_given = s1_sputum_container_given == "Yes",
    s2_container_given = s2_sputum_container_given == "Yes",
    
    #10] sample provided
    s1_sample_provided = s1_sputum_field_done == "Sample provided",
    s2_sample_provided = s2_sputum_field_done == "Sample provided",
    
    #11.1] volume recorded	
    s1_volume_recorded = !is.na(s1_gxp_sample_volume),
    s2_volume_recorded = !is.na(s2_gxp_sample_volume),
    
    #11.2]appearance recorded	
    s1_appearance_recorded = !is.na(s1_gxp_sample_appearance),
    s2_appearance_recorded = !is.na(s2_gxp_sample_appearance),
    
    #11.3] appearance and or volume recorded	
    s1_app_vol_recorded = s1_gxp_sample_volume==TRUE | s1_gxp_sample_appearance==TRUE ,
    s2_app_vol_recorded = s2_gxp_sample_volume==TRUE | s2_gxp_sample_appearance==TRUE ,
    
    #11.4] volume okay	
    s1_volume_ok = s1_gxp_sample_volume >= 1,
    s2_volume_ok = s2_gxp_sample_volume >= 1,
    
    #12] gxp processed	
    s1_gxp_processed = !is.na(s1_gxp_test_date),
    s2_gxp_processed = !is.na(s2_gxp_test_date),
    
    #13] result recorded	
    s1_result_recorded = !is.na(s1_gxp_test_result_txt),
    s2_result_recorded = !is.na(s2_gxp_test_result_txt)
  )

#---------------------------------------------------------------------#
# 7] CALCULATE PROCESS AND EPI INDICATORS
#---------------------------------------------------------------------#
monitoring_indicators_output <- monitoring_indicators |> 
  summarise(
    #1] Enumerated
    #---------------
    #Numerator
    enumerated_num = sum(enumerated, na.rm = TRUE),
    #Denominator
    enumerated_deno = sum(enumerated, na.rm = TRUE),
    #percentage
    enumerated_pct = 100 * enumerated_num / enumerated_deno,
    
    #2] Invited
    #---------------
    #Numerator
    invited_num = sum(invited, na.rm = TRUE),
    #Denominator
    invited_deno = sum(eligible, na.rm = TRUE),
    #percentage
    invited_pct = 100 * invited_num / invited_deno,
    
    #3] attended reception
    #----------------------
    #Numerator
    attended_num = sum(attended, na.rm = TRUE),
    #Denominator
    attended_deno = sum(invited, na.rm = TRUE),
    #percentage
    attended_pct = 100 * attended_num / attended_deno,
    
    #2] consented
    #------------
    #Numerator
    consented_num = sum(consented, na.rm = TRUE),
    #Denominator
    consented_deno = sum(attended, na.rm = TRUE),
    #percentage
    consented_pct = 100 * consented_num / consented_deno,
    
    # screened for TB symptoms
    #----------------------------
    #Numerator
    screened_num = sum(screened, na.rm = TRUE),
    #Denominator
    screened_deno = sum(consented, na.rm = TRUE),
    #percentage
    screened_pct = 100 * screened_num / screened_deno,
    
    # cxr done
    #----------------------------
    #Numerator
    cxr_done_num = sum(cxr_field_done, na.rm = TRUE),
    #Denominator
    cxr_done_deno = sum(consented, na.rm = TRUE),
    #percentage
    cxr_done_pct = 100 * cxr_done_num / cxr_done_deno,
    
    # sputum eligible among those who had cxr done 
    # and or screened for TB symptoms
    #---------------------------------------------
    #Numerator
    sputum_elig_num1 = sum(sputum_eligible, na.rm = TRUE),
    #Denominator
    sputum_elig_deno1 = sum(symp_cxr_done, na.rm = TRUE),
    #percentage
    sputum_elig_pct1 = 100 * sputum_elig_num1 / sputum_elig_deno1,
    
    # sputum eligible among those who consented
    #---------------------------------------
    #Numerator
    sputum_elig_num2 = sum(sputum_eligible, na.rm = TRUE),
    #Denominator
    sputum_elig_deno2 = sum(consented, na.rm = TRUE),
    #percentage
    sputum_elig_pct2 = 100 * sputum_elig_num2 / sputum_elig_deno2,
    
    # container given
    #----------------------------
    # S1]
    #Numerator
    container_given_num1 = sum(s1_container_given, na.rm = TRUE),
    #Denominator
    container_given_deno1 = sum(sputum_eligible, na.rm = TRUE),
    #percentage
    container_given_pct1 = 100 * container_given_num1 /container_given_deno1,
    
    # S2]
    #Numerator
    container_given_num2 = sum(s2_container_given, na.rm = TRUE),
    #Denominator
    container_given_deno2 = sum(sputum_eligible, na.rm = TRUE),
    #percentage
    container_given_pct2 = 100 * container_given_num2 /container_given_deno2,
    
    # sample provided
    #----------------------------
    # S1]
    #Numerator
    sample_provided_num1 = sum(s1_sample_provided, na.rm = TRUE),
    #Denominator
    sample_provided_deno1 = sum(s1_container_given, na.rm = TRUE),
    #percentage
    sample_provided_pct1 = 100 * sample_provided_num1 /sample_provided_deno1,
    
    # S2]
    #Numerator
    sample_provided_num2 = sum(s2_sample_provided, na.rm = TRUE),
    #Denominator
    sample_provided_deno2 = sum(s2_container_given, na.rm = TRUE),
    #percentage
    sample_provided_pct2 = 100 * sample_provided_num2 /sample_provided_deno2,
    
    # volume and or appearance recorded
    #----------------------------------
    # S1]
    #Numerator
    vol_app_recorded_num1 = sum(s1_app_vol_recorded, na.rm = TRUE),
    #Denominator
    vol_app_recorded_deno1 = sum(s1_sample_provided, na.rm = TRUE),
    #percentage
    vol_app_recorded_pct1 = 100 * vol_app_recorded_num1 /vol_app_recorded_deno1,
    
    # S2]
    #Numerator
    vol_app_recorded_num2 = sum(s2_app_vol_recorded, na.rm = TRUE),
    #Denominator
    vol_app_recorded_deno2 = sum(s2_sample_provided, na.rm = TRUE),
    #percentage
    vol_app_recorded_pct2 = 100 * vol_app_recorded_num2 /vol_app_recorded_deno2,
    
    # gxp processed
    #----------------------------
    # S1]
    #Numerator
    gxp_processed_num1 = sum(s1_gxp_processed, na.rm = TRUE),
    #Denominator
    gxp_processed_deno1 = sum(s1_sample_provided, na.rm = TRUE),
    #percentage
    gxp_processed_pct1 = 100 * gxp_processed_num1 /gxp_processed_deno1,
    
    # S2]
    #Numerator
    gxp_processed_num2 = sum(s2_gxp_processed, na.rm = TRUE),
    #Denominator
    gxp_processed_deno2 = sum(s2_sample_provided, na.rm = TRUE),
    #percentage
    gxp_processed_pct2 = 100 * gxp_processed_num2 /gxp_processed_deno2,
    
    # result recorded
    #----------------------------
    # S1]
    #Numerator
    result_recorded_num1 = sum(s1_result_recorded, na.rm = TRUE),
    #Denominator
    result_recorded_deno1 = sum(s1_gxp_processed, na.rm = TRUE),
    #percentage
    gxp_result_recorded_pct1 = 100 * result_recorded_num1 /result_recorded_deno1,
    
    # S2]
    #Numerator
    result_recorded_num2 = sum(s2_result_recorded, na.rm = TRUE),
    #Denominator
    result_recorded_deno2 = sum(s2_gxp_processed, na.rm = TRUE),
    #percentage
    gxp_result_recorded_pct2 = 100 * result_recorded_num2 /result_recorded_deno2,
    
  )

#The out put is a row that we need to use pivot_longer to convert it to wide
monitoring_indicators_output

final_table <- monitoring_indicators_output |> 
  # 1. Stack all 54 columns into two columns: name and value
  pivot_longer(
    cols = everything(),
    names_to = "name",
    values_to = "value"
  ) |> 
  
  # 2. Label each row by its type (num, deno, pct) and group every 3 rows together
  mutate(
    type = rep(c("num", "deno", "pct"), times = 18),
    row_group = rep(1:18, each = 3),
    indicator = str_remove(name, "_(num|deno|pct).*")
  ) |> 
  
  # 3. Spread num, deno, and pct into side-by-side columns
  select(row_group, indicator, type, value) |> 
  pivot_wider(
    names_from = type,
    values_from = value
  ) |> 
  select(-row_group)

final_table


#---------------------------------------------------------------------#
# 8] INDETIFY RECORDS BREAKING THE EXPECTED PROCESS 
#---------------------------------------------------------------------#
# Functions (select an filter)
#1] Eligible but not invited
# Include, community, census_block, census date, RA, comment, 
# household
elig_not_invited <- monitoring_indicators |> 
  filter(eligible==1 & invited!=1) |> 
  select(census_date_clean, pin_community_code, 
         census_block_number,census_sex) |> 
  mutate(
    add_a_reason_here = " "
  )
elig_not_invited

#2] Consented (or show-up at the MFS) but were not screened
# community, census_block, date, consent, 
consented_not_screened <- monitoring_indicators |> 
  filter(consented==1 & screened!=1) |> 
  select(reception_in_date, pin_community_code,census_sex) |> 
  mutate(
    add_a_reason_here = " "
  )
consented_not_screened

#3] Sputum eligible but did not provide sputum
sput_elig_no_sputum <- monitoring_indicators |> 
filter((sputum_eligible==1 & s1_sample_provided!=1) |  
      (sputum_eligible==1 & s2_sample_provided!=1)) |> 
  select(reception_in_date, pin_community_code,census_sex,
         s1_sputum_container_given, s1_sputum_field_done,
         s2_sputum_container_given, s2_sputum_field_done) |> 
  mutate(
    add_a_reason_here = " "
  )
sput_elig_no_sputum

#4] Sputum not recieved 


#5] Quality of the sputum (vol. and appearance) not optimum, 
# among those that might need repeat samples/tests




#---------------------------------------------------------------------#
# 9] EXPORT RECORDS TO RESOLVE
#---------------------------------------------------------------------#
#1] Eligible but not invited
write_xlsx(elig_not_invited, 
           "outputs/follow_up/Eligible_but_not_invited.xlsx")

#2] Consented (or show-up at the MFS) but were not screened
write_xlsx(consented_not_screened, 
           "outputs/follow_up/Consented_but_not_screened.xlsx")
#3] Sputum eligible but did not provide sputum
write_xlsx(sput_elig_no_sputum,
           "outputs/follow_up/Sputum_eligible_but_no_sputum.xlsx")

#---------------------------------------------------------------------#
# 10] Automation
#---------------------------------------------------------------------#

#create a helping function (to caculate the %)   
prcnt <- function(numerator, denominator) {
  ifelse(
    denominator == 0 | is.na(denominator),
    paste0(numerator, " (NA)"),
    paste0(numerator, " (", round(100 * numerator / denominator, 1), "%)")
  )
}

process_table <- function(data, group_vars = character(0)) {
  data |>
    group_by(across(all_of(group_vars))) |>
    summarise(
      enumerated = n(),
      eligible = sum(eligible, na.rm = TRUE),
      invited = sum(invited, na.rm = TRUE),
      attended_reception = sum(attended, na.rm = TRUE),
      consented = sum(consented, na.rm = TRUE),
      screened = sum(screened, na.rm = TRUE),
      sputum_eligible = sum(sputum_eligible, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      enumerated_out = prcnt(enumerated, enumerated),
      eligible_out = prcnt(eligible, enumerated),
      invited_out = prcnt(invited, eligible),
      attended_reception_out = prcnt(attended_reception, invited),
      consented_out = prcnt(consented, attended_reception),
      screened_out = prcnt(screened, consented),
      sputum_eligible_out = prcnt(sputum_eligible, screened)
    ) |>
    select(
      all_of(group_vars),
      enumerated = enumerated_out,
      eligible = eligible_out,
      invited = invited_out,
      attended_reception = attended_reception_out,
      consented = consented_out,
      screened = screened_out,
      sputum_eligible = sputum_eligible_out
    )
}

#call the function
process_table(monitoring_indicators)
process_table(monitoring_indicators, "pin_community_code")
process_table(monitoring_indicators, "census_sex")
process_table(monitoring_indicators, c("pin_community_code","census_sex"))

#There are also other function for automation that are not included in this file
output_table <- process_table(monitoring_indicators, 
              c("pin_community_code",
                "census_sex",
                "census_age_grp"))

output_table2 <- process_table(monitoring_indicators, 
                              c("pin_community_code",
                                "census_block_number",
                                "census_sex",
                                "census_age_grp"))

#save the output
write_xlsx(output_table,
           "outputs/tables/Indicators_table_by_com_sex_agegrp.xlsx")

write_xlsx(output_table2,
           "outputs/tables/Indicators_table_by_com_block_sex_agegrp.xlsx")











