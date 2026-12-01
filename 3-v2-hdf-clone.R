#3-v2 hdf clone
#determine censor time and reason for HDF clone
#go back to observations per two week period and every year afterwards
#last updated 13-10-2026
#0. set up----
##load packages----
pacman::p_load( "rio", #load data
                "purrr", #data untangling
                "magrittr", #untangle data
                "dplyr", #untangle data
                "tidyr", #untangle data
                "stringr", #to detect text patterns with reggex
                "lubridate",#for working with dates
                "ggplot2",#for plots
                "patchwork") #for combining plots and histograms
                

##define path to save any output to, and path import to import data
path <- "..."
path_import <- "..."

#load functions
walk(list.files(paste0(path, "funs/")), \(x)source(paste0(path, "funs/", x)))

#load data with events and measurements of sessions including modality changes and their last event date relevant for mortality outcome
load(paste0(path, "combined_mortality_event.Rdata"))

#hdfclone rename 
cohort_hdf <- combined_mortality_event
#rm for workingmemory
rm(combined_mortality_event)

# #try on example
# first_50_ids <- cohort_hdf %>%
#   distinct(id)%>%
#   slice_head(n = 500) %>%
#   pull(id)
# 
# cohort_hdf <- cohort_hdf %>%
#   filter(id %in% first_50_ids)

#1 set censor time----
#define start time (we actually only know the quartile, but we must define the administrative end date)
#it is common in epidemiology to define time in the middle if it is unknown, 
cohort_hdf <- cohort_hdf %>%
  mutate(
    start_date = case_when(
      demo_fdd_quarter == 1 ~ ymd(paste0(demo_fdd_year, "-02-15")),
      demo_fdd_quarter == 2 ~ ymd(paste0(demo_fdd_year, "-05-16")),
      demo_fdd_quarter == 3 ~ ymd(paste0(demo_fdd_year, "-08-15")),
      demo_fdd_quarter == 4 ~ ymd(paste0(demo_fdd_year, "-11-15"))
    )
  )

#define end of study end time until end of the study
#also calculate 5 year after start (1826 days), however for Sweden, end of 2023, for Estionia, end of 2022 (see explanation in script 0)
cohort_hdf <- cohort_hdf %>%
  group_by(id)%>%
  mutate(
    #general end date of study (end of Apollo version 2)
    end_date_study = as.Date("2024-12-31"),
    #end date for sweden (only 1 person in 2024 with one observation)
    end_date_sweden = as.Date("2021-12-31"),
    #no more follow-up in estonia after 2022
    end_date_estonia_hungary = as.Date("2022-12-31"),
    end_date_serbia = as.Date("2023-12-31"),
    #use %--% from lubridate to define time difference beween two dates
    time_till_admin_end = case_when(
      country == "Sweden" ~ time_length(start_date %--% end_date_sweden, unit = "day"),
      country == "Estonia" ~ time_length(start_date %--% end_date_estonia_hungary, unit = "day"),
      country == "Hungary" ~ time_length(start_date %--% end_date_estonia_hungary, unit = "day"),
      country == "Serbia" ~ time_length(start_date %--% end_date_serbia, unit = "day"),
    .default =  time_length(start_date %--% end_date_study, unit = "day")),
    max_follow = as.numeric(1826), #5years = 1826 days
    #take whatever comes first to determine the admin censor time
    #take the smallest, so if time_till_admin_end date is longer than 5 years, take 5 years (max_follow)
    admin_censor_time = pmin(max_follow, time_till_admin_end)
  )%>%
  ungroup()

cohort_hdf <- cohort_hdf %>%
  arrange(id, days_from_fdd) %>%
  group_by(id) %>%
  mutate(
    #identifier for hdf clone
    treatment_clone = "hdf",
    #define last observed dialysis treatment
    last_treatment = max(days_from_fdd),
    #last observed date (can either be last treatment date or last event date or last lab measurement)
    last_observed_date = pmax(last_treatment, last_event_date, last_lab, last_comorb, na.rm = TRUE),
    #indicator for when hdf is started
    hdf_row = if_else(modality == 1, mut_number, NA),
    #indicator for when first hdf therapy
    first_hdf = min(hdf_row, na.rm = TRUE),
    #if everything is NA, min () returns infinite so we set this to NA. This solves the popping warning message.
    first_hdf = if_else(is.infinite(first_hdf), NA, first_hdf)
  ) %>%
  ungroup() %>%
  suppressWarnings() #we supress the warning for infinite as we solved this warning at line 92

#we first define censoring time
#at A we define at for those who never started HDF
#at B we define censor time for within grace period for those who did start HDF

#A censor time
#hdf started ? if not, then censor at 90 days
#define some other dates to determine a general censor date
cohort_hdf <- cohort_hdf %>%
  group_by(id)%>%
  mutate(
    #if rownumber corresponds to first row number with hdf treament, take that day
    first_hdf_day = if_else(mut_number == first_hdf, days_from_fdd, NA),
    #fill rows with that first day
    first_hdf_day = max(first_hdf_day, na.rm=TRUE),
    first_hdf_day = if_else(is.infinite(first_hdf_day), NA, first_hdf_day),
    #create first transplant date, withdrawal date, recovery date
    #note we already took the last event date so this is now filled with only one event
    #note that transplant, recovery and withdrawal are the last events so we can take last_event_date in stead of days_from_fdd here
    #therefore, we take max not min
    #see 274-298 in script 0
    trans_date = if_else(event_discharge_reason == "Transplant-unknown donor", last_event_date, NA),
    trans_date = max(trans_date, na.rm = TRUE),
    trans_date = if_else(is.infinite(trans_date), NA, trans_date),
    recov_date = if_else(event_discharge_reason == "Kidney function recovered", last_event_date, NA),
    recov_date = max(recov_date, na.rm = TRUE),
    recov_date = if_else(is.infinite(recov_date), NA, recov_date),
    withdraw_date = if_else(event_discharge_reason == "Withdrawal from dialysis", last_event_date, NA),
    withdraw_date = max(withdraw_date, na.rm = TRUE),
    withdraw_date = if_else(is.infinite(withdraw_date), NA, withdraw_date),
    #create general censor date, which DOES NOT yet include non-adherence, we defint that time with function set censor time at line 128
    #death date was already defined in script 0
    general_cens_date = pmin(trans_date, recov_date, withdraw_date, death_date, last_observed_date, admin_censor_time, na.rm = TRUE),
    cens_time = case_when( 
      #if the first hdf row is missing or first hdf day after 90 days, it ends at 90 days
      (is.na(first_hdf) | first_hdf_day >90) & general_cens_date >=90 ~ 90,
      #of course, if they have transplant date or other censor event before 90 days this should be first (so first censor reason)
      (is.na(first_hdf) | first_hdf_day >90) & general_cens_date < 90 ~ general_cens_date,
      .default = NA)
  ) %>%
  ungroup() %>%
  suppressWarnings()#we fixed the warnings already by turning infinite to NA for every min function

#B
#determine if there are no gaps in hdf treatments within grace period with function set_censor_time_hdf
#we use pick everything because we want to apply the function using all data grouped by id
#set_censor_time_hdf requires multiple columns input data from id such as last_date, days_from_fdd etc.
#`pick()` provides a way to select a subset of your columns using tidyselect. It returns a data frame. 
#This is useful for functions that take data frames as inputs.
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    cens_time = set_censor_time_hdf(pick(everything()))
  ) %>%
  ungroup()

#add cens time specifically for HDF with high convection volume
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    hdf_convol = txt_substitution_volume + txt_ufv,
    #sometimes there is no ultrafiltration, in which case we only take substitution volume
    hdf_convol = if_else(is.na(txt_ufv), txt_substitution_volume, hdf_convol),
    high_convol = if_else(modality == 1 & hdf_convol >= 23000, 1, 0),
    cens_time_high_convol = set_censor_time_hdf_high_convol(pick(everything()))
  )%>%
  ungroup()


#returns 0, everyone now has a censor time
 check <- cohort_hdf %>%
   filter(is.na(cens_time))
 
 check <- cohort_hdf %>%
   filter(is.na(cens_time_high_convol))

#2.0 set censor reason----
 #at C we set it for those who never started HDF
 #at D we define it for within the grace period, with non adherence
 #at E we define it for those who did start HDF and who were not already non adherent in section D
#of course, if last observed date is before 90 they may still have transplantation BEFORE death and then we take that date
#this is solved in the set non-adherence function after
 
 #C
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    cens_reason = case_when(
      #first, we define the reasons for patients who did not start hdf within grace period
      #if they never started hdf or after 90 days, but were censored after 90 days the reason is they never started hdf
      (is.na(first_hdf) | first_hdf_day > 90) & cens_time >= 90 ~ "never started hdf",
      #if they were censored before 90 days and the censor time corresponds to tranpslant date than that was the reason
      (is.na(first_hdf) | first_hdf_day > 90) & cens_time <90 & cens_time == trans_date ~ "transplantation",
      #same goes for withdrawal and kidney recovery, and than for death (but all these events occur before death if they would occur on the same day, therefore this order)
       (is.na(first_hdf) | first_hdf_day > 90) & cens_time <90 & cens_time == withdraw_date ~ "withdrawal",
      (is.na(first_hdf) | first_hdf_day > 90) & cens_time <90 & cens_time == recov_date ~ "kidney function recovery",
      (is.na(first_hdf) | first_hdf_day > 90) & cens_time <90 & cens_time == last_event_date &
      event_discharge_reason == "Left provider" | event_discharge_reason == "Transfer within provider" | event_discharge_reason == "NA" 
      | event_discharge_reason == "" ~ "admin",
      #if they were censored within grace period and censor date is death then cause is death
      (is.na(first_hdf) | first_hdf_day > 90) & cens_time <90 & cens_time == death_date ~ "death",
      #if it was the last measurement without any of the above then we dont know 
      #and it is administrative loss to follow-up unknown
      (is.na(first_hdf) | first_hdf_day > 90) & cens_time <90 & (cens_time == last_treatment | 
                                                                   cens_time == last_lab 
                                                                         | cens_time == last_comorb | cens_time == admin_censor_time) ~ "admin",
      .default = NA)
  ) %>%
  ungroup()

 #D
#define non adherence as a reason of censoring 
#(so start HDF but not continue with at least 3 treatments every 2 weeks within grace period)
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    cens_reason = set_non_adherence_hdf(pick(everything())),
    cens_reason_high_convol = set_non_adherence_hdf_high_conv(pick(everything()))
  )

#E
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    #now we define the censor reasons for people who did start hdf within grace period and who were all the time adherent
    cens_reason = case_when(
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason != "non-adherence" | is.na(cens_reason)) &
        cens_time == trans_date ~ "transplantation",
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason != "non-adherence" | is.na(cens_reason)) &
        cens_time == withdraw_date ~ "withdrawal",
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason != "non-adherence" | is.na(cens_reason)) &
        cens_time == recov_date ~ "kidney function recovery",
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason != "non-adherence" | is.na(cens_reason)) &
        cens_time == last_event_date & 
        event_discharge_reason %in% c("Left provider", "Transfer within provider", "NA", "") ~ "admin",
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason != "non-adherence" | is.na(cens_reason)) & 
        cens_time == death_date ~ "death",
      #if it was the last measurement without any of the above then we dont know 
      #and it is administrative loss to follow-up unknown
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason != "non-adherence" | is.na(cens_reason)) &
        (cens_time == last_treatment | cens_time == last_lab | cens_time == last_comorb  | cens_time == admin_censor_time) ~ "admin",
      .default = cens_reason
    )
  ) %>%
  ungroup()

#and the same for high convection volume
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    #now we define the censor reasons for people who did start hdf within grace period and who were all the time adherent
    cens_reason_high_convol = case_when(
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason_high_convol != "non-adherence" | is.na(cens_reason_high_convol)) &
        cens_time == trans_date ~ "transplantation",
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason_high_convol != "non-adherence" | is.na(cens_reason_high_convol)) &
        cens_time == withdraw_date ~ "withdrawal",
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason_high_convol != "non-adherence" | is.na(cens_reason_high_convol)) &
        cens_time == recov_date ~ "kidney function recovery",
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason_high_convol != "non-adherence" | is.na(cens_reason_high_convol)) &
        cens_time == last_event_date & 
        event_discharge_reason %in% c("Left provider", "Transfer within provider", "NA", "") ~ "admin",
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason_high_convol != "non-adherence" | is.na(cens_reason_high_convol)) & 
        cens_time == death_date ~ "death",
      #if it was the last measurement without any of the above then we dont know 
      #and it is administrative loss to follow-up unknown
      !is.na(first_hdf) & first_hdf_day <= 90 & 
        (cens_reason_high_convol != "non-adherence" | is.na(cens_reason_high_convol)) &
        (cens_time == last_treatment | cens_time == last_lab | cens_time == last_comorb  | cens_time == admin_censor_time) ~ "admin",
      .default = cens_reason_high_convol
    )
  ) %>%
  ungroup()


#if censor time is admin censor time, censor reason is now specifically study end
#furthermore, censor time can be after admin end which is max follow-up we fix that here
#this is for descriptive purposes
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    cens_time = if_else(cens_time >= admin_censor_time, admin_censor_time, cens_time),
    cens_time_high_convol = if_else(cens_time_high_convol >= admin_censor_time, admin_censor_time, cens_time_high_convol),
    cens_reason = if_else(cens_time == admin_censor_time, "study end", cens_reason),
    cens_reason_high_convol = if_else(cens_time_high_convol == admin_censor_time, "study end", cens_reason_high_convol),
  ) %>%
  ungroup()

#returns 0, everyone has censor reason      
check <- cohort_hdf %>%
  filter(is.na(cens_reason))

check <- cohort_hdf %>%
  filter(is.na(cens_reason_high_convol))

#4,178 patients did not have non adherence for hdf strategy, but now they do with the definition of high convection volume
check <- cohort_hdf %>%
       filter(cens_reason_high_convol == "non-adherence" & cens_reason != "non-adherence")

summary(cohort_hdf$cens_time)#shows there are patients with cens_time of 0
#checking these patients, they have 1 row of data, at day 0. We change this to 1, as we actually have 1 day (1 observation)
#and model may not work with time until event of 0
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    cens_time = if_else(cens_time == 0, 1, cens_time),
    cens_time_high_convol = if_else(cens_time_high_convol == 0, 1, cens_time_high_convol),
  ) %>%
  ungroup()

#save in between
save(cohort_hdf, file = paste0(path, "cohort_hdf.Rdata"))
#load 
load(paste0(path, "cohort_hdf.Rdata"))

#first remove all icd10 text dots because reggex does not work well with .
cohort_hdf <- cohort_hdf %>%
  mutate(cod_icd10text = str_replace_all(cod_icd10text, "\\.", ""))

#define causes of death for everyone irrespective of censor reason 
cohort_hdf <- cohort_hdf %>%
  group_by(id) %>%
  mutate(
    death_reason_cardiovasc = case_when(
      max(event_died, na.rm = TRUE) == 1 & 
        str_detect(cod_icd10text[event_died == 1], "^I10|^I13|^I15|^I6[0-9]|^I7[0-9]|^G4[5-6]") ~ 1,
      .default = NA
    ),
    death_reason_cardiovasc = max(death_reason_cardiovasc, na.rm = TRUE),
    death_reason_cardiovasc = if_else(is.infinite(death_reason_cardiovasc), 0, death_reason_cardiovasc),
    death_reason_cardiac = case_when(
      max(event_died, na.rm = TRUE) == 1 & 
        str_detect(cod_icd10text[event_died == 1], "^I11|^I2[0-5]|^I3[0-9]|^I4[0-9]|^I5[0-2]") ~ 1,
      .default = NA
    ),
    death_reason_cardiac = max(death_reason_cardiac, na.rm = TRUE),
    death_reason_cardiac = if_else(is.infinite(death_reason_cardiac), 0, death_reason_cardiac),
    death_reason_infect_incl_covid = case_when(
      str_detect(cod_icd10text[event_died == 1], "^A[0-9]|^B[0-9]|^U[07]|^J0[0-9]|^J1[0-9]|^J2[0-2]") ~ 1,
      .default = NA 
    ),
    death_reason_infect_incl_covid = max(death_reason_infect_incl_covid, na.rm = TRUE),
    death_reason_infect_incl_covid = if_else(is.infinite(death_reason_infect_incl_covid), 0, death_reason_infect_incl_covid),
    death_reason_infect_excl_covid = case_when(
      str_detect(cod_icd10text[event_died == 1], "^A[0-9]|^B[0-9]|^J0[0-9]|^J1[0-9]|^J2[0-2]") ~ 1,
      .default = NA 
    ),
    death_reason_infect_excl_covid = max(death_reason_infect_incl_covid, na.rm = TRUE),
    death_reason_infect_excl_covid = if_else(is.infinite(death_reason_infect_incl_covid), 0, death_reason_infect_incl_covid)
  ) %>%
  ungroup()


#save in between
save(cohort_hdf, file = paste0(path, "cohort_hdf.Rdata"))
#load 
load(paste0(path, "cohort_hdf.Rdata"))



#3.0 descriptive analyses----

cohort_hdf <- cohort_hdf %>%
  group_by(id)%>%
  mutate(
    #total treatments
    total_treat = n(),
    #total treatments after 90 days
    after = if_else(days_from_fdd >= 90, 1, 0),
    total_treat_after = sum(after == 1),
    #total hdf treatments
    total_hdf = sum(modality == 1, na.rm = TRUE), 
    #total hdf treatments after 90 days
    hdf_after = if_else(days_from_fdd >= 90 & modality == 1, 1, 0),
    total_hdf_after = sum(hdf_after == 1, na.rm = TRUE),
    #total hd treatments 
    total_hd = sum(modality == 0, na.rm = TRUE),
    #total hd treatments after 90 days
    hd_after = if_else(days_from_fdd >= 90 & modality == 0, 1, 0),
    total_hd_after = sum(hd_after == 1, na.rm = TRUE),
    #overall percentage treatments hdf & hd
    perc_hdf = (total_hdf) / total_treat * 100 ,
    perc_hd = (total_hd/total_treat) * 100,
    #overall percentage treatments after 90 days
    perc_hdf_after = (total_hdf_after/total_treat_after)*100,
    perc_hd_after = (total_hd_after/total_treat_after)* 100
  )%>%
  ungroup()

hdf_adherent <- cohort_hdf %>%
  filter(!is.na(first_hdf) & first_hdf_day <= 90 & cens_reason != "non-adherence") #12010 patients

summary_adherent <- hdf_adherent %>%
  group_by(id) %>%
  slice_head(n=1) #12010
#turn of scientific notation
options(sciphen = 999)

plots <- list()

plots[[1]] <- ggplot(summary_adherent, aes(x = first_hdf_day)) +
  geom_histogram(
    breaks = hist(summary_adherent$first_hdf_day, plot = FALSE)$breaks,
    fill = "#fe6100",
    color = "black"
  ) +
  scale_x_continuous( limits = c(0, 90),
                      breaks = seq(0, 90, by = 10), expand = c(0, 1.5)) +
  scale_y_continuous(breaks = scales::breaks_width(500), expand = expansion(mult = c(0, 0.05))) +
  labs(
    title = "Distribution showing first day of HDF treatment",
    x = "First day of HDF treatment",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    title = element_text(size = 20),
    axis.title.x = element_text(size = 20),
    axis.title.y = element_text(size = 20),
    axis.text.x = element_text(size = 20),
    axis.text.y = element_text(size = 20),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
    )

summary_adherent_after <- summary_adherent %>%
  filter(cens_time >= 90)#10,964

plots[[2]] <- ggplot(summary_adherent_after, aes(x = perc_hdf_after)) +
  geom_histogram(
    breaks = hist(summary_adherent_after$perc_hdf_after, plot = FALSE)$breaks,
    fill = "#fe6100",
    color = "black"
  ) +
  scale_x_continuous( breaks = seq(0, 100, by = 20),
                      labels = seq(0, 100, by = 20),
                      limits = c(0, 100), expand = c(0, 1.5)) +
  scale_y_continuous( breaks = scales::breaks_width(1000), expand = expansion(mult = c(0, 0.05))) +
  labs(
    title = "Distribution showing percentage of HDF treatments after grace period",
    x = "Percentage HDF treatments after grace period",
    y = "Frequency"
  ) +
  theme_minimal() + 
  theme(
    title = element_text(size = 20),
    axis.title.x = element_text(size = 20),
    axis.title.y = element_text(size = 20),
    axis.text.x = element_text(size = 20),
    axis.text.y = element_text(size = 20),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)
  )

figure_hdf <- wrap_plots(plots, nrow = 2) + 
  plot_layout(guides = "collect") & plot_annotation(tag_levels = "A") & theme(plot.tag = element_text(size = 30))
                                                                            

ggsave("figure_hdf.pdf", figure_hdf, width = 18, height = 18, dpi = 600)

#4.0 bring down to observation row per 2 week period for grace period----
#for afterwards, we keep variables for each year
visit_0 <- cohort_hdf %>%
  group_by(id) %>%
  filter(mut_number == 1)

grace_cohort <- cohort_hdf %>%
  filter(days_from_fdd <= 90 & days_from_fdd <= cens_time) %>%
  mutate(two_week_period = case_when(
    days_from_fdd <= 14 ~ 1,
    days_from_fdd <= 28 ~ 2,
    days_from_fdd <= 42 ~ 3,
    days_from_fdd <= 56 ~ 4,
    days_from_fdd <= 70 ~ 5,
    days_from_fdd <= 84 ~ 6,
    days_from_fdd <= 90 ~ 7
  ))

#define the variables we are interested in for IPCW and baseline
var_to_fill <- c("txt_dry_weight", 
                 "txt_ktv_ocm", "txt_pre_sbp", "txt_pre_weight", "txt_post_weight", "txt_time_eff", 
                 "txt_pre_dbp", "txt_substitution_volume", "txt_ufv", "txt_idwg_kg", "modality", "txt_per_week",
                 "catheter", "education", "txt_qb_mean")


#per period, sort by closest to period end for each 2 weeks
#this way, we can later fill values forward from earlier rows if missing on closest row
period_end <- c( 14,  28,  42, 56, 70, 84,  90)

grace_cohort <- grace_cohort %>%
  #look up to the end day, so if period = 1, period end day becomes 14
  #this is possible because vector period end is sorted so 1 is position 1 in the vector, in this case 14
  mutate(period_end_day = pmin(period_end[two_week_period], cens_time), 
         #define distance to period end day
         dist_to_end = period_end_day - days_from_fdd
  ) %>%
  #group by period within the id and then sort the distance to period end
  group_by(id, two_week_period) %>%
  arrange(dist_to_end) %>%
  #fill NA's, take first non NA value from closest row to period end day
  #na.omit removes all NA values from that column within the group
  #first takes the first remaining value — which is from the closest-to-end row that actually has a value
  mutate(across(all_of(var_to_fill), ~first(na.omit(.)))) %>%
  slice_head(n=1) %>%
  select(-period_end_day, -dist_to_end) %>%
  ungroup()

#create dataset with id and rows from 1 till 7 for all 2-week periods
grace_all <- expand.grid(
  id = unique(grace_cohort[["id"]]),
  two_week_period = 1:7
) %>%
  arrange(id, two_week_period)

#combine with grace cohort, so all two week periods that were not there before, now will be added.
grace_cohort <- left_join(grace_all, grace_cohort, by = c("id", "two_week_period"))%>%
  arrange(id, two_week_period)

#some days from fdd are now missing, we dont want them to get imputed
grace_cohort <- grace_cohort %>%
  group_by(id) %>%
  mutate(
    days_from_fdd = case_when(
      is.na(days_from_fdd) ~ two_week_period *14,
      .default = days_from_fdd
  )) %>%
  ungroup()

grace_cohort <- grace_cohort %>%
  group_by(id) %>%
  mutate(
    days_from_fdd = case_when(
      two_week_period == 7 & days_from_fdd >90~ 90, # and the last should be max 90
      .default = days_from_fdd
    )) %>%
  ungroup()

#save in between
save(grace_cohort, file = paste0(path, "grace_cohort.Rdata"))
#load 
load(paste0(path, "grace_cohort.Rdata"))


year_cohort <- cohort_hdf %>%
  filter(days_from_fdd >90 & days_from_fdd <= cens_time) %>%
  mutate(
    year_period = case_when(
      days_from_fdd >= 346 & days_from_fdd <= 360 ~ 1,
      days_from_fdd > 706 & days_from_fdd <= 720 ~ 2,
      days_from_fdd > 1066 & days_from_fdd <= 1080 ~ 3,
      days_from_fdd > 1426 & days_from_fdd <= 1440 ~ 4,
      days_from_fdd > 1786 & days_from_fdd <= 1800 ~ 5,
      days_from_fdd > 2146 & days_from_fdd <= 2160 ~ 6,
      days_from_fdd > 2506 & days_from_fdd <= 2520 ~ 7
    )
  )
#define last day of the year for all times
period_year_end <- c(360, 720, 1080, 1440, 1800, 2160, 2520)

year_cohort <- year_cohort %>%
  #look up to the end day, so if period = 1, period end day becomes 14
  #this is possible because vector period end is sorted so 1 is position 1 in the vector, in this case 14
  mutate(period_end_day = pmin(period_year_end[year_period], cens_time),
         #define distance to period end day
         dist_to_end = period_end_day - days_from_fdd
  ) %>%
  #group by period within the id and then sort the distance to period end
  group_by(id, year_period) %>%
  arrange(dist_to_end) %>%
  #fill NA's, take first non NA value from closest row to period end day
  #na.omit removes all NA values from that column within the group
  #first takes the first remaining value — which is from the closest-to-end row that actually has a value
  mutate(across(all_of(var_to_fill), ~first(na.omit(.)))) %>%
  slice_head(n=1) %>%
  select(-period_end_day, -dist_to_end) %>%
  ungroup()

#note that within grace period, there will be no NA's because we filtered <90 and everyone has some data there
#filter only non missing year periods
year_cohort <- year_cohort %>%
  filter(!is.na(year_period))

#create database with all two week periods 
year_all <- expand.grid(
  id = unique(year_cohort[["id"]]),
  year_period = 1:7
) %>%
  arrange(id, year_period)

#combine with grace cohort
year_cohort <- left_join(year_all, year_cohort, by = c("id", "year_period"))%>%
  arrange(id, year_period)

#some days from fdd are now missing, we dont want them to get imputed
year_cohort <- year_cohort %>%
  group_by(id) %>%
  mutate(
    days_from_fdd = case_when(
      is.na(days_from_fdd) ~ year_period *360,
      # and the last should be max 2520
      .default = days_from_fdd
    ) 
  ) %>%
  ungroup()

year_cohort <- year_cohort %>%
  group_by(id) %>%
  mutate(
    days_from_fdd = case_when(
      year_period == 7 & days_from_fdd >2520~ 2520,
      # and the last should be max 2520
      .default = days_from_fdd
    ) 
  ) %>%
  ungroup()

#rename cohort_hdf so you also keep a database with all treatment mutations for descriptive purposes
#because in this chunk of code, we reduce to yearly and 2 week periods so not all treatment observations remain
cohort_hdf_reduced <- bind_rows(grace_cohort, year_cohort) %>%
  arrange(id, two_week_period, year_period)%>%
  group_by(id) %>%
  #set missing periods to 0 instead of NA so they dont get imputed later on
  mutate(
    two_week_period= if_else(is.na(two_week_period), 0, two_week_period),
    year_period = if_else(is.na(year_period), 0, year_period),
    #fill cens_time again
    cens_time = max(cens_time, na.rm = TRUE),
    max_two_week_period = case_when(
      cens_time <= 14 ~ 1,
      cens_time >28 & cens_time < 42 ~ 2,
      cens_time >= 42 & cens_time < 56 ~ 3,
      cens_time >= 56 & cens_time < 70 ~ 4,
      cens_time >= 70 & cens_time < 84 ~5,
      cens_time >= 84 & cens_time < 90 ~6,
      cens_time >= 90 ~7
    ),
    max_year_period = case_when(
      cens_time <= 90 ~0,
      cens_time < 360 & cens_time > 90 ~ 0,
      cens_time >= 360 & cens_time < 720 ~1,
      cens_time >= 720 & cens_time <1080 ~ 2,
      cens_time >= 1080 & cens_time < 1440 ~3,
      cens_time >= 1440 & cens_time < 1800 ~4,
      cens_time >= 1800 ~5),
    days_from_fdd = if_else(year_period == 6 & days_from_fdd >= 1826, 1826, days_from_fdd), #max days from fdd can also be 1826, as is the censor time but we added extra rows with period 6
  ) %>%
  filter((year_period == 0 | year_period <= max_year_period) & (two_week_period == 0  | two_week_period <= max_two_week_period)) %>% #filter out empty rows of year periods after censor time
  #fill cens_reason again
  fill(cens_reason, facility_id, death_date, first_hosp, cardiac_hosp, cardiac_hosp_day, infect_hosp_excl_covid, infect_hosp_incl_covid,
       infect_hosp_excl_covid_day, infect_hosp_incl_covid_day, cardiovasc_hosp, cardiovasc_hosp_day, demo_esrd_cause_icd10text, demo_height,
       demo_male, subgroup_zero, cens_time, cens_time_high_convol, cens_reason_high_convol, subgroup_later, demo_race, country, age_cat, cci, treatment_clone, last_observed_date, first_hdf_day, education, .direction= "downup")%>%
  ungroup()

#make visit variable
cohort_hdf_reduced <- cohort_hdf_reduced %>%
  mutate(
    visit = 
      case_when(
        two_week_period == 1 ~ 1,
        two_week_period == 2 ~ 2,
        two_week_period == 3 ~ 3,
        two_week_period == 4 ~ 4,
        two_week_period == 5 ~ 5,
        two_week_period == 6 ~ 6,
        two_week_period == 7 ~ 7,
        year_period == 1 ~ 8,
        year_period == 2 ~ 9,
        year_period == 3 ~ 10,
        year_period == 4 ~ 11,
        year_period == 5 ~ 12,
        year_period == 6 ~ 13
      )
  ) %>%
  relocate(visit, .before = two_week_period)

visit_0 <- visit_0 %>%
mutate(
  visit = 0,
  year_period = 0
) %>%
  ungroup()

save(visit_0, file = paste0(path, "visit_0_hdf.Rdata"))

#add visit 0
cohort_hdf_incl_baseline <- bind_rows(visit_0, cohort_hdf_reduced) %>%
  arrange(id, visit) %>%
  relocate(id, .before = days_from_fdd) %>%
  relocate(visit, .before = facility_id)

#if we have the first data of this person, say at day 10
#and their max observation within first two week period is also day 10
#visit 0 is now the same as visit 1
#now remove the visit 0 if days_from_fdd == days from fdd at visit 1
#later after imputation, we will duplicate visit 1 to become visit 0 in those instances
#(because we do not want baseline to be imputed differently than day 10 because day 10 is their baseline in that case)
cohort_hdf_incl_baseline <- cohort_hdf_incl_baseline %>%
  group_by(id) %>%
  mutate(
  days_fdd_visit1 = if (any(visit == 1)) days_from_fdd[visit == 1][1] else NA,
remove = case_when(
  visit == 0 & !is.na(days_fdd_visit1) & days_from_fdd == days_fdd_visit1 ~ 1,
  .default= 0
)) %>%
  ungroup() %>%
  select(-days_fdd_visit1) %>%
  filter(remove != 1)


# keep relevant column names
#include specifiers for subgroup analyses (as defined in script 0: subgroup_later, subgroup_zero
#for now we do nothing with comorbidity as outcome, but we do include hospitalization and all cause hospitalization
#rename back to cohort hdf reduced
cohort_hdf_reduced <- cohort_hdf_incl_baseline %>%
  group_by(id) %>%
  select(id, two_week_period, year_period,  all_of(var_to_fill), facility_id, txt_per_week, days_from_fdd, visit,
         first_hosp, cardiac_hosp, cardiac_hosp_day, infect_hosp_excl_covid, infect_hosp_incl_covid,
         infect_hosp_excl_covid_day, infect_hosp_incl_covid_day, cardiovasc_hosp, cardiovasc_hosp_day,  demo_esrd_cause_icd10text, demo_height,
         country, age_cat, demo_male, days_from_fdd, treatment_clone, cens_time, cens_reason, cens_time_high_convol, cens_reason_high_convol, 
         death_reason_cardiovasc, death_reason_infect_incl_covid, death_reason_infect_excl_covid, death_reason_cardiac, cci, subgroup_later, cens_time, subgroup_zero, education, txt_access_flow) %>%
  fill(death_reason_cardiovasc, death_reason_cardiac, death_reason_infect_incl_covid, death_reason_infect_excl_covid, .direction = "downup") #as we add empty rows fill death reason again

#save in between
save(cohort_hdf_reduced, file = paste0(path, "cohort_hdf_reduced.Rdata"))
#load 
load(paste0(path, "cohort_hdf_reduced.Rdata"))

#make seperate database for cens_time
cens_time_hdf <- cohort_hdf_reduced %>%
  group_by(id) %>%
  select(cens_time, id) %>%
  slice_head(n =1) %>%
  ungroup()

save(cens_time_hdf, file = paste0(path, "cens_time_hdf.Rdata"))



#5.0 describe trajectory of hdf clones----

#it says first but they are of course all the same but it is a trick to go to 1 row per person
table_censor <- cohort_hdf_reduced %>%
  group_by(id) %>%
  summarise(
    cens_time =first(cens_time),
    cens_reason =first(cens_reason)
  )%>%
  ungroup()

table_censor_summary <- table_censor %>%
  group_by(cens_reason) %>%
  summarise(
    n = n(),
    pct = round(n() / nrow(table_censor) * 100, 1)
  ) %>%
  ungroup() %>%
  arrange(desc(n))

