#=========================================================================
# construct_panel_dataset.R
#
# PURPOSE
#   Turns the claim-line analysis files into the person-month panel used in
#   the event studies. One panel is written for each group:
#     EVTDUAL  "new duals"    Medicaid only before 65, Medicare + Medicaid
#                             (dual) from 65. The treatment group.
#     ALWDUAL  "always duals" On Medicare before and after 65. The
#                             comparison group; nothing changes for them at 65.
#
# BASED ON
#   The data-preparation half of
#     for_rr/regression_analysis_EVT_ERZO_NORM_1_23_26.R   (new duals)
#     for_rr/regression_analysis_ALW_ERZO_NORM_1_23_26.R   (always duals)
#   The two programs are the same except for the handful of places marked
#   "EVT only" / "ALW only" below.
#
# INPUTS (for each group)
#   processed/claim_line_analysis_file_<GROUP>.csv
#       one row per paid service line: beneficiary, service date, provider
#       (NPI), procedure code, RBCS service category, payment (line_pay),
#       RVU (rvu_line_total) and the total_* / *_flag columns built from them
#   processed/panel_data_template_<GROUP>.csv
#       one row per beneficiary-month enrolled, with event_time = months
#       relative to the month of the 65th birthday (0 = birthday month)
#   processed/annual_enroll_and_demo_EVTDUAL.csv, annual_demo_rich_ALWDUAL.csv
#       annual enrollment records (used here only for dual-benefit type)
#   ref_tables/npi_data/medicare_medicaid_master_physician_db.csv
#       provider database: specialty by NPI
#   ref_tables/npi_data/Classification_Categories_eli_calvin_mdppas_nppes.csv
#       specialty -> broad class (pcp_md, pcp_nppa, specialist, other)
#
# OUTPUT (for each group)
#   processed/person_month_panel_<GROUP>.csv
#       one row per beneficiary x event month, zeros in months with no
#       claims, with utilization outcomes and the sample flags
#
# STEPS
#   1. Setup and reference data
#   2. Load claim lines and the panel template
#   3. Count office visits by provider type
#   4. Sum every claim-line measure to the person-month
#   5. Merge onto the panel template (adds zero months)
#   6. Enrollment-window and state flags
#   7. Core utilization measures
#   8. Outlier and clean-sample flags
#   9. Save
#
# RUN
#   Set the working directory to this folder, then source() or Rscript.
#=========================================================================

#-------------------------------------------------------------------------
# 1. SETUP AND REFERENCE DATA
#-------------------------------------------------------------------------
library(tidyr)
library(dplyr)
library(data.table)
library(stringr)
source('macro_functions.R')

# Folder that holds processed/ and ref_tables/. Change this one line to
# point at the restricted data; the default is the simulated data written by
# replication_package_V1.
data_dir <- Sys.getenv("DUALS_DATA_DIR", unset = "../replication_package_V1/data_simulated")

libin        <- file.path(data_dir, 'processed')
ref_npi_data <- file.path(data_dir, 'ref_tables', 'npi_data')

# States excluded from the analysis sample (missing or unreliable Medicaid
# claims, or too few beneficiaries). The new-dual program lists eleven
# states; the always-dual program lists the first nine.
no_states_list <- list(
  EVTDUAL = c('CA','FL','ID','KS','NY','RI','TN','TX','UT','DE','HI'),
  ALWDUAL = c('CA','FL','ID','KS','NY','RI','TN','TX','UT')
)

# E&M subcategories (RBCS codes) that count as "core" services:
#   EB behavioral health, EE ophthalmological, EM care management,
#   EO observation care, EV office/outpatient
# and those that do not:
#   EC critical care, EH home, EI hospital inpatient, EN nursing facility,
#   EP, EX miscellaneous, ER emergency department
rbcs_subcat_em1 <- c('EB','EE','EM','EO','EV')
rbcs_subcat_em2 <- c('EC','EH','EI','EN','EP','EX','ER')

#-------------------------------------------------------------------------
# Provider class by NPI
# Each provider's specialty is the MD-PPAS specialty when available and the
# NPPES classification otherwise (class_mdp_npp_meld). The crosswalk maps it
# to a broad class: pcp_md (primary care physician), pcp_nppa (nurse
# practitioner / physician assistant), specialist, or other.
phys_class_xwalk <- read.csv(file = file.path(ref_npi_data, 'Classification_Categories_eli_calvin_mdppas_nppes.csv'),stringsAsFactors = FALSE)
phys_class_xwalk <- phys_class_xwalk %>% distinct(class_name,classification_version,.keep_all = TRUE)

phys_dat <- fread(file = file.path(ref_npi_data, 'medicare_medicaid_master_physician_db.csv'),stringsAsFactors = FALSE,
                  colClasses = list(character = 'npi'))

# One row per NPI with its class
phys_spec_collapse <- phys_dat %>% 
  distinct(npi,.keep_all=TRUE) %>% 
  select(npi, any_of(c('spec_prim_1_mode','spec_prim_1_name_mode','prov_tax_code_1_mode',
                       'classification_mode','specialization_mode','class_mdp_npp_meld','class_npp_first_mdp_meld')))%>% 
  left_join(.,phys_class_xwalk %>% filter(classification_version=="class_mdp_npp_meld") %>% select(-classification_version),by=c('class_mdp_npp_meld'='class_name'),
            relationship = 'many-to-one') 
rm(phys_dat)

#=========================================================================
# Build the panel for each group
#=========================================================================
for (grp in c('EVTDUAL', 'ALWDUAL')) {
  
  message('\n---- Building person-month panel: ', grp, ' ----')
  no_states <- no_states_list[[grp]]
  
  #-----------------------------------------------------------------------
  # 2. LOAD CLAIM LINES AND THE PANEL TEMPLATE
  #-----------------------------------------------------------------------
  dat_claim <- fread(file = file.path(libin, paste0('claim_line_analysis_file_', grp, '.csv')),sep = ',' ,stringsAsFactors = FALSE)
  dat_claim <- dat_claim %>% mutate(prvdr_npi = as.character(prvdr_npi))
  pan_plate <- fread(file = file.path(libin, paste0('panel_data_template_', grp, '.csv')), stringsAsFactors = FALSE)
  
  if (grp == 'EVTDUAL') {
    # EVT only
    demo_dat <- read.csv(file = file.path(libin, 'annual_enroll_and_demo_EVTDUAL.csv'), stringsAsFactors = FALSE)
    colnames(demo_dat) <- tolower(colnames(demo_dat))
    pan_plate <- pan_plate %>% distinct(bene_id,max_yr_dt,month_num,.keep_all = TRUE) 
  } else {
    # ALW only
    demo_dat <- read.csv(file = file.path(libin, 'annual_demo_rich_ALWDUAL.csv'), stringsAsFactors = FALSE)
    pan_plate <- pan_plate %>% group_by(bene_id, age_fine) %>% mutate(nmonths = n()) 
    pan_plate <- pan_plate %>% ungroup() %>% distinct(bene_id,max_yr_dt,current_month_score,.keep_all = TRUE) 
  }
  
  #-----------------------------------------------------------------------
  # 3. OFFICE VISITS BY PROVIDER TYPE
  #-----------------------------------------------------------------------
  # Start from core E&M lines and attach the provider's class. A visit is an
  # office E&M service (RBCS subcategory EV) billed by a primary care
  # clinician or a specialist:
  #   EV001N = office visit, established patient
  #   EV004N = office visit, new patient (CPT 99201-99205)
  #   other EV codes = other office services
  # Several lines on the same day with the same class of provider count as
  # ONE visit (the provider with the most lines that day is kept).
  dat_visit_sum_broad <- dat_claim %>% 
    filter(RBCS_Cat_Subcat %in% rbcs_subcat_em1) %>% 
    left_join(.,phys_spec_collapse,by=c('prvdr_npi'='npi')) %>%
    mutate(
      visit_type = case_when(
        RBCS_ID == 'EV001N' ~ 'office_established',
        RBCS_ID == 'EV004N' ~ 'office_new',
        RBCS_Cat_Subcat == 'EV' &  RBCS_ID %notin% c('EV001N','EV004N') ~ 'office_other',
        RBCS_Cat_Subcat %in% rbcs_subcat_em1 & RBCS_Cat_Subcat != 'EV'  ~ 'em_non_office',
        TRUE ~ 'other'
      )) %>% filter(class_broad %in% c('specialist','pcp_md','pcp_nppa'),
                    visit_type %in% c('office_established','office_new','office_other')) %>% 
    group_by(bene_id,srvc_bgn_dt,srvc_month,max_yr_dt,prvdr_npi,class_broad,visit_type) %>% 
    summarise(nvisits = n(), .groups = 'drop_last') %>% 
    arrange(bene_id,srvc_bgn_dt,srvc_month,max_yr_dt,class_broad, desc(nvisits)) %>% 
    distinct(bene_id,srvc_bgn_dt,srvc_month,max_yr_dt,class_broad,.keep_all=TRUE)
  
  # Monthly visit counts, one column per visit type x provider class, then
  # totals: "all" = established + new + other; "primary" = physicians + NP/PA
  panel_visit_monthly_sum <- dat_visit_sum_broad %>% 
    group_by(bene_id,srvc_month,max_yr_dt,visit_type,class_broad) %>% 
    summarise(nvisits = n(), .groups = 'drop') %>% 
    pivot_wider(.,names_from = c(visit_type,class_broad),values_from = nvisits,names_prefix = 'visits_') %>% 
    mutate(
      across(starts_with('visits'), ~ ifelse(is.na(.x),0,.x)),
      visits_office_all_pcp_md = rowSums(across(ends_with('_pcp_md')),na.rm = TRUE),
      visits_office_all_pcp_nppa = rowSums(across(ends_with('_pcp_nppa')),na.rm = TRUE),
      visits_office_all_primary = visits_office_all_pcp_md + visits_office_all_pcp_nppa ,
      visits_office_all_specialist = rowSums(across(ends_with('_specialist')),na.rm = TRUE),
      
      visits_office_new_pcp_md = rowSums(across(ends_with('new_pcp_md')),na.rm = TRUE),
      visits_office_new_pcp_nppa = rowSums(across(ends_with('new_pcp_nppa')),na.rm = TRUE),
      visits_office_new_primary = visits_office_new_pcp_md + visits_office_new_pcp_nppa ,
      visits_office_new_specialist = rowSums(across(ends_with('new_specialist')),na.rm = TRUE)
    ) 
  
  # Emergency department visits: days with any emergency E&M line
  er_visits <-dat_claim %>%
    filter(RBCS_Cat_Subcat=='ER') %>% 
    distinct(bene_id,srvc_bgn_dt,srvc_month,max_yr_dt) %>% 
    group_by(bene_id,srvc_month,max_yr_dt) %>% 
    summarise(visits_er_all=n(), .groups = 'drop')
  
  #-----------------------------------------------------------------------
  # 4. SUM CLAIM-LINE MEASURES TO THE PERSON-MONTH
  #-----------------------------------------------------------------------
  # total_*  : RVUs and spending by payer, setting and RBCS category -> summed
  # *_flag   : line-level indicators -> number of flagged lines (<flag>_count)
  # num_*    : distinct providers, procedure codes and principal diagnoses
  panel_rvu_monthly_sum <- dat_claim %>% 
    ungroup() %>% 
    group_by(bene_id,max_yr_dt ,srvc_month) %>% 
    summarise(
      across(starts_with('total_'), ~ sum(.x, na.rm = TRUE)),
      across(starts_with('any_'), ~ sum(.x, na.rm = TRUE)),
      across(ends_with('_flag'), ~ sum(.x, na.rm = TRUE), .names="{.col}_count"),
      num_provs=n_distinct(prvdr_npi),
      num_procs=n_distinct(prcdr_cd),
      num_unq_diag = n_distinct(prncpal_dgns_cd),
      .groups = 'drop'
    )
  rm(dat_claim); gc()
  
  #-----------------------------------------------------------------------
  # 5. MERGE ONTO THE PANEL TEMPLATE
  #-----------------------------------------------------------------------
  # The template has every enrolled beneficiary-month, so the right join
  # keeps months with no claims; their utilization is set to zero.
  # current_month_score = year*12 + month identifies a calendar month.
  panel_rvu_monthly_sum_final <- panel_rvu_monthly_sum %>% 
    ungroup() %>% 
    mutate(current_month_score = max_yr_dt*12 + srvc_month)
  
  if (grp == 'ALWDUAL') {
    # ALW only
    panel_rvu_monthly_sum_final <- panel_rvu_monthly_sum_final %>% 
      distinct(bene_id,max_yr_dt,current_month_score,.keep_all = TRUE)
  }
  
  panel_rvu_monthly_sum_final <- panel_rvu_monthly_sum_final %>% 
    right_join(.,pan_plate,by = c('bene_id','max_yr_dt','current_month_score'),relationship='one-to-one') %>% 
    arrange(bene_id, current_month_score) %>% 
    mutate(
      across(starts_with('total_'),~na_replace(.,0)),
      across(starts_with('any_'),~na_replace(.,0)),
      across(ends_with('_count'),~na_replace(.,0)),
      across(starts_with('num_'),~na_replace(.,0))
    ) %>%  group_by(bene_id) %>% 
    # win_var = number of months observed on BOTH sides of event time 0
    mutate(min_win_var = to_number(suppressWarnings(min(event_time[event_time < 0])),0),
           max_win_var = to_number(suppressWarnings(max(event_time[event_time >=0])),0)) %>% 
    ungroup() %>%
    mutate(win_var = pmin(abs(min_win_var),max_win_var),
           srvc_month=month_num
    ) %>% 
    left_join(.,panel_visit_monthly_sum,by=c('bene_id','max_yr_dt','srvc_month')) %>% 
    left_join(.,er_visits,by=c('bene_id','max_yr_dt','srvc_month')) %>% 
    mutate( 
      across(starts_with('visits'), ~ifelse(is.na(.x),0,.x))
    )
  
  panel_rvu_monthly_sum_final <- panel_rvu_monthly_sum_final %>%
    distinct(bene_id,event_time,.keep_all = TRUE)
  
  #-----------------------------------------------------------------------
  # 6. ENROLLMENT-WINDOW AND STATE FLAGS
  #-----------------------------------------------------------------------
  if (grp == 'EVTDUAL') {
    # EVT only: drop anyone with Medicare-paid care before 65. They had
    # Medicare before the event and so are not "new" duals.
    panel_rvu_monthly_sum_final <- panel_rvu_monthly_sum_final %>%
      mutate(pre = ifelse(event_time  < 0 ,1,0),
             any_car_pre = ifelse(pre == 1 & (total_rvu_car > 0 | total_spend_car > 0),1,0)) %>% 
      group_by(bene_id) %>% 
      mutate(car_pre_flag = sum(any_car_pre, na.rm = TRUE)) %>% ungroup() %>% 
      filter(car_pre_flag == 0) %>% 
      select(-any_of(c('any_car_pre','car_pre_flag')))
  }
  
  # continuous_6_flag = 1 when all 13 months from 6 before to 6 after the
  # 65th birthday month are in the panel.
  # (continuous_12_flag is kept as in the original program; it compares
  #  continuous_6 with 25 and is therefore always 0. It is not used.)
  panel_rvu_monthly_sum_final <- panel_rvu_monthly_sum_final %>%
    group_by(bene_id) %>% 
    mutate(continuous_6 = sum(event_time%in%c(-6:6)),
           continuous_12 = sum(event_time%in%c(-12:12))) %>% ungroup() %>% 
    mutate(continuous_6_flag = ifelse(win_var>=6 & continuous_6==13,1,0),
           continuous_12_flag = ifelse(win_var>=12 & continuous_6==25,1,0),
           final_sample_states_flag = ifelse(state_cd %notin% no_states,1,0)
    )
  
  # Dual-benefit type. qmb_dat = 1 for full-benefit Qualified Medicare
  # Beneficiaries ("QMB plus", MAX dual code 52), using the most common code
  # in the years at age 65 and over.
  qmb_dat <- demo_dat %>% filter(age >= 65) %>% 
    select(bene_id,max_yr_dt,age,el_mdcr_dual_ann) %>% 
    arrange(bene_id,max_yr_dt,age) %>% mutate(qmb_flag=ifelse(el_mdcr_dual_ann%in% c(52),1,0)) %>% 
    group_by(bene_id) %>% summarise(el_mdcr_dual_ann=Mode(el_mdcr_dual_ann),
                                    qmb_dat=Mode(qmb_flag))
  
  #-----------------------------------------------------------------------
  # 7. CORE UTILIZATION MEASURES
  #-----------------------------------------------------------------------
  # Core services = core E&M subcategories + imaging (I) + procedures (P)
  # + tests (T). RVU = services valued at the mean Medicare price, so it
  # measures quantity; spending is what was actually paid.
  panel_rvu_monthly_sum_final <- panel_rvu_monthly_sum_final %>% 
    mutate(
      total_rvu_rbcs_em_core = total_rvu_rbcs_subcat_EB + 
        total_rvu_rbcs_subcat_EE + 
        total_rvu_rbcs_subcat_EM + total_rvu_rbcs_subcat_EO +
        total_rvu_rbcs_subcat_EV,
      total_rvu_rbcs_em_other = total_rvu_rbcs_subcat_EC + total_rvu_rbcs_subcat_EH + 
        total_rvu_rbcs_subcat_EI +
        total_rvu_rbcs_subcat_EN + total_rvu_rbcs_subcat_EP +
        total_rvu_rbcs_subcat_EX + total_rvu_rbcs_subcat_ER ,
      
      total_spend_rbcs_em_core = total_spend_rbcs_subcat_EB + 
        total_spend_rbcs_subcat_EE + 
        total_spend_rbcs_subcat_EM + total_spend_rbcs_subcat_EO +
        total_spend_rbcs_subcat_EV,
      total_spend_rbcs_em_other = total_spend_rbcs_subcat_EC + total_spend_rbcs_subcat_EH + 
        total_spend_rbcs_subcat_EI +
        total_spend_rbcs_subcat_EN + total_spend_rbcs_subcat_EP +
        total_spend_rbcs_subcat_EX  +  total_spend_rbcs_subcat_ER ,
      
      total_rvu_core = total_rvu_rbcs_em_core + total_rvu_rbcs_cat_I +
        total_rvu_rbcs_cat_P + total_rvu_rbcs_cat_T ,
      total_spend_core = total_spend_rbcs_em_core + total_spend_rbcs_cat_I +
        total_spend_rbcs_cat_P + total_spend_rbcs_cat_T ,
      
      post = ifelse(event_time >= 0,1,0),                      # 1 from the 65th birthday month on
      cal_time = paste0(max_yr_dt,'-',srvc_month),
      any_ip = ifelse(total_rvu_ip > 0,1,0),                   # any inpatient stay in the month
      across(ends_with('_flag_count'), ~ ifelse(.x>0,1,0),.names = "any_{.col}")) %>% 
    ungroup()  %>% 
    left_join(.,qmb_dat,by='bene_id')
  
  #-----------------------------------------------------------------------
  # 8. OUTLIER AND CLEAN-SAMPLE FLAGS
  #-----------------------------------------------------------------------
  # Baseline: flag person-months in the top 0.5% of core RVU or core
  # spending, and flag people with a usable month on each side of 65.
  # See add_sample_flags() in macro_functions.R. These flags are applied
  # as filters in estimate_evt_studies.R.
  panel_rvu_monthly_sum_final <- add_sample_flags(panel_rvu_monthly_sum_final, trim_p = 0.995)
  
  #-----------------------------------------------------------------------
  # 9. SAVE
  #-----------------------------------------------------------------------
  fwrite(panel_rvu_monthly_sum_final, file = file.path(libin, paste0('person_month_panel_', grp, '.csv')))
  
  # Count of the baseline regression sample (defined in estimate_evt_studies.R)
  rdat <- panel_rvu_monthly_sum_final %>% 
    filter(event_time%in%c(-12:12),
           continuous_6_flag==1,
           final_sample_states_flag == 1,
           no_bad_state_switch_flag==1,
           top_core_rvu_month_005_flag == 0,
           top_core_spend_month_005_flag==0,
           clean_obs_pre_and_post_flag==1)
  message('person_month_panel_', grp, '.csv: ', nrow(panel_rvu_monthly_sum_final), ' person-months, ',
          n_distinct(panel_rvu_monthly_sum_final$bene_id), ' beneficiaries')
  message('  of which in the baseline regression sample (-12..12): ', nrow(rdat), ' person-months, ',
          n_distinct(rdat$bene_id), ' beneficiaries')
  
  rm(panel_rvu_monthly_sum, panel_rvu_monthly_sum_final, panel_visit_monthly_sum, dat_visit_sum_broad, er_visits, pan_plate, demo_dat, qmb_dat, rdat)
  gc()
}
