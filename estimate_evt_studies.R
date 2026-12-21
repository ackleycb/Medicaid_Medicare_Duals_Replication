#=========================================================================
# estimate_evt_studies.R
#
# PURPOSE
#   Estimates the event studies around the 65th birthday and draws the
#   figures. Each figure plots the event-time coefficients from
#
#     y_it = sum_r delta_r 1[event time = r] + calendar year-month effects
#            + person fixed effects + e_it
#
#   with delta_r normalized to zero at r = -12 and r = -1 and standard
#   errors clustered by person.
#
# LAYOUT
#   Setup
#   The event-study function            est_event_study_normalized()
#   Part A. New duals: regression analysis sample, Figures 3 and 4
#   Part B. Always duals: Figures 5 and A1
#
# BASED ON
#   The estimation half of
#     for_rr/regression_analysis_EVT_ERZO_NORM_1_23_26.R   (new duals)
#     for_rr/regression_analysis_ALW_ERZO_NORM_1_23_26.R   (always duals)
#   Main estimates only; the robustness specifications are not included.
#
# INPUTS
#   processed/person_month_panel_EVTDUAL.csv   (construct_panel_dataset.R)
#   processed/person_month_panel_ALWDUAL.csv
#
# OUTPUTS (figures/, file names as in the original programs)
#   Part A. New duals
#     event_coef_plot_core_BETOS_EVT_normalized.png      Figure 4
#     event_coef_plot_visits_BETOS_EVT_normalized.png    Figure 3
#   Part B. Always duals
#     event_coef_plot_core_BETOS_ALW_normalized.png      Figure 5
#     event_coef_plot_visits_BETOS_ALW_normalized.png    Figure A1
#
# HOW EACH FIGURE IS MADE
#   Each panel is one call to est_event_study_normalized() for one outcome.
#   The panels are arranged with plot_grid() and the grid is saved with
#   ggsave(). The six "core" panels are: core spending (eall), core RVU
#   (ecore), and RVU for E&M (ee), imaging (ei), procedures (ep), tests (et).
#
# RUN
#   After construct_panel_dataset.R, with the working directory set to this
#   folder.
#=========================================================================

#-------------------------------------------------------------------------
# SETUP
#-------------------------------------------------------------------------
library(tidyr)
library(dplyr)
library(ggplot2)
library(data.table)
library(cowplot)
library(stringr)
library(fixest)
library(broom)
source('macro_functions.R')

data_dir <- Sys.getenv("DUALS_DATA_DIR", unset = "../replication_package_V1/data_simulated")
libin    <- file.path(data_dir, 'processed')
out_fig  <- 'figures'
dir.create(out_fig, showWarnings = FALSE)

# Plot settings used for every figure
point_color <- 'steelblue'

theme_extras <- function(x = 3) {
  (theme(axis.text.x = element_text(size = 7), plot.title = element_text(size = 12)))
}

#=========================================================================
# THE EVENT-STUDY FUNCTION
#=========================================================================

# est_event_study_normalized()
#   Estimates equation (1) of the paper and returns the coefficient plot:
#
#     y_it = sum_r delta_r 1[event time = r] + calendar year-month effects
#            + person fixed effects + e_it
#
#   Event-time coefficients are normalized to zero at BOTH r = -12 and
#   r = -1. With person effects and a full set of calendar year-month
#   effects, a linear trend in event time cannot be told apart from a linear
#   trend in calendar time, so the slope of the pre-period coefficients has
#   no meaning. Fixing two pre-period coefficients at zero removes that
#   slope by construction.
#
#   Standard errors are clustered by person. Shaded band = 95% confidence
#   interval (estimate +/- 1.96 standard errors).
#
#   yvar       : name of the outcome column
#   dta        : regression analysis sample (needs bene_id,
#                event_time_num, max_yr_dt, srvc_month)
#   x_scale    : event times shown on the x axis, e.g. c(-12:12)
#   y_l, y_h   : y-axis limits (default: 10% beyond the confidence band)
#   df_fit_out : TRUE returns list(plot, coefficient table) instead of the plot
est_event_study_normalized <- function(yvar, dta, main_title = "", x_scale,
                                       y_l = NULL, y_h = NULL,
                                       point_col = 'steelblue',
                                       df_fit_out = FALSE) {
  
  # Calendar year-month, e.g. "2012-03"
  dta <- dta %>%
    mutate(cal_ym = factor(paste0(max_yr_dt, "-", sprintf("%02d", srvc_month))))
  
  # Model with two normalizations: -12 and -1
  fmla <- paste0(yvar, " ~ i(event_time_num, ref = c(-12, -1)) + cal_ym | bene_id")
  fit <- feols(as.formula(fmla), data = dta, cluster = "bene_id", notes = FALSE)
  
  # Event-time coefficients
  fit_mat <- tidy(fit) %>%
    filter(str_detect(term, "event_time_num")) %>%
    mutate(
      event_time = as.numeric(str_extract(term, "-?\\d+")),
      ci_low = estimate - 1.96 * std.error,
      ci_high = estimate + 1.96 * std.error
    )
  
  # Add the two reference points (zero by construction)
  ref_points <- tibble(
    event_time = c(-12, -1),
    estimate = 0,
    std.error = 0,
    ci_low = 0,
    ci_high = 0
  )
  
  fit_mat <- bind_rows(fit_mat, ref_points) %>%
    arrange(event_time)
  
  if (is.null(y_l)) y_l <- min(fit_mat$ci_low, na.rm = TRUE) * 1.1
  if (is.null(y_h)) y_h <- max(fit_mat$ci_high, na.rm = TRUE) * 1.1
  
  out_fig <- ggplot(fit_mat, aes(x = factor(event_time, levels = x_scale), y = estimate)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    geom_vline(xintercept = which(x_scale == -1) + 0.5, linetype = "dashed", color = "gray50", alpha = 0.5) +
    geom_ribbon(aes(ymin = ci_low, ymax = ci_high, group = 1), alpha = 0.2, fill = point_col) +
    geom_line(aes(group = 1), color = point_col) +
    geom_point(color = point_col, size = 1.4) +
    scale_x_discrete(limits = factor(x_scale)) +
    coord_cartesian(ylim = c(y_l, y_h)) +
    labs(title = main_title, x = "Event Time", y = "Estimate")
  
  if (df_fit_out == TRUE) {
    return(list(out_fig, fit_mat))
  }
  return(out_fig)
}

#=========================================================================
# PART A. NEW DUALS (Figures 3 and 4)
#=========================================================================
panel_evt <- fread(file.path(libin, 'person_month_panel_EVTDUAL.csv'))

#-------------------------------------------------------------------------
# Regression analysis sample
#-------------------------------------------------------------------------
# The panel has every person-month for every new dual. The regression
# analysis sample keeps a person-month only if ALL of the following hold.
# The flags were built in construct_panel_dataset.R.
#
#   event_time in -12..12            within 12 months of the 65th-birthday month
#   continuous_6_flag == 1           the person is enrolled in all 13 months from
#                                    6 before to 6 after the birthday month
#   final_sample_states_flag == 1    the month's state is not an excluded state
#   no_bad_state_switch_flag == 1    the person is never observed in an excluded state
#   top_core_rvu_month_005_flag == 0     the month is not in the top 0.5% of core RVU
#   top_core_spend_month_005_flag == 0   the month is not in the top 0.5% of core spending
#   clean_obs_pre_and_post_flag == 1 the person has at least one month passing the
#                                    rules above before 65 AND at least one after
#
# The outlier rules drop single months, not people, so the panel is
# unbalanced; person fixed effects absorb the change in composition.
rdat_evt12 <- panel_evt %>% 
  filter(event_time%in%c(-12:12),
         continuous_6_flag==1,
         final_sample_states_flag == 1,
         no_bad_state_switch_flag==1,
         top_core_rvu_month_005_flag == 0,
         top_core_spend_month_005_flag==0,
         clean_obs_pre_and_post_flag==1
  ) %>% 
  mutate(
    event_time_num = event_time,     # numeric event time, used in the regression
    event_time = factor(event_time, levels = paste0(seq(-12,12,1))),
    event_time = relevel(event_time, ref = '-1'),
  ) %>% group_by(bene_id) %>% mutate(nm=n()) %>% ungroup()     # nm = months the person contributes

# How each rule changes the sample
n_show <- function(d, label) message(sprintf('  %-52s %9s person-months %7s beneficiaries',
                                             label, format(nrow(d), big.mark = ','), format(n_distinct(d$bene_id), big.mark = ',')))
message('Regression analysis sample, new duals:')
s <- panel_evt;                                               n_show(s, 'All person-months in the panel')
s <- s %>% filter(event_time %in% c(-12:12));                 n_show(s, '+ event time -12 to 12')
s <- s %>% filter(continuous_6_flag == 1);                    n_show(s, '+ 6 months continuous enrollment each side')
s <- s %>% filter(final_sample_states_flag == 1,
                  no_bad_state_switch_flag == 1);             n_show(s, '+ included states, no move to an excluded state')
s <- s %>% filter(top_core_rvu_month_005_flag == 0,
                  top_core_spend_month_005_flag == 0);        n_show(s, '+ drop outlier months (top 0.5%)')
s <- s %>% filter(clean_obs_pre_and_post_flag == 1);          n_show(s, '+ usable month before and after 65')
rm(s)

stopifnot(nrow(rdat_evt12) > 0)

# Figure 4: core spending, core RVU, and RVU by service category
eall <- est_event_study_normalized(
  yvar = 'total_spend_core',
  dta = rdat_evt12,
  main_title = 'Core Spending',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

ecore <- est_event_study_normalized(
  yvar = 'total_rvu_core',
  dta = rdat_evt12,
  main_title = 'Core RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

ee <- est_event_study_normalized(
  yvar = 'total_rvu_rbcs_em_core',
  dta = rdat_evt12,
  main_title = 'E&M RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

ei <- est_event_study_normalized(
  yvar = 'total_rvu_rbcs_cat_I',
  dta = rdat_evt12,
  main_title = 'Imaging RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

ep <- est_event_study_normalized(
  yvar = 'total_rvu_rbcs_cat_P',
  dta = rdat_evt12,
  main_title = 'Procedures RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

et <- est_event_study_normalized(
  yvar = 'total_rvu_rbcs_cat_T',
  dta = rdat_evt12,
  main_title = 'Tests RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

gen_util_plots <- plot_grid(eall, ecore, ee, ei, ep, et, ncol = 2)
gen_util_plots

ggsave(gen_util_plots, filename = file.path(out_fig, 'event_coef_plot_core_BETOS_EVT_normalized.png'),
       width = 9.6, height = 8.49, dpi = 100)

# Figure 3: office visits with primary care clinicians and specialists
e1 <- est_event_study_normalized(
  yvar = 'visits_office_all_primary',
  dta = rdat_evt12,
  main_title = 'Monthly Visits Primary Care',
  x_scale = c(-12:12),
  y_l = -0.04,
  y_h = 0.12,
  point_col = point_color
) + theme_Publication() + theme_extras()

e2 <- est_event_study_normalized(
  yvar = 'visits_office_all_specialist',
  dta = rdat_evt12,
  main_title = 'Monthly Visits Specialist',
  x_scale = c(-12:12),
  y_l = -0.04,
  y_h = 0.12,
  point_col = point_color
) + theme_Publication() + theme_extras()

gen_visit_plot <- plot_grid(e1, e2, ncol = 1)
gen_visit_plot

ggsave(gen_visit_plot, filename = file.path(out_fig, 'event_coef_plot_visits_BETOS_EVT_normalized.png'),
       width = 8.6, height = 8.49, dpi = 100)

#=========================================================================
# PART B. ALWAYS DUALS (Figures 5 and A1)
#=========================================================================
# Always duals are on Medicare before and after 65. A jump here would point
# to something other than the change in insurance (for example treatment
# guidelines that change at 65).
panel_alw <- fread(file.path(libin, 'person_month_panel_ALWDUAL.csv'))

# Regression analysis sample: the same rules as for new duals
rdat_alw12 <- panel_alw %>% 
  filter(event_time%in%c(-12:12),
         continuous_6_flag==1,
         final_sample_states_flag == 1,
         no_bad_state_switch_flag==1,
         top_core_rvu_month_005_flag == 0,
         top_core_spend_month_005_flag==0,
         clean_obs_pre_and_post_flag==1) %>% 
  mutate(
    event_time_num = event_time,
    event_time = factor(event_time, levels = paste0(seq(-12,12,1))),
    event_time = relevel(event_time, ref = '-1'),
  )
message('Always duals, baseline sample: ', n_distinct(rdat_alw12$bene_id), ' beneficiaries, ',
        nrow(rdat_alw12), ' person-months')

eall <- est_event_study_normalized(
  yvar = 'total_spend_core',
  dta = rdat_alw12,
  main_title = 'Core Spending',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

ecore <- est_event_study_normalized(
  yvar = 'total_rvu_core',
  dta = rdat_alw12,
  main_title = 'Core RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

ee <- est_event_study_normalized(
  yvar = 'total_rvu_rbcs_em_core',
  dta = rdat_alw12,
  main_title = 'E&M RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

ei <- est_event_study_normalized(
  yvar = 'total_rvu_rbcs_cat_I',
  dta = rdat_alw12,
  main_title = 'Imaging RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

ep <- est_event_study_normalized(
  yvar = 'total_rvu_rbcs_cat_P',
  dta = rdat_alw12,
  main_title = 'Procedures RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

et <- est_event_study_normalized(
  yvar = 'total_rvu_rbcs_cat_T',
  dta = rdat_alw12,
  main_title = 'Tests RVU',
  x_scale = c(-12:12),
  point_col = point_color
) + theme_Publication() + theme_extras()

gen_util_plots <- plot_grid(eall, ecore, ee, ei, ep, et, ncol = 2)
gen_util_plots

ggsave(gen_util_plots, filename = file.path(out_fig, 'event_coef_plot_core_BETOS_ALW_normalized.png'),
       width = 9.6, height = 8.49, dpi = 100)

# Figure A1: office visits
e1 <- est_event_study_normalized(
  yvar = 'visits_office_all_primary',
  dta = rdat_alw12,
  main_title = 'Monthly Visits Primary Care',
  x_scale = c(-12:12),
  y_l = -0.05,
  y_h = 0.05,
  point_col = point_color
) + theme_Publication() + theme_extras()

e2 <- est_event_study_normalized(
  yvar = 'visits_office_all_specialist',
  dta = rdat_alw12,
  main_title = 'Monthly Visits Specialist',
  x_scale = c(-12:12),
  y_l = -0.06,
  y_h = 0.06,
  point_col = point_color
) + theme_Publication() + theme_extras()

gen_visit_plot <- plot_grid(e1, e2, ncol = 1)
gen_visit_plot

ggsave(gen_visit_plot, filename = file.path(out_fig, 'event_coef_plot_visits_BETOS_ALW_normalized.png'),
       width = 9.6, height = 8.49, dpi = 100)
rm(panel_alw, rdat_alw12)

message('\nDone. Figures are in ', normalizePath(out_fig))
