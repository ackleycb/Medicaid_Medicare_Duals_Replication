#=========================================================================
# macro_functions.R
#
# Helper functions shared by construct_panel_dataset.R and
# estimate_evt_studies.R. Sourcing this file defines functions only; it
# reads and writes nothing.
#
# Contents
#   1. Small utilities            %notin%, Mode, mode_nm, na_replace, to_number
#   2. Plot theme                 theme_Publication
#   3. Sample flags               add_sample_flags
#
# The event-study estimator, est_event_study_normalized(), and all figure
# code are in estimate_evt_studies.R.
#=========================================================================

#-------------------------------------------------------------------------
# 1. Small utilities
#-------------------------------------------------------------------------

# "not in"
`%notin%` <- function(x, y) !(x %in% y)

# Most frequent value (first one if there is a tie)
Mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Most frequent value, ignoring missing and blank entries
mode_nm <- function(x){
  z <- x[!is.na(x) & x != "" & x != " "]
  z1 <- ifelse(length(z) == 0,NA, Mode(z))
  return(z1)
}

# Replace NA with r
na_replace <- function(x,r){ifelse(is.na(x),r,x)}

# Replace non-finite values (NA, Inf, -Inf) with `replace`
to_number <- function(x,replace){ifelse(!is.finite(x),replace,x)}

#-------------------------------------------------------------------------
# 2. Plot theme
#-------------------------------------------------------------------------
theme_Publication <- function(base_size=11, base_family="Times") {
  (ggthemes::theme_foundation(base_size=base_size)
    + theme(plot.title = element_text(size=11),
            text = element_text(),
            panel.background = element_rect(fill = "white", colour = NA),
            plot.background  = element_rect(fill = "white", colour = NA),
            panel.border = element_rect(colour = NA),
            axis.title = element_text(size = rel(1)),
            axis.title.y = element_text(angle=90,vjust =2),
            axis.title.x = element_text(vjust = -0.2),
            axis.text = element_text(), 
            axis.text.x = element_text(size = 7),
            axis.line = element_line(colour="black"),
            axis.ticks = element_line(),
            panel.grid.major = element_line(colour="#f0f0f0"),
            panel.grid.minor = element_blank(),
            legend.key = element_rect(colour = NA),
            legend.position = "bottom",
            legend.direction = "horizontal",
            legend.key.size= grid::unit(0.2, "cm"),
            legend.margin = margin(0, 0, 0, 0),
            legend.title = element_blank(),
            plot.margin=grid::unit(c(10,5,5,5),"mm"),
            strip.background=element_rect(colour="#f0f0f0",fill="#f0f0f0"),
            strip.text = element_text(face="bold")
    ))
}


#-------------------------------------------------------------------------
# 3. Sample flags
#-------------------------------------------------------------------------

# add_sample_flags()
#   Adds the person-month and person-level flags that define the analysis
#   sample. Requires the columns created in construct_panel_dataset.R.
#
#   trim_p : outlier cutoff. A person-month is flagged when its core RVU or
#            its core spending is above this percentile. The percentile is
#            computed over the whole panel passed in (all states, all event
#            times). Baseline = 0.995, i.e. the top 0.5% is flagged.
#
#   Flags created
#     top_core_rvu_month_005_flag    1 = core RVU above the cutoff
#     top_core_spend_month_005_flag  1 = core spending above the cutoff
#     no_bad_state_switch_flag       1 = person is never observed in an excluded state
#     clean_obs_pre_and_post_flag    1 = person has at least one usable month in
#                                        event time -12..-1 AND at least one in 0..12
#   (the "_005_" in the names refers to the baseline cutoff; the names are
#    the same for any trim_p)
add_sample_flags <- function(panel, trim_p = 0.995) {
  
  rvu_core_ub   <- quantile(panel$total_rvu_core, trim_p)
  spend_core_ub <- quantile(panel$total_spend_core, trim_p)
  
  panel %>% 
    mutate(yr_num=as.numeric(max_yr_dt),
           top_core_rvu_month_005_flag = ifelse(total_rvu_core > rvu_core_ub,1,0),
           top_core_spend_month_005_flag = ifelse(total_spend_core > spend_core_ub,1,0)
    ) %>% group_by(bene_id) %>% mutate(no_bad_state_switch_flag =mean(final_sample_states_flag)) %>% 
    ungroup() %>% mutate(no_bad_state_switch_flag=ifelse(no_bad_state_switch_flag==1,1,0)) %>% 
    # A "clean" month passes every month-level rule and is inside the 12-month window
    mutate(clean_month = ifelse(continuous_6_flag==1 &    no_bad_state_switch_flag==1 &
                                  top_core_rvu_month_005_flag == 0 &  top_core_spend_month_005_flag==0 & 
                                  event_time%in% c(-12:12),1,0),
           clean_month_pre = ifelse(clean_month==1 & event_time %in% c(-12:-1),1,0),
           clean_month_post = ifelse(clean_month==1 & event_time %in% c(0:12),1,0)
    ) %>% 
    group_by(bene_id) %>% 
    mutate(clean_month_pre = sum(clean_month_pre,na.rm = TRUE),
           clean_month_post = sum(clean_month_post,na.rm = TRUE)
    ) %>% ungroup() %>% 
    mutate(
      clean_obs_pre_and_post_flag = ifelse(clean_month_pre>0&clean_month_post>0,1,0)
    )
}
