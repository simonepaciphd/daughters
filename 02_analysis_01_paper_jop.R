# Project: The Mayor's Daughter
# File: Analysis & Figures
# Authors: Beatrice Montano, Simone Paci, and Chiara Superti  
# Last updated: 2024.06


# Housekeeping -----------------------------------------------------------------

  ## Packages ------------------------------------------------------------------
    #install.packages("pacman")
    pacman::p_load(httr,
                   rvest,
                   XML,
                   dplyr,
                   lme4,
                   ggplot2,
                   xlsx,
                   readxl,
                   tidyr,
                   stargazer,
                   xtable,
                   AER,
                   estimatr,
                   sjPlot,
                   texreg,
                   ggeffects,
                   sf,
                   betareg,
                   broom.mixed,
                   purrr,
                   cowplot)

  ## Clear ---------------------------------------------------------------------
  rm(list=ls())

  ## Set seed ------------------------------------------------------------------
  set.seed(1963) 
  
  ## Options -------------------------------------------------------------------
  options(scipen=999)

  ## Import ITA data from cleaning file ----------------------------------------

    data = readRDS('02_data/03_data_clean/municipalities_data_FINAL.RDS')
    
    # data = readstata13::read.dta13('02_data/03_data_clean/municipalities_data_FINAL.dta')
    
    ## Save dta for Stata
    #write.csv(data,'02_data/03_data_clean/municipalities_data_FINAL.csv')
    
    data_male = subset(data,sin_female == 0 )
    
    data_male$sin_1term = 1-data_male$sin_inc_imputed
    
# SAMPLE Information ------------------------------
    {
      # should be all comunis between 1998 and 2018
      table(data$year) # 1998-2018 
      length(unique(data$year)) # 21 years  when the major takes on the role
      length(unique(data$mun))  # 8104 comuni (nb. I comuni d'Italia sono 7901, al 1º gennaio 2023)
      # and since we have comune elections every 5 years,
      # which means *we should see* each comune repeated with the same mayor 5 times for a total sample of about 8104*5 = 40,520 mayor_year
      # which means *we should see* each mayor_year 5 times in the outcomes for a total sample of about 202,600 = comune_year
      
      # but (a) some comunes might have elections MORE than every 4 years and (c) we have some missingness in the outcomes, therefore:
      
      count(data) # 168.261 comune_year observations (y)
      
      data$uid_mun_year = paste(data$mun, data$year, data$regione, sep= "")
      length(unique(data$uid_mun_year))                                           # 168,097 unique comune_year (y)
      
      # NOTE: there are 496 comune_year duplicates that we should check / take out !
      
      data$uid   = paste(data$mun, data$year_last_el, sep= "")
      length(unique(data$uid))                                                    # 44,868 unique mayor_term (x) 
      
      # check: all good --> the 44k mayors are in all comunis in all regions in all years
      length(unique(data$mun[!is.na(data$uid)]))                                # who represent 8104 different comunis 
      length(unique(data$regione[!is.na(data$uid)]))                            # distributed (differently) across all 21 regionis 
      table((data$regione[!is.na(data$uid)]))                                    
      table((data$year[!is.na(data$uid)]))                                      # distributed (differently) across all 21 years
      
      # and how come we have more mayor_year than we expected to have? 
      # because some comunis have MORE elections than every four years, so all good!
      
      length(unique(data$uid[!is.na(data$mayor_has_kids)]))                       # 2,222 unique mayor_year (x) for whom we have ANY KIDS info
      length(unique(data$uid[!is.na(data$treat)]))                                # 1,180 unique mayor_year (x) for whom we have GENDER OF KIDS info (T)
      
      length(unique(data$uid[data$treat==0]))                                # 596 unique mayor_year who have only sons (T=0)
      length(unique(data$uid[data$treat==1]))                                # 586 unique mayor_year who have at least one daughter (T=1)
      
      # therefore the actuall regressions sample is 1,180 unique mayor_year (x) for whom we have GENDER OF KIDS info (T)
      length(unique(data$mun[!is.na(data$treat)]))                                # who represent 585 different comunis 
      length(unique(data$regione[!is.na(data$treat)]))                            # distributed (differently) across all 21 regionis 
      table((data$regione[!is.na(data$treat)]))                                    
      table((data$year[!is.na(data$treat)]))                                      # distributed (differently) across all 21 years
      
      # info on data-collection
      
      # target:
      
      length(unique(data$uid_mun_year))                                           # 168,097 unique comune_year (y)
      
      length(unique(data$uid))                                                    # 44,868 unique mayor_term (x) 
      
      length(unique(data$sin_name))                                               # 27,816 mayors total (targeted by GPT)
      # 1,341 targeted by the RAs
      # coded:
      
      length(unique(data$uid_mun_year[data$info_found == 1]))                     # 2556 mun-year were coded by RAs
      length(unique(data$uid[data$info_found == 1]))                              # 728  mayor-term were coded by RAs
      length(unique(data$sin_name[data$info_found == 1]))                         # 488  mayors were coded by RAs (ballpark good proxy, since 98% who info_found == 1 has num_kids > 1)
      paste0(round(length(unique(data$sin_name[data$info_found == 1]))/1346,2))   # which is 36% of the mayors targeted (2008/2018 & pop > 15,000)
      
      length(unique(data$uid_mun_year[!is.na(data$num_kids_gpt)]))                  # 3104 mun-year were coded by GPT
      length(unique(data$uid[!is.na(data$num_kids_gpt)]))                           #  848 mayor-term were coded by GPT
      length(unique(data$sin_name[!is.na(data$num_kids_gpt)]))                      #  525 mayors were coded by GPT
      
      length(unique(data$sin_name[!is.na(data$num_kids_gpt) & data$info_found == 1]))   # 259 mayors were coded by BOTH
      paste0(round(259/525,2))                                                 # so 50% of chatGPT is new sample and 50% is same sample as RAs
      
      length(unique(data$sin_name[!is.na(data$num_kids_gpt) | data$info_found == 1]))   # 755 mayors were coded by EITHER 
      paste0(round(749/27816,2))                                                 # which is 3% of all the mayors
      
      # FIGURE OUT THIS:
      length(unique(data$sin_name[!is.na(data$num_kids_gpt) & data$year < 2008]))   # 188 are for before 2008
      length(unique(data$sin_name[!is.na(data$num_kids_gpt) & data$pop_tot_2001 < 15000], na.rm= TRUE))   # 188 are for small cities
      length(unique(data$sin_name[!is.na(data$num_kids_gpt) & (data$pop_tot_2001 < 15000 | data$year < 2008)], na.rm= TRUE)) 
      
      length(unique(data$sin_name[data$num_kids_human >= 1 & data$pop_tot_2001 < 15000], na.rm= TRUE))   # 41 humans are for small cities -- these are mostly sicilia and trentino where we left in those with less than 15k because they have majoritarian system.
    }
    
    

# MAIN PAPER ------------------------------------------------------------------- 

  # Cross Country Analysis 
  
  ## Figure 1: Paternalism Across Europe ------------------
  ess = read.csv('02_data/Other Data/ess/ESS11.csv')
  
  country_full_names <- c(
    "AT" = "Austria", "BE" = "Belgium", "CH" = "Switzerland", 
    "CY" = "Cyprus", "DE" = "Germany", "ES" = "Spain", 
    "FI" = "Finland", "FR" = "France", "GB" = "United Kingdom", 
    "GR" = "Greece", "HR" = "Croatia", "HU" = "Hungary", 
    "IE" = "Ireland", "IS" = "Iceland", "IT" = "Italy", 
    "LT" = "Lithuania", "NL" = "Netherlands", "NO" = "Norway", 
    "PL" = "Poland", "PT" = "Portugal", "RS" = "Serbia", 
    "SE" = "Sweden", "SI" = "Slovenia", "SK" = "Slovakia"
  )
  ess$country <- country_full_names[ess$cntry]
  
  ess <- ess[!ess$wprtbym %in% c(7, 8, 9), ]
  
  # Create a summary table with percentages by country and response category
  summary_table <- prop.table(table(ess$country, ess$wprtbym), margin = 1) * 100
  
  # Convert the table to a data frame for visualization
  summary_df <- as.data.frame(summary_table)
  colnames(summary_df) <- c("Country", "Response", "Percentage")
  
  # Relabel the response categories
  response_labels <- c(
    "1" = "Agree strongly", 
    "2" = "Agree", 
    "3" = "Neither agree nor disagree", 
    "4" = "Disagree", 
    "5" = "Disagree strongly"
  )
  summary_df$Response <- factor(summary_df$Response, levels = names(response_labels), labels = response_labels)
  
  # Create a histogram
  country_means <- aggregate(ess$wprtbym, by = list(Country = ess$country), FUN = mean)
  colnames(country_means) <- c("Country", "Mean")
  
  # Order countries by mean
  ordered_countries <- country_means[order(country_means$Mean), "Country"]
  
  # Update the country factor to reflect the new order
  summary_df$Country <- factor(summary_df$Country, levels = ordered_countries)
  
  ggplot(summary_df, aes(x = Country, y = Percentage, fill = Response)) +
    geom_bar(stat = "identity") +
    scale_fill_grey(start = 0.2, end = 0.8) +
    labs(
      title = "Do You Think Women Should Be Protected by Men?",
      x = "",
      y = "Respondents (%)",
      fill = ""
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 10,
                                 face = ifelse(levels(summary_df$Country) == "Italy", "bold", "plain")),
      legend.position = "bottom",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 10),
      axis.text.y = element_text(size = 10)
    )
  
  ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/Graph_ESS_paternalism.pdf", 
         width = 30, height = 20,
         units = "cm")
  
  ## WB Data 
  ## Figure 2: Pro-Women Policies and Gender Egalitarianism Across Countries ----------------------------
  
  # need to add the WBdata cleaning to the 01_data_cleaning.R
  
  data_WB = readRDS('02_data/Other Data/Data World Bank Gender Laws/data_WB_clean.RDS')
  
  # Scatterplot of Protective vs. Emancipatory
  p1=ggplot(data_WB[!is.na(data_WB$summary_index_quartile),], 
         aes(x = SAFETY, y = CHILDCARE, color=as.factor(summary_index_quartile))) +
    geom_jitter(alpha = 0.7) +
    geom_abline(slope = 1, intercept = 0, linetype = "dotted") +
    scale_color_grey(start = 1, end = 0) +
    labs(title = "",
         x = "Protective Policy Score (Gender Violence)",
         y = "Emancipatory Policy Score (Childcare)",
         color = "Gender \nEgalitarianism \nQuartiles") +
    theme_classic() +
    theme(legend.position = "bottom")
  
  # Descriptive Relationship between Gender Egalitarianism and Protective/Emancipatory Ratio
  
  k = max(max(data_WB$labor_participation_gender_ratio,na.rm=T),
          max(data_WB$years_schooling_gender_ratio,na.rm=T))
  
  data_long <- data_WB %>%
    dplyr::select(ratio_safety_child, GSNI_0bias, years_schooling_gender_ratio, 
                  labor_participation_gender_ratio, female_internet) %>%
    pivot_longer(cols = -ratio_safety_child, names_to = "Predictor", values_to = "Value") %>%
    mutate(
      Rescaled_Value = case_when(
        Predictor %in% c("years_schooling_gender_ratio", "labor_participation_gender_ratio") ~ Value,
        TRUE ~ Value / 100 * k
      ),
      Predictor = case_when(
        Predictor == "GSNI_0bias" ~ "Gender Social Norms Index (% No Bias)",
        Predictor == "years_schooling_gender_ratio" ~ "Years Schooling (Gender Ratio)",
        Predictor == "labor_participation_gender_ratio" ~ "Labor Participation (Gender Ratio)",
        Predictor == "female_internet" ~ "Female Internet Usage (% Pop)"
      )
    )
  
  # Create the plot
  p2=ggplot(data_long, aes(x = Rescaled_Value, y = ratio_safety_child, color = Predictor)) +
    geom_jitter(alpha = 0.2) +
    geom_smooth(method = "lm", se = TRUE) +
    geom_hline(yintercept = 1, linetype = "dotted") +
    scale_x_continuous(
      name = "",
      sec.axis = sec_axis(~ . * 100 / k, name = "", 
                          labels = scales::percent_format(scale = 1))
    ) +
    scale_color_viridis_d(option = "C", end = 0.8, guide = guide_legend(nrow = 2)) + # Color-blind-friendly palette
    labs(
      title = "",
      y = "Protective/Emancipatory Policy Ratio",
      color = ""
    ) +
    theme_classic() +
    theme(
      legend.position = "bottom",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 9),
      axis.title.x.top = element_text(size = 10),
      axis.text.x.top = element_text(size = 8),
      axis.ticks.x.top = element_line()
    )
  
  plot_grid(p1,p2,nrow=1)
  
  ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/cross_country_plots.pdf", 
         width = 30, height = 15,
         units = "cm")
  
# Measuring Patriarchy 
  
  ## Figure 3: Correlation between Historical and Contemporary proxies of patriarchal norms -----
  
  data_prov = data %>% group_by(regione, prov, year) %>%
    summarize(
      calls_violence_p = mean(calls_violence_p,na.rm=T),
      calls_violence_ratio_p = mean(calls_violence_victims_p/(calls_violence_users_p+calls_violence_victims_p),na.rm=T),
      ref74_yes_p_std = mean(ref74_yes_p_std,na.rm=T),
      ref81_prolife_yes_p_std = mean(ref81_prolife_yes_p_std,na.rm=T))
  
  
  outcomes_vec <- c("Women Council (%)" = "scale(council_female)",
                    "Women Mayor" = "scale(sin_female)",
                    'Women Protests'='scale(protest_women)',
                    'Non-Religious \n Female Street Names (%)'='scale(street_female_nonreligious_p)',
                    'Homemaker (%)'='scale(housewives_p_2001)',
                    'Workforce Gap (%)'='scale(workforce_gender_gap_2001)')
  
  spec=' + as.factor(regione) + as.factor(year)'
  spec_noy = gsub(' \\+ as.factor\\(year\\)','',spec)
  
  # Divorce 74
  ref74_yes_p_models <- list()
  for (y in 1:length(outcomes_vec)){
    if(outcomes_vec[y] == 'scale(calls_violence_p)'){
      ref74_yes_p_models[[y]] <- 
        lm_robust(as.formula(paste0(outcomes_vec[y], " ~ ref74_yes_p_std",spec)),
                  se_type = "stata",
                  clusters = prov,
                  data = data_prov) # dati provincia/anno
      
    }else if(outcomes_vec[y] %in% c('scale(protest_women)','scale(street_female_nonreligious_p)',
                                    'scale(housewives_p_2001)','scale(workforce_gender_gap_2001)')){
      
      ref74_yes_p_models[[y]] <- 
        lm_robust(as.formula(paste0(outcomes_vec[y], " ~ ref74_yes_p_std",spec_noy)),
                  se_type = "stata",
                  clusters = mun,
                  data = data[data$year==2001,]) # dati solo per un anno (uno qualsiasi)
      
    }else{
      
      ref74_yes_p_models[[y]] <- 
        lm_robust(as.formula(paste0(outcomes_vec[y], " ~ ref74_yes_p_std",spec)),
                  se_type = "stata",
                  clusters = mun,
                  data = data)
    }}
  names(ref74_yes_p_models) <- names(outcomes_vec)
  ref74_yes_p_models_summary <- lapply(ref74_yes_p_models, tidy) |>
    bind_rows(.id = "outcome") |>
    mutate(term = ifelse(term == "(Intercept)", "intercept", term),
           estimand = "ols")
  
  # Abortion 81
  ref81_prolife_yes_p_models <- list()
  for (y in 1:length(outcomes_vec)) {
    
    if(outcomes_vec[y] == 'scale(calls_violence_p)'){
      ref81_prolife_yes_p_models[[y]] <- 
        lm_robust(as.formula(paste0(outcomes_vec[y], " ~ ref81_prolife_yes_p_std",spec)),
                  se_type = "stata",
                  clusters = prov,
                  data = data_prov) # dati provincia/anno
      
    }else if(outcomes_vec[y] %in% c('scale(protest_women)','scale(street_female_nonreligious_p)',
                                    'scale(housewives_p_2001)','scale(workforce_gender_gap_2001)')){
      
      ref81_prolife_yes_p_models[[y]] <- 
        lm_robust(as.formula(paste0(outcomes_vec[y], " ~ ref81_prolife_yes_p_std",spec_noy)),
                  se_type = "stata",
                  clusters = mun,
                  data = data[data$year==2001,]) # dati solo per un anno (uno qualsiasi)
      
    }else{
      
      ref81_prolife_yes_p_models[[y]] <- 
        lm_robust(as.formula(paste0(outcomes_vec[y], " ~ ref81_prolife_yes_p_std",spec)),
                  se_type = "stata",
                  clusters = mun,
                  data = data)
    }}
  names(ref81_prolife_yes_p_models) <- names(outcomes_vec)
  ref81_prolife_yes_p_models_summary <- lapply(ref81_prolife_yes_p_models, tidy) |>
    bind_rows(.id = "outcome") |>
    mutate(term = ifelse(term == "(Intercept)", "intercept", term),
           estimand = "ols")
  
  
  models_summary <- bind_rows(ref74_yes_p_models_summary,
                              ref81_prolife_yes_p_models_summary)
  
  models_summary <- models_summary |>
    mutate(outcome_f = factor(outcome, levels = c("Women Protests",
                                                  'Women Council (%)',
                                                  "Women Mayor",
                                                  'Non-Religious \n Female Street Names (%)',
                                                  'Homemaker (%)',
                                                  'Workforce Gap (%)')),
           term = case_when(term == "ref74_yes_p_std" ~ "Vote Against Divorce (1974)",
                            term == "ref81_prolife_yes_p_std" ~ "Vote Against Abortion (1981)"),
           term_f = factor(term, levels = c( "Vote Against  Abortion (1981)",
                                             "Vote Against  Divorce (1974)")))
  
  models_summary <- filter(models_summary, term != "intercept" | term != "NA")
  # models_summary <- filter(models_summary, outcome != "Procur.")
  
  colors <- c("Vote Against Divorce (1974)" = "black", 
              "Vote Against Abortion (1981)" = "gray")
  shapes <- c("Vote Against Divorce (1974)" = 16, 
              "Vote Against Abortion (1981)" = 15)
  
  ggplot(models_summary,
         aes(x = estimate,
             y = outcome_f,
             group = term,
             color = term)) +
    geom_point(size = 3,
               position = position_dodge(width = 0.5)) +
    geom_errorbar(aes(xmin = conf.low,
                      xmax = conf.high),
                  width = 0,
                  position = position_dodge(width = 0.50)) +
    geom_vline(aes(xintercept = 0), linetype = "dashed") +
    scale_y_discrete(name = "Outcome",
                     labels = function(x) stringr::str_wrap(x, width = 18)) +
    theme_classic() +
    scale_color_manual(values = colors,
                       name = "Proxy",
                       labels = function(x) stringr::str_wrap(x, width = 18)) +  # Wrap legend labels at width 10
    theme(legend.position = "bottom",
          plot.margin = margin(r = 4, unit = "lines"),
          text = element_text(size = 14),
          axis.text = element_text(size = 14),
          legend.text = element_text(size= 14),
          axis.title.y = element_blank())
 
  ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/proxy_validation_covariates_full.pdf", width = 15, height = 15,
         units = "cm")
  
# Validation of Daughters Effect 
  
  ## Figure 4: Having a Daughter Impacts Paternalistic and Feminist Attitudes Differently Across Levels of Patriarchy ------
  
  ess= readRDS('02_data/Other Data/ess/ESS11.RDS')
  ess = ess[ess$female==0,]
  ess$year = substr(ess$date, 1, 4)
  data_WB = readRDS('02_data/Other Data/Data World Bank Gender Laws/data_WB_clean.RDS')
  
  data_WB$country = data_WB$Country
  
  
  m1 = lmer(scale(women_should_be_protect) ~ treat_daughter+
              scale(age) + income + edu +
              left_right + religiosity + native + news +
              (1|year) +
              (1|num_kids) + (0+treat_daughter|country), 
            ess)
  
  m2 = lmer(scale(econ_emancipate_good) ~ treat_daughter+
              scale(age) + income + edu +
              left_right + religiosity + native + news +
              (1|year) +
              (1|num_kids) + (0+treat_daughter|country), ess)
  
  
  # Extract random effects and their standard errors
  random_effects <- ranef(m1, condVar = TRUE)$country
  se_effects <- attr(ranef(m1, condVar = TRUE)$country, "postVar")
  
  random_effects2 <- ranef(m2, condVar = TRUE)$country
  se_effects2 <- attr(ranef(m2, condVar = TRUE)$country, "postVar")
  
  # Create data frame for treat_daughter random effect
  random_effects_treat_daughter <- data.frame(
    country = rownames(random_effects),
    treat_daughter_effect_protect = random_effects[, "treat_daughter"],
    treat_daughter_effect_emancipate = random_effects2[, "treat_daughter"]
  )
  
  # Extract standard errors for treat_daughter
  random_effects_treat_daughter$se <- sqrt(se_effects[1, 1, ]) # Ensure correct indexing
  random_effects_treat_daughter$se2 <- sqrt(se_effects2[1, 1, ]) # Ensure correct indexing
  
  # Calculate confidence intervals
  random_effects_treat_daughter <- random_effects_treat_daughter %>%
    mutate(
      lower = treat_daughter_effect_protect - 1.96 * se,
      upper = treat_daughter_effect_protect + 1.96 * se,
      lower2 = treat_daughter_effect_emancipate - 1.96 * se2,
      upper2 = treat_daughter_effect_emancipate + 1.96 * se2
    )
  
  t1=random_effects_treat_daughter[,c('country','treat_daughter_effect_protect',
                                      'upper','lower')]
  colnames(t1)[2] = 'treat_daughter_effect'
  t1$type = 'Paternalism: Women Should Be Protected by Men'
  t1$order = t1$treat_daughter_effect
  
  t2=random_effects_treat_daughter[,c('country',
                                      'treat_daughter_effect_protect',
                                      'treat_daughter_effect_emancipate',
                                      'upper2','lower2')]
  colnames(t2)[2:5] = c('order','treat_daughter_effect','upper','lower')
  t2$type = 'Feminism: Equal Pay and Hiring Policies are Good'
  
  df = rbind(t1,t2)
  
  
  df = left_join(df,data_WB)
  
  # Calculate the scaling factor
  scaling_factor <- max(df$treat_daughter_effect) / max(df$summary_index)
  
  # Add scaled summary index to the dataframe
  df <- df %>%
    mutate(scaled_summary_index = summary_index /4)
  
  ggplot(df, aes(y = treat_daughter_effect, 
                 x = reorder(country, summary_index), 
                 color = type)) +
    geom_col(aes(y = scaled_summary_index), fill = "lightgray", color = NA) +
    geom_point(position = position_dodge(width = 0.5)) +
    geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.2, 
                  position = position_dodge(width = 0.5)) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_smooth(aes(x = summary_index*16, y = treat_daughter_effect, 
                    color = type, fill=type),alpha=0.2, 
                method = "lm", se = TRUE, inherit.aes = FALSE) +
    scale_y_continuous(
      name = "Estimated Daughter Effect",
      sec.axis = sec_axis(~ . / scaling_factor, 
                          name = "Gender Egalitarianism Index")
    ) +
    labs(
      y = "",
      x = "",
      title = ""
    ) +
    theme_classic() +
    theme(
      legend.position = "bottom",
      legend.box = "horizontal",
      legend.title = element_blank(),
      axis.text.x = element_text(angle = 90),
      text = element_text(size = 20)
    ) +
    guides(color = guide_legend(nrow = 2))
  
  
  ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/ess_daughters_effects.pdf", 
         width = 30, height = 20,
         units = "cm")
  
  
  
# Heterogeneous Effect of Daughters by Patriarchy 
 
    ## Table 2: Patriarchal Norms Mediate the Daughter Effect on Emancipatory Spending -----------
    
    m1 = lm(I(exp_prowomen_p*100) ~ treat*ref74_yes_p +
              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
            data_male)
    
    m2 = lm(I(exp_prowomen_p*100) ~ treat*ref74_yes_p +
              sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
              average_income_imputed + ineq_imputed +
              pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
              housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
              street_female_nonreligious_p_imputed  +
              sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
              emanc_spend_above_median_prior_adms_imputed +
              coder_human_control +
              as.factor(regione) + as.factor(year) + as.factor(num_kids),
            data_male)
    
    m2_nolag = lm(I(exp_prowomen_p*100) ~ treat*ref74_yes_p +
                    sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                    average_income_imputed + ineq_imputed +
                    pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                    housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                    street_female_nonreligious_p_imputed  +
                    sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
 #                   emanc_spend_above_median_prior_adms_imputed +
                    coder_human_control +
                    as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                  data_male)
    
    m3 = lm(I(exp_prowomen_p*100) ~ treat*ref81_prolife_yes_p +
              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
            data_male)
    
    m4 = lm(I(exp_prowomen_p*100) ~ treat*ref81_prolife_yes_p +
              sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
              average_income_imputed + ineq_imputed +
              pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
              housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
              street_female_nonreligious_p_imputed  +
              sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
              emanc_spend_above_median_prior_adms_imputed +
              coder_human_control +
              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
            data_male)
    
    m4_nolag = lm(I(exp_prowomen_p*100) ~ treat*ref81_prolife_yes_p +
                    sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                    average_income_imputed + ineq_imputed +
                    pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                    housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                    street_female_nonreligious_p_imputed  +
                    sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                 #   emanc_spend_above_median_prior_adms_imputed +
                    coder_human_control +
                    as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                  data_male)
    
    se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
    se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
    se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
    se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
    se2r_nolag <- coeftest(m2_nolag, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
    se4r_nolag <- coeftest(m4_nolag, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
    
    
    cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                  length(unique(data_male[rownames(m2$model),]$sin_name)),
                  length(unique(data_male[rownames(m3$model),]$sin_name)),
                  length(unique(data_male[rownames(m4$model),]$sin_name)),
                  length(unique(data_male[rownames(m2_nolag$model),]$sin_name)),
                  length(unique(data_male[rownames(m4_nolag$model),]$sin_name)))
    
    dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
                mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
                mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
                mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T),
                mean(data_male[rownames(m2_nolag$model),]$exp_prowomen_p*100,na.rm=T),
                mean(data_male[rownames(m4_nolag$model),]$exp_prowomen_p*100,na.rm=T))
    dv_mean=round(dv_mean,2)
    
    stargazer(m1,m2,m3,m4,
              dep.var.caption = '',
              dep.var.labels = c('Share of Spending on Child \\& Elderly Care'),
              keep = paste0('^',c('treat',
                                  'ref74_yes_p',
                                  'ref81_prolife_yes_p',
                                  'treat:ref74_yes_p', 
                                  'treat:ref81_prolife_yes_p', 
                                  "sin_age_imputed",
                                  "sin_samepob_imputed",
                                  "sin_edu_imputed",
                                  'sin_inc_imputed',
                                  'sin_civica_imputed',
                                  'average_income_imputed',
                                  'ineq_imputed',
                                  'pop_tot_2001_log_imputed',
                                  'pop_female_2001_p_imputed',
                                  'degree_p_2001_imputed',
                                  'housewives_p_2001_imputed',
                                  'workforce_gender_gap_2001_imputed',
                                  'street_female_nonreligious_p_imputed',  
                                  'sin_female_prior_adm_imputed', 
                                  'council_female_prior_adm_imputed', 
                                  'emanc_spend_above_median_prior_adms_imputed',
                                  'coder_human_control_imputed'),'$'),
              order = paste0('^',c('treat',
                                   'ref74_yes_p',
                                   'ref81_prolife_yes_p',
                                   'treat:ref74_yes_p', 
                                   'treat:ref81_prolife_yes_p', 
                                   "sin_age_imputed",
                                   "sin_samepob_imputed",
                                   "sin_edu_imputed",
                                   'sin_inc_imputed',
                                   'sin_civica_imputed',
                                   'average_income_imputed',
                                   'ineq_imputed',
                                   'pop_tot_2001_log_imputed',
                                   'pop_female_2001_p_imputed',
                                   'degree_p_2001_imputed',
                                   'housewives_p_2001_imputed',
                                   'workforce_gender_gap_2001_imputed',
                                   'street_female_nonreligious_p_imputed',  
                                   'sin_female_prior_adm_imputed', 
                                   'council_female_prior_adm_imputed', 
                                   'emanc_spend_above_median_prior_adms_imputed',
                                   'coder_human_control_imputed'),'$'),
              covariate.labels = c('Has Daughter',
                                   'Patriarchy: Vote Against Divorce (74)',
                                   'Patriarchy: Vote Against Abortion (81)',
                                   'Daugher*Patriarchy74',
                                   'Daugher*Patriarchy81',
                                   'Mayor: Age',
                                   'Mayor: Hometown',
                                   'Mayor: Education',
                                   'Mayor: Term-Limited',
                                   'Mayor: Civic List',
                                   'City: Mean Income',
                                   'City: Income Inequality',
                                   'City: (2001) (log) Population',
                                   'City: (2001) \\% Female Pop ',
                                   'City: (2001) \\% BA Degrees',
                                   'City Norms: (2001) \\% Homemakers',
                                   'City Norms: (2001) \\% Workforce Gap',
                                   'City Norms: Non-Rel Female Streets',  
                                   'Previus Mayor: Woman', 
                                   'Previous Mayor: \\% Wom. Council', 
                                   'Previous Mayor: DV Above Median',
                                   'Daughter is Human Coded'),
              keep.stat = c('n'),
              add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                               c("N Kids FE", rep('Yes',4)),
                               c("Region FE", rep('Yes',4)),
                               c("Year FE", rep('Yes',4)),
                               c("Cluster SE",rep('Mayor',4)),
                               c("Cluster N",cluster_n),
                               c('Mean DV',dv_mean)),
              omit = 'Constant',
              se = list(se1r,se2r,se3r,se4r),
              star.cutoffs = c(0.1,0.05, 0.01, 0.001),
              star.char = c('+','*','**','***'),
              no.space = T,
              digits=2,
              float = FALSE,
              omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
              out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_emancipatory_full_BM.tex')
    
    stargazer(m1,m2,m3,m4,
              dep.var.caption = '',
              dep.var.labels = c('Share of Spending on Child \\& Elderly Care'),
              keep = paste0('^',c('treat',
                                  'ref74_yes_p',
                                  'ref81_prolife_yes_p',
                                  'treat:ref74_yes_p', 
                                  'treat:ref81_prolife_yes_p'),'$'),
              order = paste0('^',c('treat',
                                   'ref74_yes_p',
                                   'ref81_prolife_yes_p',
                                   'treat:ref74_yes_p', 
                                   'treat:ref81_prolife_yes_p'),'$'),
              covariate.labels = c('Has Daughter',
                                   'Patriarchy: Vote Against Divorce (74)',
                                   'Patriarchy: Vote Against Abortion (81)',
                                   'Daugher*Patriarchy74',
                                   'Daugher*Patriarchy81'),
              keep.stat = c('n'),
              add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                               c("N Kids FE", rep('Yes',4)),
                               c("Region FE", rep('Yes',4)),
                               c("Year FE", rep('Yes',4)),
                               c("Cluster SE",rep('Mayor',4)),
                               c("Cluster N",cluster_n),
                               c('Mean DV',dv_mean)),
              omit = 'Constant',
              se = list(se1r,se2r,se3r,se4r),
              star.cutoffs = c(0.1,0.05, 0.01, 0.001),
              star.char = c('+','*','**','***'),
              no.space = T,
              digits=2,
              float = FALSE,
              omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
              out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_emancipatory_BM.tex')


    # Magnitudes of Daughter effect on Emancipatory Spending (remember DV*100)
    
        # Referendum 1974
        # Daughter effect in lowest patriarchy quartile
        eff = round(coef(m2)["treat"]+(coef(m2)["treat:ref74_yes_p"]*quantile(m2$model$ref74_yes_p)[1]),2)
        paste0(eff,'%')
        # % increase vs median value
        paste0(round(100*eff/median(m2$model$`I(exp_prowomen_p * 100)`),2),'%')
        
        # daughter effect in highest patriarchy quartile
        eff = round(coef(m2)["treat"]+(coef(m2)["treat:ref74_yes_p"]*quantile(m2$model$ref74_yes_p)[4]),2)
        paste0(eff,'%')
        # % increase vs median value
        paste0(round(100*eff/median(m2$model$`I(exp_prowomen_p * 100)`),2),'%')
        
        # Referendum 1981
        # Daughter effect in lowest patriarchy quartile
        eff = round(coef(m4)["treat"]+(coef(m4)["treat:ref81_prolife_yes_p"]*quantile(m4$model$ref81_prolife_yes_p)[1]),2)
        paste0(eff,'%')
        # % increase vs median value
        paste0(round(100*eff/median(m4$model$`I(exp_prowomen_p * 100)`),2),'%')
        
        # daughter effect in highest patriarchy quartile
        eff = round(coef(m4)["treat"]+(coef(m4)["treat:ref81_prolife_yes_p"]*quantile(m4$model$ref81_prolife_yes_p)[4]),2)
        paste0(eff,'%')
        # % increase vs median value
        paste0(round(100*eff/median(m4$model$`I(exp_prowomen_p * 100)`),2),'%')
        

    
     
    ## Table 3: Patriarchal Norms Mediate the Daughter Effect on Protective Spending ---------------
    
        m1 = lm(spending_violence_women_log ~ treat*ref74_yes_p +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male)
        
        m2 = lm(spending_violence_women_log ~ treat*ref74_yes_p +
                  sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                  average_income_imputed + ineq_imputed +
                  pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                  housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                  street_female_nonreligious_p_imputed  +
                  sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                  spending_violence_women_bi_prior_adm_imputed +
                  coder_human_control_imputed +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male)

        m2_nolag = lm(spending_violence_women_log ~ treat*ref74_yes_p +
                        sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                        average_income_imputed + ineq_imputed +
                        pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                        housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                        street_female_nonreligious_p_imputed  +
                        sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                     #   spending_violence_women_bi_prior_adm_imputed +
                        coder_human_control_imputed +
                        as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                      data_male)
        
        m3 = lm(spending_violence_women_log ~ treat*ref81_prolife_yes_p +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male)
        
        m4 = lm(spending_violence_women_log ~ treat*ref81_prolife_yes_p +
                  sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                  average_income_imputed + ineq_imputed +
                  pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                  housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                  street_female_nonreligious_p_imputed  +
                  sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                  spending_violence_women_bi_prior_adm_imputed +
                  coder_human_control_imputed +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male)
        
        m4_nolag = lm(spending_violence_women_log ~ treat*ref81_prolife_yes_p +
                        sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                        average_income_imputed + ineq_imputed +
                        pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                        housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                        street_female_nonreligious_p_imputed  +
                        sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                 #      spending_violence_women_bi_prior_adm_imputed +
                        coder_human_control_imputed +
                        as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                      data_male)
        
        
        se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se2r_nolag <- coeftest(m2_nolag, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se4r_nolag <- coeftest(m4_nolag, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        
        cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                      length(unique(data_male[rownames(m2$model),]$sin_name)),
                      length(unique(data_male[rownames(m3$model),]$sin_name)),
                      length(unique(data_male[rownames(m4$model),]$sin_name)),
                      length(unique(data_male[rownames(m2_nolag$model),]$sin_name)),
                      length(unique(data_male[rownames(m4_nolag$model),]$sin_name)))
        
        dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m2_nolag$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m4_nolag$model),]$exp_prowomen_p*100,na.rm=T))
        dv_mean=round(dv_mean,2)
        
        stargazer(m1,m2,m3,m4,
                  dep.var.caption = '',
                  dep.var.labels = c('(Log) Share of Spending on Gender Violence Prevention'),
                  keep = paste0('^',c('treat',
                                      'ref74_yes_p',
                                      'ref81_prolife_yes_p',
                                      'treat:ref74_yes_p', 
                                      'treat:ref81_prolife_yes_p', 
                                      "sin_age_imputed",
                                      "sin_samepob_imputed",
                                      "sin_edu_imputed",
                                      'sin_inc_imputed',
                                      'sin_civica_imputed',
                                      'average_income_imputed',
                                      'ineq_imputed',
                                      'pop_tot_2001_log_imputed',
                                      'pop_female_2001_p_imputed',
                                      'degree_p_2001_imputed',
                                      'housewives_p_2001_imputed',
                                      'workforce_gender_gap_2001_imputed',
                                      'street_female_nonreligious_p_imputed',  
                                      'sin_female_prior_adm_imputed', 
                                      'council_female_prior_adm_imputed', 
                                      'spending_violence_women_bi_prior_adm_imputed',
                                      'coder_human_control_imputed'),'$'),
                  order = paste0('^',c('treat',
                                       'ref74_yes_p',
                                       'ref81_prolife_yes_p',
                                       'treat:ref74_yes_p', 
                                       'treat:ref81_prolife_yes_p', 
                                       "sin_age_imputed",
                                       "sin_samepob_imputed",
                                       "sin_edu_imputed",
                                       'sin_inc_imputed',
                                       'sin_civica_imputed',
                                       'average_income_imputed',
                                       'ineq_imputed',
                                       'pop_tot_2001_log_imputed',
                                       'pop_female_2001_p_imputed',
                                       'degree_p_2001_imputed',
                                       'housewives_p_2001_imputed',
                                       'workforce_gender_gap_2001_imputed',
                                       'street_female_nonreligious_p_imputed',  
                                       'sin_female_prior_adm_imputed', 
                                       'council_female_prior_adm_imputed', 
                                       'spending_violence_women_bi_prior_adm_imputed',
                                       'coder_human_control_imputed'),'$'),
                  covariate.labels = c('Has Daughter',
                                       'Patriarchy: Vote Against Divorce (74)',
                                       'Patriarchy: Vote Against Abortion (81)',
                                       'Daugher*Patriarchy74',
                                       'Daugher*Patriarchy81',
                                       'Mayor: Age',
                                       'Mayor: Hometown',
                                       'Mayor: Education',
                                       'Mayor: Term-Limited',
                                       'Mayor: Civic List',
                                       'City: Mean Income',
                                       'City: Income Inequality',
                                       'City: (2001) (log) Population',
                                       'City: (2001) \\% Female Pop ',
                                       'City: (2001) \\% BA Degrees',
                                       'City Norms: (2001) \\% Homemakers',
                                       'City Norms: (2001) \\% Workforce Gap',
                                       'City Norms: Non-Rel Female Streets',  
                                       'Previus Mayor: Woman', 
                                       'Previous Mayor: \\% Wom. Council', 
                                       'Previous Mayor: Mean DV (Binary)',
                                       'Daughter is Human Coded'),
                  keep.stat = c('n'),
                  add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                                   c("N Kids FE", rep('Yes',4)),
                                   c("Region FE", rep('Yes',4)),
                                   c("Year FE", rep('Yes',4)),
                                   c("Cluster SE",rep('Mayor',4)),
                                   c("Cluster N",cluster_n),
                                   c('Mean DV (log)',dv_mean)),
                  omit = 'Constant',
                  se = list(se1r,se2r,se3r,se4r),
                  star.cutoffs = c(0.1,0.05, 0.01, 0.001),
                  star.char = c('+','*','**','***'),
                  no.space = T,
                  digits=2,
                  float = FALSE,
                  omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
                  out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_protective_log_full_BM.tex')
        
        
        
        stargazer(m1,m2,m3,m4,
                  dep.var.caption = '',
                  dep.var.labels = c('(Log) Share of Spending on Gender Violence Prevention'),
                  keep = paste0('^',c('treat',
                                      'ref74_yes_p',
                                      'ref81_prolife_yes_p',
                                      'treat:ref74_yes_p', 
                                      'treat:ref81_prolife_yes_p'),'$'),
                  order = paste0('^',c('treat',
                                       'ref74_yes_p',
                                       'ref81_prolife_yes_p',
                                       'treat:ref74_yes_p', 
                                       'treat:ref81_prolife_yes_p'),'$'),
                  covariate.labels = c('Has Daughter',
                                       'Patriarchy: Vote Against Divorce (74)',
                                       'Patriarchy: Vote Against Abortion (81)',
                                       'Daugher*Patriarchy74',
                                       'Daugher*Patriarchy81'),
                  keep.stat = c('n'),
                  add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                                   c("N Kids FE", rep('Yes',4)),
                                   c("Region FE", rep('Yes',4)),
                                   c("Year FE", rep('Yes',4)),
                                   c("Cluster SE",rep('Mayor',4)),
                                   c("Cluster N",cluster_n),
                                   c('Mean DV (log)',dv_mean)),
                  omit = 'Constant',
                  se = list(se1r,se2r,se3r,se4r),
                  star.cutoffs = c(0.1,0.05, 0.01, 0.001),
                  star.char = c('+','*','**','***'),
                  no.space = T,
                  digits=2,
                  float = FALSE,
                  omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
                  out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_protective_log_BM.tex')
        
        
        # Magnitudes of Daughter effect on Protective Spending
        
        # Referendum 1974
        # Daughter effect in lowest patriarchy quartile (% increase compared to only sons)
        eff = round(100*(exp(coef(m2)["treat"]+(coef(m2)["treat:ref74_yes_p"]*quantile(m2$model$ref74_yes_p)[1]))-1),2)
        paste0(eff,'%')
        
        # daughter effect in highest patriarchy quartile (% increase compared to only sons)
        eff = round(100*(exp(coef(m2)["treat"]+(coef(m2)["treat:ref74_yes_p"]*quantile(m2$model$ref74_yes_p)[4]))-1),2)
        paste0(eff,'%')
        
        
        # Referendum 1981
        # Daughter effect in lowest patriarchy quartile (% increase compared to only sons)
        eff = round(100*(exp(coef(m4)["treat"]+(coef(m4)["treat:ref81_prolife_yes_p"]*quantile(m4$model$ref81_prolife_yes_p)[1]))-1),2)
        paste0(eff,'%')
        
        # daughter effect in highest patriarchy quartile (% increase compared to only sons)
        eff = round(100*(exp(coef(m4)["treat"]+(coef(m4)["treat:ref81_prolife_yes_p"]*quantile(m4$model$ref81_prolife_yes_p)[4]))-1),2)
        paste0(eff,'%')
      
        
        ## Table 4: Mayor’s Hometown’s Patriarchal Norms Mediate the Daughter Effect on Emancipatory Spending-----------
        
        m1 = lm(I(exp_prowomen_p*100) ~ treat*sin_pob_vote74 +
                  ref74_yes_p +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male[data_male$sin_samepob_imputed==0,])
        
        m2 = lm(I(exp_prowomen_p*100) ~ treat*sin_pob_vote74 +
                  ref74_yes_p +
                  sin_age_imputed +  sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                  average_income_imputed + ineq_imputed +
                  pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                  housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                  street_female_nonreligious_p_imputed  +
                  sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                  emanc_spend_above_median_prior_adms_imputed +
                  coder_human_control_imputed +
                  as.factor(regione) + as.factor(year) + as.factor(num_kids),
                data_male[data_male$sin_samepob_imputed==0,])
        
        m3 = lm(I(exp_prowomen_p*100) ~ treat*sin_pob_vote81 +
                  ref81_prolife_yes_p +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male[data_male$sin_samepob_imputed==0,])
        
        m4 = lm(I(exp_prowomen_p*100) ~ treat*sin_pob_vote81 +
                  ref81_prolife_yes_p +
                  sin_age_imputed +  sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                  average_income_imputed + ineq_imputed +
                  pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                  housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                  street_female_nonreligious_p_imputed  +
                  sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                  emanc_spend_above_median_prior_adms_imputed +
                  coder_human_control_imputed +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male[data_male$sin_samepob_imputed==0,])
        
        se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        
        
        cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                      length(unique(data_male[rownames(m2$model),]$sin_name)),
                      length(unique(data_male[rownames(m3$model),]$sin_name)),
                      length(unique(data_male[rownames(m4$model),]$sin_name)))
        
        dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T))
        dv_mean=round(dv_mean,2)
        
        ### short version
        stargazer(m1,m2,m3,m4,
                  dep.var.caption = '',
                  dep.var.labels = c('Share of Spending on Child \\& Elderly Care'),
                  keep = paste0('^',c('treat',
                                      'treat:sin_pob_vote74', 
                                      'treat:sin_pob_vote81', 
                                      'sin_pob_vote74',
                                      'sin_pob_vote81',
                                      'ref74_yes_p',
                                      'ref81_prolife_yes_p'),'$'),
                  order = paste0('^',c('treat',
                                       'treat:sin_pob_vote74', 
                                       'treat:sin_pob_vote81', 
                                       'sin_pob_vote74',
                                       'sin_pob_vote81',
                                       'ref74_yes_p',
                                       'ref81_prolife_yes_p'),'$'),
                  covariate.labels = c('Has Daughter',
                                       'Daugher*Mayor HT Patriarchy74',
                                       'Daugher*Mayor HT Patriarchy81',
                                       'Mayor Hometown: Patriarchy (74)',
                                       'Mayor Hometown: Patriarchy (81)',
                                       'Patriarchy (74)',
                                       'Patriarchy (81)'),
                  keep.stat = c('n'),
                  add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                                   c("N Kids FE", rep('Yes',4)),
                                   c("Region FE", rep('Yes',4)),
                                   c("Year FE", rep('Yes',4)),
                                   c("Cluster SE",rep('Mayor',4)),
                                   c("Cluster N",cluster_n),
                                   c('Mean DV',dv_mean)),
                  omit = 'Constant',
                  se = list(se1r,se2r,se3r,se4r),
                  star.cutoffs = c(0.1,0.05, 0.01, 0.001),
                  star.char = c('+','*','**','***'),
                  no.space = T,
                  digits=2,
                  float = FALSE,
                  omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
                  out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_emancipatory_full_personal_norms_short.tex')
        
        ### long version
        stargazer(m1,m2,m3,m4,
                  dep.var.caption = '',
                  dep.var.labels = c('Share of Spending on Child \\& Elderly Care'),
                  keep = paste0('^',c('treat',
                                      'sin_pob_vote74',
                                      'sin_pob_vote81',
                                      'treat:sin_pob_vote74', 
                                      'treat:sin_pob_vote81', 
                                      'ref74_yes_p',
                                      'ref81_prolife_yes_p',
                                      "sin_age_imputed",
                                      "sin_edu_imputed",
                                      'sin_inc_imputed',
                                      'sin_civica_imputed',
                                      'average_income_imputed',
                                      'ineq_imputed',
                                      'pop_tot_2001_log_imputed',
                                      'pop_female_2001_p_imputed',
                                      'degree_p_2001_imputed',
                                      'housewives_p_2001_imputed',
                                      'workforce_gender_gap_2001_imputed',
                                      'street_female_nonreligious_p_imputed',  
                                      'sin_female_prior_adm_imputed', 
                                      'council_female_prior_adm_imputed', 
                                      'emanc_spend_above_median_prior_adms_imputed',
                                      'coder_human_control_imputed'),'$'),
                  order = paste0('^',c('treat',
                                       'sin_pob_vote74',
                                       'sin_pob_vote81',
                                       'treat:sin_pob_vote74', 
                                       'treat:sin_pob_vote81', 
                                       'ref74_yes_p',
                                       'ref81_prolife_yes_p',
                                       "sin_age_imputed",
                                       "sin_edu_imputed",
                                       'sin_inc_imputed',
                                       'sin_civica_imputed',
                                       'average_income_imputed',
                                       'ineq_imputed',
                                       'pop_tot_2001_log_imputed',
                                       'pop_female_2001_p_imputed',
                                       'degree_p_2001_imputed',
                                       'housewives_p_2001_imputed',
                                       'workforce_gender_gap_2001_imputed',
                                       'street_female_nonreligious_p_imputed',  
                                       'sin_female_prior_adm_imputed', 
                                       'council_female_prior_adm_imputed', 
                                       'emanc_spend_above_median_prior_adms_imputed',
                                       'coder_human_control_imputed'),'$'),
                  covariate.labels = c('Has Daughter',
                                       'Mayor Hometown: Patriarchy (74)',
                                       'Mayor Hometown: Patriarchy (81)',
                                       'Daugher*Mayor Hometown Patriarchy74',
                                       'Daugher*Mayor Hometown Patriarchy81',
                                       'Patriarchy (74)',
                                       'Patriarchy (81)',
                                       'Mayor: Age',
                                       'Mayor: Education',
                                       'Mayor: Term-Limited',
                                       'Mayor: Civic List',
                                       'City: Mean Income',
                                       'City: Income Inequality',
                                       'City: (2001) (log) Population',
                                       'City: (2001) \\% Female Pop ',
                                       'City: (2001) \\% BA Degrees',
                                       'City Norms: (2001) \\% Homemakers',
                                       'City Norms: (2001) \\% Workforce Gap',
                                       'City Norms: Non-Rel Female Streets',
                                       'Previus Mayor: Woman',
                                       'Previous Mayor: \\% Wom. Council',
                                       'Previous Mayor: DV Above Median',
                                       'Daughter is Human Coded'),
                  keep.stat = c('n'),
                  add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                                   c("N Kids FE", rep('Yes',4)),
                                   c("Region FE", rep('Yes',4)),
                                   c("Year FE", rep('Yes',4)),
                                   c("Cluster SE",rep('Mayor',4)),
                                   c("Cluster N",cluster_n),
                                   c('Mean DV',dv_mean)),
                  omit = 'Constant',
                  se = list(se1r,se2r,se3r,se4r),
                  star.cutoffs = c(0.1,0.05, 0.01, 0.001),
                  star.char = c('+','*','**','***'),
                  no.space = T,
                  digits=2,
                  float = FALSE,
                  omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
                  out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_emancipatory_full_personal_norms.tex')
        
        
        
        ## Table 5: Mayor’s Hometown’s Patriarchal Norms Mediate the Daughter Effect on Protective Spending----------
        
        m1 = lm(spending_violence_women_log ~ treat*sin_pob_vote74 + treat*ref74_yes_p +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male[data_male$sin_samepob_imputed==0,])
        
        m2 = lm(spending_violence_women_log ~ treat*sin_pob_vote74 + treat*ref74_yes_p +
                  sin_age_imputed +  sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                  average_income_imputed + ineq_imputed +
                  pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                  housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                  street_female_nonreligious_p_imputed  +
                  sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                  spending_violence_women_bi_prior_adm_imputed +
                  coder_human_control_imputed +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male[data_male$sin_samepob_imputed==0,])
        
        m3 = lm(spending_violence_women_log ~ treat*sin_pob_vote81 + treat*ref81_prolife_yes_p +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male[data_male$sin_samepob_imputed==0,])
        
        m4 = lm(spending_violence_women_log ~ treat*sin_pob_vote81 + treat*ref81_prolife_yes_p +
                  sin_age_imputed +  sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                  average_income_imputed + ineq_imputed +
                  pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                  housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                  street_female_nonreligious_p_imputed  +
                  sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                  spending_violence_women_bi_prior_adm_imputed +
                  coder_human_control_imputed +
                  as.factor(regione) + as.factor(year)  + as.factor(num_kids),
                data_male[data_male$sin_samepob_imputed==0,])
        
        
        se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
        
        cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                      length(unique(data_male[rownames(m2$model),]$sin_name)),
                      length(unique(data_male[rownames(m3$model),]$sin_name)),
                      length(unique(data_male[rownames(m4$model),]$sin_name)))
        
        dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
                    mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T))
        dv_mean=round(dv_mean,2)
        
        ### short version
        stargazer(m1,m2,m3,m4,
                  dep.var.caption = '',
                  dep.var.labels = c('(Log) Share of Spending on Gender Violence Prevention'),
                  keep = paste0('^',c('treat',
                                      'treat:sin_pob_vote74', 
                                      'treat:sin_pob_vote81', 
                                      'sin_pob_vote74',
                                      'sin_pob_vote81',
                                      'ref74_yes_p',
                                      'ref81_prolife_yes_p'),'$'),
                  order = paste0('^',c('treat',
                                       'treat:sin_pob_vote74', 
                                       'treat:sin_pob_vote81', 
                                       'sin_pob_vote74',
                                       'sin_pob_vote81',
                                       'ref74_yes_p',
                                       'ref81_prolife_yes_p'),'$'),
                  covariate.labels = c('Has Daughter',
                                       'Daugher*Mayor Hometown Patriarchy74',
                                       'Daugher*Mayor Hometown Patriarchy81',
                                       'Mayor Hometown: Patriarchy (74)',
                                       'Mayor Hometown: Patriarchy (81)',
                                       'Patriarchy (74)',
                                       'Patriarchy (81)'),
                  keep.stat = c('n'),
                  add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                                   c("N Kids FE", rep('Yes',4)),
                                   c("Region FE", rep('Yes',4)),
                                   c("Year FE", rep('Yes',4)),
                                   c("Cluster SE",rep('Mayor',4)),
                                   c("Cluster N",cluster_n),
                                   c('Mean DV (log)',dv_mean)),
                  omit = 'Constant',
                  se = list(se1r,se2r,se3r,se4r),
                  star.cutoffs = c(0.1,0.05, 0.01, 0.001),
                  star.char = c('+','*','**','***'),
                  no.space = T,
                  digits=2,
                  float = FALSE,
                  omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
                  out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_protective_log_full_personal_norms_short.tex')
        
        ### long version
        stargazer(m1,m2,m3,m4,
                  dep.var.caption = '',
                  dep.var.labels = c('(Log) Share of Spending on Gender Violence Prevention'),
                  keep = paste0('^',c('treat',
                                      'sin_pob_vote74',
                                      'sin_pob_vote81',
                                      'treat:sin_pob_vote74', 
                                      'treat:sin_pob_vote81', 
                                      'ref74_yes_p',
                                      'ref81_prolife_yes_p',
                                      "sin_age_imputed",
                                      "sin_edu_imputed",
                                      'sin_inc_imputed',
                                      'sin_civica_imputed',
                                      'average_income_imputed',
                                      'ineq_imputed',
                                      'pop_tot_2001_log_imputed',
                                      'pop_female_2001_p_imputed',
                                      'degree_p_2001_imputed',
                                      'housewives_p_2001_imputed',
                                      'workforce_gender_gap_2001_imputed',
                                      'street_female_nonreligious_p_imputed',  
                                      'sin_female_prior_adm_imputed', 
                                      'council_female_prior_adm_imputed', 
                                      'emanc_spend_above_median_prior_adms_imputed',
                                      'coder_human_control_imputed'),'$'),
                  order = paste0('^',c('treat',
                                       'sin_pob_vote74',
                                       'sin_pob_vote81',
                                       'treat:sin_pob_vote74', 
                                       'treat:sin_pob_vote81', 
                                       'ref74_yes_p',
                                       'ref81_prolife_yes_p',
                                       "sin_age_imputed",
                                       "sin_edu_imputed",
                                       'sin_inc_imputed',
                                       'sin_civica_imputed',
                                       'average_income_imputed',
                                       'ineq_imputed',
                                       'pop_tot_2001_log_imputed',
                                       'pop_female_2001_p_imputed',
                                       'degree_p_2001_imputed',
                                       'housewives_p_2001_imputed',
                                       'workforce_gender_gap_2001_imputed',
                                       'street_female_nonreligious_p_imputed',  
                                       'sin_female_prior_adm_imputed', 
                                       'council_female_prior_adm_imputed', 
                                       'emanc_spend_above_median_prior_adms_imputed',
                                       'coder_human_control_imputed'),'$'),
                  covariate.labels = c('Has Daughter',
                                       'Mayor Hometown: Patriarchy (74)',
                                       'Mayor Hometown: Patriarchy (81)',
                                       'Daugher*Mayor Hometown Patriarchy74',
                                       'Daugher*Mayor Hometown Patriarchy81',
                                       'Patriarchy (74)',
                                       'Patriarchy (81)',
                                       'Mayor: Age',
                                       'Mayor: Education',
                                       'Mayor: Term-Limited',
                                       'Mayor: Civic List',
                                       'City: Mean Income',
                                       'City: Income Inequality',
                                       'City: (2001) (log) Population',
                                       'City: (2001) \\% Female Pop ',
                                       'City: (2001) \\% BA Degrees',
                                       'City Norms: (2001) \\% Homemakers',
                                       'City Norms: (2001) \\% Workforce Gap',
                                       'City Norms: Non-Rel Female Streets',
                                       'Previus Mayor: Woman',
                                       'Previous Mayor: \\% Wom. Council',
                                       'Previous Mayor: DV Above Median',
                                       'Daughter is Human Coded'),
                  keep.stat = c('n'),
                  add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                                   c("N Kids FE", rep('Yes',4)),
                                   c("Region FE", rep('Yes',4)),
                                   c("Year FE", rep('Yes',4)),
                                   c("Cluster SE",rep('Mayor',4)),
                                   c("Cluster N",cluster_n),
                                   c('Mean DV (log)',dv_mean)),
                  omit = 'Constant',
                  se = list(se1r,se2r,se3r,se4r),
                  star.cutoffs = c(0.1,0.05, 0.01, 0.001),
                  star.char = c('+','*','**','***'),
                  no.space = T,
                  digits=2,
                  float = FALSE,
                  omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
                  out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_protective_log_full_personal_norms.tex')
        
   # APPENDIX A ------------------------------------------------------------------
        
        ## Figure A1: Municipal-level Distribution of Patriarchy -----------------
        
        var = c('ref74_yes_p','ref81_prolife_yes_p',
                'sin_female','council_female',
                'workforce_gender_gap_2001','housewives_p_2001',
                'protest_women','street_female_p','calls_violence_p')
        
        df <- data %>%
          group_by(mun) %>%
          summarise(across(all_of(var), mean, na.rm = TRUE),
                    cod_istat = first(cod_istat))
        
        df[,2:10] = missMDA::imputePCA(df[,2:10])$completeObs
        
        pca_result <- stats::prcomp(df[,2:10], center = TRUE, scale. = TRUE)
        
        df$principal_component <- -pca_result$x[, 1]
        
        
        ita =  st_read("02_data/Other Data/Italy_shape_file/Italy_FIN.shp")
        
        
        # remove wrong CRS first (file is not truly lon/lat)
        st_crs(ita) <- NA
        st_crs(ita) <- 32632
        
        ita <- st_make_valid(ita)
        
        
        df$merge = ifelse(df$cod_istat %in% ita$PRO_COM,df$cod_istat,df$mun)
        ita$merge = ifelse(ita$PRO_COM %in% df$cod_istat ,ita$PRO_COM,tolower(ita$NOME_COM))
        
        ita = left_join(ita,df)
        
        # Proxy Distribution
        
        p1=ggplot(ita) +
          geom_sf(aes(fill = ref74_yes_p), color = NA) +
          scale_fill_gradient(low = "lightgray", high = "black", 
                              limits = c(0, 1)) +
          theme_classic() +
          labs(fill = "", title = "Vote Against Divorce (1974)") +
          theme(legend.position = 'bottom',
                axis.text.x = element_blank(),  
                axis.ticks.x = element_blank(),
                axis.line.x = element_blank(),  
                axis.title.x = element_blank(),
                axis.text.y = element_blank(),  
                axis.ticks.y = element_blank(),
                axis.line.y = element_blank(),  
                axis.title.y = element_blank())
        
        p2=ggplot(ita) +
          geom_sf(aes(fill = ref81_prolife_yes_p), color = NA) +
          scale_fill_gradient(low = "lightgray", high = "black", 
                              limits = c(0, 1)) +
          theme_classic() +
          labs(fill = "", title = "Vote Against Abortion (1981)") +
          theme(legend.position = 'bottom',
                axis.text.x = element_blank(),  
                axis.ticks.x = element_blank(),
                axis.line.x = element_blank(),  
                axis.title.x = element_blank(),
                axis.text.y = element_blank(),  
                axis.ticks.y = element_blank(),
                axis.line.y = element_blank(),  
                axis.title.y = element_blank())
        
        # PCA Geographical Distribution
        
        p3 = ggplot(ita) +
          geom_sf(aes(fill = principal_component), color = NA) +
          scale_fill_gradient(low = "lightgray", high = "black") +
          theme_classic() +
          labs(fill = "", title = "Patriarchy (Synthetic PCA Indicator)") +
          theme(legend.position = 'bottom',
                axis.text.x = element_blank(),  
                axis.ticks.x = element_blank(),
                axis.line.x = element_blank(),  
                axis.title.x = element_blank(),
                axis.text.y = element_blank(),  
                axis.ticks.y = element_blank(),
                axis.line.y = element_blank(),  
                axis.title.y = element_blank())
        
        cowplot::plot_grid(p1,p2,nrow=1)
        
        ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/maps_final.pdf", 
               width = 30, height = 15,
               units = "cm")
  
      
      ## Table A1: Summary Statistics of Patriarchy Indicators ------
        
        data_prov = data %>% group_by(regione, prov, year) %>%
          summarize(
            calls_violence_p = mean(calls_violence_p,na.rm=T),
            calls_violence_ratio_p = mean(calls_violence_victims_p/(calls_violence_users_p+calls_violence_victims_p),na.rm=T),
            ref74_yes_p_std = mean(ref74_yes_p_std,na.rm=T),
            ref81_prolife_yes_p_std = mean(ref81_prolife_yes_p_std,na.rm=T),
            housewives_p_2001_std = mean(housewives_p_2001_std,na.rm=T),
            workforce_gender_gap_2001_std = mean(workforce_gender_gap_2001_std,na.rm=T),
            pop_tot_2001_log = log(first(pop_prov)),
            sur_urb_log = log(sum(sur_urb,na.rm=T)))
      
      var = c('ref74_yes_p','ref81_prolife_yes_p',
              'sin_female','council_female',
              'workforce_gender_gap_2001','housewives_p_2001',
              'protest_women','street_female_p','calls_violence_p')
      
      res = data.frame(var = var,
                       Variable = c('No Divorce (1974, %)','No Abortion (1981, %)',
                                    'Female Mayors (%)','Municipal Councilwomen (%)',
                                    'Workforce Gap (2001, %)','Homemakers (2001, %)',
                                    'Women Protests','Female Street Names (%)',
                                    'Gender Violence Reporting by Victims (%)'),
                       Min=NA, Max=NA, Mean = NA)
      
      df <- data %>%
        group_by(mun) %>%
        summarise(across(all_of(var), mean, na.rm = TRUE),
                  cod_istat = first(cod_istat))
      
      pca_result <- stats::prcomp(df[complete.cases(df),2:10], center = TRUE, scale. = TRUE)
      
      for(i in 1:nrow(res)){
        res$Min[i] = min(unlist(data[,res$var[i]]),na.rm=T)
        res$Max[i] = max(unlist(data[,res$var[i]]),na.rm=T)
        res$Mean[i] = mean(unlist(data[,res$var[i]]),na.rm=T)
      }
      res[,3:5] <- round(res[,3:5], 3)
      res[grepl("%", res$Variable), 3:5] <- lapply(res[grepl("%", res$Variable), 3:5], function(x) 
        paste0(round(as.numeric(x) * 100, 2), "%"))
      #View(res)
      res$pca_loadings = round(pca_result$rotation[,1],2)
      colnames(res)[6] = 'PCA Loadings'
      
      plots <- list()
      
      for (i in 1:length(var)) {
        
        col_name <- res$var[i]
        
        if(col_name=='protest_women'){
          
          p <- ggplot(df, aes_string(x = col_name)) +
            geom_histogram(binwidth = 0.01, fill = "black", color = "black", alpha = 0.7) +
            labs(title = "", x = "", y = "") +
            theme_classic()
          
          plots[[i]] <- p
          
          print(p)
          ggsave(paste0("../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_patriarchy_",i,".pdf"), 
                 width = 30, height = 10,
                 units = "cm")
        }else{
          p <- ggplot(df, aes_string(x = col_name)) +
            geom_histogram(binwidth = 0.01, fill = "black", color = "black", alpha = 0.7) +
            labs(title = "", x = "", y = "") +
            coord_cartesian(xlim = c(0, 1)) +
            theme_classic()
          
          plots[[i]] <- p
          
          print(p)
          ggsave(paste0("../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_patriarchy_",i,".pdf"), 
                 width = 30, height = 10,
                 units = "cm")
        }
      }
      
      res$Distribution = paste0("\\includegraphics[width=.9\\textwidth]{00_tabfig/clean/histo_patriarchy_",1:length(var),".pdf}")
      
      # Modify in overleaf to get histogram table
      sink(file='../../Apps/Overleaf/Daughters/00_tabfig/clean/patriarchy_heterogeneity.txt')
      print(xtable(res[2:7],
                   caption = 'Patriarchy Indicators',
                   label = 'patriarchy_hetero'),
            include.rownames=F)
      sink()
      
     
      
      ##  Figure A2: Socio-Economic Correlates of Patriarchy ------------
      
      var = c('ref74_yes_p','ref81_prolife_yes_p','degree_p_2001',
              'workforce_p_2001','entreprenuership_p_2001','average_income','ineq')
      
      df <- data %>%
        group_by(mun) %>%
        summarise(across(all_of(var), mean, na.rm = TRUE),
                  prov = first(prov),
                  regione = first(regione),
                  cod_istat = first(cod_istat))
      
      outcomes = c('degree_p_2001','workforce_p_2001',
                   'entreprenuership_p_2001','average_income','ineq') 
      predictors = c('ref74_yes_p','ref81_prolife_yes_p')
      labels_out = c('Degree Holders (%)','Workforce (%)',
                     'Entrepreneurs (%)','Average Income','Inequality')
      labels_pred = c('Vote Against Divorce (1974)',
                      'Vote Against Abortion (1981)')
      
      results <- data.frame(outcome = character(), 
                            predictor = character(), 
                            coef = numeric(), se = numeric())
      
      # Loop through outcomes and predictors, run models and extract coefficients
      for (outcome in outcomes) {
        for (predictor in predictors) {
          f = paste0('scale(',outcome,') ~ ',predictor,' + (1 | regione)')
          model <- lmer(as.formula(f), data = df)
          coef <- summary(model)$coefficients[predictor, "Estimate"]
          se <- summary(model)$coefficients[predictor, "Std. Error"]
          results <- rbind(results, data.frame(outcome = outcome, predictor = predictor, coef = coef, se = se))
        }
      }
      
      colors <- c("Vote Against Divorce (1974)" = "black", 
                  "Vote Against Abortion (1981)" = "gray")
      shapes <- c("Vote Against Divorce (1974)" = 16, 
                  "Vote Against Abortion (1981)" = 15)
      
      results$outcome <- factor(results$outcome, levels = outcomes, labels = labels_out)
      results$predictor <- factor(results$predictor, levels = predictors, labels = labels_pred)
      
      # Plot the results
      ggplot(results, aes(x = coef, y = outcome, color = predictor, shape = predictor)) +
        geom_point(size = 3, position = position_dodge(width = 0.3)) +
        geom_errorbar(aes(xmin = coef - se, xmax = coef + se), width = 0.2, position = position_dodge(width = 0.3)) +
        geom_vline(xintercept = 0, linetype = "dotted") +
        scale_color_manual(values = colors) +
        scale_shape_manual(values = shapes) +
        theme_classic() +
        labs(x='',y='') +
        theme(legend.position = "bottom", legend.title = element_blank())
      
      ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/patriarchy_covariates.pdf", width = 15, height = 15,
             units = "cm")
      
## Figure A3: Emancipatory vs. Protective Spending -----------
      
      p1 = ggplot(data, 
                  aes(x=I(exp_prowomen_p*100), 
                      y=I(spending_violence_women_p*100)) ) +
        scale_x_continuous(labels = function(x) paste0(x, "%")) +
        scale_y_continuous(labels = function(y) paste0(y, "%")) +
        geom_point() +
        geom_smooth() +
        theme_classic() +
        theme(panel.grid.major = element_line(linewidth = 0.75, linetype = 'dashed'),
              panel.grid.minor = element_line(linewidth = 0.5, linetype = 'dashed')) +
        labs(x = "Emancipatory Spending (%)", y = "Protective Spending (%)", title = "") 
      
      
      p2 = ggplot(data, 
                  aes(x=I(exp_prowomen_p*100), 
                      y=spending_violence_women_log)) +
        scale_x_continuous(labels = function(x) paste0(x, "%")) +
        scale_y_continuous() +
        geom_point() +
        geom_smooth() +
        theme_classic() +
        theme(panel.grid.major = element_line(linewidth = 0.75, linetype = 'dashed'),
              panel.grid.minor = element_line(linewidth = 0.5, linetype = 'dashed')) +
        labs(x = "Emancipatory Spending (%)", y = "Protective Spending (log)", title = "") 
      
      cowplot::plot_grid(p1,p2,nrow=1)
      ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/outcomes_scatter.pdf", 
             width = 40, height = 20,
             units = "cm")
      
      ## Check that relationship is indeed zero
      summary(lm(spending_violence_women_log ~ I(exp_prowomen_log*100) , data))
      summary(lm(spending_violence_women_log ~ I(exp_prowomen_log*100) + as.factor(year) + as.factor(regione), data))
      
      nrow(data[!is.na(data$exp_prowomen_p) & !is.na(data$spending_violence_women_p),]) # 79002 
      table(data[!is.na(data$exp_prowomen_p) & !is.na(data$spending_violence_women_p),]$spending_violence_women_p) # (of which 77848 have 0)
      length(unique(data[!is.na(data$exp_prowomen_p) & !is.na(data$spending_violence_women_p),]$mun)) # 7211
      length(unique(data[!is.na(data$exp_prowomen_p) & !is.na(data$spending_violence_women_p),]$year)) # 12
      table(unique(data[!is.na(data$exp_prowomen_p) & !is.na(data$spending_violence_women_p),]$year)) # 12
      
      nrow(data[!is.na(data$exp_prowomen_p) & !is.na(data$spending_violence_women_log),]) # 1153
      length(unique(data[!is.na(data$exp_prowomen_p) & !is.na(data$spending_violence_women_log),]$mun)) # 650
      length(unique(data[!is.na(data$exp_prowomen_p) & !is.na(data$spending_violence_women_log),]$year)) # 12
      
      ## Figure A4: Treatment Balance ---------------------------------------------
      
      variables <- c('sin_age',
                     'sin_samepob',
                     'sin_edu',
                     'sin_inc',
                     'win_margin',
                     'sin_left',
                     'sin_right',
                     'sin_civica',
                     'average_income',
                     'ineq',
                     'pop_tot_2001_log',
                     'pop_female_2001_p',
                     'degree_p_2001',
                     'housewives_p_2001',
                     'workforce_gender_gap_2001',
                     'street_female_nonreligious_p',  
                     'sin_female_prior_adm', 
                     'council_female_prior_adm',
                     'coder_human_control')
      
      mayors = data_male %>% group_by(sin_name) %>% summarize(
        n = n(),
        across(c(variables,'treat','num_kids'),first)
      )
      
      labels = c('Mayor: Age',
                 'Mayor: Hometown',
                 'Mayor: Education',
                 'Mayor: Term-Limited',
                 'Mayor: Winning Margin',
                 'Mayor: Left Party',
                 'Mayor: Right Party',
                 'Mayor: Civic List',
                 'City: Mean Income',
                 'City: Income Inequality',
                 'City: (2001) (log) Population',
                 'City: (2001) % Female Pop ',
                 'City: (2001) % BA Degrees',
                 'City Norms: (2001) % Homemakers',
                 'City Norms: (2001) % Workforce Gap',
                 'City Norms: Non-Rel Female Streets',  
                 'Previus Mayor: Woman', 
                 'Previous Mayor: % Wom. Council',
                 'Daughter is Human Coded')
      data_stand = mayors
      data_stand[variables] <- scale(data_stand[variables])
      
      get_balance_stats <- function(df, variable, group_var) {
        t_group <- df %>% filter(!!sym(group_var) == 1)
        c_group <- df %>% filter(!!sym(group_var) == 0)
        
        t_mean <- mean(t_group[[variable]], na.rm = TRUE)
        c_mean <- mean(c_group[[variable]], na.rm = TRUE)
        t_sd <- sd(t_group[[variable]], na.rm = TRUE)
        c_sd <- sd(c_group[[variable]], na.rm = TRUE)
        n_t <- sum(!is.na(t_group[[variable]]))
        n_c <- sum(!is.na(c_group[[variable]]))
        
        mean_diff <- t_mean - c_mean
        moe <- 1.96 * sqrt((t_sd^2 / n_t) + (c_sd^2 / n_c))
        
        return(c(mean_diff = mean_diff, moe = moe))
      }
      
      balance_stats <- purrr::map_dfr(rlang::set_names(variables),
                                      ~get_balance_stats(data_stand, 
                                                         .x, "treat"), .id = "variable")
      balance_stats$type = 'Unconditional'
      # conditional on number of kids
      for(i in 1:length(variables)){
        f = paste0('scale(',variables[i],')~treat+as.factor(num_kids)')
        m = lm(as.formula(f),data_stand)
        balance_stats[nrow(balance_stats)+1,] = list(
          variables[i],summary(m)$coefficients[2,1],
          summary(m)$coefficients[2,2]*1.96,
          'Conditional \n on Num Kids'
        )
        
      }
      
      balance_stats$variable = as.factor(balance_stats$variable)
      balance_stats$type = as.factor(balance_stats$type)
      
      balance_stats$var_names <- rep(labels,2)
      balance_stats$var_names = factor(balance_stats$var_names,
                                       levels=labels)
      
      ggplot(balance_stats, 
             aes(y = var_names, 
                 x = mean_diff, 
                 group = type,
                 color=type)) +
        geom_point(size = 3, 
                   position = position_dodge(width = 0.5)) +
        geom_errorbar(aes(xmin = mean_diff - moe, 
                          xmax = mean_diff + moe), 
                      width = 0,
                      position = position_dodge(width = 0.5)) +
        geom_vline(xintercept = 0, linetype = "dashed") +
        labs(x='Difference in Means \n (At Least 1 Daughter vs. Only Sons)',
             y='') +
        scale_y_discrete(limits=rev) +
        theme_classic()+
        scale_color_discrete(labels = function(x) stringr::str_wrap(x, width = 15)) +  # Wrap legend labels at width 10
        theme(legend.position = 'bottom',
              plot.margin = margin(r = 4, unit = "lines"),
              legend.title = element_blank(),
              text = element_text(size = 12),
              axis.text = element_text(size = 12),
              legend.text = element_text(size= 12),
              axis.ticks.x = element_blank(),
              axis.ticks.y = element_blank()) 
      
      ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/balance_plot_treat.pdf", width = 30, height = 30,
             units = "cm")
    
   ## Table A2: Summary Statistics ----------------------------

      summary_data <- as.data.frame(data[,c('mayor_has_kids',
                                            'num_kids',
                                            'num_daughters',
                                            'treat',
                                            'coder_human_control',
                                            'exp_soc_infants_p',
                                            'exp_soc_elder_p',
                                            'exp_prowomen_p',
                                            'spending_violence_women_p',
                                            'spending_violence_women_log',
                                            'ref74_yes_p',
                                            'ref81_prolife_yes_p',
                                            'sin_age',
                                            'sin_samepob',
                                            'sin_edu',
                                            'sin_inc',
                                            'sin_civica',
                                            'average_income',
                                            'ineq',
                                            'pop_tot_2001',
                                            'pop_female_2001_p',
                                            'degree_p_2001',
                                            'housewives_p_2001',
                                            'workforce_gender_gap_2001',
                                            'street_female_nonreligious_p',  
                                            'sin_female_prior_adm', 
                                            'council_female_prior_adm')])
      
      stargazer(summary_data, 
                digits = 2,
                type='latex',
                title = 'Summary Statistics',
                omit.summary.stat = c('p25','p75','median'),
                covariate.labels = c('Mayor: Has Kids',
                                     'Mayor: Num of Kids',
                                     'Mayor: Num of Daughters',
                                     '\\textbf{Treatment}: Mayor with at least one Daughter',
                                     'Daughter is Human Coded',
                                     '\\% of Spend Child Care',
                                     '\\% of Spend Elderly Care',
                                     '\\% of Spend Child \\& Elderly Care',
                                     '\\% of Spend GBV Prevention',
                                     '\\% of Spend GBV Prevention (log)',
                                     'Patriarchy: Vote Against Divorce (1974)',
                                     'Patriarchy: Vote Against Abortion (1981)',
                                     'Mayor: Age',
                                     'Mayor: Hometown',
                                     'Mayor: Education',
                                     'Mayor: Term-Limited',
                                     'Mayor: Civic List',
                                     'City: Mean Income',
                                     'City: Income Inequality',
                                     'City: (2001) Population',
                                     'City: (2001) \\% Female Pop ',
                                     'City: (2001) \\% BA Degrees',
                                     'City Norms: (2001) \\% Homemakers',
                                     'City Norms: (2001) \\% Workforce Gap',
                                     'City Norms: Non-Rel Female Streets',
                                     'Previus Term: Woman',
                                     'Previous Term: \\% Wom. Council'),
                column.sep.width="1pt",
                label = 'summary_stats',
                out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/summary_stats.tex')
      
      ## Table A3: Effect of Having a Daughter on Pro-Women Spending-------------------------------------------------
      
      
      m1 = lm(I(100*exp_soc_infants_p) ~ treat ,
              data_male)
      
      m2 = lm(I(100*exp_soc_infants_p) ~ treat + 
                as.factor(regione) + as.factor(year) + as.factor(num_kids),
              data_male)
      
      m3 = lm(I(100*exp_soc_infants_p) ~ treat + 
                sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                average_income_imputed + ineq_imputed +
                pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                street_female_nonreligious_p_imputed  +
                sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                coder_human_control +
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      m4 = lm(I(100*exp_soc_elder_p) ~ treat ,
              data_male)
      
      m5 = lm(I(100*exp_soc_elder_p) ~ treat + 
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      m6 = lm(I(100*exp_soc_elder_p) ~ treat + 
                sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                average_income_imputed + ineq_imputed +
                pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                street_female_nonreligious_p_imputed  +
                sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                coder_human_control +
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      m7 = lm(I(100*exp_prowomen_p) ~ treat ,
              data_male)
      
      m8 = lm(I(100*exp_prowomen_p) ~ treat + 
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      m9 = lm(I(100*exp_prowomen_p) ~ treat + 
                sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                average_income_imputed + ineq_imputed +
                pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                street_female_nonreligious_p_imputed  +
                sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                emanc_spend_above_median_prior_adms_imputed + 
                coder_human_control +
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      m10 = lm(spending_violence_women_log ~ treat ,
               data_male)
      
      m11 = lm(spending_violence_women_log ~ treat + 
                 as.factor(regione) + as.factor(year)  + as.factor(num_kids),
               data_male)
      
      m12 = lm(spending_violence_women_log ~ treat + 
                 sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                 average_income_imputed + ineq_imputed +
                 pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                 housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                 street_female_nonreligious_p_imputed  +
                 sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                 spending_violence_women_bi_prior_adm_imputed + 
                 coder_human_control +
                 as.factor(regione) + as.factor(year)  + as.factor(num_kids),
               data_male)
      
      se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se5r <- coeftest(m5, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se6r <- coeftest(m6, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se7r <- coeftest(m7, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se8r <- coeftest(m8, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se9r <- coeftest(m9, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se10r <- coeftest(m10, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se11r <- coeftest(m11, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se12r <- coeftest(m12, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      
      cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                    length(unique(data_male[rownames(m2$model),]$sin_name)),
                    length(unique(data_male[rownames(m3$model),]$sin_name)),
                    length(unique(data_male[rownames(m4$model),]$sin_name)),
                    length(unique(data_male[rownames(m5$model),]$sin_name)),
                    length(unique(data_male[rownames(m6$model),]$sin_name)),
                    length(unique(data_male[rownames(m7$model),]$sin_name)),
                    length(unique(data_male[rownames(m8$model),]$sin_name)),
                    length(unique(data_male[rownames(m9$model),]$sin_name)),
                    length(unique(data_male[rownames(m10$model),]$sin_name)),
                    length(unique(data_male[rownames(m11$model),]$sin_name)),
                    length(unique(data_male[rownames(m12$model),]$sin_name)))
      
      dv_mean = c(mean(data_male[rownames(m1$model),]$exp_soc_infants_p*100,na.rm=T),
                  mean(data_male[rownames(m2$model),]$exp_soc_infants_p*100,na.rm=T),
                  mean(data_male[rownames(m3$model),]$exp_soc_infants_p*100,na.rm=T),
                  mean(data_male[rownames(m4$model),]$exp_soc_elder_p*100,na.rm=T),
                  mean(data_male[rownames(m5$model),]$exp_soc_elder_p*100,na.rm=T),
                  mean(data_male[rownames(m6$model),]$exp_soc_elder_p*100,na.rm=T),
                  mean(data_male[rownames(m7$model),]$exp_prowomen_p*100,na.rm=T),
                  mean(data_male[rownames(m8$model),]$exp_prowomen_p*100,na.rm=T),
                  mean(data_male[rownames(m9$model),]$exp_prowomen_p*100,na.rm=T),
                  mean(data_male[rownames(m10$model),]$spending_violence_women_log,na.rm=T),
                  mean(data_male[rownames(m11$model),]$spending_violence_women_log,na.rm=T),
                  mean(data_male[rownames(m12$model),]$spending_violence_women_log,na.rm=T))
      dv_mean = round(dv_mean,2)
      
      
      # Table with full controls
      
      stargazer(m1,m2,m3,m4,m5,m6,m7,m8,m9,m10,m11,m12,
                dep.var.caption = 'Share of Municipal Spending on:',
                dep.var.labels = c('Child Care','Elderly Care',
                                   'Combined','(log) GBV Prevention'),
                keep = c('treat',
                         "sin_age_imputed",
                         "sin_samepob_imputed",
                         "sin_edu_imputed",
                         'sin_inc_imputed',
                         'sin_civica_imputed',
                         'average_income_imputed',
                         'ineq_imputed',
                         'pop_tot_2001_log_imputed',
                         'pop_female_2001_p_imputed',
                         'degree_p_2001_imputed',
                         'housewives_p_2001_imputed',
                         'workforce_gender_gap_2001_imputed',
                         'street_female_nonreligious_p_imputed',  
                         'sin_female_prior_adm_imputed', 
                         'council_female_prior_adm_imputed', 
                         'emanc_spend_above_median_prior_adms_imputed', 
                         'spending_violence_women_bi_prior_adm_imputed',
                         'coder_human_control'),
                order = c('treat',
                          "sin_age_imputed",
                          "sin_samepob_imputed",
                          "sin_edu_imputed",
                          'sin_inc_imputed',
                          'sin_civica_imputed',
                          'average_income_imputed',
                          'ineq_imputed',
                          'pop_tot_2001_log_imputed',
                          'pop_female_2001_p_imputed',
                          'degree_p_2001_imputed',
                          'housewives_p_2001_imputed',
                          'workforce_gender_gap_2001_imputed',
                          'street_female_nonreligious_p_imputed',  
                          'sin_female_prior_adm_imputed', 
                          'council_female_prior_adm_imputed', 
                          'emanc_spend_above_median_prior_adms_imputed', 
                          'spending_violence_women_bi_prior_adm_imputed',
                          'coder_human_control'),
                covariate.labels = c('Has Daughter',
                                     'Mayor: Age',
                                     'Mayor: Hometown',
                                     'Mayor: Education',
                                     'Mayor: Term-Limited',
                                     'Mayor: Civic List',
                                     'City: Mean Income',
                                     'City: Income Inequality',
                                     'City: (2001) (log) Population',
                                     'City: (2001) \\% Female Pop ',
                                     'City: (2001) \\% BA Degrees',
                                     'City Norms: (2001) \\% Homemakers',
                                     'City Norms: (2001) \\% Workforce Gap',
                                     'City Norms: Non-Rel Female Streets',  
                                     'Previus Term: Woman', 
                                     'Previous Term: \\% Wom. Council', 
                                     'Previous Term: DV Above Median',
                                     'Previous Term: Mean DV (Binary)',
                                     'Daughter is Human Coded'),
                keep.stat = c('n'),
                add.lines = list(
                  #c("Observations",nrow(m1$model),nrow(m2$model),nrow(m3$model),nrow(m4$model),nrow(m5$model),nrow(m6$model)),
                  c("Controls",rep(c('No','No','Yes'),4)),
                  c("Region and Year FE",rep(c('No','Yes','Yes'),4)),
                  c("Cluster SE",rep('Mayor',12)),
                  c("Cluster N",cluster_n),
                  c('DV Mean',dv_mean)),
                omit = 'Constant',
                se = list(se1r,se2r,se3r,se4r,se5r,se6r,se7r,se8r,se9r,se10r,se11r,se12r),
                star.cutoffs = c(0.1,0.05, 0.01, 0.001),
                star.char = c('+','*','**','***'),
                no.space = T,
                digits=2,
                float = FALSE,
                omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
                out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_main_full.tex'
      )
      
  ## Table A4: Patriarchal Norms Mediate the Daughter Effect on Emancipatory Spending -----
      
      # see code above for table 2
      
  ## Table A5: Patriarchal Norms Mediate the Daughter Effect on Protective Spending -----
      
      # see code above for table 3
      
   ## Figure A5: Predicted values across levels of Patriarchy --------------------
      
      data_male$regione_factor = as.factor(data_male$regione)
      data_male$year_factor = as.factor(data_male$year)
      data_male$num_kids_factor = as.factor(data_male$num_kids)
      
      # Emancipatory Spending
      
      m2 = lm_robust(I(exp_prowomen_p*100) ~ ref74_yes_p*treat_name + regione_factor + year_factor  + num_kids_factor +
                       sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                       average_income_imputed + ineq_imputed +
                       pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                       housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                       street_female_nonreligious_p_imputed  +
                       sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                       emanc_spend_above_median_prior_adms_imputed +
                       coder_human_control,
                     se_type = "stata",
                     clusters = sin_name,
                     data = data_male)
      
      p1 = plot_model(m2,'int')+
        labs(x = 'Patriarchy: Vote Against Divorce 1974 (%)',
             y = '',
             title='') +
        geom_hline(aes(yintercept = 0), linetype = "dashed") +
        scale_y_continuous(limits = c(-2,8),
                           breaks = round(seq(from = -2, to = 8, by = 2), 3)) +
        scale_x_continuous(limits = c(0,1),
                           breaks = round(seq(from = 0, to = 1, by = 0.25), 3)) +
        theme_classic() +
        theme(legend.position = 'none',
              legend.title = element_blank(),
              text = element_text(size = 12),
              plot.margin = unit(c( 0.1, 0.1, 0.5, 0.1 ), "cm"))
      
      m4 = lm_robust(I(exp_prowomen_p*100) ~ ref81_prolife_yes_p*treat_name + regione_factor + year_factor  + num_kids_factor  +
                       sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                       average_income_imputed + ineq_imputed +
                       pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                       housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                       street_female_nonreligious_p_imputed  +
                       sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                       emanc_spend_above_median_prior_adms_imputed +
                       coder_human_control,
                     se_type = "stata",
                     clusters = sin_name,
                     data = data_male)
      
      p2 = plot_model(m4,'int')+
        labs(x = 'Patriarchy: Vote Against Abortion 1981 (%)',
             y = '',
             title='') +
        geom_hline(aes(yintercept = 0), linetype = "dashed") +
        scale_y_continuous(limits = c(-2,8),
                           breaks = round(seq(from = -2, to = 8, by = 2), 3)) +
        scale_x_continuous(limits = c(0,1),
                           breaks = round(seq(from = 0, to = 1, by = 0.25), 3)) +
        theme_classic() +
        theme(legend.position = 'none',
              legend.title = element_blank(),
              text = element_text(size = 12),
              plot.margin = unit(c( 0.1, 0.1, 0.5, 0.1 ), "cm"))
      
      
      
      # Protective Spending
      
      m2 = lm_robust(spending_violence_women_log ~ ref74_yes_p*treat_name + regione_factor + year_factor  + num_kids_factor +
                       sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                       average_income_imputed + ineq_imputed +
                       pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                       housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                       street_female_nonreligious_p_imputed  +
                       sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                       spending_violence_women_bi_prior_adm_imputed +
                       coder_human_control,
                     se_type = "stata",
                     clusters = sin_name,
                     data = data_male)
      
      p3 = plot_model(m2,'int')+
        labs(x = 'Patriarchy: Vote Against Divorce 1974 (%)',
             y = '',
             title='') +
        geom_hline(aes(yintercept = 0), linetype = "dashed") +
        scale_y_continuous(limits = c(-10,2),
                           breaks = round(seq(from = -10, to = 2, by = 2), 3)) +
        scale_x_continuous(limits = c(0,1),
                           breaks = round(seq(from = 0, to = 1, by = 0.25), 3)) +
        theme_classic() +
        theme(legend.position = 'none',
              legend.title = element_blank(),
              text = element_text(size = 12),
              plot.margin = unit(c( 0.1, 0.1, 0.5, 0.1 ), "cm"))
      
      m4 = lm_robust(spending_violence_women_log ~ ref81_prolife_yes_p*treat_name + regione_factor + year_factor  + num_kids_factor +
                       sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
                       average_income_imputed + ineq_imputed +
                       pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
                       housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
                       street_female_nonreligious_p_imputed  +
                       sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
                       spending_violence_women_bi_prior_adm_imputed +
                       coder_human_control,
                     se_type = "stata",
                     clusters = sin_name,
                     data = data_male)
      
      p4 = plot_model(m4,'int')+
        labs(fill = "",
             x = 'Patriarchy: Vote Against Abortion 1981 (%)',
             y = '',
             title='') +
        geom_hline(aes(yintercept = 0), linetype = "dashed") +
        scale_y_continuous(limits = c(-10,2),
                           breaks = round(seq(from = -10, to = 2, by = 2), 3)) +
        scale_x_continuous(limits = c(0,1),
                           breaks = round(seq(from = 0, to = 1, by = 0.25), 3)) +
        theme_classic() +
        theme(legend.position = 'none',
              legend.title = element_blank(),
              text = element_text(size = 12),
              plot.margin = unit(c( 0.1, 0.1, 0.5, 0.1 ), "cm"))
      
      
      # Combine Graphs
      
      title_row1 <- ggdraw() + draw_label("Share of Spending on Child & Elderly Care", 
                                          x = 0.5, hjust = 0.5) +
        theme(plot.margin = unit(c( 0.3, 0.1, 0.1, 0.1 ), "cm"))
      title_row2 <- ggdraw() + draw_label("(log) Share of Spending on Gender Violence Prevention", 
                                          x = 0.5, hjust = 0.5) +
        theme(plot.margin = unit(c( 0.3, 0.1, 0.1, 0.1 ), "cm"))
      
      legend_grid <- get_legend(
        p1 + guides(color = guide_legend(nrow = 1)) +
          theme(legend.position = "bottom",
                text = element_text(size = 12),))
      
      predicted_patriarchy <- cowplot::plot_grid(
        title_row1, 
        plot_grid(p1, p2, ncol = 2),
        title_row2, 
        plot_grid(p3, p4, ncol = 2),
        legend_grid,
        ncol = 1, 
        rel_heights = c(0.1, 1, 0.1, 1, 0.1)
      )
      
      predicted_patriarchy
      
      ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_patriarchy_predicted.pdf",
             width = 40, height = 25,
             units = "cm")
      
## Table A6: The Effect of Having a Daughter on Spending (Placebo Outcomes) ------------
      data_male$exp_pol_p = ifelse(data_male$exp_tot==0,0,data_male$exp_pol/data_male$exp_tot)
      data_male$exp_terr_p = ifelse(data_male$exp_tot==0,0,data_male$exp_terr/data_male$exp_tot)
      data_male$exp_edu_p = ifelse(data_male$exp_tot==0,0,data_male$exp_edu/data_male$exp_tot)
      data_male$exp_sport_p = ifelse(data_male$exp_tot==0,0,data_male$exp_sport/data_male$exp_tot)
      
       m1 = lm(I(100*exp_pol_p) ~ treat*ref74_yes_p + 
                sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
                pop_tot_2001_log  + 
                pop_female_2001_p + average_income + ineq + degree_p_2001 +
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      m2 = lm(I(100*exp_terr_p) ~ treat*ref74_yes_p + 
                sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
                pop_tot_2001_log  + 
                pop_female_2001_p + average_income + ineq + degree_p_2001 +
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      m3 = lm(I(100*exp_edu_p) ~ treat*ref74_yes_p + 
                sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
                pop_tot_2001_log  + 
                pop_female_2001_p + average_income + ineq + degree_p_2001 +
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      m4 = lm(I(100*exp_sport_p) ~ treat*ref74_yes_p + 
                sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
                pop_tot_2001_log  + 
                pop_female_2001_p + average_income + ineq + degree_p_2001 +
                as.factor(regione) + as.factor(year)  + as.factor(num_kids),
              data_male)
      
      se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
      
      cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                    length(unique(data_male[rownames(m2$model),]$sin_name)),
                    length(unique(data_male[rownames(m3$model),]$sin_name)),
                    length(unique(data_male[rownames(m4$model),]$sin_name)))
      
      dv_mean = c(mean(data_male[rownames(m1$model),]$exp_pol_p*100,na.rm=T),
                  mean(data_male[rownames(m2$model),]$exp_terr_p*100,na.rm=T),
                  mean(data_male[rownames(m3$model),]$exp_edu_p*100,na.rm=T),
                  mean(data_male[rownames(m4$model),]$exp_sport_p*100,na.rm=T))
      dv_mean = round(dv_mean,2)
      
      stargazer(m1,m2,m3,m4,
                title = 'The Effect of Having a Daughter on Spending (Placebo Outcomes)',
                dep.var.caption = 'Municipal Spending on:',
                dep.var.labels = c('Police',
                                   'Local Dev.',
                                   'Education',
                                   'Sports'),
                keep = c('treat',
                         'ref74_yes_p',
                         'treat:ref74_yes_p'),
                covariate.labels = c('Has Daughter',
                                     'Vote Share No Divorce (1974)',
                                     'Daughter*Divorce'),
                keep.stat = c('n'),
                add.lines = list(c("Controls",'Yes','Yes','Yes','Yes'),
                                 c("Region, Year, Kids Num FE", rep('Yes',4)),
                                 c("Cluster SE",rep('Mayor',4)),
                                 c("Cluster N",cluster_n),
                                 c('DV Mean',dv_mean)),
                omit = 'Constant',
                se = list(se1r,se2r,se3r,se4r),
                star.cutoffs = c(0.1,0.05, 0.01, 0.001),
                star.char = c('+','*','**','***'),
                no.space = T,
                digits=2,
                #           omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
                label = 'daughters_effects_placebos',
                out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/het_effects_placebos.tex')
      
   ## Table A7: Mayor’s Hometown’s Patriarchal Norms Mediate the Daughter Effect on Emancipatory Spending -----   
    
      # See code after table 4
      
   ## Table A8: Mayor’s Hometown’s Patriarchal Norms Mediate the Daughter Effect on Protective Spending -----   
      
      # See code after table 5
      

   ## Table A9: Patriarchal Norms Mediate the Daughter Effect on Emancipatory Spending regardless of Electoral Constraints-----------------------------
   
   m1 = lm(I(exp_prowomen_p*100) ~ treat*ref74_yes_p*sin_1term +
             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
           data_male)
   
   m2 = lm(I(exp_prowomen_p*100) ~ treat*ref74_yes_p*sin_1term +
             sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_1term + sin_civica_imputed +
             average_income_imputed + ineq_imputed +
             pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
             housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
             street_female_nonreligious_p_imputed  +
             sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
             emanc_spend_above_median_prior_adms_imputed +
             coder_human_control_imputed +
             as.factor(regione) + as.factor(year) + as.factor(num_kids),
           data_male)
   
   m3 = lm(I(exp_prowomen_p*100) ~ treat*ref81_prolife_yes_p*sin_1term  +
             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
           data_male)
   
   m4 = lm(I(exp_prowomen_p*100) ~ treat*ref81_prolife_yes_p*sin_1term +
             sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_1term + sin_civica_imputed +
             average_income_imputed + ineq_imputed +
             pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
             housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
             street_female_nonreligious_p_imputed  +
             sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
             emanc_spend_above_median_prior_adms_imputed +
             coder_human_control_imputed +
             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
           data_male)
   
   se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
   se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
   se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
   se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
   
   
   cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                 length(unique(data_male[rownames(m2$model),]$sin_name)),
                 length(unique(data_male[rownames(m3$model),]$sin_name)),
                 length(unique(data_male[rownames(m4$model),]$sin_name)))
   
   dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
               mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
               mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
               mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T))
   dv_mean=round(dv_mean,2)
   
   stargazer(m1,m2,m3,m4,
             dep.var.caption = '',
             dep.var.labels = c('Share of Spending on Child \\& Elderly Care'),
             keep = paste0('^',c('treat',
                                 'ref74_yes_p',
                                 'ref81_prolife_yes_p',
                                 'sin_1term', 
                                 'treat:sin_1term', 
                                 'ref74_yes_p:sin_1term', 
                                 'ref81_prolife_yes_p:sin_1term', 
                                 'treat:ref74_yes_p', 
                                 'treat:ref81_prolife_yes_p',
                                 'treat:ref74_yes_p:sin_1term', 
                                 'treat:ref81_prolife_yes_p:sin_1term', 
                                 "sin_age_imputed",
                                 "sin_samepob_imputed",
                                 "sin_edu_imputed",
                                 'sin_1term',
                                 'sin_civica_imputed',
                                 'average_income_imputed',
                                 'ineq_imputed',
                                 'pop_tot_2001_log_imputed',
                                 'pop_female_2001_p_imputed',
                                 'degree_p_2001_imputed',
                                 'housewives_p_2001_imputed',
                                 'workforce_gender_gap_2001_imputed',
                                 'street_female_nonreligious_p_imputed',  
                                 'sin_female_prior_adm_imputed', 
                                 'council_female_prior_adm_imputed', 
                                 'emanc_spend_above_median_prior_adms_imputed',
                                 'coder_human_control_imputed'),'$'),
             order = paste0('^',c('treat',
                                  'ref74_yes_p',
                                  'ref81_prolife_yes_p',
                                  'sin_1term', 
                                  'treat:sin_1term', 
                                  'ref74_yes_p:sin_1term', 
                                  'ref81_prolife_yes_p:sin_1term', 
                                  'treat:ref74_yes_p', 
                                  'treat:ref81_prolife_yes_p',
                                  'treat:ref74_yes_p:sin_1term', 
                                  'treat:ref81_prolife_yes_p:sin_1term', 
                                  "sin_age_imputed",
                                  "sin_samepob_imputed",
                                  "sin_edu_imputed",
                                  'sin_1term',
                                  'sin_civica_imputed',
                                  'average_income_imputed',
                                  'ineq_imputed',
                                  'pop_tot_2001_log_imputed',
                                  'pop_female_2001_p_imputed',
                                  'degree_p_2001_imputed',
                                  'housewives_p_2001_imputed',
                                  'workforce_gender_gap_2001_imputed',
                                  'street_female_nonreligious_p_imputed',  
                                  'sin_female_prior_adm_imputed', 
                                  'council_female_prior_adm_imputed', 
                                  'emanc_spend_above_median_prior_adms_imputed',
                                  'coder_human_control_imputed'),'$'),
             covariate.labels = c('Has Daughter',
                                  'Patriarchy: Vote Against Divorce (74)',
                                  'Patriarchy: Vote Against Abortion (81)',
                                  'Mayor: Not-Term-Limited',
                                  'Daughter*Not-Term-Limited',
                                  'Patriarchy74*Not-Term-Limited',
                                  'Patriarchy81*Not-Term-Limited',
                                  'Daughter*Patriarchy74',
                                  'Daughter*Patriarchy81',
                                  'Daughter*Patriarchy74*Not-Term-Limited',
                                  'Daughter*Patriarchy81*Not-Term-Limited',
                                  'Mayor: Age',
                                  'Mayor: Hometown',
                                  'Mayor: Education',
                                  'Mayor: Civic List',
                                  'City: Mean Income',
                                  'City: Income Inequality',
                                  'City: (2001) (log) Population',
                                  'City: (2001) \\% Female Pop ',
                                  'City: (2001) \\% BA Degrees',
                                  'City Norms: (2001) \\% Homemakers',
                                  'City Norms: (2001) \\% Workforce Gap',
                                  'City Norms: Non-Rel Female Streets',
                                  'Previus Mayor: Woman',
                                  'Previous Mayor: \\% Wom. Council',
                                  'Previous Mayor: Mean DV (Binary)',
                                  'Daughter is Human Coded'),
             keep.stat = c('n'),
             add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                              c("N Kids FE", rep('Yes',4)),
                              c("Region FE", rep('Yes',4)),
                              c("Year FE", rep('Yes',4)),
                              c("Cluster SE",rep('Mayor',4)),
                              c("Cluster N",cluster_n),
                              c('Mean DV',dv_mean)),
             omit = 'Constant',
             se = list(se1r,se2r,se3r,se4r),
             star.cutoffs = c(0.1,0.05, 0.01, 0.001),
             star.char = c('+','*','**','***'),
             no.space = T,
             digits=2,
             float = FALSE,
             omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
             out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_emancipatory_full_BM_terms.tex')
   
   ## Table A10: Patriarchal Norms Mediate the Daughter Effect on Protective Spending regardless of Electoral Constraints------------------------------------
   
   m1 = lm(spending_violence_women_log ~ treat*ref74_yes_p*sin_1term +
             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
           data_male)
   
   m2 = lm(spending_violence_women_log ~ treat*ref74_yes_p*sin_1term +
             sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_1term + sin_civica_imputed +
             average_income_imputed + ineq_imputed +
             pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
             housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
             street_female_nonreligious_p_imputed  +
             sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
             spending_violence_women_bi_prior_adm_imputed +
             coder_human_control_imputed +
             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
           data_male)
   
   m3 = lm(spending_violence_women_log ~ treat*ref81_prolife_yes_p*sin_1term +
             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
           data_male)
   
   m4 = lm(spending_violence_women_log ~ treat*ref81_prolife_yes_p*sin_1term +
             sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_1term + sin_civica_imputed +
             average_income_imputed + ineq_imputed +
             pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
             housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
             street_female_nonreligious_p_imputed  +
             sin_female_prior_adm_imputed + council_female_prior_adm_imputed + 
             spending_violence_women_bi_prior_adm_imputed +
             coder_human_control_imputed +
             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
           data_male)
   
   
   se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
   se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
   se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
   se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
   
   cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                 length(unique(data_male[rownames(m2$model),]$sin_name)),
                 length(unique(data_male[rownames(m3$model),]$sin_name)),
                 length(unique(data_male[rownames(m4$model),]$sin_name)))
   
   dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
               mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
               mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
               mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T))
   dv_mean=round(dv_mean,2)
   
   stargazer(m1,m2,m3,m4,
             dep.var.caption = '',
             dep.var.labels = c('(Log) Share of Spending on Gender Violence Prevention'),
             keep = paste0('^',c('treat',
                                 'ref74_yes_p',
                                 'ref81_prolife_yes_p',
                                 'sin_1term', 
                                 'treat:sin_1term', 
                                 'ref74_yes_p:sin_1term', 
                                 'ref81_prolife_yes_p:sin_1term', 
                                 'treat:ref74_yes_p', 
                                 'treat:ref81_prolife_yes_p',
                                 'treat:ref74_yes_p:sin_1term', 
                                 'treat:ref81_prolife_yes_p:sin_1term', 
                                 "sin_age_imputed",
                                 "sin_samepob_imputed",
                                 "sin_edu_imputed",
                                 'sin_1term',
                                 'sin_civica_imputed',
                                 'average_income_imputed',
                                 'ineq_imputed',
                                 'pop_tot_2001_log_imputed',
                                 'pop_female_2001_p_imputed',
                                 'degree_p_2001_imputed',
                                 'housewives_p_2001_imputed',
                                 'workforce_gender_gap_2001_imputed',
                                 'street_female_nonreligious_p_imputed',  
                                 'sin_female_prior_adm_imputed', 
                                 'council_female_prior_adm_imputed', 
                                 'emanc_spend_above_median_prior_adms_imputed',
                                 'coder_human_control_imputed'),'$'),
             order = paste0('^',c('treat',
                                  'ref74_yes_p',
                                  'ref81_prolife_yes_p',
                                  'sin_1term', 
                                  'treat:sin_1term', 
                                  'ref74_yes_p:sin_1term', 
                                  'ref81_prolife_yes_p:sin_1term', 
                                  'treat:ref74_yes_p', 
                                  'treat:ref81_prolife_yes_p',
                                  'treat:ref74_yes_p:sin_1term', 
                                  'treat:ref81_prolife_yes_p:sin_1term', 
                                  "sin_age_imputed",
                                  "sin_samepob_imputed",
                                  "sin_edu_imputed",
                                  'sin_1term',
                                  'sin_civica_imputed',
                                  'average_income_imputed',
                                  'ineq_imputed',
                                  'pop_tot_2001_log_imputed',
                                  'pop_female_2001_p_imputed',
                                  'degree_p_2001_imputed',
                                  'housewives_p_2001_imputed',
                                  'workforce_gender_gap_2001_imputed',
                                  'street_female_nonreligious_p_imputed',  
                                  'sin_female_prior_adm_imputed', 
                                  'council_female_prior_adm_imputed', 
                                  'emanc_spend_above_median_prior_adms_imputed',
                                  'coder_human_control_imputed'),'$'),
             covariate.labels = c('Has Daughter',
                                  'Patriarchy: Vote Against Divorce (74)',
                                  'Patriarchy: Vote Against Abortion (81)',
                                  'Mayor: Not-Term-Limited',
                                  'Daughter*Not-Term-Limited',
                                  'Patriarchy74*Not-Term-Limited',
                                  'Patriarchy81*Not-Term-Limited',
                                  'Daughter*Patriarchy74',
                                  'Daughter*Patriarchy81',
                                  'Daughter*Patriarchy74*Not-Term-Limited',
                                  'Daughter*Patriarchy81*Not-Term-Limited',
                                  'Mayor: Age',
                                  'Mayor: Hometown',
                                  'Mayor: Education',
                                  'Mayor: Civic List',
                                  'City: Mean Income',
                                  'City: Income Inequality',
                                  'City: (2001) (log) Population',
                                  'City: (2001) \\% Female Pop ',
                                  'City: (2001) \\% BA Degrees',
                                  'City Norms: (2001) \\% Homemakers',
                                  'City Norms: (2001) \\% Workforce Gap',
                                  'City Norms: Non-Rel Female Streets',
                                  'Previus Mayor: Woman',
                                  'Previous Mayor: \\% Wom. Council',
                                  'Previous Mayor: Mean DV (Binary)',
                                  'Daughter is Human Coded'),
             keep.stat = c('n'),
             add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                              c("N Kids FE", rep('Yes',4)),
                              c("Region FE", rep('Yes',4)),
                              c("Year FE", rep('Yes',4)),
                              c("Cluster SE",rep('Mayor',4)),
                              c("Cluster N",cluster_n),
                              c('Mean DV (log)',dv_mean)),
             omit = 'Constant',
             se = list(se1r,se2r,se3r,se4r),
             star.cutoffs = c(0.1,0.05, 0.01, 0.001),
             star.char = c('+','*','**','***'),
             no.space = T,
             digits=2,
             float = FALSE,
             omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
             out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_protective_log_full_BM_terms.tex')
   
   # APPENDIX B ------------------------------------------------------------------
   
   ## Table A11: Having a Daughter Impacts Paternalistic and Feminist Attitudes Differently Across Levels of Patriarchy ------------------------------------------------------------
   
   m1 = lmer(scale(women_should_be_protect) ~ treat_daughter+
               scale(age) + income + edu +
               left_right + religiosity + native + news +
               (1|year) +
               (1|num_kids) + (0+treat_daughter|country), 
             ess)
   
   m2 = lmer(scale(econ_emancipate_good) ~ treat_daughter+
               scale(age) + income + edu +
               left_right + religiosity + native + news +
               (1|year) +
               (1|num_kids) + (0+treat_daughter|country), ess)
   
   
   
   dv_mean = c(mean(ess[rownames(m1@frame),]$women_should_be_protect,na.rm=T),
               mean(ess[rownames(m2@frame),]$econ_emancipate_good,na.rm=T))
   dv_mean=round(dv_mean,2)
   
   stargazer(m1,m2,
             dep.var.caption = '',
             dep.var.labels = c('Women Be Protected by Men','Equal Pay and Hiring is Good'),
             keep = paste0('^',c('treat_daughter',
                                 'scale\\(age\\)',
                                 'income',
                                 'edu', 
                                 'left_right', 
                                 "religiosity",
                                 "native",
                                 "news"),'$'),
             order = paste0('^',c('treat_daughter',
                                  'scale\\(age\\)',
                                  'income',
                                  'edu', 
                                  'left_right', 
                                  "religiosity",
                                  "native",
                                  "news"),'$'),
             covariate.labels = c('Has Daughter',
                                  'Age',
                                  'Income',
                                  'Education', 
                                  'Partisanship (l-r)', 
                                  "Religiosity",
                                  "Native",
                                  "News Consumption"),
             keep.stat = c('n'),
             add.lines = list(c("N Kids FE", rep('Yes',2)),
                              c("Country RE", rep('Yes',2)),
                              c("Year FE", rep('Yes',2)),
                              c('Mean DV',dv_mean)),
             omit = 'Constant',
             star.cutoffs = c(0.1,0.05, 0.01, 0.001),
             star.char = c('+','*','**','***'),
             no.space = T,
             digits=2,
             float = FALSE,
             omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
             out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_ess_full.tex')
   
   # APPENDIX C ------------------------------------------------------------------
   
   ## Figure A6: Biographical Information Found by Year -------------------------
   
   data1 = readRDS('02_data/03_data_clean/mayors_data_FINAL.RDS')
   
   long_data <- data1 %>% group_by(year_last_el) %>% summarize(
     countwithinfo = sum(info_found==1,na.rm=T), 
     countnoinfo = sum(info_found==0,na.rm=T),
     perc = round(100*countwithinfo/(countwithinfo+countnoinfo)),2) %>%
     gather(key = "condition", value = "count", countwithinfo, countnoinfo)
   
   ggplot(long_data, aes(fill = condition, y = count, x = year_last_el)) +
     geom_bar(stat = "identity", position = "stack") +
     scale_fill_manual(values = c("countwithinfo" = "black", "countnoinfo" = "darkgray"),
                       labels =c("countwithinfo" = "Info Found", "countnoinfo" = "No Info Found")) +
     labs(fill = "", y = "Count", x = "Election Year") +
     theme_minimal() +
     theme(legend.position ="bottom",
           text = element_text(size = 20))
   
   ggsave('../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_info_by_year.pdf', 
          width = 20, height = 15,
          units = "cm")
   
   ## Figure A7: Biographical Information Found by Region ---------------
   
   long_data <- data1 %>% group_by(regione) %>% summarize(
     countwithinfo = sum(info_found==1,na.rm=T), 
     countnoinfo = sum(info_found==0,na.rm=T),
     perc = round(100*countwithinfo/(countwithinfo+countnoinfo)),2) %>%
     gather(key = "condition", value = "count", countwithinfo, countnoinfo)
   
   ggplot(long_data, aes(fill = condition, y = count, x = regione)) +
     geom_bar(stat = "identity", position = "stack") +
     scale_fill_manual(values = c("countwithinfo" = "black", "countnoinfo" = "darkgray"),
                       labels =c("countwithinfo" = "Info Found", "countnoinfo" = "No Info Found")) +
     labs(fill = "", y = "Count", x = "Regione") +
     theme_minimal() +
     theme(legend.position ="bottom",
           axis.text.x = element_text(angle=90),
           text = element_text(size = 20))
   
   ggsave('../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_info_by_region.pdf', 
          width = 20, height = 15,
          units = "cm")
   

   ## Figure A8: Distribution of Children ---------------------------
   
   variables <- c("num_kids",'num_daughters')
   
   df = data %>% group_by(sin_name) %>% summarize(
     n = n(),
     across(c(variables),first)
   )
   
   ggplot(df[!is.na(df$num_kids),], 
          aes(x = factor(num_kids))) +
     geom_bar() +
     labs(fill = "", x = "Number of Children", y = "Number of Mayors") +
     theme_minimal()+
     theme(legend.position = 'bottom',
           text = element_text(size = 20),
           axis.text = element_text(size = 20),
           legend.text = element_text(size= 20),
           axis.ticks.x = element_blank(),
           axis.ticks.y = element_blank()) 
   
   
   ggsave('../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_kids_num.pdf', 
          width = 20, height = 15,
          units = "cm")
   
   ## Figure A9: Distribution of Children by Gender Combinations -----------
   df$kids_cat = ifelse(df$num_kids==0, NA,
                        ifelse(df$num_kids==1 & df$num_daughters==1, '1D',
                               ifelse(df$num_kids==1 & df$num_daughters==0, '1S',
                                      ifelse(df$num_kids==2 & df$num_daughters==0, '2S',
                                             ifelse(df$num_kids==2 & df$num_daughters==1, '1D\n1S',
                                                    ifelse(df$num_kids==2 & df$num_daughters==2, '2D',
                                                           ifelse(df$num_kids==3 & df$num_daughters==0, '3S',
                                                                  ifelse(df$num_kids==3 & df$num_daughters==1, '2D\n1S',
                                                                         ifelse(df$num_kids==3 & df$num_daughters==2, '1D\n2S',
                                                                                ifelse(df$num_kids==3 & df$num_daughters==3, '3D','Other'))))))))))
   df$kids_cat = factor(df$kids_cat, levels = c('1D','1S','2D','2S','1D\n1S',
                                                '3D','3S','2D\n1S','1D\n2S',
                                                'Other'))
   
   df$num_kids_factor <- factor(ifelse(df$num_kids>3,4,df$num_kids), levels = c(1, 2, 3, 4), 
                                labels = c("1 Kid", "2 Kids", "3 Kids", "Other"))
   
   # Create a single plot with separate histograms for each number of kids
   ggplot(df[!is.na(df$kids_cat),], aes(x = kids_cat, fill = num_kids_factor)) +
     geom_bar(position = position_dodge(width = 0.8), color = "black") +
     ggtitle("") +
     xlab("Kids Gender Breakdown") +
     ylab("Count") +
     scale_fill_manual(values = c("blue", "green", "red",'grey'), 
                       name = "Number of Kids") +
     theme_minimal()+
     theme(legend.position = 'bottom',
           text = element_text(size = 20),
           axis.text = element_text(size = 20),
           legend.text = element_text(size= 20),
           axis.ticks.x = element_blank(),
           axis.ticks.y = element_blank()) 
   
   ggsave('../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_kids_num_gender.pdf', 
          width = 30, height = 20,
          units = "cm")
   
   
 
   ## Table A12: Intercoder Reliability -----------------------------
   
   data2 = readRDS('02_data/03_data_clean/coder_data_FINAL_ANONYM.RDS')
   
   inter = data2[[1]]
   inter[3:5] = lapply(inter[3:5],function(x)paste0(round(100*x,2),'\\%'))
   colnames(inter) = c('Coder Pair', 'N. Tasks','Match (Treatment)',
                       'Match (Any Kids)','Match (N. Kids)')
   
   sink(file='../../Apps/Overleaf/Daughters/00_tabfig/clean/intercoder_reliability.txt')
   print(xtable(inter,caption = 'Intercoder Reliability',
                label = 'inter_reliable'),
         include.rownames=F)
   sink()
   
   ## Table A13: Intercoder Reliability (No Round 1) -----------------------------
   data3 = readRDS('02_data/03_data_clean/coder_data_no1R_FINAL_ANONYM.RDS')
   
   data3[3:5] = lapply(data3[3:5],function(x)paste0(round(100*x,2),'\\%'))
   colnames(data3) = c('Coder Pair', 'N. Tasks','Match (Treatment)',
                       'Match (Any Kids)','Match (N. Kids)')
   
   sink(file='../../Apps/Overleaf/Daughters/00_tabfig/clean/intercoder_reliability_no1R.txt')
   print(xtable(data3,caption = 'Intercoder Reliability (Excluded 1st Round)',
                label = 'inter_reliable_no1R'),
         include.rownames=F)
   sink()
   
   ## Table A14:Intracoder Reliability --------------------
   
   intra = data2[[2]]
   intra[3:5] = lapply(intra[3:5],function(x)paste0(round(100*x,2),'\\%'))
   colnames(intra) = c('Coder', 'N. Tasks','Match (Treatment)',
                       'Match (Any Kids)','Match (N. Kids)')
   
   sink(file='../../Apps/Overleaf/Daughters/00_tabfig/clean/intracoder_reliability.txt')
   print(xtable(intra,
                caption = 'Intracoder Reliability',
                label = 'intra_reliable'),
         include.rownames=F)
   sink()
   
   # Predictors of Coding Mismatch
   
   m1 = glm(match_treat ~ ra_pair+round + num_results + pop+win_margin+sur_urb+sin_edu+sin_age+ 
              sin_female+sin_samepob+sin_left+sin_right + 
              sin_civica+south,
            family='binomial',
            data1)
   m2 = glm(match_treat ~ ra_pair+round + num_results + pop+win_margin+sur_urb+sin_edu+sin_age+ 
              sin_female+sin_samepob+sin_left+sin_right + 
              sin_civica+south+as.factor(regione),
            family='binomial',
            data1)
   m3 = glm(match_treat ~ ra_pair+round + num_results + pop+win_margin+sur_urb+sin_edu+sin_age+ 
              sin_female+sin_samepob+sin_left+sin_right + 
              sin_civica+south+as.factor(regione)+as.factor(year_last_el),
            family='binomial',
            data1)
   
   stargazer(m1,m2,m3,
             title = 'Predictors of Coders Disagreement',
             dep.var.caption = '',
             dep.var.labels = c('Coder Disagreement'),
             keep = c('ra_pair','round','num_results','pop','win_margin',
                      'sur_urb','sin_edu','sin_age','sin_female','sin_samepob',
                      'sin_left','sin_right','sin_civica','south'),
             order = c('ra_pair','round','num_results','pop','win_margin',
                       'sur_urb','sin_edu','sin_age','sin_female','sin_samepob',
                       'sin_left','sin_right','sin_civica','south'),
             covariate.labels = c('Coder Pair 1','Coder Pair 2',
                                  'Coding Round','N. Links Found',
                                  'Population','Win Margin','Urban Surface',
                                  'Mayor Edu','Mayor Age','Mayor Female',
                                  'Native Mayor','Left-Wing Mayor','Right-Wing Mayor',
                                  'Local List Mayor','South'),
             keep.stat = c('n'),
             add.lines = list(c("FE:",'No','Region','Region/Year')),
             omit = 'Constant',
             star.cutoffs = c(0.05, 0.01, 0.001),
             no.space = T,
             label = 'coder_disagreement_preds',
             out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/coder_disagreement_preds.tex')
   
   ## Figure A10: Predictors of Finding Mayor’s Biographical Information --------
   
   
   df <- data[data$years_since_el == 1,]
   
   variables <- c(
     'sin_age','sin_samepob','sin_edu','sin_inc','win_margin',
     'sin_left','sin_right','sin_civica','average_income','ineq',
     'pop_tot_2001','pop_female_2001_p','degree_p_2001','housewives_p_2001',
     'workforce_gender_gap_2001','street_female_nonreligious_p'
   )
   
   labels <- c(
     'Mayor: Age',
     'Mayor: Hometown',
     'Mayor: Education',
     'Mayor: Term-Limited',
     'Mayor: Winning Margin',
     'Mayor: Left Party',
     'Mayor: Right Party',
     'Mayor: Civic List',
     'City: Mean Income',
     'City: Income Inequality',
     'City: (2001) Population',
     'City: (2001) % Female Pop ',
     'City: (2001) % BA Degrees',
     'City Norms: (2001) % Homemakers',
     'City Norms: (2001) % Workforce Gap',
     'City Norms: Non-Rel Female Streets'
   )
   
   stopifnot(length(variables) == length(labels))
   label_map <- stats::setNames(labels, variables)
   
   is_binary <- function(x) {
     if (!is.numeric(x)) return(FALSE)
     ux <- unique(x[is.finite(x)])
     length(ux) <= 2 && all(ux %in% c(0, 1))
   }
   
   needed <- c("info_found", "regione", "year", variables)
   dat <- df[, intersect(needed, names(df))]
   
   # basic checks
   if (!all(c("regione","year","info_found") %in% names(dat))) {
     stop("Make sure df has columns: info_found, regione, year (plus your predictors).")
   }
   
   # ensure outcome numeric
   if (!is.numeric(dat$info_found)) dat$info_found <- as.numeric(dat$info_found)
   
   # scale only non-binary predictors (leave true 0/1s untouched)
   for (v in variables) {
     if (!v %in% names(dat)) next
     if (is_binary(dat[[v]])) {
       # leave as-is
     } else {
       dat[[v]] <- as.numeric(scale(dat[[v]]))
     }
   }
   
   # --- Model: FE for regione & year, heteroskedastic-robust vcov 
   form <- as.formula(paste("info_found ~", paste(variables, collapse = " + "), "| regione + year"))
   m <- fixest::feols(fml = form, data = dat, vcov = "hetero")  # <- 'fml', not 'formula'
   
   # --- Tidy for plotting 
   s  <- summary(m, vcov = "hetero")              # ensures robust SEs in table
   ct <- as.data.frame(s$coeftable)               # columns: Estimate, Std. Error, t value, Pr(>|t|)
   ct$term <- rownames(ct)
   
   plot_df <- ct %>%
     dplyr::filter(term %in% variables) %>%       # drop intercept/FE (absorbed)
     dplyr::mutate(
       estimate = `Estimate`,
       std.error = `Std. Error`,
       lower = estimate - 1.96 * std.error,
       upper = estimate + 1.96 * std.error,
       order = match(term, variables),
       label = label_map[term]
     ) %>%
     dplyr::arrange(order) %>%
     dplyr::mutate(label = forcats::fct_inorder(label))
   
   # --- Plot 
   ggplot(plot_df, aes(x = label, y = estimate)) +
     geom_hline(yintercept = 0, linetype = 2) +
     geom_pointrange(aes(ymin = lower, ymax = upper)) +
     coord_flip() +
     labs(
       title = "",
       y = "Coefficient (Scaled)",
       x = NULL,
       caption = paste0("N = ", stats::nobs(m))  # <- fix here
     ) +
     theme_minimal(base_size = 15)
   
   ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/predictors_info_found.pdf", 
          width = 30, height = 15,
          units = "cm")
   
   ## Table A15: Emancipatory Spending with RA Control ------------------------------------------------
   
   data_male$ra_2 = as.factor(as.numeric(factor(data_male$ra)))
   
     m1 = lm(I(exp_prowomen_p*100) ~ treat*ref74_yes_p +
               ra_2 + round +
               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
             data_male[data_male$coder_human_control==1,])

     m2 = lm(I(exp_prowomen_p*100) ~ treat*ref74_yes_p +
               sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
               average_income_imputed + ineq_imputed +
               pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
               housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
               street_female_nonreligious_p_imputed  +
               sin_female_prior_adm_imputed + council_female_prior_adm_imputed +
               emanc_spend_above_median_prior_adms_imputed +
               ra_2 + round +
               as.factor(regione) + as.factor(year) + as.factor(num_kids),
             data_male[data_male$coder_human_control==1,])


     m3 = lm(I(exp_prowomen_p*100) ~ treat*ref81_prolife_yes_p +
               ra_2 + round +
               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
             data_male[data_male$coder_human_control==1,])

     m4 = lm(I(exp_prowomen_p*100) ~ treat*ref81_prolife_yes_p +
               sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
               average_income_imputed + ineq_imputed +
               pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
               housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
               street_female_nonreligious_p_imputed  +
               sin_female_prior_adm_imputed + council_female_prior_adm_imputed +
               emanc_spend_above_median_prior_adms_imputed +
               ra_2 + round +
               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
             data_male[data_male$coder_human_control==1,])

     se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
     se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
     se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
     se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]


     cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                   length(unique(data_male[rownames(m2$model),]$sin_name)),
                   length(unique(data_male[rownames(m3$model),]$sin_name)),
                   length(unique(data_male[rownames(m4$model),]$sin_name)))

     dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
                 mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
                 mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
                 mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T))
     dv_mean=round(dv_mean,2)

     stargazer(m1,m2,m3,m4,
               dep.var.caption = '',
               dep.var.labels = c('Share of Spending on Child \\& Elderly Care'),
               keep = paste0('^',c('treat',
                                   'ref74_yes_p',
                                   'ref81_prolife_yes_p',
                                   'treat:ref74_yes_p',
                                   'treat:ref81_prolife_yes_p',
                                   'ra_22',
                                   'ra_23',
                                   'round'),'$'),
               order = paste0('^',c('treat',
                                    'ref74_yes_p',
                                    'ref81_prolife_yes_p',
                                    'treat:ref74_yes_p',
                                    'treat:ref81_prolife_yes_p',
                                    'ra_22',
                                    'ra_23',
                                    'round'),'$'),
               covariate.labels = c('Has Daughter',
                                    'Patriarchy: Vote Against Divorce (74)',
                                    'Patriarchy: Vote Against Abortion (81)',
                                    'Daugher*Patriarchy74',
                                    'Daugher*Patriarchy81',
                                    'Coder #2',
                                    'Coder #3',
                                    'Coding Round'),
               keep.stat = c('n'),
               add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                                c("N Kids FE", rep('Yes',4)),
                                c("Region FE", rep('Yes',4)),
                                c("Year FE", rep('Yes',4)),
                                c("Cluster SE",rep('Mayor',4)),
                                c("Cluster N",cluster_n),
                                c('Mean DV',dv_mean)),
               omit = 'Constant',
               se = list(se1r,se2r,se3r,se4r),
               star.cutoffs = c(0.1,0.05, 0.01, 0.001),
               star.char = c('+','*','**','***'),
               no.space = T,
               digits=2,
               float = FALSE,
               omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
               out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_emancipatory_BM_coder.tex')





     ## Table A16: Protective Spending with RA Control --------------------------------------------------

     m1 = lm(spending_violence_women_log ~ treat*ref74_yes_p +
               ra_2 + round +
               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
             data_male[data_male$coder_human_control==1,])

     m2 = lm(spending_violence_women_log ~ treat*ref74_yes_p +
               sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
               average_income_imputed + ineq_imputed +
               pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
               housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
               street_female_nonreligious_p_imputed  +
               sin_female_prior_adm_imputed + council_female_prior_adm_imputed +
               spending_violence_women_bi_prior_adm_imputed +
               ra_2 + round +
               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
             data_male[data_male$coder_human_control==1,])


     m3 = lm(spending_violence_women_log ~ treat*ref81_prolife_yes_p +
               ra_2 + round +
               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
             data_male[data_male$coder_human_control==1,])

     m4 = lm(spending_violence_women_log ~ treat*ref81_prolife_yes_p +
               sin_age_imputed + sin_samepob_imputed + sin_edu_imputed +  sin_inc_imputed + sin_civica_imputed +
               average_income_imputed + ineq_imputed +
               pop_tot_2001_log_imputed  + pop_female_2001_p_imputed + degree_p_2001_imputed +
               housewives_p_2001_imputed + workforce_gender_gap_2001_imputed +
               street_female_nonreligious_p_imputed  +
               sin_female_prior_adm_imputed + council_female_prior_adm_imputed +
               spending_violence_women_bi_prior_adm_imputed +
               ra_2 + round +
               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
             data_male[data_male$coder_human_control==1,])


     se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
     se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
     se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
     se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]

     cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
                   length(unique(data_male[rownames(m2$model),]$sin_name)),
                   length(unique(data_male[rownames(m3$model),]$sin_name)),
                   length(unique(data_male[rownames(m4$model),]$sin_name)))

     dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
                 mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
                 mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
                 mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T))
     dv_mean=round(dv_mean,2)


     stargazer(m1,m2,m3,m4,
               dep.var.caption = '',
               dep.var.labels = c('(Log) Share of Spending on Gender Violence Prevention'),
               keep = paste0('^',c('treat',
                                   'ref74_yes_p',
                                   'ref81_prolife_yes_p',
                                   'treat:ref74_yes_p',
                                   'treat:ref81_prolife_yes_p',
                                   'ra_22',
                                   'ra_23',
                                   'round'),'$'),
               order = paste0('^',c('treat',
                                    'ref74_yes_p',
                                    'ref81_prolife_yes_p',
                                    'treat:ref74_yes_p',
                                    'treat:ref81_prolife_yes_p',
                                    'ra_22',
                                    'ra_23',
                                    'round'),'$'),
               covariate.labels = c('Has Daughter',
                                    'Patriarchy: Vote Against Divorce (74)',
                                    'Patriarchy: Vote Against Abortion (81)',
                                    'Daugher*Patriarchy74',
                                    'Daugher*Patriarchy81',
                                    'Coder #2',
                                    'Coder #3',
                                    'Coding Round'),
               keep.stat = c('n'),
               add.lines = list(c("Controls", rep(c('No','Yes'),2)),
                                c("N Kids FE", rep('Yes',4)),
                                c("Region FE", rep('Yes',4)),
                                c("Year FE", rep('Yes',4)),
                                c("Cluster SE",rep('Mayor',4)),
                                c("Cluster N",cluster_n),
                                c('Mean DV (log)',dv_mean)),
               omit = 'Constant',
               se = list(se1r,se2r,se3r,se4r),
               star.cutoffs = c(0.1,0.05, 0.01, 0.001),
               star.char = c('+','*','**','***'),
               no.space = T,
               digits=2,
               float = FALSE,
               omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
               out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_protective_log_BM_coder.tex')


   
# Additional Results --------------------------------------------------------
   
   ## Table 3: Patriarchal Norms Mediate the Daughter Effect on Protective Spending ---------------
#    
#    ## Fig: Magnitudes of Daughter effect across patriarchy levels -------------
#    
#    m1 = glm(I(exp_prowomen_p) ~ treat*ref74_yes_p +
#               sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#               pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#               pop_female_2001_p + average_income + ineq + degree_p_2001 +
#               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#             family=quasibinomial(),
#             data_male)
#    m2 = glm(I(exp_prowomen_p) ~ treat*ref81_prolife_yes_p +
#               sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#               pop_tot_2001_log  +  exp_prowomen_p_prior_adm_100  +
#               pop_female_2001_p + average_income + ineq + degree_p_2001 +
#               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#             family=quasibinomial(),
#             data_male)
#    m3 = glm(spending_violence_women_log ~ treat*ref74_yes_p +
#               sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#               pop_tot_2001_log  +  spending_violence_women_bi_prior_adm +
#               pop_female_2001_p + average_income + ineq + degree_p_2001 +
#               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#             family=quasibinomial(),
#             data_male)
#    m4 = glm(spending_violence_women_log ~ treat*ref81_prolife_yes_p +
#               sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#               pop_tot_2001_log  +  spending_violence_women_bi_prior_adm  +
#               pop_female_2001_p + average_income + ineq + degree_p_2001 +
#               as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#             family=quasibinomial(),
#             data_male)
#    
#    
#    # Manual example
#    
#    # Referendum 1974: effect of having a daughter in lowest patriarchy (vote=0)
#    paste0('+',round((exp(coef(m1)["treat"])-1)*100*
#                       mean(data_male[rownames(m1$model),]$exp_prowomen_p,na.rm=T),2),'%')
#    # Referendum 1974: effect of having a daughter in highest patriarchy (vote =100)
#    paste0(round((coef(m1)['treat']+exp(coef(m1)["ref74_yes_p"]+coef(m1)["treat:ref74_yes_p"])-1)*100*
#                   mean(data_male[rownames(m1$model),]$exp_prowomen_p,na.rm=T),2),'%')
#    
#    # Figure for all values of vote share
#    ref =0:100
#    df = expand.grid(ref = ref,
#                     outcome = c("Emancipatory", "Protective"),
#                     proxy = c("No Divorce (1974)", "No Abortion (1981)"),
#                     effect=0)
#    
#    df[df$outcome=='Emancipatory' &
#         df$proxy=="No Divorce (1974)",]$effect = 
#      (exp((coef(m1)['treat']+coef(m1)["ref74_yes_p"]*(ref/100))+
#             (coef(m1)["treat:ref74_yes_p"]*(ref/100)))-1)*100*
#      mean(data_male[rownames(m1$model),]$exp_prowomen_p,na.rm=T)
#    
#    df[df$outcome=='Emancipatory' &
#         df$proxy=="No Abortion (1981)",]$effect = 
#      (exp((coef(m2)['treat']+coef(m2)["ref81_prolife_yes_p"]*(ref/100))+
#             (coef(m2)["treat:ref81_prolife_yes_p"]*(ref/100)))-1)*100*
#      mean(data_male[rownames(m2$model),]$exp_prowomen_p,na.rm=T)
#    
#    df[df$outcome=='Protective' &
#         df$proxy=="No Divorce (1974)",]$effect = 
#      (exp((coef(m3)['treat']+coef(m3)["ref74_yes_p"]*(ref/100))+
#             (coef(m3)["treat:ref74_yes_p"]*(ref/100)))-1)*100*
#      mean(data_male[rownames(m3$model),]$spending_violence_women_p,na.rm=T)
#    
#    df[df$outcome=='Protective' &
#         df$proxy=="No Abortion (1981)",]$effect = 
#      (exp(coef(m4)['treat']-(coef(m4)["ref81_prolife_yes_p"]*(ref/100))+
#             (coef(m4)["treat:ref81_prolife_yes_p"]*(ref/100)))-1)*100*
#      mean(data_male[rownames(m4$model),]$spending_violence_women_p,na.rm=T)
#    
#    # Plot for "Emancipatory"
#    plot_emancipatory <- ggplot(subset(df, outcome == "Emancipatory"), aes(x = ref, y = effect, color = proxy)) +
#      geom_line(size = 1, linetype = "solid") +
#      geom_hline(yintercept = 0, linetype = "dashed") +
#      scale_color_manual(values = c("No Divorce (1974)" = "darkgray", "No Abortion (1981)" = "black")) +
#      scale_y_continuous(labels = scales::percent_format(scale = 1)) +
#      labs(color = "Patriarchy Proxy") +
#      theme_minimal() +
#      theme(legend.position = "none",
#            axis.title.x = element_blank(),
#            axis.text.x = element_blank(),
#            axis.ticks.x = element_blank()) +
#      labs(y = "", x = "") +
#      ggtitle("Emancipatory Pro-Women Spending")
#    
#    # Plot for "Protective"
#    plot_protective <- ggplot(subset(df, outcome == "Protective"), aes(x = ref, y = effect, color = proxy)) +
#      geom_line(size = 1, linetype = "solid") +
#      geom_hline(yintercept = 0, linetype = "dashed") +
#      scale_color_manual(values = c("No Divorce (1974)" = "darkgray", "No Abortion (1981)" = "black")) +
#      scale_y_continuous(labels = scales::percent_format(scale = 1)) +
#      scale_x_continuous(labels = scales::percent_format(scale = 1)) +
#      labs(color = "Patriarchy Proxy") +
#      theme_minimal() +
#      theme(legend.position = "bottom") +
#      labs(y = "", x = "Referendum Vote Share") +
#      ggtitle("Protective Pro-Women Spending")
#    
#    # Combine plots using plot_grid
#    combined_plot <- plot_grid(plot_emancipatory, plot_protective, ncol = 1, align = "v")
#    
#    # Add y-axis label to plot_grid
#    y_label <- ggdraw() + 
#      draw_label("Average Magnitude of Daughter Effect (% Budget)", angle = 90, vjust = 0.5)
#    
#    plot_grid(y_label, combined_plot, ncol = 2, rel_widths = c(0.05, 1))
#    
#    ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/magnitude_daughter_effect.pdf", 
#           width = 30, height = 20,
#           units = "cm")
#    
#       
#    ## Tab: Downstream Outcomes: Kids in Asili ---------------------------------------
#    
#    m1 = lm(kids_in_care_p ~ treat + 
#              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#            data_male)
#    
#    m2 = lm(kids_in_care_p ~ treat + 
#              sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#              pop_tot_2001_log  + I(100*exp_soc_infants_p_prior_adm) + 
#              pop_female_2001_p + average_income + ineq + degree_p_2001 +
#              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#            data_male)
#    
#    m3 = lm(kids_in_care_p ~ treat*ref74_yes_p + 
#              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#            data_male)
#    
#    m4 = lm(kids_in_care_p ~ treat*ref74_yes_p + 
#              sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#              pop_tot_2001_log  + I(100*exp_soc_infants_p_prior_adm) + 
#              pop_female_2001_p + average_income + ineq + degree_p_2001 +
#              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#            data_male)
#    
#    m5 = lm(kids_in_care_p ~ treat*ref81_prolife_yes_p + 
#              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#            data_male)
#    
#    m6 = lm(kids_in_care_p ~ treat*ref81_prolife_yes_p + 
#              sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#              pop_tot_2001_log  + I(100*exp_soc_infants_p_prior_adm) + 
#              pop_female_2001_p + average_income + ineq + degree_p_2001 +
#              as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#            data_male)
#    
#    
#    se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#    se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#    se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#    se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#    se5r <- coeftest(m5, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#    se6r <- coeftest(m6, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#    
#    cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
#                  length(unique(data_male[rownames(m2$model),]$sin_name)),
#                  length(unique(data_male[rownames(m3$model),]$sin_name)),
#                  length(unique(data_male[rownames(m4$model),]$sin_name)),
#                  length(unique(data_male[rownames(m5$model),]$sin_name)),
#                  length(unique(data_male[rownames(m6$model),]$sin_name)))
#    
#    dv_mean = c(mean(data_male[rownames(m1$model),]$kids_in_care_p,na.rm=T),
#                mean(data_male[rownames(m2$model),]$kids_in_care_p,na.rm=T),
#                mean(data_male[rownames(m3$model),]$kids_in_care_p,na.rm=T),
#                mean(data_male[rownames(m4$model),]$kids_in_care_p,na.rm=T),
#                mean(data_male[rownames(m5$model),]$kids_in_care_p,na.rm=T),
#                mean(data_male[rownames(m6$model),]$kids_in_care_p,na.rm=T))
#    dv_mean=round(dv_mean,2)
#    
#    stargazer(m1,m2,m3,m4,m5,m6,
#              title = 'Patriarchy Norms, Daughter Effect, and Downstream Outcomes', 
#              dep.var.caption = '',
#              dep.var.labels = c('Share Kids in Public Child-Care (\\%)'),
#              keep = paste0('^',c('treat',
#                                  'ref74_yes_p','ref81_prolife_yes_p',
#                                  'treat:ref74_yes_p', 
#                                  'treat:ref81_prolife_yes_p'),'$'),
#              order = paste0('^',c('treat',
#                                   'ref74_yes_p','ref81_prolife_yes_p',
#                                   'treat:ref74_yes_p', 
#                                   'treat:ref81_prolife_yes_p'),'$'),
#              covariate.labels = c('Has Daughter',
#                                   'No Divorce (1974)',
#                                   'No Abortion (1981)',
#                                   'Daugher*Divorce',
#                                   'Daugher*Abortion'),
#              keep.stat = c('n'),
#              add.lines = list(c("Controls", rep(c('No','Yes'),3)),
#                               c("Region, Year, Kids N FE", rep('Yes',6)),
#                               c("Cluster SE",rep('Mayor',6)),
#                               c("Cluster N",cluster_n),
#                               c('DV Mean',dv_mean)),
#              omit = 'Constant',
#              se = list(se1r,se2r,se3r,se4r,se5r,se6r,se7r,se8r,se9r),
#              star.cutoffs = c(0.1,0.05, 0.01, 0.001),
#              star.char = c('+','*','**','***'),
#              no.space = T,
#              digits=2,
#              omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
#              label = 'daughters_effects_het_downstream_childcare',
#              out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_downstream_childcare.tex')
#    
#    ## Fig: Heteregeneous Effx predicted values ---------------------------------------------
#    
#    # Emancipatory
#    data_male$exp_prowomen_p100 = data_male$exp_prowomen_p*100
#    data_male$year_factor = as.factor(data_male$year)
#    data_male$regione_factor = as.factor(data_male$regione)
#    data_male$num_kids_factor = as.factor(data_male$num_kids)
#    data_male$treat_name = factor(data_male$treat_name,
#                                  levels = c('At least 1 Daughter',
#                                             'Only Sons'))
#    
#    m1 = lm_robust(exp_prowomen_p100 ~ ref74_yes_p*treat_name +
#                     sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#                     pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#                     pop_female_2001_p + average_income + ineq + degree_p_2001 +
#                     regione_factor + year_factor + num_kids_factor,
#                   cluster=sin_name,
#                   data_male)
#    
#    p1 = plot_model(m1,'int')+
#      labs(x = 'Vote Against Divorce, 1974 (%)',
#           y = 'Emancipatory Spending (% Budget)',
#           title='') +
#      theme_classic() +
#      theme(legend.position = 'bottom',
#            legend.title = element_blank(),
#            text = element_text(size = 10) )
#    
#    m2 = lm_robust(exp_prowomen_p100 ~ ref81_prolife_yes_p*treat_name +
#                     sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#                     pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#                     pop_female_2001_p + average_income + ineq + degree_p_2001 +
#                     regione + year_factor + num_kids_factor,
#                   cluster=sin_name,
#                   data_male)
#    
#    p2 = plot_model(m2,'int')+
#      labs(x = 'Vote Against Abortion, 1981 (%)',
#           y = '',
#           title='') +
#      theme_classic() +
#      theme(legend.position = 'bottom',
#            legend.title = element_blank(),
#            text = element_text(size = 10) )
#    
#    m3 = lm_robust(exp_prowomen_p100 ~ workforce_gender_gap_2001*treat_name +
#                     sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#                     pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#                     pop_female_2001_p + average_income + ineq + degree_p_2001 +
#                     regione + year_factor + num_kids_factor,
#                   cluster=sin_name,
#                   data_male)
#    
#    p3 = plot_model(m3,'int')+
#      labs(x = 'Labor Market Participation Gender Gap, 2001 (%)',
#           y = '',
#           title='') +
#      theme_classic() +
#      theme(legend.position = 'bottom',
#            legend.title = element_blank(),
#            text = element_text(size = 10) )
#    
#    m4 = lm_robust(exp_prowomen_p100 ~ housewives_p_2001*treat_name +
#                     sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#                     pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#                     pop_female_2001_p + average_income + ineq + degree_p_2001 +
#                     regione + year_factor + num_kids_factor,
#                   cluster=sin_name,
#                   data_male)
#    
#    p4 = plot_model(m4,'int')+
#      labs(x = 'Homemakers, 2001 (%)',
#           y = '',
#           title='') +
#      theme_classic() +
#      theme(legend.position = 'bottom',
#            legend.title = element_blank(),
#            text = element_text(size = 10) )
#    
#    
#    cowplot::plot_grid(p1,p2,p3,p4)
#    ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_predicted.pdf", 
#           width = 40, height = 20,
#           units = "cm")
#    
#    # Protective
#    data_male$spending_violence_women_p100 = data_male$spending_violence_women_p*100
#    
#    m1 = lm_robust(spending_violence_women_p100 ~ ref74_yes_p*treat_name +
#                   sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#                     pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#                     pop_female_2001_p + average_income + ineq + degree_p_2001 +
#                     regione + year_factor + num_kids_factor,
#                   cluster=sin_name,
#                   data_male)
#    
#    p5 = plot_model(m1,'int')+
#      labs(x = 'Vote Against Divorce, 1974 (%)',
#           y = 'Protective Spending (% Budget)',
#           title='') +
#      theme_classic() +
#      theme(legend.position = 'bottom',
#            legend.title = element_blank(),
#            text = element_text(size = 10) )
#    
#    m2 = lm_robust(spending_violence_women_p100 ~ ref81_prolife_yes_p*treat_name +
#                   sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#                     pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#                     pop_female_2001_p + average_income + ineq + degree_p_2001 +
#                     regione + year_factor + num_kids_factor,
#                   cluster=sin_name,
#                   data_male)
#    
#    p6 = plot_model(m2,'int')+
#      labs(x = 'Vote Against Abortion, 1981 (%)',
#           y = '',
#           title='') +
#      theme_classic() +
#      theme(legend.position = 'bottom',
#            legend.title = element_blank(),
#            text = element_text(size = 10) )
#    
#    m3 = lm_robust(spending_violence_women_p100 ~ workforce_gender_gap_2001*treat_name +
#                     sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#                     pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#                     pop_female_2001_p + average_income + ineq + degree_p_2001 +
#                     regione + year_factor + num_kids_factor,
#                   cluster=sin_name,
#                   data_male)
#    
#    p7 = plot_model(m3,'int')+
#      labs(x = 'Labor Market Participation Gender Gap, 2001 (%)',
#           y = '',
#           title='') +
#      theme_classic() +
#      theme(legend.position = 'bottom',
#            legend.title = element_blank(),
#            text = element_text(size = 10) )
#    
#    m4 = lm_robust(spending_violence_women_p100 ~ housewives_p_2001*treat_name +
#                     sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#                     pop_tot_2001_log  + exp_prowomen_p_prior_adm_100 + 
#                     pop_female_2001_p + average_income + ineq + degree_p_2001 +
#                     regione + year_factor + num_kids_factor,
#                   cluster=sin_name,
#                   data_male)
#    
#    p8 = plot_model(m4,'int')+
#      labs(x = 'Homemakers, 2001 (%)',
#           y = '',
#           title='') +
#      theme_classic() +
#      theme(legend.position = 'bottom',
#            legend.title = element_blank(),
#            text = element_text(size = 10) )
#    
#    
#    cowplot::plot_grid(p5,p6,p7,p8)
#    ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_violence_predicted.pdf", 
#           width = 40, height = 20,
#           units = "cm")
#    
#    # Figure 74 comparison  
#    cowplot::plot_grid(p1,p5,ncol=2)
#    ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_predicted_2comparisons.pdf", 
#           width = 30, height = 20,
#           units = "cm")
#    
#    # Figure electoral proxies together
#    cowplot::plot_grid(p1,p5,p2,p6,ncol=2)
#    ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_predicted_4comparisons.pdf", 
#           width = 30, height = 20,
#           units = "cm")
#    
#    # Figure all together
#    cowplot::plot_grid(p1,p5,p2,p6,p3,p7,p4,p8,ncol=2)
#    ggsave("../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_predicted_8comparisons.pdf", 
#           width = 20, height = 40,
#           units = "cm")
#    
#    # Heterogeneous Effect of Daughters by Patriarchy ------------------------------
#    
# ## Tab: Placebo Outcomes ------------------------------
#   
#   
#  # Heterogeneous Effects: Placebo Spending Categories 
#   
# 
#   
#   
#   ## Tab: South as Proxy -----------------------------------------------------------------
#   
#   m1 = lm(exp_prowomen_p ~ treat*south +
#             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#           data_male)
#   
#   m2 = lm(exp_prowomen_p ~ treat*south +
#             sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#             pop_tot_2001_log  + exp_prowomen_p_prior_adm +
#             pop_female_2001_p + average_income + ineq + degree_p_2001 +
#             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#           data_male)
#   
#   m3 = lm(spending_violence_women_p ~ treat*south +
#             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#           data_male)
#   
#   m4 = lm(spending_violence_women_p ~ treat*south +
#             sin_age + sin_samepob + sin_edu +  sin_inc + sin_civica +
#             pop_tot_2001_log  + spending_violence_women_bi_prior_adm +
#             pop_female_2001_p + average_income + ineq + degree_p_2001 +
#             as.factor(regione) + as.factor(year)  + as.factor(num_kids),
#           data_male)
#   
#   se1r <- coeftest(m1, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#   se2r <- coeftest(m2, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#   se3r <- coeftest(m3, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
#   se4r <- coeftest(m4, vcov = vcovCL, type = "HC1", cluster = ~ sin_name)[,2]
# 
#   cluster_n = c(length(unique(data_male[rownames(m1$model),]$sin_name)),
#                 length(unique(data_male[rownames(m2$model),]$sin_name)),
#                 length(unique(data_male[rownames(m3$model),]$sin_name)),
#                 length(unique(data_male[rownames(m4$model),]$sin_name)))
#   
#   dv_mean = c(mean(data_male[rownames(m1$model),]$exp_prowomen_p*100,na.rm=T),
#               mean(data_male[rownames(m2$model),]$exp_prowomen_p*100,na.rm=T),
#               mean(data_male[rownames(m3$model),]$exp_prowomen_p*100,na.rm=T),
#               mean(data_male[rownames(m4$model),]$exp_prowomen_p*100,na.rm=T))
#   dv_mean=round(dv_mean,2)
#   
#   stargazer(m1,m2,m3,m4,
#             title = 'The Effect of Having a Daughter in North and South Italy', 
#             dep.var.caption = 'Spending Type:',
#             dep.var.labels = c('Emancipatory (Child \\& Elderly Care)',
#                                'Protective (Gender Violence)' ),
#             keep = paste0('^',c('treat', 
#                                 'south',
#                                 'treat:south'),'$'),
#             order = paste0('^',c('treat', 
#                                  'south',
#                                  'treat:south'),'$'),
#             covariate.labels = c('Has Daughter',
#                                  'South Italy',
#                                  'Daugher*South'),
#             keep.stat = c('n'),
#             add.lines = list(c("Controls", rep(c('No','Yes'),2)),
#                              c("Region and Year FE", rep('Yes',4)),
#                              c("Cluster SE",rep('Mayor',4)),
#                              c("Cluster N",cluster_n),
#                              c('DV Mean',dv_mean)),
#             omit = 'Constant',
#             se = list(se1r,se2r,se3r,se4r),
#             star.cutoffs = c(0.1,0.05, 0.01, 0.001),
#             star.char = c('+','*','**','***'),
#             no.space = T,
#             digits=2,
#             omit.table.layout = "n", #omits the notes, which we write in LaTeX since different for paper and slides
#             label = 'daughters_effects_het_south',
#             out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/daughters_effects_het_south.tex')
#   
# 
#   
#   # Data Collection Robustness --------------------------------------------------
# 
# # Data Collection: Number and Gender of Children
#   
#   variables <- c("num_kids",'num_daughters')
#   
#   df = data %>% group_by(sin_name) %>% summarize(
#     n = n(),
#     across(c(variables),first)
#   )
#   
#   # Plot #1: Number of Kids
#   
#   ggplot(df[!is.na(df$num_kids),], 
#              aes(x = factor(num_kids))) +
#     geom_bar() +
#     labs(fill = "", x = "Number of Children", y = "Number of Mayors") +
#     theme_minimal()+
#     theme(legend.position = 'bottom',
#           text = element_text(size = 20),
#           axis.text = element_text(size = 20),
#           legend.text = element_text(size= 20),
#           axis.ticks.x = element_blank(),
#           axis.ticks.y = element_blank()) 
#   
#   
#   ggsave('../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_kids_num.pdf', 
#          width = 20, height = 15,
#          units = "cm")
#   
#   # Plot #2: NUmber and Gender Combination
#   df$kids_cat = ifelse(df$num_kids==0, NA,
#                           ifelse(df$num_kids==1 & df$num_daughters==1, '1D',
#                                  ifelse(df$num_kids==1 & df$num_daughters==0, '1S',
#                                         ifelse(df$num_kids==2 & df$num_daughters==0, '2S',
#                                                ifelse(df$num_kids==2 & df$num_daughters==1, '1D\n1S',
#                                                       ifelse(df$num_kids==2 & df$num_daughters==2, '2D',
#                                                              ifelse(df$num_kids==3 & df$num_daughters==0, '3S',
#                                                                     ifelse(df$num_kids==3 & df$num_daughters==1, '2D\n1S',
#                                                                            ifelse(df$num_kids==3 & df$num_daughters==2, '1D\n2S',
#                                                                                   ifelse(df$num_kids==3 & df$num_daughters==3, '3D','Other'))))))))))
#   df$kids_cat = factor(df$kids_cat, levels = c('1D','1S','2D','2S','1D\n1S',
#                                                      '3D','3S','2D\n1S','1D\n2S',
#                                                      'Other'))
#   
#   df$num_kids_factor <- factor(ifelse(df$num_kids>3,4,df$num_kids), levels = c(1, 2, 3, 4), 
#                                labels = c("1 Kid", "2 Kids", "3 Kids", "Other"))
#   
#   # Create a single plot with separate histograms for each number of kids
#   ggplot(df[!is.na(df$kids_cat),], aes(x = kids_cat, fill = num_kids_factor)) +
#     geom_bar(position = position_dodge(width = 0.8), color = "black") +
#     ggtitle("") +
#     xlab("Kids Gender Breakdown") +
#     ylab("Count") +
#     scale_fill_manual(values = c("blue", "green", "red",'grey'), 
#                       name = "Number of Kids") +
#     theme_minimal()+
#     theme(legend.position = 'bottom',
#           text = element_text(size = 20),
#           axis.text = element_text(size = 20),
#           legend.text = element_text(size= 20),
#           axis.ticks.x = element_blank(),
#           axis.ticks.y = element_blank()) 
#   
#   ggsave('../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_kids_num_gender.pdf', 
#          width = 30, height = 20,
#          units = "cm")
#   
#   # Data Collection: Info Found by Election Year
#   data1 = readRDS('02_data/03_data_clean/mayors_data_FINAL.RDS')
#   
#   long_data <- data1 %>% group_by(year_last_el) %>% summarize(
#     countwithinfo = sum(info_found==1,na.rm=T), 
#     countnoinfo = sum(info_found==0,na.rm=T),
#     perc = round(100*countwithinfo/(countwithinfo+countnoinfo)),2) %>%
#     gather(key = "condition", value = "count", countwithinfo, countnoinfo)
#   
#   ggplot(long_data, aes(fill = condition, y = count, x = year_last_el)) +
#     geom_bar(stat = "identity", position = "stack") +
#     scale_fill_manual(values = c("countwithinfo" = "black", "countnoinfo" = "darkgray"),
#                       labels =c("countwithinfo" = "Info Found", "countnoinfo" = "No Info Found")) +
#     labs(fill = "", y = "Count", x = "Election Year") +
#     theme_minimal() +
#     theme(legend.position ="bottom",
#           text = element_text(size = 20))
#   
#   ggsave('../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_info_by_year.pdf', 
#          width = 20, height = 15,
#          units = "cm")
#   
#   # Data Collection: Info Found by Region
#   
#   long_data <- data1 %>% group_by(regione) %>% summarize(
#     countwithinfo = sum(info_found==1,na.rm=T), 
#     countnoinfo = sum(info_found==0,na.rm=T),
#     perc = round(100*countwithinfo/(countwithinfo+countnoinfo)),2) %>%
#     gather(key = "condition", value = "count", countwithinfo, countnoinfo)
#   
#   ggplot(long_data, aes(fill = condition, y = count, x = regione)) +
#     geom_bar(stat = "identity", position = "stack") +
#     scale_fill_manual(values = c("countwithinfo" = "black", "countnoinfo" = "darkgray"),
#                       labels =c("countwithinfo" = "Info Found", "countnoinfo" = "No Info Found")) +
#     labs(fill = "", y = "Count", x = "Regione") +
#     theme_minimal() +
#     theme(legend.position ="bottom",
#           axis.text.x = element_text(angle=90),
#           text = element_text(size = 20))
#   
#   ggsave('../../Apps/Overleaf/Daughters/00_tabfig/clean/histo_info_by_region.pdf', 
#          width = 20, height = 15,
#          units = "cm")
#   
#   # Intercoder Reliability
#   
#   data2 = readRDS('02_data/03_data_clean/coder_data_FINAL_ANONYM.RDS')
#   
#   inter = data2[[1]]
#   inter[3:5] = lapply(inter[3:5],function(x)paste0(round(100*x,2),'\\%'))
#   colnames(inter) = c('Coder Pair', 'N. Tasks','Match (Treatment)',
#                       'Match (Any Kids)','Match (N. Kids)')
#   
#   sink(file='../../Apps/Overleaf/Daughters/00_tabfig/clean/intercoder_reliability.txt')
#   print(xtable(inter,caption = 'Intercoder Reliability',
#                label = 'inter_reliable'),
#         include.rownames=F)
#   sink()
#   
#   # Exclude first round
#   data3 = readRDS('02_data/03_data_clean/coder_data_no1R_FINAL_ANONYM.RDS')
#   
#   data3[3:5] = lapply(data3[3:5],function(x)paste0(round(100*x,2),'\\%'))
#   colnames(data3) = c('Coder Pair', 'N. Tasks','Match (Treatment)',
#                       'Match (Any Kids)','Match (N. Kids)')
#   
#   sink(file='../../Apps/Overleaf/Daughters/00_tabfig/clean/intercoder_reliability_no1R.txt')
#   print(xtable(data3,caption = 'Intercoder Reliability (Excluded 1st Round)',
#                label = 'inter_reliable_no1R'),
#         include.rownames=F)
#   sink()
#   
#   # Intracoder Reliability
#   
#   intra = data2[[2]]
#   intra[3:5] = lapply(intra[3:5],function(x)paste0(round(100*x,2),'\\%'))
#   colnames(intra) = c('Coder', 'N. Tasks','Match (Treatment)',
#                       'Match (Any Kids)','Match (N. Kids)')
#   
#   sink(file='../../Apps/Overleaf/Daughters/00_tabfig/clean/intracoder_reliability.txt')
#   print(xtable(intra,
#                caption = 'Intracoder Reliability',
#                label = 'intra_reliable'),
#         include.rownames=F)
#   sink()
#   
#   # Predictors of Coding Mismatch
#   
#   m1 = glm(match_treat ~ ra_pair+round + num_results + pop+win_margin+sur_urb+sin_edu+sin_age+ 
#              sin_female+sin_samepob+sin_left+sin_right + 
#              sin_civica+south,
#            family='binomial',
#            data1)
#   m2 = glm(match_treat ~ ra_pair+round + num_results + pop+win_margin+sur_urb+sin_edu+sin_age+ 
#              sin_female+sin_samepob+sin_left+sin_right + 
#              sin_civica+south+as.factor(regione),
#            family='binomial',
#            data1)
#   m3 = glm(match_treat ~ ra_pair+round + num_results + pop+win_margin+sur_urb+sin_edu+sin_age+ 
#              sin_female+sin_samepob+sin_left+sin_right + 
#              sin_civica+south+as.factor(regione)+as.factor(year_last_el),
#            family='binomial',
#            data1)
#   
#   stargazer(m1,m2,m3,
#             title = 'Predictors of Coders Disagreement',
#             dep.var.caption = '',
#             dep.var.labels = c('Coder Disagreement'),
#             keep = c('ra_pair','round','num_results','pop','win_margin',
#                      'sur_urb','sin_edu','sin_age','sin_female','sin_samepob',
#                      'sin_left','sin_right','sin_civica','south'),
#             order = c('ra_pair','round','num_results','pop','win_margin',
#                      'sur_urb','sin_edu','sin_age','sin_female','sin_samepob',
#                      'sin_left','sin_right','sin_civica','south'),
#             covariate.labels = c('Coder Pair 1','Coder Pair 2',
#                                  'Coding Round','N. Links Found',
#                                  'Population','Win Margin','Urban Surface',
#                                  'Mayor Edu','Mayor Age','Mayor Female',
#                                  'Native Mayor','Left-Wing Mayor','Right-Wing Mayor',
#                                  'Local List Mayor','South'),
#             keep.stat = c('n'),
#             add.lines = list(c("FE:",'No','Region','Region/Year')),
#             omit = 'Constant',
#             star.cutoffs = c(0.05, 0.01, 0.001),
#             no.space = T,
#             label = 'coder_disagreement_preds',
#             out = '../../Apps/Overleaf/Daughters/00_tabfig/clean/coder_disagreement_preds.tex')
#   
#   # Robustness of main results to coders
#   
#   data_male$ra_2 = as.factor(as.numeric(factor(data_male$ra)))
#   
