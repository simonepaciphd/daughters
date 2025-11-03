# Project: The Mayor's Daughter
# File: Data Cleaning 
# Authors: Beatrice Montano, Simone Paci, and Chiara Superti  
# Last updated: 2024.03

# Housekeeping -----------------------------------------------------------------

  ## Packages ---------------------------------------------------------------------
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
                 stringr,
                 ineq)
  
  ## Clear ------------------------------------------------------------------------
  rm(list=ls())
  
  ## Set seed ---------------------------------------------------------------------
  set.seed(1963) 


# COLLECTED DATA ---------------------------------------------------------------

  ## Import all data --------------------------------------------------------------
  
  df1 <- readxl::read_excel("02_data/02_majors_coded/1_Eli.xlsx")           # we need to add those from search 2 tab after making them unique 
  df2 <- readxl::read_excel("02_data/02_majors_coded/2_Eli.xlsx")           
  df3 <- readxl::read_excel("02_data/02_majors_coded/3_Eli.xlsx")
  df4 <- readxl::read_excel("02_data/02_majors_coded/4_Eli.xlsx")
  df5 <- readxl::read_excel("02_data/02_majors_coded/1_Garret.xlsx")       # we need to add those from search 2 tab after making them unique
  df6 <- readxl::read_excel("02_data/02_majors_coded/2_Garret.xlsx")
  df7 <- readxl::read_excel("02_data/02_majors_coded/3_Garret.xlsx")
  df8 <- readxl::read_excel("02_data/02_majors_coded/4_Garret.xlsx")
  df9 <- readxl::read_excel("02_data/02_majors_coded/5_Garret.xlsx")
  df10 <- readxl::read_excel("02_data/02_majors_coded/6_Garret.xlsx")
  df11 <- readxl::read_excel("02_data/02_majors_coded/7_Garret.xlsx")
  df12 <- readxl::read_excel("02_data/02_majors_coded/1_Laura.xlsx")
  df13 <- readxl::read_excel("02_data/02_majors_coded/2_Laura.xlsx")
  df14 <- readxl::read_excel("02_data/02_majors_coded/3_Laura.xlsx")
  df15 <- readxl::read_excel("02_data/02_majors_coded/4_Laura.xlsx")
  
  df1$ra ='Eli';df1$round=1
  df2$ra ='Eli';df2$round=2
  df3$ra ='Eli';df3$round=3
  df4$ra ='Eli';df4$round=4
  df5$ra ='Garret';df5$round=1
  df6$ra ='Garret';df6$round=2
  df7$ra ='Garret';df7$round=3
  df8$ra ='Garret';df8$round=4
  df9$ra ='Garret';df9$round=5
  df10$ra ='Garret';df10$round=6
  df11$ra ='Garret';df11$round=7
  df12$ra ='Laura';df12$round=5
  df13$ra ='Laura';df13$round=6
  df14$ra ='Laura';df14$round=7
  df15$ra ='Laura';df15$round=8
  
  colnames(df1) = c("regione","provincia","comune","last_name","first_name","gender",
                    "year_el","search_term","date","num_results","num_opened",
                    paste0('link_opened',1:20),"info_found","link_used",
                    "translated","kids_mentioned","daughters_mentioned",
                    "sons_mentioned","num_kids","num_daughters",
                    "num_sons",'yob_found','comments_questions','ra','round')
  colnames(df5) = c("regione","provincia","comune","last_name","first_name","gender",
                    "year_el","search_term","date","num_results","num_opened",
                    paste0('link_opened',1:20),"info_found","link_used",
                    "translated","kids_mentioned","daughters_mentioned",
                    "sons_mentioned","num_kids","num_daughters",
                    "num_sons",'yob_found','comments_questions','ra','round')
  df1 = df1[,colnames(df1)!='yob_found']
  df5 = df5[,colnames(df5)!='yob_found']
  df1$inferred_sex = NA; df1$inferred_number = NA
  df5$inferred_sex = NA; df5$inferred_number = NA
  df1 = df1[,colnames(df2)];df5 = df5[,colnames(df2)]
  
  data = rbind(df1,df2,df3,df4,df5,df6,df7,df8,df9,df10,df11,df12,df13,df14)
  rm(list=ls()[ls()!='data'])
  
  ## Clean collected data ---------------------------------------------------------
  
  # Cleaning for bad formatting of import from xls to R (NA and 1≥*) 
    na_recode = NA # or 0?
    
    data$kids_mentioned = ifelse(is.na(data$kids_mentioned), na_recode,data$kids_mentioned)
    data$num_kids       = ifelse(is.na(data$num_kids),       na_recode,data$num_kids)
    data$num_kids       = ifelse(data$num_kids=='NA',        na_recode,data$num_kids)
    data$num_daughters  = ifelse(is.na(data$num_daughters),  na_recode,data$num_daughters)
    data$num_daughters  = ifelse(data$num_daughters=='NA',   na_recode,data$num_daughters)
    data$num_sons       = ifelse(is.na(data$num_sons),       na_recode,data$num_sons)
    data$num_sons       = ifelse(data$num_sons=='NA',   na_recode,data$num_sons)
    data$inferred_sex    = ifelse(is.na(data$inferred_sex),    na_recode,data$inferred_sex)
    data$inferred_sex    = ifelse(data$inferred_sex=='NA',     na_recode,data$inferred_sex)
    data$inferred_sex = ifelse(data$inferred_sex==9,  0,data$inferred_sex)
    data$inferred_number = ifelse(is.na(data$inferred_number), na_recode,data$inferred_number)
    data$inferred_number = ifelse(data$inferred_number=='NA',  na_recode,data$inferred_number)
    data$inferred_number = ifelse(data$inferred_number==9,  0,data$inferred_number)
    
  # Clean Coding 
    
    table(data$info_found, useNA = "always" )
    
    # differences in coding instructions between rounds, make then all the same:  
    table(data$info_found, data$num_kids, useNA = "always" )
    data$num_kids = ifelse(data$info_found==0, 0, data$num_kids)
    
    # code sons = 2 if there are "figli" but no other info (also recodes "1≥*" as NA)
    data$num_sons = ifelse(is.na(as.numeric(data$num_sons)) & data$num_kids > 0 , 2, data$num_sons) 
    
    # code treatment variable
    data$treat = ifelse(data$num_kids==0,'No Kids',ifelse(data$num_daughters>0,1,
                                                        ifelse(is.na(data$num_daughters),0,0)))
  
    # generate new variable needed for graphs
    data$any_kids = ifelse(data$num_kids>0,1,0)
    table(data$any_kids, data$num_kids, useNA = "always" )
    
  # Clean to prepare for matching with municipal-year level dataset 
    
    colnames(data)[colnames(data)=='comune'] = 'mun'
    colnames(data)[colnames(data)=='year_el'] = 'year_last_el'
    data$mun = tolower(data$mun)
    data$sin_name = tolower(paste(data$first_name,data$last_name,sep = ' '))
  

  ## Coder Comparison -------------------------------------------------------------

  # General comparisons btw RAs
  reliable_ras = data %>% group_by(ra) %>% summarise(
    number_tasks = n(),
    links_found = mean(as.numeric(num_results),na.rm=T),
    links_opened = mean(as.numeric(num_opened),na.rm=T),
    info_found = mean(info_found,na.rm=T),
    inferred_number = mean(as.numeric(inferred_number),na.rm=T),
    inferred_sex = mean(as.numeric(inferred_sex),na.rm=T),
    num_kids = mean(as.numeric(num_kids),na.rm=T),
    num_daughters = mean(as.numeric(num_daughters),na.rm=T),
    num_sons = mean(as.numeric(num_sons),na.rm=T)
  )
  
  # General comparison by round
  reliable_rounds = data %>% group_by(round) %>% summarise(
    number_tasks = n(),
    links_found = mean(as.numeric(num_results),na.rm=T),
    links_opened = mean(as.numeric(num_opened),na.rm=T),
    info_found = mean(info_found,na.rm=T),
    inferred_number = mean(as.numeric(inferred_number),na.rm=T),
    inferred_sex = mean(as.numeric(inferred_sex),na.rm=T),
    num_kids = mean(as.numeric(num_kids),na.rm=T),
    num_daughters = mean(as.numeric(num_daughters),na.rm=T),
    num_sons = mean(as.numeric(num_sons),na.rm=T)
  )

  ## Coder Reliability ------------------------------------------------------------

    ### INTRAcoder reliability -----------------------------------------------------
    
    df = data[duplicated(data[,c('mun','sin_name','ra')]),]
    
    reliable_intra = df %>% group_by(mun,sin_name,ra) %>% summarise(
        match_treat = ifelse(length(unique(treat))==1,1,0),
        match_num_kids = ifelse(length(unique(num_kids))==1,1,0),
        match_any_kids = ifelse(length(unique(any_kids))==1,1,0)) %>%
        ungroup() %>%
        group_by(ra) %>% summarise(
          n = n(),
          match_treat = sum(match_treat)/n,
          match_num_kids = sum(match_num_kids)/n,
          match_any_kids = sum(match_any_kids)/n)
      
    
    ### INTERcoder reliability -----------------------------------------------------
    
    # Choose between the double coded ones ---------------------------------------
    
    # if double-coded by same RA keep higher num_kids
    
    data = data %>%                      
      group_by(mun, sin_name, ra) %>%
      arrange(desc(num_kids)) %>%
      slice(1) %>%
      ungroup()
      
      vars = c('mun','last_name','first_name', 
               'num_kids','num_daughters','num_sons','treat','any_kids',
               'link_used','inferred_sex','inferred_number','comments_questions','round')
      
      data_eli = data[data$ra=='Eli',]
      data_eli = data_eli[,vars]
      data_eli = data_eli[!duplicated(data_eli[,c('mun','last_name','first_name')]),]
      n = which(!(colnames(data_eli)%in% c('mun','last_name','first_name')))
      colnames(data_eli)[n] = paste(colnames(data_eli)[n],'eli',sep='_')
      
      data_garret = data[data$ra=='Garret',]
      data_garret = data_garret[,vars]
      data_garret = data_garret[!duplicated(data_garret[,c('mun','last_name','first_name')]),]
      n = which(!(colnames(data_garret)%in% c('mun','last_name','first_name')))
      colnames(data_garret)[n] = paste(colnames(data_garret)[n],'garret',sep='_')
      
      data_laura = data[data$ra=='Laura',]
      data_laura = data_laura[,vars]
      data_laura = data_laura[!duplicated(data_laura[,c('mun','last_name','first_name')]),]
      n = which(!(colnames(data_laura)%in% c('mun','last_name','first_name')))
      colnames(data_laura)[n] = paste(colnames(data_laura)[n],'laura',sep='_')
      data_laura$num_daughters_laura = ifelse(is.na(data_laura$num_daughters_laura),0,data_laura$num_daughters_laura)
      data_laura$num_sons_laura = ifelse(is.na(data_laura$num_sons_laura),0,data_laura$num_sons_laura)
      
      data_match1 = merge(data_eli,data_garret)
      data_match2 = merge(data_laura,data_garret)
      data_match3 = merge(data_eli,data_laura)
      
      data_match1$ra_pair = 'eli_garret'
      data_match2$ra_pair = 'laura_garret'
      data_match3$ra_pair = 'eli_laura'
      
      data_match1$match_treat = ifelse(data_match1$treat_eli==data_match1$treat_garret,1,0)
      data_match2$match_treat = ifelse(data_match2$treat_laura==data_match2$treat_garret,1,0)
      data_match3$match_treat = ifelse(data_match3$treat_eli==data_match3$treat_laura,1,0)
      
      data_match1$match_num_kids = ifelse(data_match1$num_kids_eli==data_match1$num_kids_garret,1,0)
      data_match2$match_num_kids = ifelse(data_match2$num_kids_laura==data_match2$num_kids_garret,1,0)
      data_match3$match_num_kids = ifelse(data_match3$num_kids_eli==data_match3$num_kids_laura,1,0)
      
      data_match1$match_any_kids = ifelse(data_match1$any_kids_eli==data_match1$any_kids_garret,1,0)
      data_match2$match_any_kids = ifelse(data_match2$any_kids_laura==data_match2$any_kids_garret,1,0)
      data_match3$match_any_kids = ifelse(data_match3$any_kids_eli==data_match3$any_kids_laura,1,0)
      
      data_match1$match_t = ifelse(data_match1$num_kids_eli==data_match1$num_kids_garret &
                                   data_match1$num_daughters_eli==data_match1$num_daughters_garret &
                                   data_match1$num_sons_eli==data_match1$num_sons_garret,1,0)
      data_match2$match_t = ifelse(data_match2$num_kids_laura==data_match2$num_kids_garret &
                                   data_match2$num_daughters_laura==data_match2$num_daughters_garret &
                                   data_match2$num_sons_laura==data_match2$num_sons_garret,1,0)
      data_match3$match_t = ifelse(data_match3$num_kids_laura==data_match3$num_kids_eli &
                                   data_match3$num_daughters_laura==data_match3$num_daughters_eli &
                                   data_match3$num_sons_laura==data_match3$num_sons_eli,1,0)
      
      reliable_inter = data.frame(
        pair = c('Eli-Garret','Laura-Garret','Eli-Laura'),
        n = c(nrow(data_match1),nrow(data_match2),nrow(data_match3)),
        match_treat = c(sum(data_match1$match_treat,na.rm=T)/nrow(data_match1),
                        sum(data_match2$match_treat,na.rm=T)/nrow(data_match2),
                        sum(data_match3$match_treat,na.rm=T)/nrow(data_match3)),
        match_any_kids = c(sum(data_match1$match_any_kids,na.rm=T)/nrow(data_match1),
                        sum(data_match2$match_any_kids,na.rm=T)/nrow(data_match2),
                        sum(data_match3$match_any_kids,na.rm=T)/nrow(data_match3)),
        match_num_kids = c(sum(data_match1$match_num_kids,na.rm=T)/nrow(data_match1),
                           sum(data_match2$match_num_kids,na.rm=T)/nrow(data_match2),
                           sum(data_match3$match_num_kids,na.rm=T)/nrow(data_match3))
      )
      
      
      ### DTA: coder_data_FINAL & coder_data_no1R_FINAL ----------------------------
      
      # All rounds
      df = list(reliable_inter,reliable_intra)
      saveRDS(df,'02_data/03_data_clean/coder_data_FINAL.RDS')
      
      # Exclude round 1
      reliable_inter_no1 = data.frame(
        pair = c('Eli-Garret','Laura-Garret','Eli-Laura'),
        n = c(nrow(data_match1[data_match1$round_eli!=1 & data_match1$round_garret!=1,]),
              nrow(data_match2[data_match2$round_laura!=1 & data_match2$round_garret!=1,]),
              nrow(data_match3[data_match3$round_laura!=1 & data_match3$round_eli!=1,])),
        match_treat = c(sum(data_match1[data_match1$round_eli!=1 & data_match1$round_garret!=1,]$match_treat,na.rm=T)/nrow(data_match1[data_match1$round_eli!=1 & data_match1$round_garret!=1,]),
                        sum(data_match2[data_match2$round_laura!=1 & data_match2$round_garret!=1,]$match_treat,na.rm=T)/nrow(data_match2[data_match2$round_laura!=1 & data_match2$round_garret!=1,]),
                        sum(data_match3[data_match3$round_laura!=1 & data_match3$round_eli!=1,]$match_treat,na.rm=T)/nrow(data_match3[data_match3$round_laura!=1 & data_match3$round_eli!=1,])),
        match_any_kids = c(sum(data_match1[data_match1$round_eli!=1 & data_match1$round_garret!=1,]$match_any_kids,na.rm=T)/nrow(data_match1[data_match1$round_eli!=1 & data_match1$round_garret!=1,]),
                           sum(data_match2[data_match2$round_laura!=1 & data_match2$round_garret!=1,]$match_any_kids,na.rm=T)/nrow(data_match2[data_match2$round_laura!=1 & data_match2$round_garret!=1,]),
                           sum(data_match3[data_match3$round_laura!=1 & data_match3$round_eli!=1,]$match_any_kids,na.rm=T)/nrow(data_match3[data_match3$round_laura!=1 & data_match3$round_eli!=1,])),
        match_num_kids = c(sum(data_match1[data_match1$round_eli!=1 & data_match1$round_garret!=1,]$match_num_kids,na.rm=T)/nrow(data_match1[data_match1$round_eli!=1 & data_match1$round_garret!=1,]),
                           sum(data_match2[data_match2$round_laura!=1 & data_match2$round_garret!=1,]$match_num_kids,na.rm=T)/nrow(data_match2[data_match2$round_laura!=1 & data_match2$round_garret!=1,]),
                           sum(data_match3[data_match3$round_laura!=1 & data_match3$round_eli!=1,]$match_num_kids,na.rm=T)/nrow(data_match3[data_match3$round_laura!=1 & data_match3$round_eli!=1,]))
      )
      saveRDS(reliable_inter_no1,'02_data/03_data_clean/coder_data_no1R_FINAL.RDS')
  
  
      ### Export DTA with mismatch for extra coding --------------------------------
      
      colnames(data_match1) = gsub('eli','1',colnames(data_match1))
      colnames(data_match1) = gsub('garret','2',colnames(data_match1))
      colnames(data_match2) = gsub('laura','1',colnames(data_match2))
      colnames(data_match2) = gsub('garret','2',colnames(data_match2))
      colnames(data_match3) = gsub('eli','1',colnames(data_match3))
      colnames(data_match3) = gsub('laura','2',colnames(data_match3))
      
      data_match = rbind(data_match1,data_match2,data_match3)
      data_match[is.na(data_match)]='NA'
      
      # data_mismatch = data_match[data_match$match_t==0,]
      # data_mismatch = data_mismatch[!duplicated(data_mismatch[,1:3]),]
      # 
      # data_mismatch = left_join(data_mismatch,data)
      # data_mismatch = data_mismatch[!duplicated(data_mismatch[,1:3]),]
      # 
      # data_mismatch = data_mismatch[,c("regione","provincia","mun","last_name","first_name","gender",
      #                                   "year_last_el","search_term","date","num_results","num_opened",
      #                                   paste0('link_opened',1:20),"info_found","link_used",
      #                                   "translated","kids_mentioned","daughters_mentioned",
      #                                   "sons_mentioned","num_kids","num_daughters",
      #                                   "num_sons",'comments_questions')]
      # data_mismatch[,9:41] = NA
      # write.csv(data_mismatch,'02_data/01_majors_samples/sindaci_to_recode.csv')

# MERGE MAIN TWO DATASETS ------------------------------------------------------

  ## Import data collected with information at the mayor level -----------------
  
  data = left_join(data,data_match[,c('mun','last_name','first_name','match_treat','ra_pair')])
  data$match_treat = as.numeric(data$match_treat)
  
  rm(list=ls()[ls()!='data'])
  

    ### Cleaning of the mayor level variables needed for this paper ------------
    
    data$num_daughters = as.numeric(data$num_daughters)
    data$num_sons = as.numeric(data$num_sons)
    data$num_kids = as.numeric(data$num_kids)
    
    data$mayor_has_kids = ifelse(data$num_kids>0,1,0)
    data$mayor_has_daugh = ifelse(data$num_daughters>0,1,0)
    
    # make treatment var only 1, 0 or NA
    data$treat = ifelse(is.na(data$mayor_has_kids)|
                          data$mayor_has_kids==0,NA,
                        as.numeric(data$mayor_has_daugh))
    
    data$prob_daughter = ifelse(data$num_kids==0,0,1-(0.5^data$num_kids))
    data$ipw = ifelse(data$treat==1,1/data$prob_daughter,
                     1/(1-data$prob_daughter))
    
    
   ## Choose between the double coded ones ---------------------------------------
    
    # if double-coded & no agreement, choose Laura or select one that finds more children
    ## seems like if double-coded we keep latest round and that's it.  
    
    data$double_coded = 0
    
    data[duplicated(data[,c('mun', 'sin_name')]),'double_coded'] = 1
    
    data <- data %>%
      group_by(sin_name,mun) %>%  # <-- change to your unit ID
      mutate(
        # agreement within the double-coded rows of this case:
        no_agreement = if_else(
          sum(double_coded == 1) > 1,
          n_distinct(num_kids[double_coded == 1], na.rm = TRUE) > 1,
          FALSE
        ),
        keep = case_when(
          # keep if not double-coded
          double_coded == 0 ~ 1L,
          
          # double-coded & NO agreement: prefer Laura if present
          double_coded == 1 & no_agreement & any(ra == "Laura") ~ as.integer(ra == "Laura"),
          
          # double-coded & NO agreement & no Laura: keep the one with more kids
          double_coded == 1 & no_agreement ~ as.integer(num_kids == max(num_kids, na.rm = TRUE)),
          
          # double-coded & agreement: if Laura present, keep Laura
          double_coded == 1 & !no_agreement & any(ra == "Laura") ~ as.integer(ra == "Laura"),
          
          # double-coded & agreement & no Laura: keep the first row arbitrarily
          double_coded == 1 & !no_agreement ~ as.integer(row_number() == 1L),
          
          TRUE ~ 0L
        )
      ) %>%
      ungroup()
    
    
    data = data %>%                      
      group_by(mun, sin_name) %>%
      arrange(desc(keep)) %>%
      slice(1) %>%
      ungroup()
    
# INFO WRITTEN IN THE PAPER ABOUT RA DATA COLLECTION! ----------------------
    
    # 1341 diffent mayors  (a few appear twice but whatever)
    length(unique(data$sin_name))
    
        # for how many mayors did we find any information?
        table(data$info_found, useNA = "always") #493
        paste0(round((table(data$info_found)[2]/length(unique(data$sin_name))),2)) #"0.37"

        # of those, how many have kids?  98% makes sense since those are articles about their kids
        table(data$mayor_has_kids, useNA = "always")
        paste0(round((table(data$mayor_has_kids)[2]/table(data$info_found)[2]),2)) #"0.98" 
        
        table(data$num_kids, useNA = "always")
        table(data$num_daughters, useNA = "always")
        
        # of those whom we found info for, how many have at least one daughter?  98% makes sense since those are articles about their kids
        table(data$treat, useNA = "always")
        paste0(round((table(data$treat)[2]/table(data$info_found)[2]),2)) #"0.52" 
        
    # how many municipalities is those? in how many years?
    length(unique(data$mun))  # 782
    table(data$year_last_el)  # 2008-2018
    
      # for how many municipalities did we find any information?
      length(unique(data$mun[data$info_found==1]))  # 394
      paste0(round((length(unique(data$mun[data$info_found==1]))/length(unique(data$mun))),2)) #"0.5"
    
 
    
  ## Import admin data at the municipality level -------------------------------

    mun = readRDS('02_data/Other Data/data_mun_year.RDS')
      
      # needs: install.packages("ineq")
      library(ineq)
      
      # Weighted Gini for grouped data (x = class means, w = shares or counts)
      weighted_gini <- function(x, w) {
        ok <- is.finite(x) & is.finite(w) & w > 0
        x <- x[ok]; w <- w[ok]
        if (!length(x)) return(NA_real_)
        ord <- order(x); x <- x[ord]; w <- w[ord]
        W  <- sum(w)
        wx <- x * w
        mu <- sum(wx) / W
        if (!is.finite(mu) || mu == 0) return(NA_real_)
        
        cw   <- cumsum(w) / W                             # cumulative population share
        cwx  <- cumsum(wx) / (W * mu)                     # cumulative income share
        cw0  <- c(0, cw); cwx0 <- c(0, cwx)
        1 - sum( (cwx0[-1] + cwx0[-length(cwx0)]) * diff(cw0) )
      }
      
      # 1) Identify your taxpayer count columns (adjust the regex if needed)
      tax_cols <- grep("^n_tax[0-7]", names(mun), value = TRUE)
      
      # 2) Helpers to parse income bounds from column names like:
      #    n_tax_0_15k, n_tax_15k_28k, n_tax_55k_75k, n_tax_over_75k
      parse_bounds <- function(colname) {
        # normalize
        s <- tolower(gsub(",", "", colname))
        s <- gsub("k", "000", s)      # turn "75k" into "75000"
        s <- gsub("[^0-9_]", "_", s)  # keep digits/underscores only
        
        # cases: ..._0_15000 ; ..._15000_28000 ; ..._over_75000 (becomes ..._75000)
        nums <- as.numeric(unlist(regmatches(s, gregexpr("\\d+", s))))
        if (length(nums) >= 2) {
          lower <- nums[length(nums)-1]
          upper <- nums[length(nums)]
        } else if (length(nums) == 1) {
          lower <- nums[1]
          upper <- NA_real_           # open-ended top bin
        } else {
          lower <- NA_real_
          upper <- NA_real_
        }
        c(lower, upper)
      }
      
      bounds_mat <- t(vapply(tax_cols, parse_bounds, FUN.VALUE = numeric(2)))
      colnames(bounds_mat) <- c("lower","upper")
      rownames(bounds_mat) <- tax_cols
      
      # sanity: ensure brackets are ordered by lower bound
      ord <- order(bounds_mat[, "lower"], na.last = TRUE)
      tax_cols  <- tax_cols[ord]
      bounds_mat <- bounds_mat[ord, , drop = FALSE]
      
      # 3) Build base class means: midpoint for closed bins; provisional for open-ended top
      
      income_means_vec <- c(
        0,      # ≤0
        5000,   # 0–10k
        12500,  # 10–15k
        20500,  # 15–26k
        40500,  # 26–55k
        65000,  # 55–75k
        97500,  # 75–120k
        250000  # >120k (adjust/calibrate if needed)
      )
      
      mun$average_income <- mun$tax_av
      
      mun$ineq <- vapply(seq_len(nrow(mun)), function(i) {
        counts <- as.numeric(mun[i, tax_cols])
        if (all(is.na(counts)) || sum(counts, na.rm = TRUE) == 0) return(NA_real_)
        
        w <- counts / sum(counts, na.rm = TRUE)       # population shares
        means <- income_means_vec                     # class means from earlier code
        
        # Calibrate open-ended top bin (if present) so weighted mean hits mun$average_income
        top_idx <- which(is.na(bounds_mat[, "upper"]))
        if (length(top_idx) == 1 && !is.na(mun$average_income[i])) {
          p_top <- w[top_idx]
          if (!is.na(p_top) && p_top > 0) {
            target_mean   <- mun$average_income[i]
            other_contrib <- sum(w[-top_idx] * means[-top_idx], na.rm = TRUE)
            m_top <- (target_mean - other_contrib) / p_top
            top_lower <- bounds_mat[top_idx, "lower"]
            if (is.finite(m_top) && m_top > max(1.01 * top_lower, top_lower + 1)) {
              means[top_idx] <- m_top
            }
          }
        }
        
        weighted_gini(means, w)
      }, numeric(1))
      
    
    ### Keep only vars we need in this paper -----------------------------------
    
    mun = mun[,c('mun', "year", "cod_istat", "regione", 'prov',"cod_cat", 
                 paste0('exp_',c('tot','soc_infants','soc_elder','soc','edu',
                                 'amm','tec','tax','terr','pol','sport')),
                 "pop", "zona_reg", "sur_urb", "length_roads_ext","length_roads_int",
                 'irpef_av','n_tax0','scelte_soc_p','average_income','ineq',
                 'sin_name',"win_margin",'bal', "sin_col_pol","sin_edu", "sin_age", 
                 "sin_female", "sin_samepob",'sin_inc','sin_job', 'years_since_el', "year_last_el",
                 'council_female','council_age','council_edu', 'council_samepob')]

    # sum(is.na(mun))
    
    ### Cleaning of the municipality level variables needed for this paper -----
    
    # Covars
    mun$sin_left = as.numeric(mun$sin_col_pol=='left')
    mun$sin_right = as.numeric(mun$sin_col_pol=='right')
    mun$sin_civica = as.numeric(mun$sin_col_pol=='civica')
    mun$south = as.numeric(mun$zona_reg=='Centro-Sud')
    
    # Outcomes
    mun$exp_soc_infants_p = mun$exp_soc_infants/mun$exp_tot
      mun$exp_soc_infants_p[which(mun$exp_tot == 0)] <- NA
      
      table(is.na(mun$exp_soc_infants_p))
      mun$exp_soc_infants_p[which(mun$exp_tot <= mun$exp_soc_infants)] <- NA
    
    mun$exp_soc_elder_p   = mun$exp_soc_elder/mun$exp_tot
      mun$exp_soc_elder_p[which(mun$exp_tot == 0)] <- NA
    
      table(is.na(mun$exp_soc_elder_p))
      mun$exp_soc_elder_p[which(mun$exp_tot <= mun$exp_soc_elder)] <- NA
    
    mun$exp_prowomen = mun$exp_soc_infants+mun$exp_soc_elder
    mun$exp_prowomen_p    = ((mun$exp_soc_infants+mun$exp_soc_elder)/mun$exp_tot)
      mun$exp_prowomen_p[which(mun$exp_tot == 0)] <- NA
      
      
      mun[which(mun$exp_tot <= mun$exp_soc_infants),]$exp_soc_infants_p = NA
      mun[which(mun$exp_tot <= mun$exp_soc_elder),]$exp_soc_elder_p = NA
      mun[which(mun$exp_tot <= mun$exp_prowomen),]$exp_prowomen_p = NA
      
    
      table(is.na(mun$exp_prowomen_p))
      
    ### Cleaning of the mayor level variables needed for this paper ------------
    
    # mun = mun %>% group_by(mun, year_last_el) %>%
    #   mutate(
    #   )

    # mun = mun %>% mutate(
    #   sin_younger = ifelse(sin_age > lag(rolling_median_age, 
    #                                      default = first(sin_age)), 0, 1),
    #   sin_more_edu = ifelse(sin_edu > lag(rolling_median_edu, 
    #                                       default = first(sin_edu)), 0, 1)
    # )
    
  
     ## Merge collected + admin at the mayor_year level --------------------------------
  
    # Fix municipality name mismatch
    data$mun = gsub('capaccio paestum','capaccio',data$mun)
    data$mun = gsub("cassano all'ionio",'cassano allo ionio',data$mun)
    data$mun = gsub('ceglie messapica','ceglie messapico',data$mun)
    data$mun = gsub('^dro',"dro'",data$mun)
    data$mun = gsub('jesolo','iesolo',data$mun)
    data$mun = gsub('lonato del garda','lonato',data$mun)
    data$mun = gsub('negrar di valpolicella','negrar',data$mun)
    data$mun = gsub('venaria reale','venaria',data$mun)
    mun$mun = gsub('civitacastellana','civita castellana',mun$mun)
    mun$mun = gsub('sannicandro garganico','san nicandro garganico',mun$mun)
    mun$mun = gsub('san remo','sanremo',mun$mun)

    # A. add to municipality level admin data the mayor level collected data
    mun = left_join(mun,
                    data[,c('mun','sin_name','info_found', 'num_daughters','num_sons','num_kids',
                            'mayor_has_kids', 'mayor_has_daugh', 'treat', 'prob_daughter', 'ipw',
                            'round','ra')])
    # missing 10 matches of mun name (Trentino):
      # sum(data$mun %in% unique(mun$mun)) 
      # data[!(data$mun %in% mun$mun),]$mun 
    
    ## Add gpt Data Collection ---------------------------------------------------
    
    # GPT Double coding
    
    gpt_double = readRDS('02_data/02_majors_coded/gpt_double_coded/daughters_GPT_final.RDS')

    gpt_double = gpt_double %>%  filter(info_found==1 & confidence==100) %>%                    
      group_by(name_mayor,town) %>%
      arrange(desc(number_kids)) %>%
      slice(1) %>%
      ungroup()
    
    # GPT New coding
    
    gpt_1 = readRDS('02_data/02_majors_coded/new_gpt_data/links_processed_validated_pt1.RDS')
    
    gpt_1 = gpt_1 %>%                      
      group_by(name_mayor,town) %>%
      arrange(desc(number_daughters),desc(number_kids)) %>%
      slice(1) %>%
      ungroup()
    
    gpt = rbind(gpt_1[,colnames(gpt_1) %in% colnames(gpt_double)],
                gpt_double[,colnames(gpt_double) %in% colnames(gpt_1)])
    
    gpt = gpt[!duplicated(gpt[,c('name_mayor','town')]),] # just to check
    
    gpt$number_kids = ifelse(gpt$number_daughters>0 & is.na(gpt$number_kids),
                             gpt$number_daughters,gpt$number_kids)
    
    # import only treat
    gpt$number_daughters = ifelse(is.na(gpt$number_daughters),0,gpt$number_daughters)
    
    gpt$treat_gpt = ifelse(is.na(gpt$number_kids),NA,
                       ifelse(gpt$number_daughters>0,1,0))
    
    colnames(gpt) = gsub('name_mayor','sin_name',colnames(gpt))
    colnames(gpt) = gsub('town','mun',colnames(gpt))
    gpt$num_kids_gpt = gpt$number_kids
    gpt$num_daughters_gpt = gpt$number_daughters
    gpt$info_found_gpt = gpt$info_found
    gpt$has_kids_gpt = gpt$has_kids
    
    table(gpt$treat_gpt, useNA = "always")
    table(gpt$num_daughters_gpt>0, useNA = "always")
    table(gpt$num_kids_gpt>0, useNA = "always")
    
    # how many were found by ChatGPT?
    nrow(gpt) #597
    nrow(gpt_1) # 272
    paste0(round((nrow(gpt_1)/nrow(gpt)),2))      # "0.46" of which are new information 
    nrow(gpt_double) #325
    paste0(round((nrow(gpt_double)/nrow(gpt)),2)) # "0.54" of which are double-coded information

    # how many of the new ones have kids? 99%
    paste0(round((table(gpt_1$has_kids)[2]/nrow(gpt_1)),2))       
    
    mun = left_join(mun,gpt[,c('sin_name','mun','treat_gpt',
                               'num_daughters_gpt','num_kids_gpt',
                               'info_found_gpt', 'has_kids_gpt')])
    
    # Input GPT  into main  for municipality data 
    
    ## IF FROM A DIFFERENT SAMPLE FROM THE RAS
    mun$treat_human_coders = mun$treat
    mun$num_kids_human = mun$num_kids
    mun$num_daughters_human = mun$num_daughters

    mun$treat = ifelse(is.na(mun$treat),mun$treat_gpt,mun$treat)
    mun$num_kids = ifelse(is.na(mun$num_kids),mun$num_kids_gpt,mun$num_kids)
    mun$num_daughters = ifelse(is.na(mun$num_daughters),mun$num_daughters_gpt,mun$num_daughters)
    
      # check
      table(mun$treat_human_coders, mun$treat_gpt, useNA= "always")
      table(mun$treat, mun$treat_gpt, useNA= "always")
      
      table(mun$num_kids_human, mun$num_kids_gpt, useNA= "always")
      table(mun$num_kids, mun$num_kids_gpt, useNA= "always")
      
      table(mun$num_daughters_human, mun$num_daughters_gpt, useNA= "always")
      table(mun$num_daughters, mun$num_daughters_gpt, useNA= "always")
      
   # ## IF NOT FOUND BY THE RAS BUT FOUND BY GPT // changes nothing. 
   #
   # THIS WAS THE PROBLEM!!
   #  
   #  mun$treat1 = ifelse( is.na(mun$info_found) | mun$info_found==0 ,mun$treat_gpt, mun$treat)
   #  mun$num_kids1 = ifelse( is.na(mun$info_found) | mun$info_found==0 ,mun$num_kids_gpt,mun$num_kids)
   #  mun$num_daughters1 = ifelse( is.na(mun$info_found) | mun$info_found==0,mun$num_daughters_gpt,mun$num_daughters)
 
       # clean
    mun$mayor_has_kids = as.numeric(mun$num_kids>0)
    
    
    # Check
    
    table(mun$treat, useNA = "always")
    table(mun$num_daughters>0, useNA = "always")
    table(mun$num_kids, useNA = "always")
    table(mun$mayor_has_kids, useNA = "always")
    
    # Reasons for no perfect match
    # !is.na(mun$num_kids)>!is.na(mun$treat) bc of num_kids==0
    # !is.na(mun$treat)>!is.na(mun$num_daughters) bc of num_daughters==NA & assume male
    

# ADDITIONAL DATA SOURCES ------------------------------------------------------    
    
    ### Elezione camera 79 -----------------------------------------------------
    
      cam79 = read.csv('02_data/Other Data/camera79.txt',sep=';')
      cam79 = cam79[cam79$LISTA=='PCI',]
      cam79$mun = tolower(cam79$COMUNE)
      cam79$vote_pci = cam79$VOTI_LISTA/cam79$VOTANTI
      
      cam79 = cam79[!duplicated(cam79$mun),]
      
      mun = left_join(mun,cam79[,c('mun','vote_pci')])
  
    ### Referendum Data (1974: Divorzio) ---------------------------------------
  
      ref74 = read.csv('02_data/Other Data/referendum74.txt',sep=';')
      ref74$regione = tolower(ref74$REGIONE)
      ref74$mun = tolower(iconv(ref74$COMUNE,"WINDOWS-1252","UTF-8"))
      ref74$ref74_votes_t = as.numeric(ref74$ELETTORI)
      ref74$ref74_votes_cast = as.numeric(ref74$VOTANTI)
      ref74$ref74_votes_yes = as.numeric(ref74$NUMVOTISI)
      ref74$ref74_votes_blank = as.numeric(ref74$SCHEDE_BIANCHE)
      ref74$regione = ifelse(ref74$regione == "valle d'aosta","valle d'aosta/vallée d'aoste",
                             ifelse(ref74$regione == "trentino-alto adige",
                                    "trentino-alto adige/südtirol",
                                    ref74$regione))
      
      sum(ref74$mun %in% mun$mun)
      # ref74 = ref74[!duplicated(cam79$mun),]
      mun = left_join(mun,ref74[,c('mun','regione','ref74_votes_t','ref74_votes_cast','ref74_votes_yes','ref74_votes_blank')])
  
    ### Referendum Data (1981: Aborto) -----------------------------------------
  
      ref81 = read.csv('02_data/Other Data/referendum81.txt',sep=';')
      ref81$quesito = ifelse(ref81$QUESITO=='Ergastolo','ergastolo',
                             ifelse(ref81$QUESITO=='Ordine pubblico','ord_pubblico',
                                    ifelse(ref81$QUESITO=="Porto d'armi",'porto_armi',
                                           ifelse(ref81$QUESITO=='Interruzione gravidanza (Proposta radicale)',
                                                  'aborto_radicale','aborto_vita'))))
      colnames(ref81)[colnames(ref81)=='ELETTORI'] = 'ref81_votes_t'
      colnames(ref81)[colnames(ref81)=='VOTANTI'] = 'ref81_votes_cast'
      colnames(ref81)[colnames(ref81)=='NUMVOTISI'] = 'ref81_votes_yes'
      colnames(ref81)[colnames(ref81)=='SCHEDE_BIANCHE'] = 'ref81_votes_blank'
      ref81$mun = tolower(iconv(ref81$COMUNE,"WINDOWS-1252","UTF-8"))
      ref81$regione = tolower(ref81$REGIONE)
      ref81$regione = ifelse(ref81$regione == "valle d'aosta","valle d'aosta/vallée d'aoste",
                             ifelse(ref81$regione == "trentino-alto adige",
                                    "trentino-alto adige/südtirol",
                                    ref81$regione))
      
      ref81 = ref81 %>%
        pivot_wider(names_from = quesito,
                    values_from = c(ref81_votes_cast,ref81_votes_yes,ref81_votes_blank)) 
      
      vars = colnames(ref81)[grepl('ref81',colnames(ref81))]
      
      ref81 = ref81 %>% 
        mutate(across(all_of(vars), ~as.numeric(gsub(',','\\.',.x)))) %>% 
        group_by(mun,regione) %>% 
        summarise_at(vars, mean, na.rm = TRUE)
      
      sum(ref81$mun %in% mun$mun)
      mun = left_join(mun,ref81[,c('mun','regione',vars)])
    
      
    ### Censimento Popolatione Istat 2001 --------------------------------------
      # istat = c()
      # 
      # for(i in 1:20){
      #   print(i)
      #   if(i<10){
      #   file = paste0('02_data/Other Data/censimenti/dati-cpa_2001/R0',i,
      #                 '_DatiCPA_2001.xls')}
      #   else{
      #     file = paste0('02_data/Other Data/censimenti/dati-cpa_2001/R',i,
      #                   '_DatiCPA_2001.xls')}
      #   df = readxl::read_excel(file)
      #   df$PRO_COM = as.character(df$PRO_COM)
      #   df = df %>% select(c(3,6:204)) %>% group_by(PRO_COM) %>% 
      #     summarise_all(~sum(.x,na.rm=T))
      #   
      #   istat = rbind(istat,df)
      #   
      # }
      # 
      # varnames = read.csv('02_data/Other Data/censimenti/dati-cpa_2001/varnames.csv')
      # 
      # colnames(istat) = paste0(varnames$varname_new,'_census01')
      # saveRDS(istat,'02_data/Other Data/censimenti/dati-cpa_2001/censimento2001.RDS')
      
      census01 = readRDS('02_data/Other Data/censimenti/dati-cpa_2001/censimento2001.RDS')
      colnames(census01)[1] = 'cod_istat'
      census01$cod_istat = as.numeric(census01$cod_istat)
      census01$pop_tot_2001 = census01$pop_tot_census01
      census01$pop_female_2001 = census01$pop_female_census01
      
      census01$housewives_p_2001 = 
        census01$pop_homemakers_census01/census01$pop_female_census01
 
      # census01$housewives_p_2001_rev = 
      #   census01$pop_homemakers_census01/census01$pop_tot_census01
      # 
      # mun_originale_censo = left_join(mun_originale,census01[c('cod_istat','pop_tot_2001',
      #                                                'pop_female_2001',
      #                                                'housewives_p_2001')])
      # 
      # summary(lm_robust( housewives_p_2001 ~  as.factor(regione) + as.factor(year),
      #                    data = mun_originale_censo, 
      #                    se_type = "stata",
      #                    clusters = mun))
      # 
         
      census01$workforce_p_2001 = 
        census01$pop_workforce_census01/census01$pop_tot_census01
      
      census01$female_workforce_p_2001 = 
        (census01$pop_workforce_census01-census01$pop_workforce_male_census01)/
        census01$pop_female_census01
      
      census01$male_workforce_p_2001 = 
        census01$pop_workforce_male_census01/census01$pop_male_census01
      
      census01$workforce_gender_gap_2001 = 
        census01$male_workforce_p_2001-census01$female_workforce_p_2001
      
      census01$degree_p_2001 = 
        census01$pop_edu_degree_census01/census01$pop_age_over6_census01
      
      census01$degree_gender_gap_2001 = 
        (census01$pop_edu_degree_male_census01/census01$pop_age_over6_male_census01)-
        (census01$pop_edu_degree_census01-census01$pop_edu_degree_male_census01)/
        (census01$pop_age_over6_census01-census01$pop_age_over6_male_census01)
      
      census01$entreprenuership_p_2001 =
        (census01$pop_work_entrepr_census01/census01$pop_workforce_census01)
      
      census01$entreprenuership_gender_gap_2001 =
        (census01$pop_work_entrepr_male_census01/census01$pop_workforce_male_census01)-
        (census01$pop_work_entrepr_census01-census01$pop_work_entrepr_male_census01)/
        (census01$pop_workforce_census01-census01$pop_workforce_male_census01)
      
      census01$pop_age_under5_male_p = census01$pop_age_under5_male_census01/census01$pop_age_under5_census01
      census01$pop_age_5_9_male_p = census01$pop_age_5_9_male_census01/census01$pop_age_5_9_census01
      census01$pop_age_10_14_male_p = census01$pop_age_10_14_male_census01/census01$pop_age_10_14_census01
      census01$pop_age_15_19_male_p = census01$pop_age_15_19_male_census01/census01$pop_age_15_19_census01
      census01$pop_age_20_24_male_p = census01$pop_age_20_24_male_census01/census01$pop_age_20_24_census01
      census01$pop_age_25_29_male_p = census01$pop_age_25_29_male_census01/census01$pop_age_25_29_census01
      census01$pop_age_30_34_male_p = census01$pop_age_30_34_male_census01/census01$pop_age_30_34_census01
      census01$pop_age_35_39_male_p = census01$pop_age_35_39_male_census01/census01$pop_age_35_39_census01
      census01$pop_age_40_44_male_p = census01$pop_age_40_44_male_census01/census01$pop_age_40_44_census01
      census01$pop_age_45_50_male_p = census01$pop_age_45_50_male_census01/census01$pop_age_45_50_census01
      census01$pop_age_50_54_male_p = census01$pop_age_50_54_male_census01/census01$pop_age_50_54_census01
      census01$pop_age_55_59_male_p = census01$pop_age_55_59_male_census01/census01$pop_age_55_59_census01
      census01$pop_age_60_64_male_p = census01$pop_age_60_64_male_census01/census01$pop_age_60_64_census01
      census01$pop_age_65_70_male_p = census01$pop_age_65_70_male_census01/census01$pop_age_65_70_census01
      census01$pop_age_70_74_male_p = census01$pop_age_70_74_male_census01/census01$pop_age_70_74_census01
      census01$pop_age_over74_male_p = census01$pop_age_over74_male_census01/census01$pop_age_over74_census01
      
      # Check that there are no male homemakers 
      # census01$pop_homemakers_male_census01 = census01$pop_notworkforce_male_census01-
      #   census01$pop_students_male_census01-census01$pop_retired_male_census01-
      #   census01$pop_notworkforce_other_male_census01
      # summary(census01$pop_homemakers_male_census01)
      
      # Check overlap
      # length(unique(mun$cod_istat))
      # length(unique(census01$cod_istat))
      # sum(unique(mun$cod_istat) %in% census01$cod_istat)
      
      mun = left_join(mun,census01[c('cod_istat','pop_tot_2001',
                                     'pop_female_2001',
                                     'housewives_p_2001',
                                     'workforce_p_2001',
                                     'female_workforce_p_2001',
                                     'workforce_gender_gap_2001',
                                     'degree_gender_gap_2001',
                                     'degree_p_2001',
                                     'entreprenuership_gender_gap_2001',
                                     'entreprenuership_p_2001',
                                     paste0('pop_age_',c('under5','5_9','10_14',
                                                         '15_19','20_24','25_29',
                                                         '30_34','35_39','40_44',
                                                         '45_50','50_54','55_59',
                                                         '60_64','65_70','70_74',
                                                         'over74'),'_male_p'))])
      
    ### Censimento Lavoro Istat 2011 -------------------------------------------
  
      istat = readxl::read_excel('02_data/Other Data/istat_2011.xlsx')
      istat$housewives_p_2011 = istat$housewifes/istat$popwork_2011_f
      colnames(istat)[colnames(istat)=='istat_code'] = 'cod_istat'
      
      mun = left_join(mun,istat[c('cod_istat','housewives_p_2011')])
  
      
    ### Caduti WWI (Acemoglu et al, 2022) --------------------------------------
      
      caduti = readstata13::read.dta13('02_data/Other Data/acemoglu_wwi.dta')
      caduti = caduti[,c('comune1921','foots_pop6m')]
      
      mun$comune1921 = tolower(gsub(' ','',mun$mun))
      
      sum(caduti$comune1921 %in% mun$comune1921)
      mun = left_join(mun,caduti)
      
    ### Caduti WWI (Simone) ----------------------------------------------------
      
      caduti2 = readRDS('02_data/Other Data/caduti.Rds')
      caduti2$caduti_wwi_p = caduti2$freq/caduti2$res_m
      caduti2 = caduti2[!duplicated(caduti2$mun),c('mun','caduti_wwi_p')]
      
      mun = left_join(mun,caduti2)
  
      
    ### Asili Nido -------------------------------------------------------------
      
      asili = read_xlsx('02_data/Other Data/asili.xlsx')
      asili = asili %>% pivot_longer(cols = c(as.character(2014:2020)), names_to='year') 
      asili$kids_in_care_p = as.numeric(asili$value)
      asili$cod_istat = as.numeric(asili$cod_istat)
      asili$year = as.numeric(asili$year)
      
      mun = left_join(mun, asili[,c('year','cod_istat','kids_in_care_p')])
      
      ### Violence against women -------------------------------------------------------------
      
      # (Calls to 1522 hotline, province)
      #
      # violence1 = read_xlsx('02_data/Other Data/violence/data_calls_1522_victims.xlsx')
      # violence2 = read_xlsx('02_data/Other Data/violence/data_calls_1522_utenti.xlsx')
      # 
      # violence1 = violence1 %>% pivot_longer(cols = `2013...3`:`2022...42`,
      #                                        names_to = 'year',values_to = 'calls_victims')
      # violence2 = violence2 %>% pivot_longer(cols = `2013...3`:`2022...42`,
      #                                        names_to = 'year',values_to = 'calls_users')
      # 
      # violence1$year = gsub('\\.\\.\\..*$','',violence1$year)
      # violence2$year = gsub('\\.\\.\\..*$','',violence2$year)
      # 
      # violence1 = violence1 %>% group_by(regione,provincia,year) %>%
      #   summarize(calls_violence_victims = sum(calls_victims,na.rm=T))
      # violence2 = violence2 %>% group_by(regione,provincia,year) %>%
      #   summarize(calls_violence_users = sum(calls_users,na.rm=T))
      # 
      # violence = left_join(violence1,violence2)
      # cod =  read_xlsx('02_data/Other Data/violence/codici_prov.xlsx')
      # cod$provincia = gsub("Forlì Cesena","Forlì-Cesena",cod$Provincia)
      # cod$provincia = gsub("Pesaro Urbino","Pesaro e Urbino",cod$provincia)
      # cod$prov = cod$Sigla
      # cod$pop_prov = cod$Residenti
      # 
      # violence = left_join(violence,cod[,c('provincia','prov','pop_prov')])
      # violence$calls_violence_victims_p = violence$calls_violence_victims/as.numeric(violence$pop_prov)
      # violence$calls_violence_users_p = violence$calls_violence_users/as.numeric(violence$pop_prov)
      # 
      # length(unique(violence$prov))
      # sum(unique(violence$prov) %in% mun$prov)
      # unique(violence$prov)[!(unique(violence$prov) %in% mun$prov)]
      # 
      # violence$year = as.numeric(violence$year)
      # violence = violence[!is.na(violence$prov),]
      
      # saveRDS(violence,'02_data/Other Data/violence/violence_clean.RDS')
      
      violence = readRDS('02_data/Other Data/violence/violence_clean.RDS')
      
      mun = left_join(mun, violence[,c('year','prov','pop_prov','calls_violence_victims_p',
                                       'calls_violence_users_p')])
      mun$calls_violence_p = (mun$calls_violence_victims_p+mun$calls_violence_users_p)
      
      mun$calls_violence_ratio_p = mun$calls_violence_victims_p/(mun$calls_violence_users_p+mun$calls_violence_victims_p)
      
      ### Women Protest -------------------------------------------------------------
      # note: they are actually 2020-2024
      
      protest = read_xlsx('02_data/Other Data/women_protests/acled_women_protest_ita.xlsx')
      protest$mun = tolower(gsub(' -.*$','',protest$LOCATION))
      
      terms = c('violence against women','femicide','gender violence',
                "women's rights",'patriarchy','domestic violence',
                'against women','abortion','Planned Parenthood',
                'Non Una di Meno','female workers','gender ineq',
                'violence on women')
      
      protest$Women_Protest = ifelse(grepl(paste0(terms, collapse='|'),
                                           protest$NOTES),1,0)
      # table(protest$Women_Protest)
      # df = protest[protest$Women_Protest==1,]
      # df[sample(1:nrow(df),10),]$NOTES
      # 
      # t = data.frame(mun=unique(mun$mun))
      # unique(protest$mun[!(protest$mun %in% mun$mun)])
      
      protest$mun = gsub('sanremo','san remo',protest$mun)
      protest$mun = gsub('reggio emilia',"reggio nell'emilia",protest$mun)
      protest$mun = gsub("san dona di piave","san dona' di piave",protest$mun)
      protest$mun = gsub('mandello','mandello del lario',protest$mun)
      protest$mun = gsub('reggio calabria','reggio di calabria',protest$mun)
      protest$mun = gsub('forli',"forli'",protest$mun)
      protest$mun = gsub('ponte a moriano',"lucca",protest$mun)
      protest$mun = gsub('lineri',"misterbianco",protest$mun)
      protest$mun = gsub('lido$',"venezia",protest$mun)
      protest$mun = gsub('ponte a egola',"san miniato",protest$mun)
      protest$mun = gsub("casella d'asolo","casella",protest$mun)
      protest$mun = gsub('aci trezza',"aci castello",protest$mun)
      protest$mun = gsub('tole',"vergato",protest$mun)
      protest$mun = gsub('san salvo marina',"san salvo",protest$mun)
      protest$mun = gsub('foce varano',"ischitella",protest$mun)
      protest$mun = gsub('genzano$',"genzano di roma",protest$mun)
      protest$mun = gsub('tortoli',"tortoli'",protest$mun)
      protest$mun = gsub('marghera',"venezia",protest$mun)
      protest$mun = gsub('pontasserchio',"san giuliano terme",protest$mun)
      protest$mun = gsub('vigo meano',"trento",protest$mun)
      protest$mun = gsub('stagno',"collesalvetti",protest$mun)
      protest$mun = gsub('lido-pellestrina',"venezia",protest$mun)
      
      protest = protest[protest$Women_Protest==1,] %>% group_by(mun) %>%
        summarize(protest_women = n())
        
      mun = left_join(mun, protest)
      
      mun$protest_women_bi = as.numeric(mun$protest_women>0)
            
    ### Mayor Birthplace -------------------------------------------------------
      
      mayors = readRDS('02_data/Other Data/sindaci_covariates.RDS')
      mayors$year_last_el = as.numeric(str_sub(mayors$last_el,-4,-1))
      sum(mayors$sin_name %in% mun$sin_name)
      df=mayors[!duplicated(mayors[,c('cod_istat','sin_name','year_last_el','sin_pob')]),
             c('cod_istat','sin_name','year_last_el','sin_pob')]
      
      mun = left_join(mun,df)
      mun$sin_pob = tolower(gsub("\\s*\\([^\\)]+\\)","",mun$sin_pob))
      
    ### Gender Quotas Treatment ------------------------------------------------
      
      mayors = readRDS('02_data/Other Data/sindaci_covariates.RDS')
      mayors$year_last_el = as.numeric(str_sub(mayors$last_el,-4,-1))
      
      mayors$treated_quotas = ifelse(as.Date(mayors$last_el,'%d/%m/%Y')>as.Date('1/4/1993','%d/%m/%Y') &
                                       as.Date(mayors$last_el,'%d/%m/%Y')<as.Date('1/9/1995','%d/%m/%Y'),
                                     1,0)
      df = mayors %>% group_by(cod_istat) %>% summarize(
        treated_quotas = sum(treated_quotas,na.rm=T)
      )
      
      mun = left_join(mun,df)
  
    ### Contracts pro-women ----------------------------------------------------
  
      app = readRDS('02_data/Other Data/appalti/appalti_pro_women.RDS')
      
      app$cod_cat = sapply(1:nrow(app), function(x)
        ifelse(app$cod_cat[x] %in% mun$cod_cat,app$cod_cat[x],
               mun[mun$mun==app$mun[x],]$cod_cat[1]))
      
      # contracts tot
      app$contracts_n = ifelse(is.na(app$app_n_t), 0,app$app_n_t)
      app$spending_contracts_t = ifelse(is.na(app$contr_value_t),
                                        0,app$contr_value_t)
      
     # gender violence
      app$contr_gender_violence_value = ifelse(is.na(app$contr_gender_violence_value),
                                               0,app$contr_gender_violence_value)
      app$contr_gender_violence_n = ifelse(is.na(app$contr_gender_violence_n),
                                           0,app$contr_gender_violence_n)
      
      app$spending_violence_women_p = app$contr_gender_violence_value/app$contr_value_t
      app$contracts_violence_women_p = app$contr_gender_violence_n/app$app_n_t
      app$spending_violence_women = app$contr_gender_violence_value
      app$contracts_violence_women_n = app$contr_gender_violence_n
    
      # childcare
      app$contr_childcare_value = ifelse(is.na(app$contr_childcare_value),
                                               0,app$contr_childcare_value)
      app$contr_childcare_n = ifelse(is.na(app$contr_childcare_n),
                                           0,app$contr_childcare_n)
      
      app$spending_contracts_childcare_p = app$contr_childcare_value/app$contr_value_t
      app$contracts_childcare_p = app$contr_childcare_n/app$app_n_t
      app$spending_contracts_childcare = app$contr_childcare_value
      app$contracts_childcare_n = app$contr_childcare_n
      
      # elderly
      app$contr_elderly_value = ifelse(is.na(app$contr_elderly_value),
                                         0,app$contr_elderly_value)
      app$contr_elderly_n = ifelse(is.na(app$contr_elderly_n),
                                     0,app$contr_elderly_n)
      
      app$spending_contracts_elderly_p = app$contr_elderly_value/app$contr_value_t
      app$contracts_elderly_p = app$contr_elderly_n/app$app_n_t
      app$spending_contracts_elderly = app$contr_elderly_value
      app$contracts_elderly_n = app$contr_elderly_n
      
      app$year=as.numeric(app$year)
      
      app = app[!duplicated(app[,c('year','cod_cat')]),]
      
      mun = left_join(mun,app[!is.na(app$cod_cat) & !is.na(app$year),
                              c('cod_cat','year',
                                'spending_contracts_t','contracts_n',
                                'spending_violence_women_p',
                                'contracts_violence_women_p',
                                'spending_contracts_childcare_p',
                                'contracts_childcare_p',
                                'spending_contracts_elderly_p',
                                'contracts_elderly_p')])
      
      
      mun$contracts_violence_women_p = ifelse(is.infinite(mun$contracts_violence_women_p),0,
                                              mun$contracts_violence_women_p)
      mun$spending_violence_women_p = ifelse(is.infinite(mun$spending_violence_women_p),0,
                                              mun$spending_violence_women_p)
      
      mun$spending_contracts_childcare_p = ifelse(is.infinite(mun$spending_contracts_childcare_p),0,
                                              mun$spending_contracts_childcare_p)
      mun$contracts_childcare_p = ifelse(is.infinite(mun$contracts_childcare_p),0,
                                             mun$contracts_childcare_p)
      
      mun$contracts_elderly_p = ifelse(is.infinite(mun$contracts_elderly_p),0,
                                              mun$contracts_elderly_p)
      mun$spending_contracts_elderly_p = ifelse(is.infinite(mun$spending_contracts_elderly_p),0,
                                             mun$spending_contracts_elderly_p)
      
      # app_violence = app[!is.na(app$contr_descr_women),]
      # 
      # saveRDS(app_violence,'02_data/Other Data/appalti/appalti_violenza_genere.RDS')
      
      
      ### Street Names ----------------------------------------------------
      df = readRDS('02_data/Other Data/strade/toponomastica_femminile_full.RDS')
      
      fun =  function(x){ifelse(is.na(as.numeric(x)),
                                as.numeric(gsub("\\D", "", sub(" .*", "", x))),
                                as.numeric(x))}
      df$topo_females = as.numeric(trimws(df$topo_females))
      df$topo_male = as.numeric(trimws(df$topo_male))
      df$topo_tot = as.numeric(trimws(df$topo_tot))
      df[, 4:16] <- lapply(df[, 4:16], fun)
      
      df$topo_female_t2 = rowSums(df[, 4:16],na.rm = T)
      df$topo_tot2 = rowSums(df[, 2:3],na.rm = T)
      df$street_tot = ifelse(df$topo_tot<df$topo_tot2,df$topo_tot2,
                           df$topo_tot)
      df$topo_females = ifelse(df$topo_females<df$topo_female_t2,df$topo_female_t2,
                             df$topo_females)
      
      
      df$street_male_p = df$topo_male/df$topo_tot
      df$street_female_p = df$topo_females/df$topo_tot
      df$street_female_religious_p = (df$topo_female_mary+df$topo_female_nuns+df$topo_female_saints)/df$topo_tot
      
      df$mun2 = tolower(trimws(iconv(df$mun2,from = "UTF-8", to = "ASCII//TRANSLIT")))
      df$mun = gsub(' \\(..\\)$','',tolower(trimws(iconv(df$mun,from = "UTF-8", to = "ASCII//TRANSLIT"))))
      
      df$mun2 = ifelse(df$mun2 %in% mun$mun,df$mun2,
                       ifelse(df$mun %in% mun$mun,df$mun,df$mun2))
     
      
      mun$mun2 = gsub("\\'$",'',mun$mun)
      mun$mun2 = ifelse(mun$mun2 %in% df$mun2,mun$mun2,gsub("\\'",'',mun$mun2))
      mun$mun2 = ifelse(mun$mun2 %in% df$mun2,mun$mun2,gsub("-",' ',mun$mun2))
      mun$mun2 = ifelse(mun$mun2 %in% df[duplicated(df$mun2),]$mun2,
                        paste0(mun$mun2,' ',mun$prov),mun$mun2)
      
      
      df$mun2 = ifelse(df$mun2 %in% mun$mun2,df$mun2,gsub('j','i',df$mun2))
      df$mun2 = ifelse(df$mun2 %in% mun$mun2,df$mun2,gsub('-',' ',df$mun2))
      
      df$prov = toupper(df$prov)
      df$mun2 = ifelse(df$mun2 %in% df[duplicated(df$mun2),]$mun2,
                       paste0(df$mun2,' ',df$prov),df$mun2)
      
      # sum(duplicated(df$mun2))
      
      # sum(df$mun2 %in% mun$mun2)
      # df[!(df$mun2 %in% mun$mun2),]$mun2
      # t = data.frame(mun = unique(mun$mun2))
      
      mun = left_join(mun,df[,c('mun2','street_tot','street_female_p',
                                'street_female_religious_p')])
      
      mun$street_female_p = ifelse(mun$street_female_p>1,NA,mun$street_female_p)
      mun$street_female_religious_p = ifelse(mun$street_female_religious_p>1,NA,mun$street_female_religious_p)
      mun$street_female_nonreligious_p = mun$street_female_p-mun$street_female_religious_p
        
      ### Femminicidi ----------------------------------------------------

      df = readRDS('02_data/Other Data/femminicidi/femminicidi.RDS')

      df$mun = trimws(df$mun)
      df$mun = ifelse(df$mun %in% mun$mun,df$mun,gsub('j','i',df$mun))
      df$mun = iconv(df$mun,from = "UTF-8", to = "ASCII//TRANSLIT")

      # Fix mun names

      df$mun = sapply(1:nrow(df),function(x){
        ifelse(df$mun[x] %in% mun$mun,df$mun[x],
               mun[mun$cod_cat==df$cod_cat[x],]$mun[1])
      })

      colnames(df) = gsub('date','date_femminicidio',colnames(df))
      df$femminicidio = 1
      #df$year = factor(df$year)

      df = df %>% group_by(mun,year) %>% summarize(
        femminicidio = 1
      )

      # sum(df$mun %in% mun$mun)

      mun = left_join(mun,df)

      mun$femminicidio = as.numeric(!is.na(mun$femminicidio))

      mun <- mun %>%
        arrange(mun, year) %>%
        group_by(mun) %>%
        mutate(femminicidio_post = as.integer(cumsum(lag(femminicidio, default =0)) > 0)) %>%
        ungroup()

      mun$femminicidio_post = ifelse(mun$femminicidio==1,1,mun$femminicidio_post)


      mun$exp_pol_p = ifelse(mun$exp_pol/mun$exp_tot>1,0,mun$exp_pol/mun$exp_tot)
      mun$exp_terr_p = ifelse(mun$exp_terr/mun$exp_tot>1,0,mun$exp_terr/mun$exp_tot)

      mun$femminicidio_year = ifelse(mun$femminicidio==1,mun$year,9000)

      mun$mun_factor = as.numeric(as.factor(mun$mun))

      mun = mun %>% group_by(mun) %>% mutate(
        femminicidio_year = min(femminicidio_year),
        election_factor = as.numeric(as.factor(year_last_el))
      )

      mun$femminicidio_year_election = ifelse(mun$femminicidio==1,mun$election_factor,9000)

      mun = mun %>% group_by(mun) %>% mutate(
        femminicidio_year_election = min(femminicidio_year_election)
      )

      mun$femminicidio_year = ifelse(mun$femminicidio_year==9000,0,mun$femminicidio_year)
      mun$femminicidio_year_election = ifelse(mun$femminicidio_year_election==9000,0,mun$femminicidio_year_election)


    
      ### Siti Web --------------------------------------------------------
      
      web = readRDS('02_data/Other Data/siti_web/mun_seo_indexing.RDS')
      
      colnames(web)[2] = 'mun_seo_n'
      
      mun = left_join(mun,web[,c('cod_cat','mun_seo_n')])
      
      ### Sportello Donna --------------------------------------------
      
      df = readRDS('02_data/Other Data/sportello_donna/sportello_donna.RDS')
      df$mun_link = gsub(' sportello donna|site:','',df$query)
      df = left_join(df,web[,c('mun_link','cod_cat')])
      df = df[!is.na(df$year),]
      
      mun$year = as.numeric(as.character(mun$year))
      
      mun = left_join(mun,df[,c('cod_cat','year','sportello_donna_bi')])
      
      mun$sportello_donna_bi = ifelse(is.na(mun$sportello_donna_bi),0,1)
      mun$year_sportello = ifelse(mun$sportello_donna_bi==1,mun$year,0)
     
      mun = mun %>% group_by(cod_cat) %>% mutate(
        year_sportello = max(year_sportello),
        sportello_donna_post = as.numeric(year>=year_sportello)
      )
      
      t = mun[mun$cod_cat==sample(mun[mun$sportello_donna_bi==1,]$cod_cat,1),
              c('mun','year','sportello_donna_bi','year_sportello','sportello_donna_post')]
      
# Variable Management ----------------------------------------------------------
      
 ## Clean Patriarchy Proxies ---------------------------------------------------
    
    # Referenda
    mun$ref74_yes_p = mun$ref74_votes_yes/mun$ref74_votes_cast
    mun$ref81_prolife_yes_p = mun$ref81_votes_yes_aborto_vita/mun$ref81_votes_cast_aborto_vita
    mun$ref81_prochoice_yes_p = mun$ref81_votes_yes_aborto_radicale/mun$ref81_votes_cast_aborto_radicale
    
    # Indexes
    mun$norms_index_ref = scale(mun$ref74_yes_p) + scale(mun$ref81_prolife_yes_p)
    df = mun %>% group_by(mun) %>% summarize(norms_index_ref=first(norms_index_ref))
    
    mun$norms_index = scale(mun$housewives_p_2001) + scale(mun$ref74_yes_p) + scale(mun$ref81_prolife_yes_p)
    df = mun %>% group_by(mun) %>% summarize(norms_index=first(norms_index))
    
    mun$sin_pob_norms = sapply(1:nrow(mun), function(x){
      df[df$mun==mun$sin_pob[x],]$norms_index[1] 
    })
    
    mun = mun %>% group_by(mun, year_last_el) %>%
      mutate(pob_norms_prior = first(sin_pob_norms))
    
    # t = mun[mun$mun==sample(mun$mun,1),c('mun','year','year_last_el','rolling_median_age',
    #                                      'sin_age','sin_younger',
    #                                      'sin_edu','sin_more_edu')]
    
    # Other vars
    mun$patriarchy_74 = as.numeric(mun$ref74_yes_p>.585)
    mun$patriarchy_81 = as.numeric(mun$ref81_prolife_yes_p>.399)
    mun$patriarchy_81_2 = as.numeric(mun$ref81_prochoice_yes_p>.399)
    mun$lowpatriarchy_74 = as.numeric(mun$ref74_yes_p<0.374)
    mun$lowpatriarchy_81 = as.numeric(mun$ref81_prolife_yes_p<0.253)
  
    
    mun$spending_violence_women_bi = as.numeric(mun$spending_violence_women_p>0)
    mun$spending_violence_women_count = mun$contracts_violence_women_p*mun$contracts_n
    
    mun$protective_policy_event = as.numeric((mun$spending_violence_women_bi+mun$sportello_donna_bi)>0)
   
    
    ### Cycle for mayors ---------------------------------------------------------
    
    mun$years_since_el2 = ifelse(mun$years_since_el<0,mun$years_since_el+1,
                                  ifelse(mun$years_since_el>4,4,mun$years_since_el))
    mun$cycle = ifelse(mun$sin_inc==0,mun$years_since_el2,mun$years_since_el2+5)
    mun$cycle = factor(mun$cycle,levels=c(0:9))
    
    mun$termid = ifelse(as.numeric(mun$cycle)<=4, 1, 2)
    
    # A tibble: 32,850 × 99
    # Groups:   mun, termid [15,328]  
    
    mun$years_since_el2 = ifelse(mun$years_since_el<0,mun$years_since_el+1,
                                       ifelse(mun$years_since_el>4,4,mun$years_since_el))
    mun$cycle = ifelse(mun$sin_inc==0,mun$years_since_el2,mun$years_since_el2+5)
    mun$cycle = factor(mun$cycle,levels=c(0:9))
    mun$termid = ifelse(as.numeric(mun$cycle)<=5, 1, 2)
    
    # A tibble: 28,147 × 163
    # Groups:   mun, termid [14,787]
    
    ### Standardize all vars used ------------------------------------------------
    
    mun$ref74_yes_p_std               = (mun$ref74_yes_p-mean(mun$ref74_yes_p, na.rm = TRUE))/sd(mun$ref74_yes_p, na.rm = TRUE)
    mun$ref81_prolife_yes_p_std       = (mun$ref81_prolife_yes_p-mean(mun$ref81_prolife_yes_p, na.rm = TRUE))/sd(mun$ref81_prolife_yes_p, na.rm = TRUE)
    mun$workforce_gender_gap_2001_std = (mun$workforce_gender_gap_2001-mean(mun$workforce_gender_gap_2001, na.rm = TRUE))/sd(mun$workforce_gender_gap_2001, na.rm = TRUE)
    mun$housewives_p_2001_std         = (mun$housewives_p_2001-mean(mun$housewives_p_2001, na.rm = TRUE))/sd(mun$housewives_p_2001, na.rm = TRUE)
    
    mun$ref74_yes_p_std               = (mun$ref74_yes_p-mean(mun$ref74_yes_p, na.rm = TRUE))/sd(mun$ref74_yes_p, na.rm = TRUE)
    mun$ref81_prolife_yes_p_std       = (mun$ref81_prolife_yes_p-mean(mun$ref81_prolife_yes_p, na.rm = TRUE))/sd(mun$ref81_prolife_yes_p, na.rm = TRUE)
    mun$workforce_gender_gap_2001_std = (mun$workforce_gender_gap_2001-mean(mun$workforce_gender_gap_2001, na.rm = TRUE))/sd(mun$workforce_gender_gap_2001, na.rm = TRUE)
    mun$housewives_p_2001_std         = (mun$housewives_p_2001-mean(mun$housewives_p_2001, na.rm = TRUE))/sd(mun$housewives_p_2001, na.rm = TRUE)
    
    
    mun = mun %>% group_by(mun) %>% mutate(
      patriarchy_index=sum(first(na.omit(ref74_yes_p_std)),
                           first(na.omit(ref81_prolife_yes_p_std)),
                           first(na.omit(workforce_gender_gap_2001_std)),
                           first(na.omit(housewives_p_2001_std)),na.rm=T),
      patriarchy_index_just_ref = sum(first(na.omit(ref74_yes_p_std)),
                                      first(na.omit(ref81_prolife_yes_p_std))))
    
    mun$high_patriarchy_index_bi = as.numeric(mun$patriarchy_index >quantile(mun$patriarchy_index,0.75,na.rm=T))
    
    mun$patriarchy_index_just_ref_high = as.numeric(mun$patriarchy_index_just_ref >quantile(mun$patriarchy_index_just_ref,0.75,na.rm=T))
    mun$patriarchy_index_just_ref_low = as.numeric(mun$patriarchy_index_just_ref <quantile(mun$patriarchy_index_just_ref,0.25,na.rm=T))
    mun$patriarchy_index_just_ref_low_high = ifelse(mun$patriarchy_index_just_ref_low==1,
                                                     'Low Patriarchy',
                                                     ifelse(mun$patriarchy_index_just_ref_high==1,
                                                            'High Patriarchy',NA))
    
    df = mun %>% group_by(mun) %>% summarize(ref74_yes_p=first(ref74_yes_p),
                                                   ref81_prolife_yes_p=first(ref81_prolife_yes_p))
    
    mun$sin_pob_vote74 = sapply(1:nrow(mun), function(x){
      df[df$mun==mun$sin_pob[x],]$ref74_yes_p[1] 
    })
    mun$sin_pob_vote81 = sapply(1:nrow(mun), function(x){
      df[df$mun==mun$sin_pob[x],]$ref81_prolife_yes_p[1] 
    })
    
    mun$sin_pob_norms = as.numeric(scale(mun$sin_pob_vote74) + scale(mun$sin_pob_vote81))
    
    ### Generate bins for hetFX vars ---------------------------------------------
    
    #### Generate 10 bins for hetFX vars -----------------------------------------
    mun = ungroup(mun) %>% 
      mutate(ref74_yes_p_cut10 = cut(ref74_yes_p, 
                                     breaks = as.numeric(quantile(ref74_yes_p, c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1), na.rm = TRUE)), 
                                     labels = c("ref74_yes_p_cut10_1", "ref74_yes_p_cut10_2", "ref74_yes_p_cut10_3", "ref74_yes_p_cut10_4", "ref74_yes_p_cut10_5",
                                                "ref74_yes_p_cut10_6", "ref74_yes_p_cut10_7", "ref74_yes_p_cut10_8", "ref74_yes_p_cut10_9", "ref74_yes_p_cut10_10"), 
                                     include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = ref74_yes_p_cut10, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    mun = ungroup(mun) %>% 
      mutate(ref81_prolife_yes_p_cut10 = cut(ref81_prolife_yes_p, 
                                             breaks = as.numeric(quantile(ref81_prolife_yes_p, c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1), na.rm = TRUE)), 
                                             labels = c("ref81_prolife_yes_p_cut10_1", "ref81_prolife_yes_p_cut10_2", 
                                                        "ref81_prolife_yes_p_cut10_3", "ref81_prolife_yes_p_cut10_4", 
                                                        "ref81_prolife_yes_p_cut10_5", "ref81_prolife_yes_p_cut10_6", 
                                                        "ref81_prolife_yes_p_cut10_7", "ref81_prolife_yes_p_cut10_8", 
                                                        "ref81_prolife_yes_p_cut10_9", "ref81_prolife_yes_p_cut10_10"), 
                                             include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = ref81_prolife_yes_p_cut10, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    mun = ungroup(mun) %>% 
      mutate(housewives_p_2001_cut10 = cut(housewives_p_2001, 
                                           breaks = as.numeric(quantile(housewives_p_2001, c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1), na.rm = TRUE)), 
                                           labels = c("housewives_p_2001_cut10_1", "housewives_p_2001_cut10_2", 
                                                      "housewives_p_2001_cut10_3", "housewives_p_2001_cut10_4", 
                                                      "housewives_p_2001_cut10_5", "housewives_p_2001_cut10_6", 
                                                      "housewives_p_2001_cut10_7", "housewives_p_2001_cut10_8", 
                                                      "housewives_p_2001_cut10_9", "housewives_p_2001_cut10_10"), 
                                           include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = housewives_p_2001_cut10, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    mun = ungroup(mun) %>% 
      mutate(workforce_gender_gap_2001_cut10 = cut(workforce_gender_gap_2001, 
                                                   breaks = as.numeric(quantile(workforce_gender_gap_2001, c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1), na.rm = TRUE)), 
                                                   labels = c("workforce_gender_gap_2001_cut10_1", "workforce_gender_gap_2001_cut10_2", 
                                                              "workforce_gender_gap_2001_cut10_3", "workforce_gender_gap_2001_cut10_4", 
                                                              "workforce_gender_gap_2001_cut10_5", "workforce_gender_gap_2001_cut10_6", 
                                                              "workforce_gender_gap_2001_cut10_7", "workforce_gender_gap_2001_cut10_8", 
                                                              "workforce_gender_gap_2001_cut10_9", "workforce_gender_gap_2001_cut10_10"), 
                                                   include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = workforce_gender_gap_2001_cut10, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    #### Generate 4 bins for hetFX vars -----------------------------------------
    mun = ungroup(mun) %>% 
      mutate(ref74_yes_p_cut4 = cut(ref74_yes_p, 
                                    breaks = as.numeric(quantile(ref74_yes_p, c(0, 0.25, 0.50, 0.75, 1), na.rm = TRUE)), 
                                    labels = c("ref74_yes_p_cut4_1", "ref74_yes_p_cut4_2", 
                                               "ref74_yes_p_cut4_3", "ref74_yes_p_cut4_4"), 
                                    include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = ref74_yes_p_cut4, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    mun = ungroup(mun) %>% 
      mutate(ref81_prolife_yes_p_cut4 = cut(ref81_prolife_yes_p, 
                                            breaks = as.numeric(quantile(ref81_prolife_yes_p, c(0, 0.25, 0.50, 0.75, 1), na.rm = TRUE)), 
                                            labels = c("ref81_prolife_yes_p_cut4_1", "ref81_prolife_yes_p_cut4_2", 
                                                       "ref81_prolife_yes_p_cut4_3", "ref81_prolife_yes_p_cut4_4"), 
                                            include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = ref81_prolife_yes_p_cut4, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    mun = ungroup(mun) %>% 
      mutate(housewives_p_2001_cut4 = cut(housewives_p_2001, 
                                          breaks = as.numeric(quantile(housewives_p_2001, c(0, 0.25, 0.50, 0.75, 1), na.rm = TRUE)), 
                                          labels = c("housewives_p_2001_cut4_1", "housewives_p_2001_cut4_2", 
                                                     "housewives_p_2001_cut4_3", "housewives_p_2001_cut4_4"), 
                                          include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = housewives_p_2001_cut4, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    mun = ungroup(mun) %>% 
      mutate(workforce_gender_gap_2001_cut4 = cut(workforce_gender_gap_2001, 
                                                  breaks = as.numeric(quantile(workforce_gender_gap_2001, c(0, 0.25, 0.50, 0.75, 1), na.rm = TRUE)), 
                                                  labels = c("workforce_gender_gap_2001_cut4_1", "workforce_gender_gap_2001_cut4_2", 
                                                             "workforce_gender_gap_2001_cut4_3", "workforce_gender_gap_2001_cut4_4"), 
                                                  include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = workforce_gender_gap_2001_cut4, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    mun = ungroup(mun) %>% 
      mutate(patriarchy_index_cut4 = cut(patriarchy_index, 
                                         breaks = as.numeric(quantile(patriarchy_index, c(0, 0.25, 0.50, 0.75, 1), na.rm = TRUE)), 
                                         labels = c("patriarchy_index_cut4_1", "patriarchy_index_cut4_2", 
                                                    "patriarchy_index_cut4_3", "patriarchy_index_cut4_4"), 
                                         include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = patriarchy_index_cut4, values_from = vals, values_fill = list(vals = 0)) 
    
    
    mun = ungroup(mun) %>% 
      mutate(sin_pob_norms_cut4 = cut(sin_pob_norms, 
                                      breaks = as.numeric(quantile(sin_pob_norms, c(0, 0.25, 0.50, 0.75, 1), na.rm = TRUE)), 
                                      labels = c("sin_pob_norms_cut4_1", "sin_pob_norms_cut4_2", 
                                                 "sin_pob_norms_cut4_3", "sin_pob_norms_cut4_4"), 
                                      include.lowest = TRUE), 
             vals = 1) %>% 
      pivot_wider(names_from = sin_pob_norms_cut4, values_from = vals, values_fill = list(vals = 0)) %>% 
      select(-"NA")
    
    
    # Gen dummy for top 4th bin for interaction table
    mun$top_divorce  = ifelse(mun$ref74_yes_p               >= quantile(mun$ref74_yes_p,               .75, na.rm = TRUE), 1, 0)
    mun$top_abortion = ifelse(mun$ref81_prolife_yes_p       >= quantile(mun$ref81_prolife_yes_p,       .75, na.rm = TRUE), 1, 0)
    mun$top_lfpgg    = ifelse(mun$workforce_gender_gap_2001 >= quantile(mun$workforce_gender_gap_2001, .75, na.rm = TRUE), 1, 0)
    mun$top_housew   = ifelse(mun$housewives_p_2001         >= quantile(mun$housewives_p_2001,         .75, na.rm = TRUE), 1, 0)
    
    mun$sin_pob_norms_quartiles = factor(ifelse(mun$sin_pob_norms_cut4_1==1,'Patriarchy: Very Low',
                                                      ifelse(mun$sin_pob_norms_cut4_2==1,'Patriarchy: Mid-Low',
                                                             ifelse(mun$sin_pob_norms_cut4_3==1,'Patriarchy: Mid-High',
                                                                    ifelse(mun$sin_pob_norms_cut4_4==1,'Patriarchy: Very-High',NA)))),
                                               levels = c('Patriarchy: Very Low','Patriarchy: Mid-Low',
                                                          'Patriarchy: Mid-High','Patriarchy: Very-High'))
    
    mun$patriarchy_quartiles = factor(ifelse(mun$patriarchy_index_cut4_1==1,'HomeTown Patriarchy: Very Low',
                                                   ifelse(mun$patriarchy_index_cut4_2==1,'HomeTown Patriarchy: Mid-Low',
                                                          ifelse(mun$patriarchy_index_cut4_3==1,'HomeTown Patriarchy: Mid-High',
                                                                 ifelse(mun$patriarchy_index_cut4_4==1,'HomeTown Patriarchy: Very-High',NA)))),
                                            levels = c('HomeTown Patriarchy: Very Low','HomeTown Patriarchy: Mid-Low',
                                                       'HomeTown Patriarchy: Mid-High','HomeTown Patriarchy: Very-High'))
    
    
    # Other variable management 
    
    
    mun$num_kids2 = ifelse(!is.na(mun$treat) & is.na(mun$num_kids),
                           ifelse(is.na(mun$num_daughters),mun$num_sons,
                                  ifelse(is.na(mun$num_sons),mun$num_daughters,
                                         mun$num_daughters+mun$num_sons)),
                          mun$num_kids)
    mun$num_kids2 = ifelse(!is.na(mun$treat) & is.na(mun$num_kids2),1,mun$num_kids2)
    
    
    # mun$regione = as.factor(mun$regione)
    # mun$year = as.factor(mun$year)
    
    mun$treat_name = ifelse(mun$treat==1,'At least 1 Daughter','Only Sons')
    mun$treat_name = ifelse(mun$treat==1,'At least 1 Daughter','Only Sons')
    mun$treat_name = as.factor(mun$treat_name)
    
    
    mun$incumbent = as.factor(ifelse(mun$sin_inc == 1,
                                           'Electorally Unconstrained (Term-Limited)',
                                           'Electorally Constrained (Not Term-Limited)'))
    
    ### Generate lagged variables by election cyle -----------------------------
    
    # df = mun[1:1000,
    #          c('mun','year','year_last_el','elect_num','elect_num_shifted','sin_inc')]
    # 
    mun = mun %>% group_by(mun) %>% mutate(
      elect_num = as.numeric(factor(year_last_el))) # election cycle to numeric
    
    mun$elect_num_shifted = ifelse(mun$sin_inc==1,mun$elect_num-2,mun$elect_num-1)
    mun$elect_num_shifted = ifelse(mun$elect_num_shifted<1,NA,mun$elect_num_shifted)
    
    t = mun %>% group_by(mun,elect_num) %>% summarize(
      exp_soc_elder_p_prior_adm = mean(exp_soc_elder_p,na.rm=T),
      exp_soc_infants_p_prior_adm = mean(exp_soc_infants_p,na.rm=T),
      exp_prowomen_p_prior_adm = mean(exp_prowomen_p,na.rm=T),
      spending_violence_women_p_prior_adm = mean(spending_violence_women_p,na.rm=T),
      contracts_violence_women_p_prior_adm = mean(contracts_violence_women_p,na.rm=T),
      spending_contracts_childcare_p_prior_adm = mean(spending_contracts_childcare_p,na.rm=T),
      contracts_childcare_p_prior_adm = mean(contracts_violence_women_p,na.rm=T),
      spending_contracts_elderly_p_prior_adm = mean(spending_contracts_elderly_p,na.rm=T),
      contracts_elderly_p_prior_adm = mean(contracts_elderly_p,na.rm=T),
      exp_soc_infants_p_prior_adm = mean(exp_soc_infants_p,na.rm=T),
      sin_age_prior_adm = first(sin_age),
      sin_edu_prior_adm = first(sin_edu),
      sin_female_prior_adm = first(sin_female),
      council_female_prior_adm = first(council_female),
      sin_inc = first(sin_inc)) # summarize by election cycle
    
    # correct for incumbent
    # t = t %>% group_by(mun) %>% mutate(
    #   sin_inc_lead1 = lead(sin_inc,order_by = elect_num,n=1),
    #   sin_inc_lead2 = lead(sin_inc,order_by = elect_num,n=2)
    # )
    # t$sin_inc_lead1 = ifelse(is.na(t$sin_inc_lead1),0,t$sin_inc_lead1)
    # t$sin_inc_lead2 = ifelse(is.na(t$sin_inc_lead2),0,t$sin_inc_lead2)
    # 
    # t$shift = ifelse(t$sin_inc_lead1==1,NA, # if first term of two-term mayor, NA
    #                  ifelse(t$sin_inc_lead2==1,2,# if last tewrm before two-term mayor, shift by 2 cycle
    #                         1)) # else shift by 1 cycle
    
    # t$elect_num_shifted = ifelse(t$sin_inc==1,t$elect_num-2,t$elect_num-1)
    # t$elect_num_shifted = ifelse(t$elect_num_shifted<1,NA,t$elect_num_shifted)
    
    t$elect_num_shifted = t$elect_num
    
    t = t[!is.na(t$elect_num),] # drop first term of two-term mayor
    
    # t1 = t[,c(1,2,12,8,3:7)]
    
    mun = left_join(mun,t[,c('mun','elect_num_shifted','exp_soc_elder_p_prior_adm',
                             'exp_soc_infants_p_prior_adm','exp_prowomen_p_prior_adm',
                             'spending_violence_women_p_prior_adm',
                             'contracts_violence_women_p_prior_adm',
                             'spending_contracts_childcare_p_prior_adm',
                             'contracts_childcare_p_prior_adm',
                             'spending_contracts_elderly_p_prior_adm',
                             'contracts_elderly_p_prior_adm',
                             'sin_age_prior_adm','sin_edu_prior_adm',
                             'sin_female_prior_adm','council_female_prior_adm')])
    
    mun = mun %>% group_by(mun,elect_num) %>% mutate(
      exp_prowomen_p_mean_adm = mean(exp_prowomen_p,na.rm=T))
    
    mun$pop_tot_2001_log = log(mun$pop_tot_2001)
    mun$exp_prowomen_p_prior_adm_100 = 100*mun$exp_prowomen_p_prior_adm
    mun$spending_contracts_elderly_p_prior_adm_100 = 100*mun$spending_contracts_elderly_p_prior_adm
    mun$spending_violence_women_p_prior_adm_100 = 100*mun$spending_violence_women_p_prior_adm
    mun$spending_contracts_childcare_p_prior_adm_100 = mun$spending_contracts_childcare_p_prior_adm_100 = mun$spending_contracts_childcare_p_prior_adm_100 = 100*mun$spending_contracts_childcare_p_prior_adm
    
    mun$spending_violence_women_bi_prior_adm = as.numeric(mun$spending_violence_women_p_prior_adm>0)
    
    # Summarize by prior election cycles
    
    
    # Other
    
    
    mun$protest_women = ifelse(is.na(mun$protest_women),0,mun$protest_women)
    
    
    mun$pop_female_2001_p = mun$pop_female_2001/mun$pop_tot_2001
    
    
    mun$sin_male = ifelse(mun$sin_female == 0, 1, 0)
    
    
    mun$num_kids = as.numeric(mun$num_kids)
    mun$num_daughters = ifelse(is.na(mun$num_kids),NA,mun$num_daughters)
    
    # df = mun[1:1000,
    #          c('mun','year','year_last_el','elect_num','elect_num_shifted','sin_inc',
    #            'exp_prowomen_p_mean_adm','exp_prowomen_p_prior_adm')]
    
    # Other method
    
    # mun$exp_soc_elder_p_prior_adm = sapply(1:nrow(mun),
    #                                        )
    
    ### Cleaning left-over --> to be moved in cleaning file
    mun$exp_soc_elder_p_prior_adm_100 = 100*mun$exp_soc_elder_p_prior_adm
    mun$exp_soc_infants_p_prior_adm_100 = 100*mun$exp_soc_infants_p_prior_adm
    mun$exp_prowomen_log = ifelse(mun$exp_prowomen_p==0,NA,log(mun$exp_prowomen_p))
    mun$spending_violence_women_log = ifelse(mun$spending_violence_women_p==0,NA,log(mun$spending_violence_women_p))
    mun$spending_violence_women_p_prior_adm_log = ifelse(mun$spending_violence_women_p_prior_adm==0,NA,log(mun$spending_violence_women_p_prior_adm))
    mun$coder_human_control = ifelse(!is.na(mun$treat_human_coders),1,
                                      ifelse(!is.na(mun$treat_gpt),0,NA))
    
    global_median = median(mun$exp_prowomen_p,na.rm=T)
    mun <- mun %>%
      arrange(mun, regione, elect_num) %>%  # sort so that earlier elections come first
      group_by(mun, regione) %>%
      # For each row, count prior rows where exp_prowomen_p < global_median
      # lag(cumsum(...)) shifts the cumulative count so that the current row is not included.
      mutate(emanc_spend_above_median_prior_adms = as.numeric(lag(exp_prowomen_p, default = 0)>global_median)) %>%
      ungroup()
    #whether previous administration was a woman:  
    # data_try <- data %>% group_by(mun,elect_num) %>% summarize(sin_woman_prior_adm = first(sin_female),
    #                                                            council_female_prior_adm = mean(council_female,na.rm=T),)
    # data_try$elect_num_shifted = data_try$elect_num
    # data_try = data_try[!is.na(data_try$elect_num),]
    # data = left_join(data,data_try[,c('mun','elect_num_shifted','sin_woman_prior_adm','council_female_prior_adm')])
    # rm(data_try)
    
    # above median prior administration
    
    # median = median(data$exp_prowomen_p,na.rm=T)
    # data$emanc_spend_above_median_prior_adms = sapply(1:nrow(data),
    #   function(x){
    #     as.numeric(data[data$mun==data$mun[x] &
    #            data$regione==data$regione[x] &
    #            data$elect_num<data$elect_num[x],]$exp_prowomen_p<median)
    #   })

# fill prov_year or reg_year for the missing values of the controls --------------------------------------------
      
   # imput mean at the region/year level for those that vary at the municipal/year level
    
    controls_prov_vec <- c('sin_age', 'sin_samepob', 'sin_edu', 'sin_inc', 'sin_civica', 
                           'average_income', 'ineq', 
                           'pop_tot_2001_log', 'pop_female_2001_p', 'degree_p_2001', 
                           'housewives_p_2001', 'workforce_gender_gap_2001', 
                           'sin_female_prior_adm', 'council_female_prior_adm',  
                           'emanc_spend_above_median_prior_adms', 
                           'spending_violence_women_bi_prior_adm',
                           'coder_human_control')
    
    for (y in 1:length(controls_prov_vec)) {
      
      # Dynamically reference the outcome column name
      outcome_col <- controls_prov_vec[y]
      
      mun <- mun %>%
        group_by(year, prov) %>%
        mutate(
          # Dynamically create the new column name and check for NA values
          !!paste0(outcome_col, "_imputed") := if_else(
            is.na(.data[[outcome_col]]), # Check if the value in each cell is NA
            mean(.data[[outcome_col]], na.rm = TRUE),  # Replace with the mean of that column
            .data[[outcome_col]]  # Keep the original value
          )
        ) %>%
        ungroup()

    }
    
  # imput mean at the region/year level for those that vary at the province level
    
    controls_reg_vec <- c('street_female_nonreligious_p')
    
    for (y in 1:length(controls_reg_vec)) {
      
      # Dynamically reference the outcome column name
      outcome_col <- controls_reg_vec[y]
      
      mun <- mun %>%
        group_by(year, regione) %>%
        mutate(
          # Dynamically create the new column name and check for NA values
          !!paste0(outcome_col, "_imputed") := if_else(
            is.na(.data[[outcome_col]]),  # Check if the value in each cell is NA
            mean(.data[[outcome_col]], na.rm = TRUE),  # Replace with the mean of that column
            .data[[outcome_col]]  # Keep the original value
          )
        ) %>%
        ungroup()
      
    }
    
    # 
    # mun <- mun %>%
    #   group_by(year, regione) %>%
    #   mutate(
    #     street_female_nonreligious_p_imputed = if_else(
    #       is.na(street_female_nonreligious_p),
    #       mean(street_female_nonreligious_p, na.rm = TRUE),
    #       street_female_nonreligious_p
    #     )
    #   ) %>%
    #   ungroup()
    
 # Save Data: municipalities_data_FINAL --------------------------------------------
    
    # Clean environment
    rm(list=ls()[!(ls()%in%c('mun'))])
    # Export
    saveRDS(mun,'02_data/03_data_clean/municipalities_data_FINAL.RDS')
    # saveRDS(data,'02_data/03_data_clean/municipalities_data_FINAL.RDS')
    # mun = readRDS('02_data/03_data_clean/municipalities_data_FINAL.RDS')

   # mun = left_join(mun,t)
       
  ### Basic data info ----------------------------------------------------------
    
    # nrow(mun) # 168,786
    # #unique(mun) # 168,785, Groups: mun, year_last_el [44,868]
    # table(mun$treat, useNA = "always")
    # 
    # nrow(data) # 1346
    # # unique(data) # 1,346
    # table(data$treat, useNA = "always")
    # 
    # 
    # # At which level is there enough variation for our theoretically relevant sample?
    # mun = subset(mun,sin_female == 0 )
    # 
    # nrow(mun) # 144,640
    # #unique(mun) # 168,785, mun, year_last_el [39,487]
    # table(mun$treat, useNA = "always")
    # #   0      1   <NA> 
    # # 1159   1387 142094     
    # 
    # # View(mun %>% group_by(regione, year) %>% summarise(treat_mean = mean(treat, na.rm = TRUE)))
    # # View(mun %>% group_by(mun) %>% summarise(treat_mean = mean(treat, na.rm = TRUE)))
    # # 
    # 
    

    
    # Fix non-matching municipalities (FEMMINICIDI)
    # sum(df$mun %in% mun$mun)
    # t = df[!df$mun %in% mun$mun,c('mun','prov','text')]
    # t$prov2 = sapply(1:nrow(t),function(x)
    #   ifelse(regexpr('\\(.*?\\)',t$text[x])==-1,NA,
    #          regmatches(t$text[x],regexpr('\\(.*?\\)',t$text[x]))))
    # t$codice_catasto = ''
    # 
    # t1 = mun %>% group_by(mun,prov) %>% summarize()
    # write.csv(t,'02_data/Other Data/femminicidi/mun_to_match.csv')

    # archive
    
    # Create new variables in mun
    
    # mun <- mun %>%
    #   mutate(across(starts_with("t_tax"), ~replace_na(., 0)),
    #          across(starts_with("n_tax"), ~replace_na(., 0)),
    #          total_income =  t_tax1 + t_tax2 + t_tax3 + t_tax4 + t_tax5 + t_tax6 + t_tax7,
    #          total_taxpayers = n_tax1 + n_tax2 + n_tax3 + n_tax4 + n_tax5 + n_tax6 + n_tax7,
    #          average_income = ifelse(total_taxpayers > 0, total_income / total_taxpayers, NA))
    # 
    # # Calculate inequality measures
    # mun$ineq = sapply(1:nrow(mun), function(x){
    #   n = unlist(mun[x,paste0('n_tax',1:7)])
    #   n = n[n>0]
    #   if(length(n)==0){n=0}
    #   t = unlist(mun[x,paste0('t_tax',1:7)])
    #   t = t[t>0]
    #   if(sum(n)==0){return(NA)}else{
    #     g = t/n
    #     g = rep(g,n)
    #     return(ineq(g,'Gini'))}
    # })
    # 
    # mun[mun$mun==sample(mun$mun,1),c('year','mun','average_income')]
    # 
