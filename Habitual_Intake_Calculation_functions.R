## Loading Data ##
#######################################
##--- Calculate Number of Recalss ---##
#######################################
# dat= read.csv("/Users/rajeshmajumder/Documents/My Old Downloads/Diet data.csv")
recall.frequency.fun= function(data,nutrient,id,recallNo){
  b=data
  d= as.data.frame.matrix(table(b[,names(b)%in%id],b[,names(b)%in%recallNo]))
  d= data.frame(ID= row.names(d),d,row.names = NULL)
  d$Total.Recall= rowSums(d[,-1])
  d$ID[which(d$Total==4)]
  
  b$Freq= (b[,names(b)%in%nutrient]>0)*1
  c= as.data.frame.matrix(table(b$ID,b$Freq))
  c= data.frame(ID= row.names(c),c,row.names = NULL)
  d$Consumption.Freq= c$X1[match(d$ID,c$ID)]
  return(d[,c(1,6,7)])
}

#d= recall.frequency.fun(data = dat,nutrient = "ENERGY.Kcal.",id = "ID.CODE.OF.THE.INDIVIDUAL",recallNo = "RECALL.NO")
#
####################################
##--- BMR Calculation Function ---##
####################################
calc.BMR.all = function(weight, height, age, sex = c("male", "female")) {
  sex = match.arg(tolower(sex), c("male", "female"))
  
  # Check inputs
  if (any(is.na(c(weight, height, age)))) stop("Please provide numeric weight, height, and age.")
  
  
  # --- Harris–Benedict (1919) ---                                    Source: https://www.pnas.org/doi/abs/10.1073/pnas.4.12.370
  if(sex=="male"){
    bmr_hb1919 = 66.47 + (13.75 * weight) + (5 * height) - (6.76 * age)
  } else {
    bmr_hb1919 = 655.1 + (9.56 * weight) + (1.85 * height) - (4.68 * age)
  }
  
  # --- Revised Harris–Benedict (1984) ---                             Source: https://www.sciencedirect.com/science/article/abs/pii/S0002916523243592?via%3Dihub
  if(sex=="male"){
    bmr_hb1984 = 88.362 + (13.397 * weight) + (4.799 * height) - (5.677 * age)
  } else {
    bmr_hb1984 = 447.593 + (9.247 * weight) + (3.098 * height) - (4.330 * age)
  }
  
  # --- Mifflin–St Jeor (1990) ---                                     Source: https://pubmed.ncbi.nlm.nih.gov/2305711/
  if (sex=="male") {
    bmr_msj1990 = (10 * weight) + (6.25 * height) - (5 * age) + 5
  } else {
    bmr_msj1990 = (10 * weight) + (6.25 * height) - (5 * age) - 161
  }
  
  # --- Schofield (1985) Weight-only Equations| FAO/WHO/UNU 1985 Equations ---
  schofield = NA
  if(sex=="male") {
    if(age<3) schofield = 59.512*weight - 30.4
    else if(age>=3 & age<10) schofield = 22.706*weight + 504.3
    else if(age>=10 & age<18) schofield = 17.686*weight + 658.2
    else if(age>=18 & age<30) schofield = 15.057*weight + 692.2
    else if(age>=30 & age<60) schofield = 11.472*weight + 873.1
    else schofield = 11.711*weight + 587.7
  } else {
    if(age<3) schofield = 58.317*weight - 31.1
    else if(age>=3 & age<10) schofield = 20.315*weight + 485.9
    else if(age>=10 & age<18) schofield = 13.384*weight + 692.6
    else if(age>=18 & age<30) schofield = 14.818*weight + 486.6
    else if(age>=30 & age<60) schofield = 8.126*weight + 845.6
    else schofield = 9.082*weight + 658.5
  }
  
  # --- Schofield (1985) Weight + Height Equations ---
  schofield_wh = NA
  if (sex=="male") {
    if(age<3) schofield_wh = 59.512*weight - 30.4
    else if(age>=3 & age<10) schofield_wh = 22.706*weight + 504.3*height/100 + 37.2
    else if(age>=10 & age<18) schofield_wh = 17.686*weight + 658.2*height/100 + 201.0
    else if(age>=18 & age<30) schofield_wh = 15.057*weight + 692.2*height/100 + 1162.9
    else if(age>=30 & age<60) schofield_wh = 11.472*weight + 873.1*height/100 + 468.0
    else schofield_wh = 11.711*weight + 587.7*height/100 + 301.0
  } else {
    if(age<3) schofield_wh = 58.317*weight - 31.1
    else if(age>=3 & age<10) schofield_wh = 20.315*weight + 485.9*height/100 + 116.0
    else if(age>=10 & age<18) schofield_wh = 13.384*weight + 692.6*height/100 + 594.0
    else if(age>=18 & age<30) schofield_wh = 14.818*weight + 486.6*height/100 + 845.6
    else if(age>=30 & age<60) schofield_wh = 8.126*weight + 845.6*height/100 + 113.0
    else schofield_wh = 9.082*weight + 658.5*height/100 + 302.0
  }
  
  # --- EFSA 2013 Refitted Schofield (Weight + Height, Europe-specific) ---
  schofield_efsa2013 = NA
  if(sex=="male") {
    if(age<18) schofield_efsa2013 = 16.25*weight + 1.372*height + 515.0
    else if(age>=18 & age<30) schofield_efsa2013 = 13.75*weight + 5.003*height + 693.0
    else if(age>=30 & age<60) schofield_efsa2013 = 8.572*weight + 5.005*height + 1161.0
    else schofield_efsa2013 = 11.711*weight + 5.785*height + 301.0
  } else {
    if(age<18) schofield_efsa2013 = 7.377*weight + 2.267*height + 849.0
    else if(age>=18 & age<30) schofield_efsa2013 = 9.247*weight + 3.098*height + 247.0
    else if(age>=30 & age<60) schofield_efsa2013 = 7.402*weight + 2.719*height + 322.0
    else schofield_efsa2013 = 10.067*weight + 1.594*height + 387.0
  }
  
  # --- Henry (Oxford, 2005; Tropical Asian equations) ---
  henry = NA
  if(sex=="male"){
    if(age<3) henry = 60.9*weight-54
    else if(age<10) henry = 22.7*weight +495
    else if(age<18) henry = 17.5*weight + 651
    else if(age<30) henry = 15.3*weight + 679
    else if(age<60) henry = 11.6*weight + 879
    else henry = 13.5*weight + 487
  } else{
    if(age<3) henry = 60.9*weight-51
    else if(age<10) henry = 22.5*weight +499
    else if(age<18) henry = 12.2*weight + 746
    else if(age<30) henry = 14.7*weight + 496
    else if(age<60) henry = 8.7*weight + 829
    else henry = 10.5*weight + 596
  }
  
  # --- Combine all results ---
  result = list(
    "Harris–Benedict (1919)" = bmr_hb1919,
    "Revised Harris–Benedict (1984)" = bmr_hb1984,
    "Mifflin–St Jeor (1990)" = bmr_msj1990,
    "Schofield (FAO/WHO/UNU, 1985; weight only)" = schofield,
    "Schofield (1985; weight + height)" = schofield_wh,
    "Schofield (EFSA 2013; weight + height)" = schofield_efsa2013,
    "Henry (Oxford, 2005; Tropical Asian)" = henry
  )
  
  return(result)
}
bmr.cal= function(data,ID,recallNo,weight,height,age.in.years,sex,method=c("HB","HBR","MSJ","Sch1","Sch2","EFSASchR","Henry")){
  dd= na.omit(data)
  m= ifelse(method=="HB",1,ifelse(method=="HBR",2,ifelse(method=="MSJ",3,ifelse(method=="Sch1",4,ifelse(method=="Sch2",5,ifelse(method=="EFSASchR",6,7))))))
  A= NULL
  for(i in 1:dim(dd)[1]){
    A[i]=calc.BMR.all(weight = as.numeric(dd[i,weight]),height=as.numeric(dd[i,height]),age = as.numeric(dd[i,age.in.years]),sex=as.character(dd[i,sex]))[[m]]
  }
  return(data.frame(dd[,names(dd)%in%c(ID,recallNo)],BMR=A))
}
#
# d2= bmr.cal(data=data,ID="ID",recallNo = "Recallno", weight="Weight", height="Height",age.in.years= "AGE.year",sex = "SEX.new",method = "Henry")
#calc.BMR.all(weight=data$Weight[1],height=data$Height[1],age=data$AGE.year[1],sex=data$SEX.new[1])
#
# data= merge(data,d2,by.x = c("ID","Recallno"),by.y = c("ID","Recallno"),all.x = TRUE)
#
########################################
##--- Goldberg_Cutoff function ---##
########################################
goldberg_outlier_baseR = function(data, id_col = "ID",recall="Recall", ei_col = "EnergyIntake", bmr_col = "BMR",
                                  age_col = "AGE", sex_col = "Sex", pal_num = NULL, pal_cat = NULL,
                                  z = 1.96) {
  
  # ---- Step 1: Check required columns ----
  req_cols = c(id_col, ei_col, bmr_col, recall, age_col, sex_col)
  if (!all(req_cols %in% names(data))) {
    stop("Data must contain columns: ", paste(req_cols, collapse = ", "))
  }
  
  # Create a working copy of data
  df = data.frame(data) # Ensure it's a data frame
  
  # ---- Step 2: PAL assignment logic ----
  if (!is.null(pal_num) && !is.null(pal_cat)) {
    stop("Please provide either pal_num or pal_cat, not both.")
  }
  
  df$PAL_auto = NA_real_ # Initialize PAL_auto column
  # Create a lowercase sex column for easier comparison, ensuring it's character
  df$Sex_lower = tolower(as.character(df[[sex_col]])) 
  
  if (!is.null(pal_num)) {
    df$PAL_auto = pal_num
    message("Numeric PAL provided — using user-specified value(s).")
  } else if (!is.null(pal_cat)) {
    message("Categorical PAL provided — assigning EFSA (2013) PAL values based on Age and Activity Level.")
    pal_cat_lower = tolower(pal_cat)
    
    for (i in seq_len(nrow(df))) {
      age = df[[age_col]][i]
      sex_val = df$Sex_lower[i]
      
      current_pal = NA_real_
      
      # FIX: Handle NA in age explicitly
      if (is.na(age)) {
        current_pal = NA_real_ 
      } else if (age <= 3) { # age>=1 & age <= 3
        if (pal_cat_lower == "low") current_pal = 1.4
        else if (pal_cat_lower == "moderate") current_pal = 1.6
        else if (pal_cat_lower == "vigorous") current_pal = 1.8
      } else if (age >= 4 & age <= 9) {
        if (pal_cat_lower == "low") current_pal = 1.4
        else if (pal_cat_lower == "moderate") current_pal = 1.6
        else if (pal_cat_lower == "vigorous") current_pal = 1.8
      } else if (age >= 10 & age <= 14) {
        if (pal_cat_lower == "low") current_pal = 1.6
        else if (pal_cat_lower == "moderate") current_pal = 1.8
        else if (pal_cat_lower == "vigorous") current_pal = 2.0
      } else if (age >= 15 & age <= 17) {
        if (pal_cat_lower == "low") current_pal = 1.6
        else if (pal_cat_lower == "moderate") current_pal = 1.8
        else if (pal_cat_lower == "vigorous") current_pal = 2.0
      } else if (age >= 18 & age <= 69) {
        if (pal_cat_lower == "low") current_pal = 1.5
        else if (pal_cat_lower == "moderate") current_pal = 1.7
        else if (pal_cat_lower == "vigorous") current_pal = 1.8
      } else if (age >= 70) {
        current_pal = 1.4 # Default for 70+
      } else {
        current_pal = 1.6 # General default if not caught by specific categories
      }
      
      # Adjust for sex (only if current_pal was successfully assigned)
      if (!is.na(current_pal) && sex_val == "male") {
        current_pal = current_pal + 0.05
      }
      df$PAL_auto[i] = current_pal
    }
    
  } else {
    message("No PAL provided — assigning default EFSA (2013) mean PAL by age and sex.")
    for (i in seq_len(nrow(df))) {
      age = df[[age_col]][i]
      sex_val = df$Sex_lower[i]
      
      current_pal = NA_real_
      
      # FIX: Handle NA in age explicitly
      if (is.na(age)) {
        current_pal = NA_real_
      } else if (age < 3) current_pal = 1.4
      else if (age < 10) current_pal = 1.6
      else if (age < 18) current_pal = 1.6
      else if (age < 30) current_pal = 1.6
      else if (age < 60) current_pal = 1.6
      else if (age >= 60) current_pal = 1.4
      else current_pal = 1.6 # Default
      
      # Adjust for sex (only if current_pal was successfully assigned)
      if (!is.na(current_pal) && sex_val == "male") {
        current_pal = current_pal + 0.1
      }
      df$PAL_auto[i] = current_pal
    }
  }
  
  # ---- Step 3: Calculate cv_wEI for each individual and compute the average cv_wEI by age-sex groups ----
  
  unique_ids = unique(df[[id_col]])
  df$mean_ei_id = NA_real_
  df$sd_ei_id = NA_real_
  df$cv_wEI_id = NA_real_ 
  
  for (uid in unique_ids) {
    id_rows_idx = which(df[[id_col]] == uid)
    if (length(id_rows_idx) == 0) next 
    
    ei_values_for_id = df[[ei_col]][id_rows_idx]
    
    # Only calculate if there are non-NA values
    if (sum(!is.na(ei_values_for_id)) > 0) {
      mean_ei_val = mean(ei_values_for_id, na.rm = TRUE)
      sd_ei_val = sd(ei_values_for_id, na.rm = TRUE)
      
      cv_wEI_val = NA_real_
      if (!is.na(mean_ei_val) && mean_ei_val > 0) {
        cv_wEI_val = sd_ei_val / mean_ei_val
      }
    } else {
      mean_ei_val = NA_real_
      sd_ei_val = NA_real_
      cv_wEI_val = NA_real_
    }
    
    df$mean_ei_id[id_rows_idx] = mean_ei_val
    df$sd_ei_id[id_rows_idx] = sd_ei_val
    df$cv_wEI_id[id_rows_idx] = cv_wEI_val
  }
  
  df$age_sex_group_key = paste(df[[age_col]], df[[sex_col]], sep = "_")
  unique_age_sex_keys = unique(df$age_sex_group_key)
  df$avg_cv_wEI_group = NA_real_
  
  for (key in unique_age_sex_keys) {
    group_rows_idx = which(df$age_sex_group_key == key)
    if (length(group_rows_idx) == 0) next
    
    # Only calculate if there are non-NA cv_wEI_id values in the group
    if (sum(!is.na(df$cv_wEI_id[group_rows_idx])) > 0) {
      avg_cv_wEI_val = mean(df$cv_wEI_id[group_rows_idx], na.rm = TRUE)
    } else {
      avg_cv_wEI_val = NA_real_
    }
    df$avg_cv_wEI_group[group_rows_idx] = avg_cv_wEI_val
  }
  df$age_sex_group_key = NULL
  
  # ---- Step 4: Reference CVs for sex and age groups (for cv_wB and cv_tP) ----
  cv_values = list(
    "male" = list(
      "1-6" = list(cv_wB = 8.5, cv_tP = 17.8),
      "7-12" = list(cv_wB = 8.5, cv_tP = 12.6),
      "13-17" = list(cv_wB = 8.5, cv_tP = 10.9),
      "18-29" = list(cv_wB = 8.5, cv_tP = 17.5),
      "30-39" = list(cv_wB = 8.5, cv_tP = 17.5),
      "40-64" = list(cv_wB = 8.5, cv_tP = 10.4),
      "65-74" = list(cv_wB = 8.5, cv_tP = 17.4),
      "75+" = list(cv_wB = 8.5, cv_tP = 15.6)
    ),
    "female" = list(
      "1-6" = list(cv_wB = 8.6, cv_tP = 19.1),
      "7-12" = list(cv_wB = 8.6, cv_tP = 9.5),
      "13-17" = list(cv_wB = 8.6, cv_tP = 13.9),
      "18-29" = list(cv_wB = 8.6, cv_tP = 16.5),
      "30-39" = list(cv_wB = 8.6, cv_tP = 14.9),
      "40-64" = list(cv_wB = 8.6, cv_tP = 13.6),
      "65-74" = list(cv_wB = 8.6, cv_tP = 17.3),
      "75+" = list(cv_wB = 8.6, cv_tP = 15.5)
    )
  )
  
  # ---- Step 5: Calculate S, cutoffs, EI_BMR_ratio, and classification per individual ----
  df$cv_wB_ref = NA_real_ 
  df$cv_tP_ref = NA_real_ 
  df$S = NA_real_
  df$lower_cutoff = NA_real_
  df$upper_cutoff = NA_real_
  df$EI_BMR_ratio = NA_real_
  df$classification = NA_character_
  
  unique_ids_final = unique(df[[id_col]])
  
  for (uid in unique_ids_final) {
    id_indices = which(df[[id_col]] == uid)
    if (length(id_indices) == 0) next
    
    age = df[[age_col]][id_indices[1]]
    sex_val_char = tolower(as.character(df[[sex_col]][id_indices[1]])) 
    
    current_cv_wB = NA_real_
    current_cv_tP = NA_real_
    
    # FIX: Handle NA in age explicitly for CV assignment
    if (!is.na(age) && sex_val_char %in% names(cv_values)) {
      if (age <= 6) { #age >= 1 & age <= 6
        current_cv_wB = cv_values[[sex_val_char]]$"1-6"[["cv_wB"]][[1]]
        current_cv_tP = cv_values[[sex_val_char]]$"1-6"[["cv_tP"]][[1]]
      } else if (age >= 7 & age <= 12) {
        current_cv_wB = cv_values[[sex_val_char]]$"7-12"[["cv_wB"]][[1]]
        current_cv_tP = cv_values[[sex_val_char]]$"7-12"[["cv_tP"]][[1]]
      } else if (age >= 13 & age <= 17) {
        current_cv_wB = cv_values[[sex_val_char]]$"13-17"[["cv_wB"]][[1]]
        current_cv_tP = cv_values[[sex_val_char]]$"13-17"[["cv_tP"]][[1]]
      } else if (age >= 18 & age <= 29) {
        current_cv_wB = cv_values[[sex_val_char]]$"18-29"[["cv_wB"]][[1]]
        current_cv_tP = cv_values[[sex_val_char]]$"18-29"[["cv_tP"]][[1]]
      } else if (age >= 30 & age <= 39) {
        current_cv_wB = cv_values[[sex_val_char]]$"30-39"[["cv_wB"]][[1]]
        current_cv_tP = cv_values[[sex_val_char]]$"30-39"[["cv_tP"]][[1]]
      } else if (age >= 40 & age <= 64) {
        current_cv_wB = cv_values[[sex_val_char]]$"40-64"[["cv_wB"]][[1]]
        current_cv_tP = cv_values[[sex_val_char]]$"40-64"[["cv_tP"]][[1]]
      } else if (age >= 65 & age <= 74) {
        current_cv_wB = cv_values[[sex_val_char]]$"65-74"[["cv_wB"]][[1]]
        current_cv_tP = cv_values[[sex_val_char]]$"65-74"[["cv_tP"]][[1]]
      } else if (age >= 75) {
        current_cv_wB = cv_values[[sex_val_char]]$"75+"[["cv_wB"]][[1]]
        current_cv_tP = cv_values[[sex_val_char]]$"75+"[["cv_tP"]][[1]]
      }
    }
    
    df$cv_wB_ref[id_indices] = current_cv_wB
    df$cv_tP_ref[id_indices] = current_cv_tP
    
    pal_auto_val = df$PAL_auto[id_indices[1]]
    avg_cv_wEI_val = df$avg_cv_wEI_group[id_indices[1]]
    n_records_for_id = length(id_indices) 
    
    if (!is.na(avg_cv_wEI_val) && !is.na(current_cv_wB) && !is.na(current_cv_tP) && n_records_for_id > 0 && !is.na(pal_auto_val)) { # Added pal_auto_val check
      S_val = sqrt(((avg_cv_wEI_val^2 / n_records_for_id) + current_cv_wB^2 + current_cv_tP^2))
      lower_cutoff_val = pal_auto_val * exp(-z * S_val/100)
      upper_cutoff_val = pal_auto_val * exp(+z * S_val/100)
      
      mean_ei_for_id = mean(df[[ei_col]][id_indices], na.rm = TRUE)
      mean_bmr_for_id = mean(df[[bmr_col]][id_indices], na.rm = TRUE)
      
      ei_bmr_ratio_val = NA_real_
      if (!is.na(mean_ei_for_id) && !is.na(mean_bmr_for_id) && mean_bmr_for_id > 0) {
        ei_bmr_ratio_val = mean_ei_for_id / mean_bmr_for_id
      }
      
      classification_val = NA_character_
      if (!is.na(ei_bmr_ratio_val) && !is.na(lower_cutoff_val) && !is.na(upper_cutoff_val)) {
        if (ei_bmr_ratio_val < lower_cutoff_val) {
          classification_val = "Under-reporter"
        } else if (ei_bmr_ratio_val > upper_cutoff_val) {
          classification_val = "Over-reporter"
        } else {
          classification_val = "Plausible"
        }
      }
      
      df$S[id_indices] = S_val
      df$lower_cutoff[id_indices] = lower_cutoff_val
      df$upper_cutoff[id_indices] = upper_cutoff_val
      df$EI_BMR_ratio[id_indices] = ei_bmr_ratio_val
      df$classification[id_indices] = classification_val
    }
  }
  
  # ---- Step 6: Combine results and outputs ----
  df_all = df
  under_ids = unique(df_all[[id_col]][df_all$classification == "Under-reporter"])
  over_ids = unique(df_all[[id_col]][df_all$classification == "Over-reporter"])
  all_outliers = unique(c(under_ids, over_ids))
  
  if (nrow(df_all) > 0) {
    sex_class_counts = table(df_all[[sex_col]], df_all$classification)
    
    summary_tbl = as.data.frame(sex_class_counts)
    names(summary_tbl) = c(sex_col, "classification", "n")
    
    total_counts_per_sex = aggregate(n ~ get(sex_col), data = summary_tbl, sum)
    names(total_counts_per_sex) = c(sex_col, "total_n")
    
    summary_tbl = merge(summary_tbl, total_counts_per_sex, by = sex_col)
    summary_tbl$percent = round(100 * summary_tbl$n / summary_tbl$total_n, 1)
    summary_tbl$total_n = NULL 
  } else {
    summary_tbl = data.frame() 
  }
  
  return(list(
    individual_results = df_all[,names(df_all)%in%c(c(id_col,recall,age_col, sex_col, ei_col, bmr_col),"PAL_auto","mean_ei_id","sd_ei_id","cv_wEI_id", "avg_cv_wEI_group","cv_wB_ref","cv_tP_ref","S","lower_cutoff", "upper_cutoff", "EI_BMR_ratio","classification")],
    summary = summary_tbl,
    outlier_IDs = list(
      Under_reporters = under_ids,
      Over_reporters = over_ids,
      All_outliers = all_outliers
    ),
    parameters = list(
      z = z,
      sex_specific_CVs = TRUE
    )
  ))
}
#
#
# r1= goldberg_outlier_baseR(data = data,id_col = "ID",recall = "Recallno",ei_col = "Energykcal",bmr_col = "BMR",age_col = "AGE.year",sex_col = "SEX.new")
# data= data[!(data$ID%in%r1$outlier_IDs$All_outliers),]
#
##############################
##-- Distribution Fitting --##
##############################
dist.fit = function(data, var = "Energy", roundoff = 2, lab = "", dens = 10, change.dist.to = NULL) {
  library(MASS)
  library(ggplot2)
  
  # --- Step 1. Extract variable and handle missing ---
  if (!var %in% names(data)) stop(paste("Variable", var, "not found in data."))
  x = na.omit(data[[var]])
  if (length(x) < 5) stop("Not enough non-missing observations for distribution fitting.")
  
  # --- Step 2. Define candidate distributions ---
  dist_list = c("normal", "lognormal", "cauchy", "gamma", "exponential", "weibull")
  
  # --- Optional Improvement: Robust Lognormal Handling ---
  if (any(x <= 0)) {
    warning("Nonpositive values detected — skipping lognormal distribution.")
    dist_list = setdiff(dist_list, "lognormal")
  }
  
  # --- Step 3. Try fitting each distribution safely ---
  fits = list()
  failed = c()
  
  for (d in dist_list) {
    fit = tryCatch(
      fitdistr(x, d),
      error = function(e) {
        failed <<- c(failed, d)
        NULL
      },
      warning = function(w) {
        suppressWarnings(tryCatch(fitdistr(x, d), error = function(e) NULL))
      }
    )
    if (!is.null(fit)) fits[[d]] = fit
  }
  
  if (length(fits) == 0) stop("All distribution fittings failed. Check your data.")
  
  # --- Step 4. Compute AIC and select best model ---
  aics = sapply(fits, AIC)
  best.dist = names(which.min(aics))
  best.fit = fits[[best.dist]]
  
  # --- Step 5. Extract parameter summaries ---
  param1.est = sapply(fits, function(f) f$estimate[1])
  param1.se  = sapply(fits, function(f) f$sd[1])
  param2.est = sapply(fits, function(f) if (length(f$estimate) > 1) f$estimate[2] else NA)
  param2.se  = sapply(fits, function(f) if (length(f$sd) > 1) f$sd[2] else NA)
  
  dist_summary = data.frame(
    Variable         = c(var, rep("", length(fits) - 1)),
    Complete.N       = rep(length(x), length(fits)),
    Distribution     = names(fits),
    Param1.Name      = c("mean", "meanlog", "location", "shape", "rate", "shape")[1:length(fits)],
    Param1.Estimate  = round(param1.est, roundoff),
    Param1.SE        = round(param1.se, roundoff),
    Param2.Name      = c("sd", "sdlog", "scale", "rate", NA, "scale")[1:length(fits)],
    Param2.Estimate  = round(param2.est, roundoff),
    Param2.SE        = round(param2.se, roundoff),
    AIC              = round(aics, roundoff),
    stringsAsFactors = FALSE
  )
  
  # --- Step 6. Apply user override if specified ---
  if (is.null(change.dist.to)) {
    dist_summary$Distribution[dist_summary$Distribution == best.dist] =
      paste0(best.dist, "*")
  } else {
    if (!change.dist.to %in% names(fits)) {
      warning(paste("Specified 'change.dist.to' not valid. Using best fit:", best.dist))
    } else {
      best.dist = change.dist.to
      best.fit = fits[[best.dist]]
    }
    dist_summary$Distribution[dist_summary$Distribution == best.dist] =
      paste0(best.dist, "*")
  }
  
  # --- Step 7. Build ggplot histogram + fitted curve ---
  df_plot = data.frame(x = x)
  x_seq = seq(min(x), max(x), length.out = 500)
  y_seq = switch(best.dist,
                 normal      = dnorm(x_seq, mean = best.fit$estimate[1], sd = best.fit$estimate[2]),
                 lognormal   = if (any(x <= 0)) rep(NA, length(x_seq)) else
                   dlnorm(x_seq, meanlog = best.fit$estimate[1], sdlog = best.fit$estimate[2]),
                 cauchy      = dcauchy(x_seq, location = best.fit$estimate[1], scale = best.fit$estimate[2]),
                 gamma       = dgamma(x_seq, shape = best.fit$estimate[1], rate = best.fit$estimate[2]),
                 exponential = dexp(x_seq, rate = best.fit$estimate[1]),
                 weibull     = dweibull(x_seq, shape = best.fit$estimate[1], scale = best.fit$estimate[2])
  )
  
  df_curve = data.frame(x_seq, y_seq)
  
  p = ggplot(df_plot, aes(x = x)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "skyblue", color = "black", alpha = 0.5) +
    geom_line(data = df_curve, aes(x = x_seq, y = y_seq), color = "red", size = 1.2, linetype = "dashed") +
    labs(
      title = paste("Distribution Fit for", var),
      subtitle = paste("Best fit:", best.dist),
      x = ifelse(lab == "", var, lab),
      y = "Density"
    ) +
    theme_minimal(base_size = 13)
  
  if (all(is.na(y_seq))) {
    p = p + ggtitle(paste("Distribution Fit for", var, "(lognormal skipped)"))
  }
  
  # --- Step 8. Return both summary and plot as list ---
  return(list(
    summary = dist_summary,
    plot = p,
    best.dist = best.dist,
    failed = failed
  ))
}
# dist.fit(data = dat,var = "FAT..g.",roundoff = 2)
#
#######################
##--- Zero count ---###
#######################
zero_count= function(x) {
  if(!is.numeric(x)) stop("Input must be numeric.")
  
  data.frame(
    Variable = deparse(substitute(x)),
    Total_N = length(x),
    Total_NA = sum(is.na(x)),
    Per_NA = round((sum(is.na(x)) / length(x))*100,2),
    Total_Zero = sum(x == 0, na.rm = TRUE),
    Per_Zero = round((sum(x == 0, na.rm = TRUE) / length(na.omit(x)))*100,2)
  )
}
#
# zero_count(x = data$Energykcal)
# zero_count(x = data$VitaminB12mcg)
#
####################################
##--- Normality Transformation ---##
####################################
normality_transform = function(data, id, recallNo, var, lambda_seq = seq(-5, 5, 0.1)) {
  library(ggplot2)
  library(MASS)
  library(bestNormalize)
  library(dplyr)
  library(gridExtra)
  library(patchwork)
  
  # --- Prepare variable ---
  if (!is.numeric(data[[var]])) {
    suppressWarnings({
      data[[var]] = as.numeric(as.character(data[[var]]))
    })
  }
  data = na.omit(data)
  x = data[[var]]
  if (length(x) < 3) stop("Variable has too few non-missing numeric observations.")
  
  message("Performing Normality Assessment for: ", var)
  
  # --- 1. Original normality ---
  shapiro_orig = shapiro.test(x)
  message(sprintf("Original Shapiro-Wilk p-value = %.4f", shapiro_orig$p.value))
  
  # --- 2. Original plots ---
  p_hist_orig = ggplot(data.frame(x), aes(x)) +
    geom_histogram(aes(y = ..density..), bins = 20, fill = "#2c7fb8", alpha = 0.6) +
    geom_density(color = "darkred", linewidth = 1) +
    ggtitle(paste("Histogram - Original (p =", round(shapiro_orig$p.value, 4), ")"))
  
  p_qq_orig = ggplot(data.frame(x), aes(sample = x)) +
    stat_qq() + stat_qq_line(color = "red") +
    ggtitle("QQ Plot - Original Data")
  
  # --- If variable already normal, skip transformations ---
  if (shapiro_orig$p.value > 0.05) {
    message("✅ Variable is already normally distributed (p > 0.05). No transformation applied.")
    data$best_x = x
    gridExtra::grid.arrange(p_hist_orig, p_qq_orig, ncol = 2)
    summary_tbl = data.frame(Method = "Original", P_Value = round(shapiro_orig$p.value, 4))
    back_transform = function(x_t) x_t
    return(list(summary = summary_tbl, best_method = "none", best_lambda = NA, transform_object = NULL, transformed_data = data[, c(id, recallNo, "best_x")], back_transform = back_transform, plots = list(original_hist = p_hist_orig, original_qq = p_qq_orig)))
  }
  
  # --- 3. Transformations ---
  transformations = list()
  transform_params = list()
  
  # Log & sqrt transformations
  if (all(x > 0)) transformations$log = log(x)
  if (all(x >= 0)) transformations$sqrt = sqrt(x)
  
  # --- Box–Cox transformation ---
  if (all(x > 0)) {
    bc_model = lm(x ~ 1)
    bc_obj = tryCatch({
      MASS::boxcox(bc_model, lambda = lambda_seq, plotit = FALSE)
    }, error = function(e) NULL)
    
    if (!is.null(bc_obj) && all(c("x", "y") %in% names(bc_obj))) {
      lambda_est = bc_obj$x[which.max(bc_obj$y)]
      message(sprintf("Estimated Box–Cox λ = %.3f", lambda_est))
      if (abs(lambda_est) < 1e-6) {
        x_bc = log(x)
      } else {
        x_bc = (x ^ lambda_est - 1) / lambda_est
      }
      transformations$boxcox = x_bc
      transform_params$boxcox = list(lambda = lambda_est)
    } else {
      message("Box–Cox fallback applied (λ ≈ 0, log-transform).")
      transformations$boxcox = log(x)
      transform_params$boxcox = list(lambda = 0)
    }
  }
  
  # --- Yeo–Johnson transformation (MATCHING PYTHON) ---
  # CRUCIAL CHANGE: Use pure yeojohnson() and set standardize = FALSE to match SciPy's unscaled output.
  yj_model_pure = yeojohnson(x, standardize = FALSE, warn = FALSE)
  transformations$yeojohnson = yj_model_pure$x.t
  transform_params$yeojohnson = list(model = yj_model_pure)
  
  # --- 4. Shapiro tests for all transformations ---
  results = list()
  for (name in names(transformations)) {
    transformed = transformations[[name]]
    sw = shapiro.test(transformed)
    # Storing the p-value under 'p_value' (with an underscore)
    results[[name]] = list(data = transformed, p_value = sw$p.value)
  }
  
  # --- 5. Select best transformation ---
  best_method = names(which.max(sapply(results, function(r) r$p_value)))
  
  # FIX: Access the element by the correct name 'p_value' (with an underscore)
  best_p = results[[best_method]]$p_value
  
  message(sprintf("Best transformation: %s (p = %.4f)", best_method, best_p))
  
  best_x = results[[best_method]]$data
  data$best_x = best_x
  
  # --- 6. Plots ---
  p_hist_best = ggplot(data.frame(best_x), aes(best_x)) +
    geom_histogram(aes(y = ..density..), bins = 20, fill = "#31a354", alpha = 0.6) +
    geom_density(color = "darkred", linewidth = 1) +
    # This line now uses the corrected 'best_p' and will not error
    ggtitle(paste("Histogram -", best_method, "(p =", round(best_p, 4), ")"))
  
  p_qq_best = ggplot(data.frame(best_x), aes(sample = best_x)) +
    stat_qq() + stat_qq_line(color = "red") +
    ggtitle(paste("QQ Plot -", best_method, "Transformation"))
  
  gridExtra::grid.arrange(p_hist_orig, p_hist_best, p_qq_orig, p_qq_best, ncol = 2)
  
  # --- 7. Summary Table ---
  summary_tbl = data.frame(
    Method = c("Original", names(results)),
    P_Value = c(shapiro_orig$p.value, sapply(results, function(r) r$p_value))
  )
  summary_tbl$P_Value = round(summary_tbl$P_Value, 4)
  row.names(summary_tbl) = NULL
  
  # --- 8. Back-transform function (self-contained) ---
  back_transform = switch(best_method,
                          "log" = function(x_t) exp(x_t),
                          "sqrt" = function(x_t) x_t ^ 2,
                          "boxcox" = {
                            lambda_val = transform_params$boxcox$lambda
                            function(x_t) {
                              if (abs(lambda_val) < 1e-6) exp(x_t)
                              else (lambda_val * x_t + 1)^(1 / lambda_val)
                            }
                          },
                          "yeojohnson" = {
                            yj_model = transform_params$yeojohnson$model
                            function(x_t) predict(yj_model, newdata = x_t, inverse = TRUE)
                          },
                          identity
  )
  
  # --- 9. Return comprehensive output ---
  return(list(
    summary = summary_tbl,
    best_method = best_method,
    best_lambda = ifelse(best_method == "boxcox", transform_params$boxcox$lambda, NA),
    transform_object = if (best_method == "yeojohnson") transform_params$yeojohnson$model else NULL,
    transformed_data = data[, c(id, recallNo, "best_x")],
    back_transform = back_transform,
    plots = list(
      original_hist = p_hist_orig,
      original_qq = p_qq_orig,
      transformed_hist = p_hist_best,
      transformed_qq = p_qq_best,
      Combined_plot= (p_hist_orig+p_hist_best)/(p_qq_orig+p_qq_best)
    )
  ))
}
# 
# a=normality_transform(data = dat,id = "ID.CODE.OF.THE.INDIVIDUAL",recallNo = "RECALL.NO", var = "PROTEIN..g.")
# d4=a$transformed_data
# dat= merge(dat,d4,by = c("ID","Recallno"),all.x = T)
# #
##############################################################
##--- Habitual Intake Function - Gamma Regression Method ---##
##############################################################
calc_habitual_gamma= function(data, id_col, recall_col, intake_col, r = NULL) {
  # --- Load required package ---
  library(lme4)
  library(dplyr)
  
  # --- Check inputs ---
  if (!all(c(id_col, recall_col, intake_col) %in% names(data))) {
    stop("Please ensure id_col, recall_col, and intake_col exist in the dataset.")
  }
  
  # Convert ID to factor
  data[[id_col]]= factor(data[[id_col]],exclude = c(NA,""," "))
  data= data[!is.na(data[[id_col]]),]
  # --- Step 1: Fit Gamma Mixed Model ---
  formula= as.formula(paste0(intake_col, " ~ (1|", id_col, ")"))
  Model= glmer(formula, data = data, family = Gamma(link = "log"),na.action = na.omit)
  
  # --- Step 2: Extract fixed and random effects ---
  Mu1= fixef(Model)[1]              # Fixed intercept (mean on log scale)
  G_var= as.data.frame(VarCorr(Model))
  
  # Extract between-person (random intercept) and within-person (residual) variance
  Var_b= G_var[1, "vcov"]           # Between-person variance
  Var_w= G_var[2, "vcov"]           # Within-person variance
  
  # --- Step 3: Prepare log-transformed variable ---
  data$log_intake= log(data[[intake_col]])
  
  # --- Step 4: Compute mean of log-intake per person ---
  data= data %>%
    group_by(!!sym(id_col)) %>%
    mutate(
      n_recall = n(),
      MeanG = mean(log_intake, na.rm = TRUE)
    ) %>%
    ungroup()
  
  # --- Step 5: Determine number of recalls per subject ---
  # If user doesn't specify 'r', use each individual's actual number of recalls
  data$r_used= if (is.null(r)) data$n_recall else r
  
  # --- Step 6: Compute habitual intake in log scale ---
  data$GIntake= Mu1 + (data$MeanG - Mu1) * sqrt(Var_b / (Var_b + Var_w / data$r_used))
  
  # --- Step 7: Back-transform habitual intake ---
  data$Ghabitual= exp(data$GIntake)
  
  # --- Step 8: Summarize habitual intake by ID ---
  habitual_summary= data %>%
    group_by(!!sym(id_col)) %>%
    summarise(
      n_recall = first(n_recall),
      Habitual_Intake = mean(Ghabitual, na.rm = TRUE)
    )
  
  # --- Step 9: Return results ---
  return(list(
    model = Model,
    variance_components = G_var,
    habitual_data = data[, c(id_col, recall_col, intake_col, "Ghabitual")],
    summary_by_ID = habitual_summary
  ))
}
# result1= calc_habitual_gamma(data = data,id_col = "ID",recall_col = "Recallno",intake_col = "Energykcal")
# result1
# Print("Estimated Habitual Intake using Gamma Method:")
# summary(result1$summary_by_ID$Habitual_Intake)
#
#
#################################################
##--- Habitual Intake Function - NRC Method ---##
#################################################
calc_habitual_nrc= function(data, id_col, Recall, intake_col) {
  library(lme4)
  library(dplyr)
  
  data[[id_col]]= as.factor(data[[id_col]])
  
  # ---- Step 1: Calculate number of recalls per participant ----
  recall_counts= data %>%
    group_by(!!sym(id_col)) %>%
    summarise(n_recalls = n_distinct(!!sym(Recall)))
  
  # Merge recall counts back into data
  data= data %>%
    left_join(recall_counts, by = id_col)
  
  # ---- Step 2: Fit model once (using all data) ----
  formula= as.formula(paste(intake_col, "~ (1|", id_col, ")", sep = ""))
  Model= lmer(formula, data = data)
  
  # ---- Step 3: Extract variance components ----
  Var= as.data.frame(VarCorr(Model))
  Varb= Var[1, "vcov"]  # Between-person variance
  Vare= Var[2, "vcov"]  # Within-person variance
  
  # ---- Step 4: Calculate individual mean intake ----
  data$Mean= ave(data[[intake_col]], data[[id_col]], FUN = function(x) mean(x, na.rm = TRUE))
  mean_trans= mean(data[[intake_col]], na.rm = TRUE)
  
  # ---- Step 5: Compute habitual intake separately for each recall count ----
  all_results= list()
  for (r_val in sort(unique(data$n_recalls))) {
    subset_data= data[data$n_recalls == r_val, ]
    subset_data$Thabitual= mean_trans + 
      (subset_data$Mean - mean_trans) * sqrt(Varb / (Varb + Vare / r_val))
    all_results[[as.character(r_val)]]= subset_data
  }
  
  # ---- Step 6: Combine all results ----
  final_data= bind_rows(all_results)
  
  # ---- Step 7: Return results ----
  return(list(
    model = Model,
    variance_components = Var,
    Thabitual_data = final_data[, c(id_col, Recall, "n_recalls", "Thabitual")]
  ))
}

# calc_habitual_nrc(data = data,id_col = "ID",Recall = "Recallno",intake_col = "best_x")
#
# result2 = calc_habitual_nrc(data = data,id_col = "ID",Recall = "Recallno",intake_col = "best_x")
# d5=result2$Thabitual_data
# d5$Original= a$back_transform(d5$Thabitual)
#
# data= merge(data,d5[,c("ID","Recallno","Thabitual","Original")],by = c("ID","Recallno"),all.x = T)
# Print("Estimated Habitual Intake using NRC Method:")
# summary(data$Original)
#
#
################################################################################################################
##--- Habitual Intake Function - Two-part (ISUF) method for Infrequent foods -- probability x positive intake ---##
################################################################################################################
habitual_intake_two_part = function(data, id_col = "ID", recall_col = "Recall", nutrient_col) {
  # --- Load required packages ---
  suppressPackageStartupMessages({
    library(dplyr)
    library(VGAM)
    library(extraDistr)
    library(lme4)
  })
  
  # Initialize list to store model summaries
  model_summaries = list()
  
  # --- Step 1: Normalize column names and check for existence ---
  names(data) = trimws(names(data))
  lower_names = tolower(names(data))
  
  id_col_match = which(lower_names == tolower(id_col))
  recall_col_match = which(lower_names == tolower(recall_col))
  nutrient_col_match = which(lower_names == tolower(nutrient_col))
  
  missing_cols = c()
  if (length(id_col_match) == 0) missing_cols = c(missing_cols, paste0("ID (specified as '", id_col, "')"))
  if (length(recall_col_match) == 0) missing_cols = c(missing_cols, paste0("Recall (specified as '", recall_col, "')"))
  if (length(nutrient_col_match) == 0) missing_cols = c(missing_cols, paste0("Nutrient (specified as '", nutrient_col, "')"))
  
  if (length(missing_cols) > 0) {
    stop(paste0("Column(s) not found in data: ", paste(missing_cols, collapse = ", "),
                ". Please check the spelling and casing of your column names in the input data frame."))
  }
  
  id_col = names(data)[id_col_match]
  recall_col = names(data)[recall_col_match]
  nutrient_col = names(data)[nutrient_col_match]
  
  message("Detected columns: ",
          paste(c(id_col, recall_col, nutrient_col), collapse = ", "))
  
  # --- Step 2: Compute number of recalls per participant ---
  recall_freq = data %>%
    group_by(.data[[id_col]]) %>%
    summarise(`No_of_recalls` = n(), .groups = 'drop')
  
  # --- Step 3: Compute frequency of non-zero intakes (consumption frequency) ---
  freq_data = data %>%
    group_by(.data[[id_col]]) %>%
    summarise(freNutrient = sum(.data[[nutrient_col]] > 0, na.rm = TRUE), .groups = 'drop') %>%
    left_join(recall_freq, by = id_col)
  
  # --- Step 4, 5, 6: Dynamic Beta-binomial Fitting and Probability Calculation ---
  
  message("Fitting dynamic Beta-binomial models...")
  
  unique_recalls = unique(freq_data$`No_of_recalls`)
  fdata_list = list()
  model_summaries$Probability_Models = list()
  
  for (r_i in unique_recalls) {
    # 4. Dynamically split data for a specific number of recalls (r_i)
    fdata_r = subset(freq_data, `No_of_recalls` == r_i)
    
    if (nrow(fdata_r) > 0) {
      # 5. Fit Beta-binomial model for this r_i group
      betaFit_r = tryCatch({
        vglm(cbind(freNutrient, r_i - freNutrient) ~ 1, betabinomialff(imethod = 1), data = fdata_r)
      }, error = function(e) {
        warning(paste("Beta-binomial fit failed for r =", r_i, ". Skipping group."))
        return(NULL)
      })
      
      if (!is.null(betaFit_r)) {
        # Store model summary
        model_summaries$Probability_Models[[paste0("Recall_r_", r_i)]] = summary(betaFit_r)
        
        # 6. Compute probability of consumption for the r_i group
        alpha_r = Coef(betaFit_r)[1]
        beta_r = Coef(betaFit_r)[2]
        
        fdata_r$Prob = pbbinom(
          fdata_r$freNutrient, r_i,
          alpha = alpha_r,
          beta = beta_r
        )
        fdata_list[[as.character(r_i)]] = fdata_r
      }
    }
  }
  
  if (length(fdata_list) == 0) {
    stop("Beta-binomial model failed for all unique recall counts. Check consumption frequency data.")
  }
  fdata_New = bind_rows(fdata_list)
  
  # --- Step 7: Gamma regression for positive intakes (L-P Method) ---
  message("Fitting Gamma mixed model for positive intakes...")
  dataP = subset(data, data[[nutrient_col]] > 0) 
  
  if (nrow(dataP) < 10) stop("Too few positive intake observations for Gamma model (n < 10).")
  
  modelP = glmer(
    formula = as.formula(paste0(nutrient_col, " ~ (1|", id_col, ")")),
    data = dataP,
    family = Gamma(link = "log")
  )
  
  # Store model summary for Positive Intake
  model_summaries$Positive_Intake_Model = summary(modelP)
  
  MuP = fixef(modelP)
  G_var = as.data.frame(VarCorr(modelP))
  
  dataP$logNutrient = log(dataP[[nutrient_col]])
  dataP$MeanLG = with(dataP, ave(logNutrient, dataP[[id_col]], FUN = mean, na.rm = TRUE))
  
  recall_table = table(data[[id_col]])
  r = mean(recall_table)
  
  dataP$GIntake = MuP + (dataP$MeanLG - MuP) *
    sqrt(G_var[1, "vcov"] / (G_var[1, "vcov"] + G_var[2, "vcov"] / r))
  
  dataP$habitual = exp(dataP$GIntake)
  
  dataP1 = aggregate(dataP, by = list(dataP[[id_col]]), FUN = mean, na.rm = TRUE)
  names(dataP1)[1] = id_col
  
  # --- Step 8: Combine consumer and non-consumer data ---
  FreqC = subset(fdata_New, freNutrient > 0)
  FreqNC = subset(fdata_New, freNutrient == 0)
  
  DataC = merge(FreqC, dataP1[, c(id_col, "habitual")], by = id_col)
  DataNC = cbind(FreqNC, habitual = rep(0, nrow(FreqNC)))
  
  DataFinal = rbind(DataC, DataNC)
  DataFinal$Hab = DataFinal$Prob * DataFinal$habitual
  
  message("✅ Habitual intake estimated successfully.")
  
  # --- Final Return ---
  return(list(
    DataFinal = DataFinal,
    ModelSummaries = model_summaries
  ))
}
# result3= habitual_intake_two_part(data = data,id_col = "ID",recall_col = "Recallno",nutrient_col = "VitaminB12mcg")
# #
# data= merge(data,result3[,c("ID","Hab")],by = c("ID"),all.x = T)
# Print("Estimated Habitual Intake using Two-part (ISUF) method:")
# summary(data$Hab)
#
#