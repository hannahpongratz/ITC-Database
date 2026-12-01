# general information
# author: Hannah Pongratz (hannah.pongratz@uni-mannheim.de) & Martin Schoemann (martin.schoemann@tu-dresden.de)
# date: 2025-07-09
# script to combine all datasets into data file
# note: script assumes working directory in root of osf project


# R version 4.5.0
library(plyr) # Version 1.8.9
library(dplyr) # Version 1.1.4
library(readxl) # Version 1.4.5
library(stringr) # Version 1.5.1

rm(list = ls())
studies = list.dirs("data", recursive = F, full.names = F)
studies_info = read_xlsx("data/data_readme.xlsx")
all_data = data.frame(paper = character(0),
                      subj_idx = numeric(0),
                      subj_ident = character(0),
                      session = numeric(0),
                      sess_ident = character(0),
                      trial_idx = numeric(0),
                      ss_value = numeric(0), 
                      ss_time = numeric(0),
                      ll_value = numeric(0),
                      ll_time = numeric(0),
                      choice = logical(0),
                      rt = numeric(0),
                      subj_excl = logical(0),
                      subj_excl_ind = character(0),
                      trial_excl = logical(0),
                      trial_excl_ind = character(0),
                      age = numeric(0),
                      additional_conditions = character(0),
                      subset = numeric(0),
                      subset_label = character(0),
                      doi_publication = character(0),
                      link_data = character(0),
                      doi_data = character(0),
                      country = character(0),
                      currency = character(0),
                      time_unit = character(0),
                      procedure = character(0),
                      incentivization = character(0),
                      presentation_of_information = character(0),
                      additional_methods = character(0),
                      additional_interventions = character(0),
                      fixed_attributes = character(0),
                      time_pressure = logical(0),
                      time_pressure_cont = numeric(0),
                      subj_excl_criteria = character(0),
                      trial_excl_criteria = character(0),
                      missing_trials_absolute = numeric(0),
                      missing_trials_relative = numeric(0),
                      online_study = logical(0),
                      rt_in_full_seconds = logical(0),
                      rt_data_analyzed = logical(0),
                      comments = character(0)
)

names_to_include = names(all_data)

time_transformation = function(unit_init) {
  factor = c(seconds = 1/86400, minutes = 1/1440, hours = 1/24, days = 1, weeks = 7, months = 365/12, years = 365, decades = 3650)
  return(factor[tolower(unit_init)])
}

for (i in 1:length(studies)){
  
  study_data = read.csv(sprintf("data/%s/data_%s.csv",studies[i], studies[i]))
  names(study_data) <- tolower(names(study_data))
  study_inf = filter(studies_info, Foldername == studies[i])
  unique_subj_idx = unique(study_data$subj_idx)
  if (!is.element("subj_excl", names(study_data))){study_data$subj_excl = FALSE}
  if (!is.element("trial_excl", names(study_data))){study_data$trial_excl = FALSE}
  if (!is.element("trial_idx", names(study_data))){study_data$trial_idx = unlist(tapply(study_data, study_data$subj_idx,function(x){1:nrow(x)})) }
  if (!is.element("session", names(study_data))){study_data$session = 1}
  if (!is.element("subset", names(study_data))){study_data$subset =1}
  
  study_data <- study_data |> 
    mutate(
      paper = studies[i],
      choice = case_when(
        choice == "1" ~ 1,
        choice == "0" ~ 0,
        choice == "LL" ~ 1,
        choice == "SS" ~ 0,
        .default = NA
      ),
      ss_time = ss_time * time_transformation(tolower(study_inf$`Time Unit`[subset])),
      ll_time = ll_time * time_transformation(tolower(study_inf$`Time Unit`[subset])),
      # For easier handling a unique subject identifier and a unique session identifier are included in the aggregated data
      # These are not identical to the subj_idx variable included in the original datasets
      subj_ident = sprintf("%03d_%04d", i, sapply(as.list(subj_idx), function(x){which(unique_subj_idx == x)})),
      sess_ident = sprintf("%03d_%04d_%d", i, sapply(as.list(subj_idx), function(x){which(unique_subj_idx == x)}), session),
      trial_excl = as.logical(trial_excl),
      subj_excl = as.logical(subj_excl),
      subset_label = study_inf$`Subset Name`[subset],
      additional_methods = study_inf$`Additional Methods`[subset],
      doi_publication = study_inf$`DOI Publication`[subset],
      link_data = study_inf$`Link Data`[subset],
      doi_data = study_inf$`DOI Data`[subset],
      country = study_inf$Country[subset],
      currency = study_inf$Currency[subset],
      procedure = study_inf$Procedure[subset],
      incentivization = study_inf$Incentivization[subset],
      presentation_of_information = study_inf$`Presentation of Information`[subset],
      fixed_attributes = study_inf$`Fixed Attributes`[subset],
      time_pressure = ifelse(str_detect(study_inf$`Time Pressure`[subset], "Yes"), 1, 0),
      time_pressure_cont = ifelse(time_pressure == 1, as.numeric(str_extract(study_inf$`Time Pressure`[subset], "-?\\d+\\.?\\d*")), NA),
      subj_excl_criteria = study_inf$`Exclusion Criteria Subjects`[subset],
      trial_excl_criteria = study_inf$`Exclusion Criteria Trials`[subset],
      missing_trials_absolute = as.numeric(str_match(study_inf$`Missing Trials`[subset], "^\\d+")),
      missing_trials_relative = as.numeric(str_match(study_inf$`Missing Trials`[subset], "\\((.*?)%\\)")[,2]),
      online_study = ifelse(study_inf$`Online Study`[subset] == "Yes", 1, 0),
      rt_in_full_seconds = ifelse(study_inf$`RT in Full Seconds`[subset] == "Yes", 1, 0),
      rt_data_analyzed = ifelse(study_inf$`RT Data Analyzed`[subset] == "Yes", 1, 0),
      comments = study_inf$Comments[subset]
    ) 
  all_data = rbind.fill(all_data, study_data)
}

all_data <- all_data |>  dplyr::filter(
  dplyr::if_all(c(choice, rt, ll_time, ll_value, ss_time, ss_value), ~ !is.na(.))
)

save(all_data, file = "data/all_data.RData")
write.csv(all_data, file = "data/all_data.csv", row.names = FALSE)



