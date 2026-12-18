library(tidyverse)
library(haven)


### fties function      AI DISCLOSURE NOTICE: this function was mostly written by claude, though I now fully understand it and could rewrite it myself from scratch if needed.
convert_ties <- function(data){ #data being ported in from archigos. idk what to call it
  lead_lookup <- data |>              #get all the obsids for a leader
    group_by(leadid) |> 
    summarize(tie_obsids = list(unique(obsid)), .groups = "drop")
  
  ties_vec <- data |> 
    select(obsid, fties) |> 
    filter(!is.na(fties), fties != "") |>
    mutate(tie_leadid = str_extract_all(fties, "(?<=%).*?def")) |>   #select all the leadids in a give fties
    unnest(tie_leadid) |> 
    left_join(lead_lookup, by = c("tie_leadid" = "leadid")) |> #match the obsids for the leadids
    unnest(tie_obsids) |> 
    group_by(obsid) |> 
    summarize(fties = list(unique(tie_obsids)), .groups = "drop")
  
  data |>                           #add back into archigos data
    select(-fties) |>
    left_join(ties_vec, by = "obsid")
}

#conversions
tostabb <- function(code) {
  state_system$stabb[match(code, state_system$ccode)]
}

toccode <- function(abb) {
  case_when(
    str_detect(abb, "YEM|YAR") ~ 678,
    str_detect("ZAR") ~ 490,
    str_detect("GMY|GFR") ~ 255,
    .default = state_system$ccode[match(abb, state_system$stabb)]
    )
}

tocname <- function(country) {
  if_else(
    country %in% state_system$ccode,
    state_system$statenme[match(country, state_system$ccode)],  #if given ccode
    state_system$statenme[match(country, state_system$stabb)]   #if given stabb
  )
}

#civil wars
next_war <- function(country, year = NULL, deaths = FALSE){
  if(is.null(year)) {
    year = as.integer(str_extract(country, "\\d+"))
    country = str_extract(country, "[A-z]+")
  }
  
  has_war <- function(year) str_c(country, "-", year) %in% (filter(war_years, civil_war == 1))$obsid
  
  get_wars <- function(year) war_years$WarNum[match(str_c(country, "-", year), war_years$obsid)]

  if(!deaths){  #for determining war occurence
    case_when(
      has_war(year - 1) ~ -2,         #already a war
      has_war(year)|
        has_war(year + 1) ~ 1,        #war within a year
      has_war(year + 2)|
        has_war(year + 3)|
        has_war(year + 4)|
        has_war(year + 5)|
        has_war(year + 6)|
        has_war(year + 7)|
        has_war(year + 8)|
        has_war(year + 9)|
        has_war(year + 10) ~ 10,      #war within 10 years
      .default = -1                   #no war within 10 years
    )
  } else { #for determining period deaths
    wars <- map(-1:10, \(n) get_wars(year + n)) |> 
      unlist() |> 
      unique()
    sum(COW$deaths[match(wars, COW$WarNum)], na.rm = TRUE)
  }
}

#clean data

clean_data <- function(data) {
  
  if(!"peaceful" %in% names(data)) data$peaceful <- FALSE
  
  data <- ungroup(data) |> 
  mutate(
    Transition = str_c(cname, ", ", transfer_year),
    Revolutionary = case_when(
      revolutionary == 0 ~ "No",
      revolutionary == 1 ~ "Yes",
      .default = "error"
    ),
    Forced_Out = case_when(
      forced_out ~ "Yes",
      .default = "No"
    ),
    Replacement_Selection_Procedure = replace_when(
      entry,
      is.na(entry) ~ "Unknown"
    ),
    Exit_Reason = replace_when(
      exit,
      exit == "Regular" ~ "Term ended normally"
    ),
  ) |> 
    select(
           Transition,
           Outgoing_Leader = outgoing,
           Incoming_Leader = incoming,
           Revolutionary,
           Replacement_Selection_Procedure,
           Next_Civil_War = civil_war,
           Deaths = deaths,
           Forced_Out,
           Exit_Reason,
           Fate_of_Outgoing_Leader = fate,
           #fties and prevtimesinoffice omitted due to coding issues.
           peaceful
           )
  
  if(data$peaceful[1]) select(data, !c(Forced_Out, peaceful))
  else select(data, !peaceful)
}

#make good looking table

print_clean <- function(data, header = "Selected Successions"){
  data |>
    clean_data() |> 
    slice_sample(n = 8) |> 
    gt() |> 
    cols_label_with(fn = \(x) str_replace_all(x, "_", " ")) |> 
    tab_header(
      title = header,
      subtitle = str_c("Random sample from ", nrow(data), " cases.") 
    ) |> 
    fmt_number(columns = Deaths, decimals = 0) |> 
    opt_stylize(color = "gray")
}