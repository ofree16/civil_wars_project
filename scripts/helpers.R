library(tidyverse)
library(haven)


### fties function      AI DISCLOSURE NOTICE: claude wrote the first draft of this function, though I changed it a lot before implementation
convert_ties <- function(data){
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