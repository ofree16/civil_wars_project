library(tidyverse)
library(haven)

colgan <- read_dta("data/raw/colgan_revolutions/Measuring Revolution.COLGAN.2012Nov.dta")
archigos <- read_tsv("data/raw/archigos/archigos_rough")
cow <- read.csv("data/raw/COW/INTRA-STATE WARS v5.1 CSV.csv")
cow_states <- read.csv("data/raw/COW/INTRA-STATE_State_participants v5.1 CSV.csv")

colgan_relevant <- colgan |> #process colgan's data into a list of everyone who was revolutionary or succeeded a revolutionary
  select(leader, revolutionaryleader, irregulartransition, radicalideology, foreigninstall, foundingleader, startdate, ccname, code, stabb, ccode) |>
  distinct() |> 
  mutate(
    revolutionaryleader = case_when( #colgan doesn't include any national founders as revolutionaries. i think they can be
      revolutionaryleader == 0 & radicalideology == 1 & foreigninstall == 0 &   #founder of a country who meets all other reqs
        irregulartransition == 1 ~ 1,
      revolutionaryleader == 0 & radicalideology == 1 & foreigninstall == 0 &   #founder of a country who came to power via regular transition
        irregulartransition == 0 & foundingleader == 1 ~ 1,                     #i think the first leader of a country is categorically irregular for these purposes
      .default = revolutionaryleader      #colgan's coding seems mostly fitting barring the previous two disagreements
    ),
    code = coalesce(na_if(code, ""), stabb), #for some reason some codes are missing. stabb works as a backup, but has problems with the ussr so isnt the main thing i used
    first_year = year(dmy(startdate)), #apparently "start_year" in the original dataset is when the state was founded, so this is the year from startdate
    code = case_when(                                     #north and south yemen are coded really weirdly
      ccode == 678 & first_year < 1990 ~ "YAR",           #specifically, sometimes north yemen becomes regular yemen when it shouldnt be. this fixes that
      ccode == 680                        ~ "YPR",        #there are some other problems with the yemen data, but it seems no one there had a peaceful ending anyway
      .default = code                                     #so in practice they'll just be dropped later
    ),
    obsid = str_c(code, "-", first_year) #country-year codes. no idea what obsid means but this matches archigos
  ) |> 
  filter(!(leader == "Nimeiri" & first_year == 1971)) |> #he was overthrown for a few days once and it causes him to show up twice, but id view that as one term
  bind_rows(
    tribble(
      ~leader,     ~ccname,     ~code, ~obsid,     ~transfer_year, ~first_year, ~revolutionaryleader,
      "Castro R.", "Cuba",      "CUB", "CUB-2008", 2008,2008,0,#these three were outside of the data set, eliminating the revolutionaries they succeeded.
      "Maduro",    "Venezuela", "VEN", "VEN-2013", 2013,2013,0,#colgan likely did this bc cow ends in 2014, so ending in 2004 gives 10 years of violence to analyze
      "Camara",    "Guinea",    "GIN", "GIN-2008", 2008,2008,0 #but i know in these three cases there were not civil wars that will meet my definition
    )                                                         #furthermore, since only eight figures were filtered out this way, and five of them would be filtered
  ) |>                                                        #later anyway (museveni is still alive, gaddafi, barre, al-bashir, and mugabe lost power politically)
  group_by(code) |>                                           #but i will keep an eye on these three bc they will push some boundaries (mostly camara)
  mutate(
    as_successor = case_when( #this is in two vars instead of one bc someone might be both a revolutionary and the successor to one
      lag(revolutionaryleader) != 0 ~ lag(obsid),
      .default = NA
    ),
    as_revolutionary = case_when(
      revolutionaryleader != 0 ~ obsid,
      .default = NA
    ),
    transfer_year = case_when(
      !is.na(as_successor) ~ first_year, #the year we start measuring civil war is the first year the successor was in power
      .default = NA
    )
  ) |> 
  ungroup() |> 
  arrange(obsid) |> 
  filter((!is.na(as_successor) | !is.na(as_revolutionary)) #must be a successor or a revolutionary
      &  (!is.na(as_successor) | lead(as_successor) == as_revolutionary) #if rev, must have known successor
      ) |>
  select(leader, ccname, obsid, as_revolutionary, as_successor, transfer_year, code, revolutionaryleader) |> 
  group_by(obsid) |>
  fill(everything(), .direction = "downup") |> #there are some duplicates for some reason where some are missing data.
  ungroup() |>                                 #this fixes that by filling in the duplicate data
  distinct()                                   #so now when we drop here it drops all of it
