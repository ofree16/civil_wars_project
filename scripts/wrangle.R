library(tidyverse)
library(haven)

source("scripts/helpers.R")

colgan <- read_dta("data/raw/colgan_revolutions/Measuring Revolution.COLGAN.2012Nov.dta")
archigos <- read_tsv("data/raw/archigos/archigos_rough")
cow <- read.csv("data/raw/COW/INTRA-STATE WARS v5.1 CSV.csv")
cow_states <- read.csv("data/raw/COW/INTRA-STATE_State_participants v5.1 CSV.csv")

#chiang kai-shek getting exiled has caused me so much suffering

### COLGAN

colgan_relevant <- colgan |> #process colgan's data into a list of everyone who was revolutionary or succeeded a revolutionary
  
  #initial processing
  select(leader, revolutionaryleader, irregulartransition, radicalideology, foreigninstall, foundingleader, startdate, ccname, code, stabb, ccode) |>
  distinct() |> 
  mutate(    
    code = coalesce(na_if(code, ""), stabb), #for some reason some codes are missing. stabb works as a backup, but has problems with the ussr so isnt the main thing i used
    first_year = year(dmy(startdate)), #apparently "start_year" in the original dataset is when the state was founded, so this is the year from startdate)
  ) |> 
  
  #china coding changes
  filter(!str_detect(leader, "Li Tsung")) |> #drop li zongren to facilitate cks change
  mutate(
    leader = if_else(str_detect(leader, "Mao Tse"), "Mao Zedong", leader), #change to pinyin to match more common rendering
    is_cks = (leader == "Chiang Kai-shek"), #i do so much with him that this is most convenient
    code   = if_else(is_cks, "TAW", code), #change cks to always be taiwan to make his successor YKC instead of mao since thats where he actually stopped being a ruler
    ccode  = if_else(is_cks, 713, ccode),  #repeat for country code
    revolutionaryleader = if_else(is_cks, 1, revolutionaryleader), #repeat to make him still originally a kmt revolutionary after fleeing to taiwan
    first_year = if_else(is_cks, 1928, first_year), #repeat for start of reign
    code   = if_else(code == "TAI", "TAW", code), #fix an inconsistency to match archigos
    ccname = if_else(ccname == "Taiwan" | is_cks, "Republic of China", ccname), #change taiwan to RoC to clarify the new coding change
  ) |> 
  
  #yemen coding changes
  mutate(
    code = case_when(                                     #north and south yemen are coded really weirdly
      ccode == 678 & first_year < 1990 ~ "YAR",           #specifically, sometimes north yemen becomes regular yemen when it shouldnt be. this fixes that
      ccode == 680                        ~ "YPR",        #there are some other problems with the yemen data, but it seems no one there had a peaceful ending anyway
      .default = code                                     #so in practice they'll just be dropped later
    ),
  ) |> 
  
  #sudan changes
  filter(!(leader == "Nimeiri" & first_year == 1971)) |> #he was overthrown for a few days once and it causes him to show up twice, but id view that as one term
  
  #iran changes
  filter(code != "IRN" | !leader != "Ayatollah Khomeini") |>  #colgan doesnt handle the islamic republic system very naturally. i am going to code it simply by the ayatollah and drop the presidents
  
  #yugoslavia changes
  mutate(revolutionaryleader = if_else(str_detect(leader, "Tito"), 1, revolutionaryleader)) |>  #colgan disqualifies tito as a soviet imposition, but i credit his partisan movement as putting him in power
  
  #determine revolutionary status
  mutate(
    revolutionaryleader = case_when( #colgan doesn't include any national founders as revolutionaries. i think they can be
      revolutionaryleader == 0 & radicalideology == 1 & foreigninstall == 0 &   #founder of a country who meets all other reqs
        irregulartransition == 1 ~ 1,
      revolutionaryleader == 0 & radicalideology == 1 & foreigninstall == 0 &   #founder of a country who came to power via regular transition
        irregulartransition == 0 & foundingleader == 1 ~ 1,                     #i think the first leader of a country is categorically irregular for these purposes
      .default = revolutionaryleader      #colgan's coding seems mostly fitting barring the previous two disagreements
    ),

    #country-year codes
    obsid = str_c(code, "-", first_year) #this is the identifier for an indiviudal leader term and is the basis of comparison
  ) |> 
  

  #extra leaders
  bind_rows(
    tribble(
      ~leader,     ~ccname,     ~code, ~obsid,     ~transfer_year, ~first_year, ~revolutionaryleader,
      "Castro R.", "Cuba",      "CUB", "CUB-2008", 2008,2008,0,#these three were outside of the data set, eliminating the revolutionaries they succeeded.
      "Maduro",    "Venezuela", "VEN", "VEN-2013", 2013,2013,0,#colgan likely did this bc cow ends in 2014, so ending in 2004 gives 10 years of violence to analyze
      "Camara",    "Guinea",    "GIN", "GIN-2008", 2008,2008,0, #but i know in these three cases there were not civil wars that will meet my definition
                                                               #furthermore, since only eight figures were filtered out this way, and five of them would be filtered
                                                               #later anyway (museveni is still alive, gaddafi, barre, al-bashir, and mugabe lost power politically)
      
      "Khamenei",  "Iran",      "IRN", "IRN-1989", 1989,1989,0, #fix the iran succession from earlier
      
    )                                                         
  ) |>                                                        
 
  filter(lag(leader) != leader) |> #remove duplicate leader columns -- this causes problems later otherwise 
  
  #code successors
  group_by(code) |>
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
    
  #determine relevant leaders to keep
  arrange(obsid) |> 
  filter((!is.na(as_successor) | !is.na(as_revolutionary)) #must be a successor or a revolutionary
      &  (!is.na(as_successor) | lead(as_successor) == as_revolutionary) #if rev, must have known successor
      ) |>
  select(leader, ccname, obsid, as_revolutionary, as_successor, transfer_year, code, revolutionaryleader)

### ARCHIGOS
archigos_relevant <- archigos |> #process archigos into the extra traits we want from the selected colgan leaders
  select(
    #for coding purposes
    leader, obsid, idacr,
    #for analysis,
    entry, exit, exitcode,
    #numericals
    num.entry, num.exit, num.exitcode, num.posttenurefate, leadid,
    #extra info
    posttenurefate, prevtimesinoffice, gender, fties) |> 
  #basic coding
  mutate(
    obsid = case_when(
      idacr == "YEM" ~ str_replace(obsid, "YEM", "YAR"), #apply yemen fix on this side
      .default = str_sub(obsid, 1, 8), #handle multiple leaders per year
      ) 
  ) |> 
  
  #pakistan changes
  mutate(leader = if_else(leader == "Benazir Bhutto", "Bhutto Benazir", leader)) |> 
  
  #entire code block just to exile chiang bc im not very good at r
  mutate(
    is_cks = (leader == "Chiang Kai-shek"),
    obsid = if_else(is_cks, "TAW-1928", obsid),
    entry = if_else(is_cks, "Irregular", entry),
    exit = if_else(is_cks, "Natural Death", exit),
    exitcode = if_else(is_cks, "Regular", exitcode),
    num.entry = if_else(is_cks, 1, num.entry),
    num.exit = if_else(is_cks, 0, num.exit),
    num.exitcode = if_else(is_cks, 0, num.exitcode),
    posttenurefate = if_else(is_cks, "Missing: Natural Death within Six Months of Losing Office", posttenurefate),
    num.posttenurefate = if_else(is_cks, -777, num.posttenurefate),
    leadid = if_else(is_cks, "8244e7c8-1e42-11e4-b4cd-db5882bf8def", leadid),
    prevtimesinoffice = if_else(is_cks, 0, prevtimesinoffice),
    fties = if_else(is_cks, "Father of Chiang Ching-Kuo%82451898-1e42-11e4-b4cd-db5882bf8def", fties)
  ) |> select(!idacr) |>  distinct() |> 
  

#identify which of the multiple this year is in the colgan data set and drop the rest
  left_join(colgan_relevant |> select(obsid, colgan_leader = leader), by = "obsid", relationship = "many-to-many") |>
  mutate(name_match = leader == colgan_leader) |>
  group_by(obsid) |>
  mutate(no_name_match = n() > 1 & !any(name_match) & !is.na(colgan_leader)) |>
  filter(is.na(colgan_leader) | n() == 1 | name_match | no_name_match) |>
  ungroup() |> 
  select(-is_cks, -name_match, -no_name_match) |> 

#handle family relations
  convert_ties() |> 
  select(!leadid)   #no longer needed after this step
