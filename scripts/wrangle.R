library(tidyverse)
library(haven)

source("scripts/helpers.R")

colgan_raw <- read_dta("data/raw/colgan_revolutions/Measuring Revolution.COLGAN.2012Nov.dta")
archigos_raw <- read_tsv("data/raw/archigos/archigos_rough")
cow_raw <- read.csv("data/raw/COW/INTRA-STATE WARS v5.1 CSV.csv")
state_system_raw <- read.csv("data/raw/COW/States2024/statelist2024.csv")

################################################################################
#                                                                              #
#                        AI DISCLOSURE NOTICE:                                 #
#                                                                              #
#    Some of the following code was written with assistance from Claude.       #
#    Nothing was directly copied, but early on in the project I relied         #
#    heavily on its explanations of syntax and the particulars of R in         #
#    implementing my own logic while I relearned R. The point where I          #
#    stopped using Claude's advice is marked as well. I used Sonnet 5.5        #
#    and can send the specific prompts relevant to a section on request.       #
#    A link to the full conversation would not be useful since it is very      #
#    long and only partially relevant, but I could provide one if requested.   #
#                                                                              #
################################################################################

#### state system ####
state_system <- state_system_raw |>      
  filter(endyear >= 1942) |>  #drop any state instance ending before WWII
  select(statenme, ccode, stabb = stateabb , styear) |>
  group_by(ccode) |> 
  arrange(styear) |> 
  slice_head() |> #drop duplicate states
  ungroup() |> 
  mutate(
    stabb = replace_when(stabb, 
                         stabb == "YAR" ~ "YEM",
                         stabb == "GFR" ~ "GMY",
                         ),
    statenme = replace_when(statenme,
                            stabb == "TAW" ~ "Republic of China",
                            stabb == "CHN" ~ "People's Republic of China",
                            stabb == "YEM" ~ "Yemen, North or United",
                            stabb == "YPR" ~ "Yemen, South",
                            stabb == "GMY" ~ "Germany, West or United",
                            stabb == "GDR" ~ "Germany, East",
    ),
  )

#### COLGAN ####

colgan <- colgan_raw |> #process colgan's data into a list of everyone who was revolutionary or succeeded a revolutionary
  
  #initial processing
  select(leader, revolutionaryleader, irregulartransition, radicalideology, foreigninstall, foundingleader, startdate, ccname, code = stabb, ccode) |> #there was early confusion between code and stabb so its sloppy in this block
  distinct() |> 
  mutate(    
    first_year = year(dmy(startdate)), #"start_year" in the original dataset is when the state was founded, this is the first year of the observed leader
  ) |> 
  
  #china coding changes
  filter(!str_detect(leader, "Li Tsung|Gongbo")) |> #drop li zongren to facilitate cks change & drop chen gongbo bc that was an unrecognized puppet state and shouldnt be in here to begin with
  mutate(
    leader = if_else(str_detect(leader, "Mao Tse"), "Mao Zedong", leader), #change to pinyin to match more common rendering
    is_cks = (leader == "Chiang Kai-shek"), #i do so much with him that this is most convenient
    code   = if_else(is_cks, "TAW", code), #change cks to always be taiwan to make his successor YKC instead of mao since thats where he actually stopped being a ruler
    ccode  = if_else(is_cks, 713, ccode),  #repeat for country code
    revolutionaryleader = if_else(is_cks, 1, revolutionaryleader), #repeat to make him still originally a kmt revolutionary after fleeing to taiwan
    first_year = if_else(is_cks, 1928, first_year), #repeat for start of reign
    code   = if_else(code == "TAI", "TAW", code), #fix an inconsistency to match archigos
    ccname = replace_when(ccname,
                          ccname == "Taiwan" | is_cks ~ "Republic of China", #implement a two china policy
                          ccname == "China" ~ "People's Republic of China"),
  ) |> 
  
  #yemen coding changes
  mutate(
    code = replace_when(code,
                        code == "YAR" ~ "YEM"),
    ccode = replace_when(ccode,
                         code == "YEM" ~ 678), #code all united & north yemens as the original yemen
  ) |>
  
  #sudan changes
  filter(!(leader == "Nimeiri" & first_year == 1971)) |> #he was overthrown for a few days once and it causes him to show up twice, but id view that as one term
  
  #iran changes
  filter(code != "IRN" | !leader != "Ayatollah Khomeini") |>  #colgan doesnt handle the islamic republic system very naturally. i am going to code it simply by the ayatollah and drop the presidents
  
  #yugoslavia changes
  mutate(revolutionaryleader = if_else(str_detect(leader, "Tito"), 1, revolutionaryleader)) |>  #colgan disqualifies tito as a soviet imposition, but i credit his partisan movement as putting him in power
  
  #benin changes
  mutate(
    leader = case_when(
      leader == "Soglo, C" ~ "Soglo, N",     #bro switched christopher and nicephore. but archigos left off their family ties so no one is perfect ig
      leader == "Soglo" ~ "Soglo, C",
      .default = leader
    )
  ) |> 
  
  #fiji changes
  mutate(code = if_else(code == "FJI", "FIJ", code)) |> 
  filter(!is.na(ccode)) |> #there are some blank rows here for some reason
  
  #romania changes
  mutate(code = if_else(code == "RUM", "ROM", code)) |> 
  
  #pakistan changes
  mutate(ccode = if_else(ccode == 769, 770, ccode)) |> 
  
  #dr congo changes
  mutate(code = replace_when(code, code == "ZAI" ~ "DRC")) |> 
  
  #ethiopia changes
  mutate(ccode = replace_when(ccode, ccode == 529 ~ 530)) |> #i have no idea why colgans data had it as 529 for a decade
  
  #germany
  mutate(
    code = replace_when(code,
                        code == "GFR" ~ "GMY"),    #I wonder why archigos doesn't just use GER.
    ccode = replace_when(ccode,
                         code == "GMY" ~ 255)
  ) |>
  
  #bangladesh changes
  mutate(first_year = (if_else(leader == "Ziaur Rahman", 1975, first_year))) |> 
  
  #russia/ussr changes
  mutate(code = if_else(code == "USR", "RUS", code)) |> 
  
  #vietnam change
  mutate(ccode = replace_when(ccode, code == "DRV" ~ 816)) |> 
  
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
  

  #extra leaders  - AI DISCLOSURE NOTICE: Claude formatted this section originally
  bind_rows(
    tribble(
      ~leader,     ~ccname,     ~code, ~obsid,     ~transfer_year, ~first_year, ~revolutionaryleader, ~ccode,
      #earlier on I wanted to add some missing leaders to finish out some long terms, but I changed my mind since I cannot sufficiently do this without adding bias or coding issues
      # "Castro R.", "Cuba",      "CUB", "CUB-2008", 2008,2008,0,
      # "Maduro",    "Venezuela", "VEN", "VEN-2013", 2013,2013,0,
      # "Camara",    "Guinea",    "GIN", "GIN-2008", 2008,2008,0,
      
      "Khamenei",  "Iran",      "IRN", "IRN-1989", 1989,1989,0,630, #fix the iran succession from earlier
      
    )                                                         
  ) |>                                                        
 
  # code successors
  distinct() |> 
  group_by(code) |>
  arrange(first_year) |>
  mutate(
    successor = case_when(
      is.na(lead(leader)) ~ "last",
      .default = lead(obsid)
      ),
    predecessor = case_when(
      is.na(lag(leader)) ~ "first",
      .default = lag(obsid)
    )

  ) |>
  ungroup() |>
  select(leader, obsid, successor, predecessor, stabb = code, revolutionaryleader, first_year)





#### ARCHIGOS ####
archigos <- archigos_raw |> #process archigos into the extra traits we want from the selected colgan leaders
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
    obsid = str_sub(obsid, 1, 8) #handle multiple leaders per year
  ) |> 
  
  #name detail changes
  mutate(leader = case_when(leader == "Benazir Bhutto" ~ "Bhutto Benazir",
                            leader == "Soglo" ~ "Soglo, C",
                            #leader ==
                            .default = leader),
         # #a yemen code change
         # obsid = if_else(idacr == "YEM", str_replace(obsid, "YEM", "YAR"), obsid), #apply yemen fix on this side
         ) |> 
  
  #entire code block just to exile chiang bc im not very good at r  --- addendum from way later: this could've been like two lines.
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
  

#identify which of the multiple this year is in the colgan data set and drop the rest    AI DISCLOSURE NOTICE: Claude wrote the first draft of this section
  left_join(colgan |> select(obsid, colgan_leader = leader), by = "obsid", relationship = "many-to-many") |>
  mutate(name_match = leader == colgan_leader) |>
  group_by(obsid) |>
  mutate(no_name_match = n() > 1 & !any(name_match) & !is.na(colgan_leader)) |>
  filter(is.na(colgan_leader) | n() == 1 | name_match | no_name_match) |>
  ungroup() |> 
  select(-is_cks, -name_match, -no_name_match) |> 

#handle family relations
  convert_ties() |> 
  select(!leadid) |>      #no longer needed after this step
  distinct()


message(setdiff(unique(colgan$ccode), state_system$ccode))    #test for missing country ccodes
message(setdiff(unique(colgan$stabb), state_system$stabb))  #test for missing country stabbs

#### COW civil wars ####
COW <- cow_raw |> 
  select(WarNum, ccode = CcodeA, WarName, StartYr1, EndYr1, StartYr2, EndYr2, StartYr3, EndYr3, StartYr4, EndYr4, deaths = TotalBDeaths, outcome = Outcome) |> 
  semi_join(state_system, by = "ccode") |> 
  mutate(stabb = tostabb(ccode))
  

##war years   AI DISCLOSURE NOTICE: claude guided me pretty heavily in how to write this section
war_years <- COW |>            #for each country and year, was there a civil war, and which civil war(s) was it?
  select(WarNum, stabb, StartYr1:EndYr4) |>
  pivot_longer(
    -c(WarNum, stabb),
    names_to = c(".value", "round"),
    names_pattern = "(StartYr|EndYr)(\\d)"
  ) |>
  filter(!is.na(StartYr), StartYr > 0) |>
  mutate(
    EndYr = if_else(is.na(EndYr) | EndYr <= 0, 2014, EndYr),
    year  = map2(StartYr, EndYr, \(s, e) s:e)
  ) |>
  unnest(year) |>
  filter(year >= 1940, year <= 2014) |>
  distinct(stabb, year, WarNum) |>
  group_by(stabb, year) |>
  summarize(WarNum = list(unique(WarNum)), civil_war = 1L, .groups = "drop") |> 
  complete(
    stabb = unique(state_system$stabb),
    year  = 1940:2014,
    fill  = list(civil_war = 0L)
  ) |> 
  mutate(
    obsid = str_c(stabb, "-", year)
  )

#############################################
#                                           # 
#           AI DISCLOSURE CUTOFF            #
#        NO MORE MAJOR AI USAGE             #
#          PAST THIS LINE. ONLY             #
#         REVIEW AND MINOR QUESTIONS        #
#                                           #
#############################################

#### successions ####

successions <- colgan |> 
  select(# commented are determined elsewhere. * = i finished it
    succid = obsid, #succession id format: STABB-(first year of outgoing rule) - example: YEM-1956
    outgoing = leader,
    #incoming *
    #cname - will be useful for readibility later *
    stabb,
    transfer_year = first_year, #will lead up later *
    revolutionary = revolutionaryleader,
    #num.civil_war - how many years until civil war, -1 = none in 10 years, -2 = already in civil war *
    #civil war - readable that *
    #deaths - how many deaths in new civil wars in the following 10 years *
    #forced_out - no if outgoing exited by natural death, disconnected assassination, voluntary resignation, or term ending
    #exit - the specifics of previous
    #exitcode - the more specifics of previous
    #fate - what happened to the outgoign leader afterward
    #num.exit
    #num.exitcode
    #num.fate
    #family_ties - did they incoming ties to a previous leader? 0 none, 1 to outgoing, 2 not to outgoing
    # predecessor, #this and following will be dropped in the final version but are needed for now
    # successor,
  ) |> 
  
  #add the rest of what we can get without joining data
  group_by(stabb) |> 
  arrange(transfer_year, .by_group = TRUE) |> 
  mutate(
    incoming = lead(outgoing),
    cname = tocname(stabb),
  ) |> 
  
  #handle self successions instances
  mutate(
    cut_counter = cumsum(outgoing != incoming) #increases for each row not getting cut
  ) |> 
  group_by(cut_counter, .add = TRUE) |> 
  mutate(
    transfer_year = first(transfer_year)
  ) |> 
  filter(outgoing != incoming) |> 
  
  #fix transfer_year
  group_by(stabb) |> 
  mutate(
    first_year_temp = transfer_year,   #in case we need it during this process
    transfer_year = lead(transfer_year),
  ) |> 
  ungroup() |> 
  
  #civil war handling
  
  rowwise() |> 
  mutate(
    num.civil_war = next_war(succid),
    civil_war = case_when(
      num.civil_war == -2 ~ "Already at war",
      num.civil_war == -1 ~ "No civil war within 10 years",
      num.civil_war == 1 ~ "Civil war within 1 year",
      num.civil_war == 10 ~ "Civil war within 10 years",
      .default = "Coding Error"
    ),
    deaths = next_war(succid, deaths = TRUE)     #NOTE: by coincidence, when filtering for revolutionary cases w/out ongoing civil war, there is no overlap in death windows. however, given a different input, death sums could duplicate.
  ) |> 
  
  # archigos info
  left_join(archigos, by = join_by(succid == obsid))
  

#"CAN-1968" %in% archigos$fties[[match("CAN-2015", archigos$obsid)]]

###successions (beyond is claudecode for now)
# successions <- colgan |>
#   filter(!is.na(as_successor)) |>
#   transmute(
#     as_revolutionary        = as_successor,
#     successor_id            = obsid,
#     successor               = leader,
#     successor_revolutionary = revolutionaryleader != 0,
#     stabb,
#     transfer_year
#   ) |>
#   left_join(
#     colgan |> select(obsid, revolutionary = leader),
#     by = c("as_revolutionary" = "obsid")
#   ) |>
#   left_join(
#     archigos |> select(obsid, exit, num.exit, exitcode, num.exitcode, posttenurefate, num.posttenurefate),
#     by = c("as_revolutionary" = "obsid")
#   ) |>
#   left_join(
#     archigos |> select(obsid, entry,num.entry),
#     by = c("successor_id" = "obsid")
#   )
# 
# war_years_only <- war_years |>
#   filter(civil_war == 1) |>
#   select(stabb, year)
# 
# war_check <- successions |>
#   select(successor_id, stabb, transfer_year) |>
#   left_join(war_years_only, by = "stabb", relationship = "many-to-many") |>
#   mutate(in_window = year >= transfer_year & year <= transfer_year + 10) |>
#   group_by(successor_id) |>
#   summarize(
#     next_war   = if (any(in_window, na.rm = TRUE)) min(year[in_window], na.rm = TRUE) - first(transfer_year) else -1,
#     war_before = any(year == transfer_year - 1, na.rm = TRUE),
#     .groups = "drop"
#   )
# 
# successions <- successions |>
#   left_join(war_check, by = "successor_id")
# 
# # # one row per war, with unknown deaths (COW uses negative codes) set to NA
# war_deaths <- COW |>
#   distinct(WarNum, deaths) |>
#   mutate(deaths = if_else(deaths < 0, NA, deaths))
# # 
# # # one row per country-year-war
# # war_ids <- war_years |>
# #   filter(civil_war == 1) |>
#   select(stabb, year, WarNum) |>
#   unnest(WarNum)
# 
# death_totals <- successions |>
#   select(successor_id, stabb, transfer_year) |>
#   inner_join(war_ids, by = "stabb", relationship = "many-to-many") |>
#   filter(year >= transfer_year, year <= transfer_year + 10) |>
#   distinct(successor_id, WarNum) |>               # count each war once per succession
#   left_join(war_deaths, by = "WarNum") |>
#   group_by(successor_id) |>
#   summarize(
#     war_deaths = sum(deaths, na.rm = TRUE),
#     n_wars     = n(),
#     .groups = "drop"
#   )
# 
# successions <- successions |>
#   left_join(death_totals, by = "successor_id") |>
#   mutate(
#     war_deaths = replace_na(war_deaths, 0),
#     n_wars     = replace_na(n_wars, 0)
#   )
# 
# write_rds(successions, "data/clean/successions.rds")
# write_csv(successions, "data/clean/successions.csv")