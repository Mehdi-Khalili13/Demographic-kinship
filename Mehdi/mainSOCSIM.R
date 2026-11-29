#----------------------------------------------------------------------------------------------------
# Functions to Write SOCSIM fertility and mortality input rate files using HFD and HMD data

#----------------------------------------------------------------------------------------------------
# Create a sub-folder called "rates" to save the rate files if it does not exist.
ifelse(!dir.exists("rates"), dir.create("rates"), FALSE)
# If the sub-folder name changes, 
# it must be also changed in the functions when opening the output file connection

# Prevent scientific notation
options(scipen=999999)

#----------------------------------------------------------------------------------------------------
#### Write SOCSIM input fertility rates from HFD ----

write_socsim_rates_HFD <- function(Country) {
  
  # Read HFD ASFR
  ASFR <- read.table(file = paste0("Input/", Country,"asfrRR.txt"), 
                     as.is=T, header=T, skip=2, stringsAsFactors=F)
  
  # Wrangle data and compute monthly fertility rates
  ASFR <- 
    ASFR %>% 
    mutate(Age = case_when(Age == "12-" ~ "12",
                           Age == "55+" ~ "55", 
                           TRUE ~ Age),
           Age = as.numeric(Age), 
           Age_up = Age + 1, # SOCSIM uses the upper age bound
           Month = 0, 
           ASFR_mo = ASFR/12) %>% 
    select(-ASFR)
  
  # Add rows with rates = 0 for ages 0-12 and 56-111
  ASFR <- 
    ASFR %>% 
    group_by(Year) %>% 
    group_split() %>% 
    map_df(~ add_row(.x,
                     Year = unique(.x$Year), 
                     Age = 0, Age_up = 12,  Month = 0, ASFR_mo = 0.0, 
                     .before = 1)) %>% 
    group_by(Year) %>% 
    group_split() %>% 
    map_df(~ add_row(.x, 
                     Year = unique(.x$Year), 
                     Age = 56, Age_up = 111, Month = 0, ASFR_mo = 0.0, 
                     .after = 45)) %>% 
    ungroup() %>% 
    select(-Age)
  
  # Extract the years available in HFD
  years <- ASFR %>% pull(Year) %>% unique()
  
  # Row numbers corresponding to sequence of years of age in ASFR
  rows_ageF <- ASFR %>% pull(Age_up) %>% unique() %>% seq_along()
  
  
  ## Write the fertility rate files for each year
  
  for(Year in years) {
    
    # Find the index of each year of the iteration
    n <- which(Year == years)
    n_row <- (n-1)*46 + rows_ageF
    
    # Open an output file connection
    outfilename <- file(paste0("rates/",Country,"fert",Year), "w") 
    # without ".txt" specification as the original files had no format. 
    
    # Include country and year of the corresponding rates
    cat(c("** Period (Monthly) Age-Specific Fertility Rates for", Country, "in", Year, "\n"), 
        file = outfilename)
    cat(c("* Retrieved from the Human Fertility Database, www.humanfertility.org", "\n"), 
        file = outfilename)
    cat(c("* Max Planck Institute for Demographic Research (Germany) and", "\n"), 
        file = outfilename)
    cat(c("* Vienna Institute of Demography (Austria)", "\n"), 
        file = outfilename)
    cat(c("* Data downloaded on ", format(Sys.time(), format= "%d %b %Y %X %Z"), "\n"), 
        file = outfilename)
    cat(c("** NB: The original HFD annual rates have been converted into monthly rates", "\n"), 
        file = outfilename)
    cat(c("** The open age interval (55+) is limited to one year [55-56)", "\n"), 
        file = outfilename)
    cat("\n", file = outfilename)
    
    # Print birth rates (single females)
    cat("birth", "1", "F", "single", "0", "\n", file = outfilename)
    for(i in n_row) {
      cat(c(as.matrix(ASFR)[i,-1], "\n"), file = outfilename) }
    cat("\n", file = outfilename)
    
    # Print birth rates (married females)
    cat("birth", "1", "F", "married", "0", "\n", file = outfilename)
    for(i in n_row) {
      cat(c(as.matrix(ASFR)[i,-1],"\n"), file = outfilename) }
    
    close(outfilename)
    
  }
  
}


#----------------------------------------------------------------------------------------------------
#### Write SOCSIM input mortality rates from HMD ----


 <- function(Country) {
  
  # Read HMD female life tables
  ltf <- read.table(file= paste0("Input/","fltper_1x1.txt"),
                    as.is=T, header=T, skip=2, stringsAsFactors=F)
  
  # Read HMD male life tables
  ltm <- read.table(file= paste0("Input/", "mltper_1x1.txt"),
                    as.is=T, header=T, skip=2, stringsAsFactors=F)
  
  # Wrangle data and compute monthly mortality probabilities
  ASMP <- 
    ltf %>% 
    select(Year, Age, qx) %>% 
    left_join(ltm %>% select(Year, Age, qx), 
              by = c("Year","Age"), suffix = c("_F","_M")) %>% 
    mutate(Age = case_when(Age == "110+" ~ "110",
                           TRUE ~ Age),
           Age = as.numeric(Age), 
           qx_Fmo = ifelse(Age == 110, qx_F/12, 1-(1-qx_F)^(1/12)),
           qx_Mmo = ifelse(Age == 110, qx_M/12, 1-(1-qx_M)^(1/12)), 
           Age_up = Age + 1, # SOCSIM uses the upper age bound
           Month = 0) %>% 
    select(c(Year, Age_up, Month, qx_Fmo, qx_Mmo))
  
  # Extract the years available in HMD
  years <- ASMP %>% pull(Year) %>% unique()
  
  # Row numbers corresponding to sequence of years of age in ASMP
  rows_ageM <- ASMP %>% pull(Age_up) %>% unique() %>% seq_along()
  
  
  ## Write the mortality rate files for each year
  
  for(Year in years) {
    
    # Find the index of each year of the iteration
    n <- which(Year == years)
    n_row <- (n-1)*111 + rows_ageM
    
    # Open an output file connection
    outfilename <- file(paste0("rates/",Country,"mort",Year), "w") 
    # without ".txt" specification as the original files had no format. 
    
    # Include country and year of the corresponding probabilities
    cat(c("** Period (Monthly) Age-Specific Probabilities of Death for", Country, "in", Year, "\n"), 
        file = outfilename)
    cat(c("* Retrieved from the Human Mortality Database (Life tables), www.mortality.org.", "\n"), 
        file = outfilename)
    cat(c("* Max Planck Institute for Demographic Research (Germany),", "\n"), 
        file = outfilename)
    cat(c("* University of California, Berkeley (USA),", "\n"), 
        file = outfilename)
    cat(c("* and French Institute for Demographic Studies (France)", "\n"), 
        file = outfilename)
    cat(c("* Data downloaded on ", format(Sys.time(), format= "%d %b %Y %X %Z"), "\n"), 
        file = outfilename)
    cat(c("** NB: The original HMD annual probabilities have been converted into monthly probabilities", "\n"), 
        file = outfilename)
    cat(c("** The open age interval (110+) is limited to one year [110-111)", "\n"), 
        file = outfilename)
    cat("\n", file = outfilename)
    
    # Print mortality probabilities (single females)
    cat("death", "1", "F", "single", "\n", file = outfilename)
    for(i in n_row) {
      cat(c(as.matrix(ASMP)[i,-c(1,5)], "\n"), file = outfilename) }
    cat("\n", file = outfilename)
    
    # Print mortality probabilities (single males)
    cat("death", "1", "M", "single", "\n", file = outfilename)
    for(i in n_row) {
      cat(c(as.matrix(ASMP)[i,-c(1,4)], "\n"), file = outfilename) }
    
    close(outfilename)
    
  }
}








library(rsocsim)

# create a new folder for all the files related to a simulation.
# this will be in your home- or user-directory:
folder = rsocsim::create_simulation_folder()

# create a new supervisory-file. supervisory-files tell socsim what
# to simulate. create_sup_file will create a very basic supervisory file
# and it copies some rate-files that will also be needed into the 
# simulation folder:
supfile = rsocsim::create_sup_file(folder)

# Choose a random-number seed:
seed = 300

# Start the simulation:
rsocsim::socsim(folder,supfile,seed)


source("functions.R")


write_socsim_rates_HFD(Country = "USA") 
write_socsim_rates_HMD(Country = "USA")

size_opop <-  20000

# Create data.frame with 14 columns and nrows = size_opop
presim.opop <- setNames(data.frame(matrix(data = 0, ncol = 14, nrow = size_opop)), 
                        c("pid","fem","group","nev","dob","mom","pop",
                          "nesibm","nesibp","lborn","marid","mstat","dod","fmult"))

# Add pid 1:sizeopop
presim.opop$pid <- 1:size_opop

# Add sex randomly
presim.opop$fem <- sample(0:1, nrow(presim.opop), replace = T)

# Add group 1 for all individuals
presim.opop$group <- 1

# Add random dates of birth (max age around 50)
presim.opop$dob <- sample(600:1200, nrow(presim.opop), replace = T)

# Write initial population for pre-simulation (without fertility multiplier)
write.table(presim.opop, "presim.opop", row.names = F, col.names = F)


## Create an empty data frame for presim.omar
presim.omar <- data.frame()

# Write empty omar for pre-simulation
write.table(presim.omar, "presim.omar", row.names = F, col.names = F)

# Specify the folder where the supervisory and the rate files are. 
# If the R session is running through the project, you can use the following command. 
folder <- getwd()

# Type the name of the supervisory file  stored in the above folder:
supfile <- "socsim_USA.sup"

# Choose a seed number (today's date) for the simulation:
seed <- "120423"

# Run a single SOCSIM-simulation with a given folder and the provided supervisory file
# using the "future" process method
rsocsim::socsim(folder, supfile, seed, process_method = "future")

## Read the opop file using the read_opop function
opop <- rsocsim::read_opop(folder = getwd(), supfile = "socsim_USA.sup", 
                           seed = "120423", suffix = "",  fn = NULL)
## Read the omar file using the read_opop function
omar <- rsocsim::read_omar(folder = getwd(), supfile = "socsim_USA.sup", 
                           seed = "120423", suffix = "",  fn = NULL)
# Estimate age-specific fertility rates
asfr_sim <- rsocsim::estimate_fertility_rates(opop = opop,
                                              final_sim_year = 2020, #[Jan-Dec]
                                              year_min = 1935, # Closed [
                                              year_max = 2020, # Open )
                                              year_group = 5, 
                                              age_min_fert = 10, # Closed [
                                              age_max_fert = 55, # Open )
                                              age_group = 5) #[,)

# Estimate age-specific mortality rates
asmr_sim <- rsocsim::estimate_mortality_rates(opop = opop, 
                                              final_sim_year = 2020, # [Jan-Dec]
                                              year_min = 1935, # Closed
                                              year_max = 2020, # Open )
                                              year_group = 5,
                                              age_max_mort = 110, # Open )
                                              age_group = 5) #[,)
# Choose years to plot (in intervals).
yrs_plot <- c("[1935,1940)", "[1980,1985)", "[2015,2020)") 

# Get the age levels to define them before plotting and avoid wrong order
age_levels <- levels(asmr_sim$age)

bind_rows(asfr_sim %>%
            mutate(rate = "ASFR",                   
                   sex = "female"),
          asmr_sim %>% 
            mutate(rate = "ASMR") %>% 
            filter(sex == "female")) %>% 
  mutate(age = factor(as.character(age), levels = age_levels)) %>% 
  # Filter rates of 0, infinite (N_Deaths/0_Pop) and NaN (0_Deaths/0_Pop) values
  filter(socsim !=0 & !is.infinite(socsim) & !is.nan(socsim)) %>% 
  filter(year %in% yrs_plot) %>% 
  ggplot(aes(x = age, y = socsim, group = year, colour = year)) +
  geom_line(linewidth = 1) +
  facet_wrap(. ~ rate, scales = "free") + 
  facetted_pos_scales(y = list(ASFR = scale_y_continuous(),
                               ASMR =  scale_y_continuous(trans = "log10"))) +
  theme_bw() +
  scale_x_discrete(guide = guide_axis(angle = 90)) +
  labs(title = "Age-Specific Fertility and Mortality Rates for Women in the USA \n retrieved from a SOCSIM microsimulation, 1933-2020",
       x = "Age", y = "Estimate")
ame values to HFD data
# Year breaks. Extract all the unique numbers from the intervals. 
year_breaks_fert <- unique(as.numeric(str_extract_all(asfr_sim$year, "\\d+", simplify = T)))

# Year range to filter HFD data
year_range_fert <- min(year_breaks_fert):max(year_breaks_fert-1)

# Age breaks of fertility rates. Extract all the unique numbers from the intervals 
age_breaks_fert <- unique(as.numeric(str_extract_all(asfr_sim$age, "\\d+", simplify = T)))

# Read the same HFD file used to write the input fertility files
HFD <- read.table(file = "Input/USAasfrRR.txt", 
                  as.is=T, header=T, skip=2, stringsAsFactors=F)

# Wrangle data and compute monthly fertility rates
HFD <- HFD %>% 
  mutate(Age = case_when(Age == "12-" ~ "12",
                         Age == "55+" ~ "55", 
                         TRUE ~ Age),
         Age = as.numeric(Age)) %>% 
  filter(Year %in% year_range_fert) %>% 
  mutate(year = cut(Year, breaks = year_breaks_fert, 
                    include.lowest = F, right = F, ordered_results = T),
         age = cut(Age, breaks = age_breaks_fert, 
                   include.lowest = F, right = F, ordered_results = T)) %>% 
  filter(!is.na(age)) %>% 
  group_by(year, age) %>%
  summarise(ASFR = mean(ASFR)) %>%
  ungroup() %>%
  mutate(Source = "HFD/HMD", 
         Rate = "ASFR")

# Wrangle SOCSIM data
SocsimF <- asfr_sim %>% 
  rename(ASFR = socsim) %>% 
  mutate(Source = "SOCSIM",
         Rate = "ASFR")
# Extract year and age breaks used in the estimate_mortality_rates() to apply the same values to HMD data
# Year breaks. Extract all the unique numbers from the intervals 
year_breaks_mort <- unique(as.numeric(str_extract_all(asmr_sim$year, "\\d+", simplify = T)))

# Year range to filter HMD data
year_range_mort <- min(year_breaks_mort):max(year_breaks_mort-1)

# Age breaks of mortality rates. Extract all the unique numbers from the intervals 
age_breaks_mort <- unique(as.numeric(str_extract_all(asmr_sim$age, "\\d+", simplify = T)))


# Read the same HMD female life table 1x1 file used to write the input mortality files
ltf <- read.table(file="Input/fltper_1x1.txt",
                  as.is=T, header=T, skip=2, stringsAsFactors=F)

# Read the same HMD male life table 1x1 file used to write the input mortality files
ltm <- read.table(file="Input/mltper_1x1.txt",
                  as.is=T, header=T, skip=2, stringsAsFactors=F)

# Wrangle HMD life tables
HMD <- ltf %>%
  select(Year, Age, mx) %>%
  mutate(Sex = "Female") %>% 
  bind_rows(ltm %>% 
              select(Year, Age, mx) %>%  
              mutate(Sex = "Male")) %>% 
  mutate(Age = ifelse(Age == "110+", "110", Age),
         Age = as.numeric(Age)) %>% 
  filter(Year %in% year_range_mort) %>% 
  mutate(year = cut(Year, breaks = year_breaks_mort, 
                    include.lowest = F, right = F, ordered_results = T),
         age = cut(Age, breaks = age_breaks_mort, 
                   include.lowest = F, right = F, ordered_results = T)) %>%
  filter(!is.na(age)) %>% 
  group_by(year, Sex, age) %>% 
  summarise(mx = mean(mx)) %>%
  ungroup() %>% 
  mutate(Source = "HFD/HMD",
         Rate = "ASMR")

# Wrangle SOCSIM data
SocsimM <- asmr_sim %>% 
  rename(mx = socsim) %>% 
  mutate(Sex = ifelse(sex == "male", "Male", "Female"),
         Source = "SOCSIM",
         Rate = "ASMR") %>% 
  select(year, Sex, age,  mx, Source, Rate)
# Plotting ASFR and ASMR (for females) from HFD/HMD vs SOCSIM 
bind_rows(HFD %>% rename(Estimate = ASFR), 
          SocsimF %>% rename(Estimate = ASFR)) %>% 
  mutate(Sex = "Female") %>%   
  bind_rows(HMD %>% rename(Estimate = mx),
            SocsimM %>% rename(Estimate = mx)) %>% 
  # Filter rates of 0, infinite (N_Deaths/0_Pop) and NaN (0_Deaths/0_Pop) values
  filter(Estimate != 0 & !is.infinite(Estimate) & !is.nan(Estimate)) %>% 
  filter(Sex == "Female") %>% 
  mutate(age = factor(as.character(age), levels = age_levels)) %>%
  filter(year %in% yrs_plot) %>% 
  ggplot(aes(x = age, y = Estimate, group = interaction(year, Source)))+
  facet_wrap(. ~ Rate, scales = "free") + 
  geom_line(aes(colour = year, linetype = Source), linewidth = 1)+
  scale_linetype_manual(values = c("HFD/HMD" = "solid","SOCSIM" = "11")) +
  facetted_pos_scales(y = list(ASFR = scale_y_continuous(),
                               ASMR =  scale_y_continuous(trans = "log10")))+
  scale_x_discrete(guide = guide_axis(angle = 90)) +
  labs(title = "Age-Specific Fertility and Mortality rates in the USA (1933-2020) \n retrieved from HFD, HMD and a SOCSIM simulation", 
       x = "Age") + 
  theme_bw()



#We won't discuss how this function works, but it uses the final simulation year (January-December)
#and the last simulated month to convert our monthly dates into yearly ones
asYr <- function(month, last_month=last_month, final_sim_year=final_sim_year) {
  return(final_sim_year - trunc((last_month - month)/12))
}

## Read the opop file using the read_opop function
opop <- rsocsim::read_opop(folder = getwd(), supfile = "socsim_USA.sup", 
                           seed = "120423", suffix = "",  fn = NULL)

omar <- rsocsim::read_omar(folder = getwd(), supfile = "socsim_USA.sup", 
                           seed = "120423", suffix = "",  fn = NULL)


#Parameters specific to this simulation: will need to be changed
last_month <- max(opop$dob) # Last simulated month
final_sim_year <- 2020

#Cleaning our population file
opop <- opop %>% 
  #Fixing dates of death for individuals still living at the end
  mutate(dod = if_else(dod == 0, last_month, dod)) %>%
  #Dates of birth and death in years for both individual and parents
  mutate(dob_year = asYr(dob, last_month=last_month, final_sim_year=final_sim_year),
         dod_year = asYr(dod, last_month=last_month, final_sim_year=final_sim_year))


#Estimate annual kin loss for women aged 25-39 in a particular year
getKinLoss <- function(year_of_interest, 
                       opop = opop, omar = omar){
  pid_data <- opop %>%
    #Remove those not alive in the year of interest
    filter(data.table::between(lower = dob_year, upper = dod_year, 
                               year_of_interest, incbounds = FALSE),
           #Filter to women
           fem == 1) %>%
    #Find the age of individuals alive
    mutate(age = year_of_interest - dob_year) %>%
    #Filter to women aged 25-39
    filter(data.table::between(lower = 25, upper = 39, age, 
                               incbounds = TRUE))
  #Find vector of person IDs
  pid_vec <- pid_data$pid
  
  #Use the built-in retrieve_kin function
  #We will not identify extended kin relationships (extra_kintypes)
  #Or separate kin by sex, but both can be estimated
  kin <- rsocsim::retrieve_kin(opop = opop, omar = omar, pid = pid_vec, 
                               extra_kintypes = NULL, kin_by_sex = FALSE)
  
  #From retrieve_kin, we get a list of lists named after the type of kin
  #We loop over all types of kin included
  temp <- bind_rows(lapply(1:length(kin), function(x) {
    #Find IDs of kin
    kin2 <- unlist(kin[[x]], use.names = FALSE)
    #Attach associated person IDs
    names(kin2) <- rep(pid_vec, unlist(lapply(kin[[x]], length)))
    #Find the years of birth of kin
    attr(kin2, "kin.dob.year") <- opop$dob_year[match(kin2, opop$pid)]
    #Now find the years of death of kin
    attr(kin2, "kin.dod.year") <- opop$dod_year[match(kin2, opop$pid)]
    #Use this to find which kin were alive in the previous year
    attr(kin2, "kin.alive.before.year_of_interest") <- 
      if_else(data.table::between(lower = attr(kin2, "kin.dob.year"), 
                                  upper = attr(kin2, "kin.dod.year"), 
                                  (year_of_interest-1), NAbounds = NA, 
                                  incbounds = FALSE), 
              TRUE, FALSE)
    #And use that to find which kin have died in this year
    attr(kin2, "kin.death.year_of_interest") <- 
      if_else(attr(kin2, "kin.dod.year") %in% year_of_interest, TRUE, FALSE)
    
    #Find the number of people who had a living relative in the previous year
    pid.withkin <- length(unique(names(kin2[attr(kin2,
                                                 "kin.alive.before.year_of_interest") 
                                            == TRUE])))
    
    #Find the number of individuals who have lost a relative
    pid.losekin <- length(unique(names(kin2[attr(kin2, "kin.death.year_of_interest") 
                                            == TRUE])))
    #Find the total number of individuals
    pid.total <- length(pid_vec)
    
    #Generate output as a tibble
    output <- tibble(kintype = names(kin[x]),
                     year = year_of_interest,
                     n_total = pid.total,
                     n_losekin = pid.losekin,
                     n_withkin = pid.withkin,
                     pc_losekin_total = 100*(n_losekin/n_total),
                     pc_withkin = 100*(n_withkin/n_total))
    return(output)
  }))
}

#Loop through and bind rows
full_data <- bind_rows(lapply(seq.int(from = 1950, to = 2010, 
                                      by = 10), 
                              function(x) getKinLoss(year_of_interest = x, 
                                                     opop = opop, 
                                                     omar = omar)))

#Clean this data slightly
kinloss_data <- full_data %>%
  #Clean names of kin
  mutate(kintype = if_else(kintype == "ggparents", "Great-grandparents", 
                           if_else(kintype == "gparents", "Grandparents", 
                                   if_else(kintype == "gchildren", "Grandchildren",
                                           kintype))),
         kintype = str_to_title(kintype)) 


kinloss_data %>% 
  #Create plot
  ggplot(aes(x = year, y = pc_losekin_total, color = kintype)) + 
  geom_line() +
  labs(x = "Year", y = "% of women aged 25-39 who lose a relative", 
       color = "Type of kin lost") +
  #Fix the axes
  scale_x_continuous(expand = c(0,0)) + 
  scale_y_continuous(expand = c(0,0)) +
  #Set a theme
  theme_bw() 

#Plot changes in kin availability
kinloss_data %>% 
  #Create plot
  ggplot(aes(x = year, y = pc_withkin, color = kintype)) + 
  geom_line() +
  labs(x = "Year", 
       y = "% of women aged 25-39 with a living relative in year (t-1)",
       color = "Type of relative") +
  #Fix the axes
  scale_x_continuous(expand = c(0,0)) + 
  scale_y_continuous(expand = c(0,0)) +
  #Set a theme
  theme_bw() 

