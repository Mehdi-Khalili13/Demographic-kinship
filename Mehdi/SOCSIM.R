
# ============================================================
# SOCSIM SIMULATION
# ============================================================

# Set working directory
setwd("C:/Users/m.khalili/Desktop")

#install.packages("ggh4x")
# Load packages
library(rsocsim)
library(tidyverse)
library(readxl)
library(data.table)
library(stringr)
library(ggplot2)
library(ggh4x)

# Prevent scientific notation
options(scipen = 999999)

# Create folders
dir.create("Input", showWarnings = FALSE)
dir.create("rates", showWarnings = FALSE)

# Excel input files
fertility_file <- "C:/Users/m.khalili/Desktop/2.xlsx"
mortality_file <- "C:/Users/m.khalili/Desktop/2.xlsx"

# Check input files
stopifnot(file.exists(fertility_file))
stopifnot(file.exists(mortality_file))




# ============================================================
# 1. FERTILITY RATES
# ============================================================

# Read fertility data from Excel
ASFR <- read_excel(
  path = fertility_file,
  sheet = "1"
) %>%
  as.data.frame()


ASFR$ASFR<- as.numeric(ASFR$ASFR)

# Check required columns
stopifnot(all(c("Year", "Age", "ASFR") %in% names(ASFR)))

# Prepare fertility data
ASFR <- ASFR %>%
  mutate(
    Year = as.integer(Year),
    
    Age = as.character(Age),
    
    Age = case_when(
      Age == "12-" ~ "12",
      Age == "55+" ~ "55",
      TRUE ~ Age
    ),
    
    Age = as.numeric(Age),
    
    Age_up = Age + 1,
    
    Month = 0,
    
    # Convert annual ASFR to monthly ASFR
    ASFR_mo = ASFR / 12
  ) %>%
  select(Year, Age_up, Month, ASFR_mo)

# Add zero fertility rates below age 12
# SOCSIM age interval: [0,12)
zero_young <- ASFR %>%
  distinct(Year) %>%
  mutate(
    Age_up = 12,
    Month = 0,
    ASFR_mo = 0
  )

# Add zero fertility rates above age 55
# SOCSIM age interval: [56,111)
zero_old <- ASFR %>%
  distinct(Year) %>%
  mutate(
    Age_up = 111,
    Month = 0,
    ASFR_mo = 0
  )

# Combine all fertility rates
ASFR <- bind_rows(
  zero_young,
  ASFR,
  zero_old
) %>%
  arrange(Year, Age_up)

# Check duplicate age-year combinations
if (any(duplicated(ASFR[c("Year", "Age_up")]))) {
  stop("Duplicate Year-Age combinations in fertility data.")
}

# Extract available years
years_fert <- sort(unique(ASFR$Year))

# Write one fertility file for each year
for (Year in years_fert) {
  
  yearly_data <- ASFR %>%
    filter(Year == !!Year) %>%
    arrange(Age_up)
  
  # Output file
  outfilename <- file(
    paste0("rates/", "fert", Year),
    open = "wt"
  )
  
  # Header
  cat(
    paste0(
      "** Period (Monthly) Age-Specific Fertility Rates in ",
      Year, "\n"
    ),
    file = outfilename
  )
  
  cat(
    "* Source: User-provided Excel fertility data\n",
    file = outfilename
  )
  
  cat(
    "** Annual ASFR converted into monthly rates\n\n",
    file = outfilename
  )
  
  # Single females
  cat(
    "birth 1 F single 0\n",
    file = outfilename
  )
  
  for (i in seq_len(nrow(yearly_data))) {
    
    cat(
      paste(
        yearly_data$Age_up[i],
        yearly_data$Month[i],
        yearly_data$ASFR_mo[i]
      ),
      "\n",
      file = outfilename
    )
  }
  
  cat("\n", file = outfilename)
  
  # Married females
  cat(
    "birth 1 F married 0\n",
    file = outfilename
  )
  
  for (i in seq_len(nrow(yearly_data))) {
    
    cat(
      paste(
        yearly_data$Age_up[i],
        yearly_data$Month[i],
        yearly_data$ASFR_mo[i]
      ),
      "\n",
      file = outfilename
    )
  }
  
  close(outfilename)
}

cat("Fertility rate files successfully created.\n")



# ============================================================
# 2. MORTALITY RATES
# ============================================================

# Read mortality data from Excel
ASMP <- read_excel(
  path = mortality_file,
  sheet = "q"
) %>%
  as.data.frame()
ASMP$qx_M<- as.numeric(ASMP$qx_M)
ASMP$qx_F<- as.numeric(ASMP$qx_F)
# Check required columns
stopifnot(
  all(c("Year", "Age", "qx_F", "qx_M") %in% names(ASMP))
)

# Prepare mortality data
ASMP <- ASMP %>%
  mutate(
    Year = as.integer(Year),
    
    Age = as.character(Age),
    
    Age = ifelse(Age == "110+", "110", Age),
    
    Age = as.numeric(Age),
    
    # Convert annual probabilities into monthly probabilities
    qx_Fmo = ifelse(
      Age == 110,
      qx_F / 12,
      1 - (1 - qx_F)^(1/12)
    ),
    
    qx_Mmo = ifelse(
      Age == 110,
      qx_M / 12,
      1 - (1 - qx_M)^(1/12)
    ),
    
    Age_up = Age + 1,
    
    Month = 0
  ) %>%
  select(
    Year,
    Age_up,
    Month,
    qx_Fmo,
    qx_Mmo
  ) %>%
  arrange(Year, Age_up)

# Check duplicate age-year combinations
if (any(duplicated(ASMP[c("Year", "Age_up")]))) {
  stop("Duplicate Year-Age combinations in mortality data.")
}

# Check probabilities
if (
  any(ASMP$qx_Fmo < 0 | ASMP$qx_Fmo > 1, na.rm = TRUE) ||
  any(ASMP$qx_Mmo < 0 | ASMP$qx_Mmo > 1, na.rm = TRUE)
) {
  stop("Invalid monthly mortality probabilities.")
}

# Extract available years
years_mort <- sort(unique(ASMP$Year))

# Write one mortality file for each year
for (Year in years_mort) {
  
  yearly_data <- ASMP %>%
    filter(Year == !!Year) %>%
    arrange(Age_up)
  
  # Output file
  outfilename <- file(
    paste0("rates/", "mort", Year),
    open = "wt"
  )
  
  # Header
  cat(
    paste0(
      "** Period (Monthly) Age-Specific Probabilities of Death in ",
      Year, "\n"
    ),
    file = outfilename
  )
  
  cat(
    "* Source: User-provided Excel mortality data\n",
    file = outfilename
  )
  
  cat(
    "** Annual probabilities converted into monthly probabilities\n\n",
    file = outfilename
  )
  
  # Female mortality
  cat(
    "death 1 F single\n",
    file = outfilename
  )
  
  for (i in seq_len(nrow(yearly_data))) {
    
    cat(
      paste(
        yearly_data$Age_up[i],
        yearly_data$Month[i],
        yearly_data$qx_Fmo[i]
      ),
      "\n",
      file = outfilename
    )
  }
  
  cat("\n", file = outfilename)
  
  # Male mortality
  cat(
    "death 1 M single\n",
    file = outfilename
  )
  
  for (i in seq_len(nrow(yearly_data))) {
    
    cat(
      paste(
        yearly_data$Age_up[i],
        yearly_data$Month[i],
        yearly_data$qx_Mmo[i]
      ),
      "\n",
      file = outfilename
    )
  }
  
  close(outfilename)
}

cat("Mortality rate files successfully created.\n")

Country <- "USA"
# Fertility
outfilename <- file(
  paste0("rates/", Country, "fert", Year),
  open = "wt"
)

# Mortality
outfilename <- file(
  paste0("rates/", Country, "mort", Year),
  open = "wt"
)

# ============================================================
# 3. SOCSIM SIMULATION
# ============================================================
folder <- "C:/Users/m.khalili/Desktop/mine/جمعیت/Package for Demography/KinShips/EDSD_2023_kinship_demography-main/docs"

supfile <- "socsim_USA.sup"

file.exists(file.path(folder, supfile))


seed <- 120423

rsocsim::socsim(
  folder = folder,
  supfile = supfile,
  seed = seed,
  process_method = "future"
)
# ============================================================
# 4. READ SIMULATION OUTPUT
# ============================================================

opop <- rsocsim::read_opop(
  folder = folder,
  supfile = supfile,
  seed = seed,
  suffix = "",
  fn = NULL
)

omar <- rsocsim::read_omar(
  folder = folder,
  supfile = supfile,
  seed = seed,
  suffix = "",
  fn = NULL
)



# ============================================================
# INITIAL POPULATION
# ============================================================

size_opop <- 20000

presim.opop <- setNames(
  data.frame(
    matrix(0, ncol = 14, nrow = size_opop)
  ),
  c(
    "pid", "fem", "group", "nev", "dob", "mom", "pop",
    "nesibm", "nesibp", "lborn", "marid", "mstat",
    "dod", "fmult"
  )
)

# Person IDs
presim.opop$pid <- 1:size_opop

# Random sex
presim.opop$fem <- sample(
  0:1,
  nrow(presim.opop),
  replace = TRUE
)

# Population group
presim.opop$group <- 1

# Random dates of birth
presim.opop$dob <- sample(
  600:1200,
  nrow(presim.opop),
  replace = TRUE
)

# Save initial population
write.table(
  presim.opop,
  "presim.opop",
  row.names = FALSE,
  col.names = FALSE
)

# Empty marriage file
presim.omar <- data.frame()

write.table(
  presim.omar,
  "presim.omar",
  row.names = FALSE,
  col.names = FALSE
)


# ============================================================
# 5. ESTIMATE FERTILITY AND MORTALITY RATES
# ============================================================

# Final simulation year
final_sim_year <- 2020

# Estimate ASFR
asfr_sim <- rsocsim::estimate_fertility_rates(
  opop = opop,
  final_sim_year = final_sim_year,
  year_min = 1935,
  year_max = 2020,
  year_group = 5,
  age_min_fert = 10,
  age_max_fert = 55,
  age_group = 5
)

# Estimate ASMR
asmr_sim <- rsocsim::estimate_mortality_rates(
  opop = opop,
  final_sim_year = final_sim_year,
  year_min = 1935,
  year_max = 2020,
  year_group = 5,
  age_max_mort = 110,
  age_group = 5
)

# Select years for plotting
yrs_plot <- c(
  "[1935,1940)",
  "[1980,1985)",
  "[2015,2020)"
)

# Get age levels
age_levels <- levels(asmr_sim$age)

# Plot simulated ASFR and ASMR
bind_rows(
  asfr_sim %>%
    mutate(
      rate = "ASFR",
      sex = "female"
    ),
  
  asmr_sim %>%
    mutate(rate = "ASMR") %>%
    filter(sex == "female")
) %>%
  mutate(
    age = factor(
      as.character(age),
      levels = age_levels
    )
  ) %>%
  filter(
    socsim != 0,
    !is.infinite(socsim),
    !is.nan(socsim)
  ) %>%
  filter(year %in% yrs_plot) %>%
  ggplot(
    aes(
      x = age,
      y = socsim,
      group = year,
      colour = year
    )
  ) +
  geom_line(linewidth = 1) +
  facet_wrap(~ rate, scales = "free") +
  facetted_pos_scales(
    y = list(
      ASFR = scale_y_continuous(),
      ASMR = scale_y_continuous(trans = "log10")
    )
  ) +
  theme_bw() +
  scale_x_discrete(
    guide = guide_axis(angle = 90)
  ) +
  labs(
    title = paste(
      "Age-Specific Fertility and Mortality Rates",
      "from SOCSIM Simulation"
    ),
    x = "Age",
    y = "Estimate"
  )


# ============================================================
# 6. KIN LOSS ANALYSIS
# ============================================================

# Convert simulation months into calendar years
asYr <- function(
    month,
    last_month,
    final_sim_year
) {
  
  final_sim_year -
    trunc((last_month - month) / 12)
}

# Read population and marriage files
opop <- rsocsim::read_opop(
  folder = getwd(),
  supfile = supfile,
  seed = seed,
  suffix = "",
  fn = NULL
)

omar <- rsocsim::read_omar(
  folder = getwd(),
  supfile = supfile,
  seed = seed,
  suffix = "",
  fn = NULL
)

# Simulation parameters
final_sim_year <- 2020

# Last observed simulation month
last_month <- max(opop$dob, na.rm = TRUE)

# Clean population file
opop <- opop %>%
  mutate(
    dod = if_else(
      dod == 0,
      last_month,
      dod
    ),
    
    dob_year = asYr(
      dob,
      last_month = last_month,
      final_sim_year = final_sim_year
    ),
    
    dod_year = asYr(
      dod,
      last_month = last_month,
      final_sim_year = final_sim_year
    )
  )

# ============================================================
# FUNCTION: ESTIMATE ANNUAL KIN LOSS
# ============================================================

getKinLoss <- function(
    year_of_interest,
    opop,
    omar
) {
  
  # Individuals alive in the year of interest
  # Women aged 25-39
  pid_data <- opop %>%
    filter(
      fem == 1,
      dob_year < year_of_interest,
      dod_year > year_of_interest
    ) %>%
    mutate(
      age = year_of_interest - dob_year
    ) %>%
    filter(
      age >= 25,
      age <= 39
    )
  
  # Person IDs
  pid_vec <- pid_data$pid
  
  if (length(pid_vec) == 0) {
    return(tibble())
  }
  
  # Retrieve kin
  kin <- rsocsim::retrieve_kin(
    opop = opop,
    omar = omar,
    pid = pid_vec,
    extra_kintypes = NULL,
    kin_by_sex = FALSE
  )
  
  # Estimate kin availability and loss
  temp <- bind_rows(
    lapply(seq_along(kin), function(x) {
      
      # Kin IDs
      kin2 <- unlist(
        kin[[x]],
        use.names = FALSE
      )
      
      # Associate kin with focal individuals
      names(kin2) <- rep(
        pid_vec,
        lengths(kin[[x]])
      )
      
      # Birth and death years of kin
      kin_dob <- opop$dob_year[
        match(kin2, opop$pid)
      ]
      
      kin_dod <- opop$dod_year[
        match(kin2, opop$pid)
      ]
      
      # Kin alive in previous year
      alive_before <- (
        kin_dob < (year_of_interest - 1) &
          kin_dod > (year_of_interest - 1)
      )
      
      alive_before[is.na(alive_before)] <- FALSE
      
      # Kin dying in the year of interest
      died_this_year <- (
        kin_dod == year_of_interest
      )
      
      died_this_year[is.na(died_this_year)] <- FALSE
      
      # Number of individuals with living kin
      pid.withkin <- length(
        unique(names(kin2[alive_before]))
      )
      
      # Number of individuals losing kin
      pid.losekin <- length(
        unique(names(kin2[died_this_year]))
      )
      
      # Total individuals
      pid.total <- length(pid_vec)
      
      # Output
      tibble(
        kintype = names(kin)[x],
        year = year_of_interest,
        n_total = pid.total,
        n_losekin = pid.losekin,
        n_withkin = pid.withkin,
        pc_losekin_total =
          100 * pid.losekin / pid.total,
        pc_withkin =
          100 * pid.withkin / pid.total
      )
    })
  )
  
  return(temp)
}

# ============================================================
# LOOP THROUGH YEARS
# ============================================================

full_data <- bind_rows(
  lapply(
    seq.int(
      from = 1950,
      to = 2010,
      by = 10
    ),
    function(x) {
      
      getKinLoss(
        year_of_interest = x,
        opop = opop,
        omar = omar
      )
    }
  )
)

# Clean kin type names
kinloss_data <- full_data %>%
  mutate(
    kintype = case_when(
      kintype == "ggparents" ~ "Great-grandparents",
      kintype == "gparents" ~ "Grandparents",
      kintype == "gchildren" ~ "Grandchildren",
      TRUE ~ kintype
    ),
    kintype = str_to_title(kintype)
  )

# ============================================================
# PLOT 1: KIN LOSS
# ============================================================

kinloss_data %>%
  ggplot(
    aes(
      x = year,
      y = pc_losekin_total,
      color = kintype
    )
  ) +
  geom_line(linewidth = 1) +
  labs(
    x = "Year",
    y = "% of women aged 25-39 who lose a relative",
    color = "Type of kin lost"
  ) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_bw()

# ============================================================
# PLOT 2: KIN AVAILABILITY
# ============================================================

kinloss_data %>%
  ggplot(
    aes(
      x = year,
      y = pc_withkin,
      color = kintype
    )
  ) +
  geom_line(linewidth = 1) +
  labs(
    x = "Year",
    y = "% with a living relative in previous year",
    color = "Type of relative"
  ) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_bw()

