
# irand data

fert<-read_excel("/Users/mehdikhalili/Desktop/iran.xlsx", sheet = "1")
fert<- fert /1000

asfr <- fert %>%
  pivot_longer(
    cols = -Age,
    names_to = "Year",
    values_to = "ASFR"
  )
f<-read_excel("/Users/mehdikhalili/Desktop/iran.xlsx", sheet = "women")
m<-read_excel("/Users/mehdikhalili/Desktop/iran.xlsx", sheet = "men")

f1 <- f %>%
  pivot_longer(
    cols = -Age,
    names_to = "Year",
    values_to = "qx"
  )
m1 <- m %>%
  pivot_longer(
    cols = -Age,
    names_to = "Year",
    values_to = "qx"
  )


f<-read_excel("/Users/mehdikhalili/Desktop/iran.xlsx", sheet = "q")
asfr<-read_excel("/Users/mehdikhalili/Desktop/iran.xlsx", sheet = "1")

f1<- f %>%
  arrange(Year, Age)

as<-asfr %>%
  arrange(Year, Age)
write_xlsx(f1, "/Users/mehdikhalili/Desktop/qm.xlsx")



#install.packages("future")
library(future)
library(readxl)
library(dplyr)
library(rsocsim)
library(future)
library(plyr)
library(tidyverse)
library(data.table)
library(ggplot2)
library(tidyr)
library(writexl)
library(gganimate)
library(devtools)
library(DemoKin)
library(fields)
library(purrr)
library(stringr)
library(writexl)

options(scipen = 999)

getwd()
# ------------------------------------------------------------
# 1. DEFINE DIRECTORIES
# ------------------------------------------------------------

# Main project folder
#project_dir <- path.expand("~/Desktop/rsocsim_project")
project_dir <- path.expand("C:/Users/m.khalili/Desktop/rsocsim_project")

# Raw Excel file
excel_file <- path.expand("C:/Users/m.khalili/Desktop/iran.xlsx")

# Create project folder
dir.create(project_dir, recursive = TRUE,
           showWarnings = FALSE)

# Set working directory
setwd(project_dir)

# Create required folders
dir.create("Input", showWarnings = FALSE)
dir.create("rates", showWarnings = FALSE)

# ------------------------------------------------------------
# 2. READ EXCEL DATA
# ------------------------------------------------------------

# Fertility data
ASFR <- read_excel(
  path = excel_file,
  sheet = "1"
) %>%
  as.data.frame()

# Mortality data
ASMP <- read_excel(
  path = excel_file,
  sheet = "q"
) %>%
  as.data.frame()


# Check required columns
stopifnot(
  all(c("Year", "Age", "ASFR") %in% names(ASFR))
)

stopifnot(
  all(c("Year", "Age", "qx_F", "qx_M") %in%
        names(ASMP))
)


# Convert numeric variables
ASFR$ASFR <- as.numeric(ASFR$ASFR)

ASMP$qx_F <- as.numeric(ASMP$qx_F)
ASMP$qx_M <- as.numeric(ASMP$qx_M)


# ------------------------------------------------------------
# 3. PREPARE FERTILITY RATES
# ------------------------------------------------------------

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
    
    # Annual to monthly fertility rates
    ASFR_mo = ASFR / 12
  ) %>%
  select(Year, Age_up, Month, ASFR_mo) %>%
  arrange(Year, Age_up)


# Zero fertility below age 12
zero_young <- ASFR %>%
  distinct(Year) %>%
  mutate(
    Age_up = 12,
    Month = 0,
    ASFR_mo = 0
  )


# Zero fertility above age 55
# Final upper age bound = 110
zero_old <- ASFR %>%
  distinct(Year) %>%
  mutate(
    Age_up = 110,
    Month = 0,
    ASFR_mo = 0
  )


# Combine fertility rates
ASFR <- bind_rows(
  zero_young,
  ASFR,
  zero_old
) %>%
  arrange(Year, Age_up)

# ------------------------------------------------------------
# 4. PREPARE MORTALITY RATES
# ------------------------------------------------------------

ASMP <- ASMP %>%
  mutate(
    Year = as.integer(Year),
    
    Age = as.character(Age),
    
    Age = ifelse(Age == "110+", "110", Age),
    
    Age = as.numeric(Age),
    
    # Annual to monthly mortality probabilities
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


# ------------------------------------------------------------
# 5. CHECK AVAILABLE YEARS
# ------------------------------------------------------------

years_fert <- sort(unique(ASFR$Year))
years_mort <- sort(unique(ASMP$Year))


years <- years_fert


first_year <- min(years)
last_year <- max(years)


# ------------------------------------------------------------
# 6. WRITE FERTILITY RATE FILES
# ------------------------------------------------------------

for (yr in years) {
  
  yearly_data <- ASFR %>%
    filter(Year == yr) %>%
    arrange(Age_up)
  
  filename <- file.path(
    "rates",
    paste0("USAfert", yr)
  )
  
  con <- file(filename, open = "wt")
  
  writeLines(
    paste0("** Fertility rates: ", yr),
    con
  )
  
  writeLines(
    "* Monthly age-specific fertility rates",
    con
  )
  
  # Single women
  writeLines("birth 1 F single 0", con)
  
  for (i in seq_len(nrow(yearly_data))) {
    
    writeLines(
      paste(
        yearly_data$Age_up[i],
        yearly_data$Month[i],
        yearly_data$ASFR_mo[i]
      ),
      con
    )
  }
  
  writeLines("", con)
  
  # Married women
  writeLines("birth 1 F married 0", con)
  
  for (i in seq_len(nrow(yearly_data))) {
    
    writeLines(
      paste(
        yearly_data$Age_up[i],
        yearly_data$Month[i],
        yearly_data$ASFR_mo[i]
      ),
      con
    )
  }
  
  close(con)
}


# ------------------------------------------------------------
# 7. WRITE MORTALITY RATE FILES
# ------------------------------------------------------------

for (yr in years) {
  
  yearly_data <- ASMP %>%
    filter(Year == yr) %>%
    arrange(Age_up)
  
  filename <- file.path(
    "rates",
    paste0("USAmort", yr)
  )
  
  con <- file(filename, open = "wt")
  
  writeLines(
    paste0("** Mortality rates: ", yr),
    con
  )
  
  writeLines(
    "* Monthly age-specific mortality probabilities",
    con
  )
  
  # Female mortality
  writeLines("death 1 F single", con)
  
  for (i in seq_len(nrow(yearly_data))) {
    
    writeLines(
      paste(
        yearly_data$Age_up[i],
        yearly_data$Month[i],
        yearly_data$qx_Fmo[i]
      ),
      con
    )
  }
  
  writeLines("", con)
  
  # Male mortality
  writeLines("death 1 M single", con)
  
  for (i in seq_len(nrow(yearly_data))) {
    
    writeLines(
      paste(
        yearly_data$Age_up[i],
        yearly_data$Month[i],
        yearly_data$qx_Mmo[i]
      ),
      con
    )
  }
  
  close(con)
}


# ------------------------------------------------------------
# 8. CREATE INITIAL POPULATION FILE
# ------------------------------------------------------------

set.seed(12345)

size_opop <- 20000

presim.opop <- setNames(
  data.frame(
    matrix(0, nrow = size_opop, ncol = 14)
  ),
  c(
    "pid", "fem", "group", "nev", "dob",
    "mom", "pop", "nesibm", "nesibp",
    "lborn", "marid", "mstat", "dod", "fmult"
  )
)

# Person IDs
presim.opop$pid <- seq_len(size_opop)

# Sex: 1 female, 0 male
presim.opop$fem <- sample(
  0:1,
  size_opop,
  replace = TRUE
)

# Group
presim.opop$group <- 1

# Random dates of birth
presim.opop$dob <- sample(
  600:1200,
  size_opop,
  replace = TRUE
)

# Write initial population
write.table(
  presim.opop,
  file = "presim.opop",
  row.names = FALSE,
  col.names = FALSE
)


# Empty initial marriage file
file.create("presim.omar")


# ------------------------------------------------------------
# 9. CREATE SUPERVISORY FILE AUTOMATICALLY
# ------------------------------------------------------------

Country <- "USA"

supfile <- "socsim_USA.sup"

# Number of segments:
# One 100-year pre-simulation + one segment per calendar year
n_segments <- length(years) + 1

sup_lines <- c(
  
  "* SOCSIM supervisory file",
  
  paste("segments", n_segments),
  
  "input_file presim",
  
  "bint 12",
  
  "hetfert 1",
  
  "marriage_queues 1",
  
  "marriage_eval distribution",
  
  "marriage_after_childbirth 1",
  
  "random_father 0",
  
  "* 100-year pre-simulation",
  
  "duration 1200",
  
  paste(
    "include rates/",
    Country, "fert", first_year,
    sep = ""
  ),
  
  paste(
    "include rates/",
    Country, "mort", first_year,
    sep = ""
  ),
  
  "run"
)


# Add one 12-month segment for every year
for (yr in years) {
  
  sup_lines <- c(
    sup_lines,
    
    paste("* Calendar year", yr),
    
    "duration 12",
    
    paste(
      "include rates/",
      Country, "fert", yr,
      sep = ""
    ),
    
    paste(
      "include rates/",
      Country, "mort", yr,
      sep = ""
    ),
    
    "run"
  )
}


# Write supervisory file
writeLines(
  sup_lines,
  con = supfile
)


# ------------------------------------------------------------
# 10. CHECK ALL INPUT FILES
# ------------------------------------------------------------

required_files <- c(
  
  "presim.opop",
  
  "presim.omar",
  
  supfile,
  
  unlist(lapply(
    years,
    function(yr) {
      c(
        paste0("rates/USAfert", yr),
        paste0("rates/USAmort", yr)
      )
    }
  ))
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0) {
  
  print(missing_files)
  
  stop("Some SOCSIM input files are missing.")
}


# ------------------------------------------------------------
# 11. RUN SOCSIM
# ------------------------------------------------------------

folder <- normalizePath(
  project_dir,
  winslash = "/",
  mustWork = TRUE
)

seed <- "120423"


result <- rsocsim::socsim(
  folder = folder,
  supfile = supfile,
  seed = seed,
  process_method = "future"
)

print(result)


# ------------------------------------------------------------
# 12. READ SIMULATION OUTPUTS
# ------------------------------------------------------------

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


# ------------------------------------------------------------
# 13. SAVE FINAL OUTPUTS
# ------------------------------------------------------------

write.csv(
  opop,
  file = file.path(folder, "opop.csv"),
  row.names = FALSE
)

write.csv(
  omar,
  file = file.path(folder, "omar.csv"),
  row.names = FALSE
)

saveRDS(
  opop,
  file = file.path(folder, "opop.rds")
)

saveRDS(
  omar,
  file = file.path(folder, "omar.rds")
)





##******************************************************************************************

# ============================================================
# 5. ESTIMATE FERTILITY AND MORTALITY RATES
# ============================================================

# Final simulation year
final_sim_year <- 2051

# Estimate ASFR
asfr_sim <- rsocsim::estimate_fertility_rates(
  opop = opop,
  final_sim_year = final_sim_year,
  year_min = 1950,
  year_max = 2051,
  year_group = 5,
  age_min_fert = 15,
  age_max_fert = 49,
  age_group = 5
)

# Estimate ASMR
asmr_sim <- rsocsim::estimate_mortality_rates(
  opop = opop,
  final_sim_year = final_sim_year,
  year_min = 1950,
  year_max = 2051,
  year_group = 5,
  age_max_mort = 100,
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
  ggh4x::facetted_pos_scales(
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
final_sim_year <- 2051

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
# FOCAL POPULATION: WOMEN AGED EXACTLY 65
# ============================================================

getKinLoss <- function(
    year_of_interest,
    opop,
    omar
) {
  
  # Individuals alive in the year of interest
  # Women aged exactly 65
  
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


# ============================================================
# CLEAN KIN TYPE NAMES
# ============================================================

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
      color = kintype,
      group = kintype
    )
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    x = "Year",
    y = "% of women aged 65 who lose a relative",
    color = "Type of kin lost",
    title = "Kin Loss among Women Aged 65"
  ) +
  scale_x_continuous(
    breaks = seq(1950, 2010, by = 10),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    expand = c(0, 0)
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom"
  )


# ============================================================
# PLOT 2: KIN AVAILABILITY
# ============================================================

kinloss_data %>%
  ggplot(
    aes(
      x = year,
      y = pc_withkin,
      color = kintype,
      group = kintype
    )
  ) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  labs(
    x = "Year",
    y = "% of women aged 65 with a living relative",
    color = "Type of relative",
    title = "Kin Availability among Women Aged 65"
  ) +
  scale_x_continuous(
    breaks = seq(1950, 2010, by = 10),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    expand = c(0, 0)
  ) +
  theme_bw() +
  theme(
    legend.position = "bottom"
  )


####****************************************************************************
####* extracting some measure
####* 


kin_to_long <- function(kin) {
  
  purrr::imap_dfr(kin, function(focal_list, kin_type) {
    
    purrr::imap_dfr(focal_list, function(kin_ids, focal_id) {
      
      kin_ids <- as.numeric(kin_ids)
      kin_ids <- kin_ids[!is.na(kin_ids)]
      
      if (length(kin_ids) == 0) {
        return(tibble())
      }
      
      tibble(
        focal_id = as.numeric(focal_id),
        kin_type = kin_type,
        kin_id   = kin_ids
      )
    })
  }) %>%
    distinct(focal_id, kin_type, kin_id)
}

calculate_kin_indicators <- function(
    year,
    opop,
    omar,
    extra_kintypes = NULL
) {
  
  # 1. انتخاب افراد مرجع زنده در سال موردنظر
  focal <- opop %>%
    filter(
      dob_year < year,
      dod_year > year
    ) %>%
    transmute(
      focal_id = as.numeric(pid),
      focal_age = year - dob_year,
      focal_sex = fem
    ) %>%
    distinct(focal_id, .keep_all = TRUE)
  
  if (nrow(focal) == 0) {
    stop("No focal individuals were found for this year.")
  }
  
  # 2. استخراج خویشاوندان
  kin <- rsocsim::retrieve_kin(
    opop = opop,
    omar = omar,
    pid = focal$focal_id,
    extra_kintypes = extra_kintypes,
    kin_by_sex = FALSE
  )
  
  # 3. تبدیل خروجی nested list به جدول طولی
  kin_long <- kin_to_long(kin)
  
  # اگر هیچ خویشاوندی استخراج نشده باشد
  if (nrow(kin_long) == 0) {
    kin_long <- tibble(
      focal_id = numeric(),
      kin_type = character(),
      kin_id = numeric()
    )
  }
  
  # 4. مشخصات و وضعیت حیات خویشاوندان
  kin_long <- kin_long %>%
    left_join(
      opop %>%
        transmute(
          kin_id = as.numeric(pid),
          kin_dob_year = dob_year,
          kin_dod_year = dod_year
        ) %>%
        distinct(kin_id, .keep_all = TRUE),
      by = "kin_id"
    ) %>%
    mutate(
      kin_age = year - kin_dob_year,
      alive = !is.na(kin_dob_year) &
        !is.na(kin_dod_year) &
        kin_dob_year < year &
        kin_dod_year > year
    ) %>%
    filter(alive)
  
  # 5. جلوگیری از شمارش تکراری یک خویشاوند در یک نوع رابطه
  kin_long <- kin_long %>%
    distinct(focal_id, kin_type, kin_id, .keep_all = TRUE)
  
  # 6. شمارش خویشاوندان بر اساس نوع رابطه
  kin_counts <- kin_long %>%
    group_by(focal_id, kin_type) %>%
    summarise(
      n = n_distinct(kin_id),
      .groups = "drop"
    ) %>%
    pivot_wider(
      names_from = kin_type,
      values_from = n,
      values_fill = 0,
      names_prefix = "n_"
    )
  
  # 7. محاسبه شاخص‌های کل خویشاوندی برای هر فرد
  kin_summary <- kin_long %>%
    group_by(focal_id) %>%
    summarise(
      n_kin_total = n_distinct(kin_id),
      mean_kin_age = mean(kin_age, na.rm = TRUE),
      sd_kin_age = ifelse(
        n_distinct(kin_id) > 1,
        sd(kin_age, na.rm = TRUE),
        NA_real_
      ),
      median_kin_age = median(kin_age, na.rm = TRUE),
      iqr_kin_age = IQR(kin_age, na.rm = TRUE),
      min_kin_age = min(kin_age, na.rm = TRUE),
      max_kin_age = max(kin_age, na.rm = TRUE),
      .groups = "drop"
    )
  
  # 8. ترکیب اطلاعات
  result <- focal %>%
    left_join(kin_counts, by = "focal_id") %>%
    left_join(kin_summary, by = "focal_id")
  
  # 9. ایجاد ستون‌های انواع خویشاوندی، حتی اگر در سالی وجود نداشته باشند
  expected_types <- c(
    "ggparents", "gparents", "parents",
    "siblings", "children", "gchildren", "spouse"
  )
  
  for (kt in expected_types) {
    col <- paste0("n_", kt)
    
    if (!col %in% names(result)) {
      result[[col]] <- 0L
    }
    
    result[[col]][is.na(result[[col]])] <- 0L
  }
  
  # 10. شاخص‌های ترکیبی
  result <- result %>%
    mutate(
      year = year,
      
      # خویشاوندان بالانسلی
      n_ancestors = n_parents + n_gparents + n_ggparents,
      
      # خویشاوندان پایین‌نسلی
      n_descendants = n_children + n_gchildren,
      
      # نسبت پایین‌نسلی به بالانسلی
      descendant_ancestor_ratio = ifelse(
        n_ancestors > 0,
        n_descendants / n_ancestors,
        NA_real_
      ),
      
      # تعداد نسل‌های دارای خویشاوند زنده
      n_kin_generations = (
        (n_parents > 0) +
          (n_gparents > 0) +
          (n_ggparents > 0) +
          (n_children > 0) +
          (n_gchildren > 0)
      ),
      
      # اختلاف میانگین سن خویشاوندان و فرد مرجع
      mean_kin_age_difference = mean_kin_age - focal_age
    ) %>%
    mutate(
      across(
        c(mean_kin_age, median_kin_age,
          mean_kin_age_difference),
        ~ ifelse(is.nan(.x), NA_real_, .x)
      )
    )
  
  result
}


######################################### test for only year 2000

test_2000 <- calculate_kin_indicators(
  year = 2000,
  opop = opop,
  omar = omar
)

kin_indicators_yearly <- test_2000 %>%
  group_by(year) %>%
  summarise(
    n_individuals = n(),
    
    # تعداد خویشاوندان
    mean_parents = mean(n_parents),
    mean_gparents = mean(n_gparents),
    mean_ggparents = mean(n_ggparents),
    
    mean_children = mean(n_children),
    mean_gchildren = mean(n_gchildren),
    
    mean_siblings = mean(n_siblings),
    mean_spouse = mean(n_spouse),
    
    mean_ancestors = mean(n_ancestors),
    mean_descendants = mean(n_descendants),
    mean_total_kin = mean(n_kin_total),
    
    # سن خویشاوندان
    mean_age_of_kin = mean(mean_kin_age, na.rm = TRUE),
    mean_age_difference = mean(
      mean_kin_age_difference, na.rm = TRUE
    ),
    
    # ساختار نسلی
    mean_n_kin_generations = mean(n_kin_generations),
    mean_descendant_ancestor_ratio = mean(
      descendant_ancestor_ratio, na.rm = TRUE
    ),
    
    # پراکندگی سنی
    mean_sd_kin_age = mean(sd_kin_age, na.rm = TRUE),
    mean_iqr_kin_age = mean(iqr_kin_age, na.rm = TRUE),
    
    .groups = "drop"
  )

############################################################## end

years <- seq(1950, 2010, by = 10)

kin_indicators <- bind_rows(
  lapply(years, function(y) {
    
    message("Calculating year: ", y)
    
    calculate_kin_indicators(
      year = y,
      opop = opop,
      omar = omar,
      extra_kintypes = NULL
    )
  })
)

kin_indicators_yearly <- kin_indicators %>%
  group_by(year) %>%
  summarise(
    n_individuals = n(),
    
    # تعداد خویشاوندان
    mean_parents = mean(n_parents),
    mean_gparents = mean(n_gparents),
    mean_ggparents = mean(n_ggparents),
    
    mean_children = mean(n_children),
    mean_gchildren = mean(n_gchildren),
    
    mean_siblings = mean(n_siblings),
    mean_spouse = mean(n_spouse),
    
    mean_ancestors = mean(n_ancestors),
    mean_descendants = mean(n_descendants),
    mean_total_kin = mean(n_kin_total),
    
    # سن خویشاوندان
    mean_age_of_kin = mean(mean_kin_age, na.rm = TRUE),
    mean_age_difference = mean(
      mean_kin_age_difference, na.rm = TRUE
    ),
    
    # ساختار نسلی
    mean_n_kin_generations = mean(n_kin_generations),
    mean_descendant_ancestor_ratio = mean(
      descendant_ancestor_ratio, na.rm = TRUE
    ),
    
    # پراکندگی سنی
    mean_sd_kin_age = mean(sd_kin_age, na.rm = TRUE),
    mean_iqr_kin_age = mean(iqr_kin_age, na.rm = TRUE),
    
    .groups = "drop"
  )
