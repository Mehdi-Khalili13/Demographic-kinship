
#***********************************************************************************
#*
######################### this script is based on DemoKin no Alburez calculation


#install.packages("kinship2")
#library(kinship2)
library(readxl)
library(plyr)
library(dplyr)
library(tidyverse)
library(data.table)
library(ggplot2)
library(tidyr)
library(writexl)
library(gganimate)
library(devtools)
library(DemoKin)
library(fields)
library(future)

############## iran data 
females<-read_excel("/Users/mehdikhalili/Desktop/temporary/kinship/iranSx.xlsx", sheet = "f")
males<-read_excel("/Users/mehdikhalili/Desktop/temporary/kinship/iranSx.xlsx", sheet = "m")
fertf<-read_excel("/Users/mehdikhalili/Desktop/temporary/kinship/Fertility.xlsx", sheet = "2")
###########################
################## two-sex time varying 

females<-as.matrix(females)
males<-as.matrix(males)
fertf<-as.matrix(fertf)

females<-females[,-1]
males<-males[,-1]
fertf<-fertf[,-1]


#?kin_time_variant_2sex
system.time( h<-kin_time_variant_2sex(
  pf = females,
  pm = males,
  ff = fertf,
  fm = fertf,
  sex_focal = "f",
  birth_female = 1/2.04,
  pif = NULL,
  pim = NULL,
  nf = NULL,
  nm = NULL,
  output_cohort = NULL,
  output_period = c(1950:2100),
  output_kin =NULL,
  list_output = FALSE
))

#c("a","c","d","gd","ggd","ggm","gm","m","n","s")

# coa + cya = c
# os + ys = s
# oa + ya = a
# nos + nys = n

df <- h %>%
  mutate(
    kin = recode(kin,
                 "coa" = "c",
                 "cya" = "c",
                 "os"  = "s",
                 "ys"  = "s",
                 "oa"  = "a",
                 "ya"  = "a",
                 "nos" = "n",
                 "nys" = "n"
    )
  ) %>%
  group_by(across(-c(living, dead))) %>%
  summarise(
    living = sum(living, na.rm = TRUE),
    dead = sum(dead, na.rm = TRUE),
    .groups = "drop"
  )



####################################################################
#********************************* dead kin ####################################

casel<-read_excel("C:/Users/m.khalili/Desktop/k.xlsx", sheet = "2")



casel <- casel %>%
  mutate(
    kin_label2 = case_when(
      kin == "a"   ~ "عمه/خاله",
      kin == "c"   ~ "پسرعمود/دخترعمو/دخترخاله/پسرخاله",
      kin == "d"   ~ "دختران",
      kin == "gd"  ~ "نوه‌های دختری",
      kin == "ggd" ~ "نتیجه‌های دختری",
      kin == "ggm" ~ "مادربزرگ‌های بزرگ",
      kin == "gm"  ~ "مادربزرگ‌ها",
      kin == "m"   ~ "مادر",
      kin == "n"   ~ "خواهرزاده‌ها و برادرزاده‌های دختر",
      kin == "s"   ~ "خواهران",
      TRUE ~ kin
    )
  )


################################# plot kins based on age of focal


o2<-casel %>%
  group_by(year,kin_label2,age_focal) %>%
  summarise(
    count = sum(dead),
    .groups = "drop"
  )

p <- o2 %>%
  mutate(
    year = factor(year),
    age = factor(age_focal, ordered = TRUE)
  ) %>% 
  ggplot(
    aes(
      x = age,
      y = count,
      color = year,
      group = year
    )
  ) +
  geom_line(linewidth = 1) +
  facet_wrap(
    ~ kin_label2,
    scales = "free_y"
  ) +
  labs(
    x = "سن فرد کانونی",
    y = "تعداد خویشاوندان",
    color = "دوره"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 9
    ),
    strip.text = element_text(
      size = 11,
      face = "bold"
    )
  )
ggsave(
  "/Users/mehdikhalili/Desktop/2.png",
  plot = p,
  width = 12,
  height = 8,
  units = "in",
  dpi = 600
)






####################################################################
#********************************* living kin ####################################
########## plot for kind of kins 
#casel<-read_excel("/Users/mehdikhalili/Desktop/k.xlsx", sheet = "2")
casel<-df
casel <- casel %>%
  mutate(
    kin_label = case_when(
      kin == "a"   ~ "Aunts",
      kin == "c"   ~ "Cousins",
      kin == "d"   ~ "Daughters",
      kin == "gd"  ~ "Granddaughters",
      kin == "ggd" ~ "Great-granddaughters",
      kin == "ggm" ~ "Great-grandmothers",
      kin == "gm"  ~ "Grandmothers",
      kin == "m"   ~ "Mother",
      kin == "n"   ~ "Nieces",
      kin == "s"   ~ "Sisters",
      TRUE ~ kin
    )
    
    
  )

casel <- casel %>%
  mutate(
    kin_label2 = case_when(
      kin == "a"   ~ "عمه/خاله",
      kin == "c"   ~ "پسرعمود/دخترعمو/دخترخاله/پسرخاله",
      kin == "d"   ~ "دختران",
      kin == "gd"  ~ "نوه‌های دختری",
      kin == "ggd" ~ "نتیجه‌های دختری",
      kin == "ggm" ~ "مادربزرگ‌های بزرگ",
      kin == "gm"  ~ "مادربزرگ‌ها",
      kin == "m"   ~ "مادر",
      kin == "n"   ~ "خواهرزاده‌ها و برادرزاده‌های دختر",
      kin == "s"   ~ "خواهران",
      TRUE ~ kin
    )
  )


#### total number of kin based on age of focal

o1<-casel %>%
  group_by(year,kin_label2,age_focal) %>%
  summarise(
    count = sum(living),
    .groups = "drop"
  )


p<-ggplot(
  o1,
  aes(
    x = age_focal,
    y = count,
    fill = kin_label2,
    group = kin_label2
  )
) +
  
  geom_area(
    position = "stack",
    alpha = 0.90,
    colour = NA
  ) +
  
  facet_wrap(
    ~ year,
    ncol = 2
  ) +
  
  scale_fill_manual(
    values = c(
      "#264653",
      "#2A9D8F",
      "#E9C46A",
      "#F4A261",
      "#E76F51",
      "#6A4C93",
      "#457B9D",
      "#8AB17D",
      "#C06C84",
      "#355070"
    )
  ) +
  
  labs(
    x = "سن",
    y = "متوسط خویشاوندان در دسترس",
    fill = ""
  ) +
  
  theme_classic(base_size = 13) +
  
  theme(
    panel.border = element_blank(),
    
    strip.background = element_blank(),
    
    strip.text = element_text(
      size = 13,
      face = "bold"
    ),
    
    axis.title = element_text(
      size = 13
    ),
    
    axis.text.x = element_text(
      size = 9,
      colour = "black",
      angle = 45,
      hjust = 1
    ),
    
    axis.text.y = element_text(
      size = 10,
      colour = "black"
    ),
    
    legend.position = "bottom",
    
    legend.title = element_text(
      size = 11,
      face = "bold"
    ),
    
    legend.text = element_text(
      size = 9
    ),
    
    panel.grid = element_blank(),
    
    axis.line = element_line(
      colour = "black",
      linewidth = 0.4
    )
  ) +
  
  guides(
    fill = guide_legend(
      nrow = 2,
      byrow = TRUE
    )
  )

p
ggsave(
  "/Users/mehdikhalili/Desktop/kinship_plot.png",
  plot = p,
  width = 12,
  height = 8,
  units = "in",
  dpi = 600
)


#############################
################################# plot kins based on age of focal




p <- o1 %>%
  mutate(
    year = factor(year),
    age = factor(age_focal, ordered = TRUE)
  ) %>% 
  ggplot(
    aes(
      x = age,
      y = count,
      color = year,
      group = year
    )
  ) +
  geom_line(linewidth = 1) +
  facet_wrap(
    ~ kin_label2,
    scales = "free_y"
  ) +
  labs(
    x = "سن فرد کانونی",
    y = "تعداد خویشاوندان",
    color = "دوره"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 9
    ),
    strip.text = element_text(
      size = 11,
      face = "bold"
    )
  )
ggsave(
  "/Users/mehdikhalili/Desktop/2.png",
  plot = p,
  width = 12,
  height = 8,
  units = "in",
  dpi = 600
)



#####**********************************************************************


#####**********************************************************************

###### mean number of kinship for focal age 65- olders
#casel<-read_excel("/Users/mehdikhalili/Desktop/k.xlsx", sheet = "3")
casel <- casel %>%
  filter(!kin %in% c("a", "ggm", "gm", "m"))

casel <- casel %>%
  mutate(
    kin_label2 = case_when(
      kin == "c"   ~ "پسرعموها، دخترعموها، پسردایی‌ها، دختردایی‌ها، پسرعمه‌ها، دخترعمه‌ها، پسرخاله‌ها و دخترخاله‌ها",
      kin == "d"   ~ "دختران",
      kin == "gd"  ~ "نوه‌های دختری",
      kin == "ggd" ~ "نتیجه‌های دختری",
      kin == "m"   ~ "مادر",
      kin == "n"   ~ "خواهرزاده‌ها و برادرزاده‌های دختر",
      kin == "s"   ~ "خواهران",
      TRUE ~ kin
    )
  )

h1<-casel %>%
  group_by(year,kin_label2) %>%
  summarise(
    count = sum(living),
    .groups = "drop"
  )

h2<-casel %>%
  group_by(year) %>%
  summarise(
    count = sum(living),
    .groups = "drop"
  )

df<-h1


# ---------------------------------------
# 1. Prepare data
# ---------------------------------------

plot_data <- df %>%
  mutate(
    year_start = as.numeric(
      sub("-.*", "", as.character(year))
    )
  )


# ---------------------------------------
# 2. Aggregate data
# ---------------------------------------

plot_wide <- plot_data %>%
  group_by(
    year_start,
    year,
    kin_label2
  ) %>%
  summarise(
    living = mean(count, na.rm = TRUE),
    .groups = "drop"
  )


# ---------------------------------------
# 3. Plot
# ---------------------------------------

p <- ggplot(
  plot_wide,
  aes(
    x = year_start,
    y = living
  )
) +
  
  # Main trajectory
  geom_line(
    linewidth = 1.1,
    colour = "#333333"
  ) +
  
  # Forecast boundary
  geom_vline(
    xintercept = 2025,
    linetype = "dashed",
    linewidth = 0.5,
    colour = "purple"
  ) +
  
  facet_wrap(
    ~ kin_label2,
    ncol = 2,
    scales = "free_y"
  ) +
  
  labs(
    x = "Year",
    y = "Mean number of available kin"
  ) +
  
  scale_x_continuous(
    breaks = seq(
      min(plot_wide$year_start, na.rm = TRUE),
      max(plot_wide$year_start, na.rm = TRUE),
      by = 10
    )
  ) +
  
  theme_classic(base_size = 13) +
  
  theme(
    panel.border = element_blank(),
    strip.background = element_blank(),
    
    strip.text = element_text(
      size = 12,
      face = "bold"
    ),
    
    axis.title = element_text(
      size = 13
    ),
    
    axis.text = element_text(
      size = 10,
      colour = "black"
    ),
    
    panel.grid = element_blank(),
    
    axis.line = element_line(
      colour = "black",
      linewidth = 0.4
    )
  )

p


ggsave(
  "/Users/mehdikhalili/Desktop/۳.png",
  plot = p,
  width = 14,
  height = 8,
  units = "in",
  dpi = 600
)


##################### FOCAL AGE DISTRIBUTION FOR 65 YEARS OLD

casel<-df

df<-filter(casel, year =="1950" | year =="2000" | year =="2050" | year =="2095")

df1<-filter(df, age_focal >=65)


df1 <- df1 %>%
  filter(kin %in% c("d", "gd", "ggd", "n"))

df2<- df1 %>% group_by(age_focal, year, kin,age_kin) %>% 
  summarise(count = sum(living))

df2 <- df2 %>%
  mutate(
    kin_label2 = case_when(
      kin == "d"   ~ "دختران",
      kin == "gd"  ~ "نوه‌های دختری",
      kin == "ggd" ~ "نتیجه‌های دختری",
      kin == "n"   ~ "خواهرزاده‌ها و برادرزاده‌های دختر",
      TRUE ~ kin
    )
  )


df2 <- df2 %>%
  mutate(
    age_kin = factor(
      age_kin,
      levels = sort(unique(as.numeric(as.character(age_kin)))),
      ordered = TRUE
    ),
    
    year = factor(
      year,
      levels = c(
        "1950",
        "2000",
        "2050",
        "2095"
      )
    )
  )


p <- ggplot(
  df2,
  aes(
    x = age_kin,
    y = count,
    colour = year,
    group = year
  )
) +
  
  geom_line(
    linewidth = 1
  ) +
  
  facet_wrap(
    ~ kin_label2,
    scales = "free_y"
  ) +
  
  labs(
    x = "سن خویشاوندان",
    y = "تعداد خویشاوندان",
    colour = NULL
  ) +
  
  theme_bw(base_size = 13) +
  
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 9
    ),
    
    legend.position = "bottom",
    
    strip.text = element_text(
      face = "bold",
      size = 12
    )
  )
p

library(dplyr)
library(ggplot2)

df2_plot <- df2 %>%
  group_by(age_kin, year, kin_label2) %>%
  summarise(
    count = sum(count, na.rm = TRUE),
    .groups = "drop"
  )

p <- ggplot(
  df2_plot,
  aes(
    x = age_kin,
    y = count,
    colour = year,
    group = year
  )
) +
  
  geom_line(linewidth = 1) +
  
  facet_wrap(
    ~ kin_label2,
    scales = "free_y"
  ) +
  
  labs(
    x = "سن خویشاوندان",
    y = "تعداد خویشاوندان",
    colour = NULL
  ) +
  
  theme_bw(base_size = 13) +
  
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      size = 9
    ),
    legend.position = "bottom",
    strip.text = element_text(
      face = "bold",
      size = 12
    )
  )

p
ggsave(
  "C:/Users/m.khalili/Desktop/kinship_plot4.png",
  plot = p,
  width = 12,
  height = 8,
  units = "in",
  dpi = 600
)


