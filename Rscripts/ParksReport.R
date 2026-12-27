# This script will read in the Wapusk microclimate, snow, and needle data
# and run some simple analyses for the the year-end report

# Libraries ----
rm(list = ls())

library(dplyr)
library(lubridate)
library(pscl)
library(lmtest)
library(scales)
library(tidyverse)
library(wesanderson)

curr_year <- 2026

# Source functions
source("~/Desktop/Workspace/earthwatch/R_functions/R_functions.R")

# Set working directory
setwd("~/Desktop/Workspace/")

#__________________________________-----
# Microclimate ----

## Read in the data ----
# ch <- read_csv("./Earthwatch/Churchill/data/microclimate_20000101_20221010_filled.csv", header = T)[-1]

# 2026-12-27: Steve's note to future self: I filled both the LTEMS and Parks datasets separately
# Need to merge and rename to use the most robust filled data
microclimate <- read_latest_dated_file(
  dir     = "./Parks/data/",
  pattern = "^parks_microclimate_\\d{8}_\\d{8}_filled\\.csv$",
  drop_first_col = TRUE
)
ch_microclimate <- read_latest_dated_file(
  dir     = "./Earthwatch/Churchill/data/",
  pattern = "^microclimate_\\d{8}_\\d{8}_filled\\.csv$",
  drop_first_col = TRUE
)

pc <- microclimate$data %>% rename(Date = date)
ch <- ch_microclimate$data

ch <- ch %>% left_join(pc, by = "Date")

fix_names <- c("rlk150","rlkneg5","rlkneg10","rlkneg15","rlkneg20","rlkneg40","rlkneg80",
  "mlk150","mlk0","mlkneg20","mlkneg40","mlkneg80")

ch <- ch %>% select(-all_of(fix_names)) %>% 
  rename(
    rlk150 = rlk_temp_150_avg,
    rlkneg5 = rlk_temp_5_avg,
    rlkneg10 = rlk_temp_10_avg,
    rlkneg15 = rlk_temp_15_avg,
    rlkneg20 = rlk_temp_20_avg,
    rlkneg40 = rlk_temp_40_avg,
    rlkneg80 = rlk_temp_80_avg,
    mlk150 = mlk_temp_150_avg,
    mlk0 = mlk_temp_0_avg,
    mlkneg20 = mlk_temp_20_avg,
    mlkneg40 = mlk_temp_40_avg,
    mlkneg80= mlk_temp_80_avg
    )

## Data wrangling ----
### Format date, add seasons/season_year ----
ch <- ch %>% 
  mutate(Date = ymd(Date), 
         season_year = ifelse(month(Date) == 10 | month(Date) == 11 | month(Date) == 12,
                              year(Date) + 1, year(Date)),
         season = case_when(month(Date) %in% c(10,11,12,1,2,3,4,5) ~ "cool",
                            month(Date) %in% c(6, 7, 8, 9) ~ "warm",
                            T ~ NA_character_
         ))
  

ch_temps_season <- ch %>% 
  group_by(season_year, season) %>% 
  summarise(across(ends_with(c("airp150","bsw150","tis150","wsu150","mlk150","fen150","bfr150","pfr150",
                               "bwp150","ppa150","ppd150","tun150","rlk150",
                               "airp0","bsw0","tis0","wsu0","mlk0","fen0","bfr0","pfr0",
                               "bwp0","ppa0","ppd0","tun0","rlk0", # No ground surface for RLK
                               "neg80")), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
  select(season_year, season, mlk150, mlkneg80, rlk150, rlkneg80)

### Subsets ----
ch_temps_w <- subset(ch_temps_season, season == "warm")
ch_temps_c <- subset(ch_temps_season, season == "cool")
matplot(ch_temps_w[,-c(1:3)], type = "l")
matplot(ch_temps_c[,-c(1:3)], type = "l")

ch_annual <- ch %>% 
  group_by(season_year) %>% 
  summarise(mean150 = mean(c(mlk150,rlk150), na.rm = T))

mean2006_2025 <- ch_annual %>% 
  filter(season_year >= 2006, season_year <= (!!curr_year - 1)) %>% 
  summarise(mean150 = mean(mean150, na.rm = T))

mean_150 <- ch_annual %>% 
  filter(season_year == !!curr_year - 1) %>% 
  mutate(diff = mean150 - pull(mean2006_2025))

ch_annual %>% 
  filter(season_year >= 2006) %>% 
  ggplot(aes(x = season_year, y = mean150)) +
  geom_line() +
  geom_hline(
    data = mean2006_2025,
    aes(yintercept = mean150),
    linetype = "dashed"
  )

### Regressions ----
#### Air ----
summary(mlk150w <- lm(mlk150 ~ season_year, data = ch_temps_w[-c(1,nrow(ch_temps_w)),]))     # ns
summary(rlk150w <- lm(rlk150 ~ season_year, data = ch_temps_w[-c(1,nrow(ch_temps_w)),]))     # ns

summary(mlk150c <- lm(mlk150 ~ season_year, data = ch_temps_c[-c(1,nrow(ch_temps_c)),]))     # ns
summary(rlk150c <- lm(rlk150 ~ season_year, data = ch_temps_c[-c(1,nrow(ch_temps_c)),]))     # ns

#### Permafrost ----
summary(mlkneg80w <- lm(mlkneg80 ~ season_year, data = ch_temps_w[-c(1,nrow(ch_temps_w)),]))     # ns
summary(rlkneg80w <- lm(rlkneg80 ~ season_year, data = ch_temps_w[-c(1,nrow(ch_temps_w)),]))     # 2025|2026 SIG

summary(mlkneg80c <- lm(mlkneg80 ~ season_year, data = ch_temps_c[-c(1,nrow(ch_temps_c)),]))     # 2026 SIG
summary(rlkneg80c <- lm(rlkneg80 ~ season_year, data = ch_temps_c[-c(1,nrow(ch_temps_c)),]))     # 2025|2026 SIG

ch %>% ggplot(aes(x = Date, y = rlk150)) + geom_line()

ch_temps_w %>% 
  ggplot(aes(x = season_year, y = mlk150)) + geom_line() + 
  geom_line(aes(y = rlk150), color = "blue") +
  labs(title = "Warm season air temperatures")

ch_temps_w %>% 
  ggplot(aes(x = season_year, y = mlkneg80)) + geom_line() + 
  geom_line(aes(y = rlkneg80), color = "blue")

ch_temps_c %>% 
  filter(season_year < !!curr_year) %>% 
  ggplot(aes(x = season_year, y = mlk150)) + geom_line() + 
  geom_line(aes(y = rlk150), color = "blue")

ch_temps_c %>% 
  filter(season_year < !!curr_year) %>% 
  ggplot(aes(x = season_year, y = mlkneg80)) + geom_line() + 
  geom_line(aes(y = rlkneg80), color = "blue")

#__________________________________-----
# Snow ----

## Read in the data ----
snow <- read_csv("~/Desktop/Workspace/Parks/data/parks_snow_2006_onwards.csv")

## Data wrangling ----
# [1] "forest"  "beach"   "fen"     "shrub"   "wedge"   "polygon" "island" 
snow <- snow %>% 
  mutate(type = case_when(
    site %in% c("Roberge Island") ~ "island",
    site %in% c("Mary Lake","Owl Spruce","Broad Riparian","Broad Spruce") ~ "forest",
    site %in% c("Broad Shrub") ~ "shrub",
    site %in% c("Owl Sedge","Broad Sedge") ~ "fen",
    site %in% c("Roberge Wedge") ~ "wedge",
    site %in% c("Roberge Crest") ~ "polygon",
    site %in% c("Broad Ridge","Owl Ridge") ~ "beach",
    TRUE ~ NA
  )) %>% 
  filter(!is.na(type))

snow %>% 
  ggplot(aes(x = factor(year), y = depth)) +
  geom_boxplot() + 
  facet_wrap(~type, scale="free")

boot_ci <- function(x, R = 2000, level = 0.95) {
  x <- x[is.finite(x)]
  if (length(x) < 2) return(c(lower = NA_real_, upper = NA_real_))
  boot_means <- replicate(R, mean(sample(x, replace = TRUE)))
  alpha <- (1 - level) / 2
  as.numeric(quantile(boot_means, probs = c(alpha, 1 - alpha), names = FALSE))
}

plot_snow_by_ecosystem <- function(dat,
                                   y = depth,
                                   ecosystem = type,
                                   x = year,
                                   R = 2000,
                                   level = 0.95,
                                   colors = NULL,
                                   ribbon_alpha = 0.25,
                                   point_alpha = 0.15,
                                   jitter_width = 0.15,
                                   title = "Annual snow depth by ecosystem",
                                   ylab = "Snow depth (cm)") {
  # tidy-eval capture
  y <- rlang::enquo(y)
  ecosystem <- rlang::enquo(ecosystem)
  x <- rlang::enquo(x)
  
  dat2 <- dat %>%
    filter(!is.na(!!x), !is.na(!!y), !is.na(!!ecosystem))
  
  # annual summary per ecosystem
  annual_summary <- dat2 %>%
    group_by(!!ecosystem, !!x) %>%
    summarise(
      mean_y = mean(!!y, na.rm = TRUE),
      ci = list(boot_ci(pick(!!y)[[1]], R = R, level = level)),
      .groups = "drop"
    ) %>%
    mutate(
      lower = map_dbl(ci, 1),
      upper = map_dbl(ci, 2)
    )
  
  p <- ggplot() +
    geom_ribbon(
      data = annual_summary,
      aes(x = !!x, ymin = lower, ymax = upper, fill = !!ecosystem),
      alpha = ribbon_alpha,
      colour = NA
    ) +
    geom_line(
      data = annual_summary,
      aes(x = !!x, y = mean_y, colour = !!ecosystem),
      linewidth = 1
    ) +
    geom_point(
      data = dat2,
      aes(x = !!x, y = !!y, colour = !!ecosystem),
      alpha = point_alpha,
      size = 2,
      position = position_jitter(width = jitter_width, height = 0)
    ) +
    labs(title = title, x = "Year", y = ylab, colour = "Ecosystem", fill = "Ecosystem") +
    theme_bw()
  
  # custom colors (named vector strongly recommended)
  if (!is.null(colors)) {
    p <- p +
      scale_colour_manual(values = colors, drop = FALSE) +
      scale_fill_manual(values = colors, drop = FALSE)
  }
  
  p
}

my_cols <- c(
  island = "#006100",
  forest = "#228B22",
  shrub = "#008B8B",
  fen = "#D95F02",
  wedge = "#7570B3",
  polygon = "darkkhaki",
  beach = "sandybrown"
)

plot_snow_by_ecosystem(
  dat = snow,
  colors = my_cols,
  title = "Annual snow depth (all ecosystems)"
)


plots <- split(snow, snow$type) %>% 
  purrr::imap(\(df, nm)
              plot_snow_by_ecosystem(df, colors = my_cols, title = paste("Annual snow depth:", nm))
  )

plots$forest   # view one
# or print in a loop
purrr::walk(plots, print)




### Mean depth (all years != t) ----
`%nin%` <- Negate(`%in%`)
snow_mean <- snow %>% 
  filter(year %nin% c(curr_year,(curr_year - 1))) %>% 
  group_by(type) %>% 
  reframe(mean = mean(depth, na.rm = T))

# # A tibble: 7 × 2
# type     mean
# <chr>   <dbl>
# 1 beach   18.4 
# 2 fen     41.8 
# 3 forest  64.6 
# 4 island  99.2 
# 5 polygon  8.96
# 6 shrub   86.4 
# 7 wedge   35.0 

### Mean depth (year == t) ----
snow_2026 <- snow %>% 
  filter(year %in% c(curr_year,(curr_year - 1))) %>% 
  group_by(type) %>% 
  reframe(mean = mean(depth, na.rm = T))

# # A tibble: 7 × 2
# type      mean
# <chr>    <dbl>
# 1 beach    13.9 
# 2 fen      48.5 
# 3 forest   62.5 
# 4 island  128.  
# 5 polygon   5.82
# 6 shrub    91.7 
# 7 wedge    44.6 

### Join global and current year mean ----
df_snow <- snow_mean %>% 
  left_join(snow_2026, by = "type") %>% 
  rename(snow_mean = mean.x,
         snow_2026 = mean.y) %>% 
  rowwise() %>% 
  mutate(percent_diff = ((snow_2026 - snow_mean)/snow_mean)*100)

## Stats ----
### Test (year == t) & control (year != t) datasets ----
beach_tg <- snow %>% filter(type == "beach", year %in% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
beach_cg <- snow %>% filter(type == "beach", year %nin% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
fen_tg <- snow %>% filter(type == "fen", year %in% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
fen_cg <- snow %>% filter(type == "fen", year %nin% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
forest_tg <- snow %>% filter(type == "forest", year %in% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
forest_cg <- snow %>% filter(type == "forest", year %nin% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
island_tg <- snow %>% filter(type == "island", year %in% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
island_cg <- snow %>% filter(type == "island", year %nin% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
polygon_tg <- snow %>% filter(type == "polygon", year %in% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
polygon_cg <- snow %>% filter(type == "polygon", year %nin% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
shrub_tg <- snow %>% filter(type == "shrub", year %in% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
shrub_cg <- snow %>% filter(type == "shrub", year %nin% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
wedge_tg <- snow %>% filter(type == "wedge", year %in% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()
wedge_cg <- snow %>% filter(type == "wedge", year %nin% c(curr_year,(curr_year - 1)), !is.na(depth)) %>% select(depth) %>% deframe()

### Variance tests ----
is_hetero <- function(x, y, alpha = 0.05) {
  x <- na.omit(x)
  y <- na.omit(y)
  if (length(x) < 2 || length(y) < 2) return(NA)
  var.test(x, y)$p.value < alpha
}
beach_boolean <- is_hetero(beach_cg, beach_tg)
fen_boolean <- is_hetero(fen_cg, fen_tg)
forest_boolean <- is_hetero(forest_cg, forest_tg)
island_boolean <- is_hetero(island_cg, island_tg)
polygon_boolean <- is_hetero(polygon_cg, polygon_tg)
shrub_boolean <- is_hetero(shrub_cg, shrub_tg)
wedge_boolean <- is_hetero(wedge_cg, wedge_tg)

### t-tests ----
# snow accumlation sites: forest, tree island, shrub, wedge
if(!is.na(forest_boolean)){t.test(forest_cg, forest_tg, var.equal = forest_boolean)}     # t = 2.2953, df = 443.85, p-value = 0.02218
if(!is.na(island_boolean)){t.test(island_cg, island_tg, var.equal = island_boolean)}     # t = -14.697, df = 142.1, p-value < 2.2e-16
if(!is.na(shrub_boolean)){t.test(shrub_cg, shrub_tg, var.equal = shrub_boolean)}       # t = -4.0644, df = 102.39, p-value = 9.462e-05
if(!is.na(wedge_boolean)){t.test(wedge_cg, wedge_tg, var.equal = wedge_boolean)}       # t = -5.416, df = 40.771, p-value = 2.962e-06
# wind swept: beach, fen, polygon
if(!is.na(beach_boolean)){t.test(beach_cg, beach_tg, var.equal = beach_boolean)}       # t = 5.0751, df = 313.86, p-value = 6.645e-07
if(!is.na(fen_boolean)){t.test(fen_cg, fen_tg, var.equal = fen_boolean)}            # t = -4.3751, df = 1002, p-value = 1.341e-05
if(!is.na(polygon_boolean)){t.test(polygon_cg, polygon_tg, var.equal = polygon_boolean)}   # t = 5.9455, df = 57.914, p-value = 1.684e-07

df_snow %>% filter(type %in% c("forest", "island", "shrub", "wedge"))
df_snow %>% filter(type %nin% c("forest", "island", "shrub", "wedge"))

#__________________________________-----
# Needles ----

## Read in the data ----
needles <- read_csv("~/Desktop/Workspace/Parks/data/parks_needles_2013_2020.csv")

## Data wrangling ----
### Subset to only parks sites ----
levels(as.factor(needles$Site))
needles <- needles %>% 
  filter(Site %in% c("BR","BRR","BSF","MLK","OR","OSF","RLK")) %>% 
  mutate(gmin = as.numeric(gmin),
         Zone = ifelse(Zone == "R","F",Zone)) %>% 
  filter(Zone == "F")

### Visual inspection ----
needles %>% 
  ggplot(aes(x=Aspect, y=gmin, fill=as.factor(year))) +
  geom_boxplot()

### Percent difference between years & ranks ----
#### Epidermal conductance ----
n_df <- needles %>% 
  group_by(year) %>% 
  summarise(gmin = mean(gmin, na.rm = T)) %>% 
  mutate(prop = (gmin - mean(gmin)) / mean(gmin),
         rank = rank(gmin))

#### Air temperatures ----
t_df <- ch_temps_w %>% 
  filter(season_year >= 2013, season_year < 2021) %>% 
  rowwise() %>% 
  mutate(mean150 = mean(c(mlk150, rlk150), na.rm = T)) %>% 
  group_by(season_year) %>% 
  summarise(mean150 = mean(mean150, na.rm = T)) %>% 
  mutate(prop = (mean150 - mean(mean150)) / mean(mean150),
         rank = rank(-mean150))

