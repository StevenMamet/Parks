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

curr_year <- 2025

# Source functions
source("~/Desktop/Workspace/earthwatch/R_functions/R_functions.R")

# Set working directory
setwd("~/Desktop/Workspace/")

#__________________________________-----
# Microclimate ----

## Read in the data ----
# ch <- read_csv("./Earthwatch/Churchill/data/microclimate_20000101_20221010_filled.csv", header = T)[-1]
microclimate <- read_latest_dated_file(
  dir     = "./Earthwatch/Churchill/data/",
  pattern = "^microclimate_\\d{8}_\\d{8}_filled\\.csv$",
  drop_first_col = TRUE
)

ch <- microclimate$data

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

mean2006_2024 <- ch_annual %>% 
  filter(season_year >= 2006, season_year <= (!!curr_year - 1)) %>% 
  summarise(mean150 = mean(mean150, na.rm = T))

mean_150 <- ch_annual %>% 
  filter(season_year == !!curr_year - 1) %>% 
  mutate(diff = mean150 - pull(mean2006_2024))

ch_annual %>% 
  filter(season_year >= 2006) %>% 
  ggplot(aes(x = season_year, y = mean150)) +
  geom_line() +
  geom_hline(
    data = mean2006_2024,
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
summary(rlkneg80w <- lm(rlkneg80 ~ season_year, data = ch_temps_w[-c(1,nrow(ch_temps_w)),]))     # 2025 SIG

summary(mlkneg80c <- lm(mlkneg80 ~ season_year, data = ch_temps_c[-c(1,nrow(ch_temps_c)),]))     # ns
summary(rlkneg80c <- lm(rlkneg80 ~ season_year, data = ch_temps_c[-c(1,nrow(ch_temps_c)),]))     # 2025 SIG

ch_temps_w %>% 
  ggplot(aes(x = season_year, y = mlk150)) + geom_line() + 
  geom_line(aes(y = rlk150), color = "blue")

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
    site %in% c("Roberge Lake: Tree Island") ~ "island",
    site %in% c("Broad: Riparian Forest","Broad: Spruce Forest","Owl: Spruce Forest","Mary Lake: Forest") ~ "forest",
    site %in% c("Broad: Shrub") ~ "shrub",
    site %in% c("Broad: Sedge Fen","Owl: Coastal Fen") ~ "fen",
    site %in% c("Roberge Lake: Peat Plateau - Ice Wedge") ~ "wedge",
    site %in% c("Roberge Lake: Peat Plateau - Polygon Center") ~ "polygon",
    site %in% c("Broad: Coastal Beach Ridge","Owl: Coastal Beach Ridge") ~ "beach",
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
snow_2025 <- snow %>% 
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
  left_join(snow_2025, by = "type") %>% 
  rename(snow_mean = mean.x,
         snow_2025 = mean.y) %>% 
  rowwise() %>% 
  mutate(percent_diff = ((snow_2025 - snow_mean)/snow_mean)*100)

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
var.test(beach_cg, beach_tg)      # hetero
var.test(fen_cg, fen_tg)          # homo
var.test(forest_cg, forest_tg)    # hetero
var.test(island_cg, island_tg)    # hetero
var.test(polygon_cg, polygon_tg)  # hetero
var.test(shrub_cg, shrub_tg)      # hetero
var.test(wedge_cg, wedge_tg)      # hetero

### t-tests ----
# snow accumlation sites: forest, tree island, shrub, wedge
t.test(forest_cg, forest_tg, var.equal = FALSE)     # t = 2.2953, df = 443.85, p-value = 0.02218
t.test(island_cg, island_tg, var.equal = FALSE)     # t = -14.697, df = 142.1, p-value < 2.2e-16
t.test(shrub_cg, shrub_tg, var.equal = FALSE)       # t = -4.0644, df = 102.39, p-value = 9.462e-05
t.test(wedge_cg, wedge_tg, var.equal = FALSE)       # t = -5.416, df = 40.771, p-value = 2.962e-06
# wind swept: beach, fen, polygon
t.test(beach_cg, beach_tg, var.equal = FALSE)       # t = 5.0751, df = 313.86, p-value = 6.645e-07
t.test(fen_cg, fen_tg, var.equal = TRUE)            # t = -4.3751, df = 1002, p-value = 1.341e-05
t.test(polygon_cg, polygon_tg, var.equal = FALSE)   # t = 5.9455, df = 57.914, p-value = 1.684e-07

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

#__________________________________-----
# Archived code ----

# ## Export at 6 x 3.5
# 
# treed_cols <- rep(wes_palette("BottleRocket2")[4], 4)
# disturbed_cols <- rep(wes_palette("FantasticFox1")[4], 3)
# fen_cols <- wes_palette("FantasticFox1")[2]
# treeless_cols <- rep(wes_palette("FantasticFox1")[3], 3)
# col_pal <- c(treed_cols, disturbed_cols, fen_cols, treeless_cols)
# col_pal2 <- c(treed_cols[1], disturbed_cols[1], fen_cols[1], treeless_cols[1])
# 
# # Warm
# jpeg("~/Desktop/Workspace/Earthwatch/Churchill/figures/warmT_2022.jpg", width = 5, height = 7, units = "in", res = 300)
# par(xpd = F)
# par(mar = c(2,2,1,1), oma = c(2,2,0,0))
# par(mfrow = c(3,1))
# ## Air T
# matplot(ch_temps_w$season_year[-c(1,23)], ch_temps_w[-c(1,23),c(3:6,8:14)], 
#         type = "l", col = col_pal, 
#         lty = 1, ylab = "", xlab = "", ylim = c(6,15))
# mtext("Air (°C)", side = 2, line = 2.5, cex = 0.7)
# abline(coef(bwp150w), lty=2, col = wes_palette("FantasticFox1")[4])
# ## Grd T
# matplot(ch_temps_w$season_year[-c(1,23)], ch_temps_w[-c(1,23),c(16:19,21:27)], 
#         type = "l", col = col_pal, 
#         lty = 1, ylab = "", xlab = "", ylim = c(5,14))
# mtext("Ground surface (°C)", side = 2, line = 2.5, cex = 0.7)
# abline(coef(ppd0w), lty=2, col = wes_palette("FantasticFox1")[3])
# abline(coef(wsu0w), lty=2, col = wes_palette("BottleRocket2")[4])
# abline(coef(bfr0w), lty=2, col = wes_palette("BottleRocket2")[4])
# abline(coef(pfr0w), lty=2, col = wes_palette("BottleRocket2")[4])
# ## -80 T
# matplot(ch_temps_w$season_year[-c(1,23)], ch_temps_w[-c(1,23),c(28:31,33:39)], type = "l", 
#         col = col_pal, 
#         lty = 1, ylab = "", xlab = "", ylim = c(-2,12))
# mtext("Subsurface (°C)", side = 2, line = 2.5, cex = 0.7)
# mtext("Year", side = 1, line = 2.5, cex = 0.7)
# abline(coef(ppaneg80w), lty=2, col = wes_palette("FantasticFox1")[3])
# abline(coef(fenneg80w), lty=2, col = wes_palette("FantasticFox1")[2])
# abline(coef(wsuneg80w), lty=2, col = wes_palette("BottleRocket2")[4])
# abline(coef(pfrneg80w), lty=2, col = wes_palette("FantasticFox1")[4])
# abline(coef(bwpneg80w), lty=2, col = wes_palette("FantasticFox1")[4])
# 
# par(xpd = NA)
# legend(2004,12, c("Treed","Fen","Disturbed","Treeless"), 
#        col = col_pal2, 
#        horiz = T, lty = 1, cex = 1, bty = "n", y.intersp = 1, text.width = 2)
# dev.off()
# 
# # Cool
# jpeg("~/Desktop/Workspace/Earthwatch/Churchill/figures/coolT_2022.jpg", width = 5, height = 7, units = "in", res = 300)
# par(xpd = F)
# par(mar = c(2,2,1,1), oma = c(2,2,0,0))
# par(mfrow = c(3,1))
# ## Air T
# matplot(ch_temps_c$season_year[-c(1,23,24)], ch_temps_c[-c(1,23,24),c(3:6,8:14)], 
#         type = "l", col = col_pal, 
#         lty = 1, ylab = "", xlab = "", ylim = c(-16.5,-9))
# mtext("Air (°C)", side = 2, line = 2.5, cex = 0.7)
# ## Grd T
# matplot(ch_temps_c$season_year[-c(1,23,24)], ch_temps_c[-c(1,23,24),c(16:19,21:27)], 
#         type = "l", col = col_pal, 
#         lty = 1, ylab = "", xlab = "", ylim = c(-16,1))
# mtext("Ground surface (°C)", side = 2, line = 2.5, cex = 0.7)
# abline(coef(tun0c), lty=2, col = wes_palette("FantasticFox1")[3])
# abline(coef(ppa0c), lty=2, col = wes_palette("FantasticFox1")[3])
# abline(coef(ppd0c), lty=2, col = wes_palette("FantasticFox1")[3])
# abline(coef(tis0c), lty=2, col = wes_palette("BottleRocket2")[4])
# abline(coef(airp0c), lty=2, col = wes_palette("BottleRocket2")[4])
# abline(coef(bfr0c), lty=2, col = wes_palette("BottleRocket2")[4])
# abline(coef(pfr0c), lty=2, col = wes_palette("BottleRocket2")[4])
# abline(coef(fen0c), lty=2, col = wes_palette("FantasticFox1")[2])
# ## -80 T
# matplot(ch_temps_c$season_year[-c(1,23,24)], ch_temps_c[-c(1,23,24),c(28:31,33:39)], type = "l", 
#         col = col_pal, 
#         lty = 1, ylab = "", xlab = "", ylim = c(-9,4))
# mtext("Subsurface (°C)", side = 2, line = 2.5, cex = 0.7)
# mtext("Year", side = 1, line = 2.5, cex = 0.7)
# abline(coef(ppaneg80c), lty=2, col = wes_palette("FantasticFox1")[3])
# abline(coef(fenneg80c), lty=2, col = wes_palette("FantasticFox1")[2])
# abline(coef(tisneg80c), lty=2, col = wes_palette("BottleRocket2")[4])
# abline(coef(bfrneg80c), lty=2, col = wes_palette("FantasticFox1")[4])
# abline(coef(pfrneg80c), lty=2, col = wes_palette("FantasticFox1")[4])
# abline(coef(bwpneg80c), lty=2, col = wes_palette("FantasticFox1")[4])
# 
# par(xpd = NA)
# legend(2004,4, c("Treed","Fen","Disturbed","Treeless"), 
#        col = col_pal2, 
#        horiz = T, lty = 1, cex = 1, bty = "n", y.intersp = 1, text.width = 2)
# dev.off()