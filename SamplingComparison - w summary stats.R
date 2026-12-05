#setwd("C:/Local Files/Fall 2026/Stat 410/Group Project")

library(tidyverse)
library(readxl)

real_data <- read.csv("sampled_rooms_propalloc_COMPLETE.csv")
room_data <- read_excel("sfu_burnaby_rooms.xlsx")

n <- NROW(real_data)
N <- NROW(room_data)

building_list <- unique(room_data$`Building Name`)

room_clean <- room_data %>%
  mutate(Strata = case_when(
    `Building Name` == "West Mall Centre" ~ "West",
    `Building Name` %in% building_list[c(5,16,19)] ~ "Central",
    `Building Name` %in% building_list[c(1,17,18)] ~ "AQ",
    `Building Name` %in% building_list[c(6,4)] ~ "North",
    `Building Name` %in% building_list[c(8,11,14,13)] ~ "Shrum",
    `Building Name` %in% building_list[c(3,7,15)] ~ "North-East",
    `Building Name` %in% building_list[c(2,9,12)] ~ "South-East"
  ))

real_clean <- real_data %>%
  mutate(Strata = case_when(
    `Building.Name` == "West Mall Centre" ~ "West",
    `Building.Name` %in% building_list[c(5,16,19)] ~ "Central",
    `Building.Name` %in% building_list[c(1,17,18)] ~ "AQ",
    `Building.Name` %in% building_list[c(6,4)] ~ "North",
    `Building.Name` %in% building_list[c(8,11,14,13)] ~ "Shrum",
    `Building.Name` %in% building_list[c(3,7,15)] ~ "North-East",
    `Building.Name` %in% building_list[c(2,9,12)] ~ "South-East"
  ))

N_h_strata <- room_clean %>% count(Strata)
n_h_prop <- real_clean %>% count(Strata)

Sh2_strata <- real_clean %>% 
  group_by(Strata) %>% 
  summarise(variance = var(DownloadSpeed, na.rm = TRUE))

ybar_strata <- real_clean %>%
  group_by(Strata) %>%
  summarise(mean = mean(DownloadSpeed, na.rm = TRUE))

var_strat <- function(nh,Nh,n,sh2) {
  Wh <- Nh/N
  f <- nh/Nh
  return(sum(((Wh)^2)*(1-f)*sh2/nh))
}

strata_var <- var_strat(n_h_prop$n, N_h_strata$n, n, Sh2_strata$variance)
strata_var

mean_strat <- function(Nh,N,ybar) {
  return(sum((Nh/N)*ybar))
}

strata_mean <- mean_strat(N_h_strata$n, N, ybar_strata$mean)
strata_mean

z <- qnorm(0.975)

strata_prop_ci <- strata_mean + c(-1,1)*z*sqrt(strata_var)
strata_prop_ci

strata_prop_e <- 2*z*sqrt(strata_var)
strata_prop_e

#POST STRAT: ROOM TYPE

N_h_post <- room_clean %>% count(`Room Type`)

Ybar_room <- real_clean %>%
  group_by(Room.Type) %>%
  summarise(mean = mean(DownloadSpeed, na.rm = TRUE))

Sh2_room <- real_clean %>% 
  group_by(Room.Type) %>% 
  summarise(variance = var(DownloadSpeed, na.rm = TRUE))
Sh2_room

room_mean <- mean_strat(N_h_post$n, N, Ybar_room$mean)
room_mean

N_h_post

post_var <- function(n,N,Nh,Sh2) {
  Wh <- Nh/N
  f <- n/N
  A <- (1-f)*(1/n)*sum(Wh*Sh2)
  B <- (1/n^2)*sum((1-Wh)*Sh2)
  return(A + B)
}


room_var <- post_var(n,N,N_h_post$n,Sh2_room$variance)
room_var

room_post_ci <- room_mean + c(-1,1)*z*sqrt(room_var)
room_post_ci

room_post_e <- 2*z*sqrt(room_var)
room_post_e

#Population Mean
#https://testmy.net/hoststats/simon_fraser_univers

#137.8

pop_mean <- 137.8
pop_scores <- c(412.88,59.41,510.92,96.55,16.1,943.96,261.72,486.76,
                464.92,5.9,442.82,611.87,651.29,738.72)
pop_var <- var(pop_scores)
pop_var

pop_ci <- pop_mean + c(-1,1)*z*sqrt(pop_var)
pop_ci

pop_e <- 2*z*sqrt(pop_var)
pop_e

ybar_srs <- mean(real_data$DownloadSpeed)
ybar_srs

var_srs <- var(real_data$DownloadSpeed)
var_srs

ybarvar_srs <- (1-(n/N))*var_srs/n
ybarvar_srs

ybar_srs_ci <- ybar_srs + c(-1,1)*z*sqrt(ybarvar_srs)
ybar_srs_ci

ybar_srs_e <- 2*z*sqrt(ybarvar_srs)
ybar_srs_e




# VARIANCE DECOMPOSITION: WITHIN vs BETWEEN STRATA (PROP ALLOC)

# (N-1)S^2 = sum_h (N_h - 1) S_h^2  +  sum_h N_h (ybar_Uh - ybar_U)^2
#            \_______ within _____/     \_________ between _________/
# We only observe the sample, so S_h^2 and ybar_Uh are estimated with the
# sample stratum variances/means (Sh2_strata, ybar_strata) and ybar_U with the
# stratified mean (strata_mean).

decomp <- N_h_strata %>%
  rename(N_h = n) %>%
  left_join(n_h_prop %>% rename(n_h = n), by = "Strata") %>%
  left_join(Sh2_strata %>% rename(S2_h = variance), by = "Strata") %>%
  left_join(ybar_strata %>% rename(ybar_h = mean), by = "Strata") %>%
  mutate(
    W_h = N_h / N,
    n_h_over_n = n_h / n,                        # should be ~ W_h under prop alloc
    within_h = (N_h - 1) * S2_h,                 # (N_h - 1) S_h^2
    between_h = N_h * (ybar_h - strata_mean)^2   # N_h (ybar_Uh - ybar_U)^2
  )
as.data.frame(decomp)

within_ss <- sum(decomp$within_h)
between_ss <- sum(decomp$between_h)
total_ss <- within_ss + between_ss               # = (N-1) S^2
S2_decomp <- total_ss / (N - 1)                  # implied population variance S^2

decomp_summary <- tibble(
  component = c("Within strata", "Between strata", "Total (N-1)S^2"),
  sum_of_squares = c(within_ss, between_ss, total_ss),
  pct_of_total = 100 * c(within_ss, between_ss, total_ss) / total_ss
)
as.data.frame(decomp_summary)

S2_decomp   # compare with var_srs (sample variance from the SRS-style estimate)
var_srs

# Per-unit versions (divide by N): these are what drive the variance formulas
within_var <- sum(decomp$W_h * decomp$S2_h)                      # sum W_h S_h^2
between_var <- sum(decomp$W_h * (decomp$ybar_h - strata_mean)^2) # sum W_h (ybar_h - ybar)^2
within_var
between_var

# Why prop alloc ~ SRS:
# Var(ybar_prop) = (1-f)/n * sum W_h S_h^2        (within part only)
# Var(ybar_srs)  ~ (1-f)/n * (within + between)
# so the gain from stratifying is ~ (1-f)/n * between_var
f <- n / N
var_prop_within <- (1 - f) / n * within_var      # prop alloc variance (formula version)
var_srs_decomp <- (1 - f) / n * (within_var + between_var)
var_reduction <- var_srs_decomp - var_prop_within   # = (1-f)/n * between_var

var_prop_within
strata_var       # check: should be close to var_prop_within (differs only via rounding of n_h)
var_srs_decomp
ybarvar_srs      # check: compare with the SRS variance computed above

var_reduction
100 * var_reduction / var_srs_decomp   # % reduction in variance from stratifying
100 * between_var / (within_var + between_var)  # between share of total variance






#srs ~= strata prop alloc ~= room post strat

## create the tibble for final reporting 
summary_method = tibble(
  method = character(), 
  y_bar = double(), 
  var_y_bar = numeric(), 
  ci95_min = numeric(), 
  ci95_max = numeric(),
  cv = numeric(),
  var_compare_srs = numeric()
  )  

new_row = list("SRS", ybar_srs, ybarvar_srs, ybar_srs_ci[1], ybar_srs_ci[2], ybar_srs/sqrt(ybarvar_srs), ybarvar_srs/ybarvar_srs)
summary_method = bind_rows(summary_method, as_tibble(setNames(new_row, names(summary_method))))

new_row = list("Prop Alloc", strata_mean, strata_var, strata_prop_ci[1], strata_prop_ci[2], strata_mean/sqrt(strata_var), strata_var/ybarvar_srs)
summary_method = bind_rows(summary_method, as_tibble(setNames(new_row, names(summary_method))))

new_row = list("Post Strat", room_mean, room_var, room_post_ci[1], room_post_ci[2], room_mean/sqrt(room_var), room_var/ybarvar_srs)
summary_method = bind_rows(summary_method, as_tibble(setNames(new_row, names(summary_method))))

as.data.frame(summary_method)

room_mean


fit <- aov(DownloadSpeed ~ factor(Strata), data = real_clean)
summary(fit)

tab <- summary(fit)[[1]]
F_val <- tab[["F value"]][1]
p_val <- tab[["Pr(>F)"]][1]
df1 <- tab[["Df"]][1]
df2 <- tab[["Df"]][2]
c(F = F_val, df1 = df1, df2 = df2, p = p_val)


# POST-STRAT (ROOM TYPE): GAIN vs PENALTY

f <- n / N
Wh_room <- N_h_post$n / N

post_tbl <- tibble(
  room_type = N_h_post$`Room Type`,
  N_h = N_h_post$n,
  W_h = Wh_room,
  ybar_h = Ybar_room$mean,
  S2_h = Sh2_room$variance,
  penalty_h = (1 / n^2) * (1 - Wh_room) * Sh2_room$variance  # each stratum's share of penalty
)
as.data.frame(post_tbl)

within_var_room  <- sum(Wh_room * Sh2_room$variance)
between_var_room <- sum(Wh_room * (Ybar_room$mean - room_mean)^2)

A       <- (1 - f) / n * within_var_room   # proportional-allocation-type term
gain    <- (1 - f) / n * between_var_room  # variance removed by stratifying on room type
penalty <- sum(post_tbl$penalty_h)         # B: cost of post-stratifying

gain
penalty
penalty - gain          # > 0 means post-stratification does worse than SRS

# Checks
A + penalty             # should equal room_var
room_var
(1 - f) / n * (within_var_room + between_var_room) - gain + penalty  # SRS-equivalent minus gain plus penalty