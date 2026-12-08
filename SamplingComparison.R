setwd("C:/Local Files/Fall 2026/Stat 410/Group Project")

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

#srs ~= strata prop alloc ~= room post strat

#Sampling Method Comparison Plot (made with help of Gemini)

# 1. Combine estimates and CIs into a tidy data frame
comparison_df <- tibble(
  Method = factor(
    c("SRS", "Stratified (Prop. Alloc.)", "Post-Stratification (Room)"),
    levels = c("SRS", "Stratified (Prop. Alloc.)", "Post-Stratification (Room)")
  ),
  Mean  = c(ybar_srs, strata_mean, room_mean),
  Lower = c(ybar_srs_ci[1], strata_prop_ci[1], room_post_ci[1]),
  Upper = c(ybar_srs_ci[2], strata_prop_ci[2], room_post_ci[2])
)

# 2. Plot means and 95% confidence intervals
ggplot(comparison_df, aes(x = Method, y = Mean, color = Method)) +
  
  
  # Error bars and point estimates
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.15, linewidth = 0.9) +
  geom_point(size = 3.5) +
  
  # Direct data labels for exact means
  geom_text(aes(label = round(Mean, 2)), hjust = -0.35, show.legend = FALSE) +
  
  # Upper CI bound label (just above the top bar)
  geom_text(aes(y = Upper, label = round(Upper, 2)), 
            vjust = -0.6, size = 3.2, show.legend = FALSE) +
  
  # Lower CI bound label (just below the bottom bar)
  geom_text(aes(y = Lower, label = round(Lower, 2)), 
            vjust = 1.6, size = 3.2, show.legend = FALSE) +
  
  coord_cartesian(ylim = c(100,130)) +
  
  # Labels and theme
  labs(
    title = "Estimated Mean Download Speed by Sampling Design",
    subtitle = "Point estimates with 95% confidence intervals",
    x = "Sampling Method",
    y = "Download Speed (Mbps)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "none",
    panel.grid.minor = element_blank()
  )
