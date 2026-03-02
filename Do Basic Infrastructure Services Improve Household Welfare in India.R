# Project : Infrastructure & Welfare using IHDS
# Author  : Rajrshi Koisa
# Files   : DS0002.dta (household)
#           DS0003.dta (individual)


library(haven)
library(dplyr)
library(ggplot2)

setwd("C:/Users/rajrs/OneDrive/Desktop/IHDS")

hh <- read_dta("DS0002.dta") %>%
  select(
    HHID,
    FU1,         # electricity
    SATOILET,    # toilet
    WATER,       # drinking water
    FULPG,       # LPG
    ASSETS       # asset index
  ) %>%
  distinct(HHID, .keep_all = TRUE)

ind <- read_dta("DS0003.dta") %>%
  select(
    HHID,
    PERSONID,
    RO3,   # sex
    RO5,   # age
    RO8,   # working
    ED5    # education
  )


# RQ1
# Does clean cooking fuel improve children’s schooling?

rq1 <- ind %>%
  filter(RO5 >= 6 & RO5 <= 18) %>%
  left_join(hh %>% select(HHID, FULPG), by = "HHID") %>%
  mutate(
    clean_fuel = ifelse(FULPG == 1, 1, 0)
  )

model_rq1 <- lm(
  ED5 ~ clean_fuel,
  data = rq1
)

summary(model_rq1)

rq1_plot <- rq1 %>%
  filter(!is.na(ED5)) %>%
  group_by(clean_fuel) %>%
  summarise(mean_school = mean(ED5, na.rm = TRUE))

ggplot(rq1_plot,
       aes(x = factor(clean_fuel),
           y = mean_school)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "Clean cooking fuel (0 = No, 1 = Yes)",
    y = "Average schooling indicator (ED5)",
    title = "Children’s schooling by clean cooking fuel"
  ) +
  theme_minimal()


# RQ2
# Does electricity & sanitation improve women's labour participation?

rq2 <- ind %>%
  filter(RO3 == 2) %>%
  left_join(
    hh %>% select(HHID, FU1, SATOILET),
    by = "HHID"
  ) %>%
  mutate(
    electricity = ifelse(FU1 == 1, 1, 0),
    toilet      = ifelse(SATOILET == 1, 1, 0),
    working     = ifelse(RO8 == 1, 1, 0)
  ) %>%
  filter(!is.na(ED5), !is.na(RO5))

model_rq2 <- glm(
  working ~ electricity + toilet + RO5 + ED5,
  data   = rq2,
  family = binomial
)

summary(model_rq2)


rq2_plot <- rq2 %>%
  group_by(electricity) %>%
  summarise(share_working = mean(working, na.rm = TRUE))

ggplot(rq2_plot,
       aes(x = factor(electricity),
           y = share_working)) +
  geom_col(fill = "darkgreen") +
  labs(
    x = "Electricity access (0 = No, 1 = Yes)",
    y = "Share of women working",
    title = "Women’s labour participation by electricity access"
  ) +
  theme_minimal()


# RQ3
# Is there a measurable improvement in household economic well-being?

rq3 <- hh %>%
  mutate(
    electricity = ifelse(FU1 == 1, 1, 0),
    toilet      = ifelse(SATOILET == 1, 1, 0),
    water       = ifelse(WATER == 1, 1, 0)
  )


hh_controls <- ind %>%
  group_by(HHID) %>%
  summarise(
    hh_size = n(),
    mean_edu = mean(ED5, na.rm = TRUE)
  )

rq3_final <- rq3 %>%
  left_join(hh_controls, by = "HHID") %>%
  filter(!is.na(mean_edu))

model_rq3 <- lm(
  ASSETS ~ electricity + toilet + water + hh_size + mean_edu,
  data = rq3_final
)

summary(model_rq3)
rq3_plot <- rq3_final %>%
  mutate(
    infra_index = electricity + toilet + water
  )

ggplot(rq3_final,
       aes(x = factor(electricity),
           y = ASSETS)) +
  geom_boxplot(fill = "orange") +
  labs(
    x = "Electricity access (0 = No, 1 = Yes)",
    y = "Household asset index",
    title = "Household assets by electricity access"
  ) +
  theme_minimal()


ggplot(rq3_final,
       aes(x = factor(toilet),
           y = ASSETS)) +
  geom_boxplot(fill = "skyblue") +
  labs(
    x = "Toilet facility (0 = No, 1 = Yes)",
    y = "Household asset index",
    title = "Household assets by toilet facility"
  ) +
  theme_minimal()


ggplot(rq3_final,
       aes(x = factor(water),
           y = ASSETS)) +
  geom_boxplot(fill = "lightgreen") +
  labs(
    x = "Drinking water access (0 = No, 1 = Yes)",
    y = "Household asset index",
    title = "Household assets by drinking water access"
  ) +
  theme_minimal()

library(margins)

econ_model_data <- hh %>%
  left_join(hh_controls, by = "HHID") %>%
  mutate(
    clean_fuel = ifelse(FULPG == 1, 1, 0),
    electricity = ifelse(FU1 == 1, 1, 0),
    toilet = ifelse(SATOILET == 1, 1, 0),
    water = ifelse(WATER == 1, 1, 0)
  ) %>%
  filter(!is.na(mean_edu), !is.na(ASSETS))

econ_model <- glm(
  clean_fuel ~ ASSETS + electricity + toilet + water + hh_size + mean_edu,
  data = econ_model_data,
  family = binomial
)

summary(econ_model)
mfx <- margins(econ_model)
summary(mfx)
