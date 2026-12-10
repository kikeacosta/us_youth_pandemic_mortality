# Age-standardized CYP excess and C19 by region
#
# Excess deaths by region for CYP, ages 0-24, directly age-standardised to the US 0-24 population
#     (six age groups, US structure of 2020) from the state x age baselines
# COVID-19 deaths by region for CYP, ages 0-24, directly age-standardised
#
# Input : data_inter/baselines_regions_sex_age.rds (script 04)
#         data_inter/c19_deaths_by_state_and_age.rds (script 01)
# Output: data_inter/excess_regions_u25_standardised.rds (one row per region x year, US included)
#         data_inter/c19_regions_u25_standardised.rds

source("code/00_functions.R")

# region x age series, ages 0-1, 1-4, 5-9, ..., 20-24+ ====
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
cyp <-
  read_rds("data_inter/baselines_regions_sex_age.rds") %>%
  filter(year >= 2020) %>%
  mutate(age_grp = age_labs[as.character(age)]) %>%
  select(bea_region, year, age_grp, dts, bsn, lc, uc, pop = exposure)

c19 <-
  read_rds("data_inter/c19_deaths_by_state_and_age.rds") %>%
  inner_join(bea_lookup %>% select(state, bea_region), by = "state") %>%
  mutate(age_grp = ifelse(age >= 25, "25+", age_labs[as.character(age)])) %>%
  reframe(c19 = sum(dx), .by = c(bea_region, year, age_grp)) %>%
  left_join(cyp %>% select(bea_region, year, age_grp, pop))

# Standard population: US 2020, seven groups ====
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
us_pop <-
  read_rds("data_inter/pop_us_by_sex_age_2010_2023.rds") %>%
  filter(year == 2020) %>%
  reframe(pop = sum(pop), .by = age)          # both sexes

std_pop <-
  bind_rows(us_pop %>%
              filter(age <= 20) %>%
              transmute(age_grp = age_labs[as.character(age)], pop),
            us_pop %>%
              filter(age >= 25) %>%
              summarise(age_grp = "25+", pop = sum(pop)))

stopifnot(nrow(std_pop) == 7)

w_cyp <- std_pop %>% filter(age_grp != "25+") %>% transmute(age_grp, w = pop / sum(pop))

# directly standardised observed and expected rates -> p-score and its 95% CI
# (the CI of the baseline carried through the standardisation)
standardise <- function(d, w){
  d %>%
    inner_join(w, by = "age_grp") %>%
    group_by(bea_region, year) %>%
    summarise(pop_std    = sum(w * pop),
              obs_std    = sum(w * dts / pop),
              exp_std    = sum(w * bsn / pop),
              exp_std_lc = sum(w * lc / pop),
              exp_std_uc = sum(w * uc / pop),
              dts = sum(dts), bsn = sum(bsn),
              .groups = "drop") 
}

standardise_c19 <- function(d, w){
  d %>%
    inner_join(w, by = "age_grp") %>%
    group_by(bea_region, year) %>%
    summarise(pop_std    = sum(w * pop),
              c19_std    = sum(w * c19 / pop),
              .groups = "drop") 
}


p_cyp <- standardise(cyp, w_cyp)
p_c19 <- standardise_c19(c19, w_cyp)

write_rds(p_cyp, "data_inter/excess_regions_u25_standardised.rds")
write_rds(p_c19, "data_inter/c19_regions_u25_standardised.rds")



