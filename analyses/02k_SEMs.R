#------------------------------------------------#
# Author: Romain Monassier
# Objective: Structural Equation Models (SEMs)
#------------------------------------------------#

### Packages -----
library(here)
library(readr)
library(piecewiseSEM)
library(dplyr)
library(HH)
library(semEff)
library(gsl)
library(DiagrammeR)
library(ggplot2)
library(patchwork)
library(ggeffects)
library(lme4)
library(MuMIn)
library(performance)
library(VSURF)
library(glmmTMB)
library(nlme)
library(glmm.hp)
library(lubridate)
library(StepReg)
library(mclogit)
# Sys.unsetenv("GITHUB_PAT")
# Sys.unsetenv("GITHUB_TOKEN")
# devtools::install_github("XiyuanEM-DrSheng/thresholdanalysisV1.0.1", force=TRUE)
library(thresholdanalysis)
library(glmertree)
library(segmented)
library(mgcv) # GAMMs

# GSL
# install.packages(
#   "gsl",
#   repos = c(
#     "https://robinhankin.r-universe.dev",
#     "https://cloud.r-project.org"
#   )
# )

### Dataset ----
repro_groups = readr::read_delim(
  here::here("outputs", "data", "glt", "repro_groups.csv"),
  delim=",")


### 1. Which groups are more likely to show polygyny? ------

#### Data management ----
data = repro_groups %>% 
  # REMOVE ZERO REPRODUCTION
  dplyr::filter(n_repro_females > 0) %>% 
  # REMOVE DENSITY OUTLIERS
  # dplyr::filter(dens_floaters_M < 1.5) %>% 
  dplyr::select(-season_assumed)

data = data %>% 
  # Mutate supplementation as a categorical variable
  dplyr::mutate(supp_cat = dplyr::case_when(
    mean_days.year_supp < 5 ~ "<5",
    mean_days.year_supp >= 5 & mean_days.year_supp < 10 ~ "5-10",
    mean_days.year_supp >= 10 & mean_days.year_supp < 15 ~ "10-15",
    mean_days.year_supp >= 15 & mean_days.year_supp < 20 ~ "15-20",
    mean_days.year_supp >= 20 ~ ">20",
    TRUE ~ NA
  )) %>% 
  # Mutate floaters/pop
  dplyr::mutate(
    prop_floaters = n_floaters/n_adult_M_patch,
    prop_floaters_F = n_floaters/n_adult_M_patch,
    prop_floaters_M = n_floaters_M/n_adult_M_patch,
    n_floaters_M_perF = n_floaters_M/n_adult_F_patch
  ) %>% 
  # Mutate infants/female
  dplyr::mutate(
    n_inf_perF = n_infants/n_repro_females
  ) %>% 
  # Mutate n helpers (adults - reproductive females)
  dplyr::mutate(
    n_helpers = pmax(n_adults - n_repro_females, 0)
  )

#### Data exploration -----
str(data)

##### Sampling effort -----
### How many observations?
data %>% 
  dplyr::summarise(n=dplyr::n())

## How many MS observations ?
data %>% 
  dplyr::group_by(ms) %>% 
  dplyr::summarise(n=dplyr::n())

## How many observations per UMMP ?
data %>% 
  dplyr::group_by(UMMPs) %>% 
  dplyr::summarise(n=dplyr::n()) %>% 
  dplyr::arrange(n)

## How many polygamy events per group ?
# Reproductive events across groups
table(data$ms, data$Group)
# Proportions by MS
prop.table(table(data$ms, data$Group), margin=1)
# Proportions by groups
prop.table(table(data$ms, data$Group), margin=2)

# How many groups were monitored?
data %>% dplyr::summarise(n_obs = dplyr::n(),
                          n_obs_poly = sum(ms == "Polygamy", na.rm = TRUE),
                          n_groups = dplyr::n_distinct(Group),
                          n_groups_poly = dplyr::n_distinct(Group[ms == "Polygamy"]))

## How many MS events per year?
# Polygamy across years
table(data$ms, data$Season_start)
# Proportions by MS
prop.table(table(data$ms, data$Season_start), margin=1)
# Proportions by groups
prop.table(table(data$ms, data$Season_start), margin=2)

### How many events per UMMP?
# Polygamy across UMMPs
table(data$ms, data$UMMPs)
# Proportions by MS
prop.table(table(data$ms, data$UMMPs), margin=1)
# Proportions by UMMPs
prop.table(table(data$ms, data$UMMPs), margin=2)


### How long each group was monitored?
data %>% 
  dplyr::group_by(Group, UMMPs) %>% 
  dplyr::summarise(min_obs = min(Season_start),
                   max_obs = max(Season_start),
                   range = max_obs-min_obs) %>% 
  dplyr::arrange(UMMPs, range)

### How long each UMMP was monitored?
data %>% 
  dplyr::group_by(UMMPs) %>% 
  dplyr::summarise(min_obs = min(Season_start),
                   max_obs = max(Season_start),
                   range = max_obs-min_obs) %>% 
  dplyr::arrange(UMMPs, range)

### How many observations were done per group?
data %>% 
  dplyr::group_by(Group) %>% 
  dplyr::summarise(mean_eff = mean(effort_group),
                   sd_eff = sd(effort_group)) %>% 
  dplyr::arrange(mean_eff)

# PLOT and ANOVA
boxplot(data$effort_group ~ data$Group)
anova = aov(data$effort_group ~ data$Group)
summary(anova)

### Does sampling effort vary with MS?
data %>% 
  dplyr::group_by(ms) %>% 
  dplyr::summarise(mean_eff = mean(effort_group),
                   sd_eff = sd(effort_group)) %>% 
  dplyr::arrange(mean_eff)

# PLOT and ANOVA
boxplot(data$effort_group ~ data$ms)
anova = aov(data$effort_group ~ data$ms)
summary(anova)

### Does sampling effort vary with the UMMP ?
data %>% 
  dplyr::group_by(UMMPs) %>% 
  dplyr::summarise(mean_eff = mean(effort_group),
                   sd_eff = sd(effort_group)) %>% 
  dplyr::arrange(mean_eff)

# PLOT and ANOVA
boxplot(data$effort_group ~ data$UMMPs)
anova = aov(data$effort_group ~ data$UMMPs)
summary(anova)

# Proportions of polygyny considering only group-year observations with >2 adult females
data %>% 
  dplyr::group_by(UMMPs) %>% 
  dplyr::filter(n_females >= 2) %>% 
  dplyr::count(ms) %>% 
  # Proportions per patch
  dplyr::mutate(prop = n/sum(n))

# Is the excess of events in RV just effort?
# Table per fragment
data %>% dplyr::group_by(UMMPs) %>%
  dplyr::summarise(n_group_years = dplyr::n(),
                   n_years = dplyr::n_distinct(Season_start),
                   n_groups = dplyr::n_distinct(Group),
                   n_poly = sum(ms == "Polygamy"),
                   prop_poly = round(n_poly / n_group_years, 2),
                   n_groups_poly = dplyr::n_distinct(Group[ms == "Polygamy"]),
                   mean_dates_per_year = round(mean(effort_group, na.rm = TRUE), 1))

# Concentration within groups (is it a few RV groups?)
data %>% dplyr::group_by(UMMPs, Group) %>%
  dplyr::summarise(n = dplyr::n(), n_poly = sum(ms == "Polygamy"), prop = round(n_poly / n, 2), .groups = "drop") %>%
  dplyr::arrange(UMMPs, dplyr::desc(prop)) %>% print(n = Inf)

# Is RV different after accounting for age? (fragment as fixed effect)
data %>% 
  dplyr::mutate(RV = UMMPs == "Rio Vermelho") %>%
  glmmTMB(ms_binary ~ RV + age_mating_dom + (1 | Group), 
          data = ., family = binomial) %>% 
  summary()

### Does floater density vary with sampling effort (UMMP)?
plot(data$effort_ummp, data$dens_floaters)
mod_floaters = glmmTMB(n_floaters ~ effort_ummp + (1 | UMMPs), data=data, family=poisson)
summary(mod_floaters)


##### Monogamy vs polygamy ------
# Statistical summary across predictors
vars = c("age_mating_dom",
         "GS_total", "n_adults", 
         "n_immigrants", "n_immigrants_M", "n_immigrants_F", "n_emigrants", 
         "adult_turnover", "male_turnover",
         "sex_ratio", 
         "n_floaters", "n_floaters_M", "n_floaters_F",
         "n_glt_patch", "n_adult_F_patch", "n_adult_M_patch", "sex_ratio_patch",
         "n_groups_patch", 
         "lambda",
         "enn_m", "area_km2", "dPC", "shape",
         "prop_floaters", "prop_floaters_M", "prop_floaters_F",
         "n_floaters_M_perF"
         )

data %>%
  dplyr::select(ms, dplyr::all_of(vars)) %>%
  tidyr::pivot_longer(-ms, names_to = "variable", values_to = "value") %>%
  dplyr::filter(!is.na(value), ms %in% c("Monogamy", "Polygamy")) %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    n_mono = sum(ms == "Monogamy"), 
    n_poly = sum(ms == "Polygamy"),
    mean_mono = round(mean(value[ms == "Monogamy"]), 2),
    mean_poly = round(mean(value[ms == "Polygamy"]), 2),
    sd_mono = round(sd(value[ms == "Monogamy"]), 2),
    sd_poly = round(sd(value[ms == "Polygamy"]), 2),
    # Wilcoxon rank-sum test (NA if a group has too few values)
    p_wilcox = tryCatch(round(wilcox.test(value ~ ms, exact = FALSE)$p.value, 4),
                        error = function(e) NA_real_),
    .groups = "drop") %>%
  dplyr::arrange(match(variable, vars)) %>% 
  dplyr::arrange(p_wilcox) %>% 
  print(n=30)

##### Profile of the UMMPs ------
# Patch metrics vary by year: mean (and range) per UMMPs over the seasons of the dataset
data %>%
  dplyr::group_by(UMMPs) %>%
  dplyr::summarise(n_seasons = dplyr::n(),
                   n_groups = dplyr::n_distinct(Group),
                   dplyr::across(c(area_km2, enn_m, dPC),
                                 list(mean = ~ round(mean(.x, na.rm = TRUE), 3),
                                      min = ~ round(min(.x, na.rm = TRUE), 3),
                                      max = ~ round(max(.x, na.rm = TRUE), 3))),
                   .groups = "drop") %>%
  dplyr::arrange(dplyr::desc(area_km2_mean)) %>%
  print(n = Inf, width = Inf)

##### Correlations and VIF ----
### Pearson
str(data)
X = data %>% 
  dplyr::select(n_repro_females,
                age_mating_dom, 
                n_adults, n_immatures, n_males, n_females, sex_ratio,
                adult_turnover, 
                n_immigrants,
                n_emigrants,
                n_floaters,
                dens_floaters,
                area_km2, enn_m, dPC,
                n_glt_patch, n_groups_patch,
                dens_glt, dens_groups,
                sex_ratio_patch,
                lambda,
                n_infants_surv_1y,
                n_days_supp_food,
                effort_group,
                effort_ummp)
cor_mat = cor(X, use = "pairwise.complete.obs", method = "pearson")
cor_mat

# Identify strong correlations
high_corr = cor_mat %>%
  as.data.frame() %>%
  tibble::rownames_to_column("var1") %>%
  tidyr::pivot_longer(-var1,names_to = "var2",values_to = "r") %>%
  dplyr::filter(var1 < var2, 
                abs(r) > 0.5) %>%
  dplyr::arrange(desc(abs(r)))

high_corr

### VIF
X_vif = data %>% 
  dplyr::select(n_repro_females,
                age_mating_dom, 
                n_immigrants_M, 
                sex_ratio_patch,
                dens_floaters_M,
                n_floaters_M,
                enn_m) %>%
  as.data.frame()
vif.result = HH::vif(X_vif, y.name="n_repro_females")

# VIF(i) = 1/(1-Ri²) (where Ri² is the R² gotten from the regression of predictor i regarding other predictors)
# If Ri² is close to 1, it means that the variable i is well explained by the linear combination of other variables ; hence the variable i is redundant in the model 
# The more Ri² is close to 1, the more VIF increases (+Inf)
# Thus, the higher the VIF, the stronger the collinearity of i is with other variables (ie the information of i is already contained by others)
# Check VIF > 2.5
vif.result[vif.result > 2.5]

##### Plots through time -----
# Floaters and polygamy through time
subset = data %>% dplyr::mutate(mating_date = as.Date(mating_date))
dens_line = subset %>%
  dplyr::mutate(month = lubridate::floor_date(mating_date, "month")) %>%
  dplyr::group_by(UMMPs, month) %>%
  dplyr::summarise(dens = mean(dens_floaters_M, na.rm = TRUE), .groups = "drop") %>%
  dplyr::filter(!is.na(dens))

ggplot() +
  geom_smooth(data = dens_line, aes(month, dens),
              method = "gam", formula = y ~ s(x, k = 4),
              se = FALSE, colour = "steelblue4", linewidth = 0.8) +
  geom_point(data = dplyr::filter(data, !is.na(dens_floaters_M), !is.na(ms)),
             aes(mating_date, dens_floaters_M, colour = ms, size = ms, shape = ms), alpha = 0.85) +
  scale_colour_manual(values = c(Monogamy = "grey55", Polygamy = "darkorange2")) +
  scale_size_manual(values = c(Monogamy = 1.8, Polygamy = 3.2)) +
  scale_shape_manual(values = c(Monogamy = 16, Polygamy = 17)) +
  facet_wrap(~ UMMPs, ncol = 2, scales = "free_y") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(x = "Mating reference date", y = "Male floater density (ind/km²)",
       colour = NULL, size = NULL, shape = NULL,
       title = "Male floater density and polygamy events") +
  theme_classic() +
  theme(strip.background = element_rect(fill = "grey90", colour = NA),
        strip.text = element_text(face = "bold"), legend.position = "bottom")


# Age of dominant females and polygamy through time
age_line = subset %>%
  dplyr::mutate(month = lubridate::floor_date(mating_date, "month")) %>%
  dplyr::group_by(UMMPs, month) %>%
  dplyr::summarise(age = mean(age_mating_dom, na.rm = TRUE), .groups = "drop") %>%
  dplyr::filter(!is.na(age))

ggplot() +
  geom_smooth(data = age_line, aes(month, age),
              method = "gam", formula = y ~ s(x, k = 4),
              se = FALSE, colour = "steelblue4", linewidth = 0.8) +
  geom_point(data = dplyr::filter(data, !is.na(age_mating_dom), !is.na(ms)),
             aes(mating_date, age_mating_dom, colour = ms, size = ms, shape = ms), alpha = 0.85) +
  scale_colour_manual(values = c(Monogamy = "grey55", Polygamy = "darkorange2")) +
  scale_size_manual(values = c(Monogamy = 1.8, Polygamy = 3.2)) +
  scale_shape_manual(values = c(Monogamy = 16, Polygamy = 17)) +
  facet_wrap(~ UMMPs, ncol = 2, scales = "free_y") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(x = "Mating reference date", y = "Age of dominant females (months)",
       colour = NULL, size = NULL, shape = NULL,
       title = "Age of dominant females and polygamy events") +
  theme_classic() +
  theme(strip.background = element_rect(fill = "grey90", colour = NA),
        strip.text = element_text(face = "bold"), legend.position = "bottom")

##### Status of females -----
# Status of dominant females
data %>% 
  dplyr::distinct(id_dom_GLT, dom_fem_status) %>% 
  dplyr::count(dom_fem_status)
# Status of new breeders
data %>% 
  dplyr::distinct(new_breeder_ids, new_breeder_status) %>% 
  dplyr::count(new_breeder_status)

##### Age of dominant females ----
# Boxplot
boxplot(data$age_mating_dom ~ data$ms)
boxplot(log(data$age_mating_dom) ~ data$ms)

# Observations according to an age threshold
age_thr = 61.7
age_d = data %>%
  dplyr::filter(!is.na(age_mating_dom)) %>%
  dplyr::mutate(age_class = dplyr::if_else(age_mating_dom < age_thr, "< 62 months", ">= 62 months")) %>% 
  dplyr::select(Group, Season, UMMPs, age_mating_dom, age_class, ms)

# Observations and groups per class
# Occurrences
table(age_d$ms, age_d$age_class)
# Proportions in rows
prop.table(table(age_d$ms, age_d$age_class), margin=1)
# Proportions in columns
prop.table(table(age_d$ms, age_d$age_class), margin=2)
age_d %>% dplyr::group_by(age_class) %>%
  dplyr::summarise(n_obs = dplyr::n(), n_groups = dplyr::n_distinct(Group),
                   n_poly = sum(ms == "Polygamy"), prop_poly = round(n_poly / n_obs, 2),
                   n_groups_poly = dplyr::n_distinct(Group[ms == "Polygamy"]))

# Observations, groups, events in each class
# If polygyny appears only after the dominant female passes 62, that is strong evidence
age_d %>% dplyr::group_by(Group) %>% dplyr::filter(dplyr::n_distinct(age_class) == 2) %>%
  dplyr::group_by(Group, age_class) %>% 
  dplyr::summarise(n = dplyr::n(), n_poly = sum(ms == "Polygamy"), .groups = "drop") %>% 
  print(n=30)

# Does the effect of age holds when adding the year ?
d2 = data %>%
  dplyr::filter(!is.na(age_mating_dom), !is.na(n_females), !is.na(GS_total)) %>%
  dplyr::mutate(Group = factor(Group),
                # Computation of a continuous time variable 
                year_c = Season_start - mean(Season_start),
                age_62P = age_mating_dom >= 62) %>% 
  dplyr::select(Group, UMMPs, ms, ms_binary, 
                n_females, n_helpers, GS_total,
                Season_start, year_c, 
                age_mating_dom, age_62P)
cor(d2$age_mating_dom, d2$year_c)  # how correlated are age and year?

# Null model
null = glm(ms_binary ~ 1, data = d2, family = binomial)
# Linear models
age_glm_0 = glm(ms_binary ~ age_mating_dom, data = d2, family = binomial)
age_glm_1 = glm(ms_binary ~ age_mating_dom + year_c, data = d2, family = binomial)
age_glm_2 = glm(ms_binary ~ age_mating_dom + year_c + n_helpers, data = d2, family = binomial)
age_glm_3 = glm(ms_binary ~ age_mating_dom + year_c + n_females, data = d2, family = binomial)
age_glm_4 = glm(ms_binary ~ age_mating_dom + year_c + GS_total, data = d2, family = binomial)
# Linear model with categorical age
ageF_glm = glm(ms_binary ~ age_62P + year_c + n_helpers, data = d2, family = binomial)
# Linear GLMM
age_glmm = glmmTMB(ms_binary ~ age_mating_dom + year_c + n_helpers + (1 | Group), data = d2, family = binomial, REML=TRUE)
# GAMM
age_gam_0 = mgcv::gam(ms_binary ~ s(age_mating_dom), data = d2, family = binomial, method = "REML")
age_gam_1 = mgcv::gam(ms_binary ~ s(age_mating_dom) + n_helpers, data = d2, family = binomial, method = "REML")
age_gamm = mgcv::gam(ms_binary ~ s(age_mating_dom) + n_helpers + s(Group, bs = "re"), data = d2, family = binomial, method = "REML")
# Segmented regression
fit_seg = segmented(age_glm_0, seg.Z = ~age_mating_dom, psi = 10)
MuMIn::AICc(null, age_glm_0, age_glm_1, age_glm_2, age_glm_3, age_glm_4,
            ageF_glm, age_glmm, age_gam_0, age_gam_1, age_gamm, fit_seg) %>% 
  dplyr::arrange(AICc)

# GAM
# smooth terms summary table
summary(age_gam_0)$s.table
# edf (Effective Degrees of Freedom): Measures the complexity of the smooth term
# edf ≈ 1 indicates a roughly linear relationship
# higher values indicate more non-linearity
plot(age_gam_0, select = 1, shade = TRUE)

# Breakpoint
davies.test(age_glm_0, seg.Z = ~age_mating_dom)

# Differences across models
anova(age_glm_0, age_glm_1)
anova(age_glm_0, age_glm_2)
anova(age_glm_0, age_glmm)
anova(age_glm_0, age_gam_0)
anova(age_glm_0, age_gamm)
anova(age_glm_0, fit_seg)

# Summary
summary(fit_seg)
summary(age_gam_0)
summary(age_glm_4)
# The effect of age holds when including the year and the number of helpers

##### Adult females in groups with ONE reproductive female ----
data %>% 
  dplyr::mutate(n_FEM_in_grp = dplyr::case_when(
    n_females > 1 ~ ">=2",
    TRUE ~ "1"
  )) %>% 
  dplyr::count(ms, n_FEM_in_grp)

# n_females = adult females identified on the composition date
one_f = data %>% dplyr::filter(n_repro_females == 1)
one_f %>% dplyr::count(n_females) %>% dplyr::mutate(prop = round(n / sum(n), 2))

# Comparison with polygamous groups
data %>% dplyr::filter(!is.na(n_females)) %>% dplyr::group_by(ms) %>%
  dplyr::summarise(n = dplyr::n(), median_females = median(n_females),
                   prop_more_than_2 = round(mean(n_females > 2), 2))

ggplot(dplyr::filter(data, !is.na(n_females)), aes(n_females, fill = ms)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c(Monogamy = "grey55", Polygamy = "darkorange2")) +
  labs(x = "Adult females in the group", y = "Observations", fill = NULL) + theme_classic()

##### Food supplementation ----
# Across UMMPs
data %>% dplyr::group_by(UMMPs) %>%
  dplyr::summarise(n = sum(!is.na(mean_days.year_supp)),
                   mean = round(mean(mean_days.year_supp, na.rm = TRUE), 1),
                   sd = round(sd(mean_days.year_supp, na.rm = TRUE), 1),
                   min = min(mean_days.year_supp, na.rm = TRUE),
                   max = max(mean_days.year_supp, na.rm = TRUE))

ggplot(dplyr::filter(data, !is.na(mean_days.year_supp)),
       aes(Season_start, mean_days.year_supp, group = Group, colour = Group)) +
  geom_line(alpha = 0.6) +
  geom_point(aes(shape = ms, size = ms)) +
  scale_shape_manual(values = c(Monogamy = 16, Polygamy = 17)) +
  scale_size_manual(values = c(Monogamy = 1.6, Polygamy = 3)) +
  facet_wrap(~ UMMPs, ncol = 2) +
  labs(x = "Season start", y = "Mean days of supplementation per year", shape = NULL, size = NULL) +
  theme_classic() + theme(strip.background = element_rect(fill = "grey90", colour = NA))

# Across mating systems
supp_d = data %>% 
  dplyr::select(ms, ms_binary,
                age_mating_dom,
                n_adults,
                area_km2,
                mean_days.month_supp, mean_days.year_supp, 
                Season_start) %>% 
  na.omit()
table(supp_d$ms)
tapply(supp_d$mean_days.year_supp, supp_d$ms, mean)

# Is the MS varying with supplementation?
mod_supp_0 = glmmTMB(ms_binary ~ 1 + (1 | Season_start), data = supp_d, family = binomial, REML=TRUE)
mod_supp_1 = glmmTMB(ms_binary ~ mean_days.year_supp + (1 | Season_start), data = supp_d, family = binomial, REML=TRUE)
mod_supp_2 = glmmTMB(ms_binary ~ mean_days.year_supp + age_mating_dom + (1 | Season_start), data = supp_d, family = binomial, REML=TRUE)
mod_supp_3 = glmmTMB(ms_binary ~ mean_days.year_supp + age_mating_dom + n_adults + (1 | Season_start), data = supp_d, family = binomial, REML=TRUE)
mod_supp_4 = glmmTMB(ms_binary ~ mean_days.year_supp + area_km2 + (1 | Season_start), data = supp_d, family = binomial, REML=TRUE)

# AIC comparison
MuMIn::AICc(mod_supp_0, mod_supp_1, mod_supp_2, mod_supp_3, mod_supp_4) %>% 
  dplyr::arrange(AICc)
summary(mod_supp_1)
boxplot(supp_d$mean_days.year_supp ~ supp_d$ms)

##### Density of floaters -----
# Correlation between densities and area
plot(data$dens_floaters_M, data$area_km2)

# Does coupling matter? Count-area vs density-area correlation
cor(data$n_floaters_M, data$area_km2, use = "complete.obs")
cor(data$dens_floaters_M, data$area_km2, use = "complete.obs")

# Density of floaters and UMMPs
boxplot(data$dens_floaters_M ~ data$UMMPs)
anova = aov(data$dens_floaters_M ~ data$UMMPs)
summary(anova)

# According to sampling effort
ggplot(data, aes(effort_ummp, n_floaters_M)) + 
  geom_jitter(width = 0.3, height = 0.1, alpha = 0.6) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE) +
  labs(x = "UMMP sampling effort (dates per year)", y = "Male floaters") + 
  theme_classic()
# If zeros happen at low sampling effort, they may be false zeros


##### Reproductive output ----- 

### At the group level
hist(data$n_infants)
hist(data$n_inf_perF)
hist(data$litter_surv_1y)

inf_d = data %>% 
  dplyr::select(Group, 
                Season_start,
                n_infants,
                n_infants_surv_1y,
                n_inf_perF,
                litter_surv_1y,
                ms,
                ms_binary) %>% 
  dplyr::mutate(litter_surv_1y = n_infants_surv_1y / n_infants) %>% 
  dplyr::mutate(n_infants_per_F_cat = dplyr::case_when(
    n_inf_perF == 1 ~ "1",
    n_inf_perF > 1 & n_inf_perF <= 2 ~ "1-2",
    n_inf_perF > 2 ~ ">2",
    TRUE ~ NA)) %>% 
  dplyr::mutate(litter_surv_cat = dplyr::case_when(
    litter_surv_1y == 1 ~ "ALL",
    litter_surv_1y > 0.5 & litter_surv_1y < 1 ~ "50-99%",
    litter_surv_1y <= 0.5 ~ "<50%",
    TRUE ~ NA))
table(inf_d$n_infants_per_F_cat, inf_d$ms)
table(inf_d$litter_surv_cat, inf_d$ms)
# Proportions (in rows)
prop.table(table(inf_d$litter_surv_cat, inf_d$ms), margin=1)
# Proportions (in columns)
prop.table(table(inf_d$litter_surv_cat, inf_d$ms), margin=2)

## Number of infants 
# Models
boxplot(inf_d$n_infants ~ inf_d$ms)
mod_repro_0 = glmmTMB(n_infants ~ 1 + (1 | Group), data=inf_d, family=poisson, REML=TRUE)
mod_repro_1 = glmmTMB(n_infants ~ ms_binary + (1 | Group), data=inf_d, family=poisson, REML=TRUE)
MuMIn::AICc(mod_repro_0, mod_repro_1) %>% dplyr::arrange(AICc)
summary(mod_repro_1)

## Number of infants per female
# Models
glmm.hp::detect_glm_family(inf_d$n_inf_perF)
boxplot(inf_d$n_inf_perF ~ inf_d$ms)
mod_repro_0 = glmmTMB(n_inf_perF ~ 1 + (1 | Group), data=inf_d, family=gaussian, REML=TRUE)
mod_repro_1 = glmmTMB(n_inf_perF ~ ms_binary + (1 | Group), data=inf_d, family=gaussian, REML=TRUE)
MuMIn::AICc(mod_repro_0, mod_repro_1) %>% dplyr::arrange(AICc)
summary(mod_repro_1)

## Infant survival
# Models
boxplot(inf_d$litter_surv_1y ~ inf_d$ms)
tapply(inf_d$litter_surv_1y, inf_d$ms, mean)

# Creation of the combined variable
inf_d = inf_d %>% 
  dplyr::mutate(n_infants_dead_1y = n_infants-n_infants_surv_1y)
inf_d$y = cbind(inf_d$n_infants_surv_1y, inf_d$n_infants_dead_1y)

# GLMMs
mod_repro_0 = glmmTMB(y ~ 1 + (1 | Group), data=inf_d, family=binomial, REML=TRUE)
mod_repro_1 = glmmTMB(y ~ ms_binary + (1 | Group), data=inf_d, family=binomial, REML=TRUE)
MuMIn::AICc(mod_repro_0, mod_repro_1) %>% dplyr::arrange(AICc)
summary(mod_repro_1)
performance::icc(mod_repro_1)

### At the female level
# Dominant vs subordinate females
fem = readr::read_csv(here::here("outputs", "data", "glt", "repro_females.csv")) %>%
  dplyr::inner_join(dplyr::select(data, Group, Season, ms), by = c("Group", "Season")) %>%
  dplyr::filter(ms == "Polygamy", Status %in% c("ALF", "SUB"), !is.na(n_infants_surv_1y), n_infants > 0)

# Number of dom. and subordinate females
dplyr::count(fem, Status)

# Litter survival by female status
boxplot(fem$n_infants_surv_1y ~ fem$Status)
mod_inf_surv = glmmTMB(cbind(n_infants_surv_1y, n_infants - n_infants_surv_1y) ~ Status + (1 | Group) + (1 | GLT), data = fem, family = binomial)
summary(mod_inf_surv)

##### Outliers: Cleveland dotplot + boxplot ----
# Following Zuur et al. (2010)
vars_x = c("dens_floaters_M", "n_floaters_M", "age_mating_dom")
cols_ms = c(Monogamy = "grey55", Polygamy = "darkorange2")
long = data %>% dplyr::mutate(order = dplyr::row_number()) %>%
  dplyr::select(order, ms, dplyr::all_of(vars_x)) %>%
  tidyr::pivot_longer(dplyr::all_of(vars_x), names_to = "variable", values_to = "value") %>%
  dplyr::filter(!is.na(value))

# CLEVELAND PLOT: identify outliers
ggplot(long, aes(value, order, colour = ms)) +
  geom_point(size = 1.6, alpha = 0.7) + scale_colour_manual(values = cols_ms) +
  facet_wrap(~ variable, scales = "free_x") +
  labs(x = "Value of the variable", y = "Order of the data", colour = NULL) + theme_classic()

# BOXPLOT: identify outliers
ggplot(long, aes(x = "", y = value)) +
  geom_boxplot(outlier.colour = "red3", width = 0.5) +
  facet_wrap(~ variable, scales = "free_y") + labs(x = NULL, y = "Value") + theme_classic()

# Which rows are the largest densities?
data %>% dplyr::arrange(dplyr::desc(dens_floaters_M)) %>%
  dplyr::select(Group, UMMPs, Season, dens_floaters_M, n_floaters_M, area_km2, ms) %>% head(8)

##### Zeros ----
data %>%
  tidyr::pivot_longer(c(n_floaters_M), names_to = "variable", values_to = "value") %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(n = sum(!is.na(value)), n_zero = sum(value == 0, na.rm = TRUE),
                   pct_zero = round(100 * n_zero / n, 1))

# Where are the zeros?
data %>% dplyr::group_by(UMMPs) %>%
  dplyr::summarise(n = sum(!is.na(n_floaters_M)), 
                   n_zero = sum(n_floaters_M == 0, na.rm = TRUE),
                   pct_zero = round(100 * n_zero / n, 1),
                   mean_effort = round(mean(effort_ummp, na.rm = TRUE), 1))
data %>% dplyr::group_by(ms) %>%
  dplyr::summarise(pct_zero = round(100 * mean(n_floaters_M == 0, 
                                               na.rm = TRUE), 1))

# Frequency of values and zeros
ggplot(data, aes(n_floaters_M)) + 
  geom_bar() + 
  labs(x = "Male floaters (count)", y = "Frequency") + theme_classic()
ggplot(data, aes(dens_floaters_M)) + 
  geom_histogram(bins = 30) +
  labs(x = "Male floater density (ind/km²)", y = "Frequency") + theme_classic()


##### Relationships between POLYGAMY and the explanatory variables ----
vars_rel = c("age_mating_dom", 
             "dens_floaters_M", 
             "n_floaters_M", 
             "enn_m", 
             "sex_ratio_patch", 
             "n_immigrants",
             "n_immigrants_M")
data %>% dplyr::select(ms_binary, dplyr::all_of(vars_rel)) %>%
  tidyr::pivot_longer(-ms_binary, names_to = "variable", values_to = "value") %>%
  dplyr::filter(!is.na(value), !is.na(ms_binary)) %>%
  ggplot(aes(value, ms_binary)) +
  geom_jitter(height = 0.04, width = 0, alpha = 0.5) +
  # linear logistic
  geom_smooth(method = "glm", method.args = list(family = binomial),
              colour = "darkorange2", fill = "darkorange2", alpha = 0.15) + 
  # flexible (GAM)
  geom_smooth(method = "gam", formula = y ~ s(x, k = 4), method.args = list(family = binomial),
              colour = "steelblue4", se = FALSE, linetype = "dashed") +  
  facet_wrap(~ variable, scales = "free_x") +
  labs(x = NULL, y = "P(polygamy)") + theme_classic()

##### Interactions ----
# Age of dominant females and number of females in the group
int = data %>% dplyr::filter(!is.na(age_mating_dom), !is.na(n_females)) %>%
  dplyr::mutate(
    n_females_class = factor(dplyr::case_when(
      n_females <= 2 ~ "<2",
      n_females > 2 ~ ">2",
      TRUE ~ NA), 
      levels = c("<2", ">2")))

int %>% dplyr::count(n_females_class, ms)

# PLOT
ggplot(int, aes(age_mating_dom, ms_binary)) +
  geom_jitter(height = 0.04, width = 0.5, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = binomial), colour = "darkorange2") +
  facet_wrap(~ n_females_class) + 
  labs(y = "P(polygamy)") + theme_classic()

# Formal check
m_add = glm(ms_binary ~ age_mating_dom + n_females, data = int, family = binomial)
m_int = glm(ms_binary ~ age_mating_dom * n_females, data = int, family = binomial)
anova(m_add, m_int, test = "LRT")
AIC(m_add, m_int)

##### Zero inflation -----
zi = data %>% 
  dplyr::select(n_floaters_M, enn_m, Season_start) %>% 
  dplyr::mutate(enn_scale = as.numeric(scale(enn_m)))
# Is zero-inflation needed?
f_poisson = glmmTMB(n_floaters_M ~ enn_scale + (1 | Season_start),
                    ziformula = ~ 0, data = zi, family = poisson)
f_nb = glmmTMB(n_floaters_M ~ enn_scale + (1 | Season_start),
               ziformula = ~ 0, data = zi, family = nbinom2,
               control = glmmTMBControl(optimizer = optim, optArgs = list(method="BFGS")))
f_zinb = update(f_nb, ziformula = ~ 1)
MuMIn::AICc(f_poisson, f_nb, f_zinb)

# Check for zero-inflation
performance::check_zeroinflation(f_poisson)

#### SEMs ----
# Documentation:
# Lefcheck (2021) https://jslefche.github.io/sem_book/index.html
# Lefcheck, piecewiseSEM: Piecewise structural equation modelling in r for ecology, evolution, and systematics. Methods in Ecology and Evolution 7, 573–579 (2016).

##### N Floaters ----
# Data
subset = data %>% 
  dplyr::select(c(
    ms_binary,
    n_floaters,
    enn_m
  )) %>% 
  dplyr::mutate(enn_log = log(enn_m+1),
                enn_scale = as.numeric(scale(enn_m)))

# Distributions
hist(subset$enn_m)
hist(subset$enn_log)
hist(subset$enn_scale)
hist(subset$n_floaters)
glmm.hp::detect_glm_family(subset$n_floaters)
glmm.hp::detect_glm_family(subset$ms_binary)

# Correlations
cor_mat = cor(subset, use = "pairwise.complete.obs", method = "pearson")
cor_mat %>%
  as.data.frame() %>%
  tibble::rownames_to_column("var1") %>%
  tidyr::pivot_longer(-var1,names_to = "var2",values_to = "r") %>%
  dplyr::filter(var1 < var2) %>%
  dplyr::arrange(desc(abs(r)))

##### Path diagram
# Path diagram tested here:
# Patch isolation (X1) -> N Floaters (Y1) -> mating system (Y2)

##### SEM
# Classical SEMs are based on variance-covariance matrices with max. likelihood estimation (searches parameters to minimize differences)
# Local estimation (piecewise SEM): we fit a linear model for each response and then string together the inferences
# Hence: a separate variance-covariance matrix for each response
mod1 = psem(
  glm(n_floaters ~ enn_scale, data = subset, family = poisson),
  glm(ms_binary ~ n_floaters, data = subset, family = binomial),
  data = subset
  )

##### Basis set
# the basis set is the min nb of independence claims derived from a path diagram 
# i.e., paths NOT TESTED
# e.g., x1 -> y1 -> y2 gives 1 independence claim (with variable between () being the conditioning variables)
# x1|y2 (y1)
basisSet(mod1)
# Here we have:
# ENN | MS (floaters)

##### Test of directed separation
# Evaluation of conditional independence claims to be used in determining the goodness-of-fit for piecewise SEMs
# The test of directed separation tests whether path coefficients are different from 0 and we are justified to exclude them
# We expect P>0.05, i.e., we were justified in excluding their relationships
dSep(mod1)

# p-values of the test of directed separation can be summed with Fisher's C
# If P>0.05: GOOD
fisherC(mod1)

##### Log-likelihood X
# The larger function of max. likelihood, the larger the discrepancy between the model with ALL paths and observed model = poor fit
# It should be 0
# Chisq test: if P>0.05 = GOOD FIT
# assumption of the test = covariance between two variables is 0, i.e., they are unrelated
# IF they are: deviations, and the function of max. likelihood increases
# WARNING: the magnitude of P does not reflect increasing fit
LLchisq(mod1)

##### AIC
AIC_psem(mod1)

##### Summary
summary(mod1)

##### Model coefficients
# USE "Estimate" to know how big is the effect in real units
# USE Std.Estimate from coefs() to know which path is stronger
# USE semEff to know indirect and total effect of X on MS, with CIs

# Unstandardized effects
coefs(mod1, standardize = "none") # Std. Effects are removed

## Standardization
# Several methods for standardization (scale, range, 2 methods for binomial: latent linear, OE)
# The standardization options only change Std.Estimate

# Scale-standardized coefficients ("Std.Estimate")
coefs(mod1, standardize = "scale")
# Range-standardized coefficients
# response change as a fraction of its range when x spans its observed range. Not comparable with scale-standardized values.
coefs(mod1, standardize = "range")

# For binomial response models
# Two approaches to compute model STANDARDIZED coefficients: latent theoretic and observation-empirical
coefs(mod1, standardize.type = "latent.linear")
coefs(mod1, standardize.type = "Menard.OE")

# Binomial path (n_floaters -> ms_binary), logit scale:
# Estimate = change in log-odds of polygamy per +1 floater.
# b = 0.2352 -> OR = exp(0.2352) = 1.27 -> each extra floater multiplies the odds of polygamy by 1.27 (+26.5%). 
# OR > 1: shift toward polygamy; OR < 1: toward monogamy.
# Odds are not probabilities: the change in P(polygamy) depends on the baseline

# Poisson path (enn_m -> n_floaters), log scale:
# exp(Estimate) = rate ratio = multiplicative change in expected floaters per +1 m.
# b = 0.0015 -> RR = 1.0015 per metre; per 100 m: exp(0.15) = 1.16 (+16%)

# Odds ratios with 95% CI (profile CIs)
broom::tidy(mod1[[2]], exponentiate = TRUE, conf.int = TRUE) # Select the model to plot
# Predicted probability of polygamy along floaters
plot(ggeffects::ggpredict(mod1[[2]], terms = "n_floaters [all]"))

###### semEff
# semEff takes the standardized direct effects and bootstraps them. It then combines them into indirect effects (the product along the path) and total effects (direct plus indirect)
# R = 100 is for testing only; use >= 1000 for the final CIs.
# semEff works on STANDARDIZED direct effects with its OWN standardization:
# its values (0.051) are NOT comparable with piecewiseSEM's Std.Estimate (0.45).
# - DIRECT:  standardized direct effect
# - INDIRECT: product of direct effects along the path
# - TOTAL: direct + indirect
# - Bias: bootstrap bias (near 0 = good). '*' = CI excludes 0.
# - MEDIATORS: sum of the indirect effects going through that mediator.
# Units: SD of the response per SD of the predictor, NOT log-odds and NOT OR.
# Mixed log/logit links make the indirect effect approximate: read direction and
# relative importance, not an exact magnitude.

# To calculate effects, we first bootstrap and save the standardised direct effects:
system.time(
  mod.boot <- semEff::bootEff(mod1, R = 100, seed = 13, parallel = "no")
)

# Using the bootstrapped estimates we can now calculate direct, indirect, and total effects:
(mod1.sem.eff <- semEff::semEff(mod.boot))

# effects for the final response variable
summary(mod1.sem.eff, response = "ms.binary")
# The effect of the number of floaters is 0.05 [CIs: 0.029;0.090]
# mediator effects listed here are the sum of all the indirect paths from all predictors which involve each mediator, and can be useful as a rough indicator of the overall importance and net direction of effect of each

# To focus only on an exogenous variable, let’s recalculate:
summary(
  semEff::semEff(mod.boot, predictor = "n.floaters"),
  response = "ms.binary"
)
# All effects presented here are standardised unique effects (i.e. adjusted for multicollinearity, a.k.a. semipartial correlations), which is the only way to fully partition effects in the system. 
# These will usually be a bit smaller than the unadjusted standardised coefficients, since most variables are correlated to some degree
# If there are large differences between the two, consideration should be given to the impact (and relevance) of multicollinearity in the system.

##### Plot

# Simple plot
plot(mod1, show="std", digits=3) # Standardized coeffs
plot(mod1, show="unstd") # Unstandardized coeffs
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod1),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)

# Advanced plot
ct = coefs(mod1, standardize.type = "latent.linear")
r2 = rsquared(mod1)

p_txt = function(p) ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p))
stars = function(p) as.character(cut(p, c(-Inf, .001, .01, .05, Inf),
                                     labels = c("***", "**", "*", "ns")))

# Pretty node names
lab = c(enn_scale = "Patch isolation\n(ENN)",
        n_floaters = "N floaters",
        ms_binary = "Polygamy\n(vs monogamy)")

# Nodes (R² shown on responses)
nodes = data.frame(id = 1:3, name = names(lab), stringsAsFactors = FALSE)
nodes$label = lab[nodes$name]
for (i in seq_len(nrow(r2))) {
  nodes$label[nodes$name == r2$Response[i]] =
    paste0(lab[r2$Response[i]], "\nR² = ", sprintf("%.2f", r2$R.squared[i]))
}

ndf = create_node_df(n = 3, label = nodes$label, shape = "box", style = "filled",
                     fillcolor = "grey92", color = "black", fontsize = 12,
                     width = 1.6, height = 0.8)

# Edges: width ~ |std estimate|, colour = sign, dashed if n.s.
edf = create_edge_df(
  from = nodes$id[match(ct$Predictor, nodes$name)],
  to   = nodes$id[match(ct$Response,  nodes$name)],
  label = sprintf("β std = %.2f %s\nb = %.2f ± %.2f\n%s",
                  ct$Std.Estimate, 
                  stars(ct$P.Value),
                  ct$Estimate, 
                  ct$Std.Error, 
                  p_txt(ct$P.Value)),
  penwidth = 1 + 6 * abs(ct$Std.Estimate),
  color = ifelse(ct$Estimate > 0, "#2a9d8f", "#c1121f"),
  style = ifelse(ct$P.Value < 0.05, "solid", "dashed"),
  fontsize = 10
)

create_graph(nodes_df = ndf, edges_df = edf) %>%
  add_global_graph_attrs("rankdir", "LR", "graph") %>%
  render_graph()


##### Density Floaters ----
# Data
subset = data %>%
  dplyr::select(ms_binary,
                n_floaters,
                n_floaters_M,
                n_floaters_F,
                dens_floaters,
                dens_floaters_M,
                dens_floaters_F,
                n_floaters_M_perF,
                enn_m) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(enn_scale = as.numeric(scale(enn_m)))

# Response variable
glmm.hp::detect_glm_family(subset$n_floaters_M)
glmm.hp::detect_glm_family(subset$dens_floaters)
glmm.hp::detect_glm_family(subset$dens_floaters_M)
glmm.hp::detect_glm_family(subset$n_floaters_M_perF)


##### Test nb. of floaters VS density
cands = c("n_floaters", "n_floaters_M", "n_floaters_F",
          "dens_floaters", "dens_floaters_M", "dens_floaters_F",
          "n_floaters_M_perF")

d = subset %>%
  dplyr::select(ms_binary, dplyr::all_of(cands)) %>%
  na.omit()
nrow(d); table(d$ms_binary) # number of polygamy events limits what we can fit

# z-scored copies so that effect sizes are comparable across candidates
d[paste0(cands, "_z")] = lapply(d[cands], function(x) as.numeric(scale(x)))

fit_one = function(v) glmmTMB(
  as.formula(paste("ms_binary ~", v)),
  data = d, family = binomial)

fits = setNames(lapply(cands, fit_one), cands)
fits_z = setNames(lapply(paste0(cands, "_z"), fit_one), cands)

# AICc, delta and Akaike weights
MuMIn::model.sel(fits, rank = "AICc")

# Spearman correlations
round(cor(d[cands], method = "spearman"), 2)
GGally::ggpairs(d[cands], progress = FALSE)

# Histograms
op = par(mfrow = c(3, 3)); for (v in cands) hist(d[[v]], main = v, xlab = ""); par(op)

##### SEM
mod2 = psem(
  glm(dens_floaters_M ~ enn_scale, data = subset, family = gaussian),
  glm(ms_binary ~ dens_floaters_M, data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod2)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod2),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### Spatial & temporal structure ----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M, 
                enn_m, 
                Group, 
                UMMPs, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::distinct(Group, Season_start,
                  .keep_all = TRUE) %>% # REMOVE DUPLICATES (for the autocorrelative structure)
  dplyr::mutate(Group = factor(Group),
                UMMPs = factor(UMMPs),
                enn_scale = as.numeric(scale(enn_m)),
                enn_log = log(enn_m+1),
                Season_start = factor(Season_start))

##### Relevance of random effects
# Observations are not independent: they are grouped by groups, patches, and years
# Groups in the same UMMP in the same year share the same ENN, so the rows are pseudoreplicated
# NB: With 4 UMMPs, a (1 | UMMPs) term is a poor fix (the variance of 4 levels is poorly estimated, and a singular fit is likely)
# If each Group sits in one UMMP, (1 | Group) already captures most of the UMMP effect

### Test for random effects
y = "dens_floaters_M" 
g0 = gls(as.formula(paste(y, "~ enn_scale")), data = subset, method = "REML")
g1 = lme(as.formula(paste(y, "~ enn_scale")), random = ~ 1 | Group,
         data = subset, method = "REML")
g2 = lme(as.formula(paste(y, "~ enn_scale")), random = ~ 1 | UMMPs,
         data = subset, method = "REML")
# Autoregressive model (temporal structure)
g3 = lme(as.formula(paste(y, "~ enn_scale")), random = ~ 1 | Group,
         correlation = corCAR1(form = ~ Season_start | Group),
         data = subset, method = "REML")
g4 = lme(as.formula(paste(y, "~ enn_scale")), random = ~ 1 | Season_start,
         data = subset, method = "REML")
g5 = lme4::lmer(as.formula(paste(y, "~ enn_scale + (1 | Group) + (1 | Season_start)")),
                 data = subset, REML = TRUE)

# check the AICs
# If g0 is within 2 AICc of the others, the random effects bring nothing for this response
MuMIn::AICc(g0, g1, g2, g3, g4, g5) %>% dplyr::arrange(AICc)
summary(g3)$modelStruct$corStruct  # estimated temporal correlation (Phi)

anova(g0,g4) # investigate the relevance of the random effect
# null hypothesis here is that the ratio of the two likelihood models is not different from 1

# one or more random-effect variances were estimated at (or very near) zero, on the boundary of the possible values
VarCorr(g5) # check variance: Group variance is near 0 once season is included
VarCorr(g4) # check variance: Year variance is 0.03 and residual variance is 0.12
performance::icc(g4) # year variance explains ~18% of the unexplained variance of floater density that is shared by all groups in a given year

# Overdispersion
glmm.hp::detect_glm_family(subset$dens_floaters_M)
g4 = glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family=gaussian)
performance::check_overdispersion(g4)

# Residuals
DHARMa::simulateResiduals(g4) %>%  plot()

### Test for random effects on MS
subset$year_ou = glmmTMB::numFactor(subset$Season_start)   # for the continuous-time term
b0 = glmmTMB(ms_binary ~ dens_floaters_M, data = subset, family = binomial, REML = TRUE)
b1 = update(b0, . ~ . + (1 | Group), REML = TRUE)
b2 = update(b0, . ~ . + (1 | UMMPs), REML = TRUE)
# Temporal correlation within group
b3 = glmmTMB(ms_binary ~ dens_floaters_M + (1 | Group) + ou(0 + year_ou | Group),
             data = subset, family = binomial, REML = TRUE)
b4 = update(b0, . ~ . + (1 | Season_start), REML = TRUE)
b5 = update(b0, . ~ . + (1 | Group) + (1 | Season_start), REML = TRUE)

mods_b = list(none = b0, 
              Group = b1, 
              UMMPs = b2, 
              Group_Time = b3,
              Year = b4, 
              Group_Year = b5)

# AICc, delta and weights
MuMIn::model.sel(mods_b, rank = "AICc")

# Likelihood-ratio tests for the random effects (conservative on the boundary)
anova(b0, b1)

# Fixed-effect stability across structures
sapply(mods_b, function(m) round(fixef(m)$cond["dens_floaters_M"], 3))
# Slopes are consistent

# Residuals
DHARMa::simulateResiduals(b0) %>%  plot()
DHARMa::simulateResiduals(b1) %>%  plot()

# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M, 
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                Season_start = factor(Season_start))

##### SEM
mod3 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod3)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod3),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### dPC -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M, 
                dPC, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                Season_start = factor(Season_start))

##### SEM
mod4 = psem(
  glmmTMB(dens_floaters_M ~ dPC + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod4)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod4),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)

##### Outliers -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M, 
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::filter(dens_floaters_M < 1.5) %>% # Outliers
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                Season_start = factor(Season_start))

##### SEM
mod5 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod5)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod5),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)

##### N floaters + RE -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M, 
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                Season_start = factor(Season_start))

##### SEM
mod6 = psem(
  glmmTMB(n_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = poisson),
  glmmTMB(ms_binary ~ n_floaters_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod6)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod6),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)

##### Proportion of floaters -----
# Data
subset = data %>%
  dplyr::select(ms_binary, n_floaters, n_floaters_M, enn_m, Group, Season_start) %>%
  na.omit() %>%
  dplyr::filter(n_floaters > 0) %>%                          # the proportion is undefined without floaters
  dplyr::mutate(Group = factor(Group),
                Season_start = factor(Season_start),
                enn_scale = as.numeric(scale(enn_m)),
                prop_floaters_M = n_floaters_M / n_floaters) %>%  # exact, NOT the rounded column
  as.data.frame()

nrow(subset); table(subset$ms_binary) # rows with zero floaters are gone: check the events left

##### SEM
mod7 = psem(
  glmmTMB(prop_floaters_M ~ enn_scale + (1 | Season_start),
          weights = n_floaters, data = subset, family = binomial),
  glmmTMB(ms_binary ~ prop_floaters_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod7)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod7),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### Floaters + age -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

# Response variable
glmm.hp::detect_glm_family(subset$age_mating_dom)
glmm.hp::detect_glm_family(subset$age_log)

##### SEM
mod8 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod8)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod8),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### Floaters + age + n helpers -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_helpers,
                n_females,
                GS_total,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

# Response variable
glmm.hp::detect_glm_family(subset$n_helpers)
glmm.hp::detect_glm_family(subset$n_females)
glmm.hp::detect_glm_family(subset$GS_total)


##### SEM
mod9 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + GS_total + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod9)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod9),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N infants -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_helpers,
                n_inf_perF,
                n_infants,
                n_infants_surv_1y,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

# Response variable
glmm.hp::detect_glm_family(subset$n_infants)
glmm.hp::detect_glm_family(subset$n_inf_perF)
glmm.hp::detect_glm_family(subset$n_infants_surv_1y)


##### SEM
mod10 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + (1 | Group), data = subset, family = binomial),
  glmmTMB(n_inf_perF ~ ms_binary + (1 | Group), data = subset, family = gaussian),
  data = subset
)

##### Summary
summary(mod10)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod10),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### Infant survival -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                dens_floaters_M, 
                age_mating_dom,
                n_infants, 
                n_infants_surv_1y,
                enn_m, 
                Group, 
                Season_start) %>% 
  na.omit() %>%
  dplyr::filter(n_infants > 0, n_infants_surv_1y <= n_infants) %>%
  dplyr::mutate(Group = factor(Group),
                Season_start = factor(Season_start),
                enn_scale = as.numeric(scale(enn_m)),
                litter_surv_1y = n_infants_surv_1y / n_infants) %>%
  as.data.frame()

## Response variable
glmm.hp::detect_glm_family(subset$n_infants)
glmm.hp::detect_glm_family(subset$litter_surv_1y)

##### SEM
mod11 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + (1 | Group), data = subset, family = binomial),
  glmmTMB(litter_surv_1y ~ ms_binary + age_mating_dom + (1 | Group),
          data = subset, family = ordbeta()),
  data = subset
)

##### Summary
summary(mod11)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod11),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N GLT -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_males,
                n_glt_patch,
                n_adult_F_patch,
                n_adult_M_patch,
                dens_glt,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

## Response variable
glmm.hp::detect_glm_family(subset$n_glt_patch)
glmm.hp::detect_glm_family(subset$dens_glt)

##### Test nb. of GLTs VS density
cands = c("n_glt_patch", "dens_glt", "n_adult_M_patch", "n_adult_F_patch")

d = subset %>%
  dplyr::select(enn_scale, 
                Season_start,
                dplyr::all_of(cands)) %>%
  na.omit()

fit_one = function(v) glmmTMB(
  as.formula(paste(v, "~ enn_scale + (1 | Season_start)")),
  data = d, family = gaussian)

fits = setNames(lapply(cands, fit_one), cands)
fits_z = setNames(lapply(paste0(cands), fit_one), cands)

# AICc, delta and Akaike weights
MuMIn::model.sel(fits, rank = "AICc")

# Spearman correlations
round(cor(d[cands], method = "spearman"), 2)
GGally::ggpairs(d[cands], progress = FALSE)

# Histograms
op = par(mfrow = c(2, 2)); for (v in cands) hist(d[[v]], main = v, xlab = ""); par(op)

##### SEM
mod12 = psem(
  glmmTMB(dens_glt ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(dens_floaters_M ~ dens_glt + enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod12)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod12),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N groups -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_groups_patch,
                dens_groups,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

## Response variable
glmm.hp::detect_glm_family(subset$n_groups_patch)
glmm.hp::detect_glm_family(subset$dens_groups)

##### SEM
mod13 = psem(
  glmmTMB(dens_groups ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(dens_floaters_M ~ dens_groups + enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod13)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod13),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)

##### Patch size -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                area_km2,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))


##### SEM
mod14 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + area_km2 + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod14)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod14),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### Supplementation -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                dens_floaters_M, 
                age_mating_dom,
                mean_days.month_supp,
                mean_days.year_supp,
                supp_cat,
                enn_m,
                area_km2,
                Group, 
                Season_start,
                ms) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start),
                supp_cat = factor(supp_cat))

# Number of events
table(subset$ms_binary)
table(data$ms_binary)
### WARNING: not the same amount of data
tapply(subset$age_mating_dom, subset$ms, mean)
tapply(data$age_mating_dom, data$ms, mean, na.rm=TRUE)

# Response variable
glmm.hp::detect_glm_family(subset$mean_days.month_supp)
glmm.hp::detect_glm_family(subset$mean_days.year_supp)

##### Relevance of supplementation as a random effects

##### Test for random effects on MS
b0 = glmmTMB(ms_binary ~ dens_floaters_M, data = subset, family = binomial, REML = TRUE)
b1 = update(b0, . ~ . + (1 | supp_cat), REML = TRUE)
b2 = update(b0, . ~ . + (1 | Group), REML = TRUE)
b3 = update(b0, . ~ . + (1 | supp_cat) + (1 | Group), REML = TRUE)

mods_b = list(none = b0, 
              Supp = b1, 
              Year = b2, 
              Supp_Year = b3)

# AICc, delta and weights
MuMIn::model.sel(mods_b, rank = "AICc")

# Likelihood-ratio tests for the random effects (conservative on the boundary)
anova(b0, b1)

# Fixed-effect stability across structures
sapply(mods_b, function(m) round(fixef(m)$cond["dens_floaters_M"], 3))
# Slopes are consistent

# Residuals
DHARMa::simulateResiduals(b0) %>%  plot()


##### Test supplementation variables (as covariates)
cands = c("mean_days.month_supp", "mean_days.year_supp")

d = subset %>%
  dplyr::select(ms_binary, 
                Season_start,
                Group,
                dplyr::all_of(cands)) %>%
  na.omit()

fit_one = function(v) glmmTMB(
  as.formula(paste("ms_binary ~", v, "+ (1 | Group)")),
  data = d, family = gaussian)

fits = setNames(lapply(cands, fit_one), cands)

# AICc, delta and Akaike weights
MuMIn::model.sel(fits, rank = "AICc")

# Spearman correlations
round(cor(d[cands], method = "spearman"), 2)
GGally::ggpairs(d[cands], progress = FALSE)

# Histograms
op = par(mfrow = c(1, 2)); for (v in cands) hist(d[[v]], main = v, xlab = ""); par(op)

##### SEM
mod15 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_log + mean_days.year_supp + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod15)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod15),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### Turnover -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                adult_turnover,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))


##### SEM
mod16 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + adult_turnover + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod16)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod16),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### Male turnover -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                adult_turnover,
                male_turnover,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))


##### SEM
mod17 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + male_turnover + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod17)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod17),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### Lambda -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                lambda,
                enn_m, 
                area_km2,
                mean_days.year_supp,
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

## Response variable
glmm.hp::detect_glm_family(subset$lambda)

##### SEM
mod18 = psem(
  glmmTMB(lambda ~ enn_scale + mean_days.year_supp + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(dens_floaters_M ~ lambda + enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod18)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod18),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N immigrants -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_immigrants_reprod,
                n_immigrants_M_reprod,
                n_immigrants_F_reprod,
                n_immigrants,
                n_immigrants_M,
                n_immigrants_F,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

## Response variables
glmm.hp::detect_glm_family(subset$n_immigrants_reprod)
glmm.hp::detect_glm_family(subset$n_immigrants)
glmm.hp::detect_glm_family(subset$n_immigrants_M_reprod)
glmm.hp::detect_glm_family(subset$n_immigrants_M)


##### Test nb. of immigrants
cands = c("n_immigrants", "n_immigrants_M", "n_immigrants_F",
          "n_immigrants_reprod", "n_immigrants_M_reprod", "n_immigrants_F_reprod")

d = subset %>%
  dplyr::select(ms_binary, Group, dplyr::all_of(cands)) %>%
  na.omit()
nrow(d); table(d$ms_binary) # number of polygamy events limits what we can fit

fit_one = function(v) glmmTMB(
  as.formula(paste("ms_binary ~", v, "+ (1 | Group)")),
  data = d, family = binomial)

fits = setNames(lapply(cands, fit_one), cands)

# AICc, delta and Akaike weights
MuMIn::model.sel(fits, rank = "AICc")
# All models are equivalent

# Spearman correlations
round(cor(d[cands], method = "spearman"), 2)
GGally::ggpairs(d[cands], progress = FALSE)

# Histograms
op = par(mfrow = c(2, 3)); for (v in cands) hist(d[[v]], main = v, xlab = ""); par(op)

##### SEM
mod19 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + n_immigrants_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod19)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod19),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N immigrants + GS -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_immigrants_reprod,
                n_immigrants_M_reprod,
                n_immigrants_F_reprod,
                n_immigrants,
                n_immigrants_M,
                n_immigrants_F,
                n_adults,
                n_females,
                n_males,
                GS_total,
                n_helpers,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

##### SEM
mod20 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + n_immigrants_M + n_adults + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod20)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod20),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N immigrants + group sex ratio -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_immigrants,
                n_immigrants_M,
                n_immigrants_F,
                n_adults,
                n_females,
                n_males,
                sex_ratio,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))


## Variable distribution
glmm.hp::detect_glm_family(subset$sex_ratio)

##### SEM
mod21 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(n_immigrants_M ~ dens_floaters_M + sex_ratio + enn_scale + (1 | Season_start), data = subset, family = poisson),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + n_immigrants_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod21)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod21),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N immigrants + patch sex ratio -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_immigrants,
                n_immigrants_M,
                n_immigrants_F,
                n_adults,
                n_females,
                n_males,
                sex_ratio,
                sex_ratio_patch,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))


## Variable distribution
glmm.hp::detect_glm_family(subset$sex_ratio_patch)

##### SEM
mod22 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + sex_ratio_patch + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + n_immigrants_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod22)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod22),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N immigrants + n infants -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_immigrants,
                n_immigrants_M,
                n_immigrants_F,
                n_adults,
                n_females,
                n_males,
                sex_ratio,
                sex_ratio_patch,
                enn_m,
                n_infants,
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))


## Variable distribution
glmm.hp::detect_glm_family(subset$n_infants)

##### SEM
mod23 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + sex_ratio_patch + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + n_immigrants_M + (1 | Group), data = subset, family = binomial),
  glm(n_infants ~ ms_binary, data = subset, family = poisson),
  data = subset
)

##### Summary
summary(mod23)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod23),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


##### N immigrants + n GLT -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_immigrants,
                n_immigrants_M,
                n_immigrants_F,
                n_glt_patch,
                dens_glt,
                n_adults,
                n_females,
                n_males,
                sex_ratio,
                sex_ratio_patch,
                enn_m,
                n_infants,
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

## Response variable
glmm.hp::detect_glm_family(subset$n_immigrants)

##### SEM
mod24 = psem(
  glmmTMB(n_immigrants_M ~ n_males + dens_floaters_M + (1 | Season_start), data = subset, family = poisson),
  glmmTMB(dens_floaters_M ~ enn_scale + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + n_immigrants_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(mod24)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(mod24),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)

##### Zero inflation on densities ----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_immigrants,
                n_immigrants_M,
                n_immigrants_F,
                n_adults,
                n_females,
                n_males,
                sex_ratio,
                sex_ratio_patch,
                enn_m,
                n_infants,
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))


# DENSITY: continuous with zeros -> Tweedie (a point mass at 0 + positive values)
mod25 = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + sex_ratio_patch + (1 | Season_start), data = subset, family = tweedie(link = "log")),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + n_immigrants_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

#### Summary
summary(mod25)

##### Best model without outliers -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                n_floaters_M,
                dens_floaters_M,
                age_mating_dom,
                n_immigrants,
                n_immigrants_M,
                n_immigrants_F,
                n_adults,
                n_females,
                n_males,
                sex_ratio,
                sex_ratio_patch,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::filter(dens_floaters_M < 1.5) %>% # Outliers
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))


## Variable distribution
glmm.hp::detect_glm_family(subset$sex_ratio_patch)

##### SEM
best_mod = psem(
  glmmTMB(dens_floaters_M ~ enn_scale + sex_ratio_patch + (1 | Season_start), data = subset, family = gaussian),
  glmmTMB(ms_binary ~ dens_floaters_M + age_mating_dom + n_immigrants_M + (1 | Group), data = subset, family = binomial),
  data = subset
)

##### Summary
summary(best_mod)

##### Plot
piecewiseSEM:::plot.psem(
  piecewiseSEM::as.psem(best_mod),
  node_attrs = data.frame(shape = "rectangle", color = "black", fillcolor = "grey"),
  layout = "tree"
)


#### Model comparison -----
mods = list(
  "ENN + n floaters" = mod1,
  "ENN + dens floaters M" = mod2,
  "ENN + dens floaters M + RE"= mod3,
  "dPC + dens floaters M + RE"= mod4,
  "ENN + dens floaters M (- outliers) + RE"= mod5,
  "ENN + n floaters M + RE"= mod6,
  "ENN + prop floaters M + RE"= mod7,
  "ENN + dens floaters M + age + RE" = mod8,
  "ENN + dens floaters M + age + group size + RE" = mod9,
  "ENN + dens floaters M + age + n inf per F + RE" = mod10,
  "ENN + dens floaters M + age + litter survival + RE" = mod11,
  "ENN + dens floaters M + age + dens GLT + RE" = mod12,
  "ENN + dens floaters M + age + dens groups + RE" = mod13,
  "ENN + dens floaters M + age + patch size + RE" = mod14,
  "ENN + dens floaters M + age (log) + supp + RE" = mod15,
  "ENN + dens floaters M + age + turnover + RE" = mod16,
  "ENN + dens floaters M + age + male turnover + RE" = mod17,
  "ENN + dens floaters M + age + lambda + supp + RE" = mod18,
  "ENN + dens floaters M + age + n immigrants M + RE" = mod19,
  "ENN + dens floaters M + age + n immigrants M + n adults + RE" = mod20,
  "ENN + dens floaters M + age + n immigrants M + sex ratio + RE" = mod21,
  "ENN + dens floaters M + age + n immigrants M + sex ratio patch + RE" = mod22,
  "ENN + dens floaters M + age + n immigrants M + sex ratio patch + n infants + RE" = mod23,
  "ENN + dens floaters M + age + n immigrants M + sex ratio patch + n adults M + RE" = mod24,
  "ENN + dens floaters M (ZI) + age + n immigrants M + sex ratio patch + n infants + RE" = mod25,
  "ENN + dens floaters M (- outliers) + age + n immigrants M + sex ratio patch + RE" = best_mod
  )

# Get statistics from SEMs
get_stats = function(m) {
  
  # AICc, K (parameters), n
  aic = piecewiseSEM::AIC_psem(m)
  
  # Tests of directed separation (one row per omitted path)
  ds = tryCatch(piecewiseSEM::dSep(m),     error = function(e) NULL)
  fc = tryCatch(piecewiseSEM::fisherC(m),  error = function(e) NULL)
  ll = tryCatch(piecewiseSEM::LLchisq(m),  error = function(e) NULL)
  r2 = tryCatch(piecewiseSEM::rsquared(m), error = function(e) NULL)
  
  # R² of the final response (mating system)
  r2_ms  = if (!is.null(r2)) r2[r2$Response == "ms_binary", ][1, ] else NULL
  r2_mar = if (is.null(r2_ms)) NA else if ("Marginal" %in% names(r2_ms)) r2_ms$Marginal else r2_ms$R.squared
  r2_con = if (is.null(r2_ms) || !"Conditional" %in% names(r2_ms)) NA else r2_ms$Conditional
  
  data.frame(
    K = aic$K, n = aic$n, AICc = aic$AICc,
    # Missing link = at least one omitted path with p < 0.05
    n_claims     = if (is.null(ds)) NA else nrow(ds),
    missing_link = if (is.null(ds) || nrow(ds) == 0) NA else any(ds$P.Value < 0.05, na.rm = TRUE),
    FisherC   = if (is.null(fc)) NA else fc$Fisher.C,
    FisherC_p = if (is.null(fc)) NA else fc$P.Value,
    Chisq     = if (is.null(ll)) NA else ll$Chisq,
    Chisq_p   = if (is.null(ll)) NA else ll$P.Value,
    R2_MS_marginal    = as.numeric(r2_mar),
    R2_MS_conditional = as.numeric(r2_con))
}

aic_tab = do.call(rbind, lapply(mods, get_stats))

aic_tab$delta  = aic_tab$AICc - min(aic_tab$AICc)
aic_tab$weight = exp(-aic_tab$delta / 2) / sum(exp(-aic_tab$delta / 2))
aic_tab = aic_tab[order(aic_tab$delta), ]
aic_tab$cum_weight = cumsum(aic_tab$weight)

# Print best models
aic_tab %>%
  tibble::rownames_to_column("model") %>%
  dplyr::mutate(missing_link = dplyr::case_when(is.na(missing_link) ~ "n/a",
                                                missing_link ~ "YES", TRUE ~ "no"),
                dplyr::across(where(is.numeric), ~ round(.x, 3))) %>%
  dplyr::select(model, K, n, AICc, delta, weight, cum_weight,
                missing_link, n_claims, FisherC, FisherC_p, Chisq, Chisq_p,
                R2_MS_marginal, R2_MS_conditional)



#### Threshold analysis -----
# Complete cases only
d = data %>%
  dplyr::select(ms_binary, age_mating_dom, n_floaters_M, dens_floaters_M, 
                Group, Season_start) %>%
  na.omit() %>% as.data.frame()

##### thresholdanalysis()
# Song et al. (2026), Scientific Reports
# Works with GLMs
# Threshold of floater density, adjusted for the age of the dominant female
res_dens = logistic_threshold(ms_binary ~ dens_floaters_M + age_mating_dom,
                   data = d, var_name = "dens_floaters_M", rcs_nodes = 4)

# Threshold of age, adjusted for floater density
res_age = logistic_threshold(ms_binary ~ age_mating_dom + dens_floaters_M,
                   data = d, var_name = "age_mating_dom", rcs_nodes = 4)
thr_age = res_age$cutoff; thr_dens = res_dens$cutoff


##### glmertree()
# Works with GLMMs
tr = glmertree(ms_binary ~ 1 | (1 | Season_start) | age_mating_dom + dens_floaters_M,
               data = d, family = binomial)
plot(tr)


##### segmented()
# Works with GLMs
g = glm(ms_binary ~ age_mating_dom + dens_floaters_M, data = d, family = binomial)
davies.test(g, seg.Z = ~ age_mating_dom)
davies.test(g, seg.Z = ~ dens_floaters_M)


#### Plots ----
##### SEMs----
# Function
plot_sem = function(mod, labels = NULL) {
  ct = coefs(mod, standardize.type = "latent.linear")
  nm = unique(c(ct$Predictor, ct$Response))
  lab = if (is.null(labels)) nm else dplyr::coalesce(unname(labels[nm]), nm)
  stars = as.character(cut(ct$P.Value, c(-Inf, .001, .01, .05, Inf), labels = c("***", "**", "*", "ns")))
  p_txt = ifelse(ct$P.Value < 0.001, "p < 0.001", sprintf("p = %.3f", ct$P.Value))
  
  ndf = create_node_df(n = length(nm), label = lab, shape = "box", style = "filled",
                       fillcolor = "grey92", color = "black", fontsize = 11,
                       width = 1.3, height = 0.6, margin = 0.08)
  edf = create_edge_df(from = match(ct$Predictor, nm), to = match(ct$Response, nm),
                       label = sprintf("β = %.2f %s\n%s", ct$Std.Estimate, stars, p_txt),
                       penwidth = 1 + 5 * abs(ct$Std.Estimate),
                       color = ifelse(ct$Std.Estimate > 0, "#2a9d8f", "#c1121f"),
                       style = ifelse(ct$P.Value < 0.05, "solid", "dashed"), fontsize = 9)
  create_graph(ndf, edf) %>%
    add_global_graph_attrs("rankdir", "LR", "graph") %>%
    add_global_graph_attrs("nodesep", "0.3", "graph") %>%
    render_graph()
}

# Model to plot
summary(best_mod)

# Plot
# Indicate labels
plot_sem(best_mod,  
         labels = c(enn_scale = "Isolation (ENN)", 
                    dens_floaters_M = "Density of\nmale floaters",
                    ms_binary = "Polygyny",
                    sex_ratio_patch = "Patch sex-ratio",
                    age_mating_dom = "Age of the dominant female",
                    n_immigrants = "Number of immigrants"))


##### Linear plots -----
# Data
subset = data %>%
  dplyr::select(ms_binary, 
                dens_floaters_M,
                age_mating_dom,
                n_immigrants,
                sex_ratio_patch,
                enn_m, 
                Group, 
                Season_start) %>%
  na.omit() %>%  # same rows in every submodel
  dplyr::filter(dens_floaters_M < 1.5) %>% # Outliers
  dplyr::mutate(Group = factor(Group),
                enn_scale = as.numeric(scale(enn_m)),
                age_log = log(age_mating_dom),
                Season_start = factor(Season_start))

# Submodel to plot
m = best_mod[[2]]

# Logit scale
logit = broom.mixed::tidy(m, effects = "fixed", conf.int = TRUE)

# Odds ratios with 95% CI
or = broom.mixed::tidy(m, effects = "fixed", exponentiate = TRUE, conf.int = TRUE)

# Curves (the other variable is held at its mean by default)
pred_age  = ggpredict(m, terms = "age_mating_dom [all]")

# LABEL
var = "age_mating_dom"
b0 = logit$estimate[logit$term == "(Intercept)"]
b1 = logit$estimate[logit$term == var]
o = or[or$term == var, ]
p = logit$p.value[logit$term == var]
lab = sprintf("logit(P) = %.2f %+.2f × x\nOR = %.2f [%.2f, %.2f], %s",
              b0, b1, o$estimate, o$conf.low, o$conf.high,
              ifelse(p < 0.05, "p < 0.05", sprintf("p = %.3f", p)))

# Plot
p_age = ggplot(pred_age, aes(x, predicted)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2, fill="black") +
  geom_line(linewidth = 1) +
  geom_jitter(data = subset, aes(age_mating_dom, ms_binary), height = 0.03, width = 0.5, alpha = 0.5, color="black") +
  # annotate("text", x = -Inf, y = Inf, hjust = -0.05, vjust = 1.3, label = lab, size = 3.3) +
  labs(x = "Age of dominant female (months)", y = "P(polygyny)") +
  theme_classic(base_size = 14) +
  theme(
    # Axis titles
    axis.title = element_text(size = 16, face = "bold"),
    
    # Axis tick labels
    axis.text = element_text(size = 13, colour = "black"),
    
    # Plot title (if added)
    plot.title = element_text(size = 18, face = "bold"),
    
    # Axis title spacing
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10))
  )
p_age

# With threshold values
threshold_age  = 61.8 # months
p_age_thr  = p_age  + geom_vline(xintercept = threshold_age,  linetype = "dashed", colour = "red3")
p_age_thr


### Wrapping function
plot_effect = function(m, var, xlab, dat, jitter_w = 0) {
  tl = broom.mixed::tidy(m, effects = "fixed", conf.int = TRUE)                      # logit scale
  to = broom.mixed::tidy(m, effects = "fixed", conf.int = TRUE, exponentiate = TRUE) # odds ratios
  b0 = tl$estimate[tl$term == "(Intercept)"]
  b1 = tl$estimate[tl$term == var]
  o  = to[to$term == var, ]
  p  = tl$p.value[tl$term == var]
  lab = sprintf("logit(P) = %.2f %+.2f × x\nOR = %.2f [%.2f, %.2f], %s",
                b0, b1, o$estimate, o$conf.low, o$conf.high,
                ifelse(p < 0.001, "p < 0.001", sprintf("p = %.3f", p)))
  
  pred = ggpredict(m, terms = paste0(var, " [all]"))
  ggplot(pred, aes(x, predicted)) +
    geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
    geom_line(linewidth = 1) +
    geom_jitter(data = dat, aes(.data[[var]], ms_binary), inherit.aes = FALSE,
                height = 0.03, width = jitter_w, alpha = 0.5) +
    annotate("text", x = -Inf, y = Inf, hjust = -0.05, vjust = 1.3, label = lab, size = 3.3) +
    labs(x = xlab, y = "P(polygyny)") +
    theme_classic()
}
plot_effect(best_mod[[2]], "age_mating_dom", "Age of dominant female (months)", subset, jitter_w = 0.5)


#### Export ----
png(here("outputs", "plot", "Axis2", "SEM_age_dom_female_polygyny.png"),
    width = 1800, height = 1300, res = 300, type = "cairo")
print(p_age)
dev.off()

### 2. What happens when groups shift from monogamy to polygny? -----

#### Data management -----

# Mutate variables
transitions = repro_groups %>% 
  dplyr::mutate(
    # Fill the id of dominant female with the reproductive female (when available)
    id_dom_GLT = dplyr::case_when(is.na(id_dom_GLT) ~ id_repro_females,
                                  TRUE ~ id_dom_GLT),
    # NO IMMIGRANTS or NO EMIGRANTS when NA
    immigrants_ids = dplyr::case_when(is.na(immigrants_ids) ~ "No immigrants",
                                      TRUE ~ immigrants_ids),
    emigrants_ids = dplyr::case_when(is.na(emigrants_ids) ~ "No emigrants",
                                      TRUE ~ emigrants_ids),
    # Mutate n helpers (adults - reproductive females)
    n_helpers = pmax(n_adults - n_repro_females, 0),
    # Mutate sex biais (categorical variable)
    bias = dplyr::case_when(sex_ratio > 1 ~ "male", sex_ratio < 1 ~ "female", sex_ratio == 1 ~ "balanced"),
    bias_patch = dplyr::case_when(sex_ratio_patch > 1 ~ "male", sex_ratio_patch < 1 ~ "female", sex_ratio_patch == 1 ~ "balanced")
    )

# Mating system and chronological order
transitions = transitions %>%
  dplyr::mutate(idx = 2 * Season_start + dplyr::if_else(season_type == "wet", 1, 0)) %>%
  dplyr::arrange(Group, idx) %>%
  dplyr::group_by(Group) %>%
  dplyr::mutate(
    step = idx - dplyr::lag(idx),
    consecutive = !is.na(step) & step <= 2,
    run_id  = cumsum(is.na(step) | step > 2),  # a new run starts after each gap 
    # No breeding when NA
    ms = dplyr::coalesce(ms, "No breeding"))

# An example
transitions %>% 
  dplyr::filter(Group == "OL") %>% 
  dplyr::select(Season_start, 
                Season,
                season_type,
                idx,
                step,
                consecutive,
                ms) %>% 
  dplyr::arrange(Season_start)
# Here: the OL group is monitored 8 years, but only 5 seasons are consecutive
# i.e., 1998-1999-2000 and 2005-2006
# idx for 1996 = 2*1996+1 = 3993

# Sequence of mating systems per group
transitions %>% 
  dplyr::arrange(Group, idx) %>%
  dplyr::mutate(code = dplyr::case_when(ms == "Polygamy" ~ "P", 
                                        ms == "Monogamy" ~ "M", TRUE ~ "-")) %>%
  dplyr::group_by(Group, UMMPs) %>%
  dplyr::summarise(first = min(Season_start), 
                   last = max(Season_start),
                   sequence = paste(code, collapse = " "), .groups = "drop") %>%
  dplyr::arrange(UMMPs)

# Mutate variables
vars_lag = c("n_adults", "n_females", "n_males", "sex_ratio", "n_helpers",
             "age_mating_dom", "n_floaters_M", "dens_floaters_M", "n_glt_patch", "n_groups_patch", "sex_ratio_patch", "lambda")
transitions = transitions %>%
  dplyr::select(Group, UMMPs, Season, Season_start, mating_date, ms, n_repro_females, id_repro_females, id_dom_GLT,
                age_mating_dom, GS_total, n_adults, n_males, n_females, sex_ratio, n_helpers,
                n_immigrants, n_immigrants_F, n_immigrants_M, n_emigrants, n_emigrants_F, n_emigrants_M,
                adults_present, immigrants_ids, emigrants_ids, n_floaters_M, dens_floaters_M, n_glt_patch,
                n_adult_M_patch, n_adult_F_patch, sex_ratio_patch, n_groups_patch, lambda, 
                bias, bias_patch,
                consecutive, run_id, immatures_present) %>%
  dplyr::group_by(Group) %>%
  dplyr::mutate(
    n_breeders_id = purrr::map_int(strsplit(id_repro_females, ", "), ~ sum(!is.na(.x) & !.x %in% "?")),
    # previous value (prev_) and change (diff_) of the state variables, only across consecutive seasons
    dplyr::across(dplyr::all_of(vars_lag),
                  list(prev = ~ dplyr::if_else(consecutive, dplyr::lag(.x), NA_real_),
                       diff = ~ dplyr::if_else(consecutive, .x - dplyr::lag(.x), NA_real_)),
                  .names = "{.fn}_{.col}"),
    prev_ms = dplyr::if_else(consecutive, dplyr::lag(ms), NA_character_),
    prev_date = dplyr::if_else(consecutive, dplyr::lag(mating_date), as.Date(NA)),
    prev_ids = dplyr::if_else(consecutive, dplyr::lag(id_repro_females), NA_character_),
    prev_dom_id = dplyr::if_else(consecutive, dplyr::lag(id_dom_GLT), NA_character_),
    prev_bias = dplyr::if_else(consecutive, dplyr::lag(bias), NA_character_),
    prev_bias_patch = dplyr::if_else(consecutive, dplyr::lag(bias_patch), NA_character_)) %>%
  dplyr::group_by(Group, run_id) %>%
  dplyr::mutate(pos = dplyr::row_number()) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    # Transitions in mating systems
    transition = dplyr::if_else(!is.na(prev_ms), paste(prev_ms, "-", ms), NA_character_),
    # Binary transition to polygamy
    trans_poly = dplyr::case_when(transition == "Monogamy - Monogamy" ~ 0, transition == "Monogamy - Polygamy" ~ 1, TRUE ~ NA_real_),
    # Binary transition to monogamy
    trans_mono = dplyr::case_when(transition == "Polygamy - Polygamy" ~ 0, transition == "Polygamy - Monogamy" ~ 1, TRUE ~ NA_real_),
    # Mid-date between t-1 (past reproduction) and t (current reproduction)
    mid_date = prev_date + (mating_date - prev_date) / 2,
    # New breeders in the group (TRUE/FALSE)
    new_breeder = purrr::map2_lgl(strsplit(id_repro_females, ", "), strsplit(prev_ids, ", "),
                                  ~ if (anyNA(.x) || anyNA(.y)) NA else length(setdiff(.x, .y)) > 0),
    # dominant female crossed 62 months between the two seasons
    dom_cross62 = dplyr::case_when(prev_age_mating_dom < 62 & age_mating_dom >= 62 ~ "Crossed 62",
                                   TRUE ~ "Did not cross 62"),
    # sex-ratio bias goes from male-biased to female-biased (group and patch)
    bias_flip = dplyr::case_when(prev_bias == "male" & bias == "female" ~ "Male to female bias",
                                 prev_bias == "female" & bias == "male" ~ "Female to male bias",
                                 TRUE ~ "No change"),
    bias_patch_flip = dplyr::case_when(prev_bias_patch == "male" & bias_patch == "female" ~ "Male to female bias",
                                       prev_bias_patch == "female" & bias_patch == "male" ~ "Female to male bias",
                                 TRUE ~ "No change"))

# An example
transitions %>% 
  dplyr::filter(Group == "OL") %>% 
  dplyr::select(Season_start,
                Season,
                consecutive,
                transition,
                mid_date) %>% 
  dplyr::arrange(Season_start)

# New variables
transitions %>% 
  dplyr::filter(Group == "OL") %>% 
  dplyr::select(Season_start,
                adults_present,
                id_repro_females,
                id_dom_GLT,
                immigrants_ids,
                dom_cross62
                ) %>% 
  dplyr::arrange(Season_start)

### Filter data
transitions_ok = transitions %>% 
  # Remove NA transitions (i.e., keep CONSECUTIVE ONES)
  dplyr::filter(!is.na(transition)) %>% 
  # And remove "no breeding" transitions
  dplyr::filter(ms != "No breeding" & prev_ms != "No breeding") %>% 
  dplyr::relocate(Group, UMMPs, Season, Season_start, mating_date,
                  ms, transition)

#### Data exploration -----

##### Missing values -----
transitions_ok %>% 
  dplyr::summarise_all(~(sum(is.na(.)))) %>%
  select_if(. > 0)

##### Sampling effort ----
# Summary
dplyr::count(transitions_ok, transition)

# Summary table
transitions_ok %>%
  dplyr::group_by(transition, .drop = FALSE) %>%
  dplyr::summarise(n_transitions = dplyr::n(),
                   n_groups = dplyr::n_distinct(Group),
                   n_fragments = dplyr::n_distinct(UMMPs),
                   groups = paste(sort(unique(Group)), collapse = ", "),
                   .groups = "drop") %>%
  dplyr::mutate(
    from = sub(" -.*", "", transition)) %>%
  dplyr::select(-from)

# Transitions by fragment (counts)
transitions_ok %>%
  dplyr::filter(!is.na(transition)) %>% 
  dplyr::count(UMMPs, transition, name = "n") %>% 
  tidyr::pivot_wider(names_from = transition, values_from = n, values_fill = 0)

# Transitions by fragment (proportions)
transitions_ok %>%
  dplyr::filter(!is.na(transition)) %>% 
  dplyr::count(UMMPs, transition, name = "n") %>% 
  dplyr::group_by(transition) %>% 
  dplyr::mutate(prop = round(n/sum(n),2)) %>% 
  dplyr::select(-n) %>% 
  tidyr::pivot_wider(names_from = transition, values_from = prop, values_fill = 0)

##### Mean across transitions ------
# All transitions
transitions_ok %>%
  dplyr::select(
    transition,
    n_immigrants_M,
    n_emigrants,
    age_mating_dom,
    n_floaters_M,
    dens_floaters_M,
    n_glt_patch,
    sex_ratio_patch,
    dplyr::starts_with("diff_")
  ) %>%
  tidyr::pivot_longer(
    -transition,
    names_to = "variable",
    values_to = "value"
  ) %>%
  dplyr::group_by(variable) %>%
  dplyr::group_modify(~ {
    
    # Remove NAs
    dat = tidyr::drop_na(.x, transition, value)
    
    fit = tryCatch(
      stats::aov(value ~ transition, data = dat),
      error = function(e) NULL
    )
    
    anova_res = if (!is.null(fit)) {
      summary(fit)[[1]]
    } else {
      NULL
    }
    
    tibble::tibble(
      n_mm = sum(dat$transition == "Monogamy - Monogamy"),
      n_pp = sum(dat$transition == "Polygamy - Polygamy"),
      n_mp = sum(dat$transition == "Monogamy - Polygamy"),
      n_pm = sum(dat$transition == "Polygamy - Monogamy"),
      
      mean_mm = round(mean(dat$value[dat$transition == "Monogamy - Monogamy"]), 2),
      mean_pp = round(mean(dat$value[dat$transition == "Polygamy - Polygamy"]), 2),
      mean_mp = round(mean(dat$value[dat$transition == "Monogamy - Polygamy"]), 2),
      mean_pm = round(mean(dat$value[dat$transition == "Polygamy - Monogamy"]), 2),
      
      F_value = if (!is.null(anova_res)) anova_res$`F value`[1] else NA_real_,
      df1 = if (!is.null(anova_res)) anova_res$Df[1] else NA_real_,
      df2 = if (!is.null(anova_res)) anova_res$Df[2] else NA_real_,
      p_anova = if (!is.null(anova_res)) anova_res$`Pr(>F)`[1] else NA_real_
    )
  }) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(p_anova = round(p_anova, 4))  %>% 
  dplyr::arrange(p_anova)

# Transition to polygamy
transitions_ok %>%
  dplyr::filter(!is.na(trans_poly)) %>% 
  dplyr::select(trans_poly,
                n_immigrants_M,
                n_emigrants,
                age_mating_dom,
                n_floaters_M,
                dens_floaters_M,
                n_glt_patch,
                sex_ratio_patch,
                dplyr::starts_with("diff_")) %>%
  tidyr::pivot_longer(-trans_poly, names_to = "variable", values_to = "value") %>%
  dplyr::filter(!is.na(value)) %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    n_mm = sum(trans_poly == 0), 
    n_mp = sum(trans_poly == 1),
    mean_mm = round(mean(value[trans_poly == 0]), 2),
    mean_mp = round(mean(value[trans_poly == 1]), 2),
    # Wilcoxon rank-sum test (NA if a group has too few values)
    p_wilcox = tryCatch(round(wilcox.test(value ~ trans_poly, exact = FALSE)$p.value, 4),
                        error = function(e) NA_real_),
    .groups = "drop") %>%
  dplyr::arrange(p_wilcox)

# Transition to monogamy
transitions_ok %>%
  dplyr::filter(!is.na(trans_mono)) %>% 
  dplyr::select(trans_mono, 
                n_immigrants_M,
                n_emigrants,
                age_mating_dom,
                n_floaters_M,
                dens_floaters_M,
                n_glt_patch,
                sex_ratio_patch,
                dplyr::starts_with("diff_")) %>%
  tidyr::pivot_longer(-trans_mono, names_to = "variable", values_to = "value") %>%
  dplyr::filter(!is.na(value)) %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    n_pp = sum(trans_mono == 0), 
    n_pm = sum(trans_mono == 1),
    mean_pp = round(mean(value[trans_mono == 0]), 2),
    mean_pm = round(mean(value[trans_mono == 1]), 2),
    # Wilcoxon rank-sum test (NA if a group has too few values)
    p_wilcox = tryCatch(round(wilcox.test(value ~ trans_mono, exact = FALSE)$p.value, 4),
                        error = function(e) NA_real_),
    .groups = "drop") %>%
  dplyr::arrange(p_wilcox)

##### Table ------
table(transitions_ok$dom_cross62, transitions_ok$transition)
table(transitions_ok$bias_flip, transitions_ok$transition)
table(transitions_ok$bias_patch_flip, transitions_ok$transition)
table(transitions_ok$new_breeder, transitions_ok$transition)

##### Plots -----
# Transitions of one group
transitions_plot = transitions %>% dplyr::mutate(Group_lab = factor(paste(UMMPs, Group, sep = " - ")))
shifts = dplyr::filter(transitions_plot, transition %in% c("Monogamy - Polygamy", "Polygamy - Monogamy"))
xl = range(transitions_plot$mating_date) + c(-200, 200)

fill_ms = scale_fill_manual(name = "Mating system",
                            values = c("Monogamy" = "grey70", "Polygamy" = "darkorange2", "No breeding" = "white"))
col_tr  = scale_colour_manual(name = "Shift", values = c("Monogamy - Polygamy" = "red3", "Polygamy - Monogamy" = "dodgerblue3"))
th = theme_minimal(base_size = 9) + theme(panel.grid.minor = element_blank())

# Left: mating system (tiles) and breeding females (* = new breeder)
p_ms = ggplot(transitions_plot, aes(mating_date)) +
  geom_tile(aes(y = 2, fill = ms), width = 300, height = 0.8, colour = "black") +
  geom_text(aes(y = 1, label = paste0(id_repro_females, ifelse(new_breeder %in% TRUE, " *", ""))), angle = 90, size = 2) +
  geom_vline(data = shifts, aes(xintercept = mid_date, colour = transition), linetype = "dashed") +
  fill_ms + col_tr +
  scale_x_date(limits = xl, date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(breaks = 1:2, labels = c("Breeders", "System"), limits = c(0.3, 2.7)) +
  facet_grid(Group_lab ~ ., switch = "y", drop = FALSE) +
  labs(x = NULL, y = NULL, title = "Mating system") + th +
  theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1))

# Right: the variable through time (lines break at gaps)
p_var = ggplot(dplyr::filter(transitions_plot, 
                             !is.na(.data[["n_glt_patch"]])), 
               aes(mating_date, .data[["n_glt_patch"]])) +
  geom_line(aes(group = run_id), colour = "grey40") +
  geom_point(aes(fill = ms), shape = 21, size = 2) +
  geom_vline(data = shifts, aes(xintercept = mid_date, colour = transition), linetype = "dashed") +
  fill_ms + col_tr +
  scale_x_date(limits = xl, date_breaks = "2 years", date_labels = "%Y") +
  facet_grid(Group_lab ~ ., scales = "free_y", drop = FALSE) +
  labs(x = "Mating date", y = NULL, title = "Nb. GLTs in patch") + th +
  theme(strip.text = element_blank())

p_both = p_ms + p_var + plot_layout(widths = c(1, 1), guides = "collect")
p_both

# Boxplots
plot_data = transitions_ok %>%
  dplyr::select(-diff_age_mating_dom) %>% 
  dplyr::select(
    transition,
    age_mating_dom,
    n_immigrants_M,
    n_emigrants,
    dplyr::starts_with("diff_")
  ) %>%
  tidyr::pivot_longer(
    cols = -transition,
    names_to = "variable",
    values_to = "value"
  ) %>%
  tidyr::drop_na(transition, value) %>%
  dplyr::mutate(
    transition = factor(
      transition,
      levels = c(
        "Monogamy - Monogamy",
        "Monogamy - Polygamy",
        "Polygamy - Polygamy",
        "Polygamy - Monogamy"
      ),
      labels = c("M → M", "M → P", "P → P", "P → M")
    )
  )


# Calculate sample sizes for each variable and transition
n_labels = plot_data %>%
  dplyr::group_by(variable, transition) %>%
  dplyr::summarise(
    n = dplyr::n(),
    y_pos = max(value, na.rm = TRUE),
    .groups = "drop"
  )

# Add some vertical space above the maximum
y_ranges = plot_data %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(
    ymin = min(value, na.rm = TRUE),
    ymax = max(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    offset = ifelse(ymax == ymin, 1, (ymax - ymin) * 0.12)
  )

n_labels = n_labels %>%
  dplyr::left_join(y_ranges, by = "variable") %>%
  dplyr::mutate(y_pos = ymax + offset)

# Plot
ggplot(
  plot_data,
  aes(x = transition, y = value, fill = transition)
) +
  geom_boxplot(
    width = 0.6,
    alpha = 0.6,
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.12,
    size = 1.8,
    alpha = 0.7
  ) +
  geom_text(
    data = n_labels,
    aes(x = transition, y = y_pos, label = paste0("n=", n)),
    inherit.aes = FALSE,
    size = 3.2
  ) +
  facet_wrap(
    ~ variable,
    scales = "free_y",
    ncol = 3
  ) +
  labs(
    x = "Mating system transition",
    y = "Predictor",
    title = "Changes in group and patch characteristics",
    subtitle = "Comparison across the four mating system transition categories"
  ) +
  theme_bw() +
  theme(
    legend.position = "none",
    strip.background = element_rect(fill = "grey90"),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 35, hjust = 1),
    panel.grid.minor = element_blank()
  )

##### Outliers: Cleveland dotplot + boxplot ----
# Following Zuur et al. (2010)
vars_x = c("age_mating_dom", "n_immigrants_M", "n_emigrants",
           "diff_n_floaters_M", "diff_n_glt_patch", "diff_sex_ratio_patch")
long = transitions_ok %>% dplyr::mutate(order = dplyr::row_number()) %>%
  dplyr::select(order, transition, dplyr::all_of(vars_x)) %>%
  tidyr::pivot_longer(dplyr::all_of(vars_x), names_to = "variable", values_to = "value") %>%
  dplyr::filter(!is.na(value))

# CLEVELAND PLOT: identify outliers
ggplot(long, aes(value, order, colour = transition)) +
  geom_point(size = 1.6, alpha = 0.7) +
  facet_wrap(~ variable, scales = "free_x") +
  labs(x = "Value of the variable", y = "Order of the data", colour = NULL) + theme_classic()

# BOXPLOT: identify outliers
ggplot(long, aes(x = "", y = value)) +
  geom_boxplot(outlier.colour = "red3", width = 0.5) +
  facet_wrap(~ variable, scales = "free_y") + labs(x = NULL, y = "Value") + theme_classic()

##### Interactions ----
# Age of dominant females and male floaters
int = transitions_ok %>% 
  # OUTLIERS
  dplyr::filter(abs(diff_n_floaters_M) < 5) %>% 
  dplyr::filter(!is.na(age_mating_dom), !is.na(diff_n_floaters_M)) %>%
  dplyr::mutate(
    age_mating_dom_class = factor(dplyr::case_when(
      age_mating_dom <= 70 ~ "<=70",
      age_mating_dom > 70 ~ ">70",
      TRUE ~ NA), 
      levels = c("<=70", ">70")))

int %>% dplyr::count(age_mating_dom_class, trans_poly)

# PLOT
ggplot(int, aes(diff_n_floaters_M, trans_poly)) +
  geom_jitter(height = 0.04, width = 0.5, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = binomial), colour = "darkorange2") +
  facet_wrap(~ age_mating_dom_class) + 
  labs(y = "P(polygamy)") + theme_classic()

# Formal check
m_add = glm(trans_poly ~ age_mating_dom + diff_n_floaters_M, data = int, family = binomial)
m_int = glm(trans_poly ~ age_mating_dom * diff_n_floaters_M, data = int, family = binomial)
anova(m_add, m_int, test = "LRT")
AIC(m_add, m_int)

#### Models -----

##### Transition to polygamy -----
subset = transitions_ok %>% 
  dplyr::filter(!is.na(trans_poly)) %>% 
  dplyr::select(trans_poly,
                n_repro_females,
                age_mating_dom,
                dom_cross62,
                n_immigrants_M,
                n_emigrants,
                n_floaters_M,
                diff_n_floaters_M,
                n_glt_patch,
                diff_n_glt_patch,
                n_helpers,
                diff_n_helpers,
                sex_ratio_patch,
                diff_sex_ratio_patch,
                Season_start,
                Group,
                UMMPs) %>% 
  na.omit()
subset %>% 
  dplyr::summarise_all(~(sum(is.na(.)))) %>%
  select_if(. > 0)
dplyr::count(subset, trans_poly)

###### Correlations and VIF ----
### Pearson
X = subset %>% 
  dplyr::select(n_repro_females,
                age_mating_dom, 
                n_immigrants_M,
                n_emigrants,
                n_floaters_M,
                diff_n_floaters_M,
                n_glt_patch,
                diff_n_glt_patch,
                n_helpers,
                diff_n_helpers,
                sex_ratio_patch,
                diff_sex_ratio_patch)
cor_mat = cor(X, use = "pairwise.complete.obs", method = "pearson")
cor_mat

# Identify strong correlations
high_corr = cor_mat %>%
  as.data.frame() %>%
  tibble::rownames_to_column("var1") %>%
  tidyr::pivot_longer(-var1,names_to = "var2",values_to = "r") %>%
  dplyr::filter(var1 < var2, 
                abs(r) > 0.5) %>%
  dplyr::arrange(desc(abs(r)))

high_corr

### VIF
X_vif = subset %>% 
  dplyr::select(n_repro_females,
                age_mating_dom, 
                n_immigrants_M,
                n_emigrants,
                diff_n_floaters_M,
                diff_n_glt_patch,
                sex_ratio_patch,
                diff_sex_ratio_patch) %>%
  as.data.frame()
vif.result = HH::vif(X_vif, y.name="n_repro_females")

# VIF(i) = 1/(1-Ri²) (where Ri² is the R² gotten from the regression of predictor i regarding other predictors)
# If Ri² is close to 1, it means that the variable i is well explained by the linear combination of other variables ; hence the variable i is redundant in the model 
# The more Ri² is close to 1, the more VIF increases (+Inf)
# Thus, the higher the VIF, the stronger the collinearity of i is with other variables (ie the information of i is already contained by others)
# Check VIF > 2.5
vif.result[vif.result > 2.5]

###### Random forests -----
data = subset %>% 
  dplyr::select(-n_repro_females)
rf = VSURF(trans_poly ~ ., data = data, parallel = TRUE) # Can be long
# Step 1: Preliminary elimination and ranking
# Step 2: Variable selection (for interpretation and for prediction)

summary(rf)
plot(rf, step = "thres") # variable importance associated with each of the explanatory variables.
order = c(2:16) # reorder the output variables of the procedure (the index (e.g., 9) is the same index in the original dataframe) 
order[rf$varselect.thres] # the variables of negative importance are eliminated (not in the list)
order[rf$varselect.interp] # the interpretation procedure leads to select the model with X variables, which contains all of the most important variables
order[rf$varselect.pred] # the prediction step
colnames(data)[order[rf$varselect.thres]]
colnames(data)[order[rf$varselect.interp]]
colnames(data)[order[rf$varselect.pred]]

###### Spatial and temporal structure ------
### Test for random effects on MS
b0 = glmmTMB(trans_poly ~ diff_n_glt_patch, data = subset, family = binomial, REML = TRUE)
b1 = update(b0, . ~ . + (1 | Group), REML = TRUE)
b2 = update(b0, . ~ . + (1 | UMMPs), REML = TRUE)
b3 = update(b0, . ~ . + (1 | Season_start), REML = TRUE)
b4 = update(b0, . ~ . + (1 | Group) + (1 | Season_start), REML = TRUE)

mods_b = list(none = b0, 
              Group = b1, 
              UMMPs = b2, 
              Year = b3, 
              Group_Year = b4)

# AICc, delta and weights
MuMIn::model.sel(mods_b, rank = "AICc")

# Likelihood-ratio tests for the random effects (conservative on the boundary)
anova(b0, b1)

# Fixed-effect stability across structures
sapply(mods_b, function(m) round(fixef(m)$cond["diff_n_glt_patch"], 3))
# Slopes are consistent

# Residuals
DHARMa::simulateResiduals(b0) %>%  plot()
DHARMa::simulateResiduals(b1) %>%  plot()

###### GLMMs -----
mod0 = glm(trans_poly ~ 1, data = subset, family = binomial)
mod1 = glm(trans_poly ~ age_mating_dom + n_immigrants_M + n_emigrants +
             diff_n_floaters_M + diff_n_glt_patch + sex_ratio_patch + diff_sex_ratio_patch +
             age_mating_dom * diff_n_floaters_M, 
           data = subset, family = binomial)
mod2 = glm(trans_poly ~ age_mating_dom + n_immigrants_M + n_emigrants +
             diff_n_floaters_M + diff_n_glt_patch + sex_ratio_patch + diff_sex_ratio_patch, 
           data = subset, family = binomial)
mod3 = glm(trans_poly ~ age_mating_dom + diff_n_glt_patch + 
             age_mating_dom * diff_n_glt_patch, 
           data = subset, family = binomial)
mod4 = glm(trans_poly ~ age_mating_dom + diff_n_glt_patch, 
           data = subset, family = binomial)
mod5 = glm(trans_poly ~ age_mating_dom, 
           data = subset, family = binomial)
mod6 = glm(trans_poly ~ age_mating_dom + diff_n_glt_patch + sex_ratio_patch + diff_n_floaters_M +
             age_mating_dom:diff_n_floaters_M, 
           data = subset, family = binomial)

### STEPWISE SELECTION
# Using MASS
mod_mass = MASS::stepAIC(mod2, direction = "both", k = 2)

# Using StepReg
backward_model2 = StepReg::stepwise(formula = trans_poly ~ age_mating_dom + n_immigrants_M + n_emigrants +
                                     diff_n_floaters_M + diff_n_glt_patch + sex_ratio_patch + diff_sex_ratio_patch, 
                                   data = subset,
                                   type = "logit",
                                   strategy = "bidirection",
                                   metric = c("AIC","AICc"))
plot(backward_model, strategy = "bidirection", process = "detail")
# The (+)1 refers to original model with intercept being added, (+) indicates variables being added to the model while (-) means variables being removed from the model.
summary(backward_model$bidirection$AICc)
mod_stepreg = glm(trans_poly ~ diff_n_glt_patch , 
           data = subset, family = binomial)

# Model comparison
MuMIn::AICc(mod0, mod1, mod2, mod3, mod4, mod5, mod6,
            mod_mass, mod_stepreg) %>% dplyr::arrange(AICc)

# Summary
summary(mod_mass)
boxplot(subset$sex_ratio_patch ~ subset$trans_poly)
boxplot(subset$diff_n_glt_patch ~ subset$trans_poly)

# Validation
performance::check_overdispersion(mod_mass)
performance::r2(mod_mass)
