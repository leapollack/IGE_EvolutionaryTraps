library(tidyr)
library(dplyr)
library(ggplot2)
library(brms)
library(tidybayes)
library(tidyr)
library(dplyr)
library(purrr)
library(patchwork)
library("bayestestR")

library(readr)
ige <- read_csv("~/AllTrials_cleaned.csv")

#### Offspring Models and Figure S2####

# females only

ige <- ige %>% 
  mutate(total_trapped = f_trapped + m_trapped,
         total_offspring = f_offspring + m_offspring)

ige_24 <- ige %>%
  filter(Time_check == "24 hr")%>%
  mutate(total_trapped = f_trapped + m_trapped,
         total_offspring = f_offspring + m_offspring)

m_offspring_f24hr_zinf <- brm(data = ige_24, 
                              family = zero_inflated_negbinomial(),
                              total_offspring ~ f_trapped + (1|Male_genotype) + (1|Female_genotype) + (1| Date_Julian),
                              iter = 5000, warmup = 1000, chains = 3, cores = future::availableCores(), 
                              control = list(adapt_delta = 0.9999999, max_treedepth = 19))

# plot conditional effects
ige_24 %>% 
  ggplot(aes(x = f_trapped, y = total_offspring))+
  theme_bw() +
  geom_point()+
  xlab("Total Flies Trapped After 24 Hours")+
  ylab("Total Offspring Eclosed")+
  theme(axis.line = element_line(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank()) +
  geom_smooth(method=lm)


p <- conditional_effects(m_offspring_f24hr_zinf) %>% plot(print = FALSE)
fig3a <- p$f_trapped$data %>%
  ggplot(aes(x = f_trapped)) +
  geom_line(aes(y = estimate__)) +
  geom_ribbon(aes(ymin = lower__, ymax = upper__), alpha = 0.2) +
  geom_point(data = ige_24, aes(y = total_offspring))+
  xlab("Total Females Trapped After 24 Hours")+
  ylab("Total Offspring Eclosed")+
  theme(axis.line = element_line(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank())

# males only

m_offspring_m24hr_zinf <- brm(data = ige_24, 
                              family = zero_inflated_negbinomial(),
                              total_offspring ~ m_trapped + (1|Male_genotype) + (1|Female_genotype) + (1| Date_Julian),
                              iter = 5000, warmup = 1000, chains = 3, cores = future::availableCores(), 
                              control = list(adapt_delta = 0.9999999, max_treedepth = 19))

m_offspring_m24hr_zinf

# plot conditional effects

p <- conditional_effects(m_offspring_m24hr_zinf) %>% plot(print = FALSE)
fig3b <- p$m_trapped$data %>%
  ggplot(aes(x = m_trapped)) +
  geom_line(aes(y = estimate__)) +
  geom_ribbon(aes(ymin = lower__, ymax = upper__), alpha = 0.2) +
  geom_point(data = ige_24, aes(y = total_offspring))+
  xlab("Total Males Trapped After 24 Hours")+
  ylab("")+
  theme(axis.line = element_line(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank())

# use patchwork to make figure S2

fig3a + fig3b + plot_layout(guides = "collect") + plot_annotation(tag_levels = 'a')

#### Raw Trial Data By Genotype - Figures 2, 3, and S3####

# figure 3 plots

fig2d <-ige %>% 
  filter(Time_check == "24 hr") %>% 
  ggplot(aes(x = Female_genotype, y = f_trapped))+
  theme_bw() +
  xlab("Female Genotype")+
  ylab("Total Trapped 24 hours")+
  geom_boxplot()

fig2c <-ige %>% 
  filter(Time_check == "3 hr") %>% 
  ggplot(aes(x = Female_genotype, y = f_trapped))+
  theme_bw()+
  xlab("Female Genotype")+
  ylab("Total Trapped 3 hours")+
  geom_boxplot()

fig2b <-ige %>% 
  filter(Time_check == "2 hr") %>% 
  ggplot(aes(x = Female_genotype, y = f_trapped))+
  theme_bw()+
  xlab("")+
  ylab("Total Trapped 2 hours")+
  geom_boxplot()

fig2a <-ige %>% 
  filter(Time_check == "1 hr") %>% 
  ggplot(aes(x = Female_genotype, y = f_trapped))+
  theme_bw()+
  xlab("")+
  ylab("Total Trapped 1 hour")+
  geom_boxplot()

# use patchwork to make figure 3

fig2a + fig2b + fig2c + fig2d + plot_layout(guides = "collect") + plot_annotation(tag_levels = 'a')

# figure 2 plots

fig1d <-ige %>% 
  filter(Time_check == "24 hr") %>% 
  ggplot(aes(x = Male_genotype, y = m_trapped))+
  theme_bw() +
  xlab("Male Genotype")+
  ylab("Total Trapped 24 hours")+
  geom_boxplot()

fig1c <-ige %>% 
  filter(Time_check == "3 hr") %>% 
  ggplot(aes(x = Male_genotype, y = m_trapped))+
  theme_bw()+
  xlab("Male Genotype")+
  ylab("Total Trapped 3 hours")+
  geom_boxplot()

fig1b <-ige %>% 
  filter(Time_check == "2 hr") %>% 
  ggplot(aes(x = Male_genotype, y = m_trapped))+
  theme_bw()+
  xlab("")+
  ylab("Total Trapped 2 hours")+
  geom_boxplot()

fig1a <-ige %>% 
  filter(Time_check == "1 hr") %>% 
  ggplot(aes(x = Male_genotype, y = m_trapped))+
  theme_bw()+
  xlab("")+
  ylab("Total Trapped 1 hour")+
  geom_boxplot()

# use patchwork to make figure 2

fig1a + fig1b + fig1c + fig1d + plot_layout(guides = "collect") + plot_annotation(tag_levels = 'a')

# plot of raw data - IGE in time point hour 2 - Figure S3

figS2 <-ige %>% 
  filter(Time_check == "2 hr") %>% 
  ggplot(aes(x = Male_genotype, y = f_trapped))+
  theme_bw()+
  xlab("Male Partner Genotype")+
  ylab("Total Females Trapped 2 hours")+
  geom_boxplot()

figS2

#### Example calculation: 24 hour for Total Female Trapped model and inference ####

ige_24 <- ige %>% 
  filter(Time_check == "24 hr")%>%
  mutate(Total_trapped = rowSums(across(c(f_trapped, m_trapped))),
         f_ratio_trapped = f_trapped/5)

# as a binomial
ige_m2<- brm(data = ige_24, 
             family = binomial(),
             f_trapped|trials(5) ~ 1 + Trap_side + (1|Male_genotype) + (1|Female_genotype) +  (1|Male_genotype:Female_genotype) + (1| Date_Julian), 
             iter = 5000, warmup = 1000, chains = 3, cores = future::availableCores(), 
             control = list(adapt_delta = 0.9999999, max_treedepth = 19))

# extract medians of the posterior distribution for variance components (instead of the default means)
bayestestR::point_estimate(ige_m2,centrality="median",effects=c("random"))


# compute variance "explained"
# steps:
# Residual variance for the model - calculated from draws from the posterior
# For a standard binomial-logit model (as fit by brms with family = binomial()) 
# the residual variance is distribution-specific, not estimated from data
# Its value is always pi^2 / 3

ndraws <- posterior::ndraws(as_draws_df(ige_m2))
resvar <- rep(pi^2 / 3, ndraws)
median_hdci(resvar)

# proportion of variance for just the random effects
library(posterior)
library(dplyr)
library(tidybayes)

# Extract relevant posterior draws as a data frame
draws <- posterior::as_draws_df(ige_m2, variable = c(
  "sd_Male_genotype__Intercept",
  "sd_Female_genotype__Intercept",
  "sd_Male_genotype:Female_genotype__Intercept",
  "sd_Date_Julian__Intercept"))

variables <- posterior::variables(ige_m2)
print(variables)

# Calculate variance for each random effect per draw
draws <- draws %>%
  mutate(
    var_male = `sd_Male_genotype__Intercept`^2,
    var_female = `sd_Female_genotype__Intercept`^2,
    var_interaction = `sd_Male_genotype:Female_genotype__Intercept`^2,
    var_date = `sd_Date_Julian__Intercept`^2,
    var_total_re = var_male + var_female + var_interaction + var_date,
    resvar = pi^2 / 3,
    var_total = var_total_re + resvar,
    prop_var_re = var_total_re / var_total
  )

# Summarize the posterior for the proportion explained by random effects
tidybayes::median_hdci(draws$prop_var_re)

# prop_var_re is the posterior for the proportion of variance from (all) random effects.

# calculating proportion total variance including both residual variance and random effects
# steps:
# take the residual variance for each draw that we calculated before
# add it as a column, prior to adding total_var with mutate()
# then calculate total_var per row
# then mutate(across()) all columns to be .x/total_var to get proportion of total_var
# then do median_hdi of all cols

# Extract draws and convert to tibble to avoid metadata loss warning
draws <- posterior::as_draws_df(ige_m2, variable = c(
  "sd_Male_genotype__Intercept",
  "sd_Female_genotype__Intercept",
  "sd_Male_genotype:Female_genotype__Intercept",
  "sd_Date_Julian__Intercept")) %>% as_tibble()

# Calculate variance for each random effect
draws <- draws %>%
  mutate(
    var_male = `sd_Male_genotype__Intercept`^2,
    var_female = `sd_Female_genotype__Intercept`^2,
    var_interaction = `sd_Male_genotype:Female_genotype__Intercept`^2,
    var_date = `sd_Date_Julian__Intercept`^2,
    # Add residual variance (constant pi^2 / 3 for binomial logit)
    resvar = pi^2 / 3) %>%
  # Calculate total variance per draw
  mutate(
    total_var = var_male + var_female + var_interaction + var_date + resvar) %>%
  # Calculate proportion of total variance for each component
  mutate(across(
      c(var_male, var_female, var_interaction, var_date, resvar),
      ~ .x / total_var,
      .names = "prop_{.col}"))

# Summarize posterior for proportion of variance components
props <- draws %>%
  select(starts_with("prop_")) %>%
  summarise(across(everything(), ~ median_hdci(.x, .width = 0.95)))

print(props)

# Reshape and unpack the median_hdci results
props_long <- props %>%
       pivot_longer(everything(), names_to = "component", values_to = "summary") %>%
       unnest_wider(summary)

props_long %>%
  select(component, median = y, lower = ymin, upper = ymax) %>%
  print()

#### permutation approach for Total Female Trapped model and inference  ---------------

n_permutations <- 1000
null_dist_median <- list(
  var_male = numeric(n_permutations),
  var_female = numeric(n_permutations),
  var_interaction = numeric(n_permutations),
  var_date = numeric(n_permutations))

model_issues <- list(
  n_divergent = rep(NA_real_, n_permutations),
  n_maxtreedepth = rep(NA_real_, n_permutations)
)

# Original medians from real model posterior (pre-calculated)
real_medians <- list(
  var_male = median(draws$var_male),
  var_female = median(draws$var_female),
  var_interaction = median(draws$var_interaction),
  var_date = median(draws$var_date))

for (i in seq_len(n_permutations)) {
  # Shuffle male and female genotype pairing within julian date to preserve structure
  permuted_data <- ige_24 %>%
    group_by(Date_Julian) %>%
    mutate(
      Male_genotype = sample(Male_genotype),
      Female_genotype = sample(Female_genotype)) %>%
    ungroup()
  
  permuted_model <- update(ige_m2,
                           newdata = permuted_data,
                           recompile = FALSE,
                           iter = 10000, warmup = 3000, chains = 4, cores = future::availableCores(),
                           control = list(adapt_delta = 0.9999999, max_treedepth = 19))
  
  # Extract NUTS diagnostic information
  nuts_diag <- nuts_params(permuted_model)
  
  # Count divergent transitions
  model_issues$n_divergent[i] <- sum(nuts_diag$divergent__)
  
  # Count maximum treedepth exceeded
  model_issues$n_maxtreedepth[1] <- sum(nuts_diag$treedepth__ >= nuts_diag$max_treedepth__)
  
  # Extract variance components for random effects from posterior draws of permuted model
  perm_draws <- as_draws_df(permuted_model, variable = c(
    "sd_Male_genotype__Intercept",
    "sd_Female_genotype__Intercept",
    "sd_Male_genotype:Female_genotype__Intercept",
    "sd_Date_Julian__Intercept")) %>%
    mutate(
      var_male = `sd_Male_genotype__Intercept`^2,
      var_female = `sd_Female_genotype__Intercept`^2,
      var_interaction = `sd_Male_genotype:Female_genotype__Intercept`^2,
      var_date = `sd_Date_Julian__Intercept`^2)
  
  # Store median of each variance component for this permutation
  null_dist_median$var_male[i] <- median(perm_draws$var_male)
  null_dist_median$var_female[i] <- median(perm_draws$var_female)
  null_dist_median$var_interaction[i] <- median(perm_draws$var_interaction)
  null_dist_median$var_date[i] <- median(perm_draws$var_date)
  
  print(paste("Permutation", i, "completed"))
}

# Calculate p values as proportion of null medians >= real data median
p_values <- sapply(names(null_dist_median), function(vc) {
  mean(null_dist_median[[vc]] >= real_medians[[vc]])
})

print(p_values)

#### Example calculation: 24 hour -- Total Male Trapped model and inference ####

# as a binomial
ige_m3<- brm(data = ige_24, 
             family = binomial(),
             m_trapped|trials(5) ~ 1 + Trap_side + (1|Male_genotype) + (1|Female_genotype) +  (1|Male_genotype:Female_genotype) + (1| Date_Julian), 
             iter = 5000, warmup = 1000, chains = 3, cores = future::availableCores(), 
             control = list(adapt_delta = 0.9999999, max_treedepth = 19))

# extract medians of the posterior distribution for variance components (instead of the default means)
bayestestR::point_estimate(ige_m3,centrality="median",effects=c("random"))

# compute variance "explained"
# steps:
# Residual variance for the model - calculated from draws from the posterior
# For a standard binomial-logit model (as fit by brms with family = binomial()) 
# the residual variance is distribution-specific, not estimated from data
# Its value is always pi^2 / 3

ndraws <- posterior::ndraws(as_draws_df(ige_m3))
resvar <- rep(pi^2 / 3, ndraws)
median_hdci(resvar)

# proportion of variance for just the random effects
library(posterior)
library(dplyr)
library(tidybayes)

# Extract relevant posterior draws as a data frame
draws_m <- posterior::as_draws_df(ige_m3, variable = c(
  "sd_Male_genotype__Intercept",
  "sd_Female_genotype__Intercept",
  "sd_Male_genotype:Female_genotype__Intercept",
  "sd_Date_Julian__Intercept"))

variables_m <- posterior::variables(ige_m3)
print(variables_m)

# Calculate variance for each random effect per draw
draws_m <- draws_m %>%
  mutate(
    var_male = `sd_Male_genotype__Intercept`^2,
    var_female = `sd_Female_genotype__Intercept`^2,
    var_interaction = `sd_Male_genotype:Female_genotype__Intercept`^2,
    var_date = `sd_Date_Julian__Intercept`^2,
    var_total_re = var_male + var_female + var_interaction + var_date,
    resvar = pi^2 / 3,
    var_total = var_total_re + resvar,
    prop_var_re = var_total_re / var_total
  )

# Summarize the posterior for the proportion explained by random effects
tidybayes::median_hdci(draws_m$prop_var_re)

# prop_var_re is the posterior for the proportion of variance from (all) random effects.

# calculating proportion total variance including both residual variance and random effects
# steps:
# take the residual variance for each draw that we calculated before
# add it as a column, prior to adding total_var with mutate()
# then calculate total_var per row
# then mutate(across()) all columns to be .x/total_var to get proportion of total_var
# then do median_hdi of all cols

# Extract draws and convert to tibble to avoid metadata loss warning
draws_m <- posterior::as_draws_df(ige_m3, variable = c(
  "sd_Male_genotype__Intercept",
  "sd_Female_genotype__Intercept",
  "sd_Male_genotype:Female_genotype__Intercept",
  "sd_Date_Julian__Intercept")) %>% as_tibble()

# Calculate variance for each random effect
draws_m <- draws_m %>%
  mutate(
    var_male = `sd_Male_genotype__Intercept`^2,
    var_female = `sd_Female_genotype__Intercept`^2,
    var_interaction = `sd_Male_genotype:Female_genotype__Intercept`^2,
    var_date = `sd_Date_Julian__Intercept`^2,
    # Add residual variance (constant pi^2 / 3 for binomial logit)
    resvar = pi^2 / 3) %>%
  # Calculate total variance per draw
  mutate(
    total_var = var_male + var_female + var_interaction + var_date + resvar) %>%
  # Calculate proportion of total variance for each component
  mutate(across(
    c(var_male, var_female, var_interaction, var_date, resvar),
    ~ .x / total_var,
    .names = "prop_{.col}"))

# Summarize posterior for proportion of variance components
props_m <- draws_m %>%
  select(starts_with("prop_")) %>%
  summarise(across(everything(), ~ median_hdci(.x, .width = 0.95)))

print(props_m)

# Reshape and unpack the median_hdci results
props_long_m <- props_m %>%
  pivot_longer(everything(), names_to = "component", values_to = "summary") %>%
  unnest_wider(summary)

props_long_m %>%
  select(component, median = y, lower = ymin, upper = ymax) %>%
  print()

####permutation approach -- Total Male Trapped model and inference ---------------

n_permutations <- 1000
null_dist_median_m <- list(
  var_male = numeric(n_permutations),
  var_female = numeric(n_permutations),
  var_interaction = numeric(n_permutations),
  var_date = numeric(n_permutations))

model_issues_m <- list(
  n_divergent = rep(NA_real_, n_permutations),
  n_maxtreedepth = rep(NA_real_, n_permutations)
)

# Original medians from real model posterior (pre-calculated)
real_medians_m <- list(
  var_male = median(draws_m$var_male),
  var_female = median(draws_m$var_female),
  var_interaction = median(draws_m$var_interaction),
  var_date = median(draws_m$var_date))

for (i in seq_len(n_permutations)) {
  # Shuffle male and female genotype pairing within julian date to preserve structure
  permuted_data_m <- ige_24 %>%
    group_by(Date_Julian) %>%
    mutate(
      Male_genotype = sample(Male_genotype),
      Female_genotype = sample(Female_genotype)) %>%
    ungroup()
  
  permuted_model_m <- update(ige_m3,
                           newdata = permuted_data_m,
                           recompile = FALSE,
                           iter = 10000, warmup = 3000, chains = 4, cores = future::availableCores(),
                           control = list(adapt_delta = 0.9999999, max_treedepth = 19))
  
  # Extract NUTS diagnostic information
  nuts_diag_m <- nuts_params(permuted_model_m)
  
  # Count divergent transitions
  model_issues_m$n_divergent[i] <- sum(nuts_diag_m$divergent__)
  
  # Count maximum treedepth exceeded
  model_issues_m$n_maxtreedepth[1] <- sum(nuts_diag_m$treedepth__ >= nuts_diag_m$max_treedepth__)
  
  # Extract variance components for random effects from posterior draws of permuted model
  perm_draws_m <- as_draws_df(permuted_model_m, variable = c(
    "sd_Male_genotype__Intercept",
    "sd_Female_genotype__Intercept",
    "sd_Male_genotype:Female_genotype__Intercept",
    "sd_Date_Julian__Intercept")) %>%
    mutate(
      var_male = `sd_Male_genotype__Intercept`^2,
      var_female = `sd_Female_genotype__Intercept`^2,
      var_interaction = `sd_Male_genotype:Female_genotype__Intercept`^2,
      var_date = `sd_Date_Julian__Intercept`^2)
  
  # Store median of each variance component for this permutation
  null_dist_median_m$var_male[i] <- median(perm_draws_m$var_male)
  null_dist_median_m$var_female[i] <- median(perm_draws_m$var_female)
  null_dist_median_m$var_interaction[i] <- median(perm_draws_m$var_interaction)
  null_dist_median_m$var_date[i] <- median(perm_draws_m$var_date)
  
  print(paste("Permutation", i, "completed"))
}

# Calculate p values as proportion of null medians >= real data median
p_values_m <- sapply(names(null_dist_median_m), function(vc) {
  mean(null_dist_median_m[[vc]] >= real_medians_m[[vc]])
})

print(p_values_m)