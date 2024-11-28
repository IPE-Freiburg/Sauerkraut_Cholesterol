
# power calculation with simr: see https://besjournals.onlinelibrary.wiley.com/doi/full/10.1111/2041-210X.12504

library(lme4)
library(simr)


# data preparation --------------------------------------------------------
# run the data preparation code from the '4 - models.qmd' document



# model estimation --------------------------------------------------------
# split the intervention variable in separate binary variables to
# define separate effects in the power calculation
dat_model <- dat_model %>% 
  mutate(intervention_isFresh = case_when(intervention == "Fresh" ~ "yes",
                                          TRUE                    ~ "no"),
         intervention_isPast  = case_when(intervention == "Pasteurized" ~ "yes",
                                          TRUE                          ~ "no"),
         intervention_isFresh = factor(intervention_isFresh, levels = c("no", "yes")),
         intervention_isPast  = factor(intervention_isPast,  levels = c("no", "yes")))

# check that this dummy coding works
# gam(ldl_c ~ intervention, data = dat_model) %>%
# # gam(ldl_c ~ intervention_isFresh + intervention_isPast, data = dat_model) %>% 
#   summary()
# -> yes!


# model estimation
model <- lmer(ldl_c ~ intervention_isFresh + intervention_isPast +
                phase + gender + age_centered50 + bmi_centered25 + (1|participant_id),
              data = dat_model)



# power calculation -------------------------------------------------------
# central test:   fresh intervention effect
# assumed effect: -5 (based on Choi et al., 2023, https://pubmed.ncbi.nlm.nih.gov/23444963/)
fixef(model)["intervention_isFreshyes"] <- -5

# run the power calculation
powerSim(model, seed = 2024, nsim = 1000)
# -> 86%
