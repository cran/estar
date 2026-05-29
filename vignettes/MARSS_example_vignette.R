## checking out what MARSS can do
library(estar)
library(MARSS)
library(tidyverse)

# vignette examples
## calculate z-scores of abundances
aquacommz_allscen.ldf <- aquacomm_fgps %>%
  dplyr::filter(time >= 1 , time <= 28) %>%
  dplyr::mutate_at(vars(herb, detr_herb, carn, omni, detr),
                   ~if_else(. == 0, log(. + 0.001), log(.))) %>%
  ungroup() %>%
  group_by(., repli) %>%
  dplyr::mutate_at(vars(herb, detr_herb, carn, omni, detr),
                   ~MARSS::zscore(.)) %>%
  dplyr::mutate(across(c(herb, detr_herb, carn, omni, detr),
                       ~dplyr::na_if(., 0))) %>%
  tidyr::pivot_longer(cols = c(herb, detr_herb, carn, omni, detr),
                      names_to = "fgp",
                      values_to = "abund_z")

## summarize abunds over replicates
aquacommz_allscen.summldf <- aquacommz_allscen.ldf %>%
  dplyr::group_by(time, treat, fgp) %>%
  dplyr::summarize(abundz_mu = mean (abund_z),
                   abundz_sd = sd(abund_z)) %>%
  dplyr::ungroup()
#> `summarise()` has grouped output by 'time', 'treat'. You can override using the
#> `.groups` argument.

## convert into time-series matrix
aquacommz_allscen.summmxls <- aquacommz_allscen.summldf %>%
  dplyr::select(time, treat, fgp, abundz_mu) %>%
  split(.$treat) %>%
  purrr::map(~ dplyr::select(., time, fgp, abundz_mu) %>%
               unique() %>%
               tidyr::pivot_wider(id_cols = fgp,
                                  names_from = time, values_from = "abundz_mu",
                                  names_prefix = "time ") %>%
               tibble::column_to_rownames(var = "fgp") %>%
               as.matrix())

## 5 groups
### no observation error variance: 0 reps (summarized data), 5 gps
R_05 <- matrix(list(0), 5, 5)

aquacommz_allscen.marssls <- aquacommz_allscen.summmxls %>%
  purrr::map(~ MARSS(.,
                     list(B = "unconstrained",
                          U = "zero", A = "zero",
                          Z = "identity", ## Z_I5 could also have been provided here
                          Q = "diagonal and equal",
                          R = R_05,
                          tinitx = 1),
                     method = "BFGS"))

class(aquacommz_allscen.marssls)
length(aquacommz_allscen.marssls)  # 5; so it applies it to each element in summxls


# extract B from the fitted model
aquacomm.Bls <- aquacommz_allscen.marssls %>%
  purrr::map(~estar::extractB(.,
                              states_names = c("Herbivores", "DetHerbivores", "Carnivores", "Omnivores", "Detrivores")))

aquacomm.Bls

# and now calculate the reactivity (and other Jacobian metrics that require B)
aquacomm.Bls %>%
  purrr::map(estar::reactivity)


# Coefs
Coefs_Qdeq <- aquacommz_allscen.marssls %>%
  purrr::map(~coef(.))
Coefs_Qdeq

# 2. A model w structure Q = diag and unequal --------------------------------------------------

aquacommz_allscen.m.QdUneq <- aquacommz_allscen.summmxls %>%
  purrr::map(~ MARSS(.,
                     list(B = "unconstrained",
                          U = "zero", A = "zero",
                          Z = "identity", ## Z_I5 could also have been provided here
                          Q = "diagonal and unequal",
                          R = R_05,
                          tinitx = 0),
                     method = "BFGS"))
# this call definitely takes much longer...

aquacommz_allscen.m.QdUneq
# extract B from the fitted model
aquacomm.Bls.QdUneq <- aquacommz_allscen.m.QdUneq %>%
  purrr::map(~estar::extractB(.,
                              states_names = c("Herbivores", "DetHerbivores", "Carnivores", "Omnivores", "Detrivores")))

aquacomm.Bls.QdUneq


# check AIC for two diff. models
aquacomm.AIC.QdUneq <- aquacommz_allscen.m.QdUneq %>%
  purrr::map(~AIC(.))
aquacomm.AIC <- aquacommz_allscen.marssls %>%
  purrr::map(~AIC(.))
aquacomm.AIC.QdUneq # the unequal one is much better! Compare the reactivity
aquacomm.AIC

aquacomm.Bls.QdUneq %>%
  purrr::map(estar::reactivity)


# 3. A model w structure Q = equalvarcov --------------------------------------------------
# this structure does not fit as the model is specified in
# a way where initial structure contradicts the assumptions
Vinit <- matrix(c(1, 0.2, 0.2, 0.2, 0.2,
                  0.2, 1, 0.2, 0.2, 0.2,
                  0.2, 0.2, 1, 0.2, 0.2,
                  0.2, 0.2, 0.2, 1, 0.2,
                  0.2, 0.2, 0.2, 0.2, 1), 5, 5)
aquacommz_allscen.m.Qeqvcv <- aquacommz_allscen.summmxls %>%
  purrr::map(~ MARSS(.,
                     list(B = "unconstrained",
                          U = "zero", A = "zero",
                          Z = "identity", ## Z_I5 could also have been provided here
                          Q = "equalvarcov",
                          R = R_05,
                          tinitx = 1,
                          V0 = Vinit, x0 = matrix(c(1, 1.1, 1.2, 0.9, 1.3), 5, 1)),
                     method = "BFGS"))
# this call definitely takes much longer...


# 4. Model with Q all unconstrained ---------------------------------------
aquacommz_allscen.m.Qunc <- aquacommz_allscen.summmxls %>%
  purrr::map(~ MARSS(.,
                     list(B = "unconstrained",
                          U = "zero", A = "zero",
                          Z = "identity", ## Z_I5 could also have been provided here
                          Q = "unconstrained",
                          R = R_05,
                          tinitx = 1),
                     method = "BFGS"))


aquacommz_allscen.m.Qunc
# extract B from the fitted model
aquacomm.Bls.Qunc <- aquacommz_allscen.m.Qunc %>%
  purrr::map(~estar::extractB(.,
                              states_names = c("Herbivores", "DetHerbivores", "Carnivores", "Omnivores", "Detrivores")))

aquacomm.Bls.Qunc


# check AIC for two diff. models
aquacomm.AIC.Qunc <- aquacommz_allscen.m.Qunc %>%
  purrr::map(~AIC(.))
aquacomm.AIC.QdUneq # the unequal one is much better! Compare the reactivity
aquacomm.AIC
aquacomm.AIC.Qunc # has even better fit according to the AIC compared
# to the simpler structures

aquacomm.Bls.Qunc %>%
  purrr::map(estar::reactivity)

Coefs_Qunc <- aquacommz_allscen.m.Qunc %>%
  purrr::map(~coef(.))
Coefs_Qunc


# 5. Model w R non0 and Q diag equal --------------------------------------
# this one will take longer to evaluate
aquacommz_allscen.RDiagE_QDiagE <- aquacommz_allscen.summmxls %>%
  purrr::map(~ MARSS(.,
                     list(B = "unconstrained",
                          U = "zero", A = "zero",
                          Z = "identity",
                          Q = "diagonal and equal",
                          R = "diagonal and equal",
                          tinitx = 1),
                     method = "BFGS"))

class(aquacommz_allscen.RDiagE_QDiagE)
length(aquacommz_allscen.RDiagE_QDiagE)


# extract B from the fitted model
aquacomm.Bl_Q_R_DEq <- aquacommz_allscen.RDiagE_QDiagE %>%
  purrr::map(~estar::extractB(.,
                              states_names = c("Herbivores", "DetHerbivores", "Carnivores", "Omnivores", "Detrivores")))

aquacomm.Bl_Q_R_DEq

# and now calculate the reactivity (and other Jacobian metrics that require B)
aquacomm.Bl_Q_R_DEq %>%
  purrr::map(estar::reactivity)


# Coefs
Coefs_Q_R_DEq <- aquacommz_allscen.RDiagE_QDiagE %>%
  purrr::map(~coef(.))
Coefs_Q_R_DEq

# check AIC for two diff. models
aquacomm.AIC.Q_R_DEq <- aquacommz_allscen.RDiagE_QDiagE %>%
  purrr::map(~AIC(.))
aquacomm.AIC.QdUneq # the unequal one is much better! Compare the reactivity
aquacomm.AIC
aquacomm.AIC.Qunc # has even better fit according to the AIC compared
# to the simpler structures

