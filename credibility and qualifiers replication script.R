#### Replication script for An Immovable Object?: In-Group Qualifiers, 
#### Credibility, and Expert Claims on Punitive Sex Crime Policy

#### Setup Workspace ####

## Packages

library(tidyverse)
library(haven)
library(marginaleffects)

## Working Directory

setwd("PATH TO DATA")

#### Read in Data ####

d = read_sav("credibility and qualifiers replication data.sav") %>% as_factor()

#### Reduce Variables and Clean ####

## Condition Recodes

d = d %>%
  mutate(tx_professor = if_else(UML100a == "Professor", 1, 0),
         tx_pcso = if_else(UML100d == "people convicted of sex crimes", 1, 0),
         tx_q_expert = if_else(UML100e == "as an expert who has been involved in these issues for years", 1, 0),
         tx_q_father = if_else(UML100e == "as a father of two children", 1, 0),
         tx_q_famvic = if_else(UML100e == "as someone whose family member was harmed by this crime", 1, 0),
         tx_expert = factor(UML100a, levels = c("Police Chief", "Professor")),
         tx_offender = case_when(UML100d == "people convicted of drunk driving" ~ "Drunk Driving",
                                 UML100d == "people convicted of sex crimes" ~ "Sex Crimes") %>%
           factor(levels = c("Drunk Driving", "Sex Crimes")),
         tx_ingroup = case_when(UML100e == "as an expert who has been involved in these issues for years" ~
                                  "As an expert",
                                UML100e == "as a father of two children" ~ "As a father",
                                UML100e == "as someone whose family member was harmed by this crime" ~
                                  "As family of harmed") %>%
           factor(levels = c("As an expert", "As a father", "As family of harmed")),
         child18 = if_else(child18 == "Yes", 1, 0))

d %>%
  select(starts_with("tx_")) %>%
  summary()

d %>%
  count(tx_expert, tx_offender, tx_ingroup)

## Credibility dimensions

d = d %>%
  mutate(intelligent = as.numeric(UML101a),
         expert = as.numeric(UML101b),
         informed = as.numeric(UML101c),
         competent = as.numeric(UML101d),
         smart = as.numeric(UML101e),
         interests_heart = as.numeric(UML101f),
         not_slfcentered = as.numeric(UML101g),
         concerned_wme = as.numeric(UML101h),
         sensitive = as.numeric(UML101i),
         understanding = as.numeric(UML101j),
         honest = as.numeric(UML101k),
         trustworthy = as.numeric(UML101l),
         honorable = as.numeric(UML101m),
         ethical = as.numeric(UML101n),
         genuine = as.numeric(UML101o))

d %>%
  select(intelligent:genuine) %>%
  summary()

## Belief in Statement

d = d %>%
  mutate(belief = as.numeric(UML102))

### Reduce to Cleaned Variables

d = d %>%
  select(caseid, weight,
         starts_with("tx_"),
         intelligent:genuine,
         belief, child18) %>%
  mutate(tx_qualifier = case_when(tx_ingroup == "As an expert" ~ "As an\nExpert",
                                  tx_ingroup == "As a father" ~ "As a\nFather",
                                  tx_ingroup == "As family of harmed" ~ "As family\nof Harmed") %>%
           factor(levels = c("As an\nExpert", "As a\nFather",
                             "As family\nof Harmed")))

d = d %>% na.omit()

#### Analysis ####

### Manipulations

table(d$tx_expert) %>% prop.table()*100
table(d$tx_offender) %>% prop.table()*100
table(d$tx_ingroup) %>% prop.table()*100

### Subdimension Items

# Competence

mean(d$intelligent)
sd(d$intelligent)

mean(d$expert)
sd(d$expert)

mean(d$informed)
sd(d$informed)

mean(d$competent)
sd(d$competent)

mean(d$smart)
sd(d$smart)

# Goodwill

mean(d$interests_heart)
sd(d$interests_heart)

mean(d$not_slfcentered)
sd(d$not_slfcentered)

mean(d$concerned_wme)
sd(d$concerned_wme)

mean(d$sensitive)
sd(d$sensitive)

mean(d$understanding)
sd(d$understanding)

# Trustworthiness

mean(d$honest)
sd(d$honest)

mean(d$trustworthy)
sd(d$trustworthy)

mean(d$honorable)
sd(d$honorable)

mean(d$ethical)
sd(d$ethical)

mean(d$genuine)
sd(d$genuine)

# Belief

mean(d$belief)
sd(d$belief)

## Reliabilities

library(psych)

# Competence

x = d %>% 
  select(intelligent, expert, informed, competent, smart) %>%
  alpha()

x$total

# Goodwill

x = d %>% 
  select(not_slfcentered, interests_heart, concerned_wme, sensitive, understanding) %>%
  alpha()

x$total

# Trustworthiness

x = d %>% 
  select(honest, trustworthy, honorable, ethical, genuine) %>%
  alpha()

x$total

rm(x)

#### Bayesian CFA and SEM ####

library(lavaan)
library(blavaan)

# Clean variables

# Set priors

priors = dpriors(beta = "normal(0, 1)",
                 rho = "beta(4, 4)")

# Null model for comparison

null_build = '
intelligent ~~ intelligent
expert ~~ expert
informed ~~ informed
competent ~~ competent
smart ~~ smart
not_slfcentered ~~ not_slfcentered
interests_heart ~~ interests_heart
concerned_wme ~~ concerned_wme
sensitive ~~ sensitive
understanding ~~ understanding
honest ~~ honest
trustworthy ~~ trustworthy
honorable ~~ honorable
ethical ~~ ethical
genuine ~~ genuine

intelligent ~ 1
expert ~ 1
informed ~ 1
competent ~ 1
smart ~ 1
not_slfcentered ~ 1
interests_heart ~ 1
concerned_wme ~ 1
sensitive ~ 1
understanding ~ 1
honest ~ 1
trustworthy ~ 1
honorable ~ 1
ethical ~ 1
genuine ~ 1
'

cfa_null = bcfa(null_build,
                data = d,
                dp = priors,
                mcmcfile = TRUE,
                n.chains = 4, 
                bcontrol = list(cores = 4),
                seed = 434351)

# Credibility as a single factor

single_factor = '
# Latent Credibility Construct
credibility =~ intelligent + expert + informed + competent + smart + not_slfcentered + 
interests_heart + concerned_wme + sensitive + understanding + honest + 
trustworthy + honorable + ethical + genuine
'

cfa_single = bcfa(single_factor,
                  data = d,
                  dp = priors,
                  mcmcfile = TRUE,
                  n.chains = 4, 
                  bcontrol = list(cores = 4),
                  seed = 218742)

summary(cfa_single)
fitMeasures(cfa_single)
blavFitIndices(cfa_single, baseline.model = cfa_null)

# Credibility as three sub-dimensions

multi_factor = '
# Latent Credibility Construct
competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine
'

cfa_multi = bcfa(multi_factor,
                 data = d,
                 dp = priors,
                 mcmcfile = TRUE,
                 n.chains = 4, 
                 bcontrol = list(cores = 4),
                 seed = 657453)

summary(cfa_multi)
fitMeasures(cfa_multi)
blavFitIndices(cfa_multi, baseline.model = cfa_null)

# Credibility as second order factor

second_order = '
# Latent Constructs

competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine

credibility =~ competence + goodwill + trustworthiness
'

cfa_second = bcfa(second_order,
                  data = d,
                  dp = priors,
                  mcmcfile = TRUE,
                  n.chains = 4, 
                  bcontrol = list(cores = 4),
                  seed = 204527)

summary(cfa_second)
blavFitIndices(cfa_multi, baseline.model = cfa_null)

# Compare Fit

fitMeasures(cfa_single)
blavFitIndices(cfa_single, baseline.model = cfa_null)
fitMeasures(cfa_multi)
blavFitIndices(cfa_multi, baseline.model = cfa_null)
fitMeasures(cfa_second)
blavFitIndices(cfa_second, baseline.model = cfa_null)

#### Measurement Invariance Testing

## Expert

cfa_null = bcfa(null_build,
                data = d,
                dp = priors,
                group = "tx_expert",
                mcmcfile = TRUE,
                n.chains = 4, 
                bcontrol = list(cores = 4),
                seed = 434351)

config = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_expert",
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 992077)

weak = bcfa(second_order,
            data = d,
            dp = priors,
            group = "tx_expert",
            group.equal = "loadings",
            mcmcfile = TRUE,
            n.chains = 4, 
            bcontrol = list(cores = 4),
            seed = 204527)

strong = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_expert",
              group.equal = c("loadings", "intercepts"),
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 367321)

strict = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_expert",
              group.equal = c("loadings", "intercepts", "residuals"),
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 233076)

# Compare Fit

fitMeasures(config)
blavFitIndices(config, baseline.model = cfa_null)
fitMeasures(weak)
blavFitIndices(weak, baseline.model = cfa_null)
fitMeasures(strong)
blavFitIndices(strong, baseline.model = cfa_null)
fitMeasures(strict)
blavFitIndices(strict, baseline.model = cfa_null)

# Offender

cfa_null = bcfa(null_build,
                data = d,
                dp = priors,
                group = "tx_offender",
                mcmcfile = TRUE,
                n.chains = 4, 
                bcontrol = list(cores = 4),
                seed = 117539)

config = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_offender",
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 787300)

weak = bcfa(second_order,
            data = d,
            dp = priors,
            group = "tx_offender",
            group.equal = "loadings",
            mcmcfile = TRUE,
            n.chains = 4, 
            bcontrol = list(cores = 4),
            seed = 424532)

strong = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_offender",
              group.equal = c("loadings", "intercepts"),
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 472191)

strict = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_offender",
              group.equal = c("loadings", "intercepts", "residuals"),
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 477517)

# Compare Fit

fitMeasures(config)
blavFitIndices(config, baseline.model = cfa_null)
fitMeasures(weak)
blavFitIndices(weak, baseline.model = cfa_null)
fitMeasures(strong)
blavFitIndices(strong, baseline.model = cfa_null)
fitMeasures(strict)
blavFitIndices(strict, baseline.model = cfa_null)

# Qualifier

cfa_null = bcfa(null_build,
                data = d,
                dp = priors,
                group = "tx_ingroup",
                mcmcfile = TRUE,
                n.chains = 4, 
                bcontrol = list(cores = 4),
                seed = 730002)

config = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_ingroup",
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 276147)

weak = bcfa(second_order,
            data = d,
            dp = priors,
            group = "tx_ingroup",
            group.equal = "loadings",
            mcmcfile = TRUE,
            n.chains = 4, 
            bcontrol = list(cores = 4),
            seed = 203935)

strong = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_ingroup",
              group.equal = c("loadings", "intercepts"),
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 856756)

strict = bcfa(second_order,
              data = d,
              dp = priors,
              group = "tx_ingroup",
              group.equal = c("loadings", "intercepts", "residuals"),
              mcmcfile = TRUE,
              n.chains = 4, 
              bcontrol = list(cores = 4),
              seed = 241716)

# Compare Fit

fitMeasures(config)
blavFitIndices(config, baseline.model = cfa_null)
fitMeasures(weak)
blavFitIndices(weak, baseline.model = cfa_null)
fitMeasures(strong)
blavFitIndices(strong, baseline.model = cfa_null)
fitMeasures(strict)
blavFitIndices(strict, baseline.model = cfa_null)

### Main Effects SEM

# Null for Comparison

null_build = '
intelligent ~~ intelligent
expert ~~ expert
informed ~~ informed
competent ~~ competent
smart ~~ smart
not_slfcentered ~~ not_slfcentered
interests_heart ~~ interests_heart
concerned_wme ~~ concerned_wme
sensitive ~~ sensitive
understanding ~~ understanding
honest ~~ honest
trustworthy ~~ trustworthy
honorable ~~ honorable
ethical ~~ ethical
genuine ~~ genuine
belief ~~ belief
tx_professor ~~ tx_professor
tx_pcso ~~ tx_pcso
tx_q_father ~~ tx_q_father
tx_q_famvic ~~ tx_q_famvic

intelligent ~ 1
expert ~ 1
informed ~ 1
competent ~ 1
smart ~ 1
not_slfcentered ~ 1
interests_heart ~ 1
concerned_wme ~ 1
sensitive ~ 1
understanding ~ 1
honest ~ 1
trustworthy ~ 1
honorable ~ 1
ethical ~ 1
genuine ~ 1

belief ~ 1
tx_professor ~ 1
tx_pcso ~ 1
tx_q_father ~ 1
tx_q_famvic ~ 1
'

cfa_null = bcfa(null_build,
                data = d,
                dp = priors,
                mcmcfile = TRUE,
                n.chains = 4, 
                bcontrol = list(cores = 4),
                seed = 969136)

main_sem = '
# Latent Constructs

competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine

credibility =~ competence + goodwill + trustworthiness

# Regressions

credibility ~ tx_professor + tx_pcso + tx_q_father + tx_q_famvic
belief ~ credibility + tx_professor + tx_pcso + tx_q_father + tx_q_famvic
'

main_effects_fit = bsem(main_sem, 
                        data = d, 
                        dp = priors,
                        mcmcfile = TRUE,
                        n.chains = 4, 
                        bcontrol = list(cores = 4),
                        seed = 763827)

summary(main_effects_fit, standardized = TRUE)

standardizedPosterior(main_effects_fit, type = "std.lv") %>%
  as_tibble() %>%
  select(matches("[A-Za-z]+~[A-Za-z]+")) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi()

fitMeasures(main_effects_fit)
blavFitIndices(main_effects_fit, baseline.model = cfa_null)

# Include Indirect Effects 

ind_model = '
# Latent Constructs

competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine

credibility =~ competence + goodwill + trustworthiness

# Regressions

credibility ~ a1 * tx_professor + a2 * tx_pcso + a3 * tx_q_father + a4 * tx_q_famvic
belief ~ b1 * credibility + c1 * tx_professor + c2 * tx_pcso + c3 * tx_q_father + c4 * tx_q_famvic

# Indirect effects

profCredbelief := a1 * b1
pcsoCredbelief := a2 * b1
fatherCredbelief := a3 * b1
famvicCredbelief := a4 * b1

# Total Effects

total_profbelief := c1 + (a1 * b1)
total_pcsobelief := c2 + (a2 * b1)
total_fatherbelief := c3 + (a3 * b1)
total_famvicrehab := c4 + (a4 * b1)
'

ind_fit = bsem(ind_model, 
               data = d, 
               dp = priors,
               mcmcfile = TRUE,
               n.chains = 4, 
               bcontrol = list(cores = 4),
               seed = 915707)

summary(ind_fit, standardized = TRUE)

# Regressions

standardizedPosterior(ind_fit, type = "std.lv") %>%
  as_tibble() %>%
  select(matches("[A-Za-z]+~[A-Za-z]+")) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi()

# Indirect Effects

standardizedPosterior(ind_fit, type = "std.lv") %>%
  as_tibble() %>%
  select(contains(":=")) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi()

### Mediated Moderation 

constrained_model = '
# Latent Constructs

competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine

credibility =~ competence + goodwill + trustworthiness

# Regressions

credibility ~ a1 * tx_professor + a2 * tx_pcso
belief ~ b1 * credibility + c1 * tx_professor + c2 * tx_pcso

# Indirect effects

profCredbelief := a1 * b1
pcsoCredbelief := a2 * b1

# Total Effects

# Total Effects

total_profbelief := c1 + (a1 * b1)
total_pcsobelief := c2 + (a2 * b1)
'

constrained_model = '
# Latent Constructs

competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine

credibility =~ competence + goodwill + trustworthiness

# Regressions

credibility ~ c(a1, a1, a1) * tx_professor + c(a2, a2, a2) * tx_pcso
belief ~ b1 * credibility + c(c1, c1, c1) * tx_professor + c(c2, c2, c2) * tx_pcso

# Indirect effects

profCredbelief := c(a1, a1, a1) * b1
pcsoCredbelief := c(a2, a2, a2) * b1

# Total Effects

total_profbelief := c(c1, c1, c1) + (c(a1, a1, a1) * b1)
total_pcsobelief := c(c2, c2, c2) + (c(a2, a2, a2) * b1)
'

unconstrained_model = '
# Latent Constructs

competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine

credibility =~ competence + goodwill + trustworthiness

# Regressions

credibility ~ c(a1_1, a1_2, a1_3) * tx_professor + c(a2_1, a2_2, a2_3) * tx_pcso
belief ~ b1 * credibility + c(c1_1, c1_2, c1_3) * tx_professor +c(c2_1, c2_2, c2_3) * tx_pcso

# Indirect effects

profCredbelief := c(a1_1, a1_2, a1_3) * b1
pcsoCredbelief := c(a2_1, a2_2, a2_3) * b1

# Total effects 

total_profbelief := c(c1_1, c1_2, c1_3) + (c(a1_1, a1_2, a1_3) * b1)
total_pcsobelief := c(c2_1, c2_2, c2_3) + (c(a2_1, a2_2, a2_3) * b1)
'

b_constrained = bsem(constrained_model, 
                     data = d, 
                     group = "tx_ingroup",
                     dp = priors,
                     mcmcfile = TRUE,
                     n.chains = 4, 
                     bcontrol = list(cores = 4),
                     seed = 157987)

b_unconstrained = bsem(unconstrained_model, 
                       data = d, 
                       group = "tx_ingroup",
                       dp = priors,
                       mcmcfile = TRUE,
                       n.chains = 4, 
                       bcontrol = list(cores = 4),
                       seed = 591249)

summary(b_constrained, standardized = TRUE)
summary(b_unconstrained, standardized = TRUE)

blavFitIndices(b_constrained, baseline.model = cfa_null)
blavFitIndices(b_unconstrained, baseline.model = cfa_null)

fitMeasures(b_constrained)
fitMeasures(b_unconstrained)

# Regressions

standardizedPosterior(b_constrained, type = "std.lv") %>%
  as_tibble() %>%
  select(matches("[A-Za-z]+~[A-Za-z]+")) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi()

standardizedPosterior(b_constrained, type = "std.lv") %>%
  as_tibble() %>%
  select(matches("[A-Za-z]+~[A-Za-z]+")) %>%
  mutate(ProfCredBelief = `credibility~tx_professor.g2` * `belief~credibility.g2`,
         icsoCredBelief = `credibility~tx_pcso.g2` * `belief~credibility.g2`) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi()

standardizedPosterior(b_unconstrained, type = "std.lv") %>%
  as_tibble() %>%
  select(matches("[A-Za-z]+~[A-Za-z]+")) %>%
  mutate(ProfCredBelief_g1 = `credibility~tx_professor.g1` * `belief~credibility.g1`,
         icsoCredBelief_g1 = `credibility~tx_pcso.g1` * `belief~credibility.g1`,
         ProfCredBelief_g2 = `credibility~tx_professor.g2` * `belief~credibility.g2`,
         icsoCredBelief_g2 = `credibility~tx_pcso.g2` * `belief~credibility.g2`,
         ProfCredBelief_g3 = `credibility~tx_professor.g3` * `belief~credibility.g3`,
         icsoCredBelief_g3 = `credibility~tx_pcso.g3` * `belief~credibility.g3`) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi() %>%
  print(n = nrow(.))

est = standardizedPosterior(b_unconstrained, type = "std.lv") %>%
  as_tibble() %>%
  select(matches("[A-Za-z]+~[A-Za-z]+")) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi()

### Supplemental Analysis - Additional moderation of having minor children

d = d %>%
  mutate(tx_fatherXchildren =  tx_q_father * child18,
         tx_famvicXchildren = tx_q_famvic * child18,
         tx_qual_child = factor(paste(tx_ingroup, child18, sep = "--")))

main_sem = '
# Latent Constructs

competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine

credibility =~ competence + goodwill + trustworthiness

# Regressions

credibility ~ tx_professor + tx_pcso + tx_q_father + tx_q_famvic + child18 + tx_fatherXchildren + tx_famvicXchildren
belief ~ credibility + tx_professor + tx_pcso + tx_q_father + tx_q_famvic + child18 + tx_fatherXchildren + tx_famvicXchildren
'

main_effects_fit = bsem(main_sem, 
                        data = d, 
                        dp = priors,
                        mcmcfile = TRUE,
                        n.chains = 4, 
                        bcontrol = list(cores = 4),
                        seed = 763827)

summary(main_effects_fit, standardized = TRUE)

standardizedPosterior(main_effects_fit, type = "std.lv") %>%
  as_tibble() %>%
  select(matches("[A-Za-z]+~[A-Za-z]+")) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi()

### Mediated Moderation

unconstrained_model = '
# Latent Constructs

competence =~ intelligent + expert + informed + competent + smart
goodwill =~ not_slfcentered + interests_heart + concerned_wme + sensitive + understanding
trustworthiness =~ honest + trustworthy + honorable + ethical + genuine

credibility =~ competence + goodwill + trustworthiness

# Regressions

credibility ~ c(a1_1, a1_2, a1_3, a1_4, a1_5, a1_6) * tx_professor + c(a2_1, a2_2, a2_3, a2_4, a2_5, a2_6) * tx_pcso
belief ~ b1 * credibility + c(c1_1, c1_2, c1_3, c1_4, c1_5, c1_6) * tx_professor + c(c2_1, c2_2, c2_3, c2_4, c2_5, c2_6) * tx_pcso

# Indirect effects

profCredbelief := c(a1_1, a1_2, a1_3, a1_4, a1_5, a1_6) * b1
pcsoCredbelief := c(a2_1, a2_2, a2_3, a2_4, a2_5, a2_6) * b1

# Total effects 

total_profbelief := c(c1_1, c1_2, c1_3, c1_4, c1_5, c1_6) + (c(a1_1, a1_2, a1_3, a1_4, a1_5, a1_6) * b1)
total_pcsobelief := c(c2_1, c2_2, c2_3, c2_4, c2_5, c2_6) + (c(a2_1, a2_2, a2_3, a2_4, a2_5, a2_6) * b1)
'

b_unconstrained = bsem(unconstrained_model, 
                       data = d, 
                       group = "tx_qual_child",
                       dp = priors,
                       mcmcfile = TRUE,
                       n.chains = 4, 
                       bcontrol = list(cores = 4),
                       seed = 591249)

summary(b_unconstrained, standardized = TRUE)

est = standardizedPosterior(b_unconstrained, type = "std.lv") %>%
  as_tibble() %>%
  select(matches("[A-Za-z]+~[A-Za-z]+")) %>%
  mutate(ProfCredBelief.g1 = `credibility~tx_professor.g1` * `belief~credibility.g1`,
         icsoCredBelief.g1 = `credibility~tx_pcso.g1` * `belief~credibility.g1`,
         ProfCredBelief.g2 = `credibility~tx_professor.g2` * `belief~credibility.g2`,
         icsoCredBelief.g2 = `credibility~tx_pcso.g2` * `belief~credibility.g2`,
         ProfCredBelief.g3 = `credibility~tx_professor.g3` * `belief~credibility.g3`,
         icsoCredBelief.g3 = `credibility~tx_pcso.g3` * `belief~credibility.g3`,
         ProfCredBelief.g4 = `credibility~tx_professor.g4` * `belief~credibility.g4`,
         icsoCredBelief.g4 = `credibility~tx_pcso.g4` * `belief~credibility.g4`,
         ProfCredBelief.g5 = `credibility~tx_professor.g5` * `belief~credibility.g5`,
         icsoCredBelief.g5 = `credibility~tx_pcso.g5` * `belief~credibility.g5`,
         ProfCredBelief.g6 = `credibility~tx_professor.g6` * `belief~credibility.g6`,
         icsoCredBelief.g6 = `credibility~tx_pcso.g6` * `belief~credibility.g6`) %>%
  gather("parameter") %>%
  group_by(parameter) %>%
  tidybayes::mean_qi()

est = est %>%
  mutate(qualifier = case_when((str_detect(parameter, "g1") | 
                        str_detect(parameter, "g2")) ~ "As a father...",
                        (str_detect(parameter, "g3") | 
                           str_detect(parameter, "g4")) ~ "As an expert...",
                        (str_detect(parameter, "g5") | 
                           str_detect(parameter, "g6")) ~ "As family\nof victim...") %>%
           factor(levels = c("As an expert...", "As a father...", "As family\nof victim...")),
         child18 = case_when((str_detect(parameter, "g2") |
           str_detect(parameter, "g4") |
           str_detect(parameter, "g6")) ~ "Minor children at home",
           (str_detect(parameter, "g1") |
              str_detect(parameter, "g3") |
              str_detect(parameter, "g5") ~ "No minor children")) %>%
           factor(levels = c("No minor children", "Minor children at home")),
         parameter_group = str_remove(parameter, "\\..*$"),
         outcome = case_when(str_detect(parameter, "credibility") ~ "Credibility",
                             str_detect(parameter, "belief") ~ "Belief",
                             str_detect(parameter, "icsoCredBelief") ~ "Indirect -\nICSO to Belief",
                             str_detect(parameter, "ProfCredBelief") ~ "Indirect -\nProfessor to Belief"),
         comparison = case_when(str_detect(parameter, "pcso") ~ "Sex Crimes vs.\nDrunk Driving",
                                str_detect(parameter, "professor") ~ "Professor vs.\nPolice Chief"))

est %>%
  filter(!is.na(comparison)) %>%
  ggplot(aes(x = qualifier, y = value, color = child18)) +
  geom_pointrange(aes(ymin = .lower, ymax = .upper), position = position_dodge(0.5)) +
  geom_hline(yintercept = 0, linetype = 2, color = "black") +
  labs(x = "In-Group Qualifier",
       y = "Posterior Mean (Z)") +
  facet_grid(cols = vars(comparison), rows = vars(outcome)) +
  theme_classic() +
  theme(axis.text = element_text(color = "black", size = 14),
        axis.title = element_text(size = 18),
        title = element_text(size = 14),
        strip.text = element_text(size = 18, face = "bold"))

library(svglite)
ggsave("Minor Child Moderation.svg", width = 6.5, height = 6.5, units = "in")
