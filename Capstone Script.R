library(tidyverse)
library(broom)
library(performance)
library(gt)
library(psych)
library(patchwork)
library(janitor)
library(ggthemes)
library(ggeffects)
library(interactions)
library(emmeans)
library(ggsignif)

#Use new visualizations and try EDA of age within role/country

#Use thesis/Transcult. Psych/data viz/Youssef for intro
#Different samples and education in limitations, but counter with Youssef corroborating my T&T results and Tyler's data corroborating my Canada results. 
#Do I need to effects code excluding T&T?
#Discussion to include whether my T&T item-level performance lines up with Youssef's. 

#loading data
Complete_ADHD_Knowledge <- read_csv("./Complete_ADHD_Knowledge.csv", na = "NA")

#Data cleaning
Complete_ADHD_Knowledge <- Complete_ADHD_Knowledge |>   #removing people who didn't answer anything
  filter(Knowledge_Total > 0) |>                        #no participants genuinely got nothing correct
  filter(!is.na(Age))

n_original <- nrow(Complete_ADHD_Knowledge)

#converting categorical variables from character to factors
Complete_ADHD_Knowledge <- Complete_ADHD_Knowledge |> 
  mutate(
    Gender = as_factor(Gender) |> 
      fct_relevel(c("Female", "Male", "Other Gender")),
    Role = as_factor(Role) |> 
      fct_relevel(c("parent", "teacher")),
    Country_Residence = as_factor(Country_Residence) |> 
      fct_infreq()
  )

#Removing countries with n < 20 for each role
#Complete_Knowledge_high_n <- Complete_ADHD_Knowledge |> 
  #group_by(Country_Residence) |> 
  #filter(!(Role %in% "teacher" & sum(Role %in% "teacher") < 20),
     #    !(Role %in% "parent"  & sum(Role %in% "parent")  < 20)) |> 
 #ungroup()

#Using total n >= 20 instead because parents and teachers modeled together. 

Complete_Knowledge_high_n <- Complete_ADHD_Knowledge |>
  filter(n() >= 20, .by = Country_Residence) |>
  droplevels()     #remember why droplevels() is important

n <- nrow(Complete_Knowledge_high_n)
grand_mean <- mean(Complete_Knowledge_high_n$Knowledge_Corr_Percent, na.rm = TRUE)


#inspection
glimpse(Complete_Knowledge_high_n)
str(Complete_Knowledge_high_n)

#Descriptives
describe(Complete_Knowledge_high_n)

#Age has impossibly low values
describe(Complete_Knowledge_high_n$Age)
table(Complete_Knowledge_high_n$Age)

#One person entered Age as 5. Assuming they meant 50...
Complete_Knowledge_high_n <- Complete_Knowledge_high_n |> 
  mutate(
    Age = case_when(
      Age == 5 ~ 50,
      .default = Age)
    )         #could have used if_else too

table(Complete_Knowledge_high_n$Age)
describe(Complete_Knowledge_high_n$Age)


#Creating centered age variable
Complete_Knowledge_high_n <- Complete_Knowledge_high_n |> 
  mutate(Age_centered = Age - mean(Age, na.rm = TRUE)) |> 
  relocate(Age_centered, .after = Age)

#*******************DESCRIPTIVES***************************
#Put before EDA
#Descriptives table
descriptives <- Complete_Knowledge_high_n |>
  summarise(
    across(
      c(Knowledge_Corr_Percent, Age),
      list(mean = \(x) mean(x, na.rm = TRUE),
           sd   = \(x) sd(x, na.rm = TRUE),
           min  = \(x) min(x, na.rm = TRUE),
           max  = \(x) max(x, na.rm = TRUE))) #Age had missing values so needed to include na.rm
  )|>
  pivot_longer(
    everything(),
    names_to = c("variable", ".value"),
    names_pattern = "(.*)_(.*)"   #My names had "_"'s in them so names_sep couldn't work
  )
#Don't think I need table for this. Can report knowledge mean, sd, min/max in-line. 

descriptives |>
  gt() |>
  fmt_number(columns = where(is.numeric), decimals = 2)

#Demographics Table
#Clean up: add column totals at end, fix labels, bring mean and sd together
roles <- Complete_Knowledge_high_n |>
  count(Country_Residence, Role) |>
  pivot_wider(names_from = Role, values_from = n, values_fill = 0) 

ages <- Complete_Knowledge_high_n |>
  group_by(Country_Residence) |>
  summarise(n       = n(),
            avg_age = mean(Age, na.rm = TRUE),
            sd_age  = sd(Age, na.rm = TRUE))  

demos <- left_join(roles, ages, by = "Country_Residence")

demos_tab <- gt(demos)

demos_tab

#***********************EDA**************************
#Distributions
hist(Complete_Knowledge_high_n$Age)   #looks fairly symmetric
hist(Complete_Knowledge_high_n$Knowledge_Corr_Percent)
hist(Complete_Knowledge_high_n$Age_centered)

#Outcome/Knowledge_Corr_Percent Histogram
ggplot(Complete_Knowledge_high_n, aes(x = Knowledge_Corr_Percent)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 8,
    fill = "#669BBC",
    color = "white",
    alpha = 0.8
  ) +
  geom_density(
    linewidth = 0.9,
    color = "#9A3038"
  ) +
  labs(
    x = "ADHD Knowledge Scores (%age)",
    y = "Density"
  ) +
  theme_minimal(base_size = 12)

#Relationships between predictors and outcome
Complete_Knowledge_high_n |> 
  ggplot(aes(x = Age_centered, y = Knowledge_Corr_Percent)) +
  geom_jitter() +
  geom_smooth() +         #Doesn't appear to have any relationship
  theme_minimal()

#Clean up axes on reporting plots
#Checking subgroups for possible Age/Knowledge relationships
Complete_Knowledge_high_n |>
  filter(Role == "parent") |> 
  ggplot(aes(x = Age, y = Knowledge_Corr_Percent)) +
  geom_jitter() +
  geom_smooth() +
  theme_minimal()

Complete_Knowledge_high_n |>
  filter(Role == "teacher") |> 
  ggplot(aes(x = Age, y = Knowledge_Corr_Percent)) +
  geom_jitter() +
  geom_smooth() +
  theme_minimal()
#use ggeffects to show as one plot side-by-side

#Narrative: No clear relationship between age and ADHD knowledge within role, continuing to explore within country.

#Gauging Age/Knowledge within Country
Complete_Knowledge_high_n |>
  ggplot(aes(x = Age, y = Knowledge_Corr_Percent)) +
  geom_jitter() +
  geom_smooth() +
  facet_wrap(~Country_Residence) +
  theme_minimal()
#Narrative: Different shapes/directions across countries, so possible moderating effect of country on age/knowledge relationship. 
#Not main focus of study but will consider during model comparison and/or exploratory analyses. 

#Knowledge/Role
Complete_Knowledge_high_n |> 
  ggplot(aes(x = Role, y = Knowledge_Corr_Percent)) +
  geom_boxplot() +
  geom_signif(comparisons = list(levels(factor(Complete_Knowledge_high_n$Role))),
              test = "t.test",
              map_signif_level = TRUE,
              tip_length = 0) +
  theme_minimal()


#Knowledge/Country
#Prepping stars for one-sample t-test for each country against the grand mean
stars <- Complete_Knowledge_high_n |>
  group_by(Country_Residence) |>
  summarise(p = t.test(Knowledge_Corr_Percent, mu = grand_mean)$p.value) |>
  mutate(label = case_when(p < .001 ~ "***",
                           p < .01  ~ "**",
                           p < .05  ~ "*",
                           TRUE     ~ ""))

Complete_Knowledge_high_n |> 
  ggplot(aes(x = fct_reorder(Country_Residence, Knowledge_Corr_Percent), y = Knowledge_Corr_Percent)) +
  geom_violin() +
  geom_jitter(alpha = 0.3, height = 0) +
  geom_hline(yintercept = grand_mean, linetype = "dashed", linewidth = .75, colour = "grey50") +
  geom_text(data = stars, aes(x = Country_Residence, y = 95, label = label),
            inherit.aes = FALSE, size = 5) +
  labs(x = NULL, y = "Knowledge (% correct)") +
  theme_minimal() 

#looks better without coord_flip but need to make sure that x-labs are clear
#add captions about asterisks and signif tests used in EDA. 

#Important patterns (ADAPT TO THESE DATA!!)


#Your discussion should consider whether the relationships appear approximately linear, whether
#there are unusual observations, and whether the exploratory results are consistent with your
#expectations.
#From visual inspection of the scatterplots with fitted regression lines, the relationships 
#with overall rating and the individual predictors appear relatively linear.
#In each of the three scatterplots, observations seem randomly dispersed above and below the fitted regression lines. 
#The relationship between overall rating and handling of complaints appears to be 
#the strongest, as observations tend to cluster closely around the line of best fit, whereas the relationships raises and learning show more scatter. 
#There were no particularly unusual observations.
#These exploratory results are consistent with *a priori* expectations as all predictors should have a positive relationship with overall rating. 




#*********************************MODELS***************************************

#Start with Country so that all models can be nested. Modify intro to suit. 

#Part 2: Specify competing regression models

#2.1 Develop your predictions
#see Notability

#2.2 Specification of nested models
#We fit an intercept-only model and four increasingly complex substantive models.
#A sixth model was also fitted to determine whether a simpler model was more parsimonious than the best fitting, more complex model.  

# | Model | Formula | Research rationale |
#  |:--|:--|:--|
#  | M0: Null | `knowledge ~ 1` | Baseline model |
#  | M1: Age | `knowledge ~ age` | Knowledge varies with age |
#  | M2: Age + Role | `knowledge ~ age + role` | Role explains additional variation |
#  | M3: Expanded | `knowledge ~ age + role + country` | Country explains additional variation |
#  | M4: Age × Country + Role | `knowledge ~ role + age * country` | The relationship between age and knowledge differs across countries |
#  | M5: Age² × Country + Role | `knowledge ~ role + (age + I(age^2)) * country` | The relationship between age and knowledge is curvilinear and differs across countries |
#  | M6: Role + Country | `knowledge ~ role + country` | Country and role explain variation without age |

#******************************************NEW ORDERING OF MODELS***************************
#Effect-coding objects
countries <- levels(Complete_Knowledge_high_n$Country_Residence)
eff <- contr.sum(length(countries))
colnames(eff) <- countries[-length(countries)]   # name the columns

#null
mod0 <- lm(Knowledge_Corr_Percent ~1, 
           data = Complete_Knowledge_high_n)

#Country
mod1 <- lm(Knowledge_Corr_Percent ~ Country_Residence, 
           data = Complete_Knowledge_high_n,
           contrasts = list(Country_Residence = eff))

#Country + Role
mod2 <- lm(Knowledge_Corr_Percent ~ Role + Country_Residence, 
           data = Complete_Knowledge_high_n,
           contrasts = list(Country_Residence = eff))

#Country + Role + Age
mod3 <- lm(Knowledge_Corr_Percent ~ Age_centered + Role + Country_Residence, 
           data = Complete_Knowledge_high_n,
           contrasts = list(Country_Residence = eff))

#Country + Role + Age + Country*Age
mod4 <- lm(Knowledge_Corr_Percent ~ Age_centered + Role + Country_Residence + Country_Residence*Age_centered,
           data = Complete_Knowledge_high_n,
           contrasts = list(Country_Residence = eff))

#Country + Role + Age + Country*Age + Country*Age2
mod5 <- lm(Knowledge_Corr_Percent ~ Role + I(Age_centered^2) + Country_Residence + Country_Residence*Age_centered + Country_Residence*I(Age_centered^2),
           data = Complete_Knowledge_high_n,
           contrasts = list(Country_Residence = eff))

lapply(list(mod0, mod1, mod2, mod3, mod4, mod5), summary)

mod_comps <- anova(mod0, mod1, mod2, mod3, mod4, mod5)
performance_comparison <- compare_performance(mod0, mod1, mod2, mod3, mod4, mod5, rank = TRUE)


mod_comps <- mod_comps |>
  select(Res.Df, Df, F, `Pr(>F)`) |>
  rename(
    Residual.df = Res.Df,
    Nested.Df = Df,
    Nested.F.stat = F,
    Nested.p.value = `Pr(>F)`
  )


#glances
glance0 <- glance(mod0)
glance1 <- glance(mod1)
glance2 <- glance(mod2)
glance3 <- glance(mod3)
glance4 <- glance(mod4)
glance5 <- glance(mod5)

#Combining glances into dataframe
mods <- c("M0: Null",
          "M1: Country",
          "M2: Country + Role",
          "M3: Country + Role + Age",
          "M4: Country:Age + Role",
          "M5: Country:Age² + Role"
          )

glances <- rbind(glance0, 
                 glance1, 
                 glance2, 
                 glance3, 
                 glance4, 
                 glance5) |> 
  cbind(Model = mods) |> 
  relocate(Model)


#get Brazil back in estimates tables?
#review effects coding process
#nb find out if compare_performance is viable alternative for reporting. 

#Do mod2 as substantive and mod4 as exploratory analyses


#Exploring mod4
et <- emtrends(mod4, ~ Country_Residence, var = "Age_centered")
holm_interact <-  test(et, adjust = "holm")

#the holm-corrected p-values aren't significant, add to model-choice justification but displaying figure of uncorrected estimates with 95%CIs

as.data.frame(et) |>
  ggplot(aes(x = Age_centered.trend,
             y = reorder(Country_Residence, Age_centered.trend))) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = lower.CL, xmax = upper.CL)) +
  labs(x = "Age slope (knowledge % per year)", y = NULL) +
  theme_minimal()

#Because of diffuse effect of interaction in mod4 and strong BIC of mod6, mod6 was provisionally selected as it was the most parsimonious, 
#with [] explanatory [power] and best addresses the primary research question. 

#***********************************Diagnostics***************************
check_model(mod2)
#Explain plots. Overall, seems like model meets assumptions. 


#***********************reporting on selected model***********************

mod2_coefficients <- tidy(
  mod2,
  conf.int = TRUE,
  conf.level = 0.95) |> 
  mutate(term = term |> 
           str_remove("Country_Residence") |> 
           str_replace("Roleteacher", "Role: Teacher") |> 
           str_replace("\\(Intercept\\)", "Intercept")
           )

mod2_coefficients |>
  select(
    term,
    estimate,
    std.error,
    conf.low,
    conf.high,
    p.value
  ) |>
  gt() |>
  cols_label(
    term = "Predictor",
    estimate = "Estimate",
    std.error = "SE",
    conf.low = "95% CI lower",
    conf.high = "95% CI upper",
    p.value = "p"
  ) |>
  fmt_number(
    columns = c(
      estimate,
      std.error,
      conf.low,
      conf.high
    ),
    decimals = 3
  ) |>
  fmt(
    columns = p.value,
    fns = function(x) {
      ifelse(
        x < .001,
        "< .001",
        sprintf("%.3f", x)
      )
    }
  )

#Overall performance of selected model
performance_comparison |>
  filter(Name == "mod2") |> 
  mutate(Name = "M2: Country + Role") |> 
  select(
    Name,
    R2,
    R2_adjusted,
    RMSE
  ) |>
  gt() |>
  cols_label(
    Name = "Model",
    R2 = "R²",
    R2_adjusted = "Adjusted R²",
    RMSE = "RMSE"
  ) |>
  fmt(
    columns = c(R2, R2_adjusted),
    fns = \(x) sub("^0", "", sprintf("%.3f", x))
  ) |>
  fmt_number(
    columns = RMSE,
    decimals = 3
  )

#***********************Supplementary/Exploratory Analyses********************

#Visualizing the uncorrected, significant interactions from mod4

dat <- Complete_Knowledge_high_n
role_level <- levels(factor(dat$Role))[1]   # or whichever Role you want

p <- interact_plot(mod4, pred = Age_centered, modx = Country_Residence,
                   modx.values = c("Trinidad & Tobago", "U.S.", "South Africa", "Portugal"),
                   at = list(Role = role_level)) +
  theme_minimal()

# predictions for every country, then averaged = the "average country" line
nd <- expand.grid(
  Age_centered      = seq(min(dat$Age_centered, na.rm = TRUE),
                          max(dat$Age_centered, na.rm = TRUE), length.out = 100),
  Country_Residence = levels(factor(dat$Country_Residence)),
  Role              = role_level
)
nd$pred <- predict(mod4, newdata = nd)
avg <- aggregate(pred ~ Age_centered, data = nd, FUN = mean)

p + geom_line(data = avg, aes(x = Age_centered, y = pred),
              inherit.aes = FALSE, linetype = "dashed", colour = "black")

#***************************Discussion************************************
#Consider from Claude: On a 26-item test, an RMSE of 15.2% is about 4 items (0.152 × 26 = 3.9). 
#A typical respondent's predicted score is off by about 4 correct answers.
#The same conversion for the other numbers:
  
#  % points	Items (of 26)
#RMSE, M6	15.2	≈ 3.9
#RMSE, null (SD of scores)	17.4	≈ 4.5
#Teacher advantage	5.1	≈ 1.3
#Trinidad & Tobago vs. grand mean	−16.0	≈ −4.2

#So the model brings prediction error down from about 4.5 to 4 items. Teachers get roughly one more 
#item right than the other role, and Trinidad & Tobago's gap from the grand mean is about 4 items.

#Item counts make the effects much easier for readers to picture. For example, you could write that 
#"teachers answered approximately one additional item correctly (b = 5.08 percentage points)."

#In general, flesh-out results and their implications, limitations and future research that includes supplementary analyses. 
