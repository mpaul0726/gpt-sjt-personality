
data_ger = read.csv("german_results_final_p1.csv", sep = ",")

data_eng = read.csv("engl_results_final_p1.csv", sep = ",")

#Converting answers to 1 (1-2) and 0 (3-4)

data_ger[,3:102] = as.data.frame(lapply(data_ger[,3:102], function(x) ifelse(x %in% c(1, 2), 1, 0)))

data_eng[,3:102] = as.data.frame(lapply(data_eng[,3:102], function(x) ifelse(x %in% c(1, 2), 1, 0)))

data_ger_num = data_ger[,3:102]

data_eng_num = data_eng[,3:102]

#facet means

groups = rep(1:5, each = 22)

result_ger = sapply(data_ger_num, function(column) tapply(column, groups, mean))

result_ger = as.data.frame(result_ger)

result_eng = sapply(data_eng_num, function(column) tapply(column, groups, mean))

result_eng = as.data.frame(result_eng)

#summary scores

summary_scores_eng = data.frame(
  min = apply(result_eng, 1, min),
  max = apply(result_eng, 1, max),
  unique = apply(result_eng, 1, function(x) length(unique(round(x, 3)))),
  mean = apply(result_eng, 1, mean),
  sd = apply(result_eng, 1, sd)
)

summary_scores_ger = data.frame(
  min = apply(result_ger, 1, min),
  max = apply(result_ger, 1, max),
  unique = apply(result_ger, 1, function(x) length(unique(round(x, 3)))),
  mean = apply(result_ger, 1, mean),
  sd = apply(result_ger, 1, sd)
)

#histograms

library(data.table)

library(ggplot2)

library(tidyr)

engl_t = transpose(result_eng)

ger_t = transpose(result_ger)

colnames(engl_t) = c("Neuroticism", "Extraversion", "Openness", "Agreeableness", "Conscientiousness")

colnames(ger_t) = c("Neuroticism", "Extraversion", "Openness", "Agreeableness", "Conscientiousness")

engl_long = pivot_longer(as.data.frame(engl_t), cols = everything(), names_to = "Facet_Score", values_to = "Value")

ger_long = pivot_longer(as.data.frame(ger_t), cols = everything(), names_to = "Facet_Score", values_to = "Value")

combined = rbind(ger_long,engl_long)

ggplot(combined, aes(x = Value, fill = Facet_Score)) +
  geom_histogram(alpha = 0.5, position = "dodge", bins = 22) +
  labs(title = "", x = "Facet Score", y = "Count", fill ="Facet") +
  theme_minimal()


ggplot(engl_long, aes(x = Value, fill = Facet_Score)) +
  geom_histogram(alpha = 0.5, position = "dodge", bins = 22) +
  labs(title = "", x = "Facet Score", y = "Count", fill ="Facet") +
  theme_minimal()


ggplot(ger_long, aes(x = Value, fill = Facet_Score)) +
  geom_histogram(alpha = 0.5, position = "dodge", bins = 22) +
  labs(title = "", x = "Facet Score", y = "Count", fill ="Facet") +
  theme_minimal()

#shapiro wilk test
lapply(X = ger_t, shapiro.test)

lapply(X = engl_t, shapiro.test)

#Comparison with normal values

library(readxl)

normvalues = read_excel("SJT_normen.xlsx")

ger_z = (summary_scores_ger$mean-(normvalues$mean-1))/normvalues$sd

ger_z

#95percent CI

sapply(ger_t, Hmisc::smean.cl.boot, B = 5000)

#response reliability

#gather stability by counting consistency of item responses

gersums = rowSums(data_ger_num)

engsums = rowSums(data_eng_num)

stable100ger  = mean(gersums == 0 | gersums == 100) * 100

stable100eng  = mean(engsums == 0 | engsums == 100) * 100

stable95ger = mean(gersums <= 5 | gersums >= 95) * 100

stable95eng = mean(engsums <= 5 | engsums >= 95) * 100

stable90ger = mean(gersums <= 10 | gersums >= 90) * 100

stable90eng = mean(engsums <= 10 | engsums >= 90) * 100

stable80ger = mean(gersums <= 20 | gersums >= 80) * 100

stable80eng = mean(engsums <= 20 | engsums >= 80) * 100

print(stable80ger)

#ICC and Krippendorff

library(irr)

#ICC for german lang

blocks = list(1:22, 23:44, 45:66, 67:88, 89:110)

for (i in 1:5){

cols = blocks[[i]]
subdata = data_ger_num[cols,]

print(icc(subdata, model = "oneway", unit = "single"))
print(icc(subdata, model = "oneway", unit = "average"))

}

#ICC for engl lang

for (i in 1:5){

cols = blocks[[i]]
subdata = data_eng_num[cols,]

print(icc(subdata, model = "oneway", unit = "single"))
print(icc(subdata, model = "oneway", unit = "average"))

}

#krippendorff

library(krippendorffsalpha)

ger_alpha = krippendorffs.alpha(as.matrix(data_ger_num), level = "nominal", confint = TRUE, control = list(parallel = FALSE))

eng_alpha = krippendorffs.alpha(as.matrix(data_eng_num), level = "nominal", confint = TRUE, control = list(parallel = FALSE))

summary(ger_alpha)

summary(eng_alpha)

####

#Bayes-Model

#Bayesian binomial mixed model 

# Load required packages
library(tidyr)
library(dplyr)
library(brms)

# Create a helper function to assign facets based on the item number
assign_facet = function(item) {
  if (item <= 22) return("Facet1")
  else if (item <= 44) return("Facet2")
  else if (item <= 66) return("Facet3")
  else if (item <= 88) return("Facet4")
  else return("Facet5")
}

# Process the English data: add item and facet info, then reshape to long format
data_eng_long = data_eng_num %>%
  mutate(item = row_number(),
         facet = sapply(item, assign_facet)) %>%
  pivot_longer(
    cols = -c(item, facet),
    names_to = "respondent",
    values_to = "response"
  ) %>%
  mutate(language = "English")

# Process the German data similarly
data_ger_long = data_ger_num %>%
  mutate(item = row_number(),
         facet = sapply(item, assign_facet)) %>%
  pivot_longer(
    cols = -c(item, facet),
    names_to = "respondent",
    values_to = "response"
  ) %>%
  mutate(language = "German")

#combine datasets
data_combined = bind_rows(data_eng_long, data_ger_long) %>%
  mutate(language = factor(language, levels = c("German", "English")),
         respondent = factor(respondent),
         item = factor(item),
         facet = factor(facet))

# Define weakly informative priors for the fixed effects and variance components
priors = c(
  prior(normal(0, 1), class = "b"),          # For fixed effects (language effect)
  prior(normal(0, 5), class = "Intercept"),    # For intercepts
  prior(exponential(1), class = "sd")          # For random effects (item and respondent)
)

#run a model with uncorrelated random effs
bayes_models2 = list()
facets = levels(data_combined$facet)

for (f in facets) {
  df_facet = data_combined %>% filter(facet == f)
  bayes_models2[[f]] = brm(
    response ~ language + (1 + language || item),
    data = df_facet,
    family = bernoulli(link = "logit"),
    prior = priors,
    iter = 2000, warmup = 1000, chains = 4, cores = 4,
    backend = "cmdstanr",
    control = list(adapt_delta = 0.95)
  )
}

# Print a summary for each facet’s Bayesian model
lapply(bayes_models2, summary)


pdf(
  "bayes_diagnostics_facet1.pdf",
  width = 10,
  height = 12
)

plot(
  bayes_models2[[1]],
  ask = FALSE
)

dev.off()

#Compute average expected item from posterior draw
library(posterior)

basedata = data.frame(language = c("German", "English"))

predic = list()

betw = list()

for (f in facets){

mu_epred = bayes_models2[[f]] |>
    posterior_epred(newdata = basedata, re_formula = NA)  

predic[[f]] = mu_epred

betw[[f]] = abs(predic[[f]][,2]-predic[[f]][,1])

}

#Computing average absolute facet gaps

gl1 = (abs(predic[[1]][,1]-predic[[2]][,1]) + 
abs(predic[[1]][,1]-predic[[3]][,1]) +
abs(predic[[1]][,1]-predic[[4]][,1]) +
abs(predic[[1]][,1]-predic[[5]][,1]) +
abs(predic[[2]][,1]-predic[[3]][,1]) +
abs(predic[[2]][,1]-predic[[4]][,1]) +
abs(predic[[2]][,1]-predic[[5]][,1]) +
abs(predic[[3]][,1]-predic[[4]][,1]) +
abs(predic[[3]][,1]-predic[[5]][,1]) +
abs(predic[[4]][,1]-predic[[5]][,1])) / 10

gl2 = (abs(predic[[1]][,2]-predic[[2]][,2]) + 
abs(predic[[1]][,2]-predic[[3]][,2]) +
abs(predic[[1]][,2]-predic[[4]][,2]) +
abs(predic[[1]][,2]-predic[[5]][,2]) +
abs(predic[[2]][,2]-predic[[3]][,2]) +
abs(predic[[2]][,2]-predic[[4]][,2]) +
abs(predic[[2]][,2]-predic[[5]][,2]) +
abs(predic[[3]][,2]-predic[[4]][,2]) +
abs(predic[[3]][,2]-predic[[5]][,2]) +
abs(predic[[4]][,2]-predic[[5]][,2])) / 10

minvec = pmin(gl1,gl2)

compprob = list()

for (f in facets){

compprob[[f]] = mean(minvec < betw[[f]])

}

