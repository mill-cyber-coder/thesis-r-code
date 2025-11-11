install.packages(c(
  "haven",       # read SPSS .sav
  "dplyr",       # data wrangling
  "tidyr",       # reshaping
  "stringr",     # string helpers
  "skimr",       # quick data overview
  "psych",       # reliability, scale scoring
  "sjlabelled",  # read SPSS labels/values
  "ggplot2",     # basic plots
  "GGally",      # ggpairs
  "corrplot",     # correlation plots
  "readxl", # read excel files
  "readr", #parse numbers
  "forcats",
  "scales",
  "knitr"
))


library(haven)
library(dplyr)
library(skimr)
library(sjlabelled)
library(stringr)
library(readxl)
library(readr)
library(ggplot2)
library(psych)
library(tidyr)
library(forcats)
library(scales)
library(knitr)


# data and file path
dat3 <- read_sav("ATTARI-12 - Study 1 - All data.sav")



# MAPPING  ------------------------------------------------------

match_col <- function(df, target_name) {
  ix <- which(tolower(names(df)) == tolower(target_name))
  if (length(ix) == 1) names(df)[ix] else NA_character_
}

to_num <- function(x) {
  if (is.null(x)) return(NA_real_)
  if (is.character(x)) suppressWarnings(as.numeric(x)) else as.numeric(x)
}

item_map <- tibble::tribble(
  ~item,      ~reverse_needed, ~heuristic,
  
  # Affect Heuristic (emotion-driven judgments)
  # ATTARI2/8 are negatively worded (need reverse), ATTARI11 is positive
  "ATTARI2",  TRUE,            "Affect Heuristic",
  "ATTARI8",  TRUE,            "Affect Heuristic",
  "ATTARI11", FALSE,           "Affect Heuristic",
  
  # Availability Heuristic (salient recalled examples of AI’s risks/benefits)
  # ATTARI4/10 are negatively worded (need reverse); 1 and 6 are positive
  "ATTARI1",  FALSE,           "Availability Heuristic",
  "ATTARI4",  TRUE,            "Availability Heuristic",
  "ATTARI6",  FALSE,           "Availability Heuristic",
  "ATTARI10", TRUE,            "Availability Heuristic",
  
  # TRUST (technology choice and anticipation)
  # ATTARI7/12 are negatively worded (need reverse); 3,5,9 are positive
  "ATTARI3",  FALSE,           "Trust",
  "ATTARI7",  TRUE,            "Trust",
  "ATTARI9",  FALSE,           "Trust",
  "ATTARI12", TRUE,            "Trust",
  "ATTARI5",  FALSE,           "Trust"
)


# prefer the dataset's "...u" version *of the same item* when present
prefer_u <- function(item) paste0(item, "u")

attari_pro <- dat3

# build pro-coded columns (lowercase attariX_p; 5 = more pro-AI)
for (i in seq_len(nrow(item_map))) {
  base_item <- item_map$item[i]
  needs_rev <- item_map$reverse_needed[i]
  u_cand    <- prefer_u(base_item)
  
  base_col  <- match_col(dat3, base_item)
  u_col     <- match_col(dat3, u_cand)
  
  out_nm    <- paste0(tolower(base_item), "_p")
  
  if (!is.na(u_col)) {
    # use provided reversed column if it exists
    attari_pro[[out_nm]] <- to_num(dat3[[u_col]])
  } else if (!is.na(base_col)) {
    x <- to_num(dat3[[base_col]])
    attari_pro[[out_nm]] <- if (needs_rev) ifelse(is.na(x), NA_real_, 6 - x) else x
  } else {
    warning("Could not find columns for ", base_item, " (or its reversed). Creating all-NA.")
    attari_pro[[out_nm]] <- NA_real_
  }
}

# safety check for ATTARI10u; fallback if it's not a proper reverse
if (!is.na(match_col(dat3, "ATTARI10u")) && !is.na(match_col(dat3, "ATTARI10"))) {
  c_10u <- suppressWarnings(cor(6 - to_num(dat3$ATTARI10), to_num(dat3$ATTARI10u),
                                use = "pairwise.complete.obs"))
  if (is.na(c_10u) || c_10u <= .95) {
    # recompute from raw if ATTARI10u misbehaves
    attari_pro$attari10_p <- ifelse(is.na(to_num(dat3$ATTARI10)), NA_real_, 6 - to_num(dat3$ATTARI10))
  }
}

# quick check
summary(attari_pro %>% dplyr::select(dplyr::ends_with("_p")))


## VISUALIZATION:

library(dplyr)
library(tidyr)
library(ggplot2)

# short labels
labels <- tibble::tribble(
  ~item,        ~label,
  "attari1_p",  "AI will make this world a better place",
  "attari2_p",  "I have strong negative emotions about AI (rev)",
  "attari3_p",  "I want to use technologies that rely on AI",
  "attari4_p",  "AI has more disadvantages than advantages (rev)",
  "attari5_p",  "I look forward to future AI developments",
  "attari6_p",  "AI offers solutions to many world problems",
  "attari7_p",  "I prefer technologies that do not feature AI (rev)",
  "attari8_p",  "I am afraid of AI (rev)",
  "attari9_p",  "I would rather choose a technology with AI",
  "attari10_p", "AI creates problems rather than solving them (rev)",
  "attari11_p", "When I think about AI, I have mostly positive feelings",
  "attari12_p", "I would rather avoid technologies based on AI (rev)"
)

# heuristics (use lowercase with "_p")
item_map2 <- item_map %>%
  mutate(item = paste0(tolower(item), "_p")) %>%
  select(item, heuristic)

# compute means
means_df <- attari_pro %>%
  select(ends_with("_p")) %>%
  pivot_longer(everything(), names_to = "item", values_to = "score") %>%
  group_by(item) %>%
  summarise(mean = mean(score, na.rm = TRUE),
            se = sd(score, na.rm = TRUE)/sqrt(sum(!is.na(score))),
            .groups = "drop") %>%
  mutate(ci_low = mean - 1.96*se,
         ci_high = mean + 1.96*se)

# merge with labels + heuristics
means_df <- means_df %>%
  left_join(labels, by = "item") %>%
  left_join(item_map2, by = "item")

# plot
ggplot(means_df, aes(x = reorder(label, mean), y = mean)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.2) +
  coord_flip() +
  facet_wrap(~ heuristic, scales = "free_y", ncol = 1) +
  scale_y_continuous(limits = c(1,5), breaks = 1:5) +
  labs(x = NULL, y = "Mean (1–5)",
       title = "ATTARI items: mean pos AI scores with 95% CI") +
  theme_minimal(base_size = 10)




# CATEGORY POS/NEG/NEUT DISTRIBUTION ---------------------------------------------------



# make a lowercase version of the item map to join on
item_map_lower <- item_map %>%
  mutate(item_lower = tolower(item)) %>%
  select(item_lower, heuristic)

# long format of the pro-coded items
attari_long <- attari_pro %>%
  select(ends_with("_p")) %>%
  mutate(.row_id = row_number()) %>%
  pivot_longer(
    cols = - .row_id,
    names_to = "item_p",
    values_to = "score"
  ) %>%
  mutate(item_lower = str_remove(item_p, "_p")) %>%
  left_join(item_map_lower, by = "item_lower") %>%
  mutate(
    category = case_when(
      score %in% c(1, 2) ~ "Negative",
      score == 3         ~ "Neutral",
      score %in% c(4, 5) ~ "Positive",
      TRUE               ~ NA_character_
    )
  )

# quick sanity check
attari_long %>% count(item_lower, category) %>% print(n = 100)


#item level distribution

item_dist <- attari_long %>%
  filter(!is.na(category)) %>%
  count(item_lower, heuristic, category) %>%
  group_by(item_lower, heuristic) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  ungroup() %>%
  arrange(heuristic, match(category, c("Negative","Neutral","Positive")))

item_dist




# HEURISTIC LEVEL DISTRIBUTION ---------------------------------------------


# HLD PER PERSON AVERAGING
# 1) For each response, create one-hot flags
person_heur <- attari_long %>%
  dplyr::mutate(
    neg = as.numeric(category == "Negative"),
    neu = as.numeric(category == "Neutral"),
    pos = as.numeric(category == "Positive")
  ) %>%
  # 2) Average within person × heuristic (so each person contributes equally)
  dplyr::group_by(.row_id, heuristic) %>%
  dplyr::summarise(
    neg = mean(neg, na.rm = TRUE),
    neu = mean(neu, na.rm = TRUE),
    pos = mean(pos, na.rm = TRUE),
    n_items_answered = sum(!is.na(category)),
    .groups = "drop"
  ) %>%
  # (optional) keep only people who answered ≥1 item in that heuristic
  dplyr::filter(n_items_answered > 0)

# 3) Average across people → final heuristic %s
heuristic_dist <- person_heur %>%
  dplyr::summarise(
    Negative = 100 * mean(neg, na.rm = TRUE),
    Neutral  = 100 * mean(neu, na.rm = TRUE),
    Positive = 100 * mean(pos, na.rm = TRUE),
    .by = heuristic
  ) %>%
  tidyr::pivot_longer(-heuristic, names_to = "category", values_to = "pct") %>%
  dplyr::mutate(category = factor(category, levels = c("Negative","Neutral","Positive"))) %>%
  dplyr::arrange(heuristic, category)

heuristic_dist

##QUICK PLOT

#black and white
ggplot(heuristic_dist, aes(x = heuristic, y = pct, fill = category)) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = ifelse(pct >= 4, paste0(round(pct), "%"), "")),
    position = position_stack(vjust = 0.5),
    color = "white", size = 3
  ) +
  scale_fill_manual(values = c(
    "Negative" = "grey20",
    "Neutral"  = "grey60",
    "Positive" = "grey85"
  )) +
  labs(
    x = "", y = "Percent", fill = "",
    title = "Heuristic-level distribution (per-person averaged)",
    subtitle = ""
  ) +
  theme_minimal()


# make sure stacking order is Neg → Neu → Pos
heuristic_dist <- heuristic_dist %>%
  mutate(category = factor(category, levels = c("Negative","Neutral","Positive")))

ggplot(heuristic_dist, aes(x = heuristic, y = pct, fill = category)) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = ifelse(pct >= 4, paste0(round(pct), "%"), "")),
    position = position_stack(vjust = 0.5),
    color = "white", size = 3
  ) +
  labs(
    x = "", y = "Percent", fill = "",
    title = "Heuristic-level distribution (per-person averaged)",
    subtitle = "Each person contributes equally within a heuristic; categories based on pro-coded items"
  ) +
  theme_minimal()



# TRUST INDEX  ---------------------------------------------
##TRUST INDEX##

# Ensure they're numeric
attari_pro <- attari_pro %>%
  mutate(across(c(attari3_p, attari7_p, attari9_p, attari12_p, attari5_p),
                as.numeric))

# Build trust index (mean of 5 items)
attari_pro <- attari_pro %>%
  mutate(trust_idx = rowMeans(
    cbind(attari3_p, attari7_p, attari9_p, attari12_p, attari5_p),
    na.rm = TRUE
  ))

# Check reliability
psych::alpha(attari_pro[, c("attari3_p","attari7_p","attari9_p","attari12_p","attari5_p")])


#quick check
summary(attari_pro$trust_idx)
hist(attari_pro$trust_idx, main = "Distribution of Trust Index", xlab = "Trust (1–5)")



# AFFECT AND AVAIB INDEX --------------------------------------------------
##AFFECT INDEX##
##AVAIB INDEX##

## 1) Build the heuristic indices (affect, availability)
# make sure source items are numeric
attari_pro <- attari_pro %>%
  dplyr::mutate(across(
    c(attari2_p, attari8_p, attari11_p,   # affect items
      attari1_p, attari4_p, attari6_p, attari10_p), # availability items
    ~ as.numeric(as.character(.))
  )) %>%
  dplyr::mutate(
    affect_idx       = rowMeans(cbind(attari2_p, attari8_p, attari11_p), na.rm = TRUE),
    availability_idx = rowMeans(cbind(attari1_p, attari4_p, attari6_p, attari10_p), na.rm = TRUE)
  )

## 2) Reliability (report these)
psych::alpha(attari_pro[, c("attari2_p","attari8_p","attari11_p")])            # Affect α
psych::alpha(attari_pro[, c("attari1_p","attari4_p","attari6_p","attari10_p")]) # Availability α

summary(attari_pro[, c("affect_idx","availability_idx","trust_idx")])


# LEGITIMACY INDEX --------------------------------------------------------
##LEGIT INDEX##

library(haven)

attari_pro$attitude_robots2 <- as.numeric(as_factor(attari_pro$attitude_robots2))
attari_pro$attitude_robots3 <- as.numeric(as_factor(attari_pro$attitude_robots3))

attari_pro$leg_idx <- rowMeans(
  cbind(attari_pro$attitude_robots2, attari_pro$attitude_robots3),
  na.rm = TRUE
)


# lets make numeric
attari_pro <- attari_pro %>%
  mutate(
    attitude_robots2 = as.numeric(as.character(attitude_robots2)),
    attitude_robots3 = as.numeric(as.character(attitude_robots3))
  ) %>%
  mutate(
    leg_idx = rowMeans(cbind(attitude_robots2, attitude_robots3), na.rm = TRUE)
  )

# reliability (Cronbach’s alpha with 2 items is just their correlation-based estimate)
psych::alpha(attari_pro[, c("attitude_robots2","attitude_robots3")])

# quick check
summary(attari_pro$leg_idx)
hist(attari_pro$leg_idx, main = "Distribution of Legitimacy Index", xlab = "Legitimacy (1–5)")








# RESULTS -----------------------------------------------------------------





# H1 TEST AFFECT/AVAIB and TRUST ------------------------------------------
##H1##
## 3) Regressions to test H1 (affect + availability -> trust_idx)
# OLS
m1 <- lm(trust_idx ~ affect_idx + availability_idx, data = attari_pro)
summary(m1)

# Robust SEs (HC3)
library(sandwich); library(lmtest)
coeftest(m1, vcov. = vcovHC(m1, type = "HC3"))

# Standardized betas WITHOUT lm.beta (quick way: standardize variables and re-fit)
m1_std <- lm(scale(trust_idx) ~ scale(affect_idx) + scale(availability_idx), data = attari_pro)
summary(m1_std)  # coefficients are ~ standardized betas

## Pretty plot to eyeball the relationships
attari_pro %>%
  tidyr::pivot_longer(c(affect_idx, availability_idx), names_to = "predictor", values_to = "x") %>%
  ggplot2::ggplot(aes(x = x, y = trust_idx)) +
  ggplot2::geom_point(alpha = .25) +
  ggplot2::geom_smooth(method = "lm", se = TRUE) +
  ggplot2::facet_wrap(~ predictor, scales = "free_x") +
  ggplot2::labs(x = "Heuristic index (1–5, higher = more pro-AI)",
                y = "Trust index (1–5)",
                title = "Heuristics vs. Trust") +
  ggplot2::theme_minimal()

## Plot again, with suggested improvements 

library(dplyr)
library(tidyr)
library(ggplot2)

attari_pro %>%
  pivot_longer(
    c(affect_idx, availability_idx),
    names_to = "predictor",
    values_to = "x"
  ) %>%
  mutate(
    predictor = recode(predictor,
                       "affect_idx" = "Affect",
                       "availability_idx" = "Availability")
  ) %>%
  ggplot(aes(x = x, y = trust_idx)) +
  geom_jitter(width = 0.1, height = 0.05, alpha = .25) +   # jitter instead of points
  geom_smooth(method = "lm", se = TRUE) +
  facet_wrap(~ predictor, scales = "free_x") +
  labs(
    x = "Heuristic index (1–5, higher = more pro-AI)",
    y = "Trust index (1–5)",
    title = "Heuristics and Trust"
  ) +
  theme_minimal()




##LM.BETA
install.packages("lm.beta")
library(lm.beta)
lm.beta(m1)


m1 <- lm(trust_idx ~ affect_idx + availability_idx, data = attari_pro)
summary(m1)
lm.beta::lm.beta(m1)




# H2 TEST TRUST AND LEGITIMACY --------------------------------------------
##H2##

# OLS regression
m2 <- lm(leg_idx ~ trust_idx, data = attari_pro)
summary(m2)

# Robust SEs
library(sandwich); library(lmtest)
coeftest(m2, vcov. = vcovHC(m2, type = "HC3"))

# Standardized beta (interpret effect size)
m2_std <- lm(scale(leg_idx) ~ scale(trust_idx), data = attari_pro)
summary(m2_std)

#visualization
library(ggplot2); library(glue)

b  <- coef(summary(m2_std))["scale(trust_idx)","Estimate"]
r2 <- summary(m2_std)$r.squared

attari_pro |>
  transform(trust_z = as.numeric(scale(trust_idx)),
            leg_z   = as.numeric(scale(leg_idx))) |>
  ggplot(aes(trust_z, leg_z)) +
  geom_point(alpha = 0.35, size = 1.3) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.9) +
  labs(
    x = "Trust, z score",
    y = "Legitimacy, z score",
    title = "Association between trust and legitimacy",
    subtitle = glue("")
  ) +
  theme_minimal()

#Better plot based on feedback

library(ggplot2)
library(glue)

b  <- coef(summary(m2_std))["scale(trust_idx)","Estimate"]
r2 <- summary(m2_std)$r.squared

attari_pro |>
  transform(
    trust_z = as.numeric(scale(trust_idx)),
    leg_z   = as.numeric(scale(leg_idx))
  ) |>
  ggplot(aes(trust_z, leg_z)) +
  geom_jitter(width = 0.06, height = 0.06, alpha = 0.35, size = 1.2) +  # jitter to reduce overlap
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.9) +
  labs(
    x = "Trust, z score",
    y = "Legitimacy, z score",
    title = "Association between trust and legitimacy",
    subtitle = glue("")
  ) +
  theme_minimal()




#H3. Regression-based mediation (quick + intuitive) --------------------------
  ## MEDIATION ##
  
  #Now we check whether the effect of affect/availability on legitimacy is reduced once trust is added (i.e., mediation).
  # Step A: heuristics → legitimacy (total effect)
  m_total <- lm(leg_idx ~ affect_idx + availability_idx, data = attari_pro)
summary(m_total)

# Step B: heuristics + trust → legitimacy (direct + mediated)
m_med <- lm(leg_idx ~ affect_idx + availability_idx + trust_idx, data = attari_pro)
summary(m_med)

# Lets Compare: drop in affect/availability coefficients after adding trust = mediation evidence

#For a formal test of indirect effects:
install.packages("mediation")
library(mediation)

# Example for affect -> trust -> legitimacy
m_a <- lm(trust_idx ~ affect_idx + availability_idx, data = attari_pro) # mediator model
m_b <- lm(leg_idx ~ trust_idx + affect_idx + availability_idx, data = attari_pro) # outcome model

med_out <- mediate(m_a, m_b, treat = "affect_idx", mediator = "trust_idx", boot = TRUE, sims = 1000)
summary(med_out)

# Lets Repeat for availability
med_out2 <- mediate(m_a, m_b, treat = "availability_idx", mediator = "trust_idx", boot = TRUE, sims = 1000)
summary(med_out2)




# SEM with lavaan (recommended for thesis) --------------------------------
##SEM##

#This way you model the whole diagram:
install.packages("lavaan")
library(lavaan)

# make sure variables exist & are numeric (esp. after a restart)
need <- c("affect_idx","availability_idx","trust_idx","leg_idx")
stopifnot(all(need %in% names(attari_pro)))
attari_pro[need] <- lapply(attari_pro[need], function(x) as.numeric(as.character(x)))

model <- '
  trust_idx ~ a1*affect_idx + a2*availability_idx
  leg_idx   ~ b*trust_idx   + c1*affect_idx + c2*availability_idx

  ind_affect := a1*b
  ind_avail  := a2*b
  tot_affect := c1 + (a1*b)
  tot_avail  := c2 + (a2*b)
'

fit <- sem(model, data = attari_pro,
           estimator = "MLR",   # robust
           se = "standard")     # no bootstrap with MLR

summary(fit, fit.measures = TRUE, standardized = TRUE, rsquare = TRUE)
parameterEstimates(fit, standardized = TRUE, ci = TRUE)

#Visualization:

# install.packages("semPlot")
install.packages("semPlot")

library(semPlot)

semPaths(
  fit,
  what = "std",
  whatLabels = "std",
  layout = "tree",
  style = "ram",
  rotation = 2,
  edge.label.cex = 1,
  sizeMan = 10,
  sizeLat = 7,
  mar = c(5, 5, 5, 5),
  nCharNodes = 0,
  color = list(lat = "white", man = "white"),
  edge.color = "black",
  residuals = FALSE,
  intercepts = FALSE,
  asize = 3,
  esize = 2.5
)



#vis2

library(semPlot)

semPaths(
  fit,
  what = "std",
  whatLabels = "std",
  layout = "tree",
  style = "ram",
  rotation = 2,
  
  # make all node labels the same size
  nodeLabels = c("affect_idx","avail_idx","trust_idx","leg_idx"),
  label.cex = 1.0,        # node label size (all nodes)
  
  # keep coefficients readable too
  edge.label.cex = 1.2,   # path coefficient size
  
  # slightly larger boxes so labels fit cleanly
  sizeMan = 10,
  nCharNodes = 0,
  
  color = list(lat = "white", man = "white"),
  edge.color = "black",
  residuals = FALSE,
  intercepts = FALSE,
  asize = 3.5,
  esize = 2.7,
  mar = c(5,5,5,5)
)

#Again with improvements

semPaths(
  fit,
  what = "std",
  whatLabels = "std",
  layout = "tree",
  style = "ram",
  rotation = 2,
  
  # reader friendly node labels
  nodeLabels = c("Affect", "Availability", "Trust", "Legitimacy"),
  
  # lets make ALL node text the same size (no per-node scaling)
  label.scale = FALSE,    # <- key fix
  label.cex   = 1.2,      # one fixed font size for every node
  
  # size of boxes
  node.width  = 1.8,
  node.height = 1.0,
  
  edge.label.cex = 1.2,
  sizeMan = 10,
  nCharNodes = 0,
  
  color = list(lat = "white", man = "white"),
  edge.color = "black",
  residuals = FALSE,
  intercepts = FALSE,
  asize = 3.5,
  esize = 2.7,
  mar = c(5,5,5,5)
)
