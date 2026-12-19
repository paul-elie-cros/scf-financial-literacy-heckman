## Run from the repository folder: Rscript scf_heckman.R
## Reads data/, writes the log, tables and figure to results/.
dir.create("results", showWarnings = FALSE)
options(width = 200)  # wide console so that regression tables are not wrapped in the log
sink("results/Log_file_Group13.txt", split = TRUE)

cat("========================================================\n")
cat("PROJECT APP Master 1 - GROUP 13 : Heckman Model Output\n")
cat("Date :26/02/2026", date(), "\n")
cat("========================================================\n\n")

# 1. SETUP AND LIBRARIES

packages_required <- c(
  "tidyverse", "haven", "modelsummary", "knitr",
  "mitools", "AER", "mice", "broom", "arrow", "marginaleffects"
)


for (pkg in packages_required) {
  if (!require(pkg, character.only = TRUE)) {
    message(paste("Installing package:", pkg))
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

summary_extract <- read_csv('data/SCFP2022.csv', show_col_types = FALSE)

public_extract <- read_parquet('data/SCF2022.parquet') %>%
  mutate(Y1 = y1)

# 2. MERGE AND FEATURE ENGINEERING 
APP <- left_join(summary_extract, public_extract, by = "Y1" ) %>% 
  mutate(
    IMPUTATION = Y1 %% 10,
    WGT_norm = WGT / mean(WGT, na.rm = TRUE),
    # 1. Risky asset calculation
    risky_fin = STOCKS + STMUTF,
    
    # 2. Risky ratio (Y)
    Y_ratio = ifelse(FIN > 0, risky_fin / FIN, 0),
    
    # 3. participation (selection for Heckman)
    participation = ifelse(risky_fin > 0, 1, 0),  
    subjective_life_exp = x7381,
    
    # 4. Log transformation
    log_debt = asinh(DEBT),  
    log_wageinc = asinh(WAGEINC),
    # 5. Categories
    EDCL      = relevel(as.factor(EDCL), ref = "1"),
    HBUS      = relevel(as.factor(HBUS), ref = "1"),
    HHSEX     = relevel(as.factor(HHSEX), ref = "1"),
    FAMSTRUCT = relevel(as.factor(FAMSTRUCT), ref = "1"),
    inheritance = relevel(as.factor(x5801),ref="5"), 
    horizon = relevel(as.factor(x3008),ref="5"),
    participation = relevel(as.factor(participation),ref="1"),
    scale_of_searching = relevel(as.factor(x7562),ref="10"),
    risk = relevel(as.factor(x3014),ref="1"),
    
    fear_credit_denied = case_when(
      x409 == 1 ~ 1,      
      x409 == 5 ~ 0,      
      x409 == 0 ~ 0
    ),
    
    fear_credit_denied = relevel(as.factor(fear_credit_denied), ref="0"),
    expectations_eco_5years = relevel(as.factor(x301),ref="1"),
    
    
    cat_look_info = case_when(
      x7562 %in% -1:4   ~ "Weak",
      x7562 %in% 5:7   ~ "Average",
      x7562 %in% 8:10  ~ "Strong"
    ),
    cat_fin_knowl = case_when(
      x7556 %in% -1:4   ~ "Weak",
      x7556 %in% 5:7   ~ "Average",
      x7556 %in% 8:10  ~ "Strong"
    ),
    cat_look_info = relevel(as.factor(cat_look_info),ref="Strong"), 
    cat_fin_knowl = relevel(as.factor(cat_fin_knowl), ref="Strong"),
    
    harmed_sector = ifelse(x7402 %in% c(4, 6,3), 1, 0),
    harmed_sector = relevel(as.factor(harmed_sector),ref="1"),
    
    shock_value = case_when(
      x7402 == 4 ~ -0.48,
      x7402 == 6 ~ -0.42,
      x7402 == 3 ~ -0.34,
      x7402 == 2 ~ -0.28,
      x7402 == 1 ~ -0.12,
      x7402 == 5 ~ -0.07,
      x7402 == 7 ~ -0.03,
      TRUE ~ 0
    ),
    
    
    KNOWL_z = as.numeric(scale(KNOWL)),
    FINLIT_z = as.numeric(scale(FINLIT)),
    GAP = KNOWL_z - FINLIT_z,
    
    
    siblings = case_when(
      x5913 == -1 ~ 0,
      x5913 > 0 ~ as.numeric(x5913)
      
    ),
    
    INTERNET = relevel(as.factor(INTERNET),ref="1"),
    
    
    # Respondent cites code 7 (friends) among the sources used for investment decisions
    friend_to_invest = if_any(all_of(c("x7112","x7113","x7114","x7115","x7116","x7117",
                                       "x7118","x7119","x7120","x7121","x6865","x6866",
                                       "x6867")), ~ . == 7),
    friendh = ifelse(friend_to_invest,1,0),
    friendh = relevel(as.factor(friendh),ref="1"),
    
    
    learning = if_any(all_of(c("x7112","x7113","x7114","x7115","x7116","x7117",
                               "x7118","x7119","x7120","x7121","x6865","x6866",
                               "x6867")), ~ . %in% c(2,5)),
    learning = ifelse(learning,1,0),
    learning = relevel(as.factor(learning),ref="1"),
    health_status = case_when(
      x6030 == 1 ~ "Excellent",
      x6030 == 2 ~ "Good",
      x6030 == 3 ~ "Fair",
      x6030 == 4 ~ "Poor"
      
    ),
    health_status = relevel(as.factor(health_status),ref="Excellent"),
    
    health_cat = case_when(
      (x6030 == 1 | x6030 == 2) ~ "Good",
      (x6030 == 3 | x6030 == 4) ~ "Bad"
    ),
    
    health_cat = relevel(as.factor(health_cat),ref="Good"),
    
    smoking_household = ifelse(x7380 == 1 | x7395 == 1, 1, 0),
    smoking_household = relevel(as.factor(smoking_household),ref="1")
    
    
  ) %>%
  
  # Selection on useful variables
  
  select(
    Y1, 
    IMPUTATION, 
    WGT,
    WGT_norm,
    risky_fin,
    Y_ratio,
    participation,
    log_debt,
    log_wageinc,
    KNOWL_z,
    FINLIT_z,
    GAP,
    cat_fin_knowl,
    fear_credit_denied,
    scale_of_searching,
    cat_look_info,
    AGE,
    EDCL,
    HBUS,
    HHSEX,
    FAMSTRUCT,
    siblings,
    health_status,
    health_cat,
    smoking_household,
    risk,
    horizon,
    expectations_eco_5years,
    subjective_life_exp,
    harmed_sector,
    shock_value,
    inheritance,
    INTERNET,
    friendh,
    learning
  )

cat("\nDatabase cleaned :", dim(APP)[1], "rows and", dim(APP)[2], "columns.\n")

table(APP$smoking_household)

# Initializing the three lists of models
ols_models <- list()
selection_models <- list()
outcome_models <- list()

# Loop over the 5 imputations
for(i in 1:5) {
  
  data_current <- APP %>% filter(IMPUTATION == i)
  
  # 2. First step: SELECTION (PROBIT)
  probit_sel <- glm(
    
    
    participation ~ fear_credit_denied #instrument
    + log_wageinc + log_debt #economic variables
    + siblings + AGE + I(AGE^2) + learning + FAMSTRUCT + HHSEX + health_cat #control variables
    + GAP + GAP*learning + GAP*smoking_household + I(GAP^2) + horizon + expectations_eco_5years + subjective_life_exp + smoking_household, #psycho var
    
    
    family = quasibinomial(link = "probit"), 
    data = data_current,
    weights = WGT_norm
  )
  
  
  selection_models[[i]] <- probit_sel 
  
  # 3. Inverse Mills ratio
  xb <- predict(probit_sel, type = "link")
  data_current$imr <- dnorm(xb) / pmax(pnorm(xb),1e-10) 
  
  # 4. Filtering 
  data_outcome <- data_current %>% filter(participation == 1)
  
  # 5. Second step: OUTCOME (OLS with IMR)
  model_outcome <- lm(
    
    
    Y_ratio ~ log_wageinc + log_debt  #economic variable
    + siblings + AGE + I(AGE^2) + learning + FAMSTRUCT + HHSEX + health_cat #control variables
    + GAP + GAP*learning + GAP*smoking_household + I(GAP^2) + horizon + expectations_eco_5years+ subjective_life_exp + smoking_household #psycho var
    + imr,
    
    
    data = data_outcome,
    weights = WGT_norm
  )
  outcome_models[[i]] <- model_outcome 
  
  OLS <- lm(Y_ratio ~
              
              fear_credit_denied #instrument
            + log_wageinc + log_debt #economic variable
            + siblings + AGE + I(AGE^2) + learning + FAMSTRUCT + HHSEX + health_cat #control variables
            + GAP + GAP*learning + GAP*smoking_household + I(GAP^2) + horizon + expectations_eco_5years + subjective_life_exp + smoking_household, #psycho var
            data = data_outcome,
            
            
            weights = WGT_norm)
  ols_models[[i]] <- OLS
}

# Pooling across imputations (Rubin's rules)

# Pooling the results
final_ols <- pool(as.mira(ols_models))
final_selection <- pool(as.mira(selection_models))
final_outcome <- pool(as.mira(outcome_models))

models_list <- list(
  "Step 1: Selection (Probit)" = final_selection,
  "Step 2: Ratio (OLS)"        = final_outcome,
  "Naive OLS" = final_ols
)


# 4. Tobit model (Robustness test)

tobit_models <- list()

# Loop over the 5 imputations
for(i in 1:5) {
  
  # 1. Extraction 
  data_current <- APP %>% filter(IMPUTATION == i)
  
  # 2. Tobit model
  model_tobit <- tobit(
    Y_ratio ~ fear_credit_denied # instrument
    + log_wageinc + log_debt # economic variable
    + siblings + AGE + I(AGE^2) + learning + FAMSTRUCT + HHSEX + health_cat # control variables
    + GAP + GAP*learning + GAP*smoking_household + I(GAP^2) + horizon + expectations_eco_5years + subjective_life_exp + smoking_household, # psycho var
    
    left = 0,  
    right = 1, 
    data = data_current,
    weights = WGT_norm
  )
  
  tobit_models[[i]] <- model_tobit
}

tobit_coefs <- lapply(tobit_models, coef)
tobit_vcovs <- lapply(tobit_models, function(x) {
  n_coef <- length(coef(x))
  vcov(x)[1:n_coef, 1:n_coef]
})
final_tobit <- MIcombine(results = tobit_coefs, variances = tobit_vcovs)


# 5. Summary Statistics 

# Table 1 : 
df_cont <- APP %>%
  filter(IMPUTATION == 1) %>%
  transmute(
    `Log Wage Income` = as.numeric(log_wageinc),
    `Log Total Debt` = as.numeric(log_debt),
    `Number of Siblings` = as.numeric(siblings),
    `Age` = as.numeric(AGE),
    `Knowledge Gap` = as.numeric(GAP),
    `Subjective Life Exp.` = as.numeric(subjective_life_exp),
    `Risky Asset Ratio` = as.numeric(Y_ratio)
  )


P25 <- function(x) quantile(x, probs = 0.25, na.rm = TRUE)
P75 <- function(x) quantile(x, probs = 0.75, na.rm = TRUE)


table1 <- datasummary(
  All(df_cont) ~ N + Mean + Median + SD + Min + P25 + P75 + Max + IQR + Histogram,
  data = df_cont,
  fmt = 3,
  title = "Table 1: Descriptive Statistics: Continuous Variables (pooled over 5 imputations)",
  notes = "Notes: Avg over 5 imputations. Wage and debt are transformed using asinh. Histograms from imp 1."
)

print(table1)


# TABLE 2 : 

df_cat <- APP %>%
  filter(IMPUTATION == 1) %>%
  select(
    `Fin. Learning` = learning,
    `Smoking HH` = smoking_household,
    `Sex of Head` = HHSEX,
    `Health Status` = health_cat,
    `Credit Fear` = fear_credit_denied,
    `Planning Horiz.` = horizon,
    `Eco. Exp. (5y)` = expectations_eco_5years,
    `Market Part.` = participation,
    `Family Struct.` = FAMSTRUCT
  ) %>%
  mutate(across(everything(), as.factor)) 


table2 <- datasummary(
  `Fin. Learning` + `Smoking HH` + `Sex of Head` + 
    `Health Status` + `Credit Fear` + `Planning Horiz.` + 
    `Eco. Exp. (5y)` + `Market Part.` + `Family Struct.` ~ 
    Heading("Freq(%)") * Percent() + N,
  data = df_cat,
  fmt = 1, 
  title = "Table 2: Descriptive Statistics: Categorical Variables (pooled over 5 imputations)"
)

print(table2)

cat("\nTable 1 and 2 display the summary statistics'\n")


# 6. Summary table 

tobit_est  <- final_tobit$coefficients
tobit_se   <- sqrt(diag(final_tobit$variance))
tobit_stat <- tobit_est / tobit_se
tobit_pval <- 2 * pt(-abs(tobit_stat), df = final_tobit$df)
term_names <- names(coef(tobit_models[[1]]))

tobit_tidy <- data.frame(
  term      = term_names,
  estimate  = as.numeric(tobit_est),
  std.error = as.numeric(tobit_se),
  statistic = as.numeric(tobit_est / tobit_se),
  p.value   = as.numeric(tobit_pval)
)


tobit_for_summary <- list(tidy = tobit_tidy, glance = data.frame(nobs = nrow(APP)/5))
class(tobit_for_summary) <- "modelsummary_list"


all_models <- list(
  "Selection (Probit)" = final_selection,
  "Heckman (Ratio)"    = final_outcome,
  "OLS"           = final_ols,
  "Tobit (Robustness)" = tobit_for_summary
)

term_labels <- c(
  "(Intercept)"             = "Constant",
  "fear_credit_denied1"     = "Credit Denied Fear (Instrument)",
  "log_wageinc"             = "Log Wage Income",
  "log_debt"                = "Log Total Debt",
  "siblings"                = "Number of Siblings",
  "AGE"                     = "Age",
  "I(AGE^2)"                = "Age Squared",
  "learning0"               = "No Financial Advice/Learning", 
  "smoking_household0"      = "Non-Smoking Household",
  "learning0:GAP"           = "Gap × No Financial Learning",
  "GAP:smoking_household0"  = "Gap × Non-Smoking",
  "learning1"               = "Financial Advice/Learning",
  "FAMSTRUCT2"              = "Couple with Children",
  "FAMSTRUCT3"              = "Single with Children",
  "FAMSTRUCT4"              = "Couple without Children",
  "FAMSTRUCT5"              = "Single without Children",
  "HHSEX2"                  = "Female Head",
  "health_catBad"           = "Poor Health Status",
  "GAP"                     = "Knowledge Gap (Overconfidence)",
  "I(GAP^2)"                = "Knowledge Gap Squared",
  "horizon1"                 = "Planning Horizon: Next few months",
  "horizon2"                 = "Planning Horizon: Next year",
  "horizon3"                 = "Planning Horizon: Next few years",
  "horizon4"                 = "Planning Horizon: Next 5-10 years",
  "expectations_eco_5years2"= "Eco. Expectations (5y) - Worse",
  "expectations_eco_5years3"= "Eco. Expectations (5y) - Same",
  "subjective_life_exp"     = "Subjective Life Expectancy",
  "smoking_household1"      = "Smoking Household",
  "imr"                     = "Inverse Mills Ratio (Selection)"
)

# Write a modelsummary table as a GitHub-flavoured markdown file
save_table_md <- function(models, file, title, notes = NULL, ...) {
  tab <- modelsummary(models, output = "data.frame", ...)
  tab$term[tab$statistic == "std.error"] <- ""        # standard errors under their estimate
  tab <- tab[, setdiff(names(tab), c("part", "statistic"))]
  names(tab)[1] <- " "
  writeLines(c(paste0("**", title, "**"), "", knitr::kable(tab, format = "pipe", row.names = FALSE),
               "", "Standard errors in parentheses. * p < 0.1, ** p < 0.05, *** p < 0.01.", notes), file)
}

save_table_md(
  all_models,
  file = "results/regression_table.md",
  title = "Determinants of risky financial asset allocation",
  notes = "Selection models participation (0/1). Outcome and Tobit models the risky asset ratio.",
  coef_map = term_labels,
  stars = c('*' = .1, '**' = .05, '***' = .01)
)


cat("\n\n========================================================")
cat("\n1. SELECTION MODEL RESULTS (STEP 1: PROBIT)")
cat("\n========================================================\n")
print(summary(final_selection))

cat("\n\n========================================================")
cat("\n2. HECKMAN RATIO MODEL RESULTS (STEP 2: OLS WITH IMR)")
cat("\n========================================================\n")
print(summary(final_outcome))

cat("\n\n========================================================")
cat("\n3. NAIVE OLS MODEL RESULTS (WITHOUT SELECTION CORRECTION)")
cat("\n========================================================\n")
print(summary(final_ols))

cat("\n\n========================================================")
cat("\n4. TOBIT MODEL RESULTS (ROBUSTNESS TEST)")
cat("\n========================================================\n")
print(summary(final_tobit))


# AME Computation
ame_probit <- avg_slopes(selection_models[[1]], variables = c("GAP", "log_wageinc"))
ame_ols    <- avg_slopes(outcome_models[[1]], variables = c("GAP", "log_wageinc"))
ame_tobit  <- avg_slopes(tobit_models[[1]], variables = c("GAP", "log_wageinc"))


ame_models_list <- list(
  "Participation (Probit)"   = ame_probit,
  "Intensity (OLS Heckman)"  = ame_ols,
  "Global effect (Tobit)"    = ame_tobit
)


ame_coef_map <- c(
  "GAP"         = "Knowledge Gap",
  "log_wageinc" = "Log Wage Income"
)


save_table_md(
  ame_models_list,
  file = "results/ame_table.md",
  title = "Average marginal effects (AME) on the allocation of risky assets",
  coef_map = ame_coef_map,
  stars = c('*' = .1, '**' = .05, '***' = .01),
  gof_map = NA
)

cat("\nComputation of the AME'\n")

# FIGURE 1: DISTRIBUTION OF THE KNOWLEDGE GAP

fig1_knowledge_gap <- ggplot(APP, aes(x = GAP)) +   
  geom_histogram(aes(y = after_stat(density)),      
                 bins = 30, 
                 fill = "steelblue", 
                 color = "white", 
                 alpha = 0.7) +
  
  geom_density(color = "darkred", linewidth = 1) +  
  geom_vline(xintercept = 0, linetype = "dashed", color = "black", linewidth = 1) +
  
  theme_minimal() +
  
  labs(
    title = "Figure 1: Distribution of the Knowledge Gap",
    subtitle = "Standardized difference between subjective and objective financial literacy",
    x = "Knowledge Gap",
    y = "Density"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray40"),
    axis.title = element_text(face = "bold")
  )




ggsave("results/Figure_1_Knowledge_Gap.png", 
       plot = fig1_knowledge_gap, 
       width = 8, 
       height = 5, 
       dpi = 300, 
       bg = "white")

cat("\n---> Figure 1 saved as 'results/Figure_1_Knowledge_Gap.png'\n")

sink()

