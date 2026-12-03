library(data.table)
library(fixest)

source("config.R")

panel <- readRDS(
  file.path(
    DATA_FOLDER,
    "panel_with_controls.rds"
  )
)

setDT(panel)



panel[, gvkey := as.character(gvkey)]
panel[, fyear := as.integer(fyear)]

setorder(panel, gvkey, fyear)


cat("Number of observations:", nrow(panel), "\n")
cat("Number of variables:", ncol(panel), "\n")
cat("Number of unique firms:", uniqueN(panel$gvkey), "\n")
cat("First fiscal year:", min(panel$fyear, na.rm = TRUE), "\n")
cat("Last fiscal year:", max(panel$fyear, na.rm = TRUE), "\n")



duplicates <- panel[
  ,
  .N,
  by = .(gvkey, fyear)
][N > 1]

if (nrow(duplicates) > 0) {
  stop("Duplicate GVKEY-fyear observations detected.")
}

cat("Firm-year uniqueness check passed.\n")



required_vars <- c(
  "gvkey",
  "fyear",
  "layoff",
  "adjusted_repurchases",
  "adjusted_repurchase_intensity_w",
  "repurchase_announcement"
)

missing_vars <- setdiff(
  required_vars,
  names(panel)
)

if (length(missing_vars) > 0) {
  stop(
    "Required variables missing: ",
    paste(missing_vars, collapse = ", ")
  )
}

cat("All required variables are present.\n")



#intial variable audit 
panel[
  ,
  lapply(
    .SD,
    function(x) {
      c(
        non_missing = sum(!is.na(x)),
        missing = sum(is.na(x))
      )
    }
  ),
  .SDcols = required_vars[-c(1, 2)]
]



# create layoff indicators
# Retain original firm-year layoff observations
event_panel <- panel[
  ,
  .(
    gvkey,
    fyear,
    layoff
  )
]

setorder(panel, gvkey, fyear)

for (k in 1:3) {
  
  future_layoffs <- event_panel[
    ,
    .(
      gvkey,
      fyear = fyear - k,
      future_layoff = layoff
    )
  ]
  
  future_var <- paste0("layoff_t", k)
  
  setnames(
    future_layoffs,
    "future_layoff",
    future_var
  )
  
  panel[
    future_layoffs,
    on = .(gvkey, fyear),
    (future_var) := get(paste0("i.", future_var))
  ]
}

future_layoff_vars <- c(
  "layoff_t1",
  "layoff_t2",
  "layoff_t3"
)

future_layoff_audit <- rbindlist(
  lapply(future_layoff_vars, function(v) {
    
    x <- panel[[v]]
    
    data.table(
      variable = v,
      observations = length(x),
      non_missing = sum(!is.na(x)),
      missing = sum(is.na(x)),
      layoffs = sum(x == 1, na.rm = TRUE),
      no_layoffs = sum(x == 0, na.rm = TRUE)
    )
    
  })
)

print(future_layoff_audit)



#audit repurchase indicators 
repurchase_audit <- rbindlist(
  lapply(
    c(
      "adjusted_repurchase_intensity_w",
      "adjusted_repurchases",
      "repurchase_announcement"
    ),
    function(v) {
      
      x <- panel[[v]]
      
      data.table(
        variable = v,
        observations = length(x),
        non_missing = sum(!is.na(x)),
        missing = sum(is.na(x)),
        zero = sum(x == 0, na.rm = TRUE),
        positive = sum(x > 0, na.rm = TRUE),
        mean = mean(x, na.rm = TRUE),
        median = median(x, na.rm = TRUE),
        maximum = max(x, na.rm = TRUE)
      )
      
    }
  )
)

print(repurchase_audit)



#validate future year matching 
# Create a small artificial example
test_panel <- data.table(
  gvkey = c("TEST001", "TEST001", "TEST001",
            "TEST002", "TEST002", "TEST002"),
  fyear = c(2010, 2012, 2013,
            2010, 2011, 2013),
  layoff = c(0, 1, 0,
             0, 0, 1)
)

# Base observations: one per firm-year
test_event_panel <- copy(test_panel)

# Apply the same exact-year matching logic
for (k in 1:3) {
  
  future_layoffs <- test_event_panel[
    ,
    .(
      gvkey,
      fyear = fyear - k,
      future_layoff = layoff
    )
  ]
  
  future_var <- paste0("layoff_t", k)
  
  setnames(future_layoffs, "future_layoff", future_var)
  
  test_panel[
    future_layoffs,
    on = .(gvkey, fyear),
    (future_var) := get(paste0("i.", future_var))
  ]
}

# Display the results
setorder(test_panel, gvkey, fyear)
print(test_panel)






# PREPARE BASELINE REGRESSION DATA
# ================================================================

baseline_data <- copy(panel)

# Check outcome and explanatory variables
baseline_vars <- c(
  "layoff_t1",
  "layoff_t2",
  "layoff_t3",
  "adjusted_repurchase_intensity_w",
  "adjusted_repurchases",
  "repurchase_announcement"
)

baseline_audit <- rbindlist(
  lapply(baseline_vars, function(v) {
    
    x <- baseline_data[[v]]
    
    data.table(
      variable = v,
      non_missing = sum(!is.na(x)),
      missing = sum(is.na(x))
    )
  })
)

print(baseline_audit)

# Check available years for each future outcome
baseline_data[
  ,
  .(
    observations = .N,
    non_missing_t1 = sum(!is.na(layoff_t1)),
    non_missing_t2 = sum(!is.na(layoff_t2)),
    non_missing_t3 = sum(!is.na(layoff_t3))
  ),
  by = fyear
][order(fyear)]



# ================================================================
# 14. BASELINE LPM 1: INTENSITY AND LAYOFF AT t+1
# ================================================================

# Construct the available estimation sample
sample_int_t1 <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(adjusted_repurchase_intensity_w)
]

# Estimate LPM
lpm_int_t1 <- feols(
  layoff_t1 ~ adjusted_repurchase_intensity_w |
    gvkey + fyear,
  data = sample_int_t1,
  cluster = ~gvkey
)

# Display regression results
summary(lpm_int_t1)

# Sample information
cat("Observations:", nobs(lpm_int_t1), "\n")
cat("Unique firms:", uniqueN(sample_int_t1$gvkey), "\n")
cat("First fiscal year:", min(sample_int_t1$fyear), "\n")
cat("Last fiscal year:", max(sample_int_t1$fyear), "\n")


# ================================================================
# 15. BASELINE LPM 2: EXECUTION AND LAYOFF AT t+1
# ================================================================

sample_exec_t1 <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(adjusted_repurchases)
]

lpm_exec_t1 <- feols(
  layoff_t1 ~ adjusted_repurchases |
    gvkey + fyear,
  data = sample_exec_t1,
  cluster = ~gvkey
)

summary(lpm_exec_t1)

cat("Observations:", nobs(lpm_exec_t1), "\n")
cat("Unique firms in sample:", uniqueN(sample_exec_t1$gvkey), "\n")


# ================================================================
# 16. BASELINE LPM 3: REPURCHASE ANNOUNCEMENT AND LAYOFF AT t+1
# ================================================================

sample_ann_t1 <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(repurchase_announcement)
]

lpm_ann_t1 <- feols(
  layoff_t1 ~ repurchase_announcement |
    gvkey + fyear,
  data = sample_ann_t1,
  cluster = ~gvkey
)

summary(lpm_ann_t1)

cat("Observations:", nobs(lpm_ann_t1), "\n")
cat("Unique firms in sample:", uniqueN(sample_ann_t1$gvkey), "\n")



# ================================================================
# 17. BASELINE LOGIT 1: INTENSITY AND LAYOFF AT t+1
# ================================================================

logit_int_t1 <- feglm(
  layoff_t1 ~ adjusted_repurchase_intensity_w |
    gvkey + fyear,
  data = sample_int_t1,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_int_t1)

cat("Observations:", nobs(logit_int_t1), "\n")


# ================================================================
# 18. BASELINE LOGIT 2: EXECUTION AND LAYOFF AT t+1
# ================================================================

logit_exec_t1 <- feglm(
  layoff_t1 ~ adjusted_repurchases |
    gvkey + fyear,
  data = sample_exec_t1,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_exec_t1)

cat("Observations:", nobs(logit_exec_t1), "\n")

# ================================================================
# 19. BASELINE LOGIT 3: ANNOUNCEMENT AND LAYOFF AT t+1
# ================================================================

logit_ann_t1 <- feglm(
  layoff_t1 ~ repurchase_announcement |
    gvkey + fyear,
  data = sample_ann_t1,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_ann_t1)

cat("Observations:", nobs(logit_ann_t1), "\n")






# ================================================================
# 20. BASELINE LPM 4: INTENSITY AND LAYOFF AT t+2
# ================================================================

sample_int_t2 <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(adjusted_repurchase_intensity_w)
]

lpm_int_t2 <- feols(
  layoff_t2 ~ adjusted_repurchase_intensity_w |
    gvkey + fyear,
  data = sample_int_t2,
  cluster = ~gvkey
)

summary(lpm_int_t2)

cat("Observations:", nobs(lpm_int_t2), "\n")
cat("Unique firms in sample:", uniqueN(sample_int_t2$gvkey), "\n")


# ================================================================
# 21. BASELINE LPM 5: EXECUTION AND LAYOFF AT t+2
# ================================================================

sample_exec_t2 <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(adjusted_repurchases)
]

lpm_exec_t2 <- feols(
  layoff_t2 ~ adjusted_repurchases |
    gvkey + fyear,
  data = sample_exec_t2,
  cluster = ~gvkey
)

summary(lpm_exec_t2)

cat("Observations:", nobs(lpm_exec_t2), "\n")
cat("Unique firms in sample:", uniqueN(sample_exec_t2$gvkey), "\n")


# ================================================================
# 22. BASELINE LPM 6: ANNOUNCEMENT AND LAYOFF AT t+2
# ================================================================

sample_ann_t2 <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(repurchase_announcement)
]

lpm_ann_t2 <- feols(
  layoff_t2 ~ repurchase_announcement |
    gvkey + fyear,
  data = sample_ann_t2,
  cluster = ~gvkey
)

summary(lpm_ann_t2)

cat("Observations:", nobs(lpm_ann_t2), "\n")
cat("Unique firms in sample:", uniqueN(sample_ann_t2$gvkey), "\n")



# ================================================================
# 23. BASELINE LOGIT 4: INTENSITY AND LAYOFF AT t+2
# ================================================================

logit_int_t2 <- feglm(
  layoff_t2 ~ adjusted_repurchase_intensity_w |
    gvkey + fyear,
  data = sample_int_t2,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_int_t2)

cat("Observations:", nobs(logit_int_t2), "\n")


# ================================================================
# 24. BASELINE LOGIT 5: EXECUTION AND LAYOFF AT t+2
# ================================================================

logit_exec_t2 <- feglm(
  layoff_t2 ~ adjusted_repurchases |
    gvkey + fyear,
  data = sample_exec_t2,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_exec_t2)

cat("Observations:", nobs(logit_exec_t2), "\n")



# ================================================================
# 25. BASELINE LOGIT 6: ANNOUNCEMENT AND LAYOFF AT t+2
# ================================================================

logit_ann_t2 <- feglm(
  layoff_t2 ~ repurchase_announcement |
    gvkey + fyear,
  data = sample_ann_t2,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_ann_t2)

cat("Observations:", nobs(logit_ann_t2), "\n")



# ================================================================
# 26. BASELINE LPM 7: INTENSITY AND LAYOFF AT t+3
# ================================================================

sample_int_t3 <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(adjusted_repurchase_intensity_w)
]

lpm_int_t3 <- feols(
  layoff_t3 ~ adjusted_repurchase_intensity_w |
    gvkey + fyear,
  data = sample_int_t3,
  cluster = ~gvkey
)

summary(lpm_int_t3)

cat("Observations:", nobs(lpm_int_t3), "\n")
cat("Unique firms in sample:", uniqueN(sample_int_t3$gvkey), "\n")


# ================================================================
# 27. BASELINE LPM 8: EXECUTION AND LAYOFF AT t+3
# ================================================================

sample_exec_t3 <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(adjusted_repurchases)
]

lpm_exec_t3 <- feols(
  layoff_t3 ~ adjusted_repurchases |
    gvkey + fyear,
  data = sample_exec_t3,
  cluster = ~gvkey
)

summary(lpm_exec_t3)

cat("Observations:", nobs(lpm_exec_t3), "\n")
cat("Unique firms in sample:", uniqueN(sample_exec_t3$gvkey), "\n")


# ================================================================
# 28. BASELINE LPM 9: ANNOUNCEMENT AND LAYOFF AT t+3
# ================================================================

sample_ann_t3 <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(repurchase_announcement)
]

lpm_ann_t3 <- feols(
  layoff_t3 ~ repurchase_announcement |
    gvkey + fyear,
  data = sample_ann_t3,
  cluster = ~gvkey
)

summary(lpm_ann_t3)

cat("Observations:", nobs(lpm_ann_t3), "\n")
cat("Unique firms in sample:", uniqueN(sample_ann_t3$gvkey), "\n")



# ================================================================
# 29. BASELINE LOGIT 7: INTENSITY AND LAYOFF AT t+3
# ================================================================

logit_int_t3 <- feglm(
  layoff_t3 ~ adjusted_repurchase_intensity_w |
    gvkey + fyear,
  data = sample_int_t3,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_int_t3)

cat("Observations:", nobs(logit_int_t3), "\n")



# ================================================================
# 30. BASELINE LOGIT 8: EXECUTION AND LAYOFF AT t+3
# ================================================================

logit_exec_t3 <- feglm(
  layoff_t3 ~ adjusted_repurchases |
    gvkey + fyear,
  data = sample_exec_t3,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_exec_t3)

cat("Observations:", nobs(logit_exec_t3), "\n")


# ================================================================
# 31. BASELINE LOGIT 9: ANNOUNCEMENT AND LAYOFF AT t+3
# ================================================================

logit_ann_t3 <- feglm(
  layoff_t3 ~ repurchase_announcement |
    gvkey + fyear,
  data = sample_ann_t3,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_ann_t3)

cat("Observations:", nobs(logit_ann_t3), "\n")

# ================================================================
# 32. SAVE ALL 18 BASELINE MODELS
# ================================================================

baseline_models <- list(
  
  # LPM: t+1
  lpm_int_t1 = lpm_int_t1,
  lpm_exec_t1 = lpm_exec_t1,
  lpm_ann_t1 = lpm_ann_t1,
  
  # LPM: t+2
  lpm_int_t2 = lpm_int_t2,
  lpm_exec_t2 = lpm_exec_t2,
  lpm_ann_t2 = lpm_ann_t2,
  
  # LPM: t+3
  lpm_int_t3 = lpm_int_t3,
  lpm_exec_t3 = lpm_exec_t3,
  lpm_ann_t3 = lpm_ann_t3,
  
  # Logit: t+1
  logit_int_t1 = logit_int_t1,
  logit_exec_t1 = logit_exec_t1,
  logit_ann_t1 = logit_ann_t1,
  
  # Logit: t+2
  logit_int_t2 = logit_int_t2,
  logit_exec_t2 = logit_exec_t2,
  logit_ann_t2 = logit_ann_t2,
  
  # Logit: t+3
  logit_int_t3 = logit_int_t3,
  logit_exec_t3 = logit_exec_t3,
  logit_ann_t3 = logit_ann_t3
)

# ================================================================
# 33. EXTRACT BASELINE RESULTS
# ================================================================

baseline_results <- rbindlist(
  lapply(names(baseline_models), function(model_name) {
    
    model <- baseline_models[[model_name]]
    
    ct <- coeftable(model)
    fe <- fixef(model)
    
    model_parts <- strsplit(
      model_name,
      "_",
      fixed = TRUE
    )[[1]]
    
    data.table(
      model = model_name,
      estimator = model_parts[1],
      measure = model_parts[2],
      horizon = model_parts[3],
      coefficient = as.numeric(ct[1, 1]),
      standard_error = as.numeric(ct[1, 2]),
      statistic = as.numeric(ct[1, 3]),
      p_value = as.numeric(ct[1, 4]),
      observations = nobs(model),
      firm_FE = length(fe[["gvkey"]]),
      year_FE = length(fe[["fyear"]])
    )
    
  })
)

print(baseline_results)

# ================================================================
# 34. SAVE RESULTS AND MODEL OBJECTS
# ================================================================

saveRDS(
  list(
    models = baseline_models,
    results = baseline_results
  ),
  file.path(DATA_FOLDER, "baseline_18_models.rds")
)

fwrite(
  baseline_results,
  file.path(DATA_FOLDER, "baseline_18_results.csv")
)




# ================================================================
# 35. CREATE EXACT ONE-YEAR-LAGGED CONTROL VARIABLES
# ================================================================

control_vars <- c(
  "size_w",
  "delta_log_sales_w",
  "DEC",
  "roa_w",
  "leverage_w",
  "cash_ratio_w",
  "investment_w",
  "tangibility_w",
  "operating_cash_flow_w",
  "dividend_payer",
  "rd_intensity_w",
  "sga_intensity_w",
  "market_to_assets_w",
  "market_to_book_w",
  "interest_burden_w"
)

baseline_data <- copy(panel)

for (v in control_vars) {
  
  lag_name <- paste0(v, "_lag1")
  
  lag_data <- panel[
    ,
    .(
      gvkey,
      fyear = fyear + 1L,
      lag_value = get(v)
    )
  ]
  
  setnames(lag_data, "lag_value", lag_name)
  
  baseline_data[
    lag_data,
    on = .(gvkey, fyear),
    (lag_name) := get(paste0("i.", lag_name))
  ]
}

# ================================================================
# 44. CORRELATION MATRIX: PROPOSED CONTROL VARIABLES
# ================================================================

corr_vars <- c(
  "size_w_lag1",
  "roa_w_lag1",
  "delta_log_sales_w_lag1",
  "leverage_w_lag1",
  "cash_ratio_w_lag1",
  "interest_burden_w_lag1",
  "tangibility_w_lag1",
  "dividend_payer_lag1",
  "market_to_assets_w_lag1"
)

# Extract variables
corr_data <- as.data.frame(
  baseline_data[, ..corr_vars]
)

# Pearson correlation matrix
cor_matrix <- cor(
  corr_data,
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Number of observations underlying each correlation
n_matrix <- crossprod(
  !is.na(as.matrix(corr_data))
)

dimnames(n_matrix) <- list(corr_vars, corr_vars)

# Display results
cat("\nPEARSON CORRELATION MATRIX\n")
print(round(cor_matrix, 3))

cat("\nPAIRWISE OBSERVATION COUNTS\n")
print(n_matrix)




revised_controls <- c(
  "size_w_lag1",
  "roa_w_lag1",
  "delta_log_sales_w_lag1",
  "leverage_w_lag1",
  "cash_ratio_w_lag1",
  "tangibility_w_lag1",
  "dividend_payer_lag1",
  "market_to_assets_w_lag1"
)

# ================================================================
# 45. PREPARE REVISED CONTROL SAMPLE
# ================================================================

vif_sample <- baseline_data[
  complete.cases(baseline_data[, ..revised_controls])
]

cat("Observations:", nrow(vif_sample), "\n")
cat("Unique firms:", uniqueN(vif_sample$gvkey), "\n")

# ================================================================
# 46. CALCULATE VIF WITHOUT ADDITIONAL PACKAGES
# ================================================================

vif_results <- sapply(revised_controls, function(var) {
  
  other_vars <- setdiff(revised_controls, var)
  
  vif_formula <- as.formula(
    paste(var, "~", paste(other_vars, collapse = " + "))
  )
  
  vif_model <- lm(
    vif_formula,
    data = vif_sample
  )
  
  1 / (1 - summary(vif_model)$r.squared)
})

vif_results <- sort(vif_results, decreasing = TRUE)

print(round(vif_results, 3))


# ================================================================
# 47. REVISED INTENSITY MODEL: t+1
# ================================================================

sample_int_t1_revised <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(adjusted_repurchase_intensity_w) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

cat("Observations:", nrow(sample_int_t1_revised), "\n")
cat("Unique firms:", uniqueN(sample_int_t1_revised$gvkey), "\n")


# Estimate revised model
lpm_int_t1_revised <- feols(
  layoff_t1 ~ adjusted_repurchase_intensity_w +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_int_t1_revised,
  cluster = ~gvkey
)

summary(lpm_int_t1_revised)


# ================================================================
# 49. CONTROLLED LPM: EXECUTION, t+1
# ================================================================

sample_exec_t1_ctrl <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(adjusted_repurchases) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

lpm_exec_t1_ctrl <- feols(
  layoff_t1 ~ adjusted_repurchases +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_exec_t1_ctrl,
  cluster = ~gvkey
)

summary(lpm_exec_t1_ctrl)


# ================================================================
# 50. CONTROLLED LPM: ANNOUNCEMENT, t+1
# ================================================================

sample_ann_t1_ctrl <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(repurchase_announcement) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

lpm_ann_t1_ctrl <- feols(
  layoff_t1 ~ repurchase_announcement +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_ann_t1_ctrl,
  cluster = ~gvkey
)

summary(lpm_ann_t1_ctrl)

# ================================================================
# 51. CONTROLLED LPM: INTENSITY, t+2
# ================================================================

sample_int_t2_ctrl <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(adjusted_repurchase_intensity_w) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

lpm_int_t2_ctrl <- feols(
  layoff_t2 ~ adjusted_repurchase_intensity_w +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_int_t2_ctrl,
  cluster = ~gvkey
)

summary(lpm_int_t2_ctrl)


# ================================================================
# 52. CONTROLLED LPM: EXECUTION, t+2
# ================================================================

sample_exec_t2_ctrl <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(adjusted_repurchases) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

lpm_exec_t2_ctrl <- feols(
  layoff_t2 ~ adjusted_repurchases +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_exec_t2_ctrl,
  cluster = ~gvkey
)

summary(lpm_exec_t2_ctrl)


# ================================================================
# 53. CONTROLLED LPM: ANNOUNCEMENT, t+2
# ================================================================

sample_ann_t2_ctrl <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(repurchase_announcement) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

lpm_ann_t2_ctrl <- feols(
  layoff_t2 ~ repurchase_announcement +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_ann_t2_ctrl,
  cluster = ~gvkey
)

summary(lpm_ann_t2_ctrl)



# ================================================================
# 54. CONTROLLED LPM: INTENSITY, t+3
# ================================================================

sample_int_t3_ctrl <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(adjusted_repurchase_intensity_w) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

lpm_int_t3_ctrl <- feols(
  layoff_t3 ~ adjusted_repurchase_intensity_w +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_int_t3_ctrl,
  cluster = ~gvkey
)

summary(lpm_int_t3_ctrl)


# ================================================================
# 55. CONTROLLED LPM: EXECUTION, t+3
# ================================================================

sample_exec_t3_ctrl <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(adjusted_repurchases) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

lpm_exec_t3_ctrl <- feols(
  layoff_t3 ~ adjusted_repurchases +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_exec_t3_ctrl,
  cluster = ~gvkey
)

summary(lpm_exec_t3_ctrl)


# ================================================================
# 56. CONTROLLED LPM: ANNOUNCEMENT, t+3
# ================================================================

sample_announcement_t3_ctrl <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(repurchase_announcement) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

lpm_announcement_t3_ctrl <- feols(
  layoff_t3 ~ repurchase_announcement +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_announcement_t3_ctrl,
  cluster = ~gvkey
)

summary(lpm_announcement_t3_ctrl)

# ================================================================
# 57. CONTROLLED LOGIT: INTENSITY, t+1
# ================================================================

sample_int_t1_ctrl <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(adjusted_repurchase_intensity_w) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

logit_int_t1_ctrl <- feglm(
  layoff_t1 ~ adjusted_repurchase_intensity_w +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_int_t1_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_int_t1_ctrl)

# ================================================================
# 58. CONTROLLED LOGIT: EXEC, t+1
# ================================================================
sample_exec_t1_ctrl <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(adjusted_repurchases) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]


logit_exec_t1_ctrl <- feglm(
  layoff_t1 ~ adjusted_repurchases +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_exec_t1_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_exec_t1_ctrl)



# ================================================================
# 59. CONTROLLED LOGIT: ANNOUNCE, t+1
# ================================================================
sample_announcement_t1_ctrl <- baseline_data[
  !is.na(layoff_t1) &
    !is.na(repurchase_announcement) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

logit_announcement_t1_ctrl <- feglm(
  layoff_t1 ~ repurchase_announcement +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_announcement_t1_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_announcement_t1_ctrl)


# ================================================================
# 60. CONTROLLED LOGIT: INTENSITY, t+2
# ================================================================

sample_int_t2_ctrl <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(adjusted_repurchase_intensity_w) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

logit_int_t2_ctrl <- feglm(
  layoff_t2 ~ adjusted_repurchase_intensity_w +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_int_t2_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_int_t2_ctrl)



# ================================================================
# 61. CONTROLLED LOGIT: EXECUTION, t+2
# ================================================================

sample_exec_t2_ctrl <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(adjusted_repurchases) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

logit_exec_t2_ctrl <- feglm(
  layoff_t2 ~ adjusted_repurchases +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_exec_t2_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_exec_t2_ctrl)



# ================================================================
# 62. CONTROLLED LOGIT: ANNOUNCEMENT, t+2
# ================================================================

sample_announcement_t2_ctrl <- baseline_data[
  !is.na(layoff_t2) &
    !is.na(repurchase_announcement) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

logit_announcement_t2_ctrl <- feglm(
  layoff_t2 ~ repurchase_announcement +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_announcement_t2_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_announcement_t2_ctrl)


# ================================================================
# 63. CONTROLLED LOGIT: INTENSITY, t+3
# ================================================================

sample_int_t3_ctrl <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(adjusted_repurchase_intensity_w) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

logit_int_t3_ctrl <- feglm(
  layoff_t3 ~ adjusted_repurchase_intensity_w +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_int_t3_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_int_t3_ctrl)


# ================================================================
# 64. CONTROLLED LOGIT: EXECUTION, t+3
# ================================================================

sample_exec_t3_ctrl <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(adjusted_repurchases) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

logit_exec_t3_ctrl <- feglm(
  layoff_t3 ~ adjusted_repurchases +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_exec_t3_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_exec_t3_ctrl)


# ================================================================
# 65. CONTROLLED LOGIT: ANNOUNCEMENT, t+3
# ================================================================

sample_announcement_t3_ctrl <- baseline_data[
  !is.na(layoff_t3) &
    !is.na(repurchase_announcement) &
    !is.na(size_w_lag1) &
    !is.na(roa_w_lag1) &
    !is.na(delta_log_sales_w_lag1) &
    !is.na(leverage_w_lag1) &
    !is.na(cash_ratio_w_lag1) &
    !is.na(tangibility_w_lag1) &
    !is.na(dividend_payer_lag1) &
    !is.na(market_to_assets_w_lag1)
]

logit_announcement_t3_ctrl <- feglm(
  layoff_t3 ~ repurchase_announcement +
    size_w_lag1 +
    roa_w_lag1 +
    delta_log_sales_w_lag1 +
    leverage_w_lag1 +
    cash_ratio_w_lag1 +
    tangibility_w_lag1 +
    dividend_payer_lag1 +
    market_to_assets_w_lag1 |
    gvkey + fyear,
  data = sample_announcement_t3_ctrl,
  family = binomial("logit"),
  cluster = ~gvkey
)

summary(logit_announcement_t3_ctrl)

# ================================================================
# 66. COLLECT ALL 18 CONTROLLED REGRESSION MODELS
# ================================================================

models <- list(
  
  # ---------------- LPM ----------------
  
  lpm_int_t1_revised = lpm_int_t1_revised,
  lpm_exec_t1_ctrl = lpm_exec_t1_ctrl,
  lpm_ann_t1_ctrl = lpm_ann_t1_ctrl,
  
  lpm_int_t2_ctrl = lpm_int_t2_ctrl,
  lpm_exec_t2_ctrl = lpm_exec_t2_ctrl,
  lpm_ann_t2_ctrl = lpm_ann_t2_ctrl,
  
  lpm_int_t3_ctrl = lpm_int_t3_ctrl,
  lpm_exec_t3_ctrl = lpm_exec_t3_ctrl,
  lpm_announcement_t3_ctrl = lpm_announcement_t3_ctrl,
  
  # ---------------- LOGIT ----------------
  
  logit_int_t1_ctrl = logit_int_t1_ctrl,
  logit_exec_t1_ctrl = logit_exec_t1_ctrl,
  logit_announcement_t1_ctrl = logit_announcement_t1_ctrl,
  
  logit_int_t2_ctrl = logit_int_t2_ctrl,
  logit_exec_t2_ctrl = logit_exec_t2_ctrl,
  logit_announcement_t2_ctrl = logit_announcement_t2_ctrl,
  
  logit_int_t3_ctrl = logit_int_t3_ctrl,
  logit_exec_t3_ctrl = logit_exec_t3_ctrl,
  logit_announcement_t3_ctrl = logit_announcement_t3_ctrl
)

# Verify
length(models)
names(models)

# ================================================================
# 67. FULL REGRESSION RESULTS
# ================================================================



full_results <- rbindlist(
  lapply(names(models), function(model_name) {
    
    model <- models[[model_name]]
    model_summary <- summary(model)
    coefficients <- model_summary$coeftable
    
    data.table(
      model = model_name,
      estimator = ifelse(
        grepl("^lpm_", model_name), "LPM", "Logit"
      ),
      horizon = sub(".*_(t[123])_.*$", "\\1", model_name),
      variable = rownames(coefficients),
      estimate = coefficients[, 1],
      std_error = coefficients[, 2],
      statistic = coefficients[, 3],
      p_value = coefficients[, 4],
      observations = nobs(model),
      firm_fixed_effects = "Yes",
      year_fixed_effects = "Yes",
      controls = "Yes"
    )
  })
)

# Statistical significance
full_results[
  ,
  significance := fifelse(
    p_value < 0.01, "***",
    fifelse(
      p_value < 0.05, "**",
      fifelse(p_value < 0.10, "*", "")
    )
  )
]

# Inspect
dim(full_results)
head(full_results)

# ================================================================
# 68. MAIN RESULTS TABLE
# ================================================================

focal_variables <- c(
  
  lpm_int_t1_revised = "adjusted_repurchase_intensity_w",
  lpm_exec_t1_ctrl = "adjusted_repurchases",
  lpm_ann_t1_ctrl = "repurchase_announcement",
  
  lpm_int_t2_ctrl = "adjusted_repurchase_intensity_w",
  lpm_exec_t2_ctrl = "adjusted_repurchases",
  lpm_ann_t2_ctrl = "repurchase_announcement",
  
  lpm_int_t3_ctrl = "adjusted_repurchase_intensity_w",
  lpm_exec_t3_ctrl = "adjusted_repurchases",
  lpm_announcement_t3_ctrl = "repurchase_announcement",
  
  logit_int_t1_ctrl = "adjusted_repurchase_intensity_w",
  logit_exec_t1_ctrl = "adjusted_repurchases",
  logit_announcement_t1_ctrl = "repurchase_announcement",
  
  logit_int_t2_ctrl = "adjusted_repurchase_intensity_w",
  logit_exec_t2_ctrl = "adjusted_repurchases",
  logit_announcement_t2_ctrl = "repurchase_announcement",
  
  logit_int_t3_ctrl = "adjusted_repurchase_intensity_w",
  logit_exec_t3_ctrl = "adjusted_repurchases",
  logit_announcement_t3_ctrl = "repurchase_announcement"
)

# Create lookup table
focal_lookup <- data.table(
  model = names(focal_variables),
  variable = unname(focal_variables)
)

# Extract focal coefficients
main_results <- merge(
  full_results,
  focal_lookup,
  by = c("model", "variable"),
  all = FALSE
)

# Readable variable names
main_results[
  ,
  measure := fcase(
    variable == "adjusted_repurchase_intensity_w",
    "Repurchase intensity",
    
    variable == "adjusted_repurchases",
    "Repurchase execution",
    
    variable == "repurchase_announcement",
    "Repurchase announcement"
  )
]

# Order results
setorder(main_results, estimator, horizon, measure)

# Select presentation columns
main_results <- main_results[
  ,
  .(
    estimator,
    measure,
    horizon,
    estimate,
    std_error,
    statistic,
    p_value,
    significance,
    observations,
    firm_fixed_effects,
    year_fixed_effects,
    controls
  )
]

main_results


# ================================================================
# 69. EXPORT RESULTS
# ================================================================

results_folder <- file.path(
  DATA_FOLDER,
  "regression_results"
)

dir.create(
  results_folder,
  recursive = TRUE,
  showWarnings = FALSE
)

# Main table: focal buyback variables
fwrite(
  main_results,
  file.path(
    results_folder,
    "controlled_main_results.csv"
  )
)

# Full table: all coefficients, including controls
fwrite(
  full_results,
  file.path(
    results_folder,
    "controlled_full_results.csv"
  )
)

# Save all estimated models
saveRDS(
  models,
  file.path(
    results_folder,
    "controlled_models.rds"
  )
)

# Confirm files
list.files(results_folder)

# ================================================================
# 70. VERIFY EXPORTED FILES
# ================================================================

main_check <- fread(
  file.path(
    results_folder,
    "controlled_main_results.csv"
  )
)

full_check <- fread(
  file.path(
    results_folder,
    "controlled_full_results.csv"
  )
)

cat("Number of models:", length(models), "\n")
cat("Main table dimensions:", dim(main_check), "\n")
cat("Full table dimensions:", dim(full_check), "\n")

# Check model coverage
table(main_check$estimator, main_check$horizon)

# Display main results
main_check