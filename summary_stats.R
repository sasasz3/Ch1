
library(data.table)
library(readxl)
library(stringr)
library(lubridate)

source("config.R")
source("reusable_functions.R")

# Load panel with repurchase executions and layoff dummy variable
panel <- readRDS(
  file.path(
    DATA_FOLDER,
    "panel.rds"
  )
)

# Load raw controls data
controls <- read_excel(
  file.path(
    DATA_FOLDER,
    "controls.xlsx"
  )
)

setDT(panel)
setDT(controls)

# Clean controls dataset
clean_and_rename(controls)
fix_gvkey(controls)

controls[, gvkey := as.character(gvkey)]
controls[, fyear := as.integer(fyear)]

panel[, gvkey := as.character(gvkey)]
panel[, fyear := as.integer(as.character(fyear))]

# Check missing keys
if (anyNA(controls$gvkey) || anyNA(controls$fyear)) {
  stop("Missing GVKEY or fiscal year values in controls dataset.")
}

if (anyNA(panel$gvkey) || anyNA(panel$fyear)) {
  stop("Missing GVKEY or fiscal year values in panel.")
}


# Count duplicates before removal
duplicates_before <- controls[
  ,
  .N,
  by = .(gvkey, fyear)
][N > 1]

print(duplicates_before)





# Retain the first observation for each firm-year

controls <- controls[
  !duplicated(controls, by = c("gvkey", "fyear"))
]

# Check remaining duplicates
duplicates_after <- controls[
  ,
  .N,
  by = .(gvkey, fyear)
][N > 1]

print(duplicates_after)

stopifnot(nrow(duplicates_after) == 0)

rm(duplicates_before, duplicates_after)


# Check panel uniqueness
panel_duplicates <- panel[
  ,
  .N,
  by = .(gvkey, fyear)
][N > 1]

print(panel_duplicates)

if (nrow(panel_duplicates) > 0) {
  stop("Panel contains duplicate GVKEY-fyear observations.")
}

rm(panel_duplicates)



# merge controls onto the panel
setorder(panel, gvkey, fyear)

# Identify variables already present in panel
overlapping_vars <- intersect(
  setdiff(names(controls), c("gvkey", "fyear")),
  names(panel)
)

# Identify variables missing from panel
join_vars <- setdiff(
  names(controls),
  c("gvkey", "fyear", names(panel))
)

cat(
  "\nVariables already present in panel:",
  length(overlapping_vars), "\n"
)

print(overlapping_vars)

cat(
  "\nNew variables to be added:",
  length(join_vars), "\n"
)

print(join_vars)

if (length(join_vars) > 0) {
  
  panel[
    controls,
    on = .(gvkey, fyear),
    (join_vars) := mget(paste0("i.", join_vars))
  ]
  
}


# Check that all new variables were added
stopifnot(
  length(setdiff(join_vars, names(panel))) == 0
)

# Check that firm-year uniqueness is preserved
stopifnot(
  panel[, .N, by = .(gvkey, fyear)][, all(N == 1)]
)

# Check panel dimensions
cat("Final panel observations:", nrow(panel), "\n")
cat("Final panel variables:", ncol(panel), "\n")


missing_controls <- data.table(
  variable = join_vars,
  missing = sapply(panel[, ..join_vars], function(x) sum(is.na(x))),
  non_missing = sapply(panel[, ..join_vars], function(x) sum(!is.na(x)))
)

print(missing_controls)

# AUDIT ADDED CONTROL VARIABLES
#--------------------------------------------------------------

audit_vars <- c(
  "act",
  "ap",
  "at",
  "ceq",
  "ch",
  "che",
  "dlc",
  "dltt",
  "invt",
  "ivst",
  "lct",
  "ppent",
  "rect",
  "dvc",
  "ib",
  "ni",
  "oibdp",
  "sale",
  "xint",
  "xrd",
  "xsga",
  "aqc",
  "capx",
  "dltis",
  "dltr",
  "dv",
  "oancf",
  "sstk",
  "csho",
  "emp",
  "prcc_f"
)



# Check which variables are available
missing_raw_vars <- setdiff(audit_vars, names(panel))

if (length(missing_raw_vars) > 0) {
  stop(
    "The following Compustat variables are missing: ",
    paste(missing_raw_vars, collapse = ", ")
  )
}

# Missing-value audit
control_audit <- data.table(
  variable = audit_vars,
  observations = nrow(panel),
  non_missing = sapply(
    audit_vars,
    function(x) sum(!is.na(panel[[x]]))
  ),
  missing = sapply(
    audit_vars,
    function(x) sum(is.na(panel[[x]]))
  )
)

print(control_audit)


# Retain only variables available in the panel
audit_vars <- intersect(audit_vars, names(panel))

# Generate descriptive audit statistics
variable_audit <- panel[
  ,
  lapply(
    .SD,
    function(x) {
      c(
        n_nonmissing = sum(!is.na(x)),
        n_missing = sum(is.na(x)),
        n_zero = sum(x == 0, na.rm = TRUE),
        n_negative = sum(x < 0, na.rm = TRUE),
        median = median(x, na.rm = TRUE),
        p99 = quantile(x, 0.99, na.rm = TRUE),
        max = max(x, na.rm = TRUE)
      )
    }
  ),
  .SDcols = audit_vars
]

variable_audit


# Firm size
panel[
  at > 0,
  size := log(at)
]

# Return on assets
panel[
  at > 0,
  roa := ni / at
]

# Leverage
panel[
  at > 0,
  leverage := (dltt + dlc) / at
]

# Flag negative reported leverage
panel[, negative_leverage_flag := as.integer(
  !is.na(leverage) & leverage < 0
)]

# Treat unresolved negative leverage as missing
panel[
  negative_leverage_flag == 1,
  leverage := NA_real_
]


# Cash holdings
panel[
  at > 0,
  cash_ratio := che / at
]

panel[, negative_cash_flag := as.integer(
  !is.na(cash_ratio) & cash_ratio < 0
)]

panel[
  negative_cash_flag == 1L,
  cash_ratio := 0
]

# Ensure chronological ordering
setorder(panel, gvkey, fyear)


# Sales
panel[, log_sales := fifelse(
  !is.na(sale) & sale > 0,
  log(sale),
  NA_real_
)]


# change in log sales (annual sales growth)
panel[, sale_lag1 := shift(sale, n = 1L, type = "lag"),
      by = gvkey]

panel[, fyear_lag1 := shift(fyear, n = 1L, type = "lag"),
      by = gvkey]

# Only use the preceding fiscal year
panel[fyear - fyear_lag1 != 1L, sale_lag1 := NA_real_]

panel[, delta_log_sales := fifelse(
  !is.na(sale) & sale > 0 &
    !is.na(sale_lag1) & sale_lag1 > 0,
  log(sale) - log(sale_lag1),
  NA_real_
)]

panel[, DEC := fifelse(
  !is.na(sale) & sale > 0 &
    !is.na(sale_lag1) & sale_lag1 > 0,
  as.integer(sale < sale_lag1),
  NA_integer_
)]

#  Asset intensity
panel[
  !is.na(at) & at > 0 &
    !is.na(sale) & sale > 0,
  logAINT := log(at / sale)
]


# Market value of equity
panel[
  !is.na(csho) & !is.na(prcc_f),
  market_equity := csho * prcc_f
] 


# Market-to-book equity
panel[, market_to_book := fifelse(
  !is.na(market_equity) & market_equity >= 0 &
    !is.na(ceq) & ceq > 0,
  market_equity / ceq,
  NA_real_
)]



# Tobin q
panel[, market_to_assets := fifelse(
  !is.na(at) & at > 0 &
    !is.na(ceq) &
    !is.na(market_equity),
  (at - ceq + market_equity) / at,
  NA_real_
)]


# Investment intensity
panel[
  at > 0,
  investment := capx / at
]

# Tangibility
panel[
  at > 0,
  tangibility := ppent / at
]



# R&D intensity
panel[
  at > 0,
  rd_intensity := xrd / at
]

# SG&A intensity
panel[
  !is.na(xsga) & !is.na(sale) & sale > 0,
  sga_intensity := xsga / sale
]

# Flag negative reported SG&A intensity
panel[, negative_sga_flag := as.integer(
  !is.na(sga_intensity) & sga_intensity < 0
)]

# Treat unresolved negative SG&A as missing
panel[
  negative_sga_flag == 1,
  sga_intensity := NA_real_
]

# 14. Interest burden
panel[
  at > 0,
  interest_burden := xint / at
]



# 15. Operating cashflow 
panel[
  at > 0,
  operating_cash_flow := oancf / at
]

# 15. Employee size
# Natural logarithm of number of employees
panel[
  !is.na(emp) & emp > 0,
  employee_size := log(emp)
]

# 16. Dividend payer
# 1 = firm pays common dividends
# 0 = firm does not pay common dividends
panel[
  !is.na(dvc),
  dividend_payer := as.integer(dvc > 0)
]




winsorize_1_99 <- function(x) {
  
  valid <- is.finite(x)
  
  if (sum(valid) < 2L) {
    return(x)
  }
  
  bounds <- quantile(
    x[valid],
    probs = c(0.01, 0.99),
    na.rm = TRUE,
    names = FALSE
  )
  
  x[valid] <- pmax(
    pmin(x[valid], bounds[2]),
    bounds[1]
  )
  
  return(x)
  
}

# Variables to winsorise

winsorise_vars <- c(
  "size",
  "roa",
  "leverage",
  "cash_ratio",
  "log_sales",
  "delta_log_sales",
  "logAINT",
  "market_to_book",
  "market_to_assets",
  "investment",
  "tangibility",
  "rd_intensity",
  "sga_intensity",
  "interest_burden",
  "operating_cash_flow",
  "employee_size"
)


# Check that all variables exist
missing_winsor_vars <- setdiff(
  winsorise_vars,
  names(panel)
)

if (length(missing_winsor_vars) > 0) {
  stop(
    "Variables missing for winsorisation: ",
    paste(missing_winsor_vars, collapse = ", ")
  )
}


# ------------------------------------------------
# 13.2 Generate winsorised versions
# ------------------------------------------------

for (v in winsorise_vars) {
  
  new_name <- paste0(v, "_w")
  
  set(
    panel,
    j = new_name,
    value = winsorize_1_99(panel[[v]])
  )
  
}


# ================================================================
# 14. CHECK WINSORISATION
# ================================================================

winsor_check <- rbindlist(
  lapply(winsorise_vars, function(v) {
    
    w <- paste0(v, "_w")
    
    x <- panel[[v]]
    y <- panel[[w]]
    
    valid_x <- x[is.finite(x)]
    valid_y <- y[is.finite(y)]
    
    data.table(
      variable = v,
      
      original_min = if (length(valid_x) > 0) min(valid_x) else NA_real_,
      winsor_min = if (length(valid_y) > 0) min(valid_y) else NA_real_,
      
      original_max = if (length(valid_x) > 0) max(valid_x) else NA_real_,
      winsor_max = if (length(valid_y) > 0) max(valid_y) else NA_real_,
      
      original_mean = if (length(valid_x) > 0) mean(valid_x) else NA_real_,
      winsor_mean = if (length(valid_y) > 0) mean(valid_y) else NA_real_,
      
      observations_changed = sum(
        x != y,
        na.rm = TRUE
      )
    )
    
  })
)


print(winsor_check)


# ================================================================
# 15. DEFINE REGRESSION CONTROL SPECIFICATIONS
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

# Check that all controls exist

missing_control_vars <- setdiff(
  control_vars,
  names(panel)
)

if (length(missing_control_vars) > 0) {
  stop(
    "The following regression controls are missing: ",
    paste(missing_control_vars, collapse = ", ")
  )
}


# Check for non-finite values in regression controls

non_finite_controls <- control_vars[
  sapply(control_vars, function(v) {
    any(!is.na(panel[[v]]) & !is.finite(panel[[v]]))
  })
]

if (length(non_finite_controls) > 0) {
  stop(
    "Non-finite values found in: ",
    paste(non_finite_controls, collapse = ", ")
  )
}

# ================================================================
# 16. DESCRIPTIVE AUDIT OF REGRESSION CONTROLS
# ================================================================

control_audit <- rbindlist(
  lapply(control_vars, function(v) {
    
    x <- panel[[v]]
    valid <- x[is.finite(x)]
    
    data.table(
      variable = v,
      observations = length(x),
      non_missing = sum(!is.na(x)),
      missing = sum(is.na(x)),
      non_finite = sum(!is.na(x) & !is.finite(x)),
      mean = if (length(valid) > 0) mean(valid) else NA_real_,
      median = if (length(valid) > 0) median(valid) else NA_real_,
      p1 = if (length(valid) > 0)
        as.numeric(quantile(valid, 0.01)) else NA_real_,
      p99 = if (length(valid) > 0)
        as.numeric(quantile(valid, 0.99)) else NA_real_
    )
    
  })
)

print(control_audit)



# Check firm-year uniqueness

stopifnot(
  panel[, .N, by = .(gvkey, fyear)][, all(N == 1)]
)


# Check all regression controls exist

stopifnot(
  all(control_vars %in% names(panel))
)


# Save final panel

saveRDS(
  panel,
  file.path(DATA_FOLDER, "panel_with_controls.rds")
)


cat("\nCONTROLS CONSTRUCTION COMPLETED\n")
cat("Panel observations:", nrow(panel), "\n")
cat("Panel variables:", ncol(panel), "\n")
cat("Number of regression controls:", length(control_vars), "\n")
cat(
  "Saved to:",
  file.path(DATA_FOLDER, "panel_with_controls.rds"),
  "\n"
)