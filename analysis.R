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


# Create exact future fiscal-year matches
for (k in 1:3) {
  
  future_layoffs <- event_panel[
    ,
    .(
      gvkey,
      fyear = fyear - k,
      future_layoff = layoff
    )
  ]
  
  setnames(
    future_layoffs,
    "future_layoff",
    paste0("layoff_t", k)
  )
  
  panel[
    future_layoffs,
    on = .(gvkey, fyear),
    (paste0("layoff_t", k)) := get(
      paste0("i.layoff_t", k)
    )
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
