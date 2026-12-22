# Script 1: preparing the data for next stages
# Reads the data, builds/declares the variables,
# saves everything as databank.rds for the next stages
# input - A_FirmData.csv, B_MacroConfidenceData.csv
# output - databank.rds
# runtime - less than a minute

library(data.table)
# run from the project root (folder that holds the input csv files)

# LOAD AND SORT

dt <- fread("A_FirmData.csv")
setorder(dt, idnr, closdate_year)

# flag firms with very large assets (units error in the raw BvD data)
dt[, unit_suspect := as.integer(toas > 1e5)]

# turn 0 into NA so division by zero will not happen in next stages
zna <- function(x) fifelse(x == 0, NA_real_, as.numeric(x))
ta <- zna(dt$toas)

# VARIABLES

# debt ratios of the firm
dt[, longterm_debt_to_assets   := ncli / ta]
dt[, bank_loans_to_assets      := ltdb / ta]
dt[, shortterm_debt_to_assets  := culi / ta]
dt[, total_debt_to_assets      := (ncli + culi) / ta]
dt[, share_of_debt_longterm    := ncli / zna(ncli + culi)]
dt[, current_ratio             := cuas / zna(culi)]
dt[, bank_share_of_longterm    := ltdb / zna(ncli)]

# asset & equity ratios
dt[, equity_to_assets          := shfd / ta]
dt[, cash_to_assets            := cash / ta]
dt[, inventory_to_assets       := stok / ta]
dt[, receivables_to_assets     := debt / ta]
dt[, fixed_assets_share        := fias / ta]
dt[, tangible_assets_share     := tfas / ta]
dt[, current_assets_share      := cuas / ta]
dt[, provisions_to_assets      := prov / ta]
dt[, supplier_debt_to_assets   := cred / ta]

# log linearization to compress highly skewed data
dt[, log_total_assets     := log1p(pmax(toas, 0))]
dt[, log_longterm_debt    := log1p(pmax(ncli, 0))]
dt[, log_employees        := log1p(pmax(empl, 0))]

# other info
dt[, has_negative_equity  := as.integer(shfd < 0)]
dt[, has_almost_no_debt   := as.integer(ncli < 0.01 * toas)]
dt[, firm_age             := closdate_year - year(as.IDate(dateinc))]
dt[  firm_age < 0 | firm_age > 200, firm_age := NA_integer_]
dt[, industry             := as.integer(naics_core_code %/% 100)]

# size rank, robust to the units error

dt[, size_rank := frank(toas, na.last = "keep") / .N,
   by = .(closdate_year, unit_suspect)]

# PREPARING THE DATA FOR NEXT STEPS

dt[, prev_year := shift(closdate_year), by = idnr]  # fetches previous year's filings
dt[, gap_ok := !is.na(prev_year) & closdate_year - prev_year == 1] # checks if previous filing is exactly 1 year before

# last year's debt growth
dt[, growth_lastyear := shift(ncliGrowthNextYear), by = idnr]
dt[gap_ok == FALSE, growth_lastyear := NA_real_] # blanks it where the gap check failed in previous step

# one-year changes in balance sheet items, capped at +-400% to avoid super high percentages
for (v in c("toas", "ncli", "culi", "cash", "shfd", "fias")) {
  new <- paste0("change_", v)
  dt[, (new) := (get(v) - shift(get(v))) / zna(abs(shift(get(v)))), by = idnr]
  dt[, (new) := pmin(pmax(get(new), -4), 4)]
  dt[gap_ok == FALSE, (new) := NA_real_]
}

# one-year changes in key ratios
for (v in c("longterm_debt_to_assets", "cash_to_assets", "equity_to_assets")) {
  new <- paste0("change_", v)
  dt[, (new) := get(v) - shift(get(v)), by = idnr]
  dt[gap_ok == FALSE, (new) := NA_real_]
}

# how many years we have observation for this firm (past only)
dt[, years_observed := seq_len(.N) - 1L, by = idnr]
dt[, c("prev_year", "gap_ok") := NULL] # drop to avoid future survival information in next steps

# MACRO DATA

macro <- fread("B_MacroConfidenceData.csv")  # load and read the datafile
macro[, date := as.IDate(date)]
macro[, year := year(date)]
inds <- setdiff(names(macro), c("date", "year"))

# December = last macro data available at fiscal year end (no look-ahead)
dec <- macro[month(date) == 12, c("year", inds), with = FALSE]
setorder(dec, year)

# 12-month change
chg <- copy(dec)
chg[, (inds) := lapply(.SD, function(x) x - shift(x)), .SDcols = inds]
setnames(chg, inds, paste0(inds, "_chg"))

# yearly average to make smoother
avg <- macro[, lapply(.SD, mean, na.rm = TRUE), by = year, .SDcols = inds]
setnames(avg, inds, paste0(inds, "_avg"))

# merging step

macro_year <- merge(merge(dec, chg, by = "year"), avg, by = "year")
dt <- merge(dt, macro_year, by.x = "closdate_year", by.y = "year", all.x = TRUE)
setorder(dt, idnr, closdate_year)

# SAVE
saveRDS(dt, "databank.rds")
cat("saved databank.rds:", nrow(dt), "rows,", ncol(dt), "columns\n")
