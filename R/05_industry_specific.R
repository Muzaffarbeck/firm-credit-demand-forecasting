# Industry-specific models: does training one model per sector beat
# the general model, on the same firms?
# LightGBM only, for faster run


# CONCLUSION (from results printed by this script):
#   - only utilities gained from training a separate model per sector
#     (+3.1 pp, 0.081 -> 0.112); every other sector was flat or worse
#   - specialization loses more from smaller training data than it
#     gains from sector-specific patterns, except in utilities, which
#     is structurally distinct
#   - retail and accommodation/food stay the least predictable sectors
#     either way - reflects the 2020-22 COVID disruption
#   - R2_general_model is the SAME production model (0.054 overall),
#     just scored on one sector at a time - not a new/different model
#   - general model = same recipe trained fresh here (not reused from
#     script 3), scored per sector as the comparison baseline. Numbers
#     differ from the 0.054 headline because each is scored on one
#     sector only, not the full test set - different denominator, so not
#     directly comparable to 0.054.


# Input : databank.rds
# Output: results_industry_specific.csv


library(data.table)
library(lightgbm)

# run from the project root (folder that holds the input csv files)
TEST_FROM <- 2020

dt <- readRDS("databank.rds")
setorder(dt, idnr, closdate_year)

dt[, own_confidence := fcase(
  industry %in% 31:33,      de_industry_confidence,
  industry == 23,           de_construction_confidence,
  industry %in% c(44, 45),  de_retail_confidence,
  industry %in% c(48, 49, 51, 54, 56), de_services_confidence,
  default = de_economic_sentiment_index
)]
dt[, own_confidence_x_leverage := own_confidence * longterm_debt_to_assets]

FIRM <- c(grep("_to_assets$|_share$|_ratio$|_of_debt_longterm$|_of_longterm$", names(dt), value = TRUE),
          grep("^change_", names(dt), value = TRUE),
          "growth_lastyear", "log_total_assets", "log_longterm_debt", "log_employees",
          "size_rank", "firm_age", "years_observed",
          "has_negative_equity", "has_almost_no_debt", "unit_suspect")
TEXT <- c("dec_tone", "dec_negative_share", "dec_uncertain_share", "dec_credit_share",
          "change_dec_tone", "annual_tone", "annual_negative_share",
          "annual_uncertain_share", "annual_credit_share",
          "tone_range_within_year", "change_annual_tone")
NEW <- c("own_confidence", "own_confidence_x_leverage")

FIRM  <- setdiff(unique(FIRM[FIRM %in% names(dt)]), TEXT)
MACRO <- setdiff(grep("^(ifo_|de_)", names(dt), value = TRUE), NEW)
FEATS <- c(FIRM, "type", MACRO, NEW)   # industry itself dropped - each model is one industry

dt[, industry := as.integer(industry)]
dt[, type     := as.integer(as.factor(type))]

NAICS <- c("11"="Agriculture","21"="Mining","22"="Utilities","23"="Construction",
           "31"="Manufacturing","32"="Manufacturing","33"="Manufacturing",
           "42"="Wholesale","44"="Retail","45"="Retail","48"="Transport","49"="Transport",
           "51"="Information","52"="Finance","53"="Real estate","54"="Prof. services",
           "55"="Holdings","56"="Admin services","61"="Education","62"="Health",
           "71"="Arts","72"="Accommodation/food","81"="Other services","92"="Public admin")
dt[, sector := NAICS[as.character(industry)]]

tr_all <- dt[closdate_year <  TEST_FROM]
te_all <- dt[closdate_year >= TEST_FROM]
ybar <- mean(tr_all$ncliGrowthNextYear, na.rm = TRUE)

oos_r2 <- function(y, p) 1 - sum((y-p)^2, na.rm=TRUE)/sum((y-ybar)^2, na.rm=TRUE)
mat <- function(d, f) as.matrix(d[, ..f])
PAR <- list(objective="regression", learning_rate=0.05, num_leaves=31,
            min_data_in_leaf=100, feature_fraction=0.7, lambda_l2=1,
            bagging_fraction=0.8, bagging_freq=1, verbosity=-1, num_threads=4)

# the general model, for comparison - trained on everyone, same features
gen_m <- lgb.train(PAR, lgb.Dataset(mat(tr_all, FEATS), label = tr_all$ncliGrowthNextYear,
                                    categorical_feature = "type"), nrounds = 300)
te_all[, p_general := predict(gen_m, mat(te_all, FEATS))]

# one model per sector with enough data to train on reliably
sectors <- tr_all[, .N, by = sector][N > 20000, sector]

results <- rbindlist(lapply(sectors, function(s) {
  tr_s <- tr_all[sector == s]; te_s <- te_all[sector == s]
  if (nrow(tr_s) < 10000 || nrow(te_s) < 2000) return(NULL)   # too small to trust

  m <- lgb.train(PAR, lgb.Dataset(mat(tr_s, FEATS), label = tr_s$ncliGrowthNextYear,
                                  categorical_feature = "type"), nrounds = 300)
  p_specific <- predict(m, mat(te_s, FEATS))

  cat(s, "- general R2:", round(oos_r2(te_s$ncliGrowthNextYear, te_s$p_general), 4),
      "| sector R2:", round(oos_r2(te_s$ncliGrowthNextYear, p_specific), 4), "\n")

  data.table(sector = s, n_train = nrow(tr_s), n_test = nrow(te_s),
             R2_general_model = oos_r2(te_s$ncliGrowthNextYear, te_s$p_general),
             R2_sector_model  = oos_r2(te_s$ncliGrowthNextYear, p_specific))
}))
results[, gain_from_specific := R2_sector_model - R2_general_model]
setorder(results, -R2_sector_model)
print(results)
fwrite(results, "results_industry_specific.csv")
cat("\nsaved results_industry_specific.csv\n")
