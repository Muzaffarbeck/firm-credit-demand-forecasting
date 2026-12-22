# Script 3A: LightGBM and other models for comparison
# Trains LightGBM on 7 feature blocks (survey, text, firm, and combinations),
# plus Ridge and Lasso as linear benchmarks, on the improved feature set
# from script 5 (sector-specific survey data x leverage)
# Runtime - 6-8 minutes

# CONCLUSION (from results printed by this script):
#   - firm data drives almost all of the R2; survey and text alone add
#     almost nothing (~0.007) because they are identical for every firm
#     in a year,
#   - 99.11% of the variation is between firms, only 0.89% is between years, which can be explained by text/survey etc
#   - my first winning model (own_confidence x leverage) reaches R2 = 0.053 with LightGBM
#   - OLS is not usable here: only 13 distinct years exist, 30+ variables,
#     not invertible, it does not produce sensible numbers
#     Ridge and LASSO are used instead, as the penalty handles this directly


# Input : databank.rds (1745766 rows, 108 columns)
# Output: results_models.csv (RMSE/R² per model), results_decomp.csv (level vs ranking skill), preds.rds (raw predictions — feeds script 4)

library(data.table)
library(lightgbm)
library(glmnet)

# run from the project root (folder that holds the input csv files)
TEST_FROM <- 2020

dt <- readRDS("databank.rds")
setorder(dt, idnr, closdate_year)

# two features found in script 5 to beat plain firm+survey:
# each firm's own sector confidence instead of the national average,
# and that confidence interacted with leverage (macro sentiment matters
# more for firms carrying more debt)
dt[, own_confidence := fcase(
  industry %in% 31:33,      de_industry_confidence,
  industry == 23,           de_construction_confidence,
  industry %in% c(44, 45),  de_retail_confidence,
  industry %in% c(48, 49, 51, 54, 56), de_services_confidence,
  default = de_economic_sentiment_index
)]
dt[, own_confidence_x_leverage := own_confidence * longterm_debt_to_assets]

# feature groups

FIRM <- c(grep("_to_assets$|_share$|_ratio$|_of_debt_longterm$|_of_longterm$", names(dt), value = TRUE),
          grep("^change_", names(dt), value = TRUE),
          "growth_lastyear", "log_total_assets", "log_longterm_debt", "log_employees",
          "size_rank", "firm_age", "years_observed",
          "has_negative_equity", "has_almost_no_debt", "unit_suspect")

TEXT <- c("dec_tone", "dec_negative_share", "dec_uncertain_share", "dec_credit_share",
          "change_dec_tone", "annual_tone", "annual_negative_share",
          "annual_uncertain_share", "annual_credit_share",
          "tone_range_within_year", "change_annual_tone")

CAT <- c("industry", "type")
NEW <- c("own_confidence", "own_confidence_x_leverage")

FIRM  <- setdiff(unique(FIRM[FIRM %in% names(dt)]), TEXT)
TEXT  <- TEXT[TEXT %in% names(dt)]
MACRO <- grep("^(ifo_|de_)", names(dt), value = TRUE)
MACRO <- setdiff(MACRO, NEW)   # keep the new features as their own thing, not lost in MACRO

dt[, industry := as.integer(industry)]
dt[, type     := as.integer(as.factor(type))]

blocks <- list(
  survey        = MACRO,
  text          = TEXT,
  survey_text   = c(MACRO, TEXT),
  firm          = c(FIRM, CAT),
  firm_survey   = c(FIRM, CAT, MACRO),
  firm_text     = c(FIRM, CAT, TEXT),
  all           = c(FIRM, CAT, MACRO, TEXT),
  best          = c(FIRM, CAT, MACRO, NEW)   # production model
)

# split

tr <- dt[closdate_year <  TEST_FROM]
te <- dt[closdate_year >= TEST_FROM]
ytr  <- tr$ncliGrowthNextYear
yte  <- te$ncliGrowthNextYear
ybar <- mean(ytr, na.rm = TRUE)

oos_r2 <- function(y, p, ref) {
  ok <- !is.na(y) & !is.na(p)
  1 - sum((y[ok] - p[ok])^2) / sum((y[ok] - ref)^2)
}
score <- function(name, p) data.table(model = name,
                                      RMSE = sqrt(mean((yte - p)^2, na.rm = TRUE)),
                                      R2_oos = oos_r2(yte, p, ybar))

RES   <- score("Naive", rep(ybar, length(yte)))
PREDS <- list(naive = rep(ybar, length(yte)))

# tuning: rolling-origin folds, pick the best of 3 configs

mat   <- function(d, f) as.matrix(d[, ..f])
FOLDS <- list(c(2016, 2017), c(2017, 2018), c(2018, 2019))
GRID  <- list(
  list(num_leaves = 31, min_data_in_leaf = 200,  feature_fraction = 0.7, lambda_l2 = 1),
  list(num_leaves = 63, min_data_in_leaf = 500,  feature_fraction = 0.7, lambda_l2 = 1),
  list(num_leaves = 31, min_data_in_leaf = 2000, feature_fraction = 0.5, lambda_l2 = 10)
)
PAR <- function(g) c(g, list(objective = "regression", learning_rate = 0.05,
                             bagging_fraction = 0.8, bagging_freq = 1,
                             verbosity = -1, num_threads = 4))

set.seed(7)
trs <- tr[idnr %in% sample(unique(tr$idnr), round(0.3 * uniqueN(tr$idnr)))]
f_all <- blocks$best

cv_r2 <- sapply(GRID, function(g) {
  mean(sapply(FOLDS, function(fo) {
    a <- trs[closdate_year <= fo[1]]; b <- trs[closdate_year == fo[2]]
    dtrain <- lgb.Dataset(mat(a, f_all), label = a$ncliGrowthNextYear, categorical_feature = CAT)
    dvalid <- lgb.Dataset.create.valid(dtrain, mat(b, f_all), label = b$ncliGrowthNextYear)
    m <- lgb.train(PAR(g), dtrain, nrounds = 450, valids = list(v = dvalid),
                   early_stopping_rounds = 40, eval_freq = 0)
    oos_r2(b$ncliGrowthNextYear, predict(m, mat(b, f_all), num_iteration = m$best_iter),
           mean(a$ncliGrowthNextYear, na.rm = TRUE))
  }))
})
BEST <- GRID[[which.max(cv_r2)]]

# fit each feature block on full training data

LABEL <- c(survey = "Survey", text = "Text", survey_text = "Survey+text",
           firm = "Firm", firm_survey = "Firm+survey",
           firm_text = "Firm+text", all = "Firm+survey+text",
           best = "Firm+sector confidence x leverage")

for (b in names(blocks)) {
  f    <- blocks[[b]]
  cats <- intersect(CAT, f)
  d <- lgb.Dataset(mat(tr, f), label = ytr, categorical_feature = if (length(cats)) cats else NULL)
  m <- lgb.train(PAR(BEST), d, nrounds = 300)
  p <- predict(m, mat(te, f))
  PREDS[[b]] <- p
  RES <- rbind(RES, score(LABEL[b], p))
}

# linear benchmarks
# only 13 distinct years exist, so 30 macro columns are close to rank
# deficient - OLS extrapolates badly on 2020-23. Ridge/Lasso is used instead.

NUM <- c(FIRM, MACRO, TEXT, NEW)
med <- tr[, lapply(.SD, median, na.rm = TRUE), .SDcols = NUM]
qs  <- tr[, lapply(.SD, quantile, c(0.01, 0.99), na.rm = TRUE), .SDcols = NUM]

prepare_matrix <- function(d) {
  X <- copy(d[, ..NUM])
  for (v in NUM) {
    lo <- qs[[v]][1]; hi <- qs[[v]][2]
    if (is.finite(lo) && is.finite(hi) && hi > lo) set(X, j = v, value = pmin(pmax(X[[v]], lo), hi))
    set(X, which(is.na(X[[v]])), v, med[[v]])
  }
  for (v in NUM) set(X, j = paste0("na_", v), value = as.integer(is.na(d[[v]])))
  X[, lapply(.SD, function(x) fifelse(is.finite(x), x, 0))]
}
Xtr <- as.matrix(prepare_matrix(tr))
Xte <- as.matrix(prepare_matrix(te))

cvr <- cv.glmnet(Xtr, ytr, alpha = 0, standardize = TRUE, nfolds = 3)
p_ridge <- as.vector(predict(cvr, Xte, s = "lambda.min"))
RES <- rbind(RES, score("Ridge", p_ridge)); PREDS$ridge <- p_ridge

cvl <- cv.glmnet(Xtr, ytr, alpha = 1, standardize = TRUE, nfolds = 3)
p_lasso <- as.vector(predict(cvl, Xte, s = "lambda.min"))
RES <- rbind(RES, score("Lasso", p_lasso)); PREDS$lasso <- p_lasso

print(RES)

# level skill vs ranking skill: recentre predictions on the true test
# mean to isolate cross-sectional (ranking) ability from level-calling

ybar_te <- mean(yte, na.rm = TRUE)
sst <- sum((yte - ybar)^2, na.rm = TRUE)

decomp <- rbindlist(lapply(names(PREDS), function(k) {
  p  <- PREDS[[k]]
  pc <- p - mean(p, na.rm = TRUE) + ybar_te
  data.table(model = k, sd_pred = sd(p, na.rm = TRUE),
             R2_oos      = 1 - sum((yte - p)^2, na.rm = TRUE) / sst,
             R2_crosssec = 1 - sum((yte - pc)^2, na.rm = TRUE) / sum((yte - ybar_te)^2, na.rm = TRUE))
}))
print(decomp)
# save results
fwrite(RES,    "results_models.csv")
fwrite(decomp, "results_decomp.csv")
saveRDS(list(preds = PREDS, y = yte, year = te$closdate_year, ybar = ybar), "preds.rds")
