# Script 3B: RANDOM FOREST - trains, then results
# Should be run after 03A_lightgbm.R. Trains random forest on 3 blocks (firm,
# firm+survey, best (best - own_confidence x leverage approach, the same approach used for lightGBm))
# Runtime 25-30 minutes

# CONCLUSION
#   - RF's plain firm+survey block is its best with R2 0.0541, (own_confidence x leverage
#     helped LightGBM but made random forest slightly worse).

# Input : databank.rds (1745766 rows, 108 columns)
# Output: results_deciles_rf.csv, results_hetero_leverage_rf.csv, results_hetero_size_rf.csv (for across block comparison)
#         fig_rf_model_performance.png, fig_rf_decile_sort.png - visuals and appends preds.rds for script 4

library(data.table)
library(ranger)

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
CAT <- c("industry", "type")
NEW <- c("own_confidence", "own_confidence_x_leverage")

FIRM  <- setdiff(unique(FIRM[FIRM %in% names(dt)]), TEXT)
MACRO <- setdiff(grep("^(ifo_|de_)", names(dt), value = TRUE), NEW)

dt[, industry := as.integer(industry)]
dt[, type     := as.integer(as.factor(type))]

blocks <- list(
  firm        = c(FIRM, CAT),
  firm_survey = c(FIRM, CAT, MACRO),
  best        = c(FIRM, CAT, MACRO, NEW)
)
LABEL <- c(firm = "RF: Firm", firm_survey = "RF: Firm+survey",
           best = "RF: Firm+sector confidence x leverage")

# random forest cannot handle NA/Inf - fill from training medians only
ALLFEATS <- unique(unlist(blocks))
med <- dt[closdate_year < TEST_FROM, lapply(.SD, median, na.rm = TRUE), .SDcols = ALLFEATS]
for (v in ALLFEATS) set(dt, which(is.na(dt[[v]]) | !is.finite(dt[[v]])), v, med[[v]])

tr <- dt[closdate_year <  TEST_FROM]
te <- dt[closdate_year >= TEST_FROM]
ytr <- tr$ncliGrowthNextYear; yte <- te$ncliGrowthNextYear
ybar <- mean(ytr, na.rm = TRUE)

r2 <- function(y, p) 1 - sum((y-p)^2, na.rm=TRUE)/sum((y-ybar)^2, na.rm=TRUE)

# train random forest on each block
RF_PREDS <- list()
RF_RES <- rbindlist(lapply(names(blocks), function(b) {
  f <- blocks[[b]]
  set.seed(1)
  m <- ranger(x = tr[, ..f], y = ytr, num.trees = 300, min.node.size = 200, num.threads = 4)
  p <- predict(m, te[, ..f])$predictions
  RF_PREDS[[paste0("rf_", b)]] <<- p
  cat("Random forest", b, "- R2", round(r2(yte, p), 4), "\n")
  data.table(model = LABEL[b], block = b, algorithm = "Random forest",
             RMSE = sqrt(mean((yte - p)^2, na.rm = TRUE)), R2_oos = r2(yte, p))
}))

# append to results_models.csv
RES <- fread("results_models.csv")
if (!"algorithm" %in% names(RES)) { RES[, algorithm := "LightGBM"]; RES[, block := model] }
RES <- unique(rbind(RES, RF_RES, fill = TRUE), by = c("model", "algorithm"))
setorder(RES, -R2_oos)
fwrite(RES, "results_models.csv")

# append predictions to preds.rds
P <- readRDS("preds.rds")
P$preds <- c(P$preds, RF_PREDS)
saveRDS(P, "preds.rds")

te[, p_firm := RF_PREDS$rf_firm]
te[, p_best := RF_PREDS$rf_firm_survey]   # RF's actual best block - see note above

# decile sort: check whether the ranking holds up out of sample
te[, dec := cut(frank(p_best, ties.method="first")/.N, 10, labels=1:10)]
dec <- te[, .(actual = mean(ncliGrowthNextYear, na.rm=TRUE),
              med_lev = median(longterm_debt_to_assets, na.rm=TRUE)), by=dec][order(dec)]
print(dec)
cat("D10-D1 spread:", round(dec$actual[10]-dec$actual[1], 4), "\n")
fwrite(dec, "results_deciles_rf.csv")

# heterogeneity: check if RF helps more for leveraged firms, same as LightGBM
te[, lev_q  := cut(frank(longterm_debt_to_assets, ties.method="first")/.N, 5,
                   labels=c("L1 low","L2","L3","L4","L5 high"))]
te[, size_q := cut(frank(size_rank, ties.method="first")/.N, 5,
                   labels=c("S1 small","S2","S3","S4","S5 large"))]

hetero <- function(g) te[!is.na(get(g)), .(
  n = .N, actual = mean(ncliGrowthNextYear, na.rm=TRUE),
  R2_firm = r2(ncliGrowthNextYear, p_firm),
  R2_best = r2(ncliGrowthNextYear, p_best)
), by=g][order(get(g))][, gain := R2_best - R2_firm][]

lev <- hetero("lev_q"); size <- hetero("size_q")
print(lev); print(size)
fwrite(lev, "results_hetero_leverage_rf.csv")
fwrite(size, "results_hetero_size_rf.csv")

# --- figures --------
# model performance across block

rf <- RES[algorithm == "Random forest"]
png("fig_rf_model_performance.png", width=1300, height=700, res=160)
par(mar=c(4,14,3,3))
b <- barplot(rev(rf$R2_oos*100), horiz=TRUE, names.arg=rev(rf$model), las=1,
             col="green", xlab="out-of-time R2 (%)", main="Random forest: performance by feature block",
             xlim=c(0, max(rf$R2_oos*100)*1.15))
text(rev(rf$R2_oos*100), b, sprintf("%.2f", rev(rf$R2_oos*100)), pos=4, cex=0.8)
dev.off()

# decile sort
png("fig_rf_decile_sort.png", width=1300, height=700, res=160)
bp <- barplot(dec$actual, names.arg=paste0("D",dec$dec), col="green",
              ylab="realised growth, t+1", xlab="predicted-growth decile",
              main="Random forest: ranking holds out of sample")
abline(h=0)
text(bp, dec$actual + sign(dec$actual)*0.01, round(dec$actual,2), cex=0.7)
dev.off()

cat("\nsaved: results_deciles_rf.csv, results_hetero_leverage_rf.csv,",
    "results_hetero_size_rf.csv, fig_rf_model_performance.png, fig_rf_decile_sort.png\n")
