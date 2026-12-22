# Script 4: compare ALL models tested, identify the winner
# Runtime - <1 minute


# CONCLUSION

#   - RF's plain firm+survey block is best performing model with R2 0.0541
#   - Tried many models and approaches but never beat plain random forest


# Input : preds.rds
# Output: results_deciles_winner.csv (decile sort for winner model), fig_all_models.png

library(data.table)
# run from the project root (folder that holds the input csv files)
TEST_FROM <- 2020

dt <- readRDS("databank.rds")
te <- dt[closdate_year >= TEST_FROM]
P  <- readRDS("preds.rds")
ybar <- P$ybar

RES <- fread("results_models.csv")
setorder(RES, -R2_oos)
print(RES[, .(model, algorithm, RMSE, R2_oos)])   # small table only

LABEL <- c(survey="Survey", text="Text", survey_text="Survey+text", firm="Firm",
           firm_survey="Firm+survey", firm_text="Firm+text", all="Firm+survey+text",
           best="Firm+sector confidence x leverage")

pred_key <- function(model, algorithm, block) {
  if (model == "Naive") return("naive")
  if (model == "Ridge")  return("ridge")
  if (model == "Lasso")  return("lasso")
  if (algorithm == "Random forest") return(paste0("rf_", block))
  key <- names(LABEL)[match(model, LABEL)]
  if (!is.na(key) && key %in% names(P$preds)) return(key)
  stop("No prediction key for model='", model, "'. Available: ",
       paste(names(P$preds), collapse=", "))
}

winner <- RES[model != "Naive"][which.max(R2_oos)]
cat("\nWINNER:", winner$model, "|", winner$algorithm, "| R2 =", round(winner$R2_oos, 4), "\n")

key <- tryCatch(pred_key(winner$model, winner$algorithm, winner$block),
                error = function(e) { cat("ERROR:", conditionMessage(e), "\n"); NA })
if (is.na(key)) stop("Stopping here - fix the key lookup above before continuing.")

te[, p_win := P$preds[[key]]]
r2 <- function(y, p) 1 - sum((y-p)^2, na.rm=TRUE)/sum((y-ybar)^2, na.rm=TRUE)

# decile sort for the winning model
te[, dec := cut(frank(p_win, ties.method="first")/.N, 10, labels=1:10)]
dec <- te[, .(actual = mean(ncliGrowthNextYear, na.rm=TRUE)), by=dec][order(dec)]
print(dec)
cat("D10-D1 spread:", round(dec$actual[10]-dec$actual[1], 4), "\n")
fwrite(dec, "results_deciles_winner.csv")

# --- figures -----------

RES_plot <- RES[model != "Naive"]
setorder(RES_plot, R2_oos)
cols <- rep("blue", nrow(RES_plot))
cols[RES_plot$model == winner$model] <- "green"

png("fig_all_models.png", width=1400, height=1000, res=160)
par(mar=c(4,22,3,3))
b <- barplot(RES_plot$R2_oos*100, horiz=TRUE,
             names.arg=paste0(RES_plot$model, " (", RES_plot$algorithm, ")"), las=1,
             col=cols, cex.names=0.65,
             xlab="out-of-time R2 (%)", main="Models - winner in green",
             xlim=c(0, max(RES_plot$R2_oos*100)*1.15))
text(RES_plot$R2_oos*100, b, sprintf("%.2f", RES_plot$R2_oos*100), pos=4, cex=0.65)
dev.off()


cat("\nsaved: results_deciles_winner.csv, fig_all_models.png")
