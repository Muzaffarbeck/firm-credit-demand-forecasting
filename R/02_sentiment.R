# Script 2: text sentiment from the Bundesbank reports
# Uses the full monthly archive (176 reports, 2009-2023)
# Runtime - 3-4 minutes

# CONCLUSION (from the comparison this script prints):
#   - I have included all the reports (not only December versions) by scraping. For the period there were 176 reports,
#   - so, 4 reports were missing, but given size of data, we can assume that this does not really matter.
#   - Overall, tone moved meaningfully within a year (avg range 0.263)
#   - December and the annual mean correlate only 0.676 - they can not be used interchangeably
#   - but December tracks the official ifo index BETTER than the annual
#     mean (0.813 vs 0.745) - higher correlation and reason for this - both are measuring the same month.

# Input : reports_monthly
# Output: sentiment_by_month.csv, sentiment_by_year.csv, updated databank.rds

library(data.table)
library(pdftools)
library(tidytext)
library(textdata)
library(dplyr)

# run from the project root (folder that holds the input csv files)

# READ THE PDF reports----

files <- sort(list.files("reports_monthly", "\\.pdf$", full.names = TRUE))

month_num <- c(january = 1, february = 2, march = 3, april = 4, may = 5, june = 6,
               july = 7, august = 8, september = 9, october = 10, november = 11, december = 12)

parse_name <- function(path) {
  nm <- tolower(tools::file_path_sans_ext(basename(path)))
  parts <- strsplit(nm, "-")[[1]]
  list(month_name = parts[1], year = as.integer(parts[2]))
}

# keep only text lines, at least 5 words and less than 30% of words containing digits
# (reports usually with full of tables and numbers, this step is required, otherwise index would be dominated with numbers)

read_text <- function(path) {
  lines <- unlist(strsplit(paste(pdf_text(path), collapse = "\n"), "\n"))
  w <- strsplit(trimws(lines), "\\s+")
  digits <- sapply(w, function(x) if (length(x) == 0) 1 else mean(grepl("[0-9]", x)))
  paste(lines[lengths(w) >= 5 & digits < 0.3], collapse = " ")
}

# extract year, month, and text from each of the 176 monthly reports

corpus <- rbindlist(lapply(files, function(f) {
  info <- parse_name(f)
  data.table(year = info$year, month = month_num[[info$month_name]], text = read_text(f))
}))
setorder(corpus, year, month)

# WORD COUNTS PER MONTH -----------------------
# Loughran-McDonald dictionary

dict <- as.data.table(get_sentiments("loughran"))

# score every month's text: count sentiment and credit words, build tone and share indicators

sent_month <- rbindlist(lapply(seq_len(nrow(corpus)), function(i) {
  words <- unlist(strsplit(tolower(corpus$text[i]), "[^a-z]+"))
  words <- words[nchar(words) > 0]
  n <- function(cat) sum(words %chin% dict[sentiment == cat, word])

  data.table(year = corpus$year[i], month = corpus$month[i],
             n_words     = length(words),
             positive    = n("positive"),
             negative    = n("negative"),
             uncertainty = n("uncertainty"),
             credit      = sum(grepl("^(credit|loans?|lending|borrow|borrowing|debt|financing)$", words)))
}))
setorder(sent_month, year, month)

sent_month[, tone            := (positive - negative) / (positive + negative)]
sent_month[, negative_share  := 100 * negative    / n_words]
sent_month[, uncertain_share := 100 * uncertainty / n_words]
sent_month[, credit_share    := 100 * credit      / n_words]

fwrite(sent_month, "sentiment_by_month.csv")

# TWO WAYS TO SUMMARISE EACH YEAR -----------------
#(both annual mean and december, to compare)
# december
dec <- sent_month[month == 12, .(year,
                                 dec_tone = tone, dec_negative_share = negative_share,
                                 dec_uncertain_share = uncertain_share, dec_credit_share = credit_share)]
#annual
annual <- sent_month[, .(
  annual_tone            = mean(tone, na.rm = TRUE),
  annual_negative_share  = mean(negative_share, na.rm = TRUE),
  annual_uncertain_share = mean(uncertain_share, na.rm = TRUE),
  annual_credit_share    = mean(credit_share, na.rm = TRUE),
  tone_range_within_year = max(tone, na.rm = TRUE) - min(tone, na.rm = TRUE),
  months_available       = .N
), by = year]

sent <- merge(dec, annual, by = "year", all = TRUE)
setorder(sent, year)
sent[, change_dec_tone    := dec_tone - shift(dec_tone)]
sent[, change_annual_tone := annual_tone - shift(annual_tone)]
fwrite(sent, "sentiment_by_year.csv")

# IS DECEMBER A FAIR SUMMARY? ----------------

cat("\naverage within-year tone range:",
    round(mean(sent$tone_range_within_year, na.rm = TRUE), 3), "\n")
cat("correlation between December tone and annual mean tone:",
    round(cor(sent$dec_tone, sent$annual_tone, use = "complete.obs"), 3), "\n")

# get December ifo values and join to sentiment data, for the years the firm panel covers

macro <- fread("B_MacroConfidenceData.csv")
macro[, date := as.IDate(date)]
ifo <- macro[month(date) == 12, .(year = year(date), ifo_business_climate)]
chk <- merge(sent, ifo, by = "year")[year %in% 2010:2022]

# check whether December or the annual average tracks ifo more closely

cat("correlation with ifo - December tone:    ",
    round(cor(chk$dec_tone, chk$ifo_business_climate), 3), "\n")
cat("correlation with ifo - annual mean tone: ",
    round(cor(chk$annual_tone, chk$ifo_business_climate), 3), "\n")


# FIGURE: December, annual and ifo mean tone ------------------

png("graph_sentiment.png", width = 1400, height = 700, res = 150)

plot(chk$year, chk$dec_tone, type = "b", pch = 20, col = "blue",
     xlab = "year", ylab = "net tone", main = "December tone, annual average, and ifo",
     ylim = range(c(chk$dec_tone, chk$annual_tone), na.rm = TRUE))
lines(chk$year, chk$annual_tone, type = "b", pch = 17, col = "darkgreen")
abline(h = 0, col = "grey")

par(new = TRUE)
plot(chk$year, chk$ifo_business_climate, type = "b", pch = 15, lty = 3,
     col = "red", axes = FALSE, xlab = "", ylab = "")
axis(4)
mtext("ifo index", side = 4, line = 2.5)

legend("bottomleft", c("December tone", "annual average tone", "ifo (right axis)"),
       col = c("blue", "darkgreen", "red"), pch = c(20, 20, 20),
       lty = c(1, 1, 2), bty = "n")

dev.off()

# WORDS that MADE EACH YEAR DIFFERENT------------------
# built from all months in the year

annual_corpus <- corpus[, .(text = paste(text, collapse = " ")), by = year]

distinctive <- annual_corpus |>
  unnest_tokens(word, text) |>
  filter(!grepl("[0-9]", word)) |>
  anti_join(stop_words, by = "word") |>
  count(year, word) |>
  bind_tf_idf(word, year, n) |>
  group_by(year) |>
  slice_max(tf_idf, n = 5) |>
  ungroup()

fwrite(distinctive, "tfidf_top_words.csv")

# ADD TO THE FIRM DATA -------------------------------------------------------

keep <- c("year", "dec_tone", "dec_negative_share", "dec_uncertain_share",
          "dec_credit_share", "change_dec_tone", "annual_tone",
          "annual_negative_share", "annual_uncertain_share",
          "annual_credit_share", "tone_range_within_year", "change_annual_tone")

dt <- readRDS("databank.rds")
dt <- merge(dt, sent[, ..keep], by.x = "closdate_year", by.y = "year", all.x = TRUE)
setorder(dt, idnr, closdate_year)

saveRDS(dt, "databank.rds")
cat("\ndatabank.rds updated:", nrow(dt), "rows,", ncol(dt), "columns\n")
