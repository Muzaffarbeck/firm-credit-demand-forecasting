# Script 0: download every monthly Bundesbank report, 2009-2023
# Steps
#   1. search results pages list each report's own page
#      (e.g. .../monthly-report-november-2009-707006)
#   2. each report page has one "Download" link to the actual PDF
#      (e.g. .../resource/blob/707006/.../2009-11-monthly-report-data.pdf)
#
# Output: reports_monthly/<month>-<year>.pdf, e.g. november-2009.pdf  (176 files)

library(rvest)
library(stringr)

dir.create("reports_monthly", showWarnings = FALSE)
BASE <- "https://www.bundesbank.de"
report_links <- c()

# STEP 1: Loop through all 21 search pages to get the report URLs
for (page in 0:20) {
  url <- paste0(BASE, "/action/en/885720/bbksearch?dateTo=31.12.2023&sort=bbksortdate%20asc&dateFrom=01.01.2009&pageNumString=", page, "&query=")
  links <- read_html(url) |> html_elements("a.teasable__link") |> html_attr("href")
  report_links <- unique(c(report_links, links[grepl("monthly-report-", links)]))
}

# STEP 2: Visit each report URL, find the PDF link, and download it
for (path in report_links) {
  hrefs <- read_html(paste0(BASE, path)) |> html_elements("a") |> html_attr("href")

  # Find the  PDF download link
  pdf_url <- paste0(BASE, hrefs[grepl("^/resource/blob/.*\\.pdf$", hrefs)][1])

  # Extract month-year for the file name and download
  fname <- str_extract(path, "(?<=monthly-report-)[a-z]+-\\d{4}")
  download.file(pdf_url, paste0("reports_monthly/", fname, ".pdf"), mode = "wb")
}

cat("Completed")
