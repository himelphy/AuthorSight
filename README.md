================================================================================
                        AUTHORSIGHT v1.0.0 — QUICK GUIDE
================================================================================

OVERVIEW
AuthorSight is an open-source R Shiny application for author-level
bibliometrics, authorship leadership analysis, evidence pyramid mapping, title
word clouds, and report export.

HOW TO RUN
1. Install R (>= 4.2.0) and RStudio.
2. Save the app script (AuthorSight_1.0.0.R) and run it in RStudio (or run shiny::runApp("app.R")).
   Missing CRAN packages install automatically on first run.

INPUT FORMAT (.XLSX)
Click "Download Example Excel (.xlsx)" in the sidebar for a template with a
dropdown menu on "Article category". Columns:
- Year (integer)
- Title (text)
- Journal (text)
- Article category (one of the 6 evidence pyramid tiers)
- Total authors (integer >= 1)
- Position of author (numeric 1, 2, 3, ...)
- Corresponding? (Yes / No)
- Total citation (numeric >= 0)

MAIN TABS & EXPORTS
- Bibliometric Indices: h, g, e, i10, m indices, citation stats, h-core and
  annual trend plots (PNG export).
- Authorship Leadership: single/first/second/last/middle role metrics, >10
  authors count/share, authorship position bar chart, and authors-per-article
  pie chart (PNG export).
- Evidence Pyramid: bubble chart and summary across the 6 evidence tiers.
- Title Word Cloud: interactive word cloud, word cloud PNG export, top
  keywords bar chart, and frequency table.
- PDF Report: enter Author Name (date is automatic), add optional notes, and
  export a two-page Major Insights PDF.
- Theory & Formulas / Dataset Inspector / Credits: LaTeX formulas, filtered
  data table, and attribution/license details.
- Sidebar Excel Export: download a multi-sheet report (.xlsx).

================================================================================
                        HOW TO USE THE SHINY APPLICATION
================================================================================
- Open the application "AuthorSight_1.0.0.R"
- Download the template
- Fill in the template Excel file from Google Scholar or any bibliographic database
- Upload the file and click the "Analyze" button
- Export the result in Excel format as well as PNGs.
