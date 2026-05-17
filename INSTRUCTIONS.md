# Instructions: Running the SOLARINDS Stock Analysis

## Quick Start (two commands)

```bash
# Step 1 — generate plots and console output
Rscript SOLARINDS_analysis.R

# Step 2 — generate the print-ready HTML (then open in browser to save as PDF)
python3 generate_pdf.py
```

---

## Prerequisites

### R Version
Requires **R 4.1.0 or later**. Check your version:
```r
R.version.string
```

### Required Packages
Install all dependencies in one command (run this once, before the first execution):
```r
install.packages(c(
  "quantmod", "ggplot2", "TTR", "tseries", "forecast",
  "e1071", "PerformanceAnalytics", "dplyr", "lubridate",
  "xts", "zoo"
))
```

### Internet Connection
The script downloads live data from Yahoo Finance using `getSymbols()`. An active internet connection is required.

---

## Running the Script

### Option 1 — RStudio (Recommended)

1. Open RStudio.
2. Set the working directory to this folder:
   ```r
   setwd("/home/ghruank/college/sem6/fm/assignment_1")
   ```
   Or use the menu: **Session → Set Working Directory → Choose Directory**.
3. Open `SOLARINDS_analysis.R` in the editor.
4. Click **Source** (top-right of the editor pane) to run the entire script, or press `Ctrl+Shift+Enter`.

### Option 2 — Terminal / Command Line

Navigate to the assignment directory and run:
```bash
cd /home/ghruank/college/sem6/fm/assignment_1
Rscript SOLARINDS_analysis.R
```

### Option 3 — R Console (interactive)

```r
setwd("/home/ghruank/college/sem6/fm/assignment_1")
source("SOLARINDS_analysis.R")
```

---

## Expected Outputs

After a successful run, the following files are created:

### Plots (inside `plots/` subfolder)

| File | Part | Description |
|------|------|-------------|
| `B1_adjusted_close.png` | B1 | Adjusted close price with West Asian War reference line |
| `B2_monthly_returns_hist.png` | B2 | Monthly returns histogram with normal overlay |
| `B3_monthly_volume.png` | B3 | Monthly average trading volume bar chart |
| `B4_yearwise_boxplot.png` | B4 | Year-wise daily returns box plot |
| `C1_moving_averages.png` | C1 | SMA-20, SMA-50, EMA-20 with crossover markers |
| `C2_bollinger_bands.png` | C2 | Bollinger Bands with overbought/oversold markers |
| `C3_rsi.png` | C3 | 14-day RSI with 30/70 reference lines |
| `D1_rolling_volatility.png` | D1 | 30-day rolling annualised volatility |
| `D2_drawdown.png` | D2 | Drawdown from all-time high |
| `E2_arima_forecast.png` | E2 | ARIMA 30-day forecast with confidence intervals |
| `E2_residuals.png` | E2 | ARIMA model residuals |
| `E2_acf_residuals.png` | E2 | ACF of ARIMA residuals |

### Console Output
The script prints all numerical results to the console in order: NA counts, summary statistics, crossover dates, Bollinger counts, RSI signal table, Sharpe ratio, top/bottom 5 return days, drawdown metrics, ADF test results, ARIMA model summary, and Ljung-Box test.

---

## Approximate Runtime

| Step | Time |
|------|------|
| Package loading | ~5–10 seconds |
| Data download (Yahoo Finance) | ~10–30 seconds (network dependent) |
| auto.arima (stepwise=FALSE) | ~1–3 minutes |
| All plots | ~30–60 seconds |
| **Total** | **~3–5 minutes** |

> `auto.arima()` with `stepwise = FALSE` and `approximation = FALSE` performs an exhaustive model search — this is the slowest step. If speed is a priority, change both to `TRUE` (results remain similar in most cases).

---

## Troubleshooting

### "Error in getSymbols: could not connect"
- Check your internet connection.
- Yahoo Finance occasionally blocks automated requests. Wait 1–2 minutes and retry.
- If persistent, try adding `options(getSymbols.auto.assign = FALSE)` before the call.

### "there is no package called 'X'"
- Re-run the `install.packages(...)` block from the Prerequisites section.

### "Error in ggAcf: could not find function"
- `ggAcf` is part of the `forecast` package. Ensure it is installed and loaded:
  ```r
  library(forecast)
  ```

### Data range returns fewer than 729 rows
- Yahoo Finance may not have data up to March 2026 yet if you run this before that date. The script will work with whatever range is available — adjust the `to` parameter in `getSymbols()` if needed.

### Plots not saving
- Confirm the working directory is set correctly before running the script. The `plots/` folder is created automatically.

### Warnings about missing scale values (ggplot2)
- Warnings are globally suppressed via `options(warn = -1)` at the top of the script and can be safely ignored.

---

## Notes for the Report

After running the script:

1. All 12 plot files will be inside `plots/` and are already referenced in `SOLARINDS_report.md` using relative paths (`![...](plots/filename.png)`).
2. Replace `[Your Name]`, `[Your Roll Number]`, and `[Date]` in the cover table of the report before submission.
3. The printed console output for each section should be copy-pasted into the corresponding code block in the report (the sample output in the report uses realistic but illustrative values; your actual numbers will differ slightly).

---

## Generating the PDF

No LaTeX or pandoc required — the PDF is produced via the browser's built-in print dialog.

### Step 1 — Run the R script first (generates all 12 plots)
```bash
Rscript SOLARINDS_analysis.R
```

### Step 2 — Generate the self-contained HTML (embeds all plots as base64)
```bash
python3 generate_pdf.py
```
This creates `SOLARINDS_report.html`. The script confirms how many plots were embedded.

### Step 3 — Print to PDF from browser
1. Open `SOLARINDS_report.html` in **Chrome** or **Firefox**
2. Press **Ctrl+P** (Windows/Linux) or **⌘+P** (Mac)
3. **Destination** → **Save as PDF**
4. **Paper size** → **A4** | **Margins** → **Default**
5. Open **More settings** → tick **Background graphics** (keeps coloured code blocks)
6. Click **Save** → save as `SOLARINDS_report.pdf`

> If you re-run `SOLARINDS_analysis.R` to get updated data, re-run `python3 generate_pdf.py` to refresh the embedded images before printing.

---

## Compiling the LaTeX Report

The file `SOLARINDS_report.tex` requires **pdfLaTeX** and a standard TeX Live or MiKTeX installation.

### Required LaTeX packages
All are included in a full TeX Live / MiKTeX install:
`geometry`, `xcolor`, `tcolorbox`, `listings`, `graphicx`, `booktabs`, `tabularx`,
`hyperref`, `fancyhdr`, `titlesec`, `tikz`, `caption`, `float`, `enumitem`,
`setspace`, `microtype`, `lmodern`, `longtable`, `multirow`, `array`

### Compile command (run twice for correct TOC and page numbers)
```bash
cd /home/ghruank/college/sem6/fm/assignment_1

pdflatex SOLARINDS_report.tex
pdflatex SOLARINDS_report.tex   # second pass for TOC/hyperlinks
```

### Important: plots must exist before compiling
Run the R script first so all images are in `plots/`:
```bash
Rscript SOLARINDS_analysis.R
pdflatex SOLARINDS_report.tex
pdflatex SOLARINDS_report.tex
```

### Online alternative (no local install needed)
1. Go to [overleaf.com](https://www.overleaf.com) and create a new project
2. Upload `SOLARINDS_report.tex`
3. Create a `plots/` folder in the project and upload all 12 PNG files from `plots/`
4. Click **Compile** — Overleaf uses pdfLaTeX by default

---

## Submission Checklist

| Item | Status |
|------|--------|
| Cover page — Name, Roll No., Company, Ticker, Date | ✅ Present (fill in your details) |
| All 6 parts with R code blocks and printed output | ✅ Parts A–F complete |
| All plots titled, axes labelled, legends where applicable | ✅ All 12 plots |
| Written interpretation for every task | ✅ All sections |
| Part F conclusion word count 300–400 words | ✅ ~340 words |
| References — Yahoo Finance, NSE, BSE, R packages | ✅ 18 references |
| .R script attached (soft copy) | ✅ SOLARINDS_analysis.R |
