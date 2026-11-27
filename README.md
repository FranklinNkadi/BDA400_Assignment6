# BDA400 Assignment 6 - Franklin Nkadi

Interactive portfolio dashboard built with Shiny, ggplot2 and quantmod. Yahoo Finance is the default online source; `stocks.csv` is the original Assignment 5 export for offline testing, not a second live feed.

## Run in Posit Cloud
1. Create a new RStudio project and upload the ZIP. Open the folder containing app.R and set it as working directory if necessary.
2. Run `source("install_packages.R")` in the Console.
3. Run `source("test_dashboard.R")` and capture the real result.
4. Run `shiny::runApp()` and open the app in a browser if needed.
5. Choose Assignment 5 CSV for the supplied dates (2025-11-26 to 2026-11-25), or Yahoo Finance for online retrieval. If Yahoo fails, the app shows the error instead of silently substituting data.

## Features and verification
- Test all chart types (line, area, candlestick) and daily/weekly/monthly aggregation. Weekly bars start Monday; monthly bars use calendar months. Dates are last available trading dates in each bar. Open is first, high is maximum, low is minimum, close is last, volume is summed.
- Toggle Moving Averages, RSI and MACD independently. Moving averages overlay prices; RSI and MACD use separate aligned-date panels to avoid mixing incompatible units. SMA is right-aligned. RSI uses Wilder smoothing with the initial simple average, correcting the Assignment 5 double-update at initialization. MACD uses first-price EMA seeding as in Assignment 5.
- Default 20/50 crossover generates a Buy or Sell only at a crossing, Hold otherwise. Comparison mode reproduces the worksheet's above/below rule. Warm-up bars are Hold, not actionable signals. The annotation toggle shows Buy/Sell markers; optional Hold labels and overlap suppression improve readability. Short/long periods are configurable, and refer to bars rather than days.
- Download the analysis CSV; inspect recent rows and summary counts. Test short date ranges, invalid MA periods and unavailable dates.
- Capture actual app screenshots with all three charts, both indicator panels, and signal annotations. Tests and live fetch must be run in Posit Cloud; no execution evidence is claimed here.

## Submission
Create a public GitHub repository (suggested name: BDA400-Assignment6). Upload all files, commit, verify the public link, and replace the repository placeholder on the cover page. Submit the completed cover page to the LMS. Review the AI-assisted code and disclose assistance if required by college policy.
