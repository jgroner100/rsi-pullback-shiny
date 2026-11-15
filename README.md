# RSI Pullback Explorer

An R Shiny app that marks when a stock's price starts recovering after an RSI pullback. Enter a ticker to see the green triangle signals beside daily Heikin-Ashi candles, the 10-day simple moving average, MACD, and RSI.

![Shiny chart with green triangles, moving averages, MACD, and RSI on simulated prices](chart-preview.png)

*Example chart rendered with simulated prices to illustrate how the markers work.*

## How the signal works

1. **Prior momentum.** The 14-day RSI moves above 70.
2. **Pullback.** RSI falls below 50. The app starts tracking the lowest daily low.
3. **Confirmation.** The stock closes above its 10-day simple moving average. This can happen on the first pullback day. The app plots a green triangle and resets the signal.

RSI and the 10-day moving average use raw daily closing prices. The triangle appears on the confirmation date, with its height set to the pullback low. That low is a chart reference and is not a trade entry price. During an active pullback, the RSI panel shows the closing price threshold for the next daily bar.

## Run locally

Install the R packages once.

```r
install.packages(c("shiny", "tidyquant", "dplyr", "ggplot2", "TTR",
                   "gridExtra", "bslib", "scales"))
```

Open `app.R` in RStudio and click **Run App**, or run this from the project directory.

```r
shiny::runApp()
```

Use a Yahoo Finance symbol such as `AAPL` or `SPY`. The app fetches daily prices through `tidyquant` and requires internet access. The project visualizes a signal. It does not measure strategy returns.
