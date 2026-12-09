# RSI Pullback Explorer

An R Shiny app that marks when a stock's price starts recovering after an RSI pullback. Enter a ticker to see the green triangle signals beside daily Heikin-Ashi candles, the 10-day simple moving average, MACD, and RSI.

![NBIS daily chart from March through August 2026 with green triangles on May 1 and July 21](chart-preview.png)

*Nebius Group (NBIS) from March 4 through August 31, 2026. Green triangles mark the May 1 and July 21 confirmations.* [Yahoo Finance daily prices](https://finance.yahoo.com/quote/NBIS/history/)

In the first setup, NBIS's RSI reached 72.9 on April 13 and fell below 50 on April 28. The signal confirmed on May 1 when NBIS closed at $154.49, above its $149.05 moving average. The triangle marks May 1 at the $132.70 pullback low.

## How the signal works

1. **Prior momentum.** The 14-day RSI moves above 70.
2. **Pullback.** RSI falls below 50. The app starts tracking the lowest daily low.
3. **Confirmation.** The stock closes above its 10-day simple moving average. This can happen on the first pullback day. The app plots a green triangle and resets the signal.

RSI and the 10-day moving average use raw daily closing prices. The triangle appears on the confirmation date, with its height set to the pullback low. The confirmation day's closing price is available when the signal forms. During an active pullback, the RSI panel shows the closing price threshold for the next daily bar.

## Intuition

The idea is to start with a stock that has already made a strong move up, then wait for it to cool off. When RSI drops below 50, the stock could still have further to fall. A close above the 10-day simple moving average gives an early indication that price may be regaining upward momentum.

The rebound could be another leg of the uptrend or a shorter bounce within a wider trading range. A stock that has just made a sharp move may still be volatile enough for either kind of rebound to matter. The signal looks for the start of that move.

## Tickers to try

Enter a ticker, set **Chart End Date** to **2026-08-31** and **Visual History (Days)** to **180**, then select **Analyze Ticker**. Use `NBIS` with those settings to reproduce the preview.

| Ticker | Company | Signal dates to inspect in 2026 |
| --- | --- | --- |
| `NBIS` | Nebius Group | May 1, July 21 |
| `HIMS` | Hims & Hers Health | May 26, August 3 |
| `VICR` | Vicor | March 16, May 26 |
| `HOOD` | Robinhood Markets | May 6, August 5 |
| `MSFT` | Microsoft | May 15, June 30 |

These historical examples illustrate how the signal behaves. Evaluating returns would require a backtest with explicit entry and exit rules.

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

Use a Yahoo Finance symbol such as `AAPL` or `SPY`. The app fetches daily prices through `tidyquant` and requires internet access. **Chart End Date** defaults to today and can be changed to revisit a historical setup.
